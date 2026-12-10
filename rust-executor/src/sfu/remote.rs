//! The executor's connection to an SFU service on another executor
//! ([`super::listener`]).
//!
//! [`SfuRemote`] holds one WebSocket to one service URL. It opens it on the
//! first request and sends each request as a [`ToService::Request`] text
//! frame; the service answers with a [`FromService::Reply`] of the same id
//! and sends its events as [`FromService::Event`] frames, which go to the
//! executor's event sink in order with the replies.
//!
//! When the socket ends, every request that waits for a reply fails, and
//! the connection opens again: at once, then after a growing pause, while
//! the executor has sessions on the service. Once open, it resumes each
//! session with a fresh statement of its agent, so the service moves the
//! sessions to the new connection, sends the events it held for them, and
//! sends each roster and pending offer again. A session the service no
//! longer lists is forgotten.

use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex as StdMutex, Weak};
use std::time::Duration;

use futures::{SinkExt, StreamExt};
use log::{info, warn};
use tokio::sync::{mpsc, oneshot};
use tokio_tungstenite::tungstenite::Message;

use super::contract::{
    SfuError, SfuEventSink, SfuReply, SfuRequest, SfuResult, SfuResume, SfuSessionRef,
};
use super::process::{FromService, ToService, REQUEST_TIMEOUT};
use super::statement::{now_ms, SfuAction, SfuSigner, SfuStatement};

/// The first pause before the connection opens again.
const RECONNECT_DELAY: Duration = Duration::from_millis(100);
/// The longest pause between two tries.
const RECONNECT_DELAY_MAX: Duration = Duration::from_secs(5);
/// How long opening the connection may take.
const CONNECT_TIMEOUT: Duration = Duration::from_secs(10);

type Waiters = HashMap<u64, oneshot::Sender<SfuResult>>;

/// One open WebSocket.
struct Link {
    to_service: mpsc::UnboundedSender<ToService>,
    /// Closes the socket.
    close: StdMutex<Option<oneshot::Sender<()>>>,
    /// Requests that wait for their reply; `None` once the socket ended.
    waiting: StdMutex<Option<Waiters>>,
}

impl Link {
    fn is_open(&self) -> bool {
        self.waiting.lock().expect("waiting poisoned").is_some()
    }

    /// Close the socket. Its reader then ends the link.
    fn close(&self) {
        if let Some(close) = self.close.lock().expect("close poisoned").take() {
            let _ = close.send(());
        }
    }

    /// Fail every waiting request; later requests open a new link.
    fn end(&self) {
        let waiting = self.waiting.lock().expect("waiting poisoned").take();
        for (_, waiter) in waiting.unwrap_or_default() {
            let _ = waiter.send(Err(SfuError::Failed(
                "The connection to the SFU service ended".into(),
            )));
        }
    }
}

/// A session this executor resumes when the connection opens again, with
/// the signer of its agent.
struct Remembered {
    session: SfuSessionRef,
    signer: SfuSigner,
}

/// The executor's connection to the SFU service at one URL.
pub struct SfuRemote {
    url: String,
    events: SfuEventSink,
    link: tokio::sync::Mutex<Option<Arc<Link>>>,
    next_id: AtomicU64,
    sessions: StdMutex<HashMap<String, Remembered>>,
    /// Counts the links opened, for the tests.
    opened: AtomicU64,
    reconnecting: AtomicBool,
}

impl SfuRemote {
    /// A connection to `url` whose events go to `events`. It opens on the
    /// first request.
    pub fn new(url: &str, events: SfuEventSink) -> Arc<SfuRemote> {
        Arc::new(SfuRemote {
            url: url.to_string(),
            events,
            link: tokio::sync::Mutex::new(None),
            next_id: AtomicU64::new(1),
            sessions: StdMutex::new(HashMap::new()),
            opened: AtomicU64::new(0),
            reconnecting: AtomicBool::new(false),
        })
    }

    pub fn url(&self) -> &str {
        &self.url
    }

    /// How many times the socket was opened.
    pub fn opened(&self) -> u64 {
        self.opened.load(Ordering::SeqCst)
    }

    /// Resume `session` with `signer` whenever the connection opens again.
    pub fn remember(&self, session: SfuSessionRef, signer: SfuSigner) {
        self.sessions.lock().expect("sessions poisoned").insert(
            session.participant_id.clone(),
            Remembered { session, signer },
        );
    }

    /// Stop resuming session `participant_id`.
    pub fn forget(&self, participant_id: &str) {
        self.sessions
            .lock()
            .expect("sessions poisoned")
            .remove(participant_id);
    }

    /// Send `request` and wait for its reply, opening the connection first
    /// when it is not open.
    pub async fn request(self: &Arc<Self>, request: SfuRequest) -> SfuResult {
        let link = self.connected().await?;
        let id = self.next_id.fetch_add(1, Ordering::Relaxed);
        let (tx, rx) = oneshot::channel();
        match link.waiting.lock().expect("waiting poisoned").as_mut() {
            Some(waiting) => waiting.insert(id, tx),
            None => return Err(lost()),
        };
        if link
            .to_service
            .send(ToService::Request { id, request })
            .is_err()
        {
            link.end();
            return Err(lost());
        }
        match tokio::time::timeout(REQUEST_TIMEOUT, rx).await {
            Ok(Ok(result)) => result,
            Ok(Err(_)) => Err(lost()),
            Err(_) => {
                link.waiting
                    .lock()
                    .expect("waiting poisoned")
                    .as_mut()
                    .map(|waiting| waiting.remove(&id));
                Err(SfuError::Timeout(format!(
                    "The SFU service at {} did not answer in time",
                    self.url
                )))
            }
        }
    }

    /// The open link, or a new one.
    async fn connected(self: &Arc<Self>) -> Result<Arc<Link>, SfuError> {
        let mut slot = self.link.lock().await;
        if let Some(link) = slot.as_ref().filter(|link| link.is_open()) {
            return Ok(link.clone());
        }
        let link = self.open().await?;
        *slot = Some(link.clone());
        Ok(link)
    }

    async fn open(self: &Arc<Self>) -> Result<Arc<Link>, SfuError> {
        let unreachable = |why: String| {
            SfuError::Failed(format!(
                "The SFU service at {} is not reachable: {why}",
                self.url
            ))
        };
        let (socket, _) =
            tokio::time::timeout(CONNECT_TIMEOUT, tokio_tungstenite::connect_async(&self.url))
                .await
                .map_err(|_| unreachable("the connection timed out".into()))?
                .map_err(|e| unreachable(e.to_string()))?;
        let opened = self.opened.fetch_add(1, Ordering::SeqCst) + 1;
        info!(
            "SFU: connected to the SFU service at {} ({opened})",
            self.url
        );
        let (mut sender, mut receiver) = socket.split();
        let (to_service, mut outgoing) = mpsc::unbounded_channel::<ToService>();
        let (close, mut closed) = oneshot::channel::<()>();
        let link = Arc::new(Link {
            to_service,
            close: StdMutex::new(Some(close)),
            waiting: StdMutex::new(Some(HashMap::new())),
        });
        tokio::spawn(async move {
            loop {
                let message = tokio::select! {
                    message = outgoing.recv() => message,
                    _ = &mut closed => None,
                };
                let Some(message) = message else {
                    break;
                };
                let Ok(text) = serde_json::to_string(&message) else {
                    continue;
                };
                if sender.send(Message::Text(text.into())).await.is_err() {
                    break;
                }
            }
            let _ = sender.close().await;
        });
        let reader_link = link.clone();
        let events = self.events.clone();
        let remote = Arc::downgrade(self);
        tokio::spawn(async move {
            while let Some(Ok(message)) = receiver.next().await {
                let text = match message {
                    Message::Text(text) => text,
                    Message::Close(_) => break,
                    _ => continue,
                };
                match serde_json::from_str::<FromService>(&text) {
                    // The sink gets the events in order, before the reply
                    // of the request that made them.
                    Ok(FromService::Event { event }) => events(event),
                    Ok(FromService::Reply { id, result }) => {
                        let waiter = reader_link
                            .waiting
                            .lock()
                            .expect("waiting poisoned")
                            .as_mut()
                            .and_then(|waiting| waiting.remove(&id));
                        if let Some(waiter) = waiter {
                            let _ = waiter.send(result);
                        }
                    }
                    Ok(FromService::Started { .. }) => {}
                    Err(e) => warn!("SFU: an unreadable message from the SFU service: {e}"),
                }
            }
            reader_link.end();
            if let Some(remote) = remote.upgrade() {
                warn!(
                    "SFU: the connection to the SFU service at {} ended",
                    remote.url
                );
                remote.reconnect();
            }
        });
        Ok(link)
    }

    /// Open the connection again and resume the remembered sessions, while
    /// there are any.
    fn reconnect(self: &Arc<Self>) {
        if self.reconnecting.swap(true, Ordering::SeqCst) {
            return;
        }
        let remote = Arc::downgrade(self);
        tokio::spawn(async move {
            let mut delay = RECONNECT_DELAY;
            loop {
                let Some(this) = Weak::upgrade(&remote) else {
                    return;
                };
                if this.sessions.lock().expect("sessions poisoned").is_empty() {
                    this.reconnecting.store(false, Ordering::SeqCst);
                    return;
                }
                if this.connected().await.is_ok() && this.resume_all().await {
                    this.reconnecting.store(false, Ordering::SeqCst);
                    return;
                }
                drop(this);
                tokio::time::sleep(delay).await;
                delay = (delay * 2).min(RECONNECT_DELAY_MAX);
            }
        });
    }

    /// Resume every remembered session. False when the connection failed
    /// on the way, so the caller tries again.
    async fn resume_all(self: &Arc<Self>) -> bool {
        let sessions: Vec<(SfuSessionRef, SfuSigner)> = self
            .sessions
            .lock()
            .expect("sessions poisoned")
            .values()
            .map(|r| (r.session.clone(), r.signer.clone()))
            .collect();
        for (session, signer) in sessions {
            let statement = SfuStatement::new(
                SfuAction::Resume,
                &session.room,
                &session.agent_did,
                &session.participant_id,
                &self.url,
            );
            let proof = match statement.sign(&signer, now_ms()) {
                Ok(proof) => proof,
                Err(e) => {
                    warn!("SFU: cannot resume session {}: {e}", session.participant_id);
                    self.forget(&session.participant_id);
                    continue;
                }
            };
            let pid = session.participant_id.clone();
            match self
                .request(SfuRequest::Resume(SfuResume { session, proof }))
                .await
            {
                Ok(SfuReply::Resume(reply)) if reply.listed => {}
                Ok(_) | Err(SfuError::Forbidden(_)) | Err(SfuError::Unauthorized(_)) => {
                    self.forget(&pid)
                }
                Err(e) => {
                    warn!("SFU: resuming session {pid} failed: {e}");
                    return false;
                }
            }
        }
        true
    }

    /// Close the socket, as if the network dropped it.
    #[cfg(test)]
    pub(crate) async fn drop_link(&self) {
        if let Some(link) = self.link.lock().await.as_ref() {
            link.close();
        }
    }
}

/// The socket tasks hold the link, not the remote: without this the socket
/// stays open after the remote is gone.
impl Drop for SfuRemote {
    fn drop(&mut self) {
        if let Some(link) = self.link.get_mut() {
            link.close();
        }
    }
}

fn lost() -> SfuError {
    SfuError::Failed("The connection to the SFU service ended".into())
}
