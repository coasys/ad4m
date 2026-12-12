//! The link between an executor and an SFU service in another process: the
//! service's child process ([`super::process`]) or a service on another
//! executor ([`super::remote`]). Both carry the same messages over a stream
//! of their own, one JSON message per frame:
//! - each [`SfuRequest`] crosses as a [`ToService::Request`] with an id, and
//!   its [`SfuResult`] comes back as a [`FromService::Reply`] with the same
//!   id. The executor waits [`REQUEST_TIMEOUT`] for a reply;
//! - each [`SfuEvent`] of the service comes back as a [`FromService::Event`],
//!   in order with the replies, and goes to the executor's event sink for the
//!   agents that the executor admitted on this service
//!   ([`super::client::Placements::admit`]);
//! - each room instance of a reply or an event is the service's own name for
//!   a room. The executor binds it to the service ([`scoped_instance`]), so
//!   that no service can name a room of another.
//!
//! [`SfuLink`] is the executor's end. It opens its stream through an
//! [`Opener`]: the child process spawns a child and frames lines on its
//! stdin and stdout, a remote service connects a WebSocket and frames text
//! messages. All else is the same for both.
//!
//! **A lost link.** When the stream ends, every request that waits for a
//! reply fails, and the link opens again after a pause that grows while
//! links end soon after they open. Until it is open and has resumed its
//! sessions, a request fails at once, as a failure and not as a refusal. A stream that does not open at all is
//! [`SfuError::Unreachable`]. Once open, the link resumes each session that
//! the executor holds on this service ([`super::client::SfuSessions`]), with
//! a fresh statement of its agent. A session whose resume the service
//! refuses (a new child knows no session; a remote service ends the
//! sessions of a connection that does not come back in its resume window)
//! is lost: when the last roster the link published for its room instance
//! lists it, the link sends its agent that roster without it. The SDK
//! sees that its session is not listed, asks `sfu.callResume`, gets
//! `listed: false`, and rebuilds or ends the call.
//!
//! The link takes requests again only when the service has the executor's
//! state: a leave that got no answer is made there, and a join that has
//! its reply is placed and then resumed. A stream whose resume pass fails is
//! retired: it is closed, and no event of it is published after that.
//!
//! The service side of the same messages is [`serve_message`].

use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex as StdMutex, Weak};
use std::time::{Duration, Instant};

use futures::future::BoxFuture;
use log::{debug, info, warn};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use tokio::sync::{mpsc, oneshot, Notify};

use super::client::{Placements, SfuSessions};
use super::contract::{
    SfuError, SfuEvent, SfuEventSink, SfuNodeStatus, SfuReply, SfuRequest, SfuResult, SfuResume,
    SfuRoomRef, SfuSessionRef,
};
use super::hub::{ConnId, SfuHub};
use super::service::SfuServiceConfig;
use super::statement::{now_ms, SfuAction, SfuSigner, SfuStatement};
use super::types::{SfuRoomRoster, SfuRosterParticipant};

/// How long the executor waits for the reply to one request.
pub const REQUEST_TIMEOUT: Duration = Duration::from_secs(30);

/// A link that stayed open this long was stable: the next pause before the
/// link opens again is the first pause again. After a shorter link the
/// pause doubles.
const STABLE_RUN: Duration = Duration::from_secs(60);

/// Executor to service, one per frame.
#[derive(Debug, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "camelCase")]
pub enum ToService {
    /// The first message to a child process: start the service with this
    /// config. A service that runs already ignores it.
    Start { config: SfuServiceConfig },
    /// One request. The reply has the same `id`.
    Request { id: u64, request: SfuRequest },
}

/// Service to executor, one per frame.
#[derive(Debug, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "camelCase")]
pub enum FromService {
    /// The answer of a child process to [`ToService::Start`]: the node
    /// status of the started service, or why it did not start.
    Started {
        result: Result<SfuNodeStatus, String>,
    },
    /// The result of the request with this `id`.
    Reply { id: u64, result: SfuResult },
    /// One event of the service.
    Event { event: SfuEvent },
}

// ── The service's side ─────────────────────────────────────────────────────

/// What waits to go to one executor, in order. It counts the messages that
/// are not written yet and the requests that have no reply yet, and takes no
/// more once they are `limit`.
#[derive(Clone)]
pub(crate) struct Outbox {
    out: mpsc::UnboundedSender<FromService>,
    backlog: Arc<Backlog>,
}

struct Backlog {
    held: AtomicUsize,
    limit: usize,
    overflow: Notify,
}

impl Outbox {
    /// An outbox and the channel its writer reads. The writer calls
    /// [`Self::done`] for each message it wrote.
    pub(crate) fn new(limit: usize) -> (Outbox, mpsc::UnboundedReceiver<FromService>) {
        let (out, messages) = mpsc::unbounded_channel();
        let backlog = Arc::new(Backlog {
            held: AtomicUsize::new(0),
            limit,
            overflow: Notify::new(),
        });
        (Outbox { out, backlog }, messages)
    }

    /// Count one more message or request. False, and
    /// [`Self::overflowed`] returns, when that passes the limit.
    fn take(&self) -> bool {
        let taken = self.backlog.held.fetch_add(1, Ordering::SeqCst) < self.backlog.limit;
        if !taken {
            self.backlog.overflow.notify_one();
        }
        taken
    }

    pub(crate) fn send(&self, message: FromService) {
        if self.take() {
            let _ = self.out.send(message);
        }
    }

    /// Queue the reply of a request in the place that the request holds.
    fn reply(&self, message: FromService) {
        let _ = self.out.send(message);
    }

    /// A message was written.
    pub(crate) fn done(&self) {
        self.backlog.held.fetch_sub(1, Ordering::SeqCst);
    }

    /// Returns once the limit was passed. A message was lost then, so the
    /// stream is of no more use.
    pub(crate) async fn overflowed(&self) {
        self.backlog.overflow.notified().await
    }
}

/// A sink that sends each event of the service to `out`.
pub(crate) fn event_sink(out: &Outbox) -> SfuEventSink {
    let out = out.clone();
    Arc::new(move |event| out.send(FromService::Event { event }))
}

/// Why a frame is not readable, for logs and replies: the kind of error and
/// where it is. The parser's own message quotes the frame, which can hold a
/// room key or a credential.
pub(crate) fn unreadable(e: &serde_json::Error) -> String {
    format!(
        "{:?} error at line {} column {}",
        e.classify(),
        e.line(),
        e.column()
    )
}

/// Answer one message from the executor at connection `conn` of `hub`. A
/// request runs on a task of its own, so requests run side by side, and its
/// reply goes to `out` after the events it made: `out` carries both. A
/// message that is not readable gets a failure when it has an id; anything
/// else has nobody waiting for it.
pub(crate) fn serve_message(hub: &Arc<SfuHub>, conn: ConnId, message: &[u8], out: &Outbox) {
    match serde_json::from_slice::<ToService>(message) {
        Ok(ToService::Request { id, request }) => {
            if !out.take() {
                return;
            }
            let (hub, out) = (Arc::clone(hub), out.clone());
            tokio::spawn(async move {
                // The executor asks the join gate before it sends the join
                // and again on the reply.
                let result = hub.handle(conn, request, Arc::new(|| true)).await;
                out.reply(FromService::Reply { id, result });
            });
        }
        Ok(ToService::Start { .. }) => {
            warn!("SFU: connection {conn} sent a start message to a running service; ignored")
        }
        Err(e) => {
            let why = unreadable(&e);
            let id = serde_json::from_slice::<serde_json::Value>(message)
                .ok()
                .and_then(|value| value.get("id").and_then(|id| id.as_u64()));
            warn!("SFU: connection {conn} sent an unreadable message (request {id:?}): {why}");
            if let Some(id) = id {
                out.send(FromService::Reply {
                    id,
                    result: Err(SfuError::Failed(format!(
                        "The SFU service could not read the request: {why}"
                    ))),
                });
            }
        }
    }
}

// ── The executor's side ────────────────────────────────────────────────────

/// The room instance `instance` of `service`, as this executor names it to
/// its clients. A service picks its own instance names, and a client takes a
/// roster or data by the instance of its session, so the name is bound to
/// the service that gave it.
pub(crate) fn scoped_instance(service: &str, instance: &str) -> String {
    let mut hash = Sha256::new();
    hash.update(service.as_bytes());
    hash.update([0]);
    hash.update(instance.as_bytes());
    hex::encode(&hash.finalize()[..16])
}

/// One open stream to a service, as channels. Dropping `to_service` closes
/// the stream; `from_service` ends when the stream ends.
pub(crate) struct SfuStream {
    pub to_service: mpsc::UnboundedSender<ToService>,
    pub from_service: mpsc::UnboundedReceiver<FromService>,
}

/// Opens a stream to the service. A service that cannot be reached is
/// [`SfuError::Unreachable`].
pub(crate) type Opener =
    Arc<dyn Fn() -> BoxFuture<'static, Result<SfuStream, SfuError>> + Send + Sync>;

/// The pauses before a lost link opens again.
#[derive(Debug, Clone, Copy)]
pub(crate) struct Backoff {
    pub first: Duration,
    pub max: Duration,
}

type Waiters = HashMap<u64, oneshot::Sender<SfuResult>>;

/// One open stream with the requests that wait for their replies.
struct Open {
    /// `None` once the executor closed the stream.
    to_service: StdMutex<Option<mpsc::UnboundedSender<ToService>>>,
    /// `None` once the stream ended.
    waiting: StdMutex<Option<Waiters>>,
    since: Instant,
    /// Notified when the link gives the stream up ([`Open::retire`]).
    give_up: Notify,
    /// Publishes the stream's events until [`Open::retire`].
    origin: EventOrigin,
}

/// Where an event of a link comes from: one stream, which publishes it only
/// while the link has not given the stream up. An event that waits for a
/// placement ([`Placements::admit`]) keeps its origin.
#[derive(Clone)]
pub(crate) struct EventOrigin {
    /// Set by [`Open::retire`]. Held while an event is published.
    retired: Arc<StdMutex<bool>>,
    publish: SfuEventSink,
}

impl EventOrigin {
    fn new(publish: SfuEventSink) -> EventOrigin {
        EventOrigin {
            retired: Arc::new(StdMutex::new(false)),
            publish,
        }
    }

    /// Publish `event` of `service` to those that `sessions` admits, unless
    /// the stream is retired.
    pub(crate) fn publish(&self, sessions: &SfuSessions, service: &str, event: SfuEvent) {
        self.publish_locked(&mut sessions.lock(), service, event);
    }

    /// [`Self::publish`] for a caller that holds the sessions' state. Events
    /// go out one at a time, in the order of their turns on that state.
    pub(crate) fn publish_locked(&self, state: &mut Placements, service: &str, event: SfuEvent) {
        let retired = self.retired.lock().expect("retired poisoned");
        if *retired {
            return;
        }
        let Some(event) = state.admit(service, &event, self) else {
            debug!(
                "SFU: kept back an event of the SFU service {service}: no agent admitted there takes it now"
            );
            return;
        };
        (self.publish)(event);
    }
}

/// Removes the waiter of a request from its stream when [`Open::answer`]
/// ends, also when the caller drops the future first.
struct WaiterGuard<'a> {
    open: &'a Open,
    id: u64,
}

impl Drop for WaiterGuard<'_> {
    fn drop(&mut self) {
        self.open.take_waiter(self.id);
    }
}

impl Open {
    fn is_open(&self) -> bool {
        self.waiting.lock().expect("waiting poisoned").is_some()
    }

    fn take_waiter(&self, id: u64) -> Option<oneshot::Sender<SfuResult>> {
        self.waiting
            .lock()
            .expect("waiting poisoned")
            .as_mut()
            .and_then(|waiting| waiting.remove(&id))
    }

    async fn request(&self, id: u64, request: SfuRequest, service: &str) -> SfuResult {
        self.answer(id, request, service)
            .await
            .unwrap_or_else(|| Err(ended(service)))
    }

    /// What the service answered to `request`, a timeout included. `None`
    /// when the stream ended before the request was sent or answered. The
    /// waiter goes when this future ends or is dropped.
    async fn answer(&self, id: u64, request: SfuRequest, service: &str) -> Option<SfuResult> {
        let (tx, rx) = oneshot::channel();
        self.waiting
            .lock()
            .expect("waiting poisoned")
            .as_mut()?
            .insert(id, tx);
        let _waiter = WaiterGuard { open: self, id };
        let sent = self
            .to_service
            .lock()
            .expect("to_service poisoned")
            .as_ref()
            .is_some_and(|out| out.send(ToService::Request { id, request }).is_ok());
        if !sent {
            return None;
        }
        match tokio::time::timeout(REQUEST_TIMEOUT, rx).await {
            Ok(reply) => reply.ok(),
            Err(_) => Some(Err(SfuError::Timeout(format!(
                "The SFU service {service} did not answer in time"
            )))),
        }
    }

    /// Close the stream. The reader then sees its end.
    fn close(&self) {
        self.to_service.lock().expect("to_service poisoned").take();
    }

    /// The stream ended: fail every waiting request.
    fn end(&self) {
        self.close();
        // Dropping the waiters fails their requests.
        self.waiting.lock().expect("waiting poisoned").take();
    }

    /// Give the stream up: end it and read no more of it. No event of the
    /// stream is published once this returns.
    fn retire(&self) {
        self.end();
        *self.origin.retired.lock().expect("retired poisoned") = true;
        self.give_up.notify_one();
    }
}

/// The last roster of each room this link carried, so that it can send the
/// roster without a lost session.
#[derive(Default)]
struct Rosters {
    /// Keyed by room and instance.
    rooms: HashMap<(SfuRoomRef, String), Vec<SfuRosterParticipant>>,
    /// The highest revision carried. One sequence covers every room.
    revision: u64,
}

impl Rosters {
    fn note(&mut self, roster: &SfuRoomRoster) {
        self.revision = self.revision.max(roster.revision);
        let room = SfuRoomRef {
            neighbourhood_url: roster.neighbourhood_url.clone(),
            room_name: roster.room_name.clone(),
        };
        let key = (room, roster.room_instance.clone());
        if roster.participants.is_empty() {
            self.rooms.remove(&key);
        } else {
            self.rooms.insert(key, roster.participants.clone());
        }
    }

    /// The roster of `session`'s room without it, newer than every roster
    /// carried, for its agent. `None` when no carried roster lists it.
    fn without(&mut self, session: &SfuSessionRef) -> Option<SfuEvent> {
        // A room's roster arrives before the reply that made the session, so
        // the one that lists it is known.
        let (room_instance, participants) = self
            .rooms
            .iter()
            .find(|((room, _), participants)| {
                *room == session.room
                    && participants
                        .iter()
                        .any(|p| p.participant_id == session.participant_id)
            })
            .map(|((_, instance), participants)| {
                let rest = participants
                    .iter()
                    .filter(|p| p.participant_id != session.participant_id)
                    .cloned()
                    .collect();
                (instance.clone(), rest)
            })?;
        self.revision += 1;
        let roster = SfuRoomRoster {
            neighbourhood_url: session.room.neighbourhood_url.clone(),
            room_name: session.room.room_name.clone(),
            room_instance,
            revision: self.revision,
            participants,
        };
        self.note(&roster);
        Some(SfuEvent::Roster {
            roster,
            recipients: vec![session.agent_did.clone()],
        })
    }
}

/// The executor's link to one SFU service in another process.
pub struct SfuLink {
    /// The service: its URL, or [`super::statement::LOCAL_AUDIENCE`] for the
    /// executor's own child. The audience of the resume statements.
    service: String,
    open: Opener,
    events: SfuEventSink,
    sessions: Arc<SfuSessions>,
    /// Open the link again after a loss even when the executor holds no
    /// session on the service: the executor's own child, which also serves
    /// other executors and its media socket.
    always_open: bool,
    backoff: Backoff,
    /// The next pause before the link opens again.
    pause: StdMutex<Duration>,
    current: tokio::sync::Mutex<Option<Arc<Open>>>,
    /// Set from the loss of a link until the link is open again and has
    /// resumed its sessions: one task opens it meanwhile ([`Self::reopen`]).
    /// A stream ends and this changes under the one lock, so no end of a
    /// stream falls between that task and the next.
    reopening: StdMutex<bool>,
    /// Notified when `reopening` is cleared ([`Self::reopened`]).
    reopened: Notify,
    closed: AtomicBool,
    rosters: StdMutex<Rosters>,
    next_id: AtomicU64,
    /// Counts the streams opened.
    opened: AtomicU64,
}

impl SfuLink {
    /// A link to `service` whose streams come from `open` and whose events
    /// go to `events`. It opens on the first request, or with
    /// [`Self::open_now`].
    pub(crate) fn new(
        service: &str,
        open: Opener,
        events: SfuEventSink,
        sessions: Arc<SfuSessions>,
        always_open: bool,
        backoff: Backoff,
    ) -> Arc<SfuLink> {
        Arc::new(SfuLink {
            service: service.to_string(),
            open,
            events,
            sessions,
            always_open,
            backoff,
            pause: StdMutex::new(backoff.first),
            current: tokio::sync::Mutex::new(None),
            reopening: StdMutex::new(false),
            reopened: Notify::new(),
            closed: AtomicBool::new(false),
            rosters: StdMutex::new(Rosters::default()),
            next_id: AtomicU64::new(1),
            opened: AtomicU64::new(0),
        })
    }

    pub fn service(&self) -> &str {
        &self.service
    }

    #[cfg(test)]
    pub(crate) fn sessions(&self) -> &Arc<SfuSessions> {
        &self.sessions
    }

    /// How many times a stream was opened.
    #[cfg(test)]
    pub(crate) fn opened(&self) -> u64 {
        self.opened.load(Ordering::SeqCst)
    }

    /// Leave `session` on the service. A leave that gets no answer is kept
    /// ([`SfuSessions::depart`]), and the link makes it on its next stream
    /// before it takes requests there. `signer` resumes a session that is not placed.
    pub(crate) async fn leave(
        self: &Arc<Self>,
        session: SfuSessionRef,
        signer: Option<SfuSigner>,
    ) -> SfuResult {
        self.sessions.depart(&self.service, &session, signer);
        let leave = SfuRequest::Leave(session.clone());
        let open = self.connect().await?;
        let id = self.next_id.fetch_add(1, Ordering::Relaxed);
        let Some(result) = open.answer(id, leave, &self.service).await else {
            return Err(ended(&self.service));
        };
        // A timeout does not say that the leave was ever written.
        if !matches!(result, Err(SfuError::Timeout(_))) {
            self.sessions.departed(&self.service, &session);
        }
        // The roster that the leave caused came before the reply, and ended
        // the session's place.
        self.prune();
        result
    }

    /// Send `request` and wait for its reply, opening the link first when
    /// it is not open. An ICE candidate waits for a link that opens again: its
    /// caller sends it once, also right after a join whose stream ended.
    pub async fn request(self: &Arc<Self>, request: SfuRequest) -> SfuResult {
        if matches!(request, SfuRequest::AddIceCandidate(_)) {
            self.reopened().await;
        }
        let open = self.connect().await?;
        let id = self.next_id.fetch_add(1, Ordering::Relaxed);
        let mut reply = open.request(id, request, &self.service).await?;
        match &mut reply {
            SfuReply::Session(joined) => {
                let instance = &mut joined.session.room_instance;
                *instance = scoped_instance(&self.service, instance);
            }
            SfuReply::Resume(resumed) => {
                if let Some(instance) = &mut resumed.room_instance {
                    *instance = scoped_instance(&self.service, instance);
                }
            }
            _ => {}
        }
        Ok(reply)
    }

    /// Open the link now. Fails as a request would.
    pub(crate) async fn open_now(self: &Arc<Self>) -> Result<(), SfuError> {
        self.connect().await.map(|_| ())
    }

    /// The open stream, or a new one. While a lost link is not open again
    /// and has not resumed its sessions, fail at once: the service does not
    /// know them on the new stream before.
    async fn connect(self: &Arc<Self>) -> Result<Arc<Open>, SfuError> {
        let mut current = self.current.lock().await;
        // Not a refusal: the SDK ends a call it rebuilds on a room refusal,
        // and tries again on this.
        if self.is_reopening() || self.closed.load(Ordering::SeqCst) {
            return Err(SfuError::Failed(format!(
                "The link to the SFU service {} is not open: it opens again",
                self.service
            )));
        }
        if let Some(open) = current.as_ref().filter(|open| open.is_open()) {
            return Ok(open.clone());
        }
        let open = self.start_stream().await?;
        *current = Some(open.clone());
        Ok(open)
    }

    pub(crate) fn is_reopening(&self) -> bool {
        *self.reopening.lock().expect("reopening poisoned")
    }

    /// Returns once the link does not open again: at once for a link that was
    /// not lost, and at the latest after [`REQUEST_TIMEOUT`].
    async fn reopened(&self) {
        let reopened = self.reopened.notified();
        tokio::pin!(reopened);
        reopened.as_mut().enable();
        if self.is_reopening() {
            let _ = tokio::time::timeout(REQUEST_TIMEOUT, reopened).await;
        }
    }

    /// Open a stream and read it until it ends.
    async fn start_stream(self: &Arc<Self>) -> Result<Arc<Open>, SfuError> {
        let SfuStream {
            to_service,
            mut from_service,
        } = (self.open)().await?;
        let opened = self.opened.fetch_add(1, Ordering::SeqCst) + 1;
        info!(
            "SFU: link {opened} to the SFU service {} is open",
            self.service
        );
        // What the stream publishes: the roster is noted for
        // [`Rosters::without`] on its way to the sink.
        let publish: SfuEventSink = {
            let link = Arc::downgrade(self);
            Arc::new(move |event| {
                let Some(this) = link.upgrade() else {
                    return;
                };
                if let SfuEvent::Roster { roster, .. } = &event {
                    this.rosters.lock().expect("rosters poisoned").note(roster);
                }
                (this.events)(event);
            })
        };
        let open = Arc::new(Open {
            to_service: StdMutex::new(Some(to_service)),
            waiting: StdMutex::new(Some(HashMap::new())),
            since: Instant::now(),
            give_up: Notify::new(),
            origin: EventOrigin::new(publish),
        });
        let (reader, link) = (open.clone(), Arc::downgrade(self));
        tokio::spawn(async move {
            loop {
                let message = tokio::select! {
                    biased;
                    // A retired stream is not lost: the link replaces it.
                    _ = reader.give_up.notified() => return,
                    message = from_service.recv() => message,
                };
                let Some(message) = message else {
                    break;
                };
                let Some(this) = link.upgrade() else {
                    break;
                };
                this.receive(&reader, message);
            }
            match link.upgrade() {
                Some(this) => this.lost(&reader),
                None => reader.end(),
            }
        });
        Ok(open)
    }

    /// Give a reply to its waiter and an event to the sink.
    fn receive(&self, open: &Open, message: FromService) {
        match message {
            FromService::Reply { id, result } => {
                if let Some(waiter) = open.take_waiter(id) {
                    let _ = waiter.send(result);
                }
            }
            FromService::Event { mut event } => {
                match &mut event {
                    SfuEvent::Data { message, .. } => {
                        message.room_instance =
                            scoped_instance(&self.service, &message.room_instance);
                    }
                    SfuEvent::Roster { roster, .. } => {
                        roster.room_instance =
                            scoped_instance(&self.service, &roster.room_instance);
                    }
                    SfuEvent::Migrate(migrate) => {
                        migrate.room_instance =
                            scoped_instance(&self.service, &migrate.room_instance);
                    }
                    SfuEvent::Renegotiation(_) | SfuEvent::SessionReplaced(_) => {}
                }
                // A roster that leaves a session out and a replacement notice
                // end the session's place, which can leave a room's rosters
                // with no session here.
                let ends = matches!(
                    event,
                    SfuEvent::Roster { .. } | SfuEvent::SessionReplaced(_)
                );
                // The origin drops the event of a stream that was retired
                // after the reader took it.
                open.origin.publish(&self.sessions, &self.service, event);
                if ends {
                    self.prune();
                }
            }
            FromService::Started { .. } => {
                warn!("SFU: the service {} started again; ignored", self.service)
            }
        }
    }

    /// The stream of `open` ended: fail its requests, and open the link
    /// again unless the executor closed it.
    fn lost(self: &Arc<Self>, open: &Open) {
        let start = {
            let mut reopening = self.reopening.lock().expect("reopening poisoned");
            open.end();
            !std::mem::replace(&mut *reopening, true)
        };
        if self.closed.load(Ordering::SeqCst) {
            return;
        }
        warn!("SFU: the link to the SFU service {} ended", self.service);
        if open.since.elapsed() >= STABLE_RUN {
            *self.pause.lock().expect("pause poisoned") = self.backoff.first;
        }
        if start {
            tokio::spawn(Self::reopen(Arc::downgrade(self)));
        }
    }

    /// Open the link again and resume its sessions; after a failure, pause
    /// and try again. Stop when the link is closed, or when it need not
    /// open and the executor holds no session on the service.
    async fn reopen(link: Weak<SfuLink>) {
        loop {
            let pause = {
                let Some(this) = link.upgrade() else {
                    return;
                };
                let mut pause = this.pause.lock().expect("pause poisoned");
                let now = *pause;
                *pause = (now * 2).min(this.backoff.max);
                now
            };
            tokio::time::sleep(pause).await;
            let Some(this) = link.upgrade() else {
                return;
            };
            if this.closed.load(Ordering::SeqCst) {
                return;
            }
            if !this.always_open {
                let mut reopening = this.reopening.lock().expect("reopening poisoned");
                if this.sessions.is_idle(&this.service) {
                    *reopening = false;
                    this.reopened.notify_waiters();
                    return;
                }
            }
            let opened = {
                let mut current = this.current.lock().await;
                match this.start_stream().await {
                    Ok(open) => {
                        *current = Some(open.clone());
                        Ok(open)
                    }
                    Err(e) => Err(e),
                }
            };
            match opened {
                Ok(open) if this.closed.load(Ordering::SeqCst) => {
                    open.end();
                    return;
                }
                Ok(open) => {
                    if this.resume_all(&open).await {
                        return;
                    }
                    open.retire();
                }
                Err(e) => warn!("SFU: {e}; trying again in {pause:?} or more"),
            }
        }
    }

    /// Bring the service behind `open` to the executor's state, then take
    /// requests again: resume every session the executor holds on this
    /// service, and make every leave that got no answer. A session whose
    /// resume the service refuses is lost ([`Self::lose`]). A join or resume
    /// that has its reply and is not placed yet is waited for. False when the
    /// link failed on the way, so the caller tries again.
    async fn resume_all(&self, open: &Open) -> bool {
        // The placed sessions that the service listed on this stream.
        let mut resumed = HashSet::new();
        loop {
            let settled = self.sessions.settled();
            tokio::pin!(settled);
            settled.as_mut().enable();
            for (session, signer, leaving) in self.sessions.to_reconcile(&self.service) {
                if !leaving && resumed.contains(&session) {
                    continue;
                }
                let listed = if resumed.contains(&session) {
                    Ok(true)
                } else {
                    self.resume_one(open, &session, signer).await
                };
                let listed = match listed {
                    Ok(listed) => listed,
                    Err(e) => {
                        warn!(
                            "SFU: resuming session {} failed: {e}",
                            session.participant_id
                        );
                        return false;
                    }
                };
                if !listed {
                    if leaving {
                        self.sessions.departed(&self.service, &session);
                    } else {
                        self.lose(&session);
                    }
                    continue;
                }
                resumed.insert(session.clone());
                // The agent may have left it while the service answered.
                if !self.sessions.is_departing(&self.service, &session) {
                    continue;
                }
                let id = self.next_id.fetch_add(1, Ordering::Relaxed);
                let leave = SfuRequest::Leave(session.clone());
                match open.answer(id, leave, &self.service).await {
                    None | Some(Err(SfuError::Timeout(_))) => return false,
                    Some(Err(e)) => warn!("SFU: leaving a resumed session failed: {e}"),
                    Some(Ok(_)) => {}
                }
                self.sessions.departed(&self.service, &session);
            }
            {
                // Under the lock of `reopening`, so that a leave either is
                // seen here or finds the link ready.
                let mut reopening = self.reopening.lock().expect("reopening poisoned");
                // A stream that ends after this is lost to a new task. One
                // that ended after its last reply is the caller's to replace.
                if !open.is_open() {
                    return false;
                }
                if self.sessions.is_reconciled(&self.service, &resumed) {
                    *reopening = false;
                    self.reopened.notify_waiters();
                    return true;
                }
            }
            if self.sessions.is_pending(&self.service) {
                settled.await;
            }
        }
    }

    /// Resume `session` over `open`: whether the service lists it. A session
    /// that cannot be resumed, or that the service refuses, is not listed.
    async fn resume_one(
        &self,
        open: &Open,
        session: &SfuSessionRef,
        signer: Option<SfuSigner>,
    ) -> Result<bool, SfuError> {
        let proof = signer
            .ok_or_else(|| "no signer".to_string())
            .and_then(|signer| {
                SfuStatement::new(
                    SfuAction::Resume,
                    &session.room,
                    &session.agent_did,
                    &session.participant_id,
                    &self.service,
                )
                .sign(&signer, now_ms())
                .map_err(|e| e.to_string())
            });
        let proof = match proof {
            Ok(proof) => proof,
            Err(e) => {
                warn!("SFU: cannot resume session {}: {e}", session.participant_id);
                return Ok(false);
            }
        };
        let id = self.next_id.fetch_add(1, Ordering::Relaxed);
        let resume = SfuRequest::Resume(SfuResume {
            session: session.clone(),
            proof,
        });
        match open.request(id, resume, &self.service).await {
            Ok(SfuReply::Resume(reply)) => Ok(reply.listed),
            Ok(_) | Err(SfuError::Forbidden(_)) | Err(SfuError::Unauthorized(_)) => Ok(false),
            Err(e) => Err(e),
        }
    }

    /// `session` is gone from the service: forget it, and send its agent the
    /// roster without it, when a roster this link carried lists it
    /// ([`Rosters::without`]).
    fn lose(&self, session: &SfuSessionRef) {
        info!(
            "SFU: session {} is no longer on the SFU service {}",
            session.participant_id, self.service
        );
        // One step, so no prune between the end and the roster drops the
        // roster that the notice needs.
        let roster = {
            let mut state = self.sessions.lock();
            state.unplace(&self.service, session);
            let roster = self
                .rosters
                .lock()
                .expect("rosters poisoned")
                .without(session);
            self.prune_locked(&state);
            roster
        };
        if let Some(roster) = roster {
            (self.events)(roster);
        }
    }

    /// Drop the cached rosters of each room where this executor has no
    /// session on this service and no join or resume in flight: no later
    /// roster of that room may reach this link to clear them.
    pub(crate) fn prune(&self) {
        self.prune_locked(&self.sessions.lock());
    }

    /// [`Self::prune`] under the sessions' state, the lock under which every
    /// roster is noted: a join that begins meanwhile either holds its room
    /// at the check or notes its roster after the drop.
    fn prune_locked(&self, state: &Placements) {
        self.rosters
            .lock()
            .expect("rosters poisoned")
            .rooms
            .retain(|(room, _), _| state.holds_room(&self.service, room));
    }

    /// Close the stream and open no other. The child of a process stops when
    /// its stdin closes.
    #[cfg(test)]
    pub(crate) fn close(&self) {
        self.closed.store(true, Ordering::SeqCst);
        if let Ok(current) = self.current.try_lock() {
            if let Some(open) = current.as_ref() {
                open.end();
            }
        }
    }

    /// Give the open stream up, as a failed resume pass does.
    #[cfg(test)]
    pub(crate) fn retire_now(&self) {
        self.current
            .try_lock()
            .expect("no stream is opening")
            .as_ref()
            .expect("a stream is open")
            .retire();
    }

    /// Close the stream, as if the network dropped it or the child ended.
    #[cfg(test)]
    pub(crate) async fn drop_stream(&self) {
        if let Some(open) = self.current.lock().await.as_ref() {
            open.close();
        }
    }
}

/// The stream tasks hold the open stream, not the link: without this the
/// stream stays open after the link is gone.
impl Drop for SfuLink {
    fn drop(&mut self) {
        self.closed.store(true, Ordering::SeqCst);
        if let Some(open) = self.current.get_mut() {
            open.end();
        }
    }
}

fn ended(service: &str) -> SfuError {
    SfuError::Failed(format!(
        "The link to the SFU service {service} ended before it answered"
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::sfu::client::tests::channel_sink;
    use crate::sfu::hub::RESUME_WINDOW;

    #[tokio::test]
    async fn an_unreadable_request_is_answered_without_quoting_it() {
        let (sink, _events) = channel_sink();
        let hub = SfuHub::for_tests(sink, "ws://service", RESUME_WINDOW).await;
        let (out, mut messages) = Outbox::new(usize::MAX);
        let frame = br#"{"kind":"request","id":7,"request":"a-room-key"}"#;
        // The parser's own message quotes it.
        let parsed = serde_json::from_slice::<ToService>(frame).unwrap_err();
        assert!(parsed.to_string().contains("a-room-key"), "{parsed}");

        serve_message(&hub, 1, frame, &out);

        let Some(FromService::Reply { id: 7, result }) = messages.recv().await else {
            panic!("the request is answered");
        };
        let why = result.unwrap_err().message().to_string();
        assert!(why.contains("could not read"), "{why}");
        assert!(!why.contains("a-room-key"), "{why}");
        hub.service().shutdown().await;
    }

    /// A request holds one place of the outbox from its arrival until its
    /// reply is written: a connection at its limit still gets that reply.
    #[tokio::test]
    async fn a_reply_takes_the_place_of_its_request() {
        let (sink, _events) = channel_sink();
        let hub = SfuHub::for_tests(sink, "ws://service", RESUME_WINDOW).await;
        let (out, mut messages) = Outbox::new(1);
        let frame = serde_json::to_vec(&ToService::Request {
            id: 7,
            request: SfuRequest::ListRooms,
        })
        .unwrap();

        serve_message(&hub, crate::sfu::hub::LOCAL_CONN, &frame, &out);

        tokio::select! {
            biased;
            _ = out.overflowed() => panic!("the reply was dropped"),
            message = messages.recv() => assert!(
                matches!(message, Some(FromService::Reply { id: 7, result: Ok(_) })),
                "{message:?}"
            ),
        }
        hub.service().shutdown().await;
    }

    /// A link to a service that answers every request with `Done(true)`.
    fn answering_link(sink: SfuEventSink, sessions: Arc<SfuSessions>) -> Arc<SfuLink> {
        let open: Opener = Arc::new(|| {
            Box::pin(async {
                let (to_service, mut requests) = mpsc::unbounded_channel();
                let (replies, from_service) = mpsc::unbounded_channel();
                tokio::spawn(async move {
                    while let Some(message) = requests.recv().await {
                        if let ToService::Request { id, .. } = message {
                            let result = Ok(SfuReply::Done(true));
                            let _ = replies.send(FromService::Reply { id, result });
                        }
                    }
                });
                Ok(SfuStream {
                    to_service,
                    from_service,
                })
            })
        });
        let backoff = Backoff {
            first: Duration::from_secs(60),
            max: Duration::from_secs(60),
        };
        SfuLink::new("ws://service", open, sink, sessions, false, backoff)
    }

    fn leak_session(participant_id: &str) -> SfuSessionRef {
        SfuSessionRef {
            room: SfuRoomRef {
                neighbourhood_url: "neighbourhood://link".into(),
                room_name: "leak".into(),
            },
            agent_did: "did:agent".into(),
            participant_id: participant_id.into(),
        }
    }

    fn cached_roster(session: &SfuSessionRef, ids: &[&str]) -> SfuRoomRoster {
        SfuRoomRoster {
            neighbourhood_url: session.room.neighbourhood_url.clone(),
            room_name: session.room.room_name.clone(),
            room_instance: "i1".into(),
            revision: 1,
            participants: ids
                .iter()
                .map(|id| SfuRosterParticipant {
                    agent_did: "did:agent".into(),
                    participant_id: (*id).into(),
                })
                .collect(),
        }
    }

    /// The last local session leaves while another executor's participant
    /// stays: no later roster reaches this link, so its cache must not keep
    /// the room.
    #[tokio::test]
    async fn the_last_local_leave_drops_the_cached_rosters_of_its_room() {
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let (alice, carol) = (leak_session("alice"), leak_session("carol"));
        sessions.place(alice.clone(), "ws://service", "i1", None);
        sessions.place(carol.clone(), "ws://service", "i1", None);
        let link = answering_link(sink, sessions.clone());
        link.rosters
            .lock()
            .unwrap()
            .note(&cached_roster(&alice, &["alice", "carol", "bob"]));

        link.leave(alice.clone(), None).await.unwrap();
        assert_eq!(
            link.rosters.lock().unwrap().rooms.len(),
            1,
            "carol is still here"
        );

        // A join in flight in the room keeps its rosters: the roster it
        // brings is noted under the same lock as the check and the drop.
        sessions.unplace("ws://service", &alice);
        sessions.unplace("ws://service", &carol);
        let transport = crate::sfu::client::SfuTransport::Link(link.clone());
        let joining = sessions.pend_join(&transport, "ws://service", &carol.room, "did:dave");
        link.leave(carol.clone(), None).await.unwrap();
        assert_eq!(
            link.rosters.lock().unwrap().rooms.len(),
            1,
            "a join is in flight there"
        );

        // The join fails: its claim goes, and the rosters with it.
        drop(joining);
        assert!(
            link.rosters.lock().unwrap().rooms.is_empty(),
            "the roster of a room with no local session stayed"
        );

        // The other order: a join that claims the room after a prune notes
        // its roster after it, and keeps it.
        link.prune();
        let joining = sessions.pend_join(&transport, "ws://service", &carol.room, "did:dave");
        link.rosters
            .lock()
            .unwrap()
            .note(&cached_roster(&carol, &["dave", "bob"]));
        link.prune();
        assert_eq!(
            link.rosters.lock().unwrap().rooms.len(),
            1,
            "a join that began after a prune lost its roster"
        );
        drop(joining);
    }

    /// A replacement notice that ends the last session here drops the room's
    /// rosters, and a lost session's agent still gets the roster without it
    /// before its room's rosters go.
    #[tokio::test]
    async fn the_end_of_the_last_session_here_by_replacement_or_loss_drops_its_rosters() {
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let link = answering_link(sink, sessions.clone());
        let stream = link.start_stream().await.unwrap();

        let alice = leak_session("alice");
        sessions.place(alice.clone(), "ws://service", "i1", None);
        link.rosters
            .lock()
            .unwrap()
            .note(&cached_roster(&alice, &["alice", "bob"]));
        let replaced = FromService::Event {
            event: SfuEvent::SessionReplaced(crate::sfu::types::SfuSessionReplaced {
                target_did: alice.agent_did.clone(),
                neighbourhood_url: alice.room.neighbourhood_url.clone(),
                room_name: alice.room.room_name.clone(),
                participant_id: alice.participant_id.clone(),
            }),
        };
        link.receive(&stream, replaced);
        assert!(sessions.service_of(&alice).is_none(), "the notice ended it");
        assert!(
            link.rosters.lock().unwrap().rooms.is_empty(),
            "a replacement left the rosters of a room with no session here"
        );
        while events.try_recv().is_ok() {}

        let carol = leak_session("carol");
        sessions.place(carol.clone(), "ws://service", "i1", None);
        link.rosters
            .lock()
            .unwrap()
            .note(&cached_roster(&carol, &["carol", "bob"]));
        link.lose(&carol);
        match events.try_recv() {
            Ok(SfuEvent::Roster { roster, .. }) => {
                let ids: Vec<_> = roster
                    .participants
                    .iter()
                    .map(|p| p.participant_id.as_str())
                    .collect();
                assert_eq!(ids, ["bob"], "the roster without the lost session");
            }
            other => panic!("the lost session's agent got no roster: {other:?}"),
        }
        assert!(
            link.rosters.lock().unwrap().rooms.is_empty(),
            "a loss left the rosters of a room with no session here"
        );
    }

    /// A caller that drops `answer` (the RPC dispatcher drops the request of
    /// a closed socket) leaves no waiter behind.
    #[tokio::test]
    async fn a_cancelled_request_leaves_no_waiter() {
        use futures::FutureExt;

        let open: Opener = Arc::new(|| {
            Box::pin(async {
                // Never answers.
                let (to_service, requests) = mpsc::unbounded_channel();
                let (replies, from_service) = mpsc::unbounded_channel();
                std::mem::forget((requests, replies));
                Ok(SfuStream {
                    to_service,
                    from_service,
                })
            })
        });
        let backoff = Backoff {
            first: Duration::from_secs(60),
            max: Duration::from_secs(60),
        };
        let (sink, _events) = channel_sink();
        let link = SfuLink::new(
            "ws://service",
            open,
            sink,
            SfuSessions::new(),
            false,
            backoff,
        );
        let stream = link.start_stream().await.unwrap();

        let mut answer = Box::pin(stream.answer(1, SfuRequest::ListRooms, "ws://service"));
        assert!(answer.as_mut().now_or_never().is_none(), "no reply yet");
        assert_eq!(
            stream.waiting.lock().unwrap().as_ref().unwrap().len(),
            1,
            "the request waits"
        );
        drop(answer);

        assert!(
            stream.waiting.lock().unwrap().as_ref().unwrap().is_empty(),
            "the dropped request left its waiter"
        );
    }

    /// The reader may take an event just before the link gives its stream up
    /// and handle it after: nothing of a retired stream is published.
    #[tokio::test]
    async fn an_event_in_flight_when_its_stream_is_retired_is_not_published() {
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let room = SfuRoomRef {
            neighbourhood_url: "neighbourhood://link".into(),
            room_name: "retired".into(),
        };
        let session = SfuSessionRef {
            room: room.clone(),
            agent_did: "did:agent".into(),
            participant_id: "p1".into(),
        };
        sessions.place(session.clone(), "ws://service", "i1", None);
        let open: Opener = Arc::new(|| {
            Box::pin(async {
                let (to_service, _) = mpsc::unbounded_channel();
                let (_, from_service) = mpsc::unbounded_channel();
                Ok(SfuStream {
                    to_service,
                    from_service,
                })
            })
        });
        let backoff = Backoff {
            first: Duration::from_secs(60),
            max: Duration::from_secs(60),
        };
        let link = SfuLink::new("ws://service", open, sink, sessions.clone(), false, backoff);
        let stream = link.start_stream().await.unwrap();
        let replaced = || FromService::Event {
            event: SfuEvent::SessionReplaced(crate::sfu::types::SfuSessionReplaced {
                target_did: session.agent_did.clone(),
                neighbourhood_url: room.neighbourhood_url.clone(),
                room_name: room.room_name.clone(),
                participant_id: session.participant_id.clone(),
            }),
        };

        stream.retire();
        link.receive(&stream, replaced());

        assert!(events.try_recv().is_err(), "a retired stream's event");
        assert!(
            sessions.service_of(&session).is_some(),
            "a retired stream ended a session"
        );
    }
}
