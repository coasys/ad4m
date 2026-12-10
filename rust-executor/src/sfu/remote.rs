//! The executor's link to an SFU service on another executor
//! ([`super::listener`]): an [`SfuLink`] whose stream is one WebSocket to
//! the service's URL, with one message of [`super::link`] in each text
//! frame.
//!
//! The link opens on the first request. When the socket ends, it opens
//! again while the executor holds sessions on the service, and resumes
//! them ([`super::link`]). The service moves each resumed session to the
//! new connection, sends the events it held for it, and sends each roster
//! and pending offer again.

use std::sync::Arc;
use std::time::Duration;

use futures::{SinkExt, StreamExt};
use log::warn;
use tokio::sync::mpsc;
use tokio_tungstenite::tungstenite::Message;

use super::client::SfuSessions;
use super::contract::{SfuError, SfuEventSink};
use super::link::{Backoff, FromService, Opener, SfuLink, SfuStream, ToService};

/// The pauses before the socket opens again.
const BACKOFF: Backoff = Backoff {
    first: Duration::from_millis(100),
    max: Duration::from_secs(5),
};
/// How long opening the socket may take.
const CONNECT_TIMEOUT: Duration = Duration::from_secs(10);

/// The link to the SFU service at `url`, with its events going to `events`.
/// It opens on the first request.
pub(crate) fn link(url: &str, events: SfuEventSink, sessions: Arc<SfuSessions>) -> Arc<SfuLink> {
    SfuLink::new(url, opener(url), events, sessions, false, BACKOFF)
}

/// Opens a WebSocket to `url`. A socket that does not open is
/// [`SfuError::Unreachable`].
fn opener(url: &str) -> Opener {
    let url = url.to_string();
    Arc::new(move || {
        let url = url.clone();
        Box::pin(async move {
            let unreachable = |why: String| {
                SfuError::Unreachable(format!("The SFU service at {url} is not reachable: {why}"))
            };
            let (socket, _) =
                tokio::time::timeout(CONNECT_TIMEOUT, tokio_tungstenite::connect_async(&url))
                    .await
                    .map_err(|_| unreachable("the connection timed out".into()))?
                    .map_err(|e| unreachable(e.to_string()))?;
            let (mut sender, mut receiver) = socket.split();
            let (to_service, mut outgoing) = mpsc::unbounded_channel::<ToService>();
            let (incoming, from_service) = mpsc::unbounded_channel::<FromService>();
            tokio::spawn(async move {
                while let Some(message) = outgoing.recv().await {
                    let Ok(text) = serde_json::to_string(&message) else {
                        continue;
                    };
                    if sender.send(Message::Text(text.into())).await.is_err() {
                        break;
                    }
                }
                let _ = sender.close().await;
            });
            tokio::spawn(async move {
                while let Some(Ok(message)) = receiver.next().await {
                    let text = match message {
                        Message::Text(text) => text,
                        Message::Close(_) => break,
                        _ => continue,
                    };
                    match serde_json::from_str::<FromService>(&text) {
                        Ok(message) => {
                            if incoming.send(message).is_err() {
                                break;
                            }
                        }
                        Err(e) => warn!("SFU: an unreadable message from the SFU service: {e}"),
                    }
                }
            });
            Ok(SfuStream {
                to_service,
                from_service,
            })
        })
    })
}
