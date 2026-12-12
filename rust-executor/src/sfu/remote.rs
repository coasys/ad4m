//! The executor's link to an SFU service on another executor
//! ([`super::listener`]): an [`SfuLink`] whose stream is one WebSocket to
//! the service's URL, with one message of [`super::link`] in each text
//! frame.
//!
//! The link opens on the first request. When the socket ends, it opens
//! again while the executor holds sessions on the service, and resumes
//! them ([`super::link`]). The service moves each resumed session to the
//! new connection, sends the events it held for it, and sends each roster
//! and pending offer again. A socket that stops answering pings has ended.

use std::sync::Arc;
use std::time::Duration;

use futures::{SinkExt, StreamExt};
use log::warn;
use tokio::sync::mpsc;
use tokio_tungstenite::tungstenite::Message;

use super::client::SfuSessions;
use super::contract::{SfuError, SfuEventSink};
use super::link::{unreadable, Backoff, FromService, Opener, SfuLink, SfuStream, ToService};

/// The pauses before the socket opens again.
pub(crate) const BACKOFF: Backoff = Backoff {
    first: Duration::from_millis(100),
    max: Duration::from_secs(5),
};
/// How long opening the socket may take.
const CONNECT_TIMEOUT: Duration = Duration::from_secs(10);

/// How a socket that was lost without a close is found: the executor pings
/// the service, and takes the socket as lost when nothing, not even a pong,
/// comes from it. The check is the transport's, so a slow request does not
/// end a healthy socket.
#[derive(Debug, Clone, Copy)]
struct Liveness {
    ping_every: Duration,
    silence_limit: Duration,
}

const LIVENESS: Liveness = Liveness {
    ping_every: Duration::from_secs(10),
    silence_limit: Duration::from_secs(30),
};

/// The link to the SFU service at `url`, with its events going to `events`.
/// It opens on the first request.
pub(crate) fn link(url: &str, events: SfuEventSink, sessions: Arc<SfuSessions>) -> Arc<SfuLink> {
    SfuLink::new(url, opener(url), events, sessions, false, BACKOFF)
}

/// Opens a WebSocket to `url`. A socket that does not open is
/// [`SfuError::Unreachable`].
pub(crate) fn opener(url: &str) -> Opener {
    opener_with(url, LIVENESS)
}

fn opener_with(url: &str, liveness: Liveness) -> Opener {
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
            let writer = tokio::spawn(async move {
                let mut ping = tokio::time::interval(liveness.ping_every);
                loop {
                    let message = tokio::select! {
                        message = outgoing.recv() => match message {
                            Some(message) => match serde_json::to_string(&message) {
                                Ok(text) => Message::Text(text.into()),
                                Err(e) => {
                                    warn!("SFU: a message to the SFU service is not JSON: {e}");
                                    continue;
                                }
                            },
                            None => break,
                        },
                        _ = ping.tick() => Message::Ping(Default::default()),
                    };
                    if sender.send(message).await.is_err() {
                        break;
                    }
                }
                let _ = sender.close().await;
            });
            tokio::spawn(async move {
                loop {
                    let next = tokio::select! {
                        _ = incoming.closed() => break,
                        next = tokio::time::timeout(liveness.silence_limit, receiver.next()) => next,
                    };
                    let message = match next {
                        Ok(Some(Ok(message))) => message,
                        Ok(_) => break,
                        Err(_) => {
                            warn!(
                                "SFU: the SFU service sent nothing for {:?}; closing the socket",
                                liveness.silence_limit
                            );
                            break;
                        }
                    };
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
                        Err(e) => warn!(
                            "SFU: an unreadable message from the SFU service: {}",
                            unreadable(&e)
                        ),
                    }
                }
                // The writer may wait on a socket that takes nothing, and
                // nobody reads the replies to what it still holds.
                writer.abort();
            });
            Ok(SfuStream {
                to_service,
                from_service,
            })
        })
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::sfu::contract::{SfuReply, SfuRequest, SfuRoomRef, SfuSessionRef};
    use tokio_tungstenite::WebSocketStream;

    const QUICK: Liveness = Liveness {
        ping_every: Duration::from_millis(50),
        silence_limit: Duration::from_millis(500),
    };

    /// A stream to a server the test plays.
    async fn connected() -> (SfuStream, WebSocketStream<tokio::net::TcpStream>) {
        connected_with(QUICK).await
    }

    async fn connected_with(
        liveness: Liveness,
    ) -> (SfuStream, WebSocketStream<tokio::net::TcpStream>) {
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!("ws://{}", listener.local_addr().unwrap());
        let open = opener_with(&url, liveness);
        let accept = async {
            let (socket, _) = listener.accept().await.unwrap();
            tokio_tungstenite::accept_async(socket).await.unwrap()
        };
        let (stream, server) = tokio::join!(open(), accept);
        (stream.unwrap(), server)
    }

    #[tokio::test]
    async fn a_socket_that_falls_silent_ends_the_stream() {
        // The server never reads, so it answers no ping.
        let (mut stream, _server) = connected().await;
        let ended = tokio::time::timeout(Duration::from_secs(10), async {
            assert!(stream.from_service.recv().await.is_none());
            stream.to_service.closed().await;
        });
        ended.await.expect("both halves end");
    }

    /// A writer that waits on a socket that takes nothing ends with the
    /// stream, not only when the socket falls silent.
    #[tokio::test]
    async fn a_stream_that_the_link_drops_ends_a_blocked_writer() {
        let patient = Liveness {
            ping_every: Duration::from_secs(600),
            silence_limit: Duration::from_secs(600),
        };
        // The server never reads.
        let (stream, _server) = connected_with(patient).await;
        let SfuStream {
            to_service,
            from_service,
        } = stream;
        // More than the socket's buffers hold, so the write cannot finish.
        to_service
            .send(ToService::Request {
                id: 1,
                request: SfuRequest::Leave(SfuSessionRef {
                    room: SfuRoomRef {
                        neighbourhood_url: "neighbourhood://remote".into(),
                        room_name: "r".into(),
                    },
                    agent_did: "did:agent".into(),
                    participant_id: "p".repeat(64 << 20),
                }),
            })
            .unwrap();
        drop(from_service);
        tokio::time::timeout(Duration::from_secs(20), to_service.closed())
            .await
            .expect("the writer ends");
    }

    #[tokio::test]
    async fn an_idle_socket_whose_service_answers_pings_stays_open() {
        let (mut stream, mut server) = connected().await;
        let service = tokio::spawn(async move {
            // More pings than the silence limit holds.
            let mut pings = 0;
            while pings < 15 {
                if matches!(server.next().await.unwrap().unwrap(), Message::Ping(_)) {
                    pings += 1;
                }
            }
            let reply = FromService::Reply {
                id: 1,
                result: Ok(SfuReply::Done(true)),
            };
            let text = serde_json::to_string(&reply).unwrap();
            server.send(Message::Text(text.into())).await.unwrap();
            while server.next().await.is_some() {}
        });
        let reply = stream.from_service.recv().await;
        assert!(
            matches!(reply, Some(FromService::Reply { id: 1, .. })),
            "{reply:?}"
        );
        drop(stream);
        service.await.unwrap();
    }
}
