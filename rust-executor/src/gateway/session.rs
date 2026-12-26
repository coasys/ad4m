//! One client WebSocket and the upstream socket behind it.
//!
//! The gateway connects upstream **before** it accepts the client's upgrade, so a call held
//! past its deadline ends as `429 overloaded` and not as a socket that never answers. After
//! that it relays frames both ways and keeps nothing of them.
//!
//! When the upstream is lost because the instance moved or failed over (EOF, an error, or a
//! close with 1001/1012/1013), the gateway closes the client's socket with 1012 and forgets the
//! route. The SDK reconnects on any such close, sends its event watch again and opens its live
//! queries again (`core/src/apiClient.ts` `_onOpen`, `core/src/perspectives/LiveQuery.ts`
//! `onReconnect`); the new connection is held by the router until the new node is ready, as
//! any other call is.

use super::fanin::Metrics;
use super::router::{HoldReason, NodeRouter, Outcome, Route};
use super::{hop_by_hop, Forward, GatewayError};
use axum::extract::ws::{CloseFrame, Message, WebSocket, WebSocketUpgrade};
use axum::response::Response;
use futures::{SinkExt, StreamExt};
use std::net::SocketAddr;
use std::sync::atomic::Ordering::Relaxed;
use std::sync::Arc;
use std::time::{Duration, Instant};
use tokio::net::TcpStream;
use tokio_tungstenite::tungstenite::client::IntoClientRequest;
use tokio_tungstenite::tungstenite::{self, Message as UpMessage};
use tokio_tungstenite::{MaybeTlsStream, WebSocketStream};

pub(crate) type Upstream = WebSocketStream<MaybeTlsStream<TcpStream>>;

/// The close code that tells a client to connect again: the service restarts.
const CLOSE_RESTART: u16 = 1012;

/// What a session needs of the gateway.
pub struct Dials {
    pub router: Arc<NodeRouter>,
    pub metrics: Arc<Metrics>,
    pub hold_deadline: Duration,
}

fn up_message(m: Message) -> UpMessage {
    match m {
        Message::Text(t) => UpMessage::text(t.as_str()),
        Message::Binary(b) => UpMessage::Binary(b),
        Message::Ping(b) => UpMessage::Ping(b),
        Message::Pong(b) => UpMessage::Pong(b),
        Message::Close(frame) => {
            UpMessage::Close(frame.map(|f| tungstenite::protocol::CloseFrame {
                code: f.code.into(),
                reason: f.reason.as_str().into(),
            }))
        }
    }
}

/// The client's frame for an upstream message; `None` for a frame the client never sees.
fn client_message(m: UpMessage) -> Option<Message> {
    Some(match m {
        UpMessage::Text(t) => Message::Text(t.as_str().into()),
        UpMessage::Binary(b) => Message::Binary(b),
        UpMessage::Ping(b) => Message::Ping(b),
        UpMessage::Pong(b) => Message::Pong(b),
        UpMessage::Close(frame) => Message::Close(frame.map(|f| CloseFrame {
            code: f.code.into(),
            reason: f.reason.as_str().into(),
        })),
        UpMessage::Frame(_) => return None,
    })
}

/// A close the executor sends when it goes away: the instance moves, the node stops, the
/// executor is overloaded. Any other close is the executor's answer to the client.
fn closes_for_a_move(frame: &Option<tungstenite::protocol::CloseFrame>) -> bool {
    use tungstenite::protocol::frame::coding::CloseCode;
    frame.as_ref().is_some_and(|f| {
        matches!(
            f.code,
            CloseCode::Away | CloseCode::Restart | CloseCode::Again
        )
    })
}

/// How long one try of an upstream connection may take before the route is asked for again.
const DIAL_TIMEOUT: Duration = Duration::from_secs(10);

/// The limits of a socket this process dials to an executor. An executor sends a reply (a query
/// of every link of a large perspective) as one frame, so the library default of 16 MiB per
/// frame ends the socket on a reply of about 60 MB, and the caller gets no answer.
pub(crate) fn dial_config() -> tungstenite::protocol::WebSocketConfig {
    tungstenite::protocol::WebSocketConfig::default()
        .max_message_size(Some(256 * 1024 * 1024))
        .max_frame_size(Some(256 * 1024 * 1024))
}

/// One try of a connection on `route`: the same path, query and headers the client sent.
pub(crate) async fn connect_once(
    route: &Route,
    forward: &Forward,
    peer: SocketAddr,
) -> Outcome<Result<(Upstream, Route), String>> {
    let base = route.proxy_url.replacen("http", "ws", 1);
    let url = format!("{base}/t/{}{}", forward.tenant, forward.path_and_query);
    let mut request = match url.as_str().into_client_request() {
        Ok(request) => request,
        Err(e) => return Outcome::Done(Err(e.to_string())),
    };
    for (name, value) in &forward.headers {
        if hop_by_hop(name) || name.as_str().starts_with("sec-websocket-") {
            continue;
        }
        request.headers_mut().append(name.clone(), value.clone());
    }
    if let Ok(ip) = peer.ip().to_string().parse() {
        request.headers_mut().insert("x-forwarded-for", ip);
    }
    // A node that accepts the connection and never answers (stopped, or cut off) must not hold
    // the call to its deadline on a route the directory has replaced: the retry asks again.
    let Ok(connected) = tokio::time::timeout(
        DIAL_TIMEOUT,
        tokio_tungstenite::connect_async_with_config(request, Some(dial_config()), false),
    )
    .await
    else {
        return Outcome::Retry(HoldReason::FailedOver);
    };
    match connected {
        Ok((ws, _)) => Outcome::Done(Ok((ws, route.clone()))),
        Err(tungstenite::Error::Http(response))
            if matches!(response.status().as_u16(), 421 | 410) =>
        {
            Outcome::Retry(HoldReason::Moving)
        }
        Err(tungstenite::Error::Io(_)) => Outcome::Retry(HoldReason::FailedOver),
        Err(e) => Outcome::Done(Err(e.to_string())),
    }
}

async fn dial(
    dials: &Dials,
    forward: &Forward,
    peer: SocketAddr,
) -> Result<(Upstream, Route), GatewayError> {
    let deadline = Instant::now() + dials.hold_deadline;
    dials
        .router
        .run(&forward.tenant, deadline, |route| {
            let forward = forward.clone();
            async move { connect_once(&route, &forward, peer).await }
        })
        .await?
        .map_err(|e| GatewayError::Failed(format!("the node's socket: {e}")))
}

/// Connects upstream, then accepts the client's upgrade and relays.
pub(crate) async fn open(
    ws: WebSocketUpgrade,
    dials: Dials,
    forward: Forward,
    peer: SocketAddr,
) -> Response {
    let (upstream, route) = match dial(&dials, &forward, peer).await {
        Ok(up) => up,
        Err(e) => return axum::response::IntoResponse::into_response(e),
    };
    ws.on_upgrade(move |socket| relay(socket, upstream, route, dials, forward))
}

struct OpenGuard(Arc<Metrics>);

impl Drop for OpenGuard {
    fn drop(&mut self) {
        self.0.connections_open.fetch_sub(1, Relaxed);
    }
}

enum Event {
    Client(Option<Result<Message, axum::Error>>),
    Upstream(Option<Result<UpMessage, tungstenite::Error>>),
}

async fn relay(
    socket: WebSocket,
    upstream: Upstream,
    route: Route,
    dials: Dials,
    forward: Forward,
) {
    dials.metrics.connections_open.fetch_add(1, Relaxed);
    dials.metrics.connections_total.fetch_add(1, Relaxed);
    let _open = OpenGuard(dials.metrics.clone());
    let (mut client_tx, mut client_rx) = socket.split();
    let (mut up_tx, mut up_rx) = upstream.split();
    loop {
        let event = tokio::select! {
            m = client_rx.next() => Event::Client(m),
            m = up_rx.next() => Event::Upstream(m),
        };
        let lost = match event {
            Event::Client(None) | Event::Client(Some(Err(_))) => {
                let _ = up_tx.close().await;
                return;
            }
            Event::Client(Some(Ok(message))) => {
                let closing = matches!(message, Message::Close(_));
                let sent = up_tx.send(up_message(message)).await;
                if closing {
                    let _ = up_tx.close().await;
                    return;
                }
                sent.is_err()
            }
            Event::Upstream(Some(Ok(message))) => {
                if matches!(&message, UpMessage::Close(f) if closes_for_a_move(f)) {
                    true
                } else {
                    let closing = matches!(message, UpMessage::Close(_));
                    if let Some(out) = client_message(message) {
                        if client_tx.send(out).await.is_err() {
                            let _ = up_tx.close().await;
                            return;
                        }
                    }
                    if closing {
                        return;
                    }
                    false
                }
            }
            Event::Upstream(None) | Event::Upstream(Some(Err(_))) => true,
        };
        if lost {
            dials.router.invalidate(&forward.tenant, &route);
            let _ = client_tx
                .send(Message::Close(Some(CloseFrame {
                    code: CLOSE_RESTART,
                    reason: "the instance moved, reconnect".into(),
                })))
                .await;
            return;
        }
    }
}
