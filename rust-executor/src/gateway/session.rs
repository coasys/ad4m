//! One client WebSocket and the upstream socket behind it.
//!
//! The gateway connects upstream **before** it accepts the client's upgrade, so a call held
//! past its deadline ends as `429 overloaded` and not as a socket that never answers. After
//! that it relays frames both ways and keeps what it needs to rebuild the upstream:
//! the last `events.watch` and the live queries (`perspective.subscribe`) that were answered.
//!
//! When the upstream is lost because the tenant moved or failed over (EOF, an error, or a close
//! with 1001/1012/1013), the session fails the calls in flight with a 503 error frame, asks the
//! router for the tenant's new node, opens a new upstream and replays the watch and the live
//! queries. The replies to the replay are swallowed (the client never asked for them); the
//! client gets the `lagged` frame of the events socket, which tells a client to resync its live
//! queries. The client's socket stays open. When no node is ready within the hold deadline the
//! client socket closes with 1013.

use super::fanin::Metrics;
use super::router::{HoldReason, NodeRouter, Outcome, Route};
use super::{hop_by_hop, Forward, GatewayError};
use axum::extract::ws::{CloseFrame, Message, WebSocket, WebSocketUpgrade};
use axum::response::Response;
use futures::{SinkExt, StreamExt};
use serde_json::{json, Value};
use std::collections::{HashMap, HashSet};
use std::net::SocketAddr;
use std::sync::atomic::Ordering::Relaxed;
use std::sync::Arc;
use std::time::{Duration, Instant};
use tokio::net::TcpStream;
use tokio_tungstenite::tungstenite::client::IntoClientRequest;
use tokio_tungstenite::tungstenite::{self, Message as UpMessage};
use tokio_tungstenite::{MaybeTlsStream, WebSocketStream};

type Upstream = WebSocketStream<MaybeTlsStream<TcpStream>>;
type UpSink = futures::stream::SplitSink<Upstream, UpMessage>;
type UpStream = futures::stream::SplitStream<Upstream>;

/// What a session needs of the gateway.
pub struct Dials {
    pub router: Arc<NodeRouter>,
    pub metrics: Arc<Metrics>,
    pub hold_deadline: Duration,
}

/// A live query the client opened, as `perspective.subscribe` took it.
#[derive(Debug, Clone, PartialEq)]
pub struct LiveQuery {
    pub subscription_id: String,
    pub params: Value,
}

/// What the gateway knows of one client connection.
#[derive(Debug, Clone)]
pub struct GatewaySession {
    pub conn: u64,
    pub tenant: String,
    pub node: String,
    pub epoch: u64,
    /// The `params` of the last `events.watch` that was answered.
    pub event_filter: Option<Value>,
    pub live_queries: Vec<LiveQuery>,
}

/// A request of the client that the session waits the reply of.
enum Pending {
    Watch(Value),
    Unwatch,
    Subscribe(LiveQuery),
    Dispose(String),
    Other,
}

struct Tracker {
    session: GatewaySession,
    /// Requests sent upstream and not yet answered, by their `id`.
    in_flight: HashMap<String, Pending>,
    /// Ids of the frames the gateway sent itself to rebuild the upstream.
    replaying: HashSet<String>,
    replay_seq: u64,
}

impl Tracker {
    /// Notes a request frame of the client.
    fn request(&mut self, text: &str) {
        let Ok(frame) = serde_json::from_str::<Value>(text) else {
            return;
        };
        let (Some(id), Some(kind)) = (
            frame.get("id").and_then(Value::as_str),
            frame.get("type").and_then(Value::as_str),
        ) else {
            return;
        };
        let params = frame.get("params").cloned().unwrap_or(Value::Null);
        let pending = match kind {
            "events.watch" => Pending::Watch(params),
            "events.unwatch" => Pending::Unwatch,
            "perspective.subscribe" => match params.get("subscriptionId").and_then(Value::as_str) {
                Some(sub) => Pending::Subscribe(LiveQuery {
                    subscription_id: sub.to_string(),
                    params,
                }),
                None => Pending::Other,
            },
            "perspective.disposeQuery" => {
                match params.get("subscriptionId").and_then(Value::as_str) {
                    Some(sub) => Pending::Dispose(sub.to_string()),
                    None => Pending::Other,
                }
            }
            _ => Pending::Other,
        };
        self.in_flight.insert(id.to_string(), pending);
    }

    /// Notes a reply frame of the upstream. `true`: the gateway asked for it, drop it.
    fn reply(&mut self, text: &str) -> bool {
        let Ok(frame) = serde_json::from_str::<Value>(text) else {
            return false;
        };
        let Some(id) = frame.get("id").and_then(Value::as_str) else {
            return false;
        };
        if self.replaying.remove(id) {
            if frame.get("error").is_some() {
                log::warn!(
                    "gateway: replay {id} for {} was refused: {frame}",
                    self.session.tenant
                );
            }
            return true;
        }
        let Some(pending) = self.in_flight.remove(id) else {
            return false;
        };
        if frame.get("error").is_some() {
            return false;
        }
        let s = &mut self.session;
        match pending {
            Pending::Watch(params) => s.event_filter = Some(params),
            Pending::Unwatch => s.event_filter = None,
            Pending::Subscribe(q) => {
                s.live_queries
                    .retain(|l| l.subscription_id != q.subscription_id);
                s.live_queries.push(q);
            }
            Pending::Dispose(sub) => s.live_queries.retain(|l| l.subscription_id != sub),
            Pending::Other => {}
        }
        false
    }

    /// The frames that rebuild the upstream, with their ids noted as replays.
    fn replay_frames(&mut self) -> Vec<String> {
        let mut frames = Vec::new();
        let mut next = |kind: &str, params: Value, this: &mut Tracker| {
            this.replay_seq += 1;
            let id = format!("gw-replay-{}", this.replay_seq);
            this.replaying.insert(id.clone());
            frames.push(json!({"id": id, "type": kind, "params": params}).to_string());
        };
        if let Some(filter) = self.session.event_filter.clone() {
            next("events.watch", filter, self);
        }
        for q in self.session.live_queries.clone() {
            next("perspective.subscribe", q.params, self);
        }
        frames
    }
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

/// A close the executor sends when it goes away: the tenant moves, the node stops, the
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

/// One try of a connection on `route`: the same path, query and headers the client sent, minus
/// the platform token.
async fn connect_once(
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
    let Ok(connected) =
        tokio::time::timeout(DIAL_TIMEOUT, tokio_tungstenite::connect_async(request)).await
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
    conn: u64,
    forward: Forward,
    peer: SocketAddr,
) -> Response {
    let (upstream, route) = match dial(&dials, &forward, peer).await {
        Ok(up) => up,
        Err(e) => return axum::response::IntoResponse::into_response(e),
    };
    ws.on_upgrade(move |socket| relay(socket, upstream, route, dials, conn, forward, peer))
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
    conn: u64,
    forward: Forward,
    peer: SocketAddr,
) {
    dials.metrics.connections_open.fetch_add(1, Relaxed);
    dials.metrics.connections_total.fetch_add(1, Relaxed);
    let _open = OpenGuard(dials.metrics.clone());
    let mut tracker = Tracker {
        session: GatewaySession {
            conn,
            tenant: forward.tenant.clone(),
            node: route.node.clone(),
            epoch: route.epoch,
            event_filter: None,
            live_queries: Vec::new(),
        },
        in_flight: HashMap::new(),
        replaying: HashSet::new(),
        replay_seq: 0,
    };
    let mut route = route;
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
                if let Message::Text(text) = &message {
                    tracker.request(text.as_str());
                }
                let closing = matches!(message, Message::Close(_));
                let sent = up_tx.send(up_message(message)).await;
                if closing {
                    let _ = up_tx.close().await;
                    return;
                }
                sent.is_err()
            }
            Event::Upstream(Some(Ok(message))) => {
                let moved = matches!(&message, UpMessage::Close(f) if closes_for_a_move(f));
                let closing = matches!(message, UpMessage::Close(_));
                let swallow = match &message {
                    UpMessage::Text(text) => tracker.reply(text.as_str()),
                    _ => false,
                };
                if moved {
                    true
                } else {
                    if !swallow {
                        if let Some(out) = client_message(message) {
                            if client_tx.send(out).await.is_err() {
                                let _ = up_tx.close().await;
                                return;
                            }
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
        if !lost {
            continue;
        }
        let started = Instant::now();
        // Calls in flight cannot be answered by the new node: tell the client now.
        for (id, _) in tracker.in_flight.drain() {
            let frame = json!({"id": id, "error": {"code": 503,
                "message": "the tenant moved while the call was in flight; send it again"}});
            let _ = client_tx
                .send(Message::Text(frame.to_string().as_str().into()))
                .await;
        }
        tracker.replaying.clear();
        dials.router.invalidate(&forward.tenant, &route);
        match reconnect(&dials, &forward, peer, &mut tracker, &mut client_tx).await {
            Ok((tx, rx, new_route)) => {
                (up_tx, up_rx, route) = (tx, rx, new_route);
                tracker.session.node = route.node.clone();
                tracker.session.epoch = route.epoch;
                dials
                    .metrics
                    .resubscribed(started.elapsed().as_millis() as u64);
            }
            Err(why) => {
                log::warn!(
                    "gateway: conn {conn} of {} cannot resume: {why}",
                    forward.tenant
                );
                let _ = client_tx
                    .send(Message::Close(Some(CloseFrame {
                        code: 1013,
                        reason: "the tenant is not available, reconnect".into(),
                    })))
                    .await;
                return;
            }
        }
    }
}

/// A new upstream on the tenant's new node with the watch and the live queries replayed.
async fn reconnect(
    dials: &Dials,
    forward: &Forward,
    peer: SocketAddr,
    tracker: &mut Tracker,
    client_tx: &mut futures::stream::SplitSink<WebSocket, Message>,
) -> Result<(UpSink, UpStream, Route), String> {
    let deadline = Instant::now() + dials.hold_deadline;
    let (upstream, route) = dials
        .router
        .run(&forward.tenant, deadline, |route| {
            let forward = forward.clone();
            async move { connect_once(&route, &forward, peer).await }
        })
        .await
        .map_err(|e| e.to_string())?
        .map_err(|e| e.to_string())?;
    let (mut tx, mut rx) = upstream.split();
    let frames = tracker.replay_frames();
    let replayed = !tracker.session.live_queries.is_empty();
    for frame in frames {
        tx.send(UpMessage::text(frame))
            .await
            .map_err(|e| e.to_string())?;
    }
    // Wait for the replies; events that come meanwhile still go to the client.
    while !tracker.replaying.is_empty() {
        let next = tokio::time::timeout_at(deadline.into(), rx.next())
            .await
            .map_err(|_| "the replay was not answered in time".to_string())?;
        match next {
            Some(Ok(UpMessage::Text(text))) => {
                if !tracker.reply(text.as_str()) {
                    client_tx
                        .send(Message::Text(text.as_str().into()))
                        .await
                        .map_err(|e| e.to_string())?;
                }
            }
            Some(Ok(_)) => {}
            Some(Err(e)) => return Err(e.to_string()),
            None => return Err("the new node closed during the replay".into()),
        }
    }
    if replayed {
        client_tx
            .send(Message::Text(
                crate::api::events_ws::QUERY_UPDATES_LAGGED.into(),
            ))
            .await
            .map_err(|e| e.to_string())?;
    }
    Ok((tx, rx, route))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tracker() -> Tracker {
        Tracker {
            session: GatewaySession {
                conn: 1,
                tenant: "acme".into(),
                node: "n1".into(),
                epoch: 1,
                event_filter: None,
                live_queries: Vec::new(),
            },
            in_flight: HashMap::new(),
            replaying: HashSet::new(),
            replay_seq: 0,
        }
    }

    #[test]
    fn a_watch_and_a_live_query_are_kept_once_answered_and_dropped_when_disposed() {
        let mut t = tracker();
        t.request(r#"{"id":"1","type":"events.watch","params":{"link-added":null}}"#);
        assert_eq!(t.session.event_filter, None, "not before the reply");
        assert!(!t.reply(r#"{"id":"1","result":null}"#));
        assert_eq!(t.session.event_filter, Some(json!({"link-added": null})));

        t.request(r#"{"id":"2","type":"perspective.subscribe","params":{"uuid":"p","subscriptionId":"s1","sparql":"x"}}"#);
        t.request(r#"{"id":"3","type":"perspective.subscribe","params":{"uuid":"p","subscriptionId":"s2","sparql":"y"}}"#);
        assert!(!t.reply(r#"{"id":"2","result":[]}"#));
        assert!(!t.reply(r#"{"id":"3","error":{"code":400,"message":"bad"}}"#));
        assert_eq!(
            t.session.live_queries.len(),
            1,
            "a refused subscribe is not kept"
        );

        t.request(r#"{"id":"4","type":"perspective.disposeQuery","params":{"uuid":"p","subscriptionId":"s1"}}"#);
        t.reply(r#"{"id":"4","result":true}"#);
        assert!(t.session.live_queries.is_empty());

        t.request(r#"{"id":"5","type":"events.unwatch","params":null}"#);
        t.reply(r#"{"id":"5","result":null}"#);
        assert_eq!(t.session.event_filter, None);
    }

    #[test]
    fn replay_frames_carry_the_kept_state_and_their_replies_are_swallowed() {
        let mut t = tracker();
        t.session.event_filter = Some(json!({"link-added": ["p"]}));
        t.session.live_queries.push(LiveQuery {
            subscription_id: "s1".into(),
            params: json!({"uuid": "p", "subscriptionId": "s1", "sparql": "x"}),
        });
        let frames = t.replay_frames();
        assert_eq!(frames.len(), 2);
        let first: Value = serde_json::from_str(&frames[0]).unwrap();
        assert_eq!(first["type"], "events.watch");
        assert_eq!(first["params"], json!({"link-added": ["p"]}));
        assert!(t.reply(r#"{"id":"gw-replay-1","result":null}"#));
        assert!(t.reply(r#"{"id":"gw-replay-2","result":[]}"#));
        assert!(t.replaying.is_empty());
        assert!(
            !t.reply(r#"{"id":"gw-replay-1","result":null}"#),
            "a reply is swallowed once"
        );
    }
}
