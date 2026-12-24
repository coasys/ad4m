//! WebSocket RPC endpoint: GET /api/v1/ws
//!
//! Single WebSocket connection per client. Auth happens once on connection
//! upgrade (token in query param). All SDK operations are dispatched directly
//! to handler functions — no HTTP proxy layer.
//!
//! **Request:**  `{ "id": "<correlation-id>", "type": "<operation>", "params": {...} }`
//! **Response:** `{ "id": "<correlation-id>", "result": ... }` or
//!               `{ "id": "<correlation-id>", "error": { "code": N, "message": "...", "data"?: ... } }`
//! **Events:**   `{ "type": "<event-type>", ...payload }` (no `id`)

use axum::{
    extract::{
        ws::{CloseFrame, Message, WebSocket, WebSocketUpgrade},
        Query, State,
    },
    response::IntoResponse,
};
use futures::stream::StreamExt;
use serde::Deserialize;
use std::net::IpAddr;
use std::sync::Arc;
use std::time::Duration;
use tokio::sync::mpsc;
use tokio::time::Instant;
use tokio_util::sync::CancellationToken;

use crate::agent::capabilities::*;
use crate::agent::session::AuthError;
use crate::secret::Secret;
use crate::types::RequestContext;

use super::auth::AppState;
#[cfg(test)]
use super::rpc_session::PONG;
use super::rpc_session::{caller_label, serve, ConnStats, Connection, Written};
use super::ws_handler::HandlerMap;

// ── Auth query param ────────────────────────────────────────────────────────
#[derive(Deserialize, Default)]
pub struct WsAuthQuery {
    token: Option<String>,
}

// ── Entry point ─────────────────────────────────────────────────────────────

/// Socket peer recorded by `into_make_service_with_connect_info`.
///
/// `Option<ConnectInfo<_>>` is not an extractor (`ConnectInfo` rejects when the
/// extension is missing). `Extension` is optional, so a listener that did not record
/// a peer yields `None` instead of rejecting the upgrade.
type PeerExtension = axum::extract::Extension<axum::extract::ConnectInfo<std::net::SocketAddr>>;

/// Axum handler for the `/api/v1/ws` upgrade.
///
/// The `HandlerMap` is built once at server startup and shared via `Arc`.
pub async fn ws_rpc(
    ws: WebSocketUpgrade,
    State(state): State<AppState>,
    Query(query): Query<WsAuthQuery>,
    axum::extract::Extension(handler_map): axum::extract::Extension<Arc<HandlerMap>>,
    reach: ListenerReach,
    headers: axum::http::HeaderMap,
    connect: Option<PeerExtension>,
) -> impl IntoResponse {
    let origin = crate::call_diag::model::bounded(
        headers
            .get("origin")
            .and_then(|v| v.to_str().ok())
            .unwrap_or("-"),
        512,
    );
    let header_origin = headers
        .get("origin")
        .and_then(|v| v.to_str().ok())
        .map(str::to_string);
    let token = query.token.unwrap_or_default();
    // The socket's own peer: `user.sessionChallenge` budgets by it.
    let peer = connect.as_ref().map(|info| info.0 .0.ip());
    let remote = match connect {
        Some(axum::extract::Extension(axum::extract::ConnectInfo(peer))) => {
            client_ip(peer, &headers, &trusted_proxies_from_env())
        }
        // No socket peer: a forwarding header has nothing to be checked against.
        None => "-".to_string(),
    };
    let client = (remote != "-").then(|| remote.clone());
    match connection_context(&token, &state.admin_credential, reach, peer, client)
        .map(|ctx| with_origin(ctx, header_origin))
    {
        Ok(ctx) => ws.on_upgrade(move |socket| handle_ws(socket, handler_map, ctx, remote, origin)),
        Err(e) => {
            let code = e.close_code();
            ws.on_upgrade(move |socket| close_refused(socket, code, e.to_string()))
        }
    }
}

/// Address for the `ip` field of a socket's open and close lines.
///
/// The socket peer is that address. A loopback peer, or a peer listed in `trusted`
/// (`AD4M_TRUSTED_PROXIES`, comma-separated IP addresses), may name the client with
/// `X-Forwarded-For` or `X-Real-IP`. The value used is the last `X-Forwarded-For` entry,
/// else `X-Real-IP`, and only when that value is a single IP address. A missing or
/// malformed header leaves the socket peer.
fn client_ip(
    peer: std::net::SocketAddr,
    headers: &axum::http::HeaderMap,
    trusted: &[std::net::IpAddr],
) -> String {
    if is_proxy_peer(peer.ip(), trusted) {
        if let Some(ip) = forwarding_ip(headers) {
            return ip.to_string();
        }
    }
    peer.ip().to_canonical().to_string()
}

fn is_proxy_peer(peer: std::net::IpAddr, trusted: &[std::net::IpAddr]) -> bool {
    let peer = peer.to_canonical();
    peer.is_loopback() || trusted.iter().any(|ip| ip.to_canonical() == peer)
}

/// The last `X-Forwarded-For` entry when that header is present, else `X-Real-IP`.
/// `None` when the chosen header is absent or not one IP address.
fn forwarding_ip(headers: &axum::http::HeaderMap) -> Option<std::net::IpAddr> {
    if let Some(value) = headers.get("x-forwarded-for").and_then(|v| v.to_str().ok()) {
        return last_ip(value);
    }
    // One address. A list or any other extra text is not that address.
    headers
        .get("x-real-ip")
        .and_then(|v| v.to_str().ok())
        .and_then(parse_ip)
}

fn last_ip(value: &str) -> Option<std::net::IpAddr> {
    value.split(',').next_back().and_then(parse_ip)
}

fn parse_ip(value: &str) -> Option<std::net::IpAddr> {
    let value = value.trim();
    if value.is_empty() {
        None
    } else {
        value.parse().ok()
    }
}

/// `AD4M_TRUSTED_PROXIES`: comma-separated IP addresses. Anything that is not an IP is skipped.
fn trusted_proxies_from_env() -> Vec<std::net::IpAddr> {
    match std::env::var("AD4M_TRUSTED_PROXIES") {
        Ok(spec) => parse_trusted_proxies(&spec),
        Err(_) => Vec::new(),
    }
}

fn parse_trusted_proxies(spec: &str) -> Vec<std::net::IpAddr> {
    spec.split(',').filter_map(parse_ip).collect()
}

/// `ctx` with the `Origin` header its connection opened with (`user.redeemCode` checks it).
fn with_origin(ctx: Arc<RequestContext>, origin: Option<String>) -> Arc<RequestContext> {
    let mut ctx = Arc::unwrap_or_clone(ctx);
    ctx.origin = origin;
    Arc::new(ctx)
}

/// The context a connection keeps for its lifetime. Its session's `check` runs again on
/// every request and event. The dispatcher clones the context and injects a fresh
/// `cancel_token` per request.
///
/// Fails for a token that opens no session (invalid, expired, revoked, or a user whose DID
/// does not load): the socket then closes at once with [`CLOSE_TOKEN_ENDED`].
fn connection_context(
    token: &str,
    admin_credential: &Option<Secret>,
    reach: ListenerReach,
    peer: Option<IpAddr>,
    client_ip: Option<String>,
) -> Result<Arc<RequestContext>, AuthError> {
    let mut ctx = RequestContext::open(token, admin_credential, reach)?;
    // Live queries opened on this connection belong to it and end when it closes.
    ctx.connection_id = Some(uuid::Uuid::new_v4().to_string());
    ctx.peer = peer;
    ctx.client_ip = client_ip;
    Ok(Arc::new(ctx))
}

/// Close code for a connection whose token opens no session or stopped working (RFC 6455
/// "policy violation"). Clients read it as "log in again".
pub(crate) const CLOSE_TOKEN_ENDED: u16 = 1008;

/// The close frame of a session whose token stopped working: expired, or revoked by id,
/// by `user.logout` or by `user.revokeAllSessions`. Every socket sends the same frame,
/// so clients handle each case alike.
pub(crate) fn token_ended_frame() -> CloseFrame {
    CloseFrame {
        code: CLOSE_TOKEN_ENDED,
        reason: super::rpc_session::TOKEN_ENDED_REASON.into(),
    }
}

/// How long a connection whose token stopped working still waits for the replies of calls
/// in flight before it closes. The call that ended the session (`user.logout`) gets its
/// reply this way. A refused socket ([`close_refused`]) waits as long, at most, for the
/// client's close.
const REPLY_GRACE: std::time::Duration = std::time::Duration::from_secs(1);

/// Close code for a connection refused because the executor's wallet is locked (RFC 6455 "try
/// again later"). Clients keep their token and reconnect.
pub(crate) const CLOSE_TRY_AGAIN_LATER: u16 = 1013;

/// Closes a socket whose token opened no session, before anything else runs on it, with
/// `code` ([`CLOSE_TOKEN_ENDED`] or [`CLOSE_TRY_AGAIN_LATER`]). `reason` says why: expired,
/// unauthorized, the identity did not load, or the wallet is locked.
///
/// The upgrade succeeds first: a browser cannot read the HTTP status of a refused upgrade,
/// but it reads the close code and reason.
pub(crate) async fn close_refused(mut socket: WebSocket, code: u16, reason: String) {
    let close = CloseFrame {
        code,
        reason: close_reason(&reason).into(),
    };
    let _ = socket.send(Message::Close(Some(close))).await;
    // A client writes as soon as the socket opens. Dropping the connection now would make
    // those writes fail, and a client whose write fails aborts the socket (1006) without
    // reading the close above. So the connection stays until the client's close, or
    // `REPLY_GRACE` at most; what the client sent meanwhile is read and ignored.
    let _ = tokio::time::timeout(REPLY_GRACE, async {
        while let Some(Ok(message)) = socket.recv().await {
            if matches!(message, Message::Close(_)) {
                break;
            }
        }
    })
    .await;
}

/// Closes a socket whose token stopped working while it was open.
pub(crate) async fn close_token_ended<S: futures::Sink<Message> + Unpin>(socket: &mut S) {
    use futures::SinkExt;
    let _ = socket.send(Message::Close(Some(token_ended_frame()))).await;
}

/// `reason`, cut to the 123 bytes a close frame carries.
fn close_reason(reason: &str) -> String {
    const MAX: usize = 123;
    if reason.len() <= MAX {
        return reason.to_string();
    }
    let end = (0..=MAX)
        .rev()
        .find(|&i| reason.is_char_boundary(i))
        .unwrap_or(0);
    reason[..end].to_string()
}

// ── Connection handler ──────────────────────────────────────────────────────

async fn handle_ws(
    socket: WebSocket,
    handler_map: Arc<HandlerMap>,
    ctx: Arc<RequestContext>,
    remote: String,
    origin: String,
) {
    let opened = Instant::now();
    crate::call_diag!(
        log::Level::Debug,
        "ws.open",
        "origin" => origin,
        "did" => caller_label(&ctx),
        "conn" => ctx.connection_id.clone().unwrap_or_default(),
        "ip" => remote,
    );
    // Track last_seen at connect time (also updated on each RPC call below)
    if let Some(did) = ctx.user_did() {
        track_last_seen(did).await;
    }

    let (ws_sink, ws_stream) = socket.split();
    let (tx, rx) = mpsc::unbounded_channel::<String>();

    let mut conn = Connection::new(handler_map, ctx.clone(), tx);
    conn.origin = origin;
    let stats = conn.stats.clone();
    // ── Writer task ─────────────────────────────────────────────────────
    let liveness = Arc::new(std::sync::Mutex::new(Liveness::new(Instant::now())));
    let session_over = conn.session_over.clone();
    let mut write_handle = tokio::spawn(write_to(
        ws_sink,
        rx,
        conn.session_over.clone(),
        liveness.clone(),
        WriterDiag {
            stats: stats.clone(),
            ctx: Some(ctx.clone()),
        },
    ));

    // How the socket ended, for its close line: the client's close frame, a read error,
    // silence, or the end of the stream.
    let ended = Arc::new(std::sync::Mutex::new(None::<(String, String, String)>));
    let silent = Arc::new(std::sync::atomic::AtomicBool::new(false));
    let note_end = ended.clone();
    // Text frames until the socket closes, errors or goes silent; pongs, pings
    // and binary frames count as heard and are skipped.
    let incoming = until_silent(ws_stream, liveness, silent.clone())
        .take_while(move |msg| {
            let end = match msg {
                Ok(Message::Close(frame)) => Some((
                    "client".to_string(),
                    frame
                        .as_ref()
                        .map_or("1005".to_string(), |f| f.code.to_string()),
                    frame
                        .as_ref()
                        .map_or(String::new(), |f| f.reason.to_string()),
                )),
                Err(e) => Some(("error".to_string(), "1006".to_string(), e.to_string())),
                Ok(_) => None,
            };
            let more = end.is_none();
            if let Some(end) = end {
                *note_end.lock().unwrap_or_else(|e| e.into_inner()) = Some(end);
            }
            futures::future::ready(more)
        })
        .filter_map(|msg| {
            futures::future::ready(match msg {
                Ok(Message::Text(t)) => Some(t.to_string()),
                _ => None,
            })
        });
    serve(conn, incoming).await;

    // The writer ends once calls still in flight drop their senders and what
    // they queued is sent. A client that went silent takes nothing, and the
    // send would wait until TCP gives up on it: close the socket instead.
    let mut writer_note = "";
    match tokio::time::timeout(SILENCE_LIMIT, &mut write_handle).await {
        Ok(Err(e)) => log::error!("WS RPC writer task failed: {}", e),
        Ok(Ok(())) => {}
        Err(_) => {
            write_handle.abort();
            writer_note = "writer-aborted";
        }
    }

    let (by, code, reason) = ended
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .take()
        .unwrap_or_else(|| {
            if session_over.is_cancelled() {
                let frame = token_ended_frame();
                (
                    "server".into(),
                    frame.code.to_string(),
                    frame.reason.to_string(),
                )
            } else if silent.load(std::sync::atomic::Ordering::Relaxed) {
                ("server".into(), "1006".into(), "client silent".into())
            } else {
                (
                    "client".into(),
                    "1006".into(),
                    "stream ended without a close frame".into(),
                )
            }
        });
    crate::call_diag!(
        log::Level::Debug,
        "ws.close",
        "did" => caller_label(&ctx),
        "conn" => ctx.connection_id.clone().unwrap_or_default(),
        "ip" => remote,
        "lifetime_s" => opened.elapsed().as_secs(),
        "bytes_sent" => stats.bytes_sent(),
        "frames_sent" => stats.frames_sent(),
        "by" => by,
        "code" => code,
        "reason" => reason,
        "note" => writer_note,
    );
}

/// What the writer needs for the connection's log lines.
pub(crate) struct WriterDiag {
    pub(crate) stats: Arc<ConnStats>,
    pub(crate) ctx: Option<Arc<RequestContext>>,
}

/// How often the executor sends its client a WebSocket ping. Every client answers
/// one by itself, so a live client is heard from at least this often, once what
/// the executor wrote before the ping has reached it.
const PING_INTERVAL: Duration = Duration::from_secs(20);

/// How long a client may send no frame at all before its connection ends. After
/// a network switch a dead client's socket stays open with no close for as long
/// as TCP retries, while its live queries run and its events queue up.
const SILENCE_LIMIT: Duration = Duration::from_secs(60);

/// The slowest link a client is given time for, as in the SDK. A pong waits
/// behind what the executor wrote before its ping, so silence counts only once
/// that could have crossed this link, if that takes longer than SILENCE_LIMIT.
const SLOWEST_LINK_BYTES_PER_SEC: u64 = 16_000;

/// How long a pong gets to come back after its ping could have reached the
/// client behind a large write.
const PONG_RETURN: Duration = Duration::from_secs(5);

/// How long `bytes` take to cross a SLOWEST_LINK_BYTES_PER_SEC link.
fn crossing(bytes: usize) -> Duration {
    Duration::from_micros(bytes as u64 * 1_000_000 / SLOWEST_LINK_BYTES_PER_SEC)
}

/// What the executor knows about whether its client is still there. The writer
/// counts what it sends; the reader notes each frame.
#[derive(Debug)]
struct Liveness {
    /// When the client was last heard from.
    heard_at: Instant,
    /// When everything written so far could have crossed the slowest link. A
    /// frame from the client does not move it back: hearing from the client says
    /// nothing about how much of a large reply it has read.
    sent_by: Instant,
    /// When the first ping written since the client was last heard could have
    /// reached it; `None` while no ping went out since. Writes after that ping
    /// do not move it: they queue behind it, so they cannot delay its pong.
    ping_arrives_by: Option<Instant>,
}

impl Liveness {
    fn new(now: Instant) -> Self {
        Liveness {
            heard_at: now,
            sent_by: now,
            ping_arrives_by: None,
        }
    }

    fn wrote(&mut self, bytes: usize, now: Instant) {
        self.sent_by = self.sent_by.max(now) + crossing(bytes);
    }

    fn pinged(&mut self, now: Instant) {
        self.sent_by = self.sent_by.max(now);
        self.ping_arrives_by.get_or_insert(self.sent_by);
    }

    fn heard(&mut self, now: Instant) {
        self.heard_at = now;
        self.ping_arrives_by = None;
    }

    /// When the client counts as gone if it has not been heard from: SILENCE_LIMIT
    /// after it was last heard, or PONG_RETURN after the ping sent since then
    /// could have reached it, whichever is later. Until that ping goes out, after
    /// what was written so far could have reached it.
    fn deadline(&self) -> Instant {
        let reached_by = self.ping_arrives_by.unwrap_or(self.sent_by);
        (self.heard_at + SILENCE_LIMIT).max(reached_by + PONG_RETURN)
    }
}

/// Send what `rx` carries to `sink`, and a ping every PING_INTERVAL, until `rx`
/// closes or a send fails. Once the session is over, deliver what is queued (the
/// 401 reply) and the replies of calls in flight for up to REPLY_GRACE, then close.
async fn write_to<S>(
    mut sink: S,
    mut rx: mpsc::UnboundedReceiver<String>,
    session_over: CancellationToken,
    liveness: Arc<std::sync::Mutex<Liveness>>,
    diag: WriterDiag,
) where
    S: futures::Sink<Message> + Unpin,
{
    use futures::SinkExt;
    let mut ping = tokio::time::interval_at(Instant::now() + PING_INTERVAL, PING_INTERVAL);
    // A send that blocks for longer than an interval is followed by one ping, not a burst.
    ping.set_missed_tick_behavior(tokio::time::MissedTickBehavior::Delay);
    loop {
        tokio::select! {
            biased;
            _ = session_over.cancelled() => {
                // Deliver what is queued (the 401 reply) and the replies of calls in
                // flight, until they finish or the grace ends, then close.
                let grace = tokio::time::sleep(REPLY_GRACE);
                tokio::pin!(grace);
                loop {
                    let msg = tokio::select! {
                        msg = rx.recv() => msg,
                        _ = &mut grace => None,
                    };
                    let Some(msg) = msg else { break };
                    // Count a reply that leaves during shutdown the same way as
                    // one that left before it. A failed send is not counted.
                    let written = Written::of(&msg);
                    if sink.send(Message::Text(msg.into())).await.is_err() {
                        return;
                    }
                    diag.stats.wrote(written, diag.ctx.as_deref(), rx.len());
                }
                let _ = sink.send(Message::Close(Some(token_ended_frame()))).await;
                return;
            }
            // Before the queue: with replies or events always waiting, a ping
            // would otherwise never go out. It fires at most once an interval.
            _ = ping.tick() => {
                liveness.lock().unwrap().pinged(Instant::now());
                if sink.send(Message::Ping(Default::default())).await.is_err() {
                    return;
                }
            }
            msg = rx.recv() => match msg {
                Some(msg) => {
                    liveness.lock().unwrap().wrote(msg.len(), Instant::now());
                    let written = Written::of(&msg);
                    if sink.send(Message::Text(msg.into())).await.is_err() {
                        return;
                    }
                    diag.stats.wrote(written, diag.ctx.as_deref(), rx.len());
                }
                None => return,
            },
        }
    }
}

/// `frames` until the client has been silent for longer than a live one could
/// be ([`Liveness::deadline`]).
fn until_silent<S>(
    frames: S,
    liveness: Arc<std::sync::Mutex<Liveness>>,
    silent: Arc<std::sync::atomic::AtomicBool>,
) -> impl futures::Stream<Item = S::Item>
where
    S: futures::Stream + Unpin,
{
    futures::stream::unfold(frames, move |mut frames| {
        let liveness = liveness.clone();
        let silent = silent.clone();
        async move {
            loop {
                let deadline = liveness.lock().unwrap().deadline();
                if Instant::now() >= deadline {
                    let heard_at = liveness.lock().unwrap().heard_at;
                    log::debug!(
                        "WS RPC: client silent for {:?}; ending the connection",
                        deadline - heard_at
                    );
                    silent.store(true, std::sync::atomic::Ordering::Relaxed);
                    return None;
                }
                // Woken at the deadline, check it again: more may have been written.
                if let Ok(frame) = tokio::time::timeout_at(deadline, frames.next()).await {
                    liveness.lock().unwrap().heard(Instant::now());
                    return frame.map(|frame| (frame, frames));
                }
            }
        }
    })
}

#[cfg(test)]
mod connection_context_tests {
    //! The context a connection keeps comes from its session. How each kind of token
    //! resolves is pinned in `session::resolution_tests`.
    use super::*;
    use crate::test_utils::{setup_agent, setup_wallet};

    const ADMIN: &str = "the-admin-credential";

    fn jwt(capabilities: Option<Vec<Capability>>) -> String {
        crate::test_utils::granted_token(AuthInfo {
            app_name: "an app".to_string(),
            capabilities,
            ..AuthInfo::default()
        })
    }

    fn revoke(token: &str) {
        let grants = crate::agent::grants::Grants::global();
        grants.revoke(&grants.find(token)).unwrap();
    }

    // These tokens used to get a connection whose every capability check failed.
    #[test]
    fn a_token_that_opens_no_session_gets_no_connection() {
        setup_wallet();
        setup_agent();
        let revoked = jwt(Some(vec![AGENT_READ_CAPABILITY.clone()]));
        revoke(&revoked);

        let refused = [
            token::sign_token("no grant".to_string(), 3600, None)
                .unwrap()
                .0,
            crate::test_utils::expired_user_token("context.expired@example.org"),
            revoked,
            "not-a-jwt".to_string(),
        ];
        for token in &refused {
            for reach in [ListenerReach::Loopback, ListenerReach::Network] {
                assert!(
                    connection_context(token, &Some(ADMIN.into()), reach, None, None).is_err(),
                    "token {token:.20}…, {reach:?}"
                );
            }
        }
    }

    // Live queries belong to the connection that opened them, so each connection needs its
    // own id; an HTTP request (`RequestContext::open` alone) has none.
    #[test]
    fn every_connection_gets_its_own_connection_id() {
        setup_wallet();
        setup_agent();
        let admin = Some(crate::secret::Secret::from(ADMIN.to_string()));
        let peer: IpAddr = "203.0.113.7".parse().unwrap();
        let a = connection_context(
            ADMIN,
            &admin,
            ListenerReach::Network,
            Some(peer),
            Some("198.51.100.9".into()),
        )
        .unwrap();
        let b = connection_context(ADMIN, &admin, ListenerReach::Network, None, None).unwrap();
        assert!(a.connection_id.is_some());
        assert_ne!(a.connection_id, b.connection_id);
        // The address it comes from, which `user.sessionChallenge` budgets by.
        assert_eq!(a.peer, Some(peer));
        // The client the trusted-proxy rule resolved, which `host.join` budgets by.
        assert_eq!(a.client_ip.as_deref(), Some("198.51.100.9"));
        assert_eq!(b.client_ip, None);
        let http = RequestContext::open(ADMIN, &admin, ListenerReach::Network).unwrap();
        assert_eq!(http.connection_id, None);
    }

    #[test]
    fn a_session_connection_stops_working_once_its_token_is_revoked() {
        setup_wallet();
        setup_agent();
        let token = jwt(Some(vec![AGENT_READ_CAPABILITY.clone()]));

        let ctx = connection_context(
            &token,
            &Some(ADMIN.into()),
            ListenerReach::Network,
            None,
            None,
        )
        .unwrap();
        assert!(ctx.session.check().is_ok());
        revoke(&token);
        assert_eq!(
            ctx.session.check().unwrap_err().to_string(),
            "Unauthorized access"
        );
    }

    #[test]
    fn a_session_connection_acts_as_the_agent_its_token_names() {
        setup_wallet();
        setup_agent();
        let user = "context.actsas@example.org";
        let user_did = crate::test_utils::create_test_user(user);
        let tokens = [
            ADMIN.to_string(),
            jwt(None),
            crate::user_management::generate_user_jwt(user, "test").unwrap(),
        ];

        let expected = [
            crate::agent::AgentContext::main_agent(),
            crate::agent::AgentContext::main_agent(),
            crate::agent::AgentContext::managed(user_did),
        ];
        for (token, expected) in tokens.iter().zip(expected) {
            let ctx = connection_context(
                token,
                &Some(ADMIN.into()),
                ListenerReach::Network,
                None,
                None,
            )
            .unwrap_or_else(|e| panic!("token {token:.20}… opens a session: {e}"));
            assert_eq!(ctx.acts_as(), expected, "token {token:.20}…");
        }
    }
}

#[cfg(test)]
mod event_gate_tests {
    use super::*;
    use crate::agent::session::{Principal, Session};

    const ADMIN: &str = "the-admin-credential";

    /// Whether a socket that presents `token` on a listener with `reach` gets an event stream.
    fn gets_events(token: &str, admin: Option<&str>, reach: ListenerReach) -> bool {
        let admin = admin.map(Secret::from);
        Session::open(token, &admin, reach)
            .unwrap()
            .is_authenticated()
    }

    // On an executor with an admin credential, a socket with no token gets only the anonymous
    // capabilities. It used to receive the main agent's event stream all the same.
    #[test]
    fn an_unauthenticated_socket_receives_no_events() {
        assert!(!gets_events("", Some(ADMIN), ListenerReach::Loopback));
        assert!(!gets_events("", Some(ADMIN), ListenerReach::Network));
        let anonymous =
            Session::for_test(Principal::Anonymous).with_caps(vec![AGENT_AUTH_CAPABILITY.clone()]);
        assert!(!anonymous.is_authenticated());
    }

    // Apps with narrow capabilities still get an event stream: their capabilities choose the
    // topics and perspectives it delivers (`Session::may_receive`).
    #[test]
    fn authenticated_sessions_get_events_whatever_their_capabilities() {
        use crate::events::{Audience, Event, Topic};
        let narrow_app = RequestContext::app_for_test(vec![perspective_query_capability(vec![
            "some-uuid".to_string(),
        ])]);
        assert!(narrow_app.session.is_authenticated());
        let link = |uuid: &str| {
            Event::new(Topic::LinkAdded, Audience::Everyone, serde_json::json!({}))
                .for_perspective(uuid)
        };
        assert!(narrow_app.session.may_receive(&link("some-uuid")));
        assert!(!narrow_app.session.may_receive(&link("other-uuid")));
        let user = RequestContext::user_for_test("did:key:u", vec![]);
        assert!(user.session.is_authenticated());
        assert!(gets_events(ADMIN, Some(ADMIN), ListenerReach::Network));
        // No token on a loopback listener of an executor without an admin credential (#1059).
        assert!(gets_events("", None, ListenerReach::Loopback));
    }
}

#[cfg(test)]
mod socket_tests {
    use super::*;
    use crate::db::Ad4mDb;
    use crate::events::{Audience, Event, Topic};
    use crate::pubsub::get_global_pubsub;
    use crate::test_utils::{setup_agent, setup_wallet};
    use futures::SinkExt;
    use serde_json::{json, Value};
    use std::time::Duration;
    use tokio_tungstenite::tungstenite::Message as WsMessage;

    type Client = tokio_tungstenite::WebSocketStream<
        tokio_tungstenite::MaybeTlsStream<tokio::net::TcpStream>,
    >;

    const ADMIN: &str = "socket-test-admin";

    /// Serves the real API router on a free loopback port.
    async fn start_server() -> std::net::SocketAddr {
        setup_wallet();
        setup_agent();
        let _ = Ad4mDb::init_global_instance(":memory:");
        let listener = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let addr = listener.local_addr().unwrap();
        let app = crate::api::api_router(AppState {
            admin_credential: Some(ADMIN.into()),
        });
        tokio::spawn(async move {
            axum::serve(
                listener,
                app.into_make_service_with_connect_info::<std::net::SocketAddr>(),
            )
            .await
            .unwrap()
        });
        addr
    }

    async fn connect(addr: std::net::SocketAddr, token: &str) -> Client {
        let url = format!("ws://{addr}/api/v1/ws?token={token}");
        tokio_tungstenite::connect_async(url).await.unwrap().0
    }

    /// Sends one request and returns its reply, skipping pushed events.
    async fn call(ws: &mut Client, id: &str, op: &str) -> Value {
        call_with(ws, id, op, json!({})).await
    }

    async fn call_with(ws: &mut Client, id: &str, op: &str, params: Value) -> Value {
        let request = json!({"id": id, "type": op, "params": params}).to_string();
        ws.send(WsMessage::Text(request.into())).await.unwrap();
        loop {
            let frame = tokio::time::timeout(Duration::from_secs(10), ws.next())
                .await
                .expect("a reply")
                .expect("an open socket")
                .unwrap();
            if let WsMessage::Text(text) = frame {
                let reply: Value = serde_json::from_str(&text).unwrap();
                if reply["id"] == id {
                    return reply;
                }
            }
        }
    }

    /// The close code the server sends, skipping any other frame.
    async fn close_code(ws: &mut Client) -> Option<u16> {
        loop {
            match tokio::time::timeout(Duration::from_secs(10), ws.next()).await {
                Ok(Some(Ok(WsMessage::Close(frame)))) => return frame.map(|f| u16::from(f.code)),
                Ok(Some(Ok(_))) => continue,
                _ => return None,
            }
        }
    }

    /// The close frame the server sends within `limit`, skipping any other frame. `None`
    /// when the socket stays open that long or ends without a close frame.
    async fn close_within(ws: &mut Client, limit: Duration) -> Option<(u16, String)> {
        tokio::time::timeout(limit, async {
            loop {
                match ws.next().await {
                    Some(Ok(WsMessage::Close(frame))) => {
                        return frame.map(|f| (u16::from(f.code), f.reason.to_string()))
                    }
                    Some(Ok(_)) => continue,
                    _ => return None,
                }
            }
        })
        .await
        .ok()
        .flatten()
    }

    /// A token for an app with every capability, with its grant.
    fn app_token(name: &str) -> String {
        crate::test_utils::granted_token(AuthInfo {
            app_name: name.to_string(),
            capabilities: Some(vec![ALL_CAPABILITY.clone()]),
            ..AuthInfo::default()
        })
    }

    fn revoke(token: &str) {
        let grants = crate::agent::grants::Grants::global();
        grants.revoke(&grants.find(token)).unwrap();
    }

    // revokeToken() used to leave open sockets open until their next request or event. Now
    // each of the token's sockets closes at the revoke, with the frame a failed check sends.
    // The operator revokes through the RPC, by the app's JWT (#1060).
    /// An `identity.publish` or `identity.cosignIncept` frame whose event names a member twice
    /// is refused from the frame's text: the `Value` the handler gets keeps only the last.
    #[tokio::test]
    async fn an_identity_event_that_names_a_member_twice_is_refused() {
        let addr = start_server().await;
        let mut ws = connect(addr, ADMIN).await;
        let event = r#"{"seq":0,"seq":1}"#;
        for (id, frame) in [
            (
                "p",
                format!(
                    r#"{{"id":"p","type":"identity.publish","params":{{"events":[{event}]}}}}"#
                ),
            ),
            (
                "c",
                format!(
                    r#"{{"id":"c","type":"identity.cosignIncept","params":{{"event":{event}}}}}"#
                ),
            ),
        ] {
            ws.send(WsMessage::Text(frame.into())).await.unwrap();
            let reply = loop {
                let frame = tokio::time::timeout(Duration::from_secs(10), ws.next())
                    .await
                    .expect("a reply")
                    .expect("an open socket")
                    .unwrap();
                if let WsMessage::Text(text) = frame {
                    let reply: Value = serde_json::from_str(&text).unwrap();
                    if reply["id"] == id {
                        break reply;
                    }
                }
            };
            assert_eq!(reply["error"]["code"], 400, "{reply}");
            let message = reply["error"]["message"].as_str().unwrap();
            assert!(message.starts_with("invalid: DuplicateMember"), "{reply}");
        }
    }

    /// The guard runs before the duplicate-member refusal: an app on the main agent, which
    /// `identity.publish`'s guard refuses, gets the access answer for such a frame.
    #[tokio::test]
    async fn a_caller_the_guard_refuses_gets_403_for_a_duplicate_member_frame() {
        let addr = start_server().await;
        let mut ws = connect(addr, &app_token("duplicate-member-app")).await;
        ws.send(WsMessage::Text(
            r#"{"id":"p","type":"identity.publish","params":{"events":[{"seq":0,"seq":1}]}}"#
                .into(),
        ))
        .await
        .unwrap();
        let reply = loop {
            let frame = tokio::time::timeout(Duration::from_secs(10), ws.next())
                .await
                .expect("a reply")
                .expect("an open socket")
                .unwrap();
            if let WsMessage::Text(text) = frame {
                let reply: Value = serde_json::from_str(&text).unwrap();
                if reply["id"] == "p" {
                    break reply;
                }
            }
        };
        assert_eq!(reply["error"]["code"], 403, "{reply}");
    }

    #[tokio::test]
    async fn every_socket_of_a_token_closes_with_1008_when_it_is_revoked() {
        let addr = start_server().await;
        let token = app_token("socket-test");

        let mut rpc = connect(addr, &token).await;
        let before = call(&mut rpc, "1", "agent.status").await;
        assert_ne!(before["error"]["code"], 401, "{before}");
        let mut sockets = vec![("rpc", rpc)];
        for (name, path) in [("second rpc", "/api/v1/ws"), ("realtime", "/v1/realtime")] {
            let url = format!("ws://{addr}{path}?token={token}");
            sockets.push((name, tokio_tungstenite::connect_async(url).await.unwrap().0));
        }
        // Each socket's session opened before its upgrade completed, so each watches the
        // grant: a revoke now closes all three, whether or not they have served yet.

        let mut operator = connect(addr, ADMIN).await;
        let revoked = call_with(
            &mut operator,
            "revoke",
            "agent.revokeToken",
            json!({ "token": token }),
        )
        .await;
        assert!(revoked.get("error").is_none(), "{revoked}");

        // No socket sends anything after the revoke.
        for (name, ws) in &mut sockets {
            let close = close_within(ws, Duration::from_secs(3)).await;
            let (code, reason) = close.unwrap_or_else(|| panic!("{name}: no close at the revoke"));
            assert_eq!(code, CLOSE_TOKEN_ENDED, "{name}");
            assert_eq!(reason, token_ended_frame().reason.as_str(), "{name}");
        }
    }

    // Expiry used to be noticed only at the next request or event, so an idle socket stayed
    // open past it. Each socket now closes at expiry as it does at a revocation.
    #[tokio::test]
    async fn every_idle_socket_of_a_token_closes_with_1008_when_it_expires() {
        use crate::agent::capabilities::TOKEN_EXPIRY_LEEWAY_SECONDS;
        use crate::agent::grants::{now, Grants, LiveGrant};
        use crate::agent::session::TokenId;
        let addr = start_server().await;
        // The JWT stays good; the grant expires, leeway included, in about three seconds.
        let (token, claims) = token::sign_token("expiring".to_string(), 3600, None).unwrap();
        let auth = AuthInfo {
            app_name: "expiring".to_string(),
            capabilities: Some(vec![ALL_CAPABILITY.clone()]),
            ..AuthInfo::default()
        };
        Grants::global()
            .insert(LiveGrant::new(
                TokenId(claims.nonce().to_string()),
                "req-expiring".to_string(),
                crate::agent::AgentContext::main_agent(),
                String::new(),
                auth,
                now() + 2 - TOKEN_EXPIRY_LEEWAY_SECONDS,
                now(),
            ))
            .unwrap();

        let mut sockets = vec![];
        for (name, path) in [
            ("rpc", "/api/v1/ws"),
            ("rpc watching events", "/api/v1/ws"),
            ("realtime", "/v1/realtime"),
        ] {
            let url = format!("ws://{addr}{path}?token={token}");
            sockets.push((name, tokio_tungstenite::connect_async(url).await.unwrap().0));
        }
        // Events reach a socket over its RPC connection once it watches them; the event
        // stream must end at expiry too, not keep the socket open.
        let watching = &mut sockets[1].1;
        let watch = json!({ "model-status": null, "perspective-added": null });
        let reply = call_with(watching, "watch", "events.watch", watch).await;
        assert_eq!(reply["result"], true, "{reply}");

        for (name, ws) in &mut sockets {
            let close = close_within(ws, Duration::from_secs(8)).await;
            let (code, reason) = close.unwrap_or_else(|| panic!("{name}: open past expiry"));
            assert_eq!(code, CLOSE_TOKEN_ENDED, "{name}");
            assert_eq!(reason, token_ended_frame().reason.as_str(), "{name}");
        }
    }

    // #1370: a user could not end their own session.
    #[tokio::test]
    async fn logout_answers_then_closes_that_tokens_sockets_only() {
        let addr = start_server().await;
        let email = crate::test_utils::managed_user("socket-logout");
        let token = crate::user_management::generate_user_jwt(&email, "test").unwrap();
        let other = crate::user_management::generate_user_jwt(&email, "test").unwrap();

        let mut ws = connect(addr, &token).await;
        let mut second = connect(addr, &token).await;
        let mut other_ws = connect(addr, &other).await;

        let reply = call(&mut ws, "1", "user.logout").await;
        assert_eq!(reply["result"], true, "the caller gets the reply: {reply}");
        for (name, socket) in [("rpc", &mut ws), ("second rpc", &mut second)] {
            let close = close_within(socket, Duration::from_secs(3)).await;
            assert_eq!(close.map(|c| c.0), Some(CLOSE_TOKEN_ENDED), "{name}");
        }
        assert_eq!(
            close_within(&mut other_ws, Duration::from_millis(500)).await,
            None,
            "the user's other token keeps its socket"
        );
        let after = call(&mut other_ws, "2", "agent.status").await;
        assert_ne!(after["error"]["code"], 401, "{after}");
    }

    #[tokio::test]
    async fn revoking_all_sessions_closes_every_socket_of_the_user() {
        let addr = start_server().await;
        let email = crate::test_utils::managed_user("socket-revoke-all");
        let bystander = crate::test_utils::managed_user("socket-bystander");
        let laptop = crate::user_management::generate_user_jwt(&email, "test").unwrap();
        let phone = crate::user_management::generate_user_jwt(&email, "test").unwrap();
        let theirs = crate::user_management::generate_user_jwt(&bystander, "test").unwrap();

        let mut sockets = vec![
            ("laptop rpc", connect(addr, &laptop).await),
            ("laptop second rpc", connect(addr, &laptop).await),
            ("phone rpc", connect(addr, &phone).await),
        ];
        let mut bystander_ws = connect(addr, &theirs).await;

        let mut operator = connect(addr, ADMIN).await;
        let reply = call_with(
            &mut operator,
            "revoke-all",
            "user.revokeAllSessions",
            json!({ "email": email }),
        )
        .await;
        assert_eq!(reply["result"], true, "{reply}");
        for (name, socket) in &mut sockets {
            let close = close_within(socket, Duration::from_secs(3)).await;
            assert_eq!(close.map(|c| c.0), Some(CLOSE_TOKEN_ENDED), "{name}");
        }
        assert_eq!(
            close_within(&mut bystander_ws, Duration::from_millis(500)).await,
            None,
            "another user's socket stays open"
        );
    }

    // Revoking one app leaves another app's socket open.
    #[tokio::test]
    async fn revoking_a_token_leaves_other_tokens_sockets_open() {
        let addr = start_server().await;
        let revoked = app_token("socket-test-revoked");
        let other = app_token("socket-test-other");
        let mut ws = connect(addr, &other).await;
        let before = call(&mut ws, "1", "agent.status").await;
        assert_ne!(before["error"]["code"], 401, "{before}");

        revoke(&revoked);
        assert_eq!(
            close_within(&mut ws, Duration::from_millis(500)).await,
            None
        );
        let after = call(&mut ws, "2", "agent.status").await;
        assert_ne!(after["error"]["code"], 401, "{after}");
    }

    // A dead token used to get a connection whose every call failed a capability check, so
    // clients kept it open and never logged in again.
    #[tokio::test]
    async fn a_dead_token_is_closed_with_1008_right_after_the_upgrade() {
        let addr = start_server().await;
        let revoked = app_token("socket-test-revoked");
        revoke(&revoked);
        let expired = crate::test_utils::expired_user_token("socket.expired@example.org");
        let ungranted = token::sign_token("no grant".to_string(), 3600, None)
            .unwrap()
            .0;

        for (name, token) in [
            ("revoked", revoked.as_str()),
            ("expired", expired.as_str()),
            ("no grant", ungranted.as_str()),
        ] {
            // The upgrade succeeds, so a browser can read the close code.
            let mut ws = connect(addr, token).await;
            let request = json!({"id": "1", "type": "agent.status", "params": {}}).to_string();
            // The server may have closed already; the send result does not matter.
            let _ = ws.send(WsMessage::Text(request.into())).await;
            let close = loop {
                match tokio::time::timeout(Duration::from_secs(10), ws.next())
                    .await
                    .unwrap_or_else(|_| panic!("{name}: the socket stayed open"))
                {
                    Some(Ok(WsMessage::Close(frame))) => break frame,
                    Some(Ok(WsMessage::Text(text))) => panic!("{name}: got a reply: {text}"),
                    Some(Ok(_)) => continue,
                    other => panic!("{name}: no close frame: {other:?}"),
                }
            };
            let close = close.unwrap_or_else(|| panic!("{name}: a close frame without a code"));
            assert_eq!(u16::from(close.code), CLOSE_TOKEN_ENDED, "{name}");
            assert!(
                !close.reason.is_empty(),
                "{name}: the close names the reason"
            );
        }
    }

    // A client writes its first frames as soon as the socket opens, before it reads the
    // refusal. A server that dropped the connection right after its close frame made those
    // writes fail (broken pipe, then a reset), and a client whose write fails aborts the
    // socket (1006) without reading the close it already received: it never learned that its
    // token was refused. The server keeps the connection until the client's close.
    #[tokio::test]
    async fn the_refusal_survives_frames_the_client_sends_before_it_reads_it() {
        let addr = start_server().await;
        for attempt in 0..3 {
            let mut ws = connect(addr, "invalid-jwt").await;
            // The server has sent its close by now.
            tokio::time::sleep(Duration::from_millis(100)).await;
            for id in ["1", "2"] {
                let request = json!({"id": id, "type": "agent.status", "params": {}}).to_string();
                ws.send(WsMessage::Text(request.into()))
                    .await
                    .unwrap_or_else(|e| panic!("{attempt}: write {id} failed: {e}"));
                // Time for a reset to come back from a connection that is gone.
                tokio::time::sleep(Duration::from_millis(50)).await;
            }
            let close = loop {
                match tokio::time::timeout(Duration::from_secs(10), ws.next())
                    .await
                    .expect("the socket stayed open")
                {
                    Some(Ok(WsMessage::Close(frame))) => break frame,
                    Some(Ok(WsMessage::Text(text))) => panic!("{attempt}: got a reply: {text}"),
                    Some(Ok(_)) => continue,
                    other => panic!("{attempt}: no close frame: {other:?}"),
                }
            };
            let close = close.unwrap_or_else(|| panic!("{attempt}: a close frame without a code"));
            assert_eq!(u16::from(close.code), CLOSE_TOKEN_ENDED, "{attempt}");
            assert!(
                close.reason.contains("InvalidToken"),
                "{attempt}: {}",
                close.reason
            );
        }
    }

    // A wallet locked at connect says nothing about the token: before sessions, such a
    // connection opened and `agent.isLocked` answered. The socket closes with 1013, which
    // clients read as "try again later" and not as "log in again", so they keep the token.
    #[tokio::test]
    async fn a_locked_wallet_closes_with_1013_and_the_token_works_after_the_unlock() {
        let addr = start_server().await;
        let token = app_token("socket-test-locked");
        let backend = crate::wallet::wallet_backend();
        backend.lock("socket-locked-test");
        let mut ws = connect(addr, &token).await;
        let first = tokio::time::timeout(Duration::from_secs(10), ws.next()).await;
        let http = reqwest::Client::new()
            .get(format!("http://{addr}/v1/models"))
            .bearer_auth(&token)
            .send()
            .await
            .map(|r| r.status().as_u16());
        // Unlock before asserting, so a failure cannot leave the shared wallet locked.
        backend
            .unlock("socket-locked-test")
            .expect("restore the shared wallet");

        match first.expect("the socket stayed open") {
            Some(Ok(WsMessage::Close(Some(frame)))) => {
                assert_eq!(u16::from(frame.code), CLOSE_TRY_AGAIN_LATER);
                assert!(
                    frame.reason.starts_with("Executor is locked"),
                    "{}",
                    frame.reason
                );
            }
            other => panic!("expected a close frame, got {other:?}"),
        }
        assert_eq!(
            http.unwrap(),
            503,
            "HTTP says unavailable, not unauthorized"
        );

        // After the unlock the same token opens a working connection.
        let mut ws = connect(addr, &token).await;
        let request = json!({"id": "1", "type": "agent.status", "params": {}}).to_string();
        ws.send(WsMessage::Text(request.into())).await.unwrap();
        match tokio::time::timeout(Duration::from_secs(10), ws.next()).await {
            Ok(Some(Ok(WsMessage::Text(text)))) => {
                let reply: Value = serde_json::from_str(&text).unwrap();
                assert!(reply.get("error").is_none(), "{text}");
                assert_eq!(reply["result"]["isUnlocked"], true, "{text}");
            }
            other => panic!("expected a reply, got {other:?}"),
        }
    }

    // The realtime socket opened and then refused each request. A browser does not read that
    // as "log in again".
    #[tokio::test]
    async fn the_realtime_socket_closes_a_dead_token_with_1008() {
        let addr = start_server().await;
        for path in ["/v1/realtime"] {
            let url = format!("ws://{addr}{path}?token=not-a-jwt");
            let mut ws = tokio_tungstenite::connect_async(url)
                .await
                .unwrap_or_else(|e| panic!("{path}: the upgrade must succeed: {e}"))
                .0;
            assert_eq!(close_code(&mut ws).await, Some(CLOSE_TOKEN_ENDED), "{path}");
        }
    }

    #[test]
    fn a_close_reason_fits_a_close_frame() {
        assert_eq!(close_reason("Unauthorized access"), "Unauthorized access");
        let long = "é".repeat(100);
        let cut = close_reason(&long);
        assert!(cut.len() <= 123);
        assert!(long.starts_with(&cut));
    }

    // With an admin credential set, a socket with no token used to get the main agent's
    // event stream.
    /// A socket's open and close are each one `[call-diag]` line: the caller, the connection,
    /// the client address, and on close its lifetime, the bytes the executor sent and the
    /// close code and reason the client gave. This client connects to the loopback listener,
    /// so the last `X-Forwarded-For` entry is that address.
    #[tokio::test]
    async fn a_socket_logs_its_open_and_its_close_with_the_close_code() {
        use crate::call_diag::capture;
        use tokio_tungstenite::tungstenite::client::IntoClientRequest;
        use tokio_tungstenite::tungstenite::protocol::{frame::coding::CloseCode, CloseFrame};

        let addr = start_server().await;
        // A documentation address no other test uses, to find this socket's lines.
        let ip = format!("198.51.100.{}", rand::random::<u8>());
        let mut request = format!("ws://{addr}/api/v1/ws?token={ADMIN}")
            .into_client_request()
            .unwrap();
        request.headers_mut().insert(
            "x-forwarded-for",
            format!("192.0.2.1, {ip}").parse().unwrap(),
        );
        let mut ws = tokio_tungstenite::connect_async(request).await.unwrap().0;
        let reply = call(&mut ws, "s", "agent.status").await;
        assert!(reply.get("result").is_some(), "{reply}");
        let ip_field = format!("ip={ip}");
        let opened = capture::lines("ws.open", &[&ip_field]);
        assert_eq!(opened.len(), 1, "{opened:?}");
        assert_eq!(opened[0].level, log::Level::Debug);
        capture::assert_format(&opened[0].line);
        assert_eq!(
            capture::field(&opened[0].line, "did").as_deref(),
            Some("admin")
        );
        let conn = capture::field(&opened[0].line, "conn").unwrap();
        assert!(!conn.is_empty());

        ws.close(Some(CloseFrame {
            code: CloseCode::Library(4001),
            reason: "leaving the call".into(),
        }))
        .await
        .unwrap();
        let closed = tokio::time::timeout(Duration::from_secs(10), async {
            loop {
                let lines = capture::lines("ws.close", &[&ip_field]);
                if !lines.is_empty() {
                    return lines;
                }
                tokio::time::sleep(Duration::from_millis(20)).await;
            }
        })
        .await
        .expect("a close line");
        assert_eq!(closed.len(), 1, "{closed:?}");
        let line = &closed[0].line;
        assert_eq!(closed[0].level, log::Level::Debug);
        capture::assert_format(line);
        let field = |key| capture::field(line, key).unwrap_or_else(|| panic!("no {key} in {line}"));
        assert_eq!(field("conn"), conn);
        assert_eq!(field("did"), "admin");
        assert_eq!(field("by"), "client");
        assert_eq!(field("code"), "4001");
        assert_eq!(field("reason"), "leaving the call");
        assert!(field("bytes_sent").parse::<u64>().unwrap() > 0, "{line}");
        assert!(field("lifetime_s").parse::<u64>().is_ok(), "{line}");
    }

    #[tokio::test]
    async fn a_socket_without_a_token_gets_no_events() {
        let addr = start_server().await;
        let mut admin = connect(addr, ADMIN).await;
        let mut anonymous = connect(addr, "").await;
        // Both sockets watch the event, so only the token gate can keep it from one.
        let watch = json!({ "model-status": null });
        for ws in [&mut admin, &mut anonymous] {
            let reply = call_with(ws, "watch", "events.watch", watch.clone()).await;
            assert_eq!(reply["result"], true, "{reply}");
        }

        // Publish until the admin socket sees an event, so both streams had time to subscribe.
        // The event needs a capability the tokenless session holds (AGENT_AUTH), so
        // `may_receive` would let it through: only the gate in `handle_ws` keeps it out.
        let event = json!({ "model": "socket-test", "status": "loading" });
        assert!(
            crate::agent::capabilities::anonymous_capabilities().contains(&AGENT_AUTH_CAPABILITY)
        );
        let seen = tokio::time::timeout(Duration::from_secs(10), async {
            loop {
                get_global_pubsub().await.publish_event(Event {
                    capability: AGENT_AUTH_CAPABILITY.clone(),
                    ..Event::new(Topic::AiModelStatus, Audience::Everyone, &event)
                });
                if let Ok(Some(Ok(WsMessage::Text(text)))) =
                    tokio::time::timeout(Duration::from_millis(200), admin.next()).await
                {
                    if text.contains("socket-test") {
                        return;
                    }
                }
            }
        })
        .await;
        assert!(seen.is_ok(), "the admin socket must receive the event");

        let leaked = tokio::time::timeout(Duration::from_millis(500), async {
            while let Some(Ok(frame)) = anonymous.next().await {
                if let WsMessage::Text(text) = frame {
                    if text.contains("socket-test") {
                        return true;
                    }
                }
            }
            false
        })
        .await;
        assert!(
            !matches!(leaked, Ok(true)),
            "a socket without a token got an event"
        );
    }
}

#[cfg(test)]
mod liveness_tests {
    //! A client that stops sending frames is let go: its stream of frames ends, and
    //! `serve` then ends the connection's subscriptions and its event queue. A
    //! client still reading a large reply on a slow link is not.
    use super::*;
    use std::time::Duration;
    use tokio::time::Instant;

    fn fresh() -> Arc<std::sync::Mutex<Liveness>> {
        Arc::new(std::sync::Mutex::new(Liveness::new(Instant::now())))
    }

    fn test_diag() -> WriterDiag {
        WriterDiag {
            stats: Default::default(),
            ctx: None,
        }
    }

    fn secs(s: f64) -> Duration {
        Duration::from_secs_f64(s)
    }

    /// When the stream ends, measured from `start`. A stream still going after
    /// 1000 s fails the test instead of running for ever on the paused clock.
    async fn ended_after<S: futures::Stream + Unpin>(mut frames: S, start: Instant) -> Duration {
        let drained = async { while frames.next().await.is_some() {} };
        tokio::time::timeout(Duration::from_secs(1000), drained)
            .await
            .expect("the client was never let go");
        start.elapsed()
    }

    /// Frames sent at the given times after the start, then silence, the socket held open.
    fn frames_at(times: Vec<f64>) -> impl futures::Stream<Item = ()> + Unpin {
        let (tx, rx) = mpsc::unbounded_channel();
        let start = Instant::now();
        tokio::spawn(async move {
            for t in times {
                tokio::time::sleep_until(start + secs(t)).await;
                let _ = tx.send(());
            }
            std::future::pending::<()>().await;
        });
        tokio_stream::wrappers::UnboundedReceiverStream::new(rx)
    }

    #[tokio::test(start_paused = true)]
    async fn a_silent_client_is_let_go_after_the_limit() {
        let start = Instant::now();
        let frames = until_silent(
            futures::stream::pending::<()>(),
            fresh(),
            Default::default(),
        );
        assert_eq!(ended_after(Box::pin(frames), start).await, SILENCE_LIMIT);
    }

    #[tokio::test(start_paused = true)]
    async fn every_frame_restarts_the_limit() {
        let start = Instant::now();
        let step = SILENCE_LIMIT.as_secs_f64() - 1.0;
        let frames = until_silent(
            frames_at(vec![step, 2.0 * step, 3.0 * step]),
            fresh(),
            Default::default(),
        );
        assert_eq!(
            ended_after(Box::pin(frames), start).await,
            secs(3.0 * step) + SILENCE_LIMIT
        );
    }

    /// A 3.2 MB reply needs 200 s at 16 kB/s. A request the client sends at 1 s
    /// says nothing about how much of the reply it has read.
    #[tokio::test(start_paused = true)]
    async fn an_unrelated_frame_does_not_take_a_large_reply_s_time() {
        let liveness = fresh();
        let start = Instant::now();
        liveness.lock().unwrap().wrote(3_200_000, start);
        let frames = until_silent(frames_at(vec![1.0]), liveness, Default::default());
        assert_eq!(
            ended_after(Box::pin(frames), start).await,
            secs(200.0) + PONG_RETURN
        );
    }

    /// 1.6 MB written at 50 s cannot have crossed before 150 s.
    #[tokio::test(start_paused = true)]
    async fn a_late_write_is_given_its_time_from_when_it_was_written() {
        let liveness = fresh();
        let start = Instant::now();
        let frames = until_silent(
            futures::stream::pending::<()>(),
            liveness.clone(),
            Default::default(),
        );
        tokio::spawn(async move {
            tokio::time::sleep(secs(50.0)).await;
            liveness.lock().unwrap().wrote(1_600_000, Instant::now());
        });
        assert_eq!(
            ended_after(Box::pin(frames), start).await,
            secs(150.0) + PONG_RETURN
        );
    }

    /// Once a ping is out, what is written after it queues behind it and cannot
    /// delay its pong: a client that stopped reading is let go even while events
    /// keep coming.
    #[tokio::test(start_paused = true)]
    async fn writes_after_an_unanswered_ping_do_not_postpone_the_end() {
        let liveness = fresh();
        let start = Instant::now();
        liveness.lock().unwrap().wrote(1_600_000, start);
        let frames = until_silent(
            futures::stream::pending::<()>(),
            liveness.clone(),
            Default::default(),
        );
        tokio::spawn(async move {
            for t in 1.. {
                tokio::time::sleep_until(start + secs(t as f64)).await;
                let mut liveness = liveness.lock().unwrap();
                // 16 kB a second, as fast as the link drains.
                liveness.wrote(16_000, Instant::now());
                if t == 20 {
                    liveness.pinged(Instant::now());
                }
            }
        });
        // At 20 s the link is busy until 120 s (100 s of reply, 20 s of events).
        assert_eq!(
            ended_after(Box::pin(frames), start).await,
            secs(120.0) + PONG_RETURN
        );
    }

    /// The writer and the reader together: a 3.2 MB reply, a request at 1 s, and
    /// the pong to the 20 s ping, which reaches the client behind the reply at
    /// 200 s and comes back half a second later. The client then goes silent.
    #[tokio::test(start_paused = true)]
    async fn a_slow_client_reading_a_large_reply_keeps_its_connection() {
        let liveness = fresh();
        let start = Instant::now();
        let (tx, rx) = mpsc::unbounded_channel::<String>();
        let sink = futures::sink::drain::<Message>();
        tokio::spawn(write_to(
            sink,
            rx,
            CancellationToken::new(),
            liveness.clone(),
            test_diag(),
        ));
        tx.send("x".repeat(3_200_000)).unwrap();
        let frames = until_silent(frames_at(vec![1.0, 200.5]), liveness, Default::default());
        assert_eq!(
            ended_after(Box::pin(frames), start).await,
            secs(200.5) + SILENCE_LIMIT
        );
        drop(tx);
    }

    /// With replies queued without a break, the writer still sends a ping each
    /// interval: it is the client's chance to be heard.
    #[tokio::test(start_paused = true)]
    async fn the_writer_pings_while_replies_are_queued() {
        let start = Instant::now();
        let sent = Arc::new(std::sync::Mutex::new(Vec::<(Duration, bool)>::new()));
        let record = sent.clone();
        // Each send takes a second: a slow link.
        let sink = Box::pin(futures::sink::unfold((), move |(), msg: Message| {
            let record = record.clone();
            async move {
                tokio::time::sleep(Duration::from_secs(1)).await;
                let ping = matches!(msg, Message::Ping(_));
                record.lock().unwrap().push((start.elapsed(), ping));
                Ok::<_, std::convert::Infallible>(())
            }
        }));
        let (tx, rx) = mpsc::unbounded_channel::<String>();
        for _ in 0..100 {
            tx.send("reply".to_string()).unwrap();
        }
        let writer = tokio::spawn(write_to(
            sink,
            rx,
            CancellationToken::new(),
            fresh(),
            test_diag(),
        ));
        tokio::time::sleep(PING_INTERVAL + Duration::from_secs(2)).await;
        let first_ping = sent
            .lock()
            .unwrap()
            .iter()
            .find(|(_, ping)| *ping)
            .map(|(at, _)| *at);
        assert!(
            first_ping.is_some_and(|at| at <= PING_INTERVAL + Duration::from_secs(2)),
            "first ping at {:?}",
            first_ping
        );
        drop(tx);
        writer.abort();
    }

    /// A pong that waits behind a large write leaves the writer late: one `ws.pong-late`
    /// warning with the delay and the bytes written before it. An answered-at-once pong
    /// gives none.
    #[tokio::test(start_paused = true)]
    async fn a_pong_queued_behind_a_slow_write_is_logged_as_late() {
        use crate::call_diag::capture;
        // A sink that takes 1.2 s per frame, as a slow link does for a large one.
        let sink = futures::sink::unfold((), |(), _msg: Message| async {
            tokio::time::sleep(Duration::from_millis(1200)).await;
            Ok::<(), std::convert::Infallible>(())
        });
        let sink = Box::pin(sink);
        let stats = Arc::new(ConnStats::default());
        let (tx, rx) = mpsc::unbounded_channel::<String>();
        let writer = tokio::spawn(write_to(
            sink,
            rx,
            CancellationToken::new(),
            fresh(),
            WriterDiag {
                stats: stats.clone(),
                ctx: None,
            },
        ));
        // A large live-query result is queued, then the client's ping arrives.
        let big = "r".repeat(77_777);
        tx.send(big).unwrap();
        stats.ping_arrived(Instant::now());
        tx.send(PONG.to_string()).unwrap();
        drop(tx);
        writer.await.unwrap();

        let late = capture::lines("ws.pong-late", &["bytes_before=77777"]);
        assert_eq!(late.len(), 1, "{late:?}");
        assert_eq!(late[0].level, log::Level::Warn);
        capture::assert_format(&late[0].line);
        assert_eq!(
            capture::field(&late[0].line, "delay_ms").as_deref(),
            Some("2400")
        );
        assert_eq!(stats.bytes_sent(), 77_777 + PONG.len() as u64);
        assert_eq!(stats.frames_sent(), 2);
    }

    #[tokio::test(start_paused = true)]
    async fn a_pong_sent_at_once_is_not_logged() {
        use crate::call_diag::capture;
        use crate::types::RequestContext;
        // This connection's id, so a late pong from another test is not this one's.
        let ctx = RequestContext::operator_for_test().on_connection("pong-on-time");
        let conn = "conn=pong-on-time";
        let stats = ConnStats::default();
        let before = capture::lines("ws.pong-late", &[conn]).len();
        stats.ping_arrived(Instant::now());
        tokio::time::advance(Duration::from_millis(900)).await;
        stats.pong_left(Some(&ctx), 0);
        assert_eq!(capture::lines("ws.pong-late", &[conn]).len(), before);
        // A pong without a ping (a client that sent none) is not counted either.
        stats.pong_left(Some(&ctx), 0);
        assert_eq!(capture::lines("ws.pong-late", &[conn]).len(), before);
    }

    /// A reply already queued when the session ends still leaves, and that send
    /// is counted. The close frame is not a reply. A send that fails adds nothing.
    #[tokio::test]
    async fn a_reply_sent_after_the_session_ends_is_counted() {
        let reply = r#"{"id":"1","error":{"code":401,"message":"ended"}}"#;

        let stats = Arc::new(ConnStats::default());
        let (tx, rx) = mpsc::unbounded_channel::<String>();
        tx.send(reply.to_string()).unwrap();
        drop(tx);
        let session_over = CancellationToken::new();
        session_over.cancel();
        let sink = futures::sink::unfold((), |(), _msg: Message| async {
            Ok::<(), std::convert::Infallible>(())
        });
        write_to(
            Box::pin(sink),
            rx,
            session_over,
            fresh(),
            WriterDiag {
                stats: stats.clone(),
                ctx: None,
            },
        )
        .await;
        assert_eq!(stats.frames_sent(), 1);
        assert_eq!(stats.bytes_sent(), reply.len() as u64);

        let stats = Arc::new(ConnStats::default());
        let (tx, rx) = mpsc::unbounded_channel::<String>();
        tx.send(reply.to_string()).unwrap();
        drop(tx);
        let session_over = CancellationToken::new();
        session_over.cancel();
        let sink = futures::sink::unfold((), |(), _msg: Message| async { Err::<(), ()>(()) });
        write_to(
            Box::pin(sink),
            rx,
            session_over,
            fresh(),
            WriterDiag {
                stats: stats.clone(),
                ctx: None,
            },
        )
        .await;
        assert_eq!(stats.frames_sent(), 0);
        assert_eq!(stats.bytes_sent(), 0);
    }
}

#[cfg(test)]
mod client_ip_tests {
    use super::{client_ip, parse_trusted_proxies};
    use axum::http::HeaderMap;
    use std::net::{IpAddr, SocketAddr};

    fn peer(addr: &str) -> SocketAddr {
        addr.parse().unwrap()
    }

    fn headers(pairs: &[(&'static str, &str)]) -> HeaderMap {
        let mut headers = HeaderMap::new();
        for (name, value) in pairs {
            headers.insert(*name, value.parse().unwrap());
        }
        headers
    }

    /// A peer that is not loopback and not configured keeps its own address.
    #[test]
    fn a_forwarding_header_from_a_non_proxy_peer_stays_the_socket_peer() {
        let peer = peer("203.0.113.50:40000");
        let headers = headers(&[
            ("x-forwarded-for", "198.51.100.9, 192.0.2.8"),
            ("x-real-ip", "198.51.100.8"),
        ]);
        assert_eq!(client_ip(peer, &headers, &[]), "203.0.113.50");
    }

    #[test]
    fn a_loopback_proxy_uses_the_last_forwarded_address() {
        let peer = peer("127.0.0.1:1234");
        let headers = headers(&[("x-forwarded-for", "198.51.100.9, 192.0.2.8")]);
        assert_eq!(client_ip(peer, &headers, &[]), "192.0.2.8");
    }

    #[test]
    fn a_loopback_proxy_without_forwarded_for_uses_x_real_ip() {
        let peer = peer("[::1]:1234");
        let headers = headers(&[("x-real-ip", "192.0.2.8")]);
        assert_eq!(client_ip(peer, &headers, &[]), "192.0.2.8");
    }

    #[test]
    fn a_malformed_forwarding_header_from_a_proxy_stays_the_socket_peer() {
        let peer = peer("127.0.0.1:1234");
        let headers = headers(&[("x-forwarded-for", "not-an-ip"), ("x-real-ip", "192.0.2.8")]);
        assert_eq!(client_ip(peer, &headers, &[]), "127.0.0.1");
        assert_eq!(client_ip(peer, &HeaderMap::new(), &[]), "127.0.0.1");
    }

    #[test]
    fn a_configured_proxy_may_set_the_forwarded_address() {
        let peer = peer("192.0.2.10:443");
        let trusted = parse_trusted_proxies("192.0.2.10, not-an-ip, ::1");
        assert_eq!(
            trusted,
            vec![
                "192.0.2.10".parse::<IpAddr>().unwrap(),
                "::1".parse().unwrap()
            ]
        );
        let headers = headers(&[("x-forwarded-for", "198.51.100.7")]);
        assert_eq!(client_ip(peer, &headers, &trusted), "198.51.100.7");
        assert_eq!(client_ip(peer, &headers, &[]), "192.0.2.10");
    }

    /// `X-Real-IP` is one address. A trusted peer that sends anything else, including
    /// `198.51.100.7, garbage`, is treated as if the header were missing.
    #[test]
    fn a_trusted_peer_x_real_ip_with_extra_text_keeps_the_socket_peer() {
        let peer = peer("192.0.2.10:443");
        let trusted = parse_trusted_proxies("192.0.2.10");
        let malformed = headers(&[("x-real-ip", "198.51.100.7, garbage")]);
        assert_eq!(client_ip(peer, &malformed, &trusted), "192.0.2.10");
        let one = headers(&[("x-real-ip", "198.51.100.7")]);
        assert_eq!(client_ip(peer, &one, &trusted), "198.51.100.7");
    }
}

#[cfg(test)]
mod rpc_timing_tests {
    use crate::api::rpc_session::rpc_timing;
    use crate::rt::time::Instant;
    use std::time::Duration;

    #[test]
    fn both_durations_come_from_one_completion_instant() {
        let received = Instant::now();
        let started = received + Duration::from_millis(40);
        let done = started + Duration::from_millis(2100);
        let (queued, handler, total) = rpc_timing(received, Some(started), done);
        assert_eq!(queued, 40);
        assert_eq!(handler, 2100);
        assert_eq!(total, 2140);
        assert!(total >= handler);
        assert_eq!(queued + handler, total);

        // Cancelled before dispatch: the handler never started.
        let (queued, handler, total) =
            rpc_timing(received, None, received + Duration::from_millis(15));
        assert_eq!(handler, 0);
        assert_eq!(queued, 15);
        assert_eq!(total, 15);
    }
}
