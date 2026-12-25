//! One RPC connection, apart from the socket that carries it: [`Connection`] and [`serve`].
//!
//! A connection takes text frames in (a stream) and puts text frames out (a channel), so the
//! same loop serves the axum WebSocket (`ws_rpc.rs`), the tests that drive it through
//! channels, and the web executor's Worker (`web/session.rs`, frames over `postMessage`).
//! What one connection holds lives here: the request loop, `request.cancel`, the
//! `events.watch` filter, the live queries bound to its `connection_id`, and its query slots.
//!
//! The frames are those of `ws_rpc.rs`'s module doc.

use futures::stream::StreamExt;
use serde_json::{json, Value};
use std::collections::HashMap;
use std::sync::Arc;
use std::time::Duration;

/// Log target for this module's lines. The message loop moved here from `ws_rpc`, but
/// operators filter on `ws_rpc` (LOGGING.md: `runtime.setLogFilter` with `ws_rpc=debug`),
/// so the target name stays `rust_executor::api::ws_rpc`.
const LOG_TARGET: &str = "rust_executor::api::ws_rpc";

use crate::rt::time::Instant;
use tokio::sync::{mpsc, Mutex};
use tokio_util::sync::CancellationToken;

use crate::agent::capabilities::track_last_seen;
use crate::types::RequestContext;

use super::event_interest;
use super::ws_handler::{HandlerMap, WsRpcError};

/// Why a connection whose token stopped working ends: the close frame's reason
/// (`ws_rpc::token_ended_frame`), and the message of the 401 its calls in flight get. It starts
/// with the words a refused request gets (`AuthError::Revoked`), so a call that the close fails
/// reads the same as one the check refuses.
pub(crate) const TOKEN_ENDED_REASON: &str = "Unauthorized access: the token expired or was revoked";

/// Who a connection's caller is, for its log lines: the user's DID, `main` (a grant on the
/// main agent), `admin` (the operator) or `anon`.
pub(crate) fn caller_label(ctx: &RequestContext) -> String {
    if ctx.is_operator() {
        "admin".to_string()
    } else if !ctx.session.is_authenticated() {
        "anon".to_string()
    } else {
        ctx.user_did().unwrap_or("main").to_string()
    }
}

/// What a connection's writer and reader count for its log lines (`[call-diag]`, see
/// `call_diag`): bytes and frames written, and when each app-level ping (`{"type":"ping"}`)
/// arrived, so the writer can tell how late its pong left.
#[derive(Debug, Default)]
pub(crate) struct ConnStats {
    bytes_sent: std::sync::atomic::AtomicU64,
    frames_sent: std::sync::atomic::AtomicU64,
    /// Arrival time of each ping whose pong is still queued, and the bytes written by then.
    /// Pongs leave in the order their pings came: the queue is one FIFO. The timer clock, so a
    /// test that pauses tokio's clock moves it.
    pings: std::sync::Mutex<std::collections::VecDeque<(crate::rt::time::TimerInstant, u64)>>,
}

/// The reply to an app-level ping, as the reader queues it.
pub(crate) const PONG: &str = r#"{"type":"pong"}"#;

/// A pong that leaves the writer later than this after its ping arrived is logged.
const LATE_PONG: Duration = Duration::from_secs(1);

/// An RPC that takes longer than this from its arrival to its reply is logged.
pub(crate) const SLOW_RPC: Duration = Duration::from_secs(2);

/// What [`ConnStats::wrote`] needs of a frame, taken before the writer hands the frame off.
#[derive(Clone, Copy)]
pub(crate) struct Written {
    pub(crate) len: usize,
    pong: bool,
}

impl Written {
    pub(crate) fn of(frame: &str) -> Self {
        Self {
            len: frame.len(),
            pong: frame == PONG,
        }
    }
}

impl ConnStats {
    pub(crate) fn sent(&self, bytes: usize) {
        use std::sync::atomic::Ordering::Relaxed;
        self.bytes_sent.fetch_add(bytes as u64, Relaxed);
        self.frames_sent.fetch_add(1, Relaxed);
    }

    /// The writer wrote a frame it measured with [`Written::of`] before the send: count it as
    /// sent and, when it is a pong, pop the ping the reader recorded for it (logged when
    /// late), so the ping queue does not grow. `queued` is the number of frames still waiting
    /// in the writer. Both writers (the axum socket and the web executor's connection) call
    /// it after each frame they wrote.
    pub(crate) fn wrote(&self, frame: Written, ctx: Option<&RequestContext>, queued: usize) {
        if frame.pong {
            self.pong_left(ctx, queued);
        }
        self.sent(frame.len);
    }

    pub(crate) fn bytes_sent(&self) -> u64 {
        self.bytes_sent.load(std::sync::atomic::Ordering::Relaxed)
    }

    pub(crate) fn frames_sent(&self) -> u64 {
        self.frames_sent.load(std::sync::atomic::Ordering::Relaxed)
    }

    pub(crate) fn ping_arrived(&self, at: crate::rt::time::TimerInstant) {
        let bytes = self.bytes_sent();
        self.pings
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .push_back((at, bytes));
    }

    /// The pong of the oldest ping left the writer now: log it when it was late, with the
    /// bytes written between the ping's arrival and the pong (the pong not counted).
    pub(crate) fn pong_left(&self, ctx: Option<&RequestContext>, queued: usize) {
        let Some((arrived, bytes_then)) = self
            .pings
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .pop_front()
        else {
            return;
        };
        let late = arrived.elapsed();
        if late > LATE_PONG {
            crate::call_diag!(
                target: LOG_TARGET,
                log::Level::Warn,
                "ws.pong-late",
                "did" => ctx.map_or("-".to_string(), caller_label),
                "conn" => ctx.and_then(|c| c.connection_id.clone()).unwrap_or_default(),
                "delay_ms" => late.as_millis(),
                "bytes_before" => self.bytes_sent().saturating_sub(bytes_then),
                "queued_after" => queued,
            );
        }
    }
}

/// Per-connection registry of in-flight request ids → cancellation
/// tokens.  A client cancels an in-flight request by sending
/// `{"id": "<some-cancel-id>", "type": "request.cancel",
///   "params": {"targetId": "<original-request-id>"}}`.
/// The dispatcher cancels the matching tokens: `.0` drops the call's
/// future unless a mutation has attempted a language interaction; `.1` is
/// its `ctx.cancel_token`, which stops its eval.
type InflightRegistry = Arc<Mutex<HashMap<String, (CancellationToken, CancellationToken)>>>;

pub(crate) type EventStream = std::pin::Pin<Box<dyn futures::Stream<Item = String> + Send>>;

/// Per-connection state: what the reader needs to answer a message.
pub(crate) struct Connection {
    /// Bounded Origin header: evidence, never authentication.
    pub(crate) origin: String,
    handler_map: Arc<HandlerMap>,
    /// Carries the session that every request checks again.
    ctx: Arc<RequestContext>,
    /// Fires when the token stops working: a failed check, the end of its grant (a child of
    /// the grant's token, so a revocation closes the connection at once) or its expiry
    /// ([`Session::over`](crate::agent::session::Session::over), watched by `serve`). It
    /// cancels the calls in flight, and the connection then closes, so the client
    /// authenticates again instead of waiting on a socket that answers nothing.
    pub(crate) session_over: CancellationToken,
    tx: mpsc::UnboundedSender<String>,
    inflight: InflightRegistry,
    interest: event_interest::SharedInterest,
    /// Dispatched calls still running.
    calls: std::sync::Mutex<crate::rt::JoinSet<()>>,
    /// Fires when the connection closes (and with `session_over`, its parent). Every call's
    /// `ctx.cancel_token` is a child of it, so closing the socket stops the eval of any
    /// query still running — its first result has nobody left to receive it, and an
    /// abandoned one kept a blocking thread busy for minutes (#1595). A call that opens
    /// a live query drops with it; other calls still finish, so a write the client sent
    /// completes, and a subscribe that lands after the close is swept as its call ends.
    closed: CancellationToken,
    /// Bounds how many calls that open a live query one connection runs at once; the rest
    /// wait their turn. A client that gives up on its subscribe call and asks again (the waker
    /// retried every 30 s) piled up one first-result computation per attempt: ~200 busy
    /// threads on staging (#1595).
    opening: Arc<tokio::sync::Semaphore>,
    /// Bounds how many query-running calls one connection evaluates at once (#1736):
    /// `perspective.querySparql`, `perspective.getLinks`, `perspective.modelQuery`,
    /// `perspective.evaluateGetters` and `perspective.subscribe`. A call acquires one slot in
    /// `sparql_store::query_gate`, which hangs the permit on the eval's stop:
    /// the slot frees only when the blocking evaluation has actually ended,
    /// not when the call's future ends.
    queries: Arc<tokio::sync::Semaphore>,
    /// What the connection's log lines count (`[call-diag]`).
    pub(crate) stats: Arc<ConnStats>,
}

/// How many calls that open a live query one connection runs at once (see
/// [`Connection::opening`]).
pub(crate) const MAX_OPENING_LIVE_QUERIES: usize = 8;

/// How many SPARQL evaluations one connection runs at once (see
/// [`Connection::queries`]): 8, the same bound the opening cap already set —
/// each Oxigraph eval is a blocking thread, so 8 keeps one connection from
/// taking every blocking slot the way 83 mention re-checks did on staging.
pub(crate) const MAX_RUNNING_QUERIES_PER_CONNECTION: usize = 8;

impl Connection {
    /// A connection whose replies and events go to `tx`.
    pub(crate) fn new(
        handler_map: Arc<HandlerMap>,
        ctx: Arc<RequestContext>,
        tx: mpsc::UnboundedSender<String>,
    ) -> Self {
        // A grant revoked before this line has already fired, so its child starts cancelled:
        // no window in which a revoked token's connection stays open.
        let session_over = ctx.session.ended();
        let closed = session_over.child_token();
        Self {
            origin: "-".into(),
            handler_map,
            ctx,
            session_over,
            tx,
            inflight: Default::default(),
            interest: Default::default(),
            calls: Default::default(),
            closed,
            opening: Arc::new(tokio::sync::Semaphore::new(MAX_OPENING_LIVE_QUERIES)),
            queries: Arc::new(tokio::sync::Semaphore::new(
                MAX_RUNNING_QUERIES_PER_CONNECTION,
            )),
            stats: Default::default(),
        }
    }

    /// The events this connection asked for with `events.watch`: its event stream reads it.
    pub(crate) fn interest(&self) -> event_interest::SharedInterest {
        self.interest.clone()
    }

    /// Handle one text message from the client.
    pub(crate) async fn handle_text(&self, text: &str) {
        let tx = &self.tx;
        let received = Instant::now();

        // Parse JSON
        let parsed: Value = match serde_json::from_str(text) {
            Ok(v) => v,
            Err(_) => {
                let _ = tx.send(json!({"error":{"code":400,"message":"Invalid JSON"}}).to_string());
                return;
            }
        };

        // Handle ping/pong keepalive
        if parsed.get("type").and_then(|v| v.as_str()) == Some("ping") {
            self.stats
                .ping_arrived(crate::rt::time::TimerInstant::now());
            let _ = tx.send(PONG.to_string());
            return;
        }

        // Extract id and type
        let id = parsed
            .get("id")
            .and_then(|v| v.as_str())
            .unwrap_or("")
            .to_string();
        let msg_type = match parsed.get("type").and_then(|v| v.as_str()) {
            Some(t) => t.to_string(),
            None => {
                let _ = tx.send(
                    json!({"id": id, "error":{"code":400,"message":"Missing 'type' field"}})
                        .to_string(),
                );
                return;
            }
        };

        let params = parsed.get("params").cloned().unwrap_or(json!({}));

        // `events.watch` / `events.unwatch` set this connection's event
        // filter (see `event_interest`), so they are handled inline too.
        if let Some(reply) = event_interest::handle_control(
            &msg_type,
            &Value::String(id.clone()),
            &params,
            &self.interest,
        ) {
            // A watch that names `boot-progress` gets the last progress on
            // this connection alone — a client that connects mid-boot (or
            // after it) sees where boot stands without waiting for the next
            // language. Web executor only; native boots before it serves.
            #[cfg(target_arch = "wasm32")]
            if msg_type == event_interest::WATCH {
                crate::language_host::install::replay_boot_progress(
                    &self.interest,
                    self.ctx.connection_id.as_deref(),
                );
            }
            let _ = tx.send(reply);
            return;
        }

        // ── `request.cancel` is dispatched inline ────────────────────────
        //
        // It needs access to the per-connection in-flight registry, so we
        // can't route it through the global HandlerMap.  The shape is:
        //   { id: "<cancel-msg-id>", type: "request.cancel",
        //     params: { targetId: "<original-request-id>" } }
        // and the reply is:
        //   { id: "<cancel-msg-id>",
        //     result: { cancelled: true|false, targetId: "..." } }
        //
        // `cancelled: false` is returned when the target id isn't in
        // flight — could mean it already completed, was already
        // cancelled, or never existed.  Always idempotent.
        if msg_type == "request.cancel" {
            let target_id = params
                .get("targetId")
                .and_then(|v| v.as_str())
                .map(|s| s.to_string())
                .unwrap_or_default();
            let mut guard = self.inflight.lock().await;
            let cancelled = if let Some((drop_token, ctx_token)) = guard.remove(&target_id) {
                drop_token.cancel();
                ctx_token.cancel();
                true
            } else {
                false
            };
            drop(guard);
            let _ = tx.send(
                json!({
                    "id": id,
                    "result": { "cancelled": cancelled, "targetId": target_id }
                })
                .to_string(),
            );
            return;
        }

        // Allocate the request's CancellationTokens and stash them in
        // the registry under the request id.  If the client sends
        // `request.cancel`, the drop token's race fires immediately and we
        // reply with an `AbortError` (code 499), unless language effects require
        // the mutation to finish and report its result.
        let opens_live_query = self.handler_map.opens(&msg_type);
        // Two tokens, two jobs:
        // - `drop_token` drops the call's future unless language effects have
        //   started, on
        //   `request.cancel` or the session ending — and, for a call that
        //   opens a live query, on the connection closing too (#1595: its
        //   first result has nobody left to receive it). So is a key login: its
        //   minted grant needs the connection to reach its answer, so it is
        //   dropped (and the grant ended) with it rather than left live without
        //   one. Other calls still finish once the socket closes: their evals
        //   end on `ctx_token`, and a subscribe that still completes is swept as
        //   the call ends (the dispose loop in `serve`).
        // - `ctx_token` (a `closed` child) rides `req_ctx` into the eval gate:
        //   a `request.cancel`, the connection closing, a revocation or an
        //   expiry stops the call's eval — for every query-running method, not
        //   only live-query openers (#1736). `request.cancel` cancels both.
        let ends_with_connection = opens_live_query || msg_type == "user.loginWithKey";
        let drop_token = if ends_with_connection {
            self.closed.child_token()
        } else {
            self.session_over.child_token()
        };
        let ctx_token = self.closed.child_token();
        let opening = opens_live_query.then(|| self.opening.clone());
        let queries = self.queries.clone();
        {
            let mut guard = self.inflight.lock().await;
            guard.insert(id.clone(), (drop_token.clone(), ctx_token.clone()));
        }

        // An event that names a member twice, which `params` (a `Value`) no longer shows.
        let refused = super::identity_ws::duplicate_member_refusal(&msg_type, text);
        let handler_map = self.handler_map.clone();
        let base_ctx = self.ctx.clone();
        let origin = self.origin.clone();
        let inflight = self.inflight.clone();
        let session_over = self.session_over.clone();
        let tx = tx.clone();
        let mut calls = self.calls.lock().unwrap_or_else(|e| e.into_inner());
        while calls.try_join_next().is_some() {}
        calls.spawn(async move {
            // Check the session again on every request: expiry and revokeToken() take
            // effect at once for open connections, and end the connection.
            if let Err(e) = base_ctx.session.check() {
                // Remove the inflight entry BEFORE sending the terminal
                // reply — same ordering as the normal-completion path
                // below, and for the same reason: a `request.cancel`
                // landing in the gap between send and remove would find
                // the token, cancel it, and report `cancelled: true` for
                // a request that already got its (401) answer.
                let mut guard = inflight.lock().await;
                guard.remove(&id);
                drop(guard);
                let _ = tx.send(
                    json!({"id": id, "error": {"code": 401, "message": e.to_string()}}).to_string(),
                );
                session_over.cancel();
                return;
            }
            // Refresh last_seen on every RPC dispatch so long-lived
            // connections don't appear stale. Internally throttled to one
            // DB write per 5 minutes per user.
            if let Some(did) = base_ctx.user_did() {
                track_last_seen(did).await;
            }

            // Build a per-request context that carries the cancel token,
            // so handlers can clone it into long-running operations.
            let mut req_ctx = (*base_ctx).clone();
            req_ctx.cancel_token = Some(ctx_token.clone());
            req_ctx.query_slots = Some(queries);
            let req_ctx = Arc::new(req_ctx);
            let handler_started = std::sync::OnceLock::new();

            // Race the handler against a `request.cancel` or the session
            // ending. After a mutation attempts a language interaction it finishes
            // to return its minted ids or partial-effects error. Otherwise we
            // drop the handler future on cancel — its eval
            // gate's drop stops the work it was doing (e.g. a
            // `spawn_blocking` SPARQL eval inside Oxigraph) — the network
            // reply is skipped and the first select arm fires first.
            // A socket that merely closed does not fire `drop_token`:
            // `ctx_token` still stops the call's eval, and the call ends
            // with it.
            let ((response, model_fields), phases) = crate::call_diag::timed(crate::call_diag::model::collect(async {
                let result = crate::perspectives::perspective_instance::complete_started_interaction_commands(async {
                    // Waits for a turn, cancellably: `request.cancel` drops the
                    // wait with the call's future; the connection closing ends
                    // it on `ctx_token` — a queued live query has nobody left
                    // to receive its first result.
                    let _turn = match opening {
                        Some(opening) => match tokio::select! {
                            p = opening.acquire_owned() => p.ok(),
                            _ = ctx_token.cancelled() => None,
                        } {
                            Some(permit) => Some(permit),
                            None => {
                                return Err(WsRpcError {
                                    data: None,
                                    code: 499,
                                    message: "Request cancelled by client".to_string(),
                                });
                            }
                        },
                        None => None,
                    };
                    let _ = handler_started.set(Instant::now());
                    match refused {
                        // The access answer first: a caller the guard refuses learns nothing
                        // of its frame.
                        Some(e) => handler_map
                            .admit(&msg_type, &params, &req_ctx)
                            .await
                            .and(Err(e)),
                        None => handler_map.dispatch(&msg_type, params, req_ctx).await,
                    }
                }, drop_token.cancelled()).await;
                match result {
                    Some(Ok(val)) => json!({"id": id, "result": val}),
                    Some(Err(e)) => json!({"id": id, "error": e.to_wire()}),
                    None => {
                        if session_over.is_cancelled() {
                            json!({"id": id, "error": {"code": 401, "message": TOKEN_ENDED_REASON}})
                        } else {
                            // 499 mirrors nginx's "Client Closed Request" status —
                            // the OpenAPI SDKs and most HTTP clients recognise it.
                            json!({"id": id, "error": {"code": 499, "message": "Request cancelled by client"}})
                        }
                    }
                }
            })).await;
            // Clean up the registry entry BEFORE sending the response —
            // otherwise a late `request.cancel` arriving between the send
            // and the remove would find the token, cancel it, and report
            // success even though the response already left.
            let mut guard = inflight.lock().await;
            guard.remove(&id);
            drop(guard);
            let response = response.to_string();
            let done = Instant::now();
            let total = done.saturating_duration_since(received);
            if let Some(reason) = rpc_trigger(total, response.len()) {
                let (queued_ms, handler_ms, total_ms) =
                    rpc_timing(received, handler_started.get().copied(), done);
                let mut fields = vec![
                    ("method", msg_type), ("did", caller_label(&base_ctx)),
                    ("conn", base_ctx.connection_id.clone().unwrap_or_default()),
                    ("origin", origin), ("reason", reason.to_string()),
                    ("kind", if opens_live_query { "initial" } else { "response" }.into()),
                    ("queued_ms", queued_ms.to_string()), ("handler_ms", handler_ms.to_string()),
                    ("total_ms", total_ms.to_string()), ("response_bytes", response.len().to_string()),
                    ("outcome", outcome(&response)),
                ];
                fields.extend(model_fields);
                // Where the store's share went: the SPARQL queries the call awaited (the
                // `query_timing` debug log has their text).
                let sparql_n = phases.iter().filter(|(n, _)| *n == "sparql").count();
                if sparql_n > 0 {
                    fields.push(("sparql_ms", crate::call_diag::phase_ms(&phases, "sparql").to_string()));
                    fields.push(("sparql_n", sparql_n.to_string()));
                }
                crate::call_diag::emit(log::Level::Warn, LOG_TARGET, "rpc.slow", &fields);
            }
            let _ = tx.send(response);
        });
    }
}

/// Strict thresholds: exactly 1 MB or 2 s alone do not trigger.
fn rpc_trigger(total: Duration, bytes: usize) -> Option<&'static str> {
    match (total > SLOW_RPC, bytes > 1_000_000) {
        (true, true) => Some("slow,size"),
        (true, false) => Some("slow"),
        (false, true) => Some("size"),
        (false, false) => None,
    }
}
#[cfg(test)]
mod size_trigger_tests {
    use super::*;
    #[test]
    fn strict_size_and_latency_thresholds() {
        assert_eq!(rpc_trigger(SLOW_RPC, 1_000_000), None);
        assert_eq!(rpc_trigger(Duration::ZERO, 1_000_001), Some("size"));
        assert_eq!(
            rpc_trigger(SLOW_RPC + Duration::from_nanos(1), 0),
            Some("slow")
        );
        assert_eq!(
            rpc_trigger(SLOW_RPC + Duration::from_nanos(1), 1_000_001),
            Some("slow,size")
        );
    }
}

/// Milliseconds queued before the handler, inside the handler, and in total, all measured
/// at one completion instant `done`. `started` is `None` when the call was cancelled before
/// dispatch: the handler time is then zero and the whole wait is queued.
pub(crate) fn rpc_timing(
    received: Instant,
    started: Option<Instant>,
    done: Instant,
) -> (u128, u128, u128) {
    let total = done.saturating_duration_since(received);
    let handler = started.map_or(Duration::ZERO, |at| done.saturating_duration_since(at));
    let queued = started.map_or(total, |at| at.saturating_duration_since(received));
    (queued.as_millis(), handler.as_millis(), total.as_millis())
}

/// `ok`, or `error:<code>`, from a reply's JSON text.
fn outcome(response: &str) -> String {
    serde_json::from_str::<Value>(response)
        .ok()
        .and_then(|v| v.get("error").and_then(|e| e.get("code")).cloned())
        .map_or("ok".to_string(), |code| format!("error:{code}"))
}

/// Serve one connection until `incoming` ends or the token stops working. A transport
/// supplies only frames in (`incoming`) and frames out (the connection's `tx`): the event
/// stream comes from the connection's own context. An authenticated session gets
/// `build_event_stream` with the connection's [`Connection::interest`] and its
/// `connection_id`; an anonymous one (no token, for example on an executor that has an admin
/// credential) gets a stream that never yields. The stream carries the updates of the live
/// queries this connection opens, watched or not.
pub(crate) async fn serve<S>(conn: Connection, incoming: S)
where
    S: futures::Stream<Item = String>,
{
    let events: EventStream = if conn.ctx.session.is_authenticated() {
        super::events_ws::build_event_stream(
            conn.ctx.session.clone(),
            conn.interest(),
            conn.ctx.connection_id.clone(),
        )
        .await
    } else {
        Box::pin(futures::stream::pending())
    };
    serve_with_events(conn, incoming, events).await;
}

/// [`serve`] with a given event stream: answer each client message and forward `events`, a
/// stream built with the connection's [`Connection::interest`] and its `connection_id`. Tests
/// use it to supply a stream for a listener of their choice. When the
/// client is gone the event task stops, the connection's subscriptions end,
/// and calls still in flight finish and reply to `tx`. `events` ends when the
/// token stops working (see `build_event_stream`), and that ends the session
/// too.
pub(crate) async fn serve_with_events<S>(conn: Connection, incoming: S, mut events: EventStream)
where
    S: futures::Stream<Item = String>,
{
    let tx_events = conn.tx.clone();
    let event_session_over = conn.session_over.clone();
    let event_ctx = conn.ctx.clone();
    let event_origin = conn.origin.clone();
    let event_task = crate::rt::spawn(async move {
        while let Some(msg) = events.next().await {
            if rpc_trigger(Duration::ZERO, msg.len()).is_some() {
                // Inspect routing metadata only, never update payloads.
                if let Ok(value) = serde_json::from_str::<Value>(&msg) {
                    if value["type"] == "query-subscription-update" {
                        crate::call_diag!(target: LOG_TARGET, log::Level::Warn, "rpc.slow",
                            "reason" => "size", "kind" => "update",
                            "method" => "query-subscription-update",
                            "did" => caller_label(&event_ctx),
                            "conn" => event_ctx.connection_id.as_deref().unwrap_or_default(),
                            "origin" => event_origin,
                            "perspective" => crate::call_diag::model::bounded(value["uuid"].as_str().unwrap_or("-"), 128),
                            "subscription" => crate::call_diag::model::bounded(value["subscriptionId"].as_str().unwrap_or("-"), 64),
                            "response_bytes" => msg.len(),
                        );
                    }
                }
            }
            if tx_events.send(msg).is_err() {
                return;
            }
        }
        // The stream ends when the token stops working.
        event_session_over.cancel();
    });

    let over = conn.ctx.session.over();
    tokio::pin!(incoming, over);
    loop {
        // Biased: a request already received is answered before the session's end is: it
        // gets its 401 from the session check rather than no answer. `over` is ready at once
        // for a grant that expired before the connection opened.
        let text = tokio::select! {
            biased;
            _ = conn.session_over.cancelled() => break,
            text = incoming.next() => text,
            _ = &mut over => {
                conn.session_over.cancel();
                break;
            }
        };
        let Some(text) = text else { break };
        conn.handle_text(&text).await;
    }

    event_task.abort();
    let _ = event_task.await;
    // Nobody receives the first result of a live query still opening.
    conn.closed.cancel();

    // End the live queries now. A subscribe still in flight adds one after
    // this sweep, so sweep again as each call ends.
    let dispose = || async {
        if let Some(connection_id) = &conn.ctx.connection_id {
            crate::perspectives::dispose_connection_subscriptions(connection_id).await;
        }
    };
    dispose().await;
    let mut calls = std::mem::take(&mut *conn.calls.lock().unwrap_or_else(|e| e.into_inner()));
    while calls.join_next().await.is_some() {
        dispose().await;
    }
}
