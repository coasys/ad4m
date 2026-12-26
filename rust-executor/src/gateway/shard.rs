//! The gateway that routes each call, not each connection ("shard mode").
//!
//! A client keeps one WebSocket to `<home>.<base_domain>`. The gateway reads every JSON-RPC
//! call and sends it to the instance that holds what it names:
//!
//! - a call that names a perspective (the guard table says which param, see
//!   `HandlerMap::perspective_methods`) goes to the instance the directory places that
//!   perspective on ([`crate::directory::ShardView`]); a perspective the directory does not
//!   know is on the member's home instance;
//! - every other call goes to the home instance;
//! - `perspective.all` goes to the home and every instance that holds a shard of the member,
//!   and the lists are merged by uuid;
//! - `events.watch` and `events.unwatch` go to every backend, and a backend opened later gets
//!   the watch when it opens.
//!
//! The gateway holds one socket per backend instance (opened on first use) and gives every
//! call it forwards a gateway id (`g<n>`), so replies of several backends never clash; the
//! client's id is put back on the reply.
//!
//! **Moves.** A route is cached by perspective. A call that reaches the source of a move is
//! refused by its write gate (`503 perspective-moving`), or, after the release, finds no
//! perspective (`404`): either way the gateway forgets the route and asks the directory. A
//! shard the directory says is `moving` holds the call (with a backoff, up to the hold
//! deadline). Other perspectives are not held.
//!
//! **Subscriptions.** The gateway records every `perspective.subscribe` it forwards. When the
//! source of a move announces the removal of the perspective (`perspective-removed`) and the
//! directory says the perspective is elsewhere, the gateway subscribes again on the new
//! instance with the same parameters and sends the client one update that carries the whole
//! result at the next revision; later updates of the new instance are renumbered to continue
//! from there. The client sees one subscription that never ended.
//!
//! The spike authenticates to a backend with a credential the config supplies per instance
//! (a stand-in for the member's own key login on each node); the client's own credential is
//! not checked here.

use super::router::NodeRouter;
use super::session::{connect_once, Upstream};
use super::{Forward, GatewayError};
use crate::api::guards::IdParam;
use crate::directory::client::DirectoryClient;
use crate::directory::{DirectoryReply, DirectoryRequest, ShardState, ShardView};
use axum::extract::ws::{Message, WebSocket, WebSocketUpgrade};
use axum::http::HeaderMap;
use axum::response::{IntoResponse, Response};
use futures::{SinkExt, StreamExt};
use serde_json::{json, Value};
use std::collections::HashMap;
use std::net::SocketAddr;
use std::sync::atomic::{AtomicU64, Ordering::Relaxed};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};
use tokio::sync::{mpsc, oneshot};
use tokio_tungstenite::tungstenite::Message as UpMessage;
use tokio_util::sync::CancellationToken;

/// The operator credential of an instance: how the gateway opens a backend socket.
pub type Credentials = Arc<dyn Fn(&str) -> String + Send + Sync>;

/// Turns on shard mode of a gateway.
#[derive(Clone)]
pub struct ShardConfig {
    pub credentials: Credentials,
}

/// What the shard-mode gateway did, since it started.
#[derive(Default)]
pub struct ShardStats {
    /// Calls the client sent.
    pub calls: AtomicU64,
    /// Times a call waited for a route or tried again after a move.
    pub holds: AtomicU64,
    /// Subscriptions opened again on a new instance.
    pub resubscribes: AtomicU64,
    /// Updates a subscription got from an instance it has left (sent before the move, arriving
    /// after the whole result of the new instance): the whole result covers them, so they are
    /// dropped.
    pub dropped_updates: AtomicU64,
    /// Writes whose reply was lost with the backend's socket and that were not sent again
    /// (the client got a 503: it may have been done).
    pub unsure_writes: AtomicU64,
    /// Writes whose reply was lost and that were sent again.
    pub resent_writes: AtomicU64,
}

/// What every session of a shard-mode gateway shares.
pub struct Front {
    router: Arc<NodeRouter>,
    directory: DirectoryClient,
    credentials: Credentials,
    hold_deadline: Duration,
    /// The param that names the perspective, by method.
    methods: HashMap<String, IdParam>,
    /// The methods that only read.
    reads: std::collections::HashSet<String>,
    /// Where each perspective is, as the directory last said, for the ones that are `placed`.
    routes: Mutex<HashMap<String, ShardView>>,
    pub stats: Arc<ShardStats>,
}

impl Front {
    pub fn new(
        cfg: &ShardConfig,
        router: Arc<NodeRouter>,
        directory: DirectoryClient,
        hold_deadline: Duration,
    ) -> Front {
        let map = crate::api::ws_handler::build_handler_map();
        let methods = map
            .perspective_methods()
            .into_iter()
            .map(|(name, id)| (name.to_string(), id))
            .collect();
        let reads = map.read_methods().into_iter().map(String::from).collect();
        Front {
            router,
            directory,
            credentials: cfg.credentials.clone(),
            hold_deadline,
            methods,
            reads,
            routes: Mutex::new(HashMap::new()),
            stats: Arc::new(ShardStats::default()),
        }
    }

    async fn ask(&self, request: DirectoryRequest) -> Result<DirectoryReply, String> {
        self.directory
            .send(request, 10_000)
            .await
            .map_err(|e| e.to_string())
    }

    /// Whether a call of `kind` whose reply was lost may be sent again: it reads, or it does
    /// the same twice.
    fn may_resend(&self, kind: &str) -> bool {
        self.reads.contains(kind) || STAMPED.contains(&kind) || REPEATABLE.contains(&kind)
    }

    fn forget(&self, perspective: &str) {
        self.routes.lock().unwrap().remove(perspective);
    }

    async fn dial(
        &self,
        instance: &str,
        peer: SocketAddr,
        deadline: Instant,
    ) -> Result<Upstream, GatewayError> {
        let forward = Forward {
            tenant: instance.to_string(),
            path_and_query: format!(
                "/api/v1/ws?token={}",
                urlencoding::encode(&(self.credentials)(instance))
            ),
            headers: HeaderMap::new(),
        };
        self.router
            .run(instance, deadline, |route| {
                let forward = forward.clone();
                async move { connect_once(&route, &forward, peer).await }
            })
            .await?
            .map(|(upstream, _)| upstream)
            .map_err(|e| GatewayError::Failed(format!("the socket of {instance}: {e}")))
    }
}

/// Dials the member's home, then accepts the client's upgrade and serves calls.
pub(crate) async fn open(
    ws: WebSocketUpgrade,
    front: Arc<Front>,
    home: String,
    peer: SocketAddr,
) -> Response {
    let deadline = Instant::now() + front.hold_deadline;
    let upstream = match front.dial(&home, peer, deadline).await {
        Ok(upstream) => upstream,
        Err(e) => return e.into_response(),
    };
    ws.on_upgrade(move |socket| serve(socket, front, home, peer, upstream))
}

/// A subscription the client opened, as the gateway keeps it.
struct Sub {
    uuid: String,
    /// The parameters of the `perspective.subscribe` call, to subscribe again.
    params: Value,
    /// The instance whose updates the client gets. Empty while the first subscribe is open.
    instance: String,
    /// The instance a subscribe is open on: its updates wait in `queue`.
    target: Option<String>,
    queue: Vec<Value>,
    /// The last revision the client got.
    last: u64,
    /// Added to the revision of the instance's updates.
    offset: i64,
}

struct Backend {
    tx: mpsc::UnboundedSender<UpMessage>,
}

/// One client socket.
struct Sess {
    front: Arc<Front>,
    home: String,
    peer: SocketAddr,
    out: mpsc::UnboundedSender<Message>,
    backends: tokio::sync::Mutex<HashMap<String, Arc<Backend>>>,
    /// Calls sent to a backend that wait for a reply, by gateway id.
    pending: Mutex<HashMap<String, (String, oneshot::Sender<Value>)>>,
    seq: AtomicU64,
    watch: Mutex<Option<Value>>,
    subs: Mutex<HashMap<String, Sub>>,
    ended: CancellationToken,
    /// Instances whose socket ended: a task of `serve` opens their live queries again.
    lost_tx: mpsc::UnboundedSender<String>,
}

/// What came of one try of a call on one backend.
enum Tried {
    Reply(Value),
    /// The call never went out: the backend is not there, the route is stale.
    Lost,
    /// The call went out and the backend's socket ended before its reply: the call may have
    /// been done.
    Dropped,
    Timeout,
}

/// The writes whose links a gateway signs at a time it sets once per call (`at` of the
/// frame). A second attempt writes the same link, not another, so these may be sent again
/// after a lost reply.
const STAMPED: &[&str] = &[
    "perspective.addLink",
    "perspective.addLinks",
    "perspective.updateLink",
];

/// The writes that are the same when done twice, though not stamped: a link that comes
/// signed (its timestamp is its own) and the removal of links.
const REPEATABLE: &[&str] = &[
    "perspective.addLinkExpression",
    "perspective.removeLink",
    "perspective.removeLinks",
];

async fn serve(
    socket: WebSocket,
    front: Arc<Front>,
    home: String,
    peer: SocketAddr,
    upstream: Upstream,
) {
    let (mut client_tx, mut client_rx) = socket.split();
    let (out, mut out_rx) = mpsc::unbounded_channel::<Message>();
    let (lost_tx, mut lost_rx) = mpsc::unbounded_channel::<String>();
    let sess = Arc::new(Sess {
        front,
        home: home.clone(),
        peer,
        out,
        backends: tokio::sync::Mutex::new(HashMap::new()),
        pending: Mutex::new(HashMap::new()),
        seq: AtomicU64::new(0),
        watch: Mutex::new(None),
        subs: Mutex::new(HashMap::new()),
        ended: CancellationToken::new(),
        lost_tx,
    });
    {
        let sess = sess.clone();
        tokio::spawn(async move {
            loop {
                tokio::select! {
                    instance = lost_rx.recv() => match instance {
                        Some(instance) => sess.reopen_queries(&instance).await,
                        None => break,
                    },
                    _ = sess.ended.cancelled() => break,
                }
            }
        });
    }
    sess.adopt(&home, upstream).await;
    let writer = {
        let ended = sess.ended.clone();
        tokio::spawn(async move {
            while let Some(message) = out_rx.recv().await {
                let closing = matches!(message, Message::Close(_));
                if client_tx.send(message).await.is_err() || closing {
                    break;
                }
            }
            ended.cancel();
        })
    };
    loop {
        let frame = tokio::select! {
            frame = client_rx.next() => frame,
            _ = sess.ended.cancelled() => break,
        };
        match frame {
            Some(Ok(Message::Text(text))) => {
                let sess = sess.clone();
                tokio::spawn(async move { sess.call(text.as_str()).await });
            }
            Some(Ok(Message::Close(_))) | Some(Err(_)) | None => break,
            Some(Ok(_)) => {}
        }
    }
    sess.ended.cancel();
    let _ = writer.await;
}

fn text(value: &Value) -> Message {
    Message::Text(value.to_string().into())
}

fn error_reply(id: &Value, code: u16, message: &str) -> Value {
    json!({"id": id, "error": {"code": code, "message": message}})
}

/// The code and message of an `error` reply.
fn error_of(reply: &Value) -> Option<(u64, String)> {
    let error = reply.get("error")?;
    Some((
        error["code"].as_u64().unwrap_or(0),
        error["message"].as_str().unwrap_or("").to_string(),
    ))
}

/// Whether the error says the perspective is not on the instance (it moved away).
fn says_not_here(code: u64, message: &str) -> bool {
    let m = message.to_ascii_lowercase();
    (code == 404 || code == 500 || code == 400)
        && m.contains("perspective")
        && m.contains("not found")
}

impl Sess {
    /// Takes over an open backend socket: a writer, and a reader that routes what comes in.
    async fn adopt(self: &Arc<Self>, instance: &str, upstream: Upstream) -> Arc<Backend> {
        let (mut up_tx, mut up_rx) = upstream.split();
        let (tx, mut rx) = mpsc::unbounded_channel::<UpMessage>();
        let backend = Arc::new(Backend { tx });
        self.backends
            .lock()
            .await
            .insert(instance.to_string(), backend.clone());
        // The watch the client set reaches a backend that opens later.
        if let Some(watch) = self.watch.lock().unwrap().clone() {
            let _ = backend.tx.send(UpMessage::text(
                json!({"id": self.gid(), "type": "events.watch", "params": backend_watch(&watch)})
                    .to_string(),
            ));
        }
        let ended = self.ended.clone();
        tokio::spawn(async move {
            loop {
                tokio::select! {
                    m = rx.recv() => match m {
                        Some(m) => if up_tx.send(m).await.is_err() { break },
                        None => break,
                    },
                    _ = ended.cancelled() => break,
                }
            }
            let _ = up_tx.close().await;
        });
        let sess = self.clone();
        let instance = instance.to_string();
        let mine = backend.clone();
        tokio::spawn(async move {
            loop {
                let frame = tokio::select! {
                    frame = up_rx.next() => frame,
                    _ = sess.ended.cancelled() => return,
                };
                match frame {
                    Some(Ok(UpMessage::Text(raw))) => sess.from_backend(&instance, raw.as_str()),
                    Some(Ok(UpMessage::Close(_))) | Some(Err(_)) | None => break,
                    Some(Ok(_)) => {}
                }
            }
            sess.lost(&instance, &mine).await;
        });
        backend
    }

    fn gid(&self) -> String {
        format!("g{}", self.seq.fetch_add(1, Relaxed))
    }

    /// A backend socket ended: its calls in flight are lost, and its live queries are opened
    /// again on the instance that holds the perspective now.
    async fn lost(self: &Arc<Self>, instance: &str, backend: &Arc<Backend>) {
        {
            let mut backends = self.backends.lock().await;
            if backends
                .get(instance)
                .is_some_and(|b| Arc::ptr_eq(b, backend))
            {
                backends.remove(instance);
            }
        }
        // Dropping the senders fails the calls that wait on this instance.
        self.pending
            .lock()
            .unwrap()
            .retain(|_, (to, _)| to != instance);
        if self.ended.is_cancelled() {
            return;
        }
        // The client's socket stays open: the next call dials the instance again.
        let _ = self.lost_tx.send(instance.to_string());
    }

    /// Opens the live queries that were on `instance` again where their perspectives are now (an
    /// instance that restarts answers once its node has started it).
    async fn reopen_queries(self: &Arc<Self>, instance: &str) {
        let mut uuids: Vec<String> = self
            .subs
            .lock()
            .unwrap()
            .values()
            .filter(|s| s.instance == instance)
            .map(|s| s.uuid.clone())
            .collect();
        uuids.sort();
        uuids.dedup();
        for uuid in uuids {
            self.resubscribe(&uuid, instance).await;
        }
    }

    /// One frame from a backend: a reply to a call, or an event.
    fn from_backend(self: &Arc<Self>, instance: &str, raw: &str) {
        let Ok(frame) = serde_json::from_str::<Value>(raw) else {
            return;
        };
        let kind = frame.get("type").and_then(Value::as_str).unwrap_or("");
        if kind.is_empty() {
            if let Some(gid) = frame.get("id").and_then(Value::as_str) {
                let waiting = self.pending.lock().unwrap().remove(gid);
                if let Some((_, tx)) = waiting {
                    let _ = tx.send(frame);
                }
            }
            return;
        }
        match kind {
            "query-subscription-update" => self.update(instance, frame),
            "perspective-removed" | "perspective-added" => {
                let sess = self.clone();
                let instance = instance.to_string();
                tokio::spawn(async move { sess.membership(&instance, frame).await });
            }
            _ => {
                let _ = self.out.send(Message::Text(raw.into()));
            }
        }
    }

    /// Whether the client watches the event.
    fn watches(&self, kind: &str) -> bool {
        self.watch
            .lock()
            .unwrap()
            .as_ref()
            .is_some_and(|w| w.get(kind).is_some())
    }

    /// An update of a live query: the client gets it when it comes from the instance the
    /// subscription is on, renumbered after a move.
    fn update(&self, instance: &str, mut frame: Value) {
        let Some(id) = frame["subscriptionId"].as_str().map(str::to_string) else {
            let _ = self.out.send(text(&frame));
            return;
        };
        let mut subs = self.subs.lock().unwrap();
        let Some(sub) = subs.get_mut(&id) else {
            // A `lagged` notice, or an update of a subscription the gateway does not know.
            if frame.get("lagged").is_some() {
                let _ = self.out.send(text(&frame));
            }
            return;
        };
        if sub.target.as_deref() == Some(instance) {
            sub.queue.push(frame);
            return;
        }
        if sub.instance != instance {
            self.front.stats.dropped_updates.fetch_add(1, Relaxed);
            return;
        }
        let revision = frame["revision"].as_u64().unwrap_or(0);
        let shown = (revision as i64 + sub.offset).max(0) as u64;
        sub.last = shown;
        if sub.offset != 0 {
            frame["revision"] = json!(shown);
        }
        let _ = self.out.send(text(&frame));
    }

    /// `perspective-added` and `perspective-removed` of a backend are the client's only when the
    /// perspective was added or removed, not moved: the directory says which.
    async fn membership(self: &Arc<Self>, instance: &str, frame: Value) {
        let kind = frame["type"].as_str().unwrap_or("").to_string();
        let uuid = frame["perspectiveUuid"]
            .as_str()
            .or_else(|| frame["uuid"].as_str())
            .unwrap_or("")
            .to_string();
        let shard = match self
            .front
            .ask(DirectoryRequest::ResolveShard {
                perspective: uuid.clone(),
            })
            .await
        {
            Ok(DirectoryReply::Shard(view)) => Some(view),
            _ => None,
        };
        let elsewhere = shard
            .as_ref()
            .is_some_and(|s| s.instance != instance || s.moving_to.as_deref() == Some(instance));
        if kind == "perspective-removed" && elsewhere {
            self.front.forget(&uuid);
            self.resubscribe(&uuid, instance).await;
            return;
        }
        if kind == "perspective-added" && elsewhere {
            return;
        }
        if self.watches(&kind) {
            let _ = self.out.send(text(&frame));
        }
    }

    /// Opens the subscriptions of `uuid` that are on `from` again, where the shard is now.
    async fn resubscribe(self: &Arc<Self>, uuid: &str, from: &str) {
        let ids: Vec<String> = self
            .subs
            .lock()
            .unwrap()
            .iter()
            .filter(|(_, s)| s.uuid == uuid && s.instance == from)
            .map(|(id, _)| id.clone())
            .collect();
        for id in ids {
            let deadline = Instant::now() + self.front.hold_deadline;
            let params = match self.subs.lock().unwrap().get(&id) {
                Some(sub) => sub.params.clone(),
                None => continue,
            };
            self.front.stats.resubscribes.fetch_add(1, Relaxed);
            let _ = self
                .subscribe(&Value::Null, &params, deadline, Some(from))
                .await;
        }
    }

    /// Sends one call to `instance` and waits for the reply.
    async fn try_call(
        self: &Arc<Self>,
        instance: &str,
        kind: &str,
        params: &Value,
        at: Option<i64>,
        deadline: Instant,
    ) -> Tried {
        let backend = match self.backend(instance, deadline).await {
            Ok(backend) => backend,
            Err(_) => return Tried::Lost,
        };
        let gid = self.gid();
        let (tx, rx) = oneshot::channel();
        self.pending
            .lock()
            .unwrap()
            .insert(gid.clone(), (instance.to_string(), tx));
        let mut frame = json!({"id": gid, "type": kind, "params": params});
        if let Some(at) = at {
            frame["at"] = json!(at);
        }
        let frame = frame.to_string();
        if backend.tx.send(UpMessage::text(frame)).is_err() {
            self.pending.lock().unwrap().remove(&gid);
            return Tried::Lost;
        }
        match tokio::time::timeout_at(deadline.into(), rx).await {
            Ok(Ok(reply)) => Tried::Reply(reply),
            Ok(Err(_)) => Tried::Dropped,
            Err(_) => {
                self.pending.lock().unwrap().remove(&gid);
                Tried::Timeout
            }
        }
    }

    async fn backend(
        self: &Arc<Self>,
        instance: &str,
        deadline: Instant,
    ) -> Result<Arc<Backend>, GatewayError> {
        if let Some(backend) = self.backends.lock().await.get(instance) {
            return Ok(backend.clone());
        }
        let upstream = self.front.dial(instance, self.peer, deadline).await?;
        if let Some(existing) = self.backends.lock().await.get(instance) {
            return Ok(existing.clone());
        }
        Ok(self.adopt(instance, upstream).await)
    }

    fn pause(&self, tries: u32) -> tokio::time::Sleep {
        self.front.stats.holds.fetch_add(1, Relaxed);
        tokio::time::sleep(Duration::from_millis((10u64 << tries.min(5)).min(300)))
    }

    /// The instance that holds `uuid`. A shard that moves holds the call until it is placed.
    async fn instance_of(&self, uuid: &str, deadline: Instant) -> Result<String, GatewayError> {
        let mut tries = 0u32;
        loop {
            if let Some(view) = self.front.routes.lock().unwrap().get(uuid) {
                return Ok(view.instance.clone());
            }
            match self
                .front
                .ask(DirectoryRequest::ResolveShard {
                    perspective: uuid.to_string(),
                })
                .await
            {
                Ok(DirectoryReply::Shard(view)) if view.state == ShardState::Placed => {
                    let instance = view.instance.clone();
                    self.front
                        .routes
                        .lock()
                        .unwrap()
                        .insert(uuid.to_string(), view);
                    return Ok(instance);
                }
                Ok(DirectoryReply::NotFound) => return Ok(self.home.clone()),
                Ok(DirectoryReply::Shard(view)) if view.state == ShardState::Lost => {
                    return Err(GatewayError::Gone)
                }
                Ok(DirectoryReply::Shard(_)) => {}
                Ok(other) => {
                    return Err(GatewayError::Failed(format!(
                        "the directory answered a shard resolve with {other:?}"
                    )))
                }
                Err(_) => {}
            }
            if Instant::now() >= deadline {
                return Err(GatewayError::Overloaded(super::router::HoldReason::Moving));
            }
            tries += 1;
            self.pause(tries).await;
        }
    }

    /// One call of the client.
    async fn call(self: &Arc<Self>, raw: &str) {
        self.front.stats.calls.fetch_add(1, Relaxed);
        let Ok(message) = serde_json::from_str::<Value>(raw) else {
            return;
        };
        let id = message["id"].clone();
        let kind = message["type"].as_str().unwrap_or("").to_string();
        let params = message.get("params").cloned().unwrap_or(Value::Null);
        let deadline = Instant::now() + self.front.hold_deadline;
        let reply = match kind.as_str() {
            "events.watch" | "events.unwatch" => {
                self.watch_call(&id, &kind, &params, deadline).await
            }
            "perspective.all" => self.all(&id, deadline).await,
            "request.cancel" => error_reply(
                &id,
                501,
                "request.cancel is not supported through a shard gateway",
            ),
            "perspective.subscribe" => {
                // The reply is sent by `subscribe` itself, before the updates that queued.
                match self.subscribe(&id, &params, deadline, None).await {
                    Some(reply) => reply,
                    None => return,
                }
            }
            _ => self.routed(&id, &kind, &params, deadline).await,
        };
        let _ = self.out.send(text(&reply));
    }

    /// Calls that name no perspective go home; the others to the instance of the perspective.
    async fn routed(
        self: &Arc<Self>,
        id: &Value,
        kind: &str,
        params: &Value,
        deadline: Instant,
    ) -> Value {
        let uuid = self.front.methods.get(kind).and_then(|p| p.read(params));
        // The time the call's links are signed at, set once: a second attempt writes the very
        // link the first may have written (same reifier), not another.
        let at = STAMPED.contains(&kind).then(|| {
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map_or(0, |d| d.as_millis() as i64)
        });
        let mut tries = 0u32;
        loop {
            let instance = match &uuid {
                Some(uuid) => match self.instance_of(uuid, deadline).await {
                    Ok(instance) => instance,
                    // Removing a lost perspective clears its record; any other call is told.
                    Err(GatewayError::Gone) if kind == "perspective.remove" => {
                        self.after(kind, params, &json!({"result": true}), &self.home)
                            .await;
                        return json!({"id": id, "result": true});
                    }
                    Err(e @ GatewayError::Gone) => return error_reply(id, 410, &e.to_string()),
                    Err(e) => return error_reply(id, 429, &e.to_string()),
                },
                None => self.home.clone(),
            };
            let tried = self.try_call(&instance, kind, params, at, deadline).await;
            let mut reply = match tried {
                Tried::Reply(reply) => reply,
                Tried::Timeout => {
                    return error_reply(id, 429, "the call was held past its deadline")
                }
                Tried::Dropped if !self.front.may_resend(kind) => {
                    // The call went out and the connection ended before its reply: the write
                    // may have landed, and sending it again could write it twice.
                    self.front.stats.unsure_writes.fetch_add(1, Relaxed);
                    if let Some(uuid) = &uuid {
                        self.front.forget(uuid);
                    }
                    return error_reply(
                        id,
                        503,
                        "the instance went away during the call: it may have been done",
                    );
                }
                gone @ (Tried::Lost | Tried::Dropped) => {
                    if matches!(gone, Tried::Dropped) && !self.front.reads.contains(kind) {
                        self.front.stats.resent_writes.fetch_add(1, Relaxed);
                    }
                    if let Some(uuid) = &uuid {
                        self.front.forget(uuid);
                    }
                    if Instant::now() >= deadline {
                        return error_reply(id, 503, "the instance is not reachable");
                    }
                    tries += 1;
                    self.pause(tries).await;
                    continue;
                }
            };
            if let (Some(uuid), Some((code, message))) = (&uuid, error_of(&reply)) {
                let moved = code == 503 && message.contains("perspective-moving");
                let gone = says_not_here(code, &message) && self.moved_from(uuid, &instance).await;
                if (moved || gone) && Instant::now() < deadline {
                    self.front.forget(uuid);
                    tries += 1;
                    self.pause(tries).await;
                    continue;
                }
            }
            if error_of(&reply).is_none() {
                self.after(kind, params, &reply, &instance).await;
            }
            reply["id"] = id.clone();
            return reply;
        }
    }

    /// Whether the directory places `uuid` anywhere but on `instance` (or is moving it).
    async fn moved_from(&self, uuid: &str, instance: &str) -> bool {
        match self
            .front
            .ask(DirectoryRequest::ResolveShard {
                perspective: uuid.to_string(),
            })
            .await
        {
            Ok(DirectoryReply::Shard(view)) => {
                view.state == ShardState::Moving || view.instance != instance
            }
            _ => false,
        }
    }

    /// What a successful call changes in the directory and in the session.
    async fn after(&self, kind: &str, params: &Value, reply: &Value, instance: &str) {
        match kind {
            "perspective.create" => {
                if let Some(uuid) = reply["result"]["uuid"].as_str() {
                    let _ = self
                        .front
                        .ask(DirectoryRequest::PlaceShard {
                            perspective: uuid.to_string(),
                            home: self.home.clone(),
                            instance: instance.to_string(),
                        })
                        .await;
                }
            }
            "perspective.remove" => {
                if let Some(uuid) = params["uuid"].as_str() {
                    self.front.forget(uuid);
                    let _ = self
                        .front
                        .ask(DirectoryRequest::RemoveShard {
                            perspective: uuid.to_string(),
                        })
                        .await;
                    self.subs.lock().unwrap().retain(|_, s| s.uuid != uuid);
                }
            }
            "perspective.disposeQuery" => {
                if let Some(sid) = params["subscriptionId"].as_str() {
                    self.subs.lock().unwrap().remove(sid);
                }
            }
            _ => {}
        }
    }

    /// `events.watch`: every backend gets it, and the home's reply is the client's.
    async fn watch_call(
        self: &Arc<Self>,
        id: &Value,
        kind: &str,
        params: &Value,
        deadline: Instant,
    ) -> Value {
        *self.watch.lock().unwrap() = if kind == "events.watch" {
            Some(params.clone())
        } else {
            None
        };
        let sent = if kind == "events.watch" {
            backend_watch(params)
        } else {
            params.clone()
        };
        let instances: Vec<String> = self.backends.lock().await.keys().cloned().collect();
        let calls = instances.iter().map(|instance| {
            let sess = self.clone();
            let sent = sent.clone();
            async move {
                (
                    instance.clone(),
                    sess.try_call(instance, kind, &sent, None, deadline).await,
                )
            }
        });
        let mut answer = error_reply(id, 503, "the home instance did not answer");
        for (instance, tried) in futures::future::join_all(calls).await {
            if instance == self.home {
                if let Tried::Reply(mut reply) = tried {
                    reply["id"] = id.clone();
                    answer = reply;
                }
            }
        }
        answer
    }

    /// `perspective.all`: the lists of the home and of every instance that holds a shard of the
    /// member, merged by uuid; the home's entry wins.
    async fn all(self: &Arc<Self>, id: &Value, deadline: Instant) -> Value {
        let mut instances = vec![self.home.clone()];
        if let Ok(DirectoryReply::Shards(shards)) = self
            .front
            .ask(DirectoryRequest::ListShards {
                home: self.home.clone(),
            })
            .await
        {
            for shard in shards {
                for instance in std::iter::once(shard.instance).chain(shard.moving_to) {
                    if !instances.contains(&instance) {
                        instances.push(instance);
                    }
                }
            }
        }
        let calls = instances.iter().map(|instance| {
            let sess = self.clone();
            async move {
                sess.try_call(instance, "perspective.all", &json!({}), None, deadline)
                    .await
            }
        });
        let mut merged: Vec<Value> = Vec::new();
        let mut seen = std::collections::HashSet::new();
        for (n, tried) in futures::future::join_all(calls)
            .await
            .into_iter()
            .enumerate()
        {
            match tried {
                Tried::Reply(mut reply) => {
                    if error_of(&reply).is_some() {
                        if n == 0 {
                            reply["id"] = id.clone();
                            return reply;
                        }
                        continue;
                    }
                    for handle in reply["result"].as_array().cloned().unwrap_or_default() {
                        let uuid = handle["uuid"].as_str().unwrap_or("").to_string();
                        if seen.insert(uuid) {
                            merged.push(handle);
                        }
                    }
                }
                _ if n == 0 => return error_reply(id, 503, "the home instance did not answer"),
                _ => {}
            }
        }
        json!({"id": id, "result": merged})
    }

    /// `perspective.subscribe`, first or again after a move. Updates that arrive before the
    /// reply are queued, so the client sees the reply first. A first subscribe sends the
    /// reply itself to the client and returns `None`. With `again` (the instance the
    /// subscription left) the subscription is opened on the perspective's new instance and
    /// the client gets no reply: it gets the whole result as an update at the next revision.
    async fn subscribe(
        self: &Arc<Self>,
        id: &Value,
        params: &Value,
        deadline: Instant,
        again: Option<&str>,
    ) -> Option<Value> {
        let uuid = params["uuid"].as_str().unwrap_or("").to_string();
        let sid = params["subscriptionId"].as_str().unwrap_or("").to_string();
        let mut tries = 0u32;
        loop {
            let instance = match self.instance_of(&uuid, deadline).await {
                Ok(instance) => instance,
                Err(e @ GatewayError::Gone) => return Some(error_reply(id, 410, &e.to_string())),
                Err(e) => return Some(error_reply(id, 429, &e.to_string())),
            };
            {
                let mut subs = self.subs.lock().unwrap();
                let sub = subs.entry(sid.clone()).or_insert_with(|| Sub {
                    uuid: uuid.clone(),
                    params: params.clone(),
                    instance: String::new(),
                    target: None,
                    queue: Vec::new(),
                    last: 0,
                    offset: 0,
                });
                sub.target = Some(instance.clone());
                sub.queue.clear();
            }
            let tried = self
                .try_call(&instance, "perspective.subscribe", params, None, deadline)
                .await;
            let reply = match tried {
                Tried::Reply(reply) => reply,
                Tried::Lost | Tried::Dropped | Tried::Timeout => {
                    self.front.forget(&uuid);
                    if Instant::now() >= deadline {
                        self.abort_sub(&sid, again.is_none());
                        return Some(error_reply(id, 503, "the instance is not reachable"));
                    }
                    tries += 1;
                    self.pause(tries).await;
                    continue;
                }
            };
            if let Some((code, message)) = error_of(&reply) {
                let retry = (code == 503 && message.contains("perspective-moving"))
                    || (says_not_here(code, &message) && self.moved_from(&uuid, &instance).await);
                if retry && Instant::now() < deadline {
                    self.front.forget(&uuid);
                    tries += 1;
                    self.pause(tries).await;
                    continue;
                }
                self.abort_sub(&sid, again.is_none());
                let mut reply = reply;
                reply["id"] = id.clone();
                return Some(reply);
            }
            let revision = reply["result"]["revision"].as_u64().unwrap_or(0);
            let mut subs = self.subs.lock().unwrap();
            let Some(sub) = subs.get_mut(&sid) else {
                return Some(error_reply(id, 409, "the subscription was disposed"));
            };
            let queued = std::mem::take(&mut sub.queue);
            sub.target = None;
            sub.instance = instance.clone();
            if again.is_some() {
                // The client's revisions go on from the last it got: the new instance counts
                // from its own.
                let next = sub.last + 1;
                sub.offset = next as i64 - revision as i64;
                sub.last = next;
                let _ = self.out.send(text(&json!({
                    "type": "query-subscription-update",
                    "uuid": uuid,
                    "perspectiveUuid": uuid,
                    "subscriptionId": sid,
                    "revision": next,
                    "result": reply["result"]["result"],
                })));
            } else {
                sub.offset = 0;
                sub.last = revision;
                let mut reply = reply;
                reply["id"] = id.clone();
                let _ = self.out.send(text(&reply));
            }
            for mut frame in queued {
                let r = frame["revision"].as_u64().unwrap_or(0);
                if r <= revision {
                    continue;
                }
                let shown = (r as i64 + sub.offset).max(0) as u64;
                sub.last = shown;
                frame["revision"] = json!(shown);
                let _ = self.out.send(text(&frame));
            }
            return None;
        }
    }

    fn abort_sub(&self, sid: &str, first: bool) {
        let mut subs = self.subs.lock().unwrap();
        if first {
            subs.remove(sid);
        } else if let Some(sub) = subs.get_mut(sid) {
            sub.target = None;
            sub.queue.clear();
        }
    }
}

/// The watch a backend gets: the client's, and the removal of perspectives, which tells the
/// gateway that one moved.
fn backend_watch(client: &Value) -> Value {
    let mut watch = client.clone();
    if let Some(map) = watch.as_object_mut() {
        map.insert("perspective-removed".into(), Value::Null);
        map.insert("perspective-added".into(), Value::Null);
    }
    watch
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_backend_watch_adds_the_events_that_tell_a_move() {
        let watch = backend_watch(&json!({"link-added": ["p1"]}));
        assert_eq!(watch["link-added"], json!(["p1"]));
        assert!(watch["perspective-removed"].is_null());
        assert!(watch.get("perspective-added").is_some());
    }

    #[test]
    fn a_missing_perspective_says_it_is_not_here() {
        assert!(says_not_here(404, "Perspective abc not found"));
        assert!(!says_not_here(404, "no such link"));
        assert!(!says_not_here(503, "perspective-moving: try again"));
    }

    /// A session whose only backend, `i1`, is a task the test drives: it gets every frame
    /// the gateway sends and answers with `answer`, which may end the socket's calls instead.
    fn session_on_a_fake_backend<F>(mut answer: F) -> (Arc<Sess>, mpsc::UnboundedReceiver<Message>)
    where
        F: FnMut(&Arc<Sess>, Value) -> Option<Value> + Send + 'static,
    {
        let cfg = ShardConfig {
            credentials: Arc::new(|_| String::new()),
        };
        let directory = || DirectoryClient::new("http://127.0.0.1:1", "t");
        let router = Arc::new(NodeRouter::new(
            directory(),
            Arc::new(super::super::fanin::Metrics::default()),
        ));
        let front = Arc::new(Front::new(
            &cfg,
            router,
            directory(),
            Duration::from_secs(5),
        ));
        let placed = ShardView {
            perspective: "p1".into(),
            home: "i1".into(),
            instance: "i1".into(),
            state: ShardState::Placed,
            epoch: 1,
            moving_to: None,
        };
        front
            .routes
            .lock()
            .unwrap()
            .insert("p1".into(), placed.clone());
        let (out, out_rx) = mpsc::unbounded_channel();
        let (lost_tx, _lost_rx) = mpsc::unbounded_channel();
        let (tx, mut rx) = mpsc::unbounded_channel::<UpMessage>();
        let sess = Arc::new(Sess {
            front,
            home: "i1".into(),
            peer: "127.0.0.1:1".parse().unwrap(),
            out,
            backends: tokio::sync::Mutex::new(HashMap::from([(
                "i1".to_string(),
                Arc::new(Backend { tx }),
            )])),
            pending: Mutex::new(HashMap::new()),
            seq: AtomicU64::new(0),
            watch: Mutex::new(None),
            subs: Mutex::new(HashMap::new()),
            ended: CancellationToken::new(),
            lost_tx,
        });
        // The directory, which the gateway asks again after a lost reply, still places p1 on i1.
        let route = sess.clone();
        tokio::spawn(async move {
            loop {
                route
                    .front
                    .routes
                    .lock()
                    .unwrap()
                    .insert("p1".into(), placed.clone());
                tokio::time::sleep(Duration::from_millis(2)).await;
            }
        });
        let driver = sess.clone();
        tokio::spawn(async move {
            let _keep = _lost_rx;
            while let Some(UpMessage::Text(raw)) = rx.recv().await {
                let frame: Value = serde_json::from_str(raw.as_str()).unwrap();
                let gid = frame["id"].as_str().unwrap().to_string();

                match answer(&driver, frame) {
                    Some(mut reply) => {
                        reply["id"] = json!(gid);
                        driver.from_backend("i1", &reply.to_string());
                    }
                    // The socket ended after the call landed: no reply will come.
                    None => driver.pending.lock().unwrap().clear(),
                }
            }
        });
        (sess, out_rx)
    }

    /// The reply of a write is lost after the write landed (the backend's socket ends). The
    /// gateway sends it again with the time of the first attempt, so the executor signs the
    /// same link, and the client gets the reply of the second.
    #[tokio::test]
    async fn a_stamped_write_whose_reply_was_lost_is_sent_again_with_the_same_time() {
        let seen = Arc::new(Mutex::new(Vec::<Value>::new()));
        let log = seen.clone();
        let (sess, mut out) = session_on_a_fake_backend(move |_, frame| {
            let mut seen = log.lock().unwrap();
            seen.push(frame);
            (seen.len() > 1).then(|| json!({"result": {"ok": true}}))
        });
        sess.call(
            &json!({"id": 7, "type": "perspective.addLink", "params": {"uuid": "p1"}}).to_string(),
        )
        .await;
        let Message::Text(reply) = out.recv().await.unwrap() else {
            panic!("a text reply")
        };
        let reply: Value = serde_json::from_str(reply.as_str()).unwrap();
        assert_eq!(reply["id"], json!(7));
        assert_eq!(reply["result"], json!({"ok": true}), "{reply}");
        let seen = seen.lock().unwrap();
        assert_eq!(seen.len(), 2);
        assert!(seen[0]["at"].is_i64());
        assert_eq!(seen[0]["at"], seen[1]["at"]);
        assert_eq!(sess.front.stats.resent_writes.load(Relaxed), 1);
    }

    /// A write that cannot be sent twice safely is not: the client is told it may have been
    /// done, and the backend saw it once.
    #[tokio::test]
    async fn a_write_that_cannot_repeat_is_not_sent_again_after_a_lost_reply() {
        let seen = Arc::new(Mutex::new(0usize));
        let count = seen.clone();
        let (sess, mut out) = session_on_a_fake_backend(move |_, _| {
            *count.lock().unwrap() += 1;
            None
        });
        sess.call(
            &json!({"id": 8, "type": "perspective.mutate", "params": {"uuid": "p1"}}).to_string(),
        )
        .await;
        let Message::Text(reply) = out.recv().await.unwrap() else {
            panic!("a text reply")
        };
        let reply: Value = serde_json::from_str(reply.as_str()).unwrap();
        assert_eq!(error_of(&reply).unwrap().0, 503, "{reply}");
        assert_eq!(*seen.lock().unwrap(), 1);
        assert_eq!(sess.front.stats.unsure_writes.load(Relaxed), 1);
    }

    #[test]
    fn the_error_of_a_reply_is_read() {
        let reply = error_reply(&json!(1), 503, "perspective-moving: try again");
        assert_eq!(error_of(&reply).unwrap().0, 503);
        assert!(error_of(&json!({"id": 1, "result": true})).is_none());
    }
}
