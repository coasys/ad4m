//! Moving a tenant between nodes and failing it over, with real processes over real sockets:
//! the hosting backend, the directory, two node agents with one executor child per tenant, the
//! gateway in front, and clients that are raw WebSockets. A client reaches its instance as it
//! would reach a self-hosted executor: the executor's own credential, and the instance's host
//! name (`<instance>.<base domain>`) on the gateway's port. No client ever unlocks an agent: the
//! node unlocks every instance it starts, at first start, after a move and after a failover.
//!
//! A client writes through the gateway all the time. A write counts as acknowledged when its
//! reply came back without an error; every acknowledged private write must be on the tenant
//! after a move, and after a failover at most the writes of one snapshot interval may be gone.
//! A folder that is bigger than the executor's own data carries a filler file, which the folder
//! snapshot includes like any other file of the folder.
//!
//! The measurements are `#[ignore]` and run by name; each prints its numbers with `--nocapture`:
//! `move_time_by_perspectives` and `move_time_by_folder_size` (`MOVE_REPEATS`, default 5 and
//! 3) and `failover_time`.
#![cfg(unix)]

use futures::{SinkExt, StreamExt};
use serde_json::{json, Value};
use std::collections::BTreeSet;
use std::future::Future;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::Arc;
use std::time::{Duration, Instant};
use tokio::net::TcpStream;
use tokio_tungstenite::tungstenite::client::IntoClientRequest;
use tokio_tungstenite::tungstenite::http::header::InvalidHeaderValue;
use tokio_tungstenite::tungstenite::{self, Message};
use tokio_tungstenite::{MaybeTlsStream, WebSocketStream};

const EXECUTOR_TOKEN_KEY: &str = "throwaway-backend-token";
const NODE_SECRET: &str = "throwaway-node-secret";
const CONTROL_TOKEN: &str = "throwaway-control-token";
const NODE_TOKEN: &str = "throwaway-directory-node-token";
const GATEWAY_TOKEN: &str = "throwaway-directory-gateway-token";
const METRICS_TOKEN: &str = "throwaway-gateway-metrics-token";
const BASE_DOMAIN: &str = "gw.test";
const EXECUTOR: &str = env!("CARGO_BIN_EXE_ad4m-executor");
const POLL: Duration = Duration::from_millis(100);
const DEADLINE: Duration = Duration::from_secs(180);
const LONG_HOLD_MS: u64 = 120_000;
/// The pause between two writes of the client: its load.
const PACE: Duration = Duration::from_millis(10);
const TENANT: &str = "acme";
/// Seconds between the live snapshots of the tests that fail a node over.
const SNAPSHOT_SECS: u64 = 2;

/// Polls (every 100 ms) until `f` has a value.
async fn wait_for<T, F: Future<Output = Option<T>>>(
    what: &str,
    limit: Duration,
    f: impl Fn() -> F,
) -> T {
    let end = Instant::now() + limit;
    loop {
        if let Some(v) = f().await {
            return v;
        }
        assert!(Instant::now() < end, "timed out waiting for {what}");
        tokio::time::sleep(POLL).await;
    }
}

fn wait_for_file(path: &Path, what: &str, child: &mut Child) -> Value {
    let end = Instant::now() + Duration::from_secs(60);
    loop {
        if let Some(status) = child.try_wait().unwrap() {
            panic!("{what} exited with {status}");
        }
        if let Some(v) = std::fs::read_to_string(path)
            .ok()
            .and_then(|s| serde_json::from_str::<Value>(&s).ok())
        {
            return v;
        }
        assert!(Instant::now() < end, "{what} did not listen");
        std::thread::sleep(POLL);
    }
}

fn signal(child: &Child, name: &str) {
    let _ = Command::new("kill")
        .args([name, &child.id().to_string()])
        .status();
}

fn alive(pid: u64) -> bool {
    Path::new(&format!("/proc/{pid}")).exists()
}

fn percentile(sorted: &[f64], p: f64) -> f64 {
    sorted[((sorted.len() as f64 - 1.0) * p).round() as usize]
}

fn env_count(name: &str, default: usize) -> usize {
    std::env::var(name)
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(default)
}

struct Backend {
    child: Child,
    port: u16,
    _root: tempfile::TempDir,
}

impl Backend {
    fn start() -> Backend {
        let root = tempfile::tempdir().unwrap();
        let port_file = root.path().join("port");
        let child = Command::new(EXECUTOR)
            .args(["hosting-backend", "--root"])
            .arg(root.path().join("store"))
            .arg("--port-file")
            .arg(&port_file)
            .env("EXECUTOR_TOKEN_KEY", EXECUTOR_TOKEN_KEY)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("start the hosting backend");
        let mut backend = Backend {
            child,
            port: 0,
            _root: root,
        };
        let end = Instant::now() + Duration::from_secs(60);
        loop {
            if let Some(status) = backend.child.try_wait().unwrap() {
                panic!("the hosting backend exited with {status}");
            }
            if let Some(port) = std::fs::read_to_string(&port_file)
                .ok()
                .and_then(|s| s.trim().parse().ok())
            {
                backend.port = port;
                return backend;
            }
            assert!(Instant::now() < end, "the hosting backend did not listen");
            std::thread::sleep(POLL);
        }
    }
}

impl Drop for Backend {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// `ad4m-executor directory`.
struct Dir {
    child: Child,
    port: u16,
    http: reqwest::Client,
    _work: tempfile::TempDir,
}

impl Dir {
    fn start(lease_ms: u64, move_deadline_ms: u64) -> Dir {
        let work = tempfile::tempdir().unwrap();
        let ports = work.path().join("ports.json");
        let mut child = Command::new(EXECUTOR)
            .arg("directory")
            .arg("--db-path")
            .arg(work.path().join("directory.sqlite"))
            .args(["--lease-ms", &lease_ms.to_string()])
            .args(["--move-deadline-ms", &move_deadline_ms.to_string()])
            .arg("--ports-file")
            .arg(&ports)
            .env("AD4M_DIRECTORY_NODE_TOKEN", NODE_TOKEN)
            .env("AD4M_DIRECTORY_GATEWAY_TOKEN", GATEWAY_TOKEN)
            .env("AD4M_NODE_CONTROL_TOKEN", CONTROL_TOKEN)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("start the directory");
        let port = wait_for_file(&ports, "the directory", &mut child)["directory"]
            .as_u64()
            .unwrap() as u16;
        Dir {
            child,
            port,
            http: reqwest::Client::new(),
            _work: work,
        }
    }

    fn url(&self) -> String {
        format!("http://127.0.0.1:{}", self.port)
    }

    /// A gateway request; the reply body.
    async fn gateway(&self, request: Value) -> Value {
        let response = self
            .http
            .post(format!("{}/directory", self.url()))
            .bearer_auth(GATEWAY_TOKEN)
            .json(&request)
            .timeout(DEADLINE)
            .send()
            .await
            .expect("the directory answers");
        assert_eq!(response.status().as_u16(), 200);
        response.json().await.unwrap_or(Value::Null)
    }

    async fn resolve(&self, tenant: &str) -> Value {
        let body = self
            .gateway(json!({"type": "resolve", "tenant": tenant}))
            .await;
        assert_eq!(body["type"], "placement", "{body}");
        body["value"].clone()
    }

    /// Registers `tenant`, as the hosting backend does when a team is created; once a node has
    /// heartbeat, the node runs it, unlocked.
    async fn register_when_nodes_are_known(&self, tenant: &str) -> Value {
        wait_for("a node to take the tenant", DEADLINE, || async {
            let body = self
                .gateway(json!({"type": "register", "tenant": tenant,
                    "need": {"memoryMb": 128}}))
                .await;
            match body["type"].as_str() {
                Some("placed") => Some(body["value"].clone()),
                // The directory knows the node from its first heartbeat; the node counts its
                // lease from the reply to it.
                _ if body["value"]
                    .as_str()
                    .is_some_and(|e| e.starts_with("no node") || e.contains("holds no lease")) =>
                {
                    None
                }
                _ => panic!("register {tenant}: {body}"),
            }
        })
        .await
    }

    /// `hold` or `release` as the platform sends it: the bare request, the reply body.
    async fn billing(&self, kind: &str, tenant: &str) -> Value {
        self.gateway(json!({"type": kind, "tenant": tenant})).await
    }

    /// Moves `tenant` to `to`: the directory's reply (`moved` or `refused`).
    async fn move_tenant(&self, tenant: &str, to: &str) -> Value {
        self.gateway(json!({"type": "moveTenant", "tenant": tenant, "to": to}))
            .await
    }
}

impl Drop for Dir {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// `ad4m-executor node` joined to a directory.
struct Node {
    child: Child,
    control: u16,
    proxy: u16,
    data_root: PathBuf,
    http: reqwest::Client,
    _ports: tempfile::TempDir,
}

impl Node {
    fn start(backend: &Backend, dir: &Dir, id: &str, data_root: &Path, snapshot_secs: u64) -> Node {
        let ports_dir = tempfile::tempdir().unwrap();
        let ports = ports_dir.path().join("ports.json");
        let mut child = Command::new(EXECUTOR)
            .arg("node")
            .arg("--data-root")
            .arg(data_root)
            .arg("--hosting-backend-url")
            .arg(format!("http://127.0.0.1:{}", backend.port))
            .args(["--snapshot-interval-secs", &snapshot_secs.to_string()])
            .arg("--ports-file")
            .arg(&ports)
            .args(["--directory-url", &dir.url(), "--node-id", id])
            .args(["--directory-renew-ms", "500"])
            .env("EXECUTOR_TOKEN_KEY", EXECUTOR_TOKEN_KEY)
            .env("AD4M_NODE_SECRET", NODE_SECRET)
            .env("AD4M_NODE_CONTROL_TOKEN", CONTROL_TOKEN)
            .env("AD4M_DIRECTORY_NODE_TOKEN", NODE_TOKEN)
            .env("AD4M_REAL_EXECUTOR", EXECUTOR)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("start the node agent");
        let v = wait_for_file(&ports, "the node agent", &mut child);
        Node {
            child,
            control: v["control"].as_u64().unwrap() as u16,
            proxy: v["proxy"].as_u64().unwrap() as u16,
            data_root: data_root.to_path_buf(),
            http: reqwest::Client::new(),
            _ports: ports_dir,
        }
    }

    /// SIGKILL: the node dies with no goodbye, and its executors with it.
    fn kill(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }

    /// A planned stop: the node snapshots and stops its tenants and leaves the directory.
    fn stop(&mut self) {
        signal(&self.child, "-TERM");
        let end = Instant::now() + Duration::from_secs(60);
        while Instant::now() < end {
            if matches!(self.child.try_wait(), Ok(Some(_))) {
                return;
            }
            std::thread::sleep(POLL);
        }
        let _ = self.child.kill();
        let _ = self.child.wait();
    }

    fn tenant_folder(&self, tenant: &str) -> PathBuf {
        self.data_root.join(tenant)
    }

    fn direct_ws_url(&self, tenant: &str) -> Endpoint {
        Endpoint {
            url: format!(
                "ws://127.0.0.1:{}/t/{tenant}/api/v1/ws?token={}",
                self.proxy,
                urlencoding::encode(&admin_credential(tenant))
            ),
            host: None,
        }
    }

    /// The node's own row of `tenant`, from its control socket; `Null` for a tenant it does not
    /// know.
    async fn tenant(&self, tenant: &str) -> Value {
        let response = self
            .http
            .post(format!("http://127.0.0.1:{}/node", self.control))
            .bearer_auth(CONTROL_TOKEN)
            .json(&json!({"type": "status"}))
            .timeout(Duration::from_secs(5))
            .send()
            .await;
        let Ok(response) = response else {
            return Value::Null;
        };
        let body: Value = response.json().await.unwrap_or(Value::Null);
        body["tenants"]
            .as_array()
            .and_then(|rows| rows.iter().find(|r| r["tenant"] == tenant).cloned())
            .unwrap_or(Value::Null)
    }

    /// What the node keeps of `tenant` between runs (`node-state.json`).
    fn persisted(&self, tenant: &str) -> Value {
        std::fs::read(self.data_root.join("node-state.json"))
            .ok()
            .and_then(|b| serde_json::from_slice::<Value>(&b).ok())
            .map(|state| state["tenants"][tenant].clone())
            .unwrap_or(Value::Null)
    }
}

impl Drop for Node {
    fn drop(&mut self) {
        if matches!(self.child.try_wait(), Ok(Some(_))) {
            return;
        }
        // A node that was stopped with SIGSTOP must run to take the TERM.
        signal(&self.child, "-CONT");
        self.stop();
    }
}

/// The operator credential the node gives a tenant.
fn admin_credential(tenant: &str) -> String {
    rust_executor::node::supervisor::tenant_admin_credential(NODE_SECRET, tenant)
}

/// Two nodes (`a`, `b`) joined to a directory with a 3 s lease.
struct Fleet {
    _backend: Backend,
    dir: Dir,
    nodes: [Node; 2],
    _roots: [tempfile::TempDir; 2],
}

impl Fleet {
    /// `snapshot_secs` is the interval of the live snapshots (0 takes none); `move_deadline_ms`
    /// is how long the directory lets a move take.
    fn start(snapshot_secs: u64, move_deadline_ms: u64) -> Fleet {
        let backend = Backend::start();
        let dir = Dir::start(3000, move_deadline_ms);
        let roots = [tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap()];
        let nodes = [
            Node::start(
                &backend,
                &dir,
                "a",
                &roots[0].path().join("tenants"),
                snapshot_secs,
            ),
            Node::start(
                &backend,
                &dir,
                "b",
                &roots[1].path().join("tenants"),
                snapshot_secs,
            ),
        ];
        Fleet {
            _backend: backend,
            dir,
            nodes,
            _roots: roots,
        }
    }

    fn node(&self, id: &str) -> &Node {
        &self.nodes[usize::from(id != "a")]
    }

    fn other(id: &str) -> &'static str {
        if id == "a" {
            "b"
        } else {
            "a"
        }
    }

    /// The node the directory placed `tenant` on.
    async fn node_of(&self, tenant: &str) -> String {
        self.dir.resolve(tenant).await["node"]
            .as_str()
            .expect("the tenant is placed")
            .to_string()
    }
}

/// `ad4m-executor gateway`.
struct Gateway {
    child: Child,
    port: u16,
    _work: tempfile::TempDir,
}

impl Gateway {
    fn start(dir: &Dir) -> Gateway {
        let work = tempfile::tempdir().unwrap();
        let ports = work.path().join("ports.json");
        let mut child = Command::new(EXECUTOR)
            .arg("gateway")
            .args(["--directory-url", &dir.url()])
            .args(["--base-domain", BASE_DOMAIN])
            .args(["--hold-ms", &LONG_HOLD_MS.to_string()])
            .arg("--ports-file")
            .arg(&ports)
            .env("AD4M_DIRECTORY_GATEWAY_TOKEN", GATEWAY_TOKEN)
            .env("AD4M_GATEWAY_METRICS_TOKEN", METRICS_TOKEN)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("start the gateway");
        let port = wait_for_file(&ports, "the gateway", &mut child)["gateway"]
            .as_u64()
            .unwrap() as u16;
        Gateway {
            child,
            port,
            _work: work,
        }
    }

    /// The executor's WebSocket as a client of `tenant` dials it: the executor's own
    /// credential in `token`, the instance's host name on the gateway's port.
    fn endpoint(&self, tenant: &str) -> Endpoint {
        Endpoint {
            url: format!(
                "ws://127.0.0.1:{}/api/v1/ws?token={}",
                self.port,
                urlencoding::encode(&admin_credential(tenant))
            ),
            host: Some(format!("{tenant}.{BASE_DOMAIN}")),
        }
    }
}

impl Drop for Gateway {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

type Ws = WebSocketStream<MaybeTlsStream<TcpStream>>;

/// Where a client dials: the URL, and the `Host` it names when it is not the URL's.
#[derive(Clone)]
struct Endpoint {
    url: String,
    host: Option<String>,
}

/// A raw client of the executor's WebSocket RPC.
struct Rpc {
    ws: Ws,
    seq: u64,
}

impl Rpc {
    /// Opens the socket; `Err` is the HTTP status of a refused upgrade, or the error text.
    async fn open(endpoint: &Endpoint) -> Result<Rpc, String> {
        let mut request = endpoint
            .url
            .as_str()
            .into_client_request()
            .map_err(|e| e.to_string())?;
        if let Some(host) = &endpoint.host {
            request.headers_mut().insert(
                "host",
                host.parse()
                    .map_err(|e: InvalidHeaderValue| e.to_string())?,
            );
        }
        match tokio_tungstenite::connect_async(request).await {
            Ok((ws, _)) => Ok(Rpc { ws, seq: 0 }),
            Err(tungstenite::Error::Http(response)) => {
                Err(format!("http {}", response.status().as_u16()))
            }
            Err(e) => Err(e.to_string()),
        }
    }

    /// The reply frame (`result` or `error`) of one call; `Err` when the socket ended or the
    /// reply did not come within `limit`.
    async fn try_call(
        &mut self,
        method: &str,
        params: Value,
        limit: Duration,
    ) -> Result<Value, String> {
        self.seq += 1;
        let id = format!("t-{}", self.seq);
        self.ws
            .send(Message::text(
                json!({"id": id, "type": method, "params": params}).to_string(),
            ))
            .await
            .map_err(|e| e.to_string())?;
        let end = Instant::now() + limit;
        loop {
            let left = end.saturating_duration_since(Instant::now());
            let next = tokio::time::timeout(left, self.ws.next())
                .await
                .map_err(|_| format!("{method}: no reply within {limit:?}"))?;
            match next {
                Some(Ok(Message::Text(text))) => {
                    let frame: Value =
                        serde_json::from_str(text.as_str()).map_err(|e| e.to_string())?;
                    if frame["id"] == id.as_str() {
                        return Ok(frame);
                    }
                }
                Some(Ok(Message::Close(frame))) => {
                    return Err(format!(
                        "closed {}",
                        frame.map(|f| u16::from(f.code)).unwrap_or(0)
                    ))
                }
                Some(Ok(_)) => {}
                Some(Err(e)) => return Err(e.to_string()),
                None => return Err("closed".into()),
            }
        }
    }

    async fn ok(&mut self, method: &str, params: Value) -> Value {
        let frame = self
            .try_call(method, params, DEADLINE)
            .await
            .unwrap_or_else(|e| panic!("{method}: {e}"));
        assert!(frame.get("error").is_none(), "{method}: {frame}");
        frame["result"].clone()
    }

    /// Whether the instance's agent exists and is unlocked. The client never generates or
    /// unlocks it: the node does, at first start, after a move and after a failover, so a
    /// client that finds it locked has found a defect.
    async fn try_ready(&mut self) -> Result<(), String> {
        let status = self
            .try_call("agent.status", json!({}), Duration::from_secs(60))
            .await?;
        let status = &status["result"];
        if status["isInitialized"] == true && status["isUnlocked"] == true {
            Ok(())
        } else {
            Err(format!("the agent is not unlocked: {status}"))
        }
    }

    async fn ready(&mut self) {
        self.try_ready().await.expect("the agent is ready");
    }

    async fn create_perspective(&mut self, name: &str) -> String {
        self.ok("perspective.create", json!({"name": name})).await["uuid"]
            .as_str()
            .unwrap()
            .to_string()
    }

    /// The links of `uuid` as (source, target).
    async fn links(&mut self, uuid: &str) -> BTreeSet<(String, String)> {
        self.ok("perspective.queryLinks", json!({"uuid": uuid}))
            .await
            .as_array()
            .unwrap()
            .iter()
            .map(|l| {
                let d = &l["data"];
                (
                    d["source"].as_str().unwrap().to_string(),
                    d["target"].as_str().unwrap().to_string(),
                )
            })
            .collect()
    }
}

fn link_params(uuid: &str, source: &str, n: usize) -> Value {
    json!({"uuid": uuid, "link": {"source": format!("{source}/{n}"),
        "predicate": "test://knows", "target": format!("test://t/{n}")}})
}

/// The links a write `n` of the client leaves.
fn written(n: usize) -> (String, String) {
    (format!("test://w/{n}"), format!("test://t/{n}"))
}

/// A tenant through the gateway, with `perspectives` perspectives of three links each. Returns
/// the client and the uuids.
async fn tenant_with(dir: &Dir, gateway: &Gateway, perspectives: usize) -> (Rpc, Vec<String>) {
    dir.register_when_nodes_are_known(TENANT).await;
    let mut rpc = Rpc::open(&gateway.endpoint(TENANT))
        .await
        .expect("the gateway lets the tenant in");
    rpc.ready().await;
    let mut uuids = Vec::new();
    for p in 0..perspectives {
        let uuid = rpc.create_perspective(&format!("p{p}")).await;
        for n in 0..3 {
            rpc.ok("perspective.addLink", link_params(&uuid, "test://s", n))
                .await;
        }
        uuids.push(uuid);
    }
    (rpc, uuids)
}

/// Every perspective of the tenant holds its three first links; the first holds the
/// acknowledged writes besides.
async fn assert_state(rpc: &mut Rpc, uuids: &[String], acked: &[usize]) -> usize {
    let initial: BTreeSet<_> = (0..3)
        .map(|n| (format!("test://s/{n}"), format!("test://t/{n}")))
        .collect();
    for uuid in uuids {
        let links = rpc.links(uuid).await;
        assert!(initial.is_subset(&links), "perspective {uuid} lost links");
    }
    let present = rpc.links(&uuids[0]).await;
    acked
        .iter()
        .filter(|n| !present.contains(&written(**n)))
        .count()
}

/// A client that writes one link after another through the gateway and records when each was
/// acknowledged. A write that failed is tried again on a new connection; it never counts as acknowledged until its
/// reply came without an error.
struct Writer {
    stop: Arc<AtomicBool>,
    count: Arc<AtomicUsize>,
    task: tokio::task::JoinHandle<Vec<(usize, Instant)>>,
}

impl Writer {
    fn start(endpoint: Endpoint, uuid: String) -> Writer {
        let stop = Arc::new(AtomicBool::new(false));
        let flag = stop.clone();
        let count = Arc::new(AtomicUsize::new(0));
        let counter = count.clone();
        let task = tokio::spawn(async move {
            let mut acked = Vec::new();
            let mut rpc: Option<Rpc> = None;
            let mut n = 0usize;
            let mut failing_since: Option<Instant> = None;
            while !flag.load(Ordering::Relaxed) {
                if rpc.is_none() {
                    match Rpc::open(&endpoint).await {
                        Ok(r) => rpc = Some(r),
                        Err(_) => {
                            tokio::time::sleep(POLL).await;
                            continue;
                        }
                    }
                }
                let client = rpc.as_mut().unwrap();
                let params = link_params(&uuid, "test://w", n);
                match client
                    .try_call("perspective.addLink", params, Duration::from_secs(60))
                    .await
                {
                    Ok(frame) if frame.get("error").is_none() => {
                        acked.push((n, Instant::now()));
                        counter.store(acked.len(), Ordering::Relaxed);
                        n += 1;
                        failing_since = None;
                        tokio::time::sleep(PACE).await;
                        continue;
                    }
                    Ok(_) => {
                        if client.try_ready().await.is_err() {
                            rpc = None;
                        }
                    }
                    Err(_) => rpc = None,
                }
                let since = *failing_since.get_or_insert_with(Instant::now);
                assert!(
                    since.elapsed() < Duration::from_secs(120),
                    "the client could not write for 120 s"
                );
                tokio::time::sleep(POLL).await;
            }
            acked
        });
        Writer { stop, count, task }
    }

    /// How many writes have been acknowledged so far.
    fn acked(&self) -> usize {
        self.count.load(Ordering::Relaxed)
    }

    /// Waits until `more` writes were acknowledged after this call began: the client works.
    async fn wait_for_more(&self, more: usize) {
        let target = self.acked() + more;
        wait_for("the client to write", DEADLINE, || async {
            (self.acked() >= target).then_some(())
        })
        .await;
    }

    /// Stops the client; the acknowledged writes, with the time of each acknowledgement.
    async fn finish(self) -> Vec<(usize, Instant)> {
        self.stop.store(true, Ordering::Relaxed);
        self.task.await.expect("the writer ran")
    }
}

/// The longest time between two acknowledgements that ended after `from` and began before
/// `until` (the writes are 10 ms apart when nothing is in the way).
fn longest_gap(acked: &[(usize, Instant)], from: Instant, until: Instant) -> Duration {
    acked
        .windows(2)
        .filter(|w| w[1].1 > from && w[0].1 < until)
        .map(|w| w[1].1 - w[0].1)
        .max()
        .unwrap_or_default()
}

/// What one move took.
#[derive(Debug, Clone, Copy)]
struct MoveRun {
    total_ms: f64,
    drain_ms: f64,
    restore_ms: f64,
    probe_ms: f64,
    gap_ms: f64,
    snapshot_mb: f64,
}

/// Moves `tenant` to the other node while `writer_log` is being written by a client; the
/// numbers of the move. The first acknowledged write after the move began is read from the
/// log once the writer is done, by [`finish_run`].
async fn move_once(fleet: &Fleet, tenant: &str) -> (Instant, Instant, Value) {
    let from = fleet.node_of(tenant).await;
    let to = Fleet::other(&from);
    let began = Instant::now();
    let reply = fleet.dir.move_tenant(tenant, to).await;
    let done = Instant::now();
    assert_eq!(reply["type"], "moved", "{reply}");
    assert_eq!(reply["value"]["from"], from.as_str(), "{reply}");
    assert_eq!(reply["value"]["placement"]["node"], to, "{reply}");
    assert_eq!(reply["value"]["placement"]["state"], "running", "{reply}");
    assert!(
        !fleet.node(&from).tenant_folder(tenant).exists(),
        "the source released its copy"
    );
    assert!(
        fleet
            .node(to)
            .tenant_folder(tenant)
            .join("ad4m_db.sqlite")
            .is_file(),
        "the target holds the tenant"
    );
    (began, done, reply["value"].clone())
}

fn finish_run(
    acked: &[(usize, Instant)],
    began: Instant,
    done: Instant,
    report: &Value,
) -> MoveRun {
    let ms = |key: &str| report[key].as_f64().unwrap();
    let after = acked
        .iter()
        .find(|(_, at)| *at > done)
        .map(|(_, at)| *at)
        .expect("a write was acknowledged after the move");
    MoveRun {
        total_ms: ms("totalMs"),
        drain_ms: ms("drainMs"),
        restore_ms: ms("restoreMs"),
        probe_ms: ms("probeMs"),
        gap_ms: longest_gap(acked, began, after).as_secs_f64() * 1000.0,
        snapshot_mb: report["snapshotBytes"].as_f64().unwrap() / 1e6,
    }
}

fn summary(label: &str, runs: &[MoveRun]) {
    let column = |f: fn(&MoveRun) -> f64| {
        let mut values: Vec<f64> = runs.iter().map(f).collect();
        values.sort_by(|a, b| a.partial_cmp(b).unwrap());
        (percentile(&values, 0.5), percentile(&values, 0.95))
    };
    let (total50, total95) = column(|r| r.total_ms);
    let (drain50, drain95) = column(|r| r.drain_ms);
    let (restore50, restore95) = column(|r| r.restore_ms);
    let (probe50, probe95) = column(|r| r.probe_ms);
    let (gap50, gap95) = column(|r| r.gap_ms);
    let (mb50, _) = column(|r| r.snapshot_mb);
    println!(
        "{label}: n={} snapshot {mb50:.1} MB | move ms p50/p95 {total50:.0}/{total95:.0} \
         (drain {drain50:.0}/{drain95:.0}, restore {restore50:.0}/{restore95:.0}, \
         probe {probe50:.0}/{probe95:.0}) | client gap ms p50/p95 {gap50:.0}/{gap95:.0}",
        runs.len()
    );
}

/// Moves a tenant of `perspectives` perspectives `moves` times while a client writes through
/// the gateway; every acknowledged write must be there at the end.
async fn move_under_load(perspectives: usize, moves: usize, filler_mb: usize) -> Vec<MoveRun> {
    let fleet = Fleet::start(0, 300_000);
    let gateway = Gateway::start(&fleet.dir);
    let (rpc, uuids) = tenant_with(&fleet.dir, &gateway, perspectives).await;
    if filler_mb > 0 {
        let node = fleet.node(&fleet.node_of(TENANT).await);
        write_filler(&node.tenant_folder(TENANT).join("filler.bin"), filler_mb);
    }
    let writer = Writer::start(gateway.endpoint(TENANT), uuids[0].clone());
    writer.wait_for_more(20).await;

    let mut marks = Vec::new();
    for _ in 0..moves {
        let (began, done, report) = move_once(&fleet, TENANT).await;
        marks.push((began, done, report));
        // The client writes on the new node before the next move.
        writer.wait_for_more(20).await;
    }
    let acked = writer.finish().await;
    let runs: Vec<MoveRun> = marks
        .iter()
        .map(|(began, done, report)| finish_run(&acked, *began, *done, report))
        .collect();

    // The tenant after the moves: a new client finds the agent unlocked, with no unlock of its own.
    let mut again = Rpc::open(&gateway.endpoint(TENANT))
        .await
        .expect("the client comes back");
    again.ready().await;
    let acked_ns: Vec<usize> = acked.iter().map(|(n, _)| *n).collect();
    assert!(acked_ns.len() > moves, "the client wrote through the moves");
    let lost = assert_state(&mut again, &uuids, &acked_ns).await;
    if lost > 0 {
        let present = again.links(&uuids[0]).await;
        for (n, at) in acked
            .iter()
            .filter(|(n, _)| !present.contains(&written(*n)))
        {
            let signed = |a: Instant, b: Instant| {
                if a >= b {
                    a.duration_since(b).as_millis() as i128
                } else {
                    -(b.duration_since(a).as_millis() as i128)
                }
            };
            let rel: Vec<String> = marks
                .iter()
                .map(|(b, d, _)| {
                    format!(
                        "{} ms from the begin of a move that took {} ms",
                        signed(*at, *b),
                        signed(*d, *b)
                    )
                })
                .collect();
            println!("lost write {n} acked at {rel:?} relative to the moves");
        }
    }
    assert_eq!(lost, 0, "acknowledged writes missing after the move");
    if filler_mb > 0 {
        let node = fleet.node(&fleet.node_of(TENANT).await);
        let size = std::fs::metadata(node.tenant_folder(TENANT).join("filler.bin"))
            .expect("the filler came with the folder")
            .len();
        assert_eq!(size, (filler_mb as u64) << 20, "the filler arrived whole");
    }
    drop(rpc);
    runs
}

/// A file of `mb` MiB of bytes that do not compress.
fn write_filler(path: &Path, mb: usize) {
    let mut file = std::io::BufWriter::new(std::fs::File::create(path).unwrap());
    let mut state = 0x9E37_79B9_7F4A_7C15u64;
    let mut block = vec![0u8; 1 << 20];
    for _ in 0..mb {
        for word in block.chunks_exact_mut(8) {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            word.copy_from_slice(&state.to_le_bytes());
        }
        file.write_all(&block).unwrap();
    }
    file.flush().unwrap();
}

#[tokio::test]
async fn a_tenant_with_one_perspective_moves_and_keeps_every_acknowledged_write() {
    let runs = move_under_load(1, 2, 0).await;
    summary("1 perspective", &runs);
}

#[tokio::test]
async fn a_tenant_with_five_perspectives_moves_and_keeps_every_acknowledged_write() {
    let runs = move_under_load(5, 2, 0).await;
    summary("5 perspectives", &runs);
}

#[tokio::test]
async fn a_tenant_with_thirty_perspectives_moves_and_keeps_every_acknowledged_write() {
    let runs = move_under_load(30, 2, 0).await;
    summary("30 perspectives", &runs);
}

#[tokio::test]
#[ignore = "a measurement: run by name"]
async fn move_time_by_perspectives() {
    let repeats = env_count("MOVE_REPEATS", 5);
    for perspectives in [1, 5, 30] {
        let runs = move_under_load(perspectives, repeats, 0).await;
        summary(&format!("{perspectives} perspectives"), &runs);
    }
}

#[tokio::test]
#[ignore = "a measurement: run by name"]
async fn move_time_by_folder_size() {
    let repeats = env_count("MOVE_REPEATS", 3);
    for mb in [50, 500] {
        let runs = move_under_load(1, repeats, mb).await;
        summary(&format!("{mb} MB folder"), &runs);
    }
}

/// Waits until the node has uploaded `count` live snapshots of the tenant that differ from each
/// other and from the one it held at the call.
async fn wait_for_snapshots(node: &Node, count: usize) {
    let seen = std::cell::RefCell::new(BTreeSet::new());
    let sha = || {
        node.persisted(TENANT)["last_snapshot"]["sha256"]
            .as_str()
            .map(str::to_string)
    };
    let first = sha();
    wait_for("the live snapshots", DEADLINE, || async {
        if let Some(s) = sha().filter(|s| Some(s) != first.as_ref()) {
            seen.borrow_mut().insert(s);
        }
        (seen.borrow().len() >= count).then_some(())
    })
    .await;
}

/// What one failover cost.
struct Failover {
    /// From the kill to the first write the client got acknowledged on the other node.
    failover_ms: f64,
    /// Acknowledged writes that are not on the tenant any more.
    lost: usize,
    /// The span of time before the kill the lost writes were acknowledged in.
    lost_span_ms: f64,
}

/// Kills the node a tenant runs on (SIGKILL) while a client writes, lets the directory place the
/// tenant on the other node from its last snapshot, and counts the acknowledged writes the
/// snapshot did not hold.
async fn failover_once() -> Failover {
    let mut fleet = Fleet::start(SNAPSHOT_SECS, 300_000);
    let gateway = Gateway::start(&fleet.dir);
    let (rpc, uuids) = tenant_with(&fleet.dir, &gateway, 1).await;
    let victim = fleet.node_of(TENANT).await;
    let survivor = Fleet::other(&victim);
    let writer = Writer::start(gateway.endpoint(TENANT), uuids[0].clone());
    wait_for_snapshots(fleet.node(&victim), 2).await;
    writer.wait_for_more(20).await;
    let pid = fleet.node(&victim).tenant(TENANT).await["pid"]
        .as_u64()
        .expect("the tenant has an executor");

    let killed = Instant::now();
    let victim_index = usize::from(victim != "a");
    fleet.nodes[victim_index].kill();
    wait_for("the executor to die with its node", DEADLINE, || async {
        (!alive(pid)).then_some(())
    })
    .await;
    let end = Instant::now() + Duration::from_secs(60);
    loop {
        let p = fleet.dir.resolve(TENANT).await;
        if p["node"] == survivor && p["state"] == "running" {
            break;
        }
        assert!(
            Instant::now() < end,
            "the directory did not place the tenant again: {p}; the survivor says {}",
            fleet.node(survivor).tenant(TENANT).await
        );
        tokio::time::sleep(POLL).await;
    }
    writer.wait_for_more(20).await;
    let acked = writer.finish().await;

    let mut again = Rpc::open(&gateway.endpoint(TENANT))
        .await
        .expect("the client comes back");
    again.ready().await;
    let present = again.links(&uuids[0]).await;
    let lost: Vec<&(usize, Instant)> = acked
        .iter()
        .filter(|(n, _)| !present.contains(&written(*n)))
        .collect();
    let first_after = acked
        .iter()
        .find(|(_, at)| *at > killed)
        .map(|(_, at)| *at)
        .expect("a write was acknowledged on the other node");
    let lost_span = match (lost.first(), lost.last()) {
        (Some(first), Some(last)) => {
            assert!(
                last.1 <= killed,
                "a write acknowledged after the kill was lost"
            );
            killed - first.1
        }
        _ => Duration::ZERO,
    };
    drop(rpc);
    Failover {
        failover_ms: (first_after - killed).as_secs_f64() * 1000.0,
        lost: lost.len(),
        lost_span_ms: lost_span.as_secs_f64() * 1000.0,
    }
}

#[tokio::test]
async fn a_killed_node_loses_at_most_one_snapshot_interval_of_writes() {
    let run = failover_once().await;
    println!(
        "failover {:.0} ms, {} acknowledged writes lost over the last {:.0} ms before the kill",
        run.failover_ms, run.lost, run.lost_span_ms
    );
    // One interval, the poll of the uploader, and the time a snapshot and its upload take.
    let allowed = (SNAPSHOT_SECS * 1000 + 4000) as f64;
    assert!(
        run.lost_span_ms <= allowed,
        "the lost writes span {:.0} ms, more than one snapshot interval ({allowed:.0} ms)",
        run.lost_span_ms
    );
}

#[tokio::test]
#[ignore = "a measurement: run by name"]
async fn failover_time() {
    let repeats = env_count("FAILOVER_REPEATS", 5);
    let mut ms = Vec::new();
    let mut lost = Vec::new();
    for _ in 0..repeats {
        let run = failover_once().await;
        ms.push(run.failover_ms);
        lost.push(run.lost as f64);
    }
    ms.sort_by(|a, b| a.partial_cmp(b).unwrap());
    lost.sort_by(|a, b| a.partial_cmp(b).unwrap());
    println!(
        "failover n={repeats} (lease 3000 ms, snapshot every {SNAPSHOT_SECS} s, one write per 10 ms): \
         ms p50/p95 {:.0}/{:.0}; acknowledged writes lost p50/p95 {:.0}/{:.0}",
        percentile(&ms, 0.5),
        percentile(&ms, 0.95),
        percentile(&lost, 0.5),
        percentile(&lost, 0.95)
    );
}

#[tokio::test]
async fn a_node_that_comes_back_after_its_lease_serves_nothing_and_stops_its_tenant() {
    let mut fleet = Fleet::start(1, 300_000);
    let gateway = Gateway::start(&fleet.dir);
    let (mut rpc, uuids) = tenant_with(&fleet.dir, &gateway, 1).await;
    let stale = fleet.node_of(TENANT).await;
    let fresh = Fleet::other(&stale);
    rpc.ok(
        "perspective.addLink",
        link_params(&uuids[0], "test://before", 1),
    )
    .await;
    wait_for_snapshots(fleet.node(&stale), 2).await;
    let pid = fleet.node(&stale).tenant(TENANT).await["pid"]
        .as_u64()
        .expect("the tenant has an executor");

    // A client that dialled the node itself before it stopped.
    let mut direct = Rpc::open(&fleet.node(&stale).direct_ws_url(TENANT))
        .await
        .expect("the node serves its tenant");
    assert_eq!(direct.links(&uuids[0]).await.len(), 4);

    let stopped = &fleet.nodes[usize::from(stale != "a")];
    signal(&stopped.child, "-STOP");
    wait_for(
        "the directory to fail the tenant over",
        DEADLINE,
        || async {
            let p = fleet.dir.resolve(TENANT).await;
            (p["node"] == fresh && p["state"] == "running").then_some(())
        },
    )
    .await;
    let mut moved = Rpc::open(&gateway.endpoint(TENANT))
        .await
        .expect("the gateway lets the client in");
    moved.ready().await;
    moved
        .ok(
            "perspective.addLink",
            link_params(&uuids[0], "test://after", 1),
        )
        .await;

    // The node wakes: its lease is over, so what a client sends it is refused before the fence
    // loop has run.
    signal(&stopped.child, "-CONT");
    let write = direct
        .try_call(
            "perspective.addLink",
            link_params(&uuids[0], "test://stale", 1),
            Duration::from_secs(30),
        )
        .await;
    assert!(
        write.map_or(true, |frame| frame.get("error").is_some()),
        "the node that lost its lease acknowledged a write"
    );
    wait_for("the old executor to stop", DEADLINE, || async {
        (!alive(pid)).then_some(())
    })
    .await;
    let node = fleet.node(&stale);
    let end = Instant::now() + DEADLINE;
    loop {
        let status = node.tenant(TENANT).await;
        let folder = node.tenant_folder(TENANT).exists();
        // The node lists the tenant as drained (no executor, no port) once it has let it go.
        let gone = status.is_null() || (status["phase"] == "drained" && status["pid"].is_null());
        if gone && !folder {
            break;
        }
        assert!(
            Instant::now() < end,
            "the node kept the tenant: status {status}, folder present {folder}"
        );
        tokio::time::sleep(POLL).await;
    }
    if let Ok(mut late) = Rpc::open(&node.direct_ws_url(TENANT)).await {
        assert!(
            late.try_call("agent.status", json!({}), Duration::from_secs(10))
                .await
                .is_err(),
            "the node serves a tenant it lost"
        );
    }

    let links = moved.links(&uuids[0]).await;
    assert!(links.contains(&("test://before/1".into(), "test://t/1".into())));
    assert!(links.contains(&("test://after/1".into(), "test://t/1".into())));
    assert!(
        !links.contains(&("test://stale/1".into(), "test://t/1".into())),
        "a write reached the old node and the tenant"
    );
    fleet.nodes[usize::from(fresh != "a")].stop();
}

#[tokio::test]
async fn a_target_killed_during_the_restore_leaves_the_tenant_on_the_source() {
    let mut fleet = Fleet::start(0, 300_000);
    let gateway = Gateway::start(&fleet.dir);
    let (rpc, uuids) = tenant_with(&fleet.dir, &gateway, 1).await;
    let source = fleet.node_of(TENANT).await;
    let target = Fleet::other(&source);
    let epoch = fleet.dir.resolve(TENANT).await["epoch"].as_u64().unwrap();
    write_filler(
        &fleet.node(&source).tenant_folder(TENANT).join("filler.bin"),
        300,
    );
    let writer = Writer::start(gateway.endpoint(TENANT), uuids[0].clone());
    writer.wait_for_more(20).await;

    let target_folder = fleet.node(target).tenant_folder(TENANT);
    let target_index = usize::from(target != "a");
    let dir = &fleet.dir;
    let victim = &mut fleet.nodes[target_index];
    let (reply, ()) = tokio::join!(dir.move_tenant(TENANT, target), async {
        wait_for("the target to start restoring", DEADLINE, || async {
            target_folder.exists().then_some(())
        })
        .await;
        victim.kill();
    });
    assert_eq!(reply["type"], "refused", "{reply}");
    let placement = fleet.dir.resolve(TENANT).await;
    assert_eq!(placement["node"], source.as_str(), "{placement}");
    assert_eq!(placement["state"], "running", "{placement}");
    assert!(
        placement["epoch"].as_u64().unwrap() > epoch + 1,
        "{placement}"
    );
    assert!(fleet
        .node(&source)
        .tenant_folder(TENANT)
        .join("filler.bin")
        .is_file());

    writer.wait_for_more(20).await;
    let acked: Vec<usize> = writer.finish().await.iter().map(|(n, _)| *n).collect();
    let mut again = Rpc::open(&gateway.endpoint(TENANT))
        .await
        .expect("the client comes back");
    again.ready().await;
    assert_eq!(assert_state(&mut again, &uuids, &acked).await, 0);
    drop(rpc);
}

#[tokio::test]
async fn a_target_that_stops_answering_times_the_move_out_and_the_tenant_runs_on_the_source() {
    let fleet = Fleet::start(0, 8_000);
    let gateway = Gateway::start(&fleet.dir);
    let (rpc, uuids) = tenant_with(&fleet.dir, &gateway, 1).await;
    let source = fleet.node_of(TENANT).await;
    let target = Fleet::other(&source);
    let epoch = fleet.dir.resolve(TENANT).await["epoch"].as_u64().unwrap();
    let writer = Writer::start(gateway.endpoint(TENANT), uuids[0].clone());
    writer.wait_for_more(20).await;

    let stopped = fleet.node(target);
    signal(&stopped.child, "-STOP");
    let reply = fleet.dir.move_tenant(TENANT, target).await;
    assert_eq!(reply["type"], "refused", "{reply}");
    let placement = fleet.dir.resolve(TENANT).await;
    assert_eq!(placement["node"], source.as_str(), "{placement}");
    assert_eq!(placement["state"], "running", "{placement}");
    assert!(
        placement["epoch"].as_u64().unwrap() > epoch + 1,
        "{placement}"
    );

    // The target wakes with the request of the move still queued. Whatever it starts is not
    // owned by it in the record, and its fence stops it.
    signal(&stopped.child, "-CONT");
    let _ = stopped.tenant(TENANT).await;
    wait_for("the target to hold nothing", DEADLINE, || async {
        let row = stopped.tenant(TENANT).await;
        let idle = row.is_null() || row["phase"] != "running";
        (idle && !stopped.tenant_folder(TENANT).exists()).then_some(())
    })
    .await;
    writer.wait_for_more(20).await;
    let acked: Vec<usize> = writer.finish().await.iter().map(|(n, _)| *n).collect();
    let mut again = Rpc::open(&gateway.endpoint(TENANT))
        .await
        .expect("the client comes back");
    again.ready().await;
    assert_eq!(assert_state(&mut again, &uuids, &acked).await, 0);
    drop(rpc);
}

#[tokio::test]
async fn a_held_tenant_runs_no_executor_refuses_calls_and_returns_with_its_data() {
    let fleet = Fleet::start(0, 300_000);
    let gateway = Gateway::start(&fleet.dir);
    let (_rpc, uuids) = tenant_with(&fleet.dir, &gateway, 1).await;
    let node = fleet.node_of(TENANT).await;
    let epoch = fleet.dir.resolve(TENANT).await["epoch"].as_u64().unwrap();
    let pid = fleet.node(&node).tenant(TENANT).await["pid"]
        .as_u64()
        .expect("the tenant has an executor");

    // Hold, twice: the second finds it held. The executor is gone, the folder stays.
    for _ in 0..2 {
        assert_eq!(
            fleet.dir.billing("hold", TENANT).await,
            json!({"type": "ok"})
        );
    }
    wait_for("the executor to stop", DEADLINE, || async {
        (!alive(pid)).then_some(())
    })
    .await;
    let held = fleet.dir.resolve(TENANT).await;
    assert_eq!(held["state"], "held", "{held}");
    assert!(held["epoch"].as_u64().unwrap() > epoch);
    assert!(fleet.node(&node).tenant_folder(TENANT).exists());
    assert_eq!(fleet.node(&node).tenant(TENANT).await["phase"], "drained");
    assert!(
        !fleet
            .node(Fleet::other(&node))
            .tenant_folder(TENANT)
            .exists(),
        "no other node took it"
    );
    // The gateway names the hold; it neither waits nor restarts the executor.
    let refused = Rpc::open(&gateway.endpoint(TENANT)).await.err();
    assert_eq!(refused.as_deref(), Some("http 423"));
    assert!(!alive(pid));

    // Release, twice: it runs again on its node, from its folder, and the data is there.
    for _ in 0..2 {
        assert_eq!(
            fleet.dir.billing("release", TENANT).await,
            json!({"type": "ok"})
        );
    }
    let running = fleet.dir.resolve(TENANT).await;
    assert_eq!(running["state"], "running", "{running}");
    assert_eq!(running["node"], node.as_str());
    assert!(running["epoch"].as_u64().unwrap() > held["epoch"].as_u64().unwrap());
    let new_pid = fleet.node(&node).tenant(TENANT).await["pid"]
        .as_u64()
        .expect("the tenant runs again");
    assert_ne!(new_pid, pid);
    let mut again = Rpc::open(&gateway.endpoint(TENANT))
        .await
        .expect("the gateway lets the tenant in again");
    again.ready().await;
    assert_eq!(assert_state(&mut again, &uuids, &[]).await, 0);

    // A hold or a release of an instance nobody registered is `notFound`.
    for kind in ["hold", "release"] {
        assert_eq!(
            fleet.dir.billing(kind, "nobody").await,
            json!({"type": "notFound"})
        );
    }
}

#[tokio::test]
async fn a_hold_is_refused_while_a_move_is_open() {
    let fleet = Fleet::start(0, 300_000);
    fleet.dir.register_when_nodes_are_known(TENANT).await;
    // An outside mover began a move and has not finished it.
    let begun = fleet
        .dir
        .gateway(json!({"type": "beginMove", "tenant": TENANT}))
        .await;
    assert_eq!(begun["type"], "placed", "{begun}");
    let refused = fleet.dir.billing("hold", TENANT).await;
    assert_eq!(refused["type"], "refused", "{refused}");
    assert!(refused["value"].as_str().unwrap().contains("moving"));
    assert_eq!(fleet.dir.resolve(TENANT).await["state"], "moving");
}

#[tokio::test]
async fn a_held_tenant_is_not_moved_and_a_lost_node_does_not_place_it() {
    let mut fleet = Fleet::start(0, 300_000);
    fleet.dir.register_when_nodes_are_known(TENANT).await;
    assert_eq!(fleet.dir.billing("hold", TENANT).await["type"], "ok");
    let moved = fleet
        .dir
        .move_tenant(TENANT, Fleet::other(&fleet.node_of(TENANT).await))
        .await;
    assert_eq!(moved["type"], "refused", "{moved}");

    // The node that holds the folder dies: the lease ends, and nothing places a held tenant
    // (a failover would start it on the other node).
    let from = fleet.node_of(TENANT).await;
    fleet.nodes[usize::from(from != "a")].kill();
    wait_for(
        "the directory to see the node's lease end",
        DEADLINE,
        || async { (fleet.dir.resolve(TENANT).await["node"].is_null()).then_some(()) },
    )
    .await;
    let held = fleet.dir.resolve(TENANT).await;
    assert_eq!(held["state"], "held", "{held}");
    assert!(!fleet
        .node(Fleet::other(&from))
        .tenant_folder(TENANT)
        .exists());

    // A release then places it on the node that is left, from its last snapshot.
    assert_eq!(fleet.dir.billing("release", TENANT).await["type"], "ok");
    let running = fleet.dir.resolve(TENANT).await;
    assert_eq!(running["state"], "running", "{running}");
    assert_eq!(running["node"], Fleet::other(&from));
}
