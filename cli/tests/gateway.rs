//! The gateway (`ad4m-executor gateway`) with real processes over real sockets: the hosting
//! backend, the directory, two node agents, one executor child per instance and the gateway in
//! front. Clients are raw WebSockets and HTTP requests. A client reaches its instance as it would
//! reach a self-hosted executor: the executor's own credential, and the instance's host name
//! (`<instance>.<base domain>`) on the gateway's port. No client ever unlocks an agent: the node
//! unlocks every instance it starts.
//!
//! The measurements are `#[ignore]` and run by name; each prints its numbers with `--nocapture`:
//! `added_latency` (`GATEWAY_RPCS`, default 1000) and `idle_connection_memory`
//! (`GATEWAY_CONNECTIONS`, default 1000).
#![cfg(unix)]

use futures::{SinkExt, StreamExt};
use serde_json::{json, Value};
use std::collections::VecDeque;
use std::future::Future;
use std::path::Path;
use std::process::{Child, Command, Stdio};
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
const DEADLINE: Duration = Duration::from_secs(120);
const LONG_HOLD_MS: u64 = 90_000;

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
    fn start(lease_ms: u64) -> Dir {
        let work = tempfile::tempdir().unwrap();
        let ports = work.path().join("ports.json");
        let mut child = Command::new(EXECUTOR)
            .arg("directory")
            .arg("--db-path")
            .arg(work.path().join("directory.sqlite"))
            .args(["--lease-ms", &lease_ms.to_string()])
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
        wait_for("a node to take the instance", DEADLINE, || async {
            let body = self
                .gateway(json!({"type": "register", "tenant": tenant,
                    "need": {"memoryMb": 128}}))
                .await;
            match body["type"].as_str() {
                Some("placed") => Some(body["value"].clone()),
                _ if body["value"]
                    .as_str()
                    .is_some_and(|e| e.starts_with("no node")) =>
                {
                    None
                }
                _ => panic!("register {tenant}: {body}"),
            }
        })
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
    proxy: u16,
    _ports: tempfile::TempDir,
}

impl Node {
    fn start(backend: &Backend, dir: &Dir, id: &str, data_root: &Path) -> Node {
        let ports_dir = tempfile::tempdir().unwrap();
        let ports = ports_dir.path().join("ports.json");
        let mut child = Command::new(EXECUTOR)
            .arg("node")
            .arg("--data-root")
            .arg(data_root)
            .arg("--hosting-backend-url")
            .arg(format!("http://127.0.0.1:{}", backend.port))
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
            proxy: v["proxy"].as_u64().unwrap() as u16,
            _ports: ports_dir,
        }
    }

    /// A planned stop: the node snapshots and stops its instances and leaves the directory.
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

    fn direct(&self, tenant: &str) -> Endpoint {
        Endpoint {
            url: format!(
                "ws://127.0.0.1:{}/t/{tenant}/api/v1/ws?token={}",
                self.proxy,
                urlencoding::encode(&admin_credential(tenant))
            ),
            host: None,
        }
    }
}

impl Drop for Node {
    fn drop(&mut self) {
        if matches!(self.child.try_wait(), Ok(Some(_))) {
            return;
        }
        self.stop();
    }
}

/// The operator credential the node gives an instance.
fn admin_credential(tenant: &str) -> String {
    rust_executor::node::supervisor::tenant_admin_credential(NODE_SECRET, tenant)
}

/// Two nodes (`a`, `b`) joined to a directory with a 3 s lease.
struct Fleet {
    _backend: Backend,
    dir: Dir,
    _roots: [tempfile::TempDir; 2],
    nodes: [Option<Node>; 2],
}

impl Fleet {
    fn start() -> Fleet {
        let backend = Backend::start();
        let dir = Dir::start(3000);
        let roots = [tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap()];
        let nodes = [
            Some(Node::start(
                &backend,
                &dir,
                "a",
                &roots[0].path().join("tenants"),
            )),
            Some(Node::start(
                &backend,
                &dir,
                "b",
                &roots[1].path().join("tenants"),
            )),
        ];
        Fleet {
            _backend: backend,
            dir,
            _roots: roots,
            nodes,
        }
    }

    fn node(&mut self, id: &str) -> &mut Node {
        self.nodes[usize::from(id != "a")]
            .as_mut()
            .expect("the node runs")
    }

    /// The node the directory placed `tenant` on.
    async fn node_of(&self, tenant: &str) -> String {
        self.dir.resolve(tenant).await["node"]
            .as_str()
            .expect("the instance is placed")
            .to_string()
    }
}

/// `ad4m-executor gateway`.
struct Gateway {
    child: Child,
    port: u16,
    http: reqwest::Client,
    _work: tempfile::TempDir,
}

impl Gateway {
    fn start(dir: &Dir, hold_ms: u64) -> Gateway {
        let work = tempfile::tempdir().unwrap();
        let ports = work.path().join("ports.json");
        let mut child = Command::new(EXECUTOR)
            .arg("gateway")
            .args(["--directory-url", &dir.url()])
            .args(["--base-domain", BASE_DOMAIN])
            .args(["--hold-ms", &hold_ms.to_string()])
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
            http: reqwest::Client::new(),
            _work: work,
        }
    }

    /// The executor's WebSocket as a client of `tenant` dials it: the executor's own
    /// credential in `token`, the instance's host name on the gateway's port.
    fn endpoint(&self, tenant: &str) -> Endpoint {
        self.endpoint_with(tenant, &admin_credential(tenant))
    }

    /// As [`Gateway::endpoint`], with a credential of the caller's choice.
    fn endpoint_with(&self, tenant: &str, credential: &str) -> Endpoint {
        Endpoint {
            url: format!(
                "ws://127.0.0.1:{}/api/v1/ws?token={}",
                self.port,
                urlencoding::encode(credential)
            ),
            host: Some(format!("{tenant}.{BASE_DOMAIN}")),
        }
    }

    /// `GET path` as a client that names `host`.
    async fn get(&self, host: &str, path: &str) -> reqwest::Response {
        self.http
            .get(format!("http://127.0.0.1:{}{path}", self.port))
            .header("host", host)
            .send()
            .await
            .unwrap()
    }

    fn rss_kb(&self) -> u64 {
        std::fs::read_to_string(format!("/proc/{}/status", self.child.id()))
            .unwrap()
            .lines()
            .find_map(|l| l.strip_prefix("VmRSS:"))
            .and_then(|v| v.trim().trim_end_matches("kB").trim().parse().ok())
            .expect("VmRSS")
    }

    async fn metrics(&self) -> String {
        self.http
            .get(format!("http://127.0.0.1:{}/metrics", self.port))
            .header("host", BASE_DOMAIN)
            .bearer_auth(METRICS_TOKEN)
            .send()
            .await
            .unwrap()
            .text()
            .await
            .unwrap()
    }

    /// The value of one series of the gateway's `/metrics`, e.g. `connections_open` or
    /// `holds_total{reason="moving"}`.
    async fn metric(&self, series: &str) -> u64 {
        let want = format!("ad4m_gateway_{series} ");
        self.metrics()
            .await
            .lines()
            .find_map(|l| l.strip_prefix(want.as_str()))
            .unwrap_or_else(|| panic!("no series {series}"))
            .parse()
            .unwrap()
    }

    fn kill(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

impl Drop for Gateway {
    fn drop(&mut self) {
        self.kill();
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
    /// Frames without an `id` that arrived while a call waited for its reply.
    events: VecDeque<Value>,
}

const CALL_LIMIT: Duration = Duration::from_secs(120);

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
            Ok((ws, _)) => Ok(Rpc {
                ws,
                seq: 0,
                events: VecDeque::new(),
            }),
            Err(tungstenite::Error::Http(response)) => {
                Err(format!("http {}", response.status().as_u16()))
            }
            Err(e) => Err(e.to_string()),
        }
    }

    async fn frame(&mut self, limit: Duration) -> Result<Value, String> {
        loop {
            let next = tokio::time::timeout(limit, self.ws.next())
                .await
                .map_err(|_| "timed out".to_string())?;
            match next {
                Some(Ok(Message::Text(text))) => {
                    return serde_json::from_str(text.as_str()).map_err(|e| e.to_string())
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

    /// The reply frame (`result` or `error`) of one call.
    async fn call(&mut self, method: &str, params: Value) -> Value {
        self.seq += 1;
        let id = format!("t-{}", self.seq);
        self.ws
            .send(Message::text(
                json!({"id": id, "type": method, "params": params}).to_string(),
            ))
            .await
            .expect("send");
        loop {
            let frame = self
                .frame(CALL_LIMIT)
                .await
                .unwrap_or_else(|e| panic!("{method}: {e}"));
            if frame["id"] == id.as_str() {
                return frame;
            }
            if frame.get("id").is_none() {
                self.events.push_back(frame);
            }
        }
    }

    async fn ok(&mut self, method: &str, params: Value) -> Value {
        let frame = self.call(method, params).await;
        assert!(frame.get("error").is_none(), "{method}: {frame}");
        frame["result"].clone()
    }

    /// The next event that satisfies `want`, already received or still to come.
    async fn event(&mut self, limit: Duration, want: impl Fn(&Value) -> bool) -> Option<Value> {
        if let Some(i) = self.events.iter().position(&want) {
            return self.events.remove(i);
        }
        let end = Instant::now() + limit;
        loop {
            let left = end.saturating_duration_since(Instant::now());
            let frame = self.frame(left).await.ok()?;
            if want(&frame) {
                return Some(frame);
            }
            if frame.get("id").is_none() {
                self.events.push_back(frame);
            }
        }
    }

    /// The instance's agent exists and is unlocked. The client never generates or unlocks it:
    /// the node does, at first start, after a move and after a failover.
    async fn assert_unlocked(&mut self) {
        let status = self.ok("agent.status", json!({})).await;
        assert!(
            status["isInitialized"] == true && status["isUnlocked"] == true,
            "the node left the agent locked: {status}"
        );
    }

    /// What an SDK client does after every (re)connect: the event watch, then the live query.
    async fn subscribe(&mut self, uuid: &str, subscription: &str) {
        self.ok("events.watch", json!({"link-added": [uuid]})).await;
        self.ok(
            "perspective.subscribe",
            json!({"uuid": uuid, "subscriptionId": subscription, "sparql": LIVE_QUERY}),
        )
        .await;
    }

    async fn add_link(&mut self, uuid: &str, n: usize) {
        self.ok(
            "perspective.addLink",
            json!({"uuid": uuid, "link": {"source": format!("test://s/{n}"),
                "predicate": "test://knows", "target": format!("test://t/{n}")}}),
        )
        .await;
    }

    async fn links(&mut self, uuid: &str) -> Vec<(String, String, String)> {
        let mut rows: Vec<_> = self
            .ok("perspective.queryLinks", json!({"uuid": uuid}))
            .await
            .as_array()
            .unwrap()
            .iter()
            .map(|l| {
                let d = &l["data"];
                (
                    d["source"].as_str().unwrap().to_string(),
                    d["predicate"].as_str().unwrap_or("").to_string(),
                    d["target"].as_str().unwrap().to_string(),
                )
            })
            .collect();
        rows.sort();
        rows
    }
}

const LIVE_QUERY: &str = "SELECT ?s ?p ?o WHERE { ?s ?p ?o }";

/// A registered instance with one perspective of three links, opened through the gateway. The
/// client generates and unlocks nothing: it finds the agent ready.
async fn instance_through(dir: &Dir, gateway: &Gateway, tenant: &str) -> (Rpc, String) {
    dir.register_when_nodes_are_known(tenant).await;
    let mut rpc = Rpc::open(&gateway.endpoint(tenant))
        .await
        .expect("the gateway lets the instance in");
    rpc.assert_unlocked().await;
    let uuid = rpc.ok("perspective.create", json!({"name": "p"})).await["uuid"]
        .as_str()
        .unwrap()
        .to_string();
    for n in 0..3 {
        rpc.add_link(&uuid, n).await;
    }
    (rpc, uuid)
}

fn is_event(kind: &'static str) -> impl Fn(&Value) -> bool {
    move |frame| frame["type"] == kind
}

#[tokio::test]
async fn an_instance_answers_through_the_gateway_like_direct_access() {
    let mut fleet = Fleet::start();
    let gateway = Gateway::start(&fleet.dir, LONG_HOLD_MS);

    let (mut through, uuid) = instance_through(&fleet.dir, &gateway, "acme").await;
    let node = fleet.node_of("acme").await;
    let mut direct = Rpc::open(&fleet.node(&node).direct("acme"))
        .await
        .expect("direct access");
    let expected: Vec<_> = (0..3)
        .map(|n| {
            (
                format!("test://s/{n}"),
                "test://knows".to_string(),
                format!("test://t/{n}"),
            )
        })
        .collect();
    assert_eq!(through.links(&uuid).await, expected);
    assert_eq!(direct.links(&uuid).await, expected, "the same answers");
    assert_eq!(
        through.call("agent.status", json!({})).await["result"],
        direct.call("agent.status", json!({})).await["result"]
    );

    // HTTP: the executor's own credential in `Authorization`, which the executor checks; the
    // gateway adds and checks nothing.
    let health = gateway.get("acme.gw.test", "/health").await;
    assert_eq!(health.status().as_u16(), 200);
    assert_eq!(health.json::<Value>().await.unwrap()["status"], "ok");

    // The gateway's own counters are on the bare base domain, behind the metrics token.
    let metrics = gateway.metrics().await;
    assert!(
        metrics.contains("ad4m_gateway_connections_open"),
        "{metrics}"
    );
    let unauthorized = gateway
        .http
        .get(format!("http://127.0.0.1:{}/metrics", gateway.port))
        .header("host", BASE_DOMAIN)
        .send()
        .await
        .unwrap();
    assert_ne!(
        unauthorized.status().as_u16(),
        200,
        "the metrics token is required"
    );
}

#[tokio::test]
async fn an_unknown_instance_is_not_found_and_is_never_placed() {
    let fleet = Fleet::start();
    let gateway = Gateway::start(&fleet.dir, LONG_HOLD_MS);
    // A known instance, so a node has heartbeat and a refusal is not "no node".
    let (_acme, _) = instance_through(&fleet.dir, &gateway, "acme").await;

    for host in ["ghost.gw.test", "ghost.elsewhere.test", "gw.test.evil.test"] {
        let response = gateway.get(host, "/health").await;
        assert_eq!(response.status().as_u16(), 404, "host {host}");
    }
    assert_eq!(
        Rpc::open(&gateway.endpoint("ghost")).await.err(),
        Some("http 404".to_string())
    );
    // The bare base domain serves the gateway's metrics and nothing of any instance.
    assert_eq!(
        gateway.get(BASE_DOMAIN, "/health").await.status().as_u16(),
        404
    );

    // The gateway placed nothing: the directory still does not know the instance.
    let resolved = fleet
        .dir
        .gateway(json!({"type": "resolve", "tenant": "ghost"}))
        .await;
    assert_eq!(resolved["type"], "notFound", "{resolved}");
}

#[tokio::test]
async fn an_instance_refuses_the_credential_of_another_instance() {
    let fleet = Fleet::start();
    let gateway = Gateway::start(&fleet.dir, LONG_HOLD_MS);
    let (mut acme, uuid) = instance_through(&fleet.dir, &gateway, "acme").await;
    let (mut other, _) = instance_through(&fleet.dir, &gateway, "other").await;

    // The gateway forwards what it is given and the executor decides: `other`'s credential on
    // `acme`'s host is refused by `acme`'s executor.
    match Rpc::open(&gateway.endpoint_with("acme", &admin_credential("other"))).await {
        Err(_) => {}
        Ok(mut wrong) => {
            let request = json!({"id": "x", "type": "perspective.queryLinks",
                "params": {"uuid": uuid}});
            wrong
                .ws
                .send(Message::text(request.to_string()))
                .await
                .unwrap();
            // The executor ends a socket whose credential it does not know (1008); the
            // gateway passes that close on and does not treat it as a move.
            let reply = wrong.frame(Duration::from_secs(10)).await;
            assert!(
                reply.as_ref().is_err_and(|e| e == "closed 1008")
                    || reply.as_ref().is_ok_and(|f| f.get("error").is_some()),
                "the credential of another instance was taken: {reply:?}"
            );
        }
    }
    let looked = other
        .call("perspective.queryLinks", json!({"uuid": uuid}))
        .await;
    assert!(
        looked.get("error").is_some() || looked["result"] == json!([]),
        "acme's perspective is not other's: {looked}"
    );
    assert_eq!(acme.links(&uuid).await.len(), 3);
}

#[tokio::test]
async fn a_call_held_past_its_deadline_ends_overloaded() {
    let fleet = Fleet::start();
    let patient = Gateway::start(&fleet.dir, LONG_HOLD_MS);
    let (_acme, _) = instance_through(&fleet.dir, &patient, "acme").await;
    let node = fleet.node_of("acme").await;
    let other = if node == "a" { "b" } else { "a" };
    // BeginMove: the instance is moving until a FinishMove that never comes.
    let moving = fleet
        .dir
        .gateway(json!({"type": "beginMove", "tenant": "acme", "to": other}))
        .await;
    assert_eq!(moving["type"], "placed", "{moving}");

    let impatient = Gateway::start(&fleet.dir, 1500);
    let started = Instant::now();
    let response = impatient.get("acme.gw.test", "/health").await;
    let waited = started.elapsed();
    assert_eq!(response.status().as_u16(), 429);
    assert_eq!(response.headers()["retry-after"], "1");
    let body: Value = response.json().await.unwrap();
    assert_eq!(body["kind"], "overloaded", "{body}");
    assert_eq!(body["reason"], "moving", "{body}");
    assert!(
        waited >= Duration::from_millis(1000) && waited < Duration::from_secs(5),
        "held {waited:?}, the deadline is 1.5 s"
    );
    // A WebSocket is refused the same way, before the upgrade.
    assert_eq!(
        Rpc::open(&impatient.endpoint("acme")).await.err(),
        Some("http 429".to_string())
    );
    assert!(impatient.metric("overloaded_total").await >= 2);
    assert!(impatient.metric("holds_total{reason=\"moving\"}").await >= 2);
}

/// Stops the node that runs `tenant`; the second node takes it over.
async fn stop_its_node(fleet: &mut Fleet, tenant: &str) {
    let node = fleet.node_of(tenant).await;
    fleet.node(&node).stop();
}

/// A client subscription survives a failover through the gateway. The gateway closes the socket
/// with 1012 when the instance's node is gone; the client does what the SDK does on any close:
/// it connects again (`core/src/apiClient.ts` `_onOpen`), sends its event watch again and opens
/// its live query again (`core/src/perspectives/LiveQuery.ts`). The new node unlocked the agent
/// before the gateway let the client in.
#[tokio::test]
async fn a_client_subscription_survives_a_failover_through_the_gateway() {
    let mut fleet = Fleet::start();
    let gateway = Gateway::start(&fleet.dir, LONG_HOLD_MS);
    let (mut rpc, uuid) = instance_through(&fleet.dir, &gateway, "acme").await;
    rpc.subscribe(&uuid, "live-1").await;
    let first_node = fleet.node_of("acme").await;

    stop_its_node(&mut fleet, "acme").await;

    // The gateway ends the client's socket and says it is a restart.
    let closed = loop {
        match rpc.frame(Duration::from_secs(60)).await {
            Ok(_) => continue,
            Err(e) => break e,
        }
    };
    assert_eq!(
        closed, "closed 1012",
        "the gateway tells the client to reconnect"
    );

    // The reconnect is held until the new node is ready; no unlock from the client.
    let endpoint = gateway.endpoint("acme");
    let mut again = wait_for("the client to reconnect", DEADLINE, || async {
        Rpc::open(&endpoint).await.ok()
    })
    .await;
    assert_ne!(fleet.node_of("acme").await, first_node);
    again.assert_unlocked().await;
    assert_eq!(
        again.links(&uuid).await.len(),
        3,
        "the snapshot came with it"
    );
    again.subscribe(&uuid, "live-1").await;

    again.add_link(&uuid, 99).await;
    assert!(
        again
            .event(Duration::from_secs(30), is_event("link-added"))
            .await
            .is_some(),
        "the watch delivers the events of the new node"
    );
    let update = again
        .event(Duration::from_secs(30), |f| {
            f["type"] == "query-subscription-update" && f["subscriptionId"] == "live-1"
        })
        .await;
    assert!(update.is_some(), "the live query delivers updates again");
    wait_for("the old socket to be counted out", DEADLINE, || async {
        (gateway.metric("connections_open").await == 1).then_some(())
    })
    .await;
}

#[tokio::test]
async fn after_a_gateway_restart_the_client_reconnects_and_its_subscription_works() {
    let fleet = Fleet::start();
    let mut gateway = Gateway::start(&fleet.dir, LONG_HOLD_MS);
    let (mut rpc, uuid) = instance_through(&fleet.dir, &gateway, "acme").await;
    rpc.ok("events.watch", json!({"link-added": [uuid]})).await;
    gateway.kill();
    assert!(
        rpc.frame(Duration::from_secs(10)).await.is_err(),
        "the client sees its socket end"
    );

    let gateway = Gateway::start(&fleet.dir, LONG_HOLD_MS);
    let mut again = Rpc::open(&gateway.endpoint("acme"))
        .await
        .expect("the client reconnects");
    again.assert_unlocked().await;
    again.subscribe(&uuid, "live-2").await;
    again.add_link(&uuid, 7).await;
    assert!(again
        .event(Duration::from_secs(30), is_event("link-added"))
        .await
        .is_some());
    assert!(again
        .event(Duration::from_secs(30), |f| {
            f["type"] == "query-subscription-update" && f["subscriptionId"] == "live-2"
        })
        .await
        .is_some());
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

#[tokio::test]
#[ignore = "a measurement: run by name"]
async fn added_latency() {
    let mut fleet = Fleet::start();
    let gateway = Gateway::start(&fleet.dir, LONG_HOLD_MS);
    let (mut through, uuid) = instance_through(&fleet.dir, &gateway, "acme").await;
    let node = fleet.node_of("acme").await;
    let mut direct = Rpc::open(&fleet.node(&node).direct("acme")).await.unwrap();
    let rpcs = env_count("GATEWAY_RPCS", 1000);
    for _ in 0..100 {
        through.links(&uuid).await;
        direct.links(&uuid).await;
    }
    // One call on each socket in turn, so a slow moment hits both.
    let (mut via, mut dir) = (Vec::new(), Vec::new());
    for _ in 0..rpcs {
        let t = Instant::now();
        direct.links(&uuid).await;
        dir.push(t.elapsed().as_secs_f64() * 1000.0);
        let t = Instant::now();
        through.links(&uuid).await;
        via.push(t.elapsed().as_secs_f64() * 1000.0);
    }
    let mut added: Vec<f64> = via.iter().zip(&dir).map(|(v, d)| v - d).collect();
    for (name, values) in [
        ("direct", &mut dir),
        ("gateway", &mut via),
        ("added", &mut added),
    ] {
        values.sort_by(|a, b| a.partial_cmp(b).unwrap());
        println!(
            "{name}: n={} p50={:.3} ms p95={:.3} ms p99={:.3} ms",
            values.len(),
            percentile(values, 0.5),
            percentile(values, 0.95),
            percentile(values, 0.99)
        );
    }
}

#[tokio::test]
#[ignore = "a measurement: run by name"]
async fn idle_connection_memory() {
    let fleet = Fleet::start();
    let gateway = Gateway::start(&fleet.dir, LONG_HOLD_MS);
    let (mut first, _) = instance_through(&fleet.dir, &gateway, "acme").await;
    first.ok("agent.status", json!({})).await;
    let base = gateway.rss_kb();
    let wanted = env_count("GATEWAY_CONNECTIONS", 1000);
    let endpoint = gateway.endpoint("acme");
    let mut open: Vec<Rpc> = Vec::new();
    let mut refused = 0;
    while open.len() + refused < wanted {
        let batch = (wanted - open.len() - refused).min(50);
        let results = futures::future::join_all((0..batch).map(|_| Rpc::open(&endpoint))).await;
        for result in results {
            match result {
                Ok(rpc) => open.push(rpc),
                Err(e) => {
                    eprintln!("a connection was refused: {e}");
                    refused += 1;
                }
            }
        }
    }
    wait_for(
        "the gateway to count them",
        Duration::from_secs(30),
        || async {
            (gateway.metric("connections_open").await as usize >= open.len() + 1).then_some(())
        },
    )
    .await;
    // Let the allocator settle, then read.
    tokio::time::sleep(Duration::from_secs(2)).await;
    let loaded = gateway.rss_kb();
    println!(
        "gateway RSS: {base} kB with 1 connection, {loaded} kB with {} open ({refused} refused): {:.1} kB per connection, {:.1} MB per 1000",
        open.len() + 1,
        (loaded - base) as f64 / open.len().max(1) as f64,
        (loaded - base) as f64 / open.len().max(1) as f64
    );
    first.ok("agent.status", json!({})).await;
    drop(open);
}
