//! The gateway (`ad4m-executor gateway`) with real processes over real sockets: the hosting
//! backend, the directory, two node agents, one executor child per tenant and the gateway in
//! front. Clients are raw WebSockets and HTTP requests that carry a platform token signed with a
//! throwaway Ed25519 key.
//!
//! The measurements are `#[ignore]` and run by name; each prints its numbers with `--nocapture`:
//! `added_latency` (`GATEWAY_RPCS`, default 1000), `idle_connection_memory`
//! (`GATEWAY_CONNECTIONS`, default 1000) and `resubscribe_time`.
#![cfg(unix)]

use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use base64::Engine;
use ed25519_dalek::{Signer, SigningKey};
use futures::{SinkExt, StreamExt};
use serde_json::{json, Value};
use std::collections::VecDeque;
use std::future::Future;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};
use tokio::net::TcpStream;
use tokio_tungstenite::tungstenite::{self, Message};
use tokio_tungstenite::{MaybeTlsStream, WebSocketStream};

const BACKEND_TOKEN: &str = "throwaway-backend-token";
const NODE_SECRET: &str = "throwaway-node-secret";
const CONTROL_TOKEN: &str = "throwaway-control-token";
const NODE_TOKEN: &str = "throwaway-directory-node-token";
const GATEWAY_TOKEN: &str = "throwaway-directory-gateway-token";
const METRICS_TOKEN: &str = "throwaway-gateway-metrics-token";
const PASSPHRASE: &str = "throwaway-passphrase";
const ISSUER: &str = "https://platform.test";
const AUDIENCE: &str = "ad4m-gateway";
const EXECUTOR: &str = env!("CARGO_BIN_EXE_ad4m-executor");
const POLL: Duration = Duration::from_millis(100);
const DEADLINE: Duration = Duration::from_secs(120);
const LONG_HOLD_MS: u64 = 90_000;

fn unix_secs() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_secs()
}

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
            .env("INTERNAL_API_TOKEN", BACKEND_TOKEN)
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
    fn start(backend: &Backend, dir: &Dir, id: &str, data_root: &Path, idle: &str) -> Node {
        let ports_dir = tempfile::tempdir().unwrap();
        let ports = ports_dir.path().join("ports.json");
        let mut child = Command::new(EXECUTOR)
            .arg("node")
            .arg("--data-root")
            .arg(data_root)
            .arg("--hosting-backend-url")
            .arg(format!("http://127.0.0.1:{}", backend.port))
            .args(["--idle", idle, "--sweep-secs", "1"])
            .arg("--ports-file")
            .arg(&ports)
            .args(["--directory-url", &dir.url(), "--node-id", id])
            .args(["--directory-renew-ms", "500"])
            .env("INTERNAL_API_TOKEN", BACKEND_TOKEN)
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

    fn direct_ws_url(&self, tenant: &str) -> String {
        format!(
            "ws://127.0.0.1:{}/t/{tenant}/api/v1/ws?token={}",
            self.proxy,
            urlencoding::encode(&admin_credential(tenant))
        )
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

/// The operator credential the node gives a tenant.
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
    fn start(idle: &str) -> Fleet {
        let backend = Backend::start();
        let dir = Dir::start(3000);
        let roots = [tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap()];
        let nodes = [
            Some(Node::start(
                &backend,
                &dir,
                "a",
                &roots[0].path().join("tenants"),
                idle,
            )),
            Some(Node::start(
                &backend,
                &dir,
                "b",
                &roots[1].path().join("tenants"),
                idle,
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
            .expect("the tenant is placed")
            .to_string()
    }
}

/// The platform: a throwaway signing key and its JWKS file.
struct Platform {
    key: SigningKey,
    jwks: PathBuf,
    _dir: tempfile::TempDir,
}

impl Platform {
    fn new() -> Platform {
        let dir = tempfile::tempdir().unwrap();
        let key = SigningKey::from_bytes(&[7u8; 32]);
        let jwks = dir.path().join("jwks.json");
        std::fs::write(
            &jwks,
            json!({"keys": [{"kty": "OKP", "crv": "Ed25519", "kid": "k1",
                "x": URL_SAFE_NO_PAD.encode(key.verifying_key().as_bytes())}]})
            .to_string(),
        )
        .unwrap();
        Platform {
            key,
            jwks,
            _dir: dir,
        }
    }

    fn sign(&self, key: &SigningKey, claims: Value) -> String {
        let head = URL_SAFE_NO_PAD
            .encode(json!({"alg": "EdDSA", "typ": "at+jwt", "kid": "k1"}).to_string());
        let body = URL_SAFE_NO_PAD.encode(claims.to_string());
        let sig = key.sign(format!("{head}.{body}").as_bytes());
        format!("{head}.{body}.{}", URL_SAFE_NO_PAD.encode(sig.to_bytes()))
    }

    fn claims(&self, tenant: &str, iat: u64, exp: u64, aud: &str) -> Value {
        json!({"iss": ISSUER, "aud": aud, "sub": tenant, "did": "did:key:zthrowaway",
               "sid": "session-1", "jti": format!("jti-{iat}-{exp}"), "iat": iat, "exp": exp})
    }

    /// A good token of `tenant`.
    fn token(&self, tenant: &str) -> String {
        let now = unix_secs();
        self.sign(&self.key, self.claims(tenant, now, now + 600, AUDIENCE))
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
    fn start(dir: &Dir, platform: &Platform, hold_ms: u64) -> Gateway {
        let work = tempfile::tempdir().unwrap();
        let ports = work.path().join("ports.json");
        let mut child = Command::new(EXECUTOR)
            .arg("gateway")
            .args(["--directory-url", &dir.url()])
            .arg("--jwks")
            .arg(&platform.jwks)
            .args(["--issuer", ISSUER, "--audience", AUDIENCE])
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

    /// The URL of the executor's WebSocket as a client of `tenant` dials it: the platform token
    /// in `access_token`, the executor's own credential in `token`.
    fn ws_url(&self, platform_token: &str, tenant: &str) -> String {
        format!(
            "ws://127.0.0.1:{}/api/v1/ws?access_token={platform_token}&token={}",
            self.port,
            urlencoding::encode(&admin_credential(tenant))
        )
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
            .bearer_auth(METRICS_TOKEN)
            .send()
            .await
            .unwrap()
            .text()
            .await
            .unwrap()
    }

    /// The value of one series of the gateway's `/metrics`, e.g. `connections_open` or
    /// `holds_total{reason="waking"}`.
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
    async fn open(url: &str) -> Result<Rpc, String> {
        match tokio_tungstenite::connect_async(url).await {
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

    /// First start: generates the agent. After a wake or a move: unlocks it.
    async fn ready(&mut self) {
        let status = self.ok("agent.status", json!({})).await;
        if status["isInitialized"] != true {
            self.ok("agent.generate", json!({"passphrase": PASSPHRASE}))
                .await;
        } else if status["isUnlocked"] != true {
            self.ok(
                "agent.unlock",
                json!({"passphrase": PASSPHRASE, "holochain": false}),
            )
            .await;
        }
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

/// A ready tenant with one perspective of three links, opened through the gateway.
async fn tenant_through(gateway: &Gateway, platform: &Platform, tenant: &str) -> (Rpc, String) {
    let mut rpc = Rpc::open(&gateway.ws_url(&platform.token(tenant), tenant))
        .await
        .expect("the gateway lets the tenant in");
    rpc.ready().await;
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
async fn a_valid_token_reaches_its_own_tenant_and_answers_like_direct_access() {
    let mut fleet = Fleet::start("never");
    let platform = Platform::new();
    let gateway = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);

    let (mut through, uuid) = tenant_through(&gateway, &platform, "acme").await;
    let node = fleet.node_of("acme").await;
    let mut direct = Rpc::open(&fleet.node(&node).direct_ws_url("acme"))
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

    // HTTP: the platform token in the query, the executor's own credential still in
    // `Authorization`, which the executor checks.
    let health = gateway
        .http
        .get(format!(
            "http://127.0.0.1:{}/health?access_token={}",
            gateway.port,
            platform.token("acme")
        ))
        .send()
        .await
        .unwrap();
    assert_eq!(health.status().as_u16(), 200);
    assert_eq!(health.json::<Value>().await.unwrap()["status"], "ok");
    let operator = gateway
        .http
        .get(format!("http://127.0.0.1:{}/metrics", gateway.port))
        .query(&[("tenant", "acme")])
        .bearer_auth(METRICS_TOKEN)
        .header(
            "x-tenant-authorization",
            format!("Bearer {}", admin_credential("acme")),
        )
        .send()
        .await
        .unwrap();
    assert_eq!(operator.status().as_u16(), 200);
    let merged = operator.text().await.unwrap();
    assert!(merged.contains("ad4m_gateway_connections_open"), "{merged}");
    assert!(
        merged.lines().count() > gateway.metrics().await.lines().count(),
        "the tenant's own series follow the gateway's"
    );
}

#[tokio::test]
async fn a_bad_token_is_refused_and_a_token_cannot_reach_another_tenant() {
    let mut fleet = Fleet::start("never");
    let platform = Platform::new();
    let gateway = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);
    let (mut acme, uuid) = tenant_through(&gateway, &platform, "acme").await;
    let _ = fleet.node("a");

    let now = unix_secs();
    let stranger = SigningKey::from_bytes(&[9u8; 32]);
    let refused = [
        (
            "expired",
            platform.sign(
                &platform.key,
                platform.claims("acme", now - 900, now - 600, AUDIENCE),
            ),
        ),
        (
            "wrongly signed",
            platform.sign(&stranger, platform.claims("acme", now, now + 600, AUDIENCE)),
        ),
        (
            "for another audience",
            platform.sign(
                &platform.key,
                platform.claims("acme", now, now + 600, "someone-else"),
            ),
        ),
        ("garbage", "not.a.token".to_string()),
    ];
    for (what, token) in refused {
        assert_eq!(
            Rpc::open(&gateway.ws_url(&token, "acme")).await.err(),
            Some("http 401".to_string()),
            "a token that is {what}"
        );
        let status = gateway
            .http
            .get(format!(
                "http://127.0.0.1:{}/health?access_token={token}",
                gateway.port
            ))
            .send()
            .await
            .unwrap()
            .status()
            .as_u16();
        assert_eq!(status, 401, "a token that is {what}");
    }
    let none = gateway
        .http
        .get(format!("http://127.0.0.1:{}/health", gateway.port))
        .send()
        .await
        .unwrap();
    assert_eq!(none.status().as_u16(), 401, "no token");
    assert!(gateway.metric("auth_refused_total").await >= 9);

    // The same token in `Authorization: Bearer` is taken too.
    let by_header = gateway
        .http
        .get(format!("http://127.0.0.1:{}/health", gateway.port))
        .bearer_auth(platform.token("acme"))
        .send()
        .await
        .unwrap();
    assert_eq!(by_header.status().as_u16(), 200);

    // A token of `other` with the credential of `acme`: `other`'s executor refuses it.
    match Rpc::open(&gateway.ws_url(&platform.token("other"), "acme")).await {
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
            // gateway passes that close on and does not retry it as a move.
            let reply = wrong.frame(Duration::from_secs(10)).await;
            assert!(
                reply.as_ref().is_err_and(|e| e == "closed 1008")
                    || reply.as_ref().is_ok_and(|f| f.get("error").is_some()),
                "the tenant is the token's, not the credential's: {reply:?}"
            );
        }
    }
    // A token of `other` with `other`'s credential reaches `other` and only `other`.
    let mut other = Rpc::open(&gateway.ws_url(&platform.token("other"), "other"))
        .await
        .expect("other reaches its own executor");
    other.ready().await;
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
async fn a_suspended_tenant_is_woken_by_the_first_call() {
    let fleet = Fleet::start("after:2");
    let platform = Platform::new();
    let gateway = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);
    let (first, uuid) = tenant_through(&gateway, &platform, "acme").await;
    drop(first);

    // The node suspends a tenant that has no connection for two seconds.
    wait_for("the tenant to suspend", DEADLINE, || async {
        (fleet.dir.resolve("acme").await["state"] == "suspended").then_some(())
    })
    .await;

    let started = Instant::now();
    let mut woken = Rpc::open(&gateway.ws_url(&platform.token("acme"), "acme"))
        .await
        .expect("the held call is answered");
    woken.ready().await;
    println!(
        "wake through the gateway: {} ms",
        started.elapsed().as_millis()
    );
    assert_eq!(woken.links(&uuid).await.len(), 3, "the state came back");
    assert!(gateway.metric("holds_total{reason=\"waking\"}").await >= 1);
}

#[tokio::test]
async fn a_call_held_past_its_deadline_ends_overloaded() {
    let fleet = Fleet::start("never");
    let platform = Platform::new();
    let patient = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);
    let (_acme, _) = tenant_through(&patient, &platform, "acme").await;
    let node = fleet.node_of("acme").await;
    let other = if node == "a" { "b" } else { "a" };
    // BeginMove: the tenant is moving until a FinishMove that never comes.
    let moving = fleet
        .dir
        .gateway(json!({"type": "beginMove", "tenant": "acme", "to": other}))
        .await;
    assert_eq!(moving["type"], "placed", "{moving}");

    let impatient = Gateway::start(&fleet.dir, &platform, 1500);
    let token = platform.token("acme");
    let started = Instant::now();
    let response = impatient
        .http
        .get(format!(
            "http://127.0.0.1:{}/health?access_token={token}",
            impatient.port
        ))
        .send()
        .await
        .unwrap();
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
        Rpc::open(&impatient.ws_url(&token, "acme")).await.err(),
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

#[tokio::test]
async fn a_failover_keeps_the_client_socket_and_replays_its_subscriptions() {
    let mut fleet = Fleet::start("never");
    let platform = Platform::new();
    let gateway = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);
    let (mut rpc, uuid) = tenant_through(&gateway, &platform, "acme").await;
    rpc.ok("events.watch", json!({"link-added": [uuid]})).await;
    rpc.ok(
        "perspective.subscribe",
        json!({"uuid": uuid, "subscriptionId": "live-1", "sparql": LIVE_QUERY}),
    )
    .await;
    let first_node = fleet.node_of("acme").await;

    stop_its_node(&mut fleet, "acme").await;

    // The next call waits for the new node: the gateway replays the watch and the live query
    // first. The call after a move answers on the new node, on the same socket.
    let status = rpc.ok("agent.status", json!({})).await;
    assert_ne!(fleet.node_of("acme").await, first_node);
    assert!(status["isInitialized"] == true, "{status}");
    rpc.ready().await;
    assert_eq!(rpc.links(&uuid).await.len(), 3, "the snapshot came with it");
    assert!(
        rpc.event(Duration::from_secs(5), |f| {
            f["type"] == "query-subscription-update" && f["lagged"] == true
        })
        .await
        .is_some(),
        "the client is told to resync its live queries"
    );

    rpc.add_link(&uuid, 99).await;
    let added = rpc
        .event(Duration::from_secs(30), is_event("link-added"))
        .await;
    assert!(
        added.is_some(),
        "the replayed watch delivers events of the new node"
    );
    let update = rpc
        .event(Duration::from_secs(30), |f| {
            f["type"] == "query-subscription-update" && f["lagged"] != true
        })
        .await;
    assert!(
        update.is_some_and(|u| u["subscriptionId"] == "live-1"),
        "the replayed live query delivers updates"
    );
    assert!(gateway.metric("resubscribes_total").await >= 1);
    assert_eq!(gateway.metric("connections_open").await, 1);
}

#[tokio::test]
async fn after_a_gateway_restart_the_client_reconnects_and_its_subscription_works() {
    let fleet = Fleet::start("never");
    let platform = Platform::new();
    let mut gateway = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);
    let (mut rpc, uuid) = tenant_through(&gateway, &platform, "acme").await;
    rpc.ok("events.watch", json!({"link-added": [uuid]})).await;
    gateway.kill();
    assert!(
        rpc.frame(Duration::from_secs(10)).await.is_err(),
        "the client sees its socket end"
    );

    let gateway = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);
    let mut again = Rpc::open(&gateway.ws_url(&platform.token("acme"), "acme"))
        .await
        .expect("the client reconnects");
    again.ready().await;
    again
        .ok("events.watch", json!({"link-added": [uuid]}))
        .await;
    again
        .ok(
            "perspective.subscribe",
            json!({"uuid": uuid, "subscriptionId": "live-2", "sparql": LIVE_QUERY}),
        )
        .await;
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
    let mut fleet = Fleet::start("never");
    let platform = Platform::new();
    let gateway = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);
    let (mut through, uuid) = tenant_through(&gateway, &platform, "acme").await;
    let node = fleet.node_of("acme").await;
    let mut direct = Rpc::open(&fleet.node(&node).direct_ws_url("acme"))
        .await
        .unwrap();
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
    let fleet = Fleet::start("never");
    let platform = Platform::new();
    let gateway = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);
    let (mut first, _) = tenant_through(&gateway, &platform, "acme").await;
    first.ok("agent.status", json!({})).await;
    let base = gateway.rss_kb();
    let wanted = env_count("GATEWAY_CONNECTIONS", 1000);
    let url = gateway.ws_url(&platform.token("acme"), "acme");
    let mut open: Vec<Rpc> = Vec::new();
    let mut refused = 0;
    while open.len() + refused < wanted {
        let batch = (wanted - open.len() - refused).min(50);
        let results = futures::future::join_all((0..batch).map(|_| Rpc::open(&url))).await;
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

#[tokio::test]
#[ignore = "a measurement: run by name"]
async fn resubscribe_time() {
    let mut fleet = Fleet::start("never");
    let platform = Platform::new();
    let gateway = Gateway::start(&fleet.dir, &platform, LONG_HOLD_MS);
    let (mut rpc, uuid) = tenant_through(&gateway, &platform, "acme").await;
    rpc.ok("events.watch", json!({"link-added": [uuid]})).await;
    rpc.ok(
        "perspective.subscribe",
        json!({"uuid": uuid, "subscriptionId": "live-1", "sparql": LIVE_QUERY}),
    )
    .await;

    let stopped = Instant::now();
    stop_its_node(&mut fleet, "acme").await;
    let stop_took = stopped.elapsed();
    rpc.ok("agent.status", json!({})).await;
    let back = stopped.elapsed();
    rpc.ready().await;
    rpc.add_link(&uuid, 42).await;
    rpc.event(Duration::from_secs(30), is_event("link-added"))
        .await
        .expect("an event from the new node");
    println!(
        "node stop returned after {} ms; the socket answered {} ms after the stop began; first event from the new node {} ms",
        stop_took.as_millis(),
        back.as_millis(),
        stopped.elapsed().as_millis()
    );
    println!(
        "gateway: resubscribe_ms_last={} (from the loss of the upstream to the replay's last reply), retries={}",
        gateway.metric("resubscribe_ms_last").await,
        gateway.metric("retries_total").await
    );
}
