//! The tenant directory (`ad4m-executor directory`) with real processes over real sockets: the
//! hosting backend, the directory, two node agents that heartbeat to it, and one executor child
//! per tenant. The tests send the gateway's requests (`POST /directory`) and the node agent's
//! control requests (`POST /node`) as a gateway and a mover would.
//!
//! The long measurements are `#[ignore]` and run by name; each prints its numbers with
//! `--nocapture`: `failover_timing` (`DIRECTORY_TIMING_RUNS`, default 8) and `churn`
//! (`DIRECTORY_CHURN_SECS`, default 600).
#![cfg(unix)]

use serde_json::{json, Value};
use std::future::Future;
use std::io::{BufRead, BufReader};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

const EXECUTOR_TOKEN_KEY: &str = "throwaway-backend-token";
const NODE_SECRET: &str = "throwaway-node-secret";
const CONTROL_TOKEN: &str = "throwaway-control-token";
const NODE_TOKEN: &str = "throwaway-directory-node-token";
const GATEWAY_TOKEN: &str = "throwaway-directory-gateway-token";
const EXECUTOR: &str = env!("CARGO_BIN_EXE_ad4m-executor");
const POLL: Duration = Duration::from_millis(100);
const DEADLINE: Duration = Duration::from_secs(120);

fn unix_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .unwrap()
        .as_millis() as u64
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

/// `ad4m-executor directory`. The failovers it prints on stdout are collected in `events`.
struct Dir {
    child: Child,
    port: u16,
    events: Arc<Mutex<Vec<Value>>>,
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
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("start the directory");
        let events = Arc::new(Mutex::new(Vec::new()));
        let stdout = child.stdout.take().unwrap();
        let sink = events.clone();
        std::thread::spawn(move || {
            for line in BufReader::new(stdout).lines().map_while(Result::ok) {
                if let Some(json) = line.strip_prefix("failover ") {
                    if let Ok(v) = serde_json::from_str::<Value>(json) {
                        sink.lock().unwrap().push(v);
                    }
                }
            }
        });
        let port = wait_for_file(&ports, "the directory", &mut child)["directory"]
            .as_u64()
            .unwrap() as u16;
        Dir {
            child,
            port,
            events,
            http: reqwest::Client::new(),
            _work: work,
        }
    }

    fn url(&self) -> String {
        format!("http://127.0.0.1:{}", self.port)
    }

    /// One request with `token`: the HTTP status and the JSON body.
    async fn send(&self, token: &str, request: Value) -> (u16, Value) {
        let response = self
            .http
            .post(format!("{}/directory", self.url()))
            .bearer_auth(token)
            .json(&request)
            .send()
            .await
            .expect("the directory answers");
        let status = response.status().as_u16();
        (status, response.json().await.unwrap_or(Value::Null))
    }

    /// A gateway request; the reply body.
    async fn gateway(&self, request: Value) -> Value {
        let (status, body) = self.send(GATEWAY_TOKEN, request).await;
        assert_eq!(status, 200, "{body}");
        body
    }

    async fn resolve(&self, tenant: &str) -> Value {
        let body = self
            .gateway(json!({"type": "resolve", "tenant": tenant}))
            .await;
        assert_eq!(body["type"], "placement", "{body}");
        body["value"].clone()
    }

    /// Registers the tenant and has a node run it: `Ok(view)` when the node runs it, else the
    /// refusal text.
    async fn register(&self, tenant: &str, memory_mb: u32) -> Result<Value, String> {
        let body = self
            .gateway(json!({"type": "register", "tenant": tenant, "need": {"memoryMb": memory_mb}}))
            .await;
        Self::placed(body)
    }

    /// Activates a tenant the directory knows: `Ok(view)` when the node runs it, else the
    /// refusal text (`notFound` for an unknown tenant).
    async fn activate(&self, tenant: &str) -> Result<Value, String> {
        let body = self
            .gateway(json!({"type": "activate", "tenant": tenant}))
            .await;
        Self::placed(body)
    }

    fn placed(body: Value) -> Result<Value, String> {
        match body["type"].as_str() {
            Some("placed") => Ok(body["value"].clone()),
            Some("notFound") => Err("notFound".to_string()),
            _ => Err(body["value"].as_str().unwrap_or("?").to_string()),
        }
    }

    /// As [`Dir::register`], again while no node has heartbeat yet.
    async fn activate_when_nodes_are_known(&self, tenant: &str, memory_mb: u32) -> Value {
        wait_for("a node to take the tenant", DEADLINE, || async {
            match self.register(tenant, memory_mb).await {
                Ok(view) => Some(view),
                Err(e) if e.starts_with("no node") => None,
                Err(e) => panic!("activate {tenant}: {e}"),
            }
        })
        .await
    }

    /// The failover event of `tenant` at `epoch` or later.
    async fn failover_of(&self, tenant: &str, epoch: u64) -> Value {
        wait_for("a failover event", DEADLINE, || async {
            self.events
                .lock()
                .unwrap()
                .iter()
                .find(|e| e["tenant"] == tenant && e["epoch"].as_u64().unwrap() >= epoch)
                .cloned()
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

/// `ad4m-executor node` joined to a directory. `data_root` outlives a restart of the node.
struct Node {
    child: Child,
    control: u16,
    proxy: u16,
    data_root: PathBuf,
    http: reqwest::Client,
    _ports: tempfile::TempDir,
}

impl Node {
    fn start(backend: &Backend, dir: &Dir, id: &str, data_root: &Path, renew_ms: u64) -> Node {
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
            .args(["--directory-renew-ms", &renew_ms.to_string()])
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
            // The proxy closes a connection after one request: no pooled connection.
            http: reqwest::Client::builder()
                .pool_max_idle_per_host(0)
                .build()
                .unwrap(),
            _ports: ports_dir,
        }
    }

    async fn call(&self, request: Value) -> (u16, Value) {
        let response = self
            .http
            .post(format!("http://127.0.0.1:{}/node", self.control))
            .bearer_auth(CONTROL_TOKEN)
            .json(&request)
            .send()
            .await
            .expect("the control socket answers");
        let status = response.status().as_u16();
        (status, response.json().await.unwrap_or(Value::Null))
    }

    async fn status(&self) -> Value {
        let (status, body) = self.call(json!({"type": "status"})).await;
        assert_eq!(status, 200, "{body}");
        body
    }

    /// The phase of `tenant` on this node (`None`: the node does not list it).
    async fn phase(&self, tenant: &str) -> Option<String> {
        self.status().await["tenants"]
            .as_array()
            .unwrap()
            .iter()
            .find(|t| t["tenant"] == tenant)
            .and_then(|t| t["phase"].as_str().map(str::to_string))
    }

    /// The HTTP status of a GET on the tenant's path of the proxy.
    async fn proxy_status(&self, tenant: &str) -> u16 {
        // A tenant that is served relays its executor's bytes, which a plain GET may not
        // parse as HTTP (0). A refusal is the proxy's own answer.
        match self
            .http
            .get(format!("http://127.0.0.1:{}/t/{tenant}/", self.proxy))
            .send()
            .await
        {
            Ok(response) => response.status().as_u16(),
            Err(e) => {
                eprintln!("proxy GET {tenant}: {e:?}");
                0
            }
        }
    }

    fn tenant_dir(&self, tenant: &str) -> PathBuf {
        self.data_root.join(tenant)
    }

    /// An unplanned death: no snapshot, no `NodeLeaving`.
    fn kill9(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }

    /// A planned stop: the node stops its tenants and leaves the directory.
    fn stop(&mut self) {
        signal(&self.child, "-TERM");
        let end = Instant::now() + Duration::from_secs(60);
        while Instant::now() < end {
            if matches!(self.child.try_wait(), Ok(Some(_))) {
                return;
            }
            std::thread::sleep(POLL);
        }
        self.kill9();
    }
}

impl Drop for Node {
    fn drop(&mut self) {
        if matches!(self.child.try_wait(), Ok(Some(_))) {
            return;
        }
        // A paused node has to run to stop.
        signal(&self.child, "-CONT");
        self.stop();
    }
}

/// How many processes run an executor on `path` (found by `--app-data-path` in the command
/// line, over all of `/proc`).
fn executors_on(path: &Path) -> usize {
    let want = path.to_str().unwrap().as_bytes().to_vec();
    let Ok(procs) = std::fs::read_dir("/proc") else {
        return 0;
    };
    procs
        .filter_map(Result::ok)
        .filter(|e| {
            e.file_name()
                .to_string_lossy()
                .bytes()
                .all(|b| b.is_ascii_digit())
        })
        .filter_map(|e| std::fs::read(e.path().join("cmdline")).ok())
        .filter(|cmd| {
            let args: Vec<&[u8]> = cmd.split(|b| *b == 0).collect();
            args.windows(2)
                .any(|w| w[0] == b"--app-data-path" && w[1] == want.as_slice())
        })
        .count()
}

/// Two nodes (`a`, `b`) joined to a directory with a 3 s lease and a 500 ms renewal.
struct Fleet {
    backend: Backend,
    dir: Dir,
    roots: [tempfile::TempDir; 2],
    nodes: [Option<Node>; 2],
}

const FAST_LEASE_MS: u64 = 3000;
const FAST_RENEW_MS: u64 = 500;

impl Fleet {
    fn start(lease_ms: u64, renew_ms: u64) -> Fleet {
        let backend = Backend::start();
        let dir = Dir::start(lease_ms);
        let roots = [tempfile::tempdir().unwrap(), tempfile::tempdir().unwrap()];
        let nodes = [
            Some(Node::start(
                &backend,
                &dir,
                "a",
                &roots[0].path().join("tenants"),
                renew_ms,
            )),
            Some(Node::start(
                &backend,
                &dir,
                "b",
                &roots[1].path().join("tenants"),
                renew_ms,
            )),
        ];
        Fleet {
            backend,
            dir,
            roots,
            nodes,
        }
    }

    fn index(id: &str) -> usize {
        if id == "a" {
            0
        } else {
            1
        }
    }

    fn node(&self, id: &str) -> &Node {
        self.nodes[Self::index(id)].as_ref().expect("the node runs")
    }

    fn node_mut(&mut self, id: &str) -> &mut Node {
        self.nodes[Self::index(id)].as_mut().expect("the node runs")
    }

    fn other(id: &str) -> &'static str {
        if id == "a" {
            "b"
        } else {
            "a"
        }
    }

    /// Starts the node again with the data root it had.
    fn restart(&mut self, id: &str, renew_ms: u64) {
        let i = Self::index(id);
        self.nodes[i] = None;
        let root = self.roots[i].path().join("tenants");
        self.nodes[i] = Some(Node::start(&self.backend, &self.dir, id, &root, renew_ms));
    }
}

fn percentile(sorted: &[f64], p: f64) -> f64 {
    let rank = ((sorted.len() as f64 - 1.0) * p).round() as usize;
    sorted[rank]
}

fn summarise(name: &str, mut values: Vec<f64>) {
    values.sort_by(|a, b| a.partial_cmp(b).unwrap());
    println!(
        "{name}: n={} p50={:.0} ms p95={:.0} ms min={:.0} max={:.0}",
        values.len(),
        percentile(&values, 0.5),
        percentile(&values, 0.95),
        values[0],
        values[values.len() - 1]
    );
}

#[tokio::test]
async fn two_claims_on_one_tenant_have_one_winner() {
    let fleet = Fleet::start(FAST_LEASE_MS, FAST_RENEW_MS);
    // Two gateways activate the same tenant at once: one placement.
    fleet.dir.activate_when_nodes_are_known("warm", 128).await;
    let (first, second) = tokio::join!(
        fleet.dir.register("acme", 128),
        fleet.dir.register("acme", 128)
    );
    let (first, second) = (first.expect("first claim"), second.expect("second claim"));
    assert_eq!(
        first["node"], second["node"],
        "one winner: {first} {second}"
    );
    assert_eq!(first["epoch"], second["epoch"], "{first} {second}");
    let winner = first["node"].as_str().unwrap().to_string();
    let loser = Fleet::other(&winner);
    let epoch = first["epoch"].as_u64().unwrap();

    // Repeats are safe without request keys: the per-tenant lock and the epoch make a further
    // activate or register find the tenant running where it is, at the same epoch.
    for repeat in [
        fleet.dir.activate("acme").await,
        fleet.dir.register("acme", 128).await,
    ] {
        let repeat = repeat.expect("a repeat finds the tenant running");
        assert_eq!(repeat["node"], first["node"], "{repeat}");
        assert_eq!(repeat["epoch"], first["epoch"], "{repeat}");
    }

    // A node that starts the tenant on its own is dropped at its next heartbeat.
    let (status, body) = fleet
        .node(loser)
        .call(json!({"type": "ensure", "tenant": "acme", "epoch": epoch}))
        .await;
    assert_eq!(
        status, 200,
        "a rogue ensure is taken before the next heartbeat: {body}"
    );
    wait_for("the rogue claim to be dropped", DEADLINE, || async {
        match fleet.node(loser).phase("acme").await.as_deref() {
            None | Some("drained") => Some(()),
            _ => None,
        }
    })
    .await;
    assert_eq!(
        executors_on(&fleet.node(loser).tenant_dir("acme")),
        0,
        "the loser runs no executor for it"
    );
    assert_eq!(
        fleet.node(&winner).phase("acme").await.as_deref(),
        Some("running")
    );
    let view = fleet.dir.resolve("acme").await;
    assert_eq!(view["node"], winner.as_str());
    assert_eq!(view["state"], "running");
    assert_eq!(view["epoch"], epoch, "the epoch did not move");
}

#[tokio::test]
async fn a_node_that_stops_renewing_loses_its_tenants_to_the_other_node() {
    let mut fleet = Fleet::start(FAST_LEASE_MS, FAST_RENEW_MS);
    let first = fleet.dir.activate_when_nodes_are_known("acme", 128).await;
    let from = first["node"].as_str().unwrap().to_string();
    let to = Fleet::other(&from);
    // The other node has to be known, or the tenant has nowhere to go.
    wait_for("both nodes to hold a lease", DEADLINE, || async {
        fleet.dir.register("probe", 128).await.ok().map(|_| ())
    })
    .await;

    let killed_at = unix_ms();
    fleet.node_mut(&from).kill9();
    let event = fleet
        .dir
        .failover_of("acme", first["epoch"].as_u64().unwrap() + 1)
        .await;
    assert_eq!(event["from"], from.as_str());
    assert_eq!(event["to"], to);
    assert!(
        event["detected"].as_u64().unwrap() >= killed_at + FAST_LEASE_MS / 2,
        "the tenant moved only after the lease: {event}"
    );
    let view = fleet.dir.resolve("acme").await;
    assert_eq!(view["node"], to);
    assert_eq!(view["state"], "running");
    assert!(view["epoch"].as_u64().unwrap() > first["epoch"].as_u64().unwrap());
    assert_eq!(
        fleet.node(to).phase("acme").await.as_deref(),
        Some("running")
    );
    assert_eq!(executors_on(&fleet.node(to).tenant_dir("acme")), 1);
}

#[tokio::test]
async fn an_old_epoch_is_refused_by_the_node_and_by_the_directory() {
    let fleet = Fleet::start(FAST_LEASE_MS, FAST_RENEW_MS);
    let view = fleet.dir.activate_when_nodes_are_known("acme", 128).await;
    let node = view["node"].as_str().unwrap().to_string();
    let epoch = view["epoch"].as_u64().unwrap();
    assert!(epoch >= 1);

    // The node holds the epoch the directory gave: an older one is stale.
    let (status, body) = fleet
        .node(&node)
        .call(json!({"type": "ensure", "tenant": "acme", "epoch": epoch - 1}))
        .await;
    assert_eq!(
        (status, body["kind"].as_str()),
        (409, Some("staleEpoch")),
        "{body}"
    );

    // The directory refuses a FinishMove with the epoch from before BeginMove.
    wait_for("both nodes to hold a lease", DEADLINE, || async {
        let b = fleet
            .dir
            .gateway(json!({"type": "beginMove", "tenant": "acme", "to": Fleet::other(&node)}))
            .await;
        (b["type"] == "placed").then_some(b)
    })
    .await;
    let moving = fleet.dir.resolve("acme").await;
    assert_eq!(moving["state"], "moving");
    assert_eq!(
        moving["node"],
        node.as_str(),
        "a move in flight resolves to the source"
    );
    let new_epoch = moving["epoch"].as_u64().unwrap();
    assert_eq!(new_epoch, epoch + 1);
    let stale = fleet
        .dir
        .gateway(json!({"type": "finishMove", "tenant": "acme", "epoch": epoch, "dataVersion": 1}))
        .await;
    assert_eq!(stale["type"], "refused", "{stale}");
    let done = fleet
        .dir
        .gateway(
            json!({"type": "finishMove", "tenant": "acme", "epoch": new_epoch, "dataVersion": 1}),
        )
        .await;
    assert_eq!(done["type"], "placement", "{done}");
    assert_eq!(done["value"]["node"], Fleet::other(&node));
    assert_eq!(done["value"]["dataVersion"], 1);
    assert_eq!(done["value"]["state"], "running");
}

#[tokio::test]
async fn callers_are_told_apart_by_their_token() {
    let dir = Dir::start(FAST_LEASE_MS);
    let resolve = json!({"type": "resolve", "tenant": "acme"});
    let leaving = json!({"type": "nodeLeaving", "node": "a"});
    assert_eq!(dir.send("wrong", resolve.clone()).await.0, 401);
    assert_eq!(
        dir.send(NODE_TOKEN, resolve.clone()).await.0,
        403,
        "a node does not place"
    );
    assert_eq!(
        dir.send(GATEWAY_TOKEN, leaving.clone()).await.0,
        403,
        "a gateway is no node"
    );
    assert_eq!(dir.send(GATEWAY_TOKEN, resolve).await.0, 200);
    assert_eq!(dir.send(NODE_TOKEN, leaving).await.0, 200);
}

#[tokio::test]
async fn a_paused_node_that_resumes_stops_serving_the_tenant_the_directory_moved() {
    let fleet = Fleet::start(FAST_LEASE_MS, FAST_RENEW_MS);
    let first = fleet.dir.activate_when_nodes_are_known("acme", 128).await;
    let old = first["node"].as_str().unwrap().to_string();
    let new = Fleet::other(&old);
    wait_for("both nodes to hold a lease", DEADLINE, || async {
        fleet.dir.register("probe", 128).await.ok().map(|_| ())
    })
    .await;
    assert_ne!(
        fleet.node(&old).proxy_status("acme").await,
        421,
        "it serves before the pause"
    );

    signal(&fleet.node(&old).child, "-STOP");
    let moved = wait_for("the directory to move the tenant", DEADLINE, || async {
        let v = fleet.dir.resolve("acme").await;
        (v["node"] == new.to_string() && v["state"] == "running").then_some(v)
    })
    .await;
    assert!(moved["epoch"].as_u64().unwrap() > first["epoch"].as_u64().unwrap());
    signal(&fleet.node(&old).child, "-CONT");

    // The lease is over for the resumed node: its proxy refuses the tenant at once, and its
    // executor goes.
    assert_eq!(fleet.node(&old).proxy_status("acme").await, 421, "fenced");
    wait_for("the old executor to stop", DEADLINE, || async {
        (executors_on(&fleet.node(&old).tenant_dir("acme")) == 0).then_some(())
    })
    .await;
    assert_ne!(
        fleet.node(new).proxy_status("acme").await,
        421,
        "the new node serves"
    );
    assert_eq!(
        fleet.node(new).phase("acme").await.as_deref(),
        Some("running")
    );
}

/// Kills the node a tenant runs on, waits for the tenant on the other node, starts the killed
/// node again. Prints the split of the decision time over `DIRECTORY_TIMING_RUNS` runs with the
/// spike's lease (10 s, renewed every 3 s).
#[tokio::test]
#[ignore = "a measurement: run by name"]
async fn failover_timing() {
    let runs: usize = std::env::var("DIRECTORY_TIMING_RUNS")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(8);
    let mut fleet = Fleet::start(10_000, 3_000);
    let (mut total, mut waiting, mut placing, mut ensuring) = (vec![], vec![], vec![], vec![]);
    for i in 0..runs {
        let tenant = format!("t-{i}");
        let view = fleet.dir.activate_when_nodes_are_known(&tenant, 128).await;
        let from = view["node"].as_str().unwrap().to_string();
        // Wait for the other node's lease, or the failover has no target.
        wait_for("the other node to hold a lease", DEADLINE, || async {
            fleet
                .dir
                .register(&format!("probe-{i}"), 128)
                .await
                .ok()
                .map(|_| ())
        })
        .await;
        let killed_at = unix_ms();
        fleet.node_mut(&from).kill9();
        let event = fleet
            .dir
            .failover_of(&tenant, view["epoch"].as_u64().unwrap() + 1)
            .await;
        let field = |n: &str| event[n].as_u64().unwrap() as f64;
        total.push(field("ready") - killed_at as f64);
        waiting.push(field("detected") - killed_at as f64);
        placing.push(field("placed") - field("detected"));
        ensuring.push(field("ready") - field("placed"));
        println!("run {i}: {event}");
        fleet.restart(&from, 3_000);
    }
    summarise("kill to ready (decision time)", total);
    summarise("kill to lease expiry seen", waiting);
    summarise("placement", placing);
    summarise("node ensure", ensuring);
}

/// Nodes die and return, tenants activate, for `DIRECTORY_CHURN_SECS`. Every 200 ms the test
/// counts the executors per tenant in the process list, and every second asks both nodes for
/// their `Status`; a tenant with two running executors fails the test.
#[tokio::test]
#[ignore = "a measurement: run by name"]
async fn churn() {
    let secs: u64 = std::env::var("DIRECTORY_CHURN_SECS")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(600);
    let tenants: Vec<String> = (0..6).map(|i| format!("t-{i}")).collect();
    let mut fleet = Fleet::start(FAST_LEASE_MS, FAST_RENEW_MS);
    for t in &tenants {
        fleet.dir.activate_when_nodes_are_known(t, 128).await;
    }
    let end = Instant::now() + Duration::from_secs(secs);
    let (mut samples, mut status_samples, mut worst) = (0u64, 0u64, 0usize);
    let (mut restarts, mut activations, mut placed_while_churning) = (0u32, 0u32, 0u32);
    let mut next_chaos = Instant::now() + Duration::from_secs(10);
    let mut next_status = Instant::now();
    let mut victim = 0usize;
    while Instant::now() < end {
        for t in &tenants {
            let count: usize = fleet
                .nodes
                .iter()
                .flatten()
                .map(|n| executors_on(&n.tenant_dir(t)))
                .sum();
            // Both roots are looked at even for a stopped node: its folder stays.
            let stopped: usize = (0..2)
                .filter(|i| fleet.nodes[*i].is_none())
                .map(|i| executors_on(&fleet.roots[i].path().join("tenants").join(t)))
                .sum();
            worst = worst.max(count + stopped);
            assert!(
                count + stopped <= 1,
                "{t} has {} executors",
                count + stopped
            );
        }
        samples += 1;
        if Instant::now() >= next_status {
            next_status = Instant::now() + Duration::from_secs(1);
            let mut running: std::collections::HashMap<String, u32> = Default::default();
            for n in fleet.nodes.iter().flatten() {
                for row in n.status().await["tenants"].as_array().unwrap() {
                    if row["phase"] == "running" {
                        *running
                            .entry(row["tenant"].as_str().unwrap().into())
                            .or_default() += 1;
                    }
                }
            }
            status_samples += 1;
            for (t, n) in &running {
                assert!(*n <= 1, "{t} runs on {n} nodes by their Status");
            }
        }
        if Instant::now() >= next_chaos {
            next_chaos = Instant::now() + Duration::from_secs(20);
            let id = if victim % 2 == 0 { "a" } else { "b" };
            victim += 1;
            // Alternate unplanned deaths and planned stops.
            if restarts % 2 == 0 {
                fleet.node_mut(id).kill9();
            } else {
                fleet.node_mut(id).stop();
            }
            restarts += 1;
            // The node comes back after the lease ran out, as a restart would take it.
            let back = Instant::now() + Duration::from_secs(4);
            while Instant::now() < back {
                for t in &tenants {
                    if fleet.dir.register(t, 128).await.is_ok() {
                        placed_while_churning += 1;
                    }
                    activations += 1;
                }
                tokio::time::sleep(Duration::from_millis(200)).await;
            }
            fleet.restart(id, FAST_RENEW_MS);
        }
        tokio::time::sleep(Duration::from_millis(200)).await;
    }
    // Everything settles on running tenants.
    for t in &tenants {
        let v = fleet.dir.activate_when_nodes_are_known(t, 128).await;
        assert_eq!(v["state"], "running", "{v}");
    }
    println!(
        "churn {secs} s: {samples} process samples, {status_samples} status samples, \
         worst executors per tenant {worst}, node restarts {restarts}, activate calls \
         {activations} ({placed_while_churning} placed while a node was down)"
    );
}

#[tokio::test]
async fn an_unknown_instance_is_not_found_and_nothing_places_it() {
    let fleet = Fleet::start(FAST_LEASE_MS, FAST_RENEW_MS);
    // Wait until nodes are known, so a refusal is not "no node".
    fleet.dir.activate_when_nodes_are_known("warm", 128).await;

    let resolve = fleet
        .dir
        .gateway(json!({"type": "resolve", "tenant": "ghost"}))
        .await;
    assert_eq!(resolve["type"], "notFound", "{resolve}");
    assert_eq!(
        fleet.dir.activate("ghost").await,
        Err("notFound".to_string())
    );
    // The activate placed nothing: the tenant is still unknown and no node runs it.
    let again = fleet
        .dir
        .gateway(json!({"type": "resolve", "tenant": "ghost"}))
        .await;
    assert_eq!(again["type"], "notFound", "{again}");
    for node in ["a", "b"] {
        assert_eq!(fleet.node(node).phase("ghost").await, None, "{node}");
    }
}
