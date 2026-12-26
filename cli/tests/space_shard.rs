//! Space shards: the perspective, not the instance, is what a hosted fleet places, routes to and
//! moves. Real processes over real sockets: the hosting backend, the directory, two node agents
//! with one executor per instance, and the gateway in shard mode (in this process) in front. A
//! member (one client socket to the gateway, with the operator credential of each instance
//! standing in for a key login per node) uses perspectives that live on different instances as
//! if they lived on one.
//!
//! `a_shard_moves_under_load_and_the_client_notices_nothing` is the slice: P1 on the home
//! instance, P2 on a second one; the client lists both, writes to both and subscribes to both;
//! P1 moves under a write loop. No acknowledged write is lost or doubled, the subscription
//! continues without a gap, and P2 never pauses. Its numbers (move time, the hold the client
//! sees, the cost of the per-call router against the per-instance proxy) are printed with
//! `--nocapture`.
//!
//! `shards_move_at_random_under_load` is the stress run (`#[ignore]`: 3 instances, 20
//! perspectives, `STRESS_SECS`, `STRESS_MOVERS`; `STRESS_BIG` of them hold `STRESS_BIG_LINKS`
//! links each). `STRESS_NODE_KILLS` SIGKILLs the node agent process n times (it comes back after
//! `STRESS_NODE_DOWN_MS`, on the same folder and ports; `STRESS_SNAPSHOT_SECS` sets the live
//! snapshot interval a failover restores from). The run also fails when an instance has more or
//! fewer than one executor process.
//! `a_large_shard_moves_under_load` (`LARGE_LINKS`, `LARGE_MOVES`) moves one large perspective
//! several times and prints the hold, catch-ups and delta of each move.
#![cfg(unix)]

use futures::{SinkExt, StreamExt};
use rust_executor::directory::client::DirectoryClient;
use rust_executor::gateway::shard::ShardConfig;
use rust_executor::gateway::{GatewayConfig, GatewayServer};
use rust_executor::shard::mover::Mover;
use serde_json::{json, Value};
use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::future::Future;
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::sync::atomic::{AtomicBool, AtomicU16, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};
use tokio::sync::oneshot;
use tokio_tungstenite::tungstenite::client::IntoClientRequest;
use tokio_tungstenite::tungstenite::Message;

const EXECUTOR_TOKEN_KEY: &str = "throwaway-backend-token";
const NODE_SECRET: &str = "throwaway-node-secret";
const CONTROL_TOKEN: &str = "throwaway-control-token";
const NODE_TOKEN: &str = "throwaway-directory-node-token";
const GATEWAY_TOKEN: &str = "throwaway-directory-gateway-token";
const BASE_DOMAIN: &str = "gw.test";
const EXECUTOR: &str = env!("CARGO_BIN_EXE_ad4m-executor");
const POLL: Duration = Duration::from_millis(100);
const DEADLINE: Duration = Duration::from_secs(40);
const HOLD: Duration = Duration::from_secs(60);
/// The pause between two writes of a writer: its load.
const PACE: Duration = Duration::from_millis(5);
const QUERY: &str = "SELECT ?s ?o WHERE { ?s <test://knows> ?o . }";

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

fn kill_pid(pid: u32) {
    let _ = Command::new("kill")
        .args(["-KILL", &pid.to_string()])
        .status();
}

fn env_count(name: &str, default: usize) -> usize {
    std::env::var(name)
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(default)
}

/// The peak resident memory (KiB) of one process while it is sampled, every 20 ms.
struct PeakRss {
    peak: Arc<AtomicU64>,
    stop: Arc<AtomicBool>,
    task: tokio::task::JoinHandle<()>,
}

impl PeakRss {
    fn start(pid: u32) -> PeakRss {
        let peak = Arc::new(AtomicU64::new(0));
        let stop = Arc::new(AtomicBool::new(false));
        let task = tokio::spawn({
            let (peak, stop) = (peak.clone(), stop.clone());
            async move {
                while !stop.load(Ordering::Relaxed) {
                    if let Ok(status) = std::fs::read_to_string(format!("/proc/{pid}/status")) {
                        let kib = status
                            .lines()
                            .find_map(|l| l.strip_prefix("VmRSS:"))
                            .and_then(|v| v.split_whitespace().next())
                            .and_then(|v| v.parse::<u64>().ok())
                            .unwrap_or(0);
                        peak.fetch_max(kib, Ordering::Relaxed);
                    }
                    tokio::time::sleep(Duration::from_millis(20)).await;
                }
            }
        });
        PeakRss { peak, stop, task }
    }

    async fn finish(self) -> u64 {
        self.stop.store(true, Ordering::Relaxed);
        let _ = self.task.await;
        self.peak.load(Ordering::Relaxed)
    }
}

fn percentile(sorted: &[f64], p: f64) -> f64 {
    if sorted.is_empty() {
        return 0.0;
    }
    sorted[((sorted.len() as f64 - 1.0) * p).round() as usize]
}

fn admin_credential(tenant: &str) -> String {
    rust_executor::node::supervisor::tenant_admin_credential(NODE_SECRET, tenant)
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

struct Dir {
    child: Mutex<Child>,
    port: u16,
    http: reqwest::Client,
    /// The lines the directory printed, when it was started with a balancer.
    lines: Arc<Mutex<Vec<String>>>,
    extra: Vec<String>,
    work: tempfile::TempDir,
}

impl Dir {
    /// A directory with `extra` arguments (the balancer's). Its output is kept in `lines`.
    fn start_with(extra: &[&str]) -> Dir {
        let work = tempfile::tempdir().unwrap();
        let lines: Arc<Mutex<Vec<String>>> = Default::default();
        let extra: Vec<String> = extra.iter().map(|a| a.to_string()).collect();
        let (child, port) = Dir::spawn(work.path(), "127.0.0.1:0", &extra, &lines);
        Dir {
            child: Mutex::new(child),
            port,
            http: reqwest::Client::new(),
            lines,
            extra,
            work,
        }
    }

    /// Starts the directory process on `listen` over the database in `work`.
    fn spawn(
        work: &Path,
        listen: &str,
        extra: &[String],
        lines: &Arc<Mutex<Vec<String>>>,
    ) -> (Child, u16) {
        let ports = work.join("ports.json");
        let _ = std::fs::remove_file(&ports);
        let mut child = Command::new(EXECUTOR)
            .arg("directory")
            .arg("--db-path")
            .arg(work.join("directory.sqlite"))
            .args(["--lease-ms", "3000"])
            .args(["--listen", listen])
            .arg("--ports-file")
            .arg(&ports)
            .args(extra)
            .env("AD4M_DIRECTORY_NODE_TOKEN", NODE_TOKEN)
            .env("AD4M_DIRECTORY_GATEWAY_TOKEN", GATEWAY_TOKEN)
            .env("AD4M_NODE_CONTROL_TOKEN", CONTROL_TOKEN)
            .env("AD4M_NODE_SECRET", NODE_SECRET)
            .stdin(Stdio::null())
            .stdout(if extra.is_empty() {
                Stdio::null()
            } else {
                Stdio::piped()
            })
            .stderr(Stdio::inherit())
            .spawn()
            .expect("start the directory");
        if let Some(out) = child.stdout.take() {
            let sink = lines.clone();
            std::thread::spawn(move || {
                use std::io::BufRead;
                for line in std::io::BufReader::new(out).lines().map_while(Result::ok) {
                    sink.lock().unwrap().push(line);
                }
            });
        }
        let port = wait_for_file(&ports, "the directory", &mut child)["directory"]
            .as_u64()
            .unwrap() as u16;
        (child, port)
    }

    /// SIGKILLs the directory process and starts it again on the same port over the same
    /// database; returns how long it was away.
    fn kill_and_restart(&self) -> Duration {
        let began = Instant::now();
        {
            let mut child = self.child.lock().unwrap();
            let _ = child.kill();
            let _ = child.wait();
        }
        let listen = format!("127.0.0.1:{}", self.port);
        let end = Instant::now() + Duration::from_secs(20);
        // The port may take a moment to be free again.
        let child = loop {
            let attempt = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                Dir::spawn(self.work.path(), &listen, &self.extra, &self.lines)
            }));
            match attempt {
                Ok((child, port)) => {
                    assert_eq!(port, self.port, "the directory came back on another port");
                    break child;
                }
                Err(e) if Instant::now() >= end => std::panic::resume_unwind(e),
                Err(_) => std::thread::sleep(POLL),
            }
        };
        *self.child.lock().unwrap() = child;
        began.elapsed()
    }

    /// The balancer's decisions so far, oldest first.
    fn decisions(&self) -> Vec<Value> {
        self.lines
            .lock()
            .unwrap()
            .iter()
            .filter_map(|line| line.strip_prefix("balancer "))
            .filter_map(|json| serde_json::from_str(json).ok())
            .collect()
    }

    fn url(&self) -> String {
        format!("http://127.0.0.1:{}", self.port)
    }

    async fn gateway(&self, request: Value) -> Value {
        // A directory that was killed and is started again does not answer for a moment.
        let end = Instant::now() + DEADLINE;
        let response = loop {
            match self
                .http
                .post(format!("{}/directory", self.url()))
                .bearer_auth(GATEWAY_TOKEN)
                .json(&request)
                .timeout(DEADLINE)
                .send()
                .await
            {
                Ok(response) => break response,
                Err(e) if Instant::now() >= end => panic!("the directory answers: {e}"),
                Err(_) => tokio::time::sleep(POLL).await,
            }
        };
        assert_eq!(response.status().as_u16(), 200);
        response.json().await.unwrap_or(Value::Null)
    }

    /// Registers `tenant` once a node can take it; the node runs it, unlocked.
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

    async fn shard(&self, perspective: &str) -> Value {
        self.gateway(json!({"type": "resolveShard", "perspective": perspective}))
            .await
    }
}

impl Drop for Dir {
    fn drop(&mut self) {
        let mut child = self.child.lock().unwrap();
        let _ = child.kill();
        let _ = child.wait();
    }
}

struct Node {
    child: Mutex<Child>,
    proxy: AtomicU16,
    control: u16,
    id: String,
    backend_port: u16,
    directory_url: String,
    data_root: PathBuf,
    ports: tempfile::TempDir,
}

impl Node {
    fn start(backend: &Backend, dir: &Dir, id: &str, data_root: &Path) -> Node {
        let ports = tempfile::tempdir().unwrap();
        let (child, control, proxy) = Node::spawn(
            backend.port,
            &dir.url(),
            id,
            data_root,
            ports.path(),
            ["127.0.0.1:0".to_string(), "127.0.0.1:0".to_string()],
        );
        Node {
            child: Mutex::new(child),
            proxy: AtomicU16::new(proxy),
            control,
            id: id.to_string(),
            backend_port: backend.port,
            directory_url: dir.url(),
            data_root: data_root.to_path_buf(),
            ports,
        }
    }

    /// Starts the node agent process over `data_root`; `listen` is its control and proxy
    /// addresses. Returns it with the control and proxy ports it bound.
    fn spawn(
        backend_port: u16,
        directory_url: &str,
        id: &str,
        data_root: &Path,
        ports_dir: &Path,
        listen: [String; 2],
    ) -> (Child, u16, u16) {
        let ports = ports_dir.join("ports.json");
        let _ = std::fs::remove_file(&ports);
        let mut child = Command::new(EXECUTOR)
            .arg("node")
            .arg("--data-root")
            .arg(data_root)
            .arg("--hosting-backend-url")
            .arg(format!("http://127.0.0.1:{backend_port}"))
            // STRESS_SNAPSHOT_SECS: the live snapshot interval a failover restores from.
            .args([
                "--snapshot-interval-secs",
                &env_count("STRESS_SNAPSHOT_SECS", 0).to_string(),
            ])
            .args(["--control-listen", &listen[0], "--proxy-listen", &listen[1]])
            .arg("--ports-file")
            .arg(&ports)
            .args(["--directory-url", directory_url, "--node-id", id])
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
        (
            child,
            v["control"].as_u64().unwrap() as u16,
            v["proxy"].as_u64().unwrap() as u16,
        )
    }

    /// SIGKILLs the node agent process (its executors end with it: they exit with their
    /// parent), stays away for `down`, and starts it again over the same folder on the same
    /// ports. Returns when the agent listens again.
    fn kill_and_restart(&self, down: Duration) -> Duration {
        let began = Instant::now();
        {
            let mut child = self.child.lock().unwrap();
            let _ = child.kill();
            let _ = child.wait();
        }
        std::thread::sleep(down);
        let proxy = self.proxy.load(Ordering::Relaxed);
        let end = Instant::now() + Duration::from_secs(20);
        let child = loop {
            let attempt = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                Node::spawn(
                    self.backend_port,
                    &self.directory_url,
                    &self.id,
                    &self.data_root,
                    self.ports.path(),
                    [
                        format!("127.0.0.1:{}", self.control),
                        format!("127.0.0.1:{proxy}"),
                    ],
                )
            }));
            match attempt {
                Ok((child, _, _)) => break child,
                Err(e) if Instant::now() >= end => std::panic::resume_unwind(e),
                Err(_) => std::thread::sleep(POLL),
            }
        };
        *self.child.lock().unwrap() = child;
        began.elapsed()
    }

    /// The instance's executor socket straight through the node's proxy: the baseline of the
    /// latency measurement.
    fn direct_url(&self, tenant: &str) -> String {
        format!(
            "ws://127.0.0.1:{}/t/{tenant}/api/v1/ws?token={}",
            self.proxy.load(Ordering::Relaxed),
            urlencoding::encode(&admin_credential(tenant))
        )
    }
}

impl Drop for Node {
    fn drop(&mut self) {
        let child = self.child.get_mut().unwrap();
        if matches!(child.try_wait(), Ok(Some(_))) {
            return;
        }
        let end = Instant::now() + Duration::from_secs(60);
        signal(child, "-TERM");
        while Instant::now() < end {
            if matches!(child.try_wait(), Ok(Some(_))) {
                return;
            }
            std::thread::sleep(POLL);
        }
        let _ = child.kill();
        let _ = child.wait();
    }
}

/// A directory, two nodes and the instances registered on them.
struct Fleet {
    _backend: Backend,
    dir: Dir,
    nodes: Vec<Node>,
    _roots: Vec<tempfile::TempDir>,
}

impl Fleet {
    async fn start(instances: &[&str]) -> Fleet {
        Fleet::start_with(instances, &[]).await
    }

    /// As [`Fleet::start`], with `directory_args` for the directory.
    async fn start_with(instances: &[&str], directory_args: &[&str]) -> Fleet {
        let backend = Backend::start();
        let dir = Dir::start_with(directory_args);
        let roots: Vec<_> = (0..2).map(|_| tempfile::tempdir().unwrap()).collect();
        let nodes: Vec<_> = roots
            .iter()
            .enumerate()
            .map(|(n, root)| {
                Node::start(
                    &backend,
                    &dir,
                    &format!("n{n}"),
                    &root.path().join("tenants"),
                )
            })
            .collect();
        for instance in instances {
            dir.register_when_nodes_are_known(instance).await;
        }
        Fleet {
            _backend: backend,
            dir,
            nodes,
            _roots: roots,
        }
    }

    /// The node the directory placed `instance` on.
    async fn node_of(&self, instance: &str) -> &Node {
        let body = self
            .dir
            .gateway(json!({"type": "resolve", "tenant": instance}))
            .await;
        let node = body["value"]["node"].as_str().expect("placed").to_string();
        &self.nodes[usize::from(node != "n0")]
    }

    /// The pid of the executor process of `instance` (the node agent's child that runs with
    /// `--app-data-path <node root>/tenants/<instance>`), if one runs.
    fn executor_pid(&self, instance: &str) -> Option<u32> {
        self.executor_pids(instance).into_iter().next()
    }

    /// Every pid of an executor process that runs over the folder of `instance`: two of them
    /// would be two owners of one instance.
    fn executor_pids(&self, instance: &str) -> Vec<u32> {
        let mut found = Vec::new();
        let folders: Vec<String> = self
            ._roots
            .iter()
            .map(|r| {
                r.path()
                    .join("tenants")
                    .join(instance)
                    .to_string_lossy()
                    .into_owned()
            })
            .collect();
        let Ok(proc) = std::fs::read_dir("/proc") else {
            return found;
        };
        for entry in proc.flatten() {
            let Some(pid) = entry
                .file_name()
                .to_str()
                .and_then(|n| n.parse::<u32>().ok())
            else {
                continue;
            };
            let Ok(cmdline) = std::fs::read(entry.path().join("cmdline")) else {
                continue;
            };
            let args: Vec<&[u8]> = cmdline.split(|b| *b == 0).collect();
            let is_executor = args.first().is_some_and(|a| a.ends_with(b"ad4m-executor"))
                && args.get(1) == Some(&&b"run"[..]);
            if is_executor
                && args
                    .iter()
                    .any(|a| folders.iter().any(|f| f.as_bytes() == *a))
            {
                found.push(pid);
            }
        }
        found
    }

    /// The data folder of `instance` (it exists on the node that runs it).
    fn data_folder(&self, instance: &str) -> PathBuf {
        self._roots
            .iter()
            .map(|r| r.path().join("tenants").join(instance))
            .find(|p| p.exists())
            .unwrap_or_else(|| panic!("no data folder of {instance}"))
    }

    /// The files in the shard staging folder of `instance`.
    fn staged_files(&self, instance: &str) -> Vec<String> {
        let dir = self.data_folder(instance).join(".shard-stage");
        std::fs::read_dir(dir)
            .map(|entries| {
                entries
                    .flatten()
                    .map(|e| e.file_name().to_string_lossy().into_owned())
                    .collect()
            })
            .unwrap_or_default()
    }

    fn mover(&self) -> Mover {
        Mover {
            directory: DirectoryClient::new(&self.dir.url(), GATEWAY_TOKEN),
            credentials: Arc::new(|t| admin_credential(t)),
        }
    }

    async fn gateway(&self, shard: bool) -> GatewayServer {
        GatewayServer::start(GatewayConfig {
            listen: "127.0.0.1:0".parse().unwrap(),
            directory_url: self.dir.url(),
            directory_token: GATEWAY_TOKEN.to_string(),
            base_domain: BASE_DOMAIN.to_string(),
            hold_deadline: HOLD,
            metrics_token: None,
            shard: shard.then(|| ShardConfig {
                credentials: Arc::new(|t| admin_credential(t)),
            }),
        })
        .await
        .expect("start the gateway")
    }
}

/// A client socket that several tasks call on at once, and that keeps every event.
struct Client {
    tx: tokio::sync::mpsc::UnboundedSender<Message>,
    pending: Arc<Mutex<HashMap<String, oneshot::Sender<Value>>>>,
    seq: AtomicU64,
    events: Arc<Mutex<Vec<Value>>>,
    closed: Arc<Mutex<Option<String>>>,
    /// When set, a `query-subscription-update` is kept without its rows (a long run would keep
    /// every whole result of every move) and the write numbers it told of go to `told`.
    compact: Arc<AtomicBool>,
    told: Arc<Mutex<HashMap<String, BTreeSet<usize>>>>,
}

impl Client {
    async fn open(url: &str, host: Option<String>) -> Result<Client, String> {
        let mut request = url.into_client_request().map_err(|e| e.to_string())?;
        if let Some(host) = host {
            request
                .headers_mut()
                .insert("host", host.parse().map_err(|_| "host".to_string())?);
        }
        let (ws, _) = tokio_tungstenite::connect_async_with_config(
            request,
            Some(
                tokio_tungstenite::tungstenite::protocol::WebSocketConfig::default()
                    .max_message_size(Some(256 * 1024 * 1024))
                    .max_frame_size(Some(256 * 1024 * 1024)),
            ),
            false,
        )
        .await
        .map_err(|e| e.to_string())?;
        let (mut sink, mut stream) = ws.split();
        let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel::<Message>();
        tokio::spawn(async move {
            while let Some(m) = rx.recv().await {
                if sink.send(m).await.is_err() {
                    break;
                }
            }
        });
        let pending: Arc<Mutex<HashMap<String, oneshot::Sender<Value>>>> = Default::default();
        let events: Arc<Mutex<Vec<Value>>> = Default::default();
        let closed: Arc<Mutex<Option<String>>> = Default::default();
        let compact: Arc<AtomicBool> = Default::default();
        let told: Arc<Mutex<HashMap<String, BTreeSet<usize>>>> = Default::default();
        let (p, e, c) = (pending.clone(), events.clone(), closed.clone());
        let (compact_flag, told_sink) = (compact.clone(), told.clone());
        tokio::spawn(async move {
            while let Some(frame) = stream.next().await {
                match frame {
                    Ok(Message::Text(text)) => {
                        let Ok(mut v) = serde_json::from_str::<Value>(text.as_str()) else {
                            continue;
                        };
                        if compact_flag.load(Ordering::Relaxed)
                            && v["type"] == "query-subscription-update"
                        {
                            if let Some(id) = v["subscriptionId"].as_str() {
                                told_sink
                                    .lock()
                                    .unwrap()
                                    .entry(id.to_string())
                                    .or_default()
                                    .extend(written_in(std::slice::from_ref(&v)));
                            }
                            if let Some(frame) = v.as_object_mut() {
                                for rows in ["result", "added", "removed"] {
                                    frame.remove(rows);
                                }
                            }
                        }
                        if v.get("type").is_some() {
                            e.lock().unwrap().push(v);
                        } else if let Some(id) = v["id"].as_str() {
                            if let Some(tx) = p.lock().unwrap().remove(id) {
                                let _ = tx.send(v);
                            }
                        }
                    }
                    Ok(Message::Close(frame)) => {
                        *c.lock().unwrap() = Some(format!("{frame:?}"));
                        break;
                    }
                    Ok(_) => {}
                    Err(err) => {
                        *c.lock().unwrap() = Some(err.to_string());
                        break;
                    }
                }
            }
            if c.lock().unwrap().is_none() {
                *c.lock().unwrap() = Some("ended".into());
            }
            p.lock().unwrap().clear();
        });
        Ok(Client {
            tx,
            pending,
            seq: AtomicU64::new(0),
            events,
            closed,
            compact,
            told,
        })
    }

    /// The whole reply frame; `Err` when the socket ended or no reply came in time.
    async fn frame(&self, method: &str, params: Value) -> Result<Value, String> {
        if let Some(closed) = self.closed.lock().unwrap().clone() {
            return Err(format!("{method}: the socket ended: {closed:?}"));
        }
        let id = format!("c{}", self.seq.fetch_add(1, Ordering::Relaxed));
        let (tx, rx) = oneshot::channel();
        self.pending.lock().unwrap().insert(id.clone(), tx);
        let _ = self.tx.send(Message::text(
            json!({"id": id, "type": method, "params": params}).to_string(),
        ));
        match tokio::time::timeout(DEADLINE, rx).await {
            Ok(Ok(frame)) => Ok(frame),
            Ok(Err(_)) => Err(format!(
                "{method}: the socket ended: {:?}",
                self.closed.lock().unwrap()
            )),
            Err(_) => Err(format!("{method}: no reply")),
        }
    }

    async fn ok(&self, method: &str, params: Value) -> Value {
        let frame = self
            .frame(method, params)
            .await
            .unwrap_or_else(|e| panic!("{e}"));
        assert!(frame.get("error").is_none(), "{method}: {frame}");
        frame["result"].clone()
    }

    async fn create_perspective(&self, name: &str) -> String {
        self.ok("perspective.create", json!({"name": name})).await["uuid"]
            .as_str()
            .unwrap()
            .to_string()
    }

    async fn write(&self, uuid: &str, n: usize) -> Result<(), String> {
        let frame = self
            .frame(
                "perspective.addLink",
                json!({"uuid": uuid, "link": {"source": format!("test://w/{n}"),
                    "predicate": "test://knows", "target": format!("test://t/{n}")}}),
            )
            .await?;
        match frame.get("error") {
            None => Ok(()),
            Some(e) => Err(e.to_string()),
        }
    }

    /// The write numbers on `uuid`, with how often each is there.
    async fn written(&self, uuid: &str) -> BTreeMap<usize, usize> {
        self.written_if_present(uuid)
            .await
            .unwrap_or_else(|| panic!("perspective.queryLinks: {uuid} not found"))
    }

    /// As [`Client::written`]; `None` when the fleet no longer has the perspective (404).
    async fn written_if_present(&self, uuid: &str) -> Option<BTreeMap<usize, usize>> {
        let frame = self
            .frame("perspective.queryLinks", json!({"uuid": uuid}))
            .await
            .unwrap_or_else(|e| panic!("{e}"));
        // 404: not on the instance; 410: the directory records it as lost.
        if frame["error"]["code"] == 404 || frame["error"]["code"] == 410 {
            return None;
        }
        assert!(
            frame.get("error").is_none(),
            "perspective.queryLinks: {frame}"
        );
        let mut found = BTreeMap::new();
        for link in frame["result"].as_array().unwrap() {
            if let Some(n) = link["data"]["source"]
                .as_str()
                .and_then(|s| s.strip_prefix("test://w/"))
                .and_then(|n| n.parse::<usize>().ok())
            {
                *found.entry(n).or_insert(0) += 1;
            }
        }
        Some(found)
    }

    /// Adds `links` bulk links to `uuid`, 2,000 to a call.
    async fn load_links(&self, uuid: &str, links: usize) {
        let chunk = 2_000;
        for from in (0..links).step_by(chunk) {
            let batch: Vec<Value> = (from..(from + chunk).min(links))
                .map(|n| {
                    json!({"source": format!("test://bulk/{n}"), "predicate": "test://has",
                        "target": format!("test://payload/{n}-{}", "x".repeat(40))})
                })
                .collect();
            self.ok(
                "perspective.addLinks",
                json!({"uuid": uuid, "links": batch}),
            )
            .await;
        }
    }

    async fn subscribe(&self, uuid: &str, id: &str) -> Value {
        self.ok(
            "perspective.subscribe",
            json!({"uuid": uuid, "subscriptionId": id, "sparql": QUERY}),
        )
        .await
    }

    /// Keeps the updates of live queries without their rows from now on; see `told`.
    fn compact_updates(&self) {
        self.compact.store(true, Ordering::Relaxed);
    }

    /// The write numbers the updates of `id` told of since `compact_updates`.
    fn told(&self, id: &str) -> BTreeSet<usize> {
        self.told
            .lock()
            .unwrap()
            .get(id)
            .cloned()
            .unwrap_or_default()
    }

    /// The updates of subscription `id` so far.
    fn updates(&self, id: &str) -> Vec<Value> {
        self.events
            .lock()
            .unwrap()
            .iter()
            .filter(|e| e["type"] == "query-subscription-update" && e["subscriptionId"] == id)
            .cloned()
            .collect()
    }
}

/// What a write loop saw.
struct Writes {
    /// (write number, when it was sent, how long its reply took).
    acked: Vec<(usize, Instant, Duration)>,
    failed: Vec<(usize, String)>,
}

struct Writer {
    stop: Arc<AtomicBool>,
    task: tokio::task::JoinHandle<Writes>,
}

impl Writer {
    /// Writes link after link to `uuid` through `client`, one at a time. A write that failed is
    /// recorded and not tried again.
    fn start(client: Arc<Client>, uuid: String) -> Writer {
        Writer::start_paced(client, uuid, PACE)
    }

    /// As [`Writer::start`], with `pace` between two writes.
    fn start_paced(client: Arc<Client>, uuid: String, pace: Duration) -> Writer {
        let stop = Arc::new(AtomicBool::new(false));
        let flag = stop.clone();
        let task = tokio::spawn(async move {
            let mut writes = Writes {
                acked: Vec::new(),
                failed: Vec::new(),
            };
            let mut n = 0usize;
            while !flag.load(Ordering::Relaxed) {
                let sent = Instant::now();
                match client.write(&uuid, n).await {
                    Ok(()) => writes.acked.push((n, sent, sent.elapsed())),
                    Err(e) => writes.failed.push((n, e)),
                }
                n += 1;
                tokio::time::sleep(pace).await;
            }
            writes
        });
        Writer { stop, task }
    }

    async fn finish(self) -> Writes {
        self.stop.store(true, Ordering::Relaxed);
        self.task.await.unwrap()
    }
}

fn summary(label: &str, mut ms: Vec<f64>) {
    ms.sort_by(|a, b| a.partial_cmp(b).unwrap());
    println!(
        "{label}: n={} p50={:.2} ms p90={:.2} ms p99={:.2} ms max={:.2} ms",
        ms.len(),
        percentile(&ms, 0.5),
        percentile(&ms, 0.9),
        percentile(&ms, 0.99),
        ms.last().copied().unwrap_or(0.0)
    );
}

/// The write numbers a subscription's frames carry: the whole result of the subscribe reply, a
/// whole result an update carries (a move), and the rows an update adds.
fn written_in(frames: &[Value]) -> BTreeSet<usize> {
    let mut found = BTreeSet::new();
    for frame in frames {
        let text = frame.to_string();
        let mut rest = text.as_str();
        while let Some(at) = rest.find("test://w/") {
            rest = &rest[at + "test://w/".len()..];
            let digits: String = rest.chars().take_while(|c| c.is_ascii_digit()).collect();
            if let Ok(n) = digits.parse() {
                found.insert(n);
            }
        }
    }
    found
}

async fn latencies(client: &Client, method: &str, params: Value, calls: usize) -> Vec<f64> {
    let mut ms = Vec::new();
    for _ in 0..calls {
        let began = Instant::now();
        client.ok(method, params.clone()).await;
        ms.push(began.elapsed().as_secs_f64() * 1000.0);
    }
    ms
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_shard_moves_under_load_and_the_client_notices_nothing() {
    let fleet = Fleet::start(&["acme", "acme-b"]).await;
    let shard_gateway = fleet.gateway(true).await;
    let plain_gateway = fleet.gateway(false).await;
    let host = Some(format!("acme.{BASE_DOMAIN}"));
    let member = Arc::new(
        Client::open(
            &format!(
                "ws://127.0.0.1:{}/api/v1/ws?token=member",
                shard_gateway.addr.port()
            ),
            host.clone(),
        )
        .await
        .expect("the shard gateway lets the member in"),
    );
    member
        .ok(
            "events.watch",
            json!({"perspective-added": null, "perspective-removed": null}),
        )
        .await;

    // P1 stays on the home instance; P2 is created there and moved to the second instance.
    let p1 = member.create_perspective("p1").await;
    let p2 = member.create_perspective("p2").await;
    let mover = fleet.mover();
    let first = mover.move_shard(&p2, "acme-b").await.expect("P2 moves");
    println!("first move (an empty perspective): {first:?}");

    let placed = fleet.dir.shard(&p1).await;
    assert_eq!(placed["value"]["instance"], "acme", "{placed}");
    let placed = fleet.dir.shard(&p2).await;
    assert_eq!(placed["value"]["instance"], "acme-b", "{placed}");

    // The member lists both through one socket, though each instance holds one.
    let all = member.ok("perspective.all", json!({})).await;
    let listed: BTreeSet<String> = all
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|h| h["uuid"].as_str().map(str::to_string))
        .collect();
    assert!(
        listed.contains(&p1) && listed.contains(&p2),
        "perspective.all through the gateway must list both: {listed:?}"
    );
    let home_only = Client::open(&fleet.node_of("acme").await.direct_url("acme"), None)
        .await
        .unwrap();
    let home_list = home_only.ok("perspective.all", json!({})).await;
    assert!(
        !home_list
            .as_array()
            .unwrap()
            .iter()
            .any(|h| h["uuid"] == p2.as_str()),
        "the home instance no longer holds P2"
    );

    // Writes and subscriptions on both.
    for n in 0..3 {
        member.write(&p1, 1000 + n).await.unwrap();
        member.write(&p2, 1000 + n).await.unwrap();
    }
    let sub1 = member.subscribe(&p1, "sub-p1").await;
    let sub2 = member.subscribe(&p2, "sub-p2").await;
    let rev1 = sub1["revision"].as_u64().unwrap();
    assert!(sub2["revision"].is_u64(), "{sub2}");
    member.write(&p2, 1003).await.unwrap();
    wait_for("an update of P2's subscription", DEADLINE, || async {
        (!member.updates("sub-p2").is_empty()).then_some(())
    })
    .await;

    // Latency: one call through the per-call router against the per-instance proxy of the
    // same instance.
    let per_instance = Client::open(
        &format!(
            "ws://127.0.0.1:{}/api/v1/ws?token={}",
            plain_gateway.addr.port(),
            urlencoding::encode(&admin_credential("acme"))
        ),
        host.clone(),
    )
    .await
    .unwrap();
    let direct = Client::open(&fleet.node_of("acme").await.direct_url("acme"), None)
        .await
        .unwrap();
    let query = json!({"uuid": p1});
    for client in [&member, &per_instance, &direct] {
        latencies(client, "perspective.queryLinks", query.clone(), 50).await; // warm
    }
    let calls = env_count("LATENCY_CALLS", 400);
    let routed = latencies(&member, "perspective.queryLinks", query.clone(), calls).await;
    let proxied = latencies(
        &per_instance,
        "perspective.queryLinks",
        query.clone(),
        calls,
    )
    .await;
    let straight = latencies(&direct, "perspective.queryLinks", query.clone(), calls).await;
    let routed_home = latencies(&member, "agent.status", json!({}), calls).await;
    let proxied_home = latencies(&per_instance, "agent.status", json!({}), calls).await;
    summary("queryLinks via the per-call router   ", routed.clone());
    summary("queryLinks via the per-instance proxy", proxied.clone());
    summary("queryLinks via the node proxy only   ", straight);
    summary(
        "agent.status via the per-call router   ",
        routed_home.clone(),
    );
    summary(
        "agent.status via the per-instance proxy",
        proxied_home.clone(),
    );
    let median = |v: &[f64]| {
        let mut v = v.to_vec();
        v.sort_by(|a, b| a.partial_cmp(b).unwrap());
        percentile(&v, 0.5)
    };
    println!(
        "added per call by the per-call router: queryLinks {:.3} ms, agent.status {:.3} ms (medians)",
        median(&routed) - median(&proxied),
        median(&routed_home) - median(&proxied_home)
    );

    // P1 moves while both perspectives take writes and P1's subscription runs.
    let w1 = Writer::start(member.clone(), p1.clone());
    let w2 = Writer::start(member.clone(), p2.clone());
    wait_for("writes to flow", DEADLINE, || async {
        (member.updates("sub-p1").len() >= 5).then_some(())
    })
    .await;
    let moving_from = Instant::now();
    let report = mover.move_shard(&p1, "acme-b").await.expect("P1 moves");
    let moved_to = Instant::now();
    println!("move of P1 under load: {report:?}");
    // Writes after the move go to the new instance: wait until some were acknowledged there.
    let seen = member.updates("sub-p1").len();
    wait_for("updates of P1 after the move", DEADLINE, || async {
        (member.updates("sub-p1").len() >= seen + 10).then_some(())
    })
    .await;
    let writes1 = w1.finish().await;
    let writes2 = w2.finish().await;

    assert!(
        writes1.failed.is_empty(),
        "P1 writes failed: {:?}",
        writes1.failed
    );
    assert!(
        writes2.failed.is_empty(),
        "P2 writes failed: {:?}",
        writes2.failed
    );
    let placed = fleet.dir.shard(&p1).await;
    assert_eq!(placed["value"]["instance"], "acme-b", "{placed}");
    assert_eq!(placed["value"]["state"], "placed", "{placed}");

    // No acknowledged write is lost, none is doubled.
    for (uuid, writes) in [(&p1, &writes1), (&p2, &writes2)] {
        let present = member.written(uuid).await;
        let lost: Vec<_> = writes
            .acked
            .iter()
            .filter(|(n, _, _)| !present.contains_key(n))
            .map(|(n, _, _)| *n)
            .collect();
        let doubled: Vec<_> = present.iter().filter(|(_, c)| **c > 1).collect();
        assert!(
            lost.is_empty(),
            "{uuid}: acknowledged writes are gone: {lost:?}"
        );
        assert!(
            doubled.is_empty(),
            "{uuid}: writes are on it twice: {doubled:?}"
        );
        println!(
            "{uuid}: {} acknowledged writes, all present once",
            writes.acked.len()
        );
    }
    // The copy on the source is gone.
    let home_list = home_only.ok("perspective.all", json!({})).await;
    assert!(
        !home_list
            .as_array()
            .unwrap()
            .iter()
            .any(|h| h["uuid"] == p1.as_str()),
        "the source released P1"
    );

    // The subscription went on: its revisions have no gap, and the writes it was told of
    // cover every acknowledged write.
    // The updates of the last writes may still be on their way: wait until the subscription
    // has told of every acknowledged write.
    wait_for(
        "sub-p1 to tell of every acknowledged write",
        DEADLINE,
        || async {
            let mut frames = vec![sub1.clone()];
            frames.extend(member.updates("sub-p1"));
            let told = written_in(&frames);
            writes1
                .acked
                .iter()
                .all(|(n, _, _)| told.contains(n))
                .then_some(())
        },
    )
    .await;
    let updates = member.updates("sub-p1");
    let mut revision = rev1;
    for update in &updates {
        let r = update["revision"].as_u64().unwrap();
        assert_eq!(
            r,
            revision + 1,
            "a gap in the revisions of sub-p1 at {update}"
        );
        revision = r;
    }
    let mut frames = vec![sub1.clone()];
    frames.extend(updates.clone());
    let told = written_in(&frames);
    let missing: Vec<_> = writes1
        .acked
        .iter()
        .map(|(n, _, _)| *n)
        .filter(|n| !told.contains(n))
        .collect();
    assert!(
        missing.is_empty(),
        "sub-p1 never told of writes {missing:?}"
    );
    let stats = shard_gateway.shard_stats.as_ref().unwrap();
    println!(
        "gateway: calls {} holds {} resubscribes {} dropped updates {}",
        stats.calls.load(Ordering::Relaxed),
        stats.holds.load(Ordering::Relaxed),
        stats.resubscribes.load(Ordering::Relaxed),
        stats.dropped_updates.load(Ordering::Relaxed)
    );
    assert!(stats.resubscribes.load(Ordering::Relaxed) >= 1);

    // What the client saw: the longest wait of P1's writes (the hold), and of P2's.
    let longest = |w: &Writes, from: Instant, to: Instant| {
        w.acked
            .iter()
            .filter(|(_, sent, took)| *sent + *took >= from && *sent <= to)
            .map(|(_, _, took)| took.as_secs_f64() * 1000.0)
            .fold(0.0, f64::max)
    };
    let hold1 = longest(&writes1, moving_from, moved_to);
    let hold2 = longest(&writes2, moving_from, moved_to);
    let in_window2 = writes2
        .acked
        .iter()
        .filter(|(_, sent, _)| *sent >= moving_from && *sent <= moved_to)
        .count();
    let quiet2: Vec<f64> = writes2
        .acked
        .iter()
        .filter(|(_, sent, _)| *sent < moving_from)
        .map(|(_, _, took)| took.as_secs_f64() * 1000.0)
        .collect();
    summary("P2 writes before the move", quiet2);
    println!(
        "move of P1: total {} ms (export {} ms: gate drain {} ms, checkpoint {} ms; import {} ms; \
         directory hold {} ms; release {} ms), archive {} bytes",
        report.total_ms,
        report.export_ms,
        report.drain_ms,
        report.checkpoint_ms,
        report.import_ms,
        report.held_ms,
        report.release_ms,
        report.archive_bytes
    );
    println!(
        "the client saw: longest P1 write {hold1:.1} ms; longest P2 write {hold2:.1} ms \
         ({in_window2} P2 writes acknowledged during the move)"
    );
    assert!(in_window2 > 0, "P2 took writes while P1 moved");
    assert!(
        hold2 < 1000.0,
        "P2 paused for {hold2} ms while P1 moved: P2 must not wait for P1"
    );
}

/// The shared metadata row of a perspective names the executor that holds it. An executor lists
/// and opens the perspectives it holds, never a copy of one that lives on another instance.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn an_executor_does_not_rehydrate_a_perspective_another_instance_holds() {
    let fleet = Fleet::start(&["acme", "acme-b"]).await;
    let gateway = fleet.gateway(true).await;
    let member = Client::open(
        &format!(
            "ws://127.0.0.1:{}/api/v1/ws?token=member",
            gateway.addr.port()
        ),
        Some(format!("acme.{BASE_DOMAIN}")),
    )
    .await
    .unwrap();
    let home = Client::open(&fleet.node_of("acme").await.direct_url("acme"), None)
        .await
        .unwrap();
    let other = Client::open(&fleet.node_of("acme-b").await.direct_url("acme-b"), None)
        .await
        .unwrap();
    let listed = |all: Value| -> BTreeSet<String> {
        all.as_array()
            .unwrap()
            .iter()
            .filter_map(|h| h["uuid"].as_str().map(str::to_string))
            .collect()
    };
    let p = member.create_perspective("held-by-acme").await;
    member.write(&p, 0).await.unwrap();

    assert!(listed(home.ok("perspective.all", json!({})).await).contains(&p));
    assert!(
        !listed(other.ok("perspective.all", json!({})).await).contains(&p),
        "acme-b listed, and so opened, a perspective that acme holds"
    );
    let frame = other
        .frame("perspective.queryLinks", json!({"uuid": p}))
        .await
        .unwrap();
    assert!(frame.get("error").is_some(), "acme-b opened it: {frame}");

    fleet.mover().move_shard(&p, "acme-b").await.unwrap();
    assert!(listed(other.ok("perspective.all", json!({})).await).contains(&p));
    assert!(
        !listed(home.ok("perspective.all", json!({})).await).contains(&p),
        "acme listed a perspective it released"
    );
    assert_eq!(member.written(&p).await.len(), 1, "the write moved with it");
}

/// A perspective that moves away from an instance and back opens its store there again: the
/// release must close the store, with the live query a member holds open, before it answers.
/// `SHARD_ROUNDS` sets the number of round trips (default 50).
/// The balancer, on: two instances, two perspectives on the home instance, each written to
/// about 25 times a second through the gateway. One perspective is 25 writes a second, under
/// the high mark (33 of a capacity of 100) and under the low mark (30); two are over the high
/// mark. The balancer moves one to the other instance by itself; the client keeps working, a
/// live query keeps its updates, and in the looks that follow nothing moves back.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn the_balancer_moves_a_shard_off_a_hot_instance_and_does_not_move_it_back() {
    // The cooldown is one millisecond: only the marks keep the shard where it went.
    let fleet = Fleet::start_with(
        &["acme", "acme-b"],
        &[
            "--balancer-interval-ms",
            "1000",
            "--balancer-capacity",
            "100",
            "--balancer-high",
            "0.33",
            "--balancer-low",
            "0.30",
            "--balancer-cooldown-ms",
            "1",
        ],
    )
    .await;
    let gateway = fleet.gateway(true).await;
    let member = Arc::new(
        Client::open(
            &format!(
                "ws://127.0.0.1:{}/api/v1/ws?token=member",
                gateway.addr.port()
            ),
            Some(format!("acme.{BASE_DOMAIN}")),
        )
        .await
        .unwrap(),
    );
    // The gateway tells a client of a move only when the client watches these events.
    member
        .ok(
            "events.watch",
            json!({"perspective-added": null, "perspective-removed": null}),
        )
        .await;
    let p1 = member.create_perspective("hot-1").await;
    let p2 = member.create_perspective("hot-2").await;
    for p in [&p1, &p2] {
        let placed = fleet.dir.shard(p).await;
        assert_eq!(placed["value"]["instance"], "acme", "{placed}");
    }
    member.write(&p1, 1_000_000).await.unwrap();
    member.write(&p2, 1_000_000).await.unwrap();
    member.subscribe(&p1, "sub-1").await;
    member.subscribe(&p2, "sub-2").await;

    let pace = Duration::from_millis(40);
    let writers = [
        (
            p1.clone(),
            Writer::start_paced(member.clone(), p1.clone(), pace),
        ),
        (
            p2.clone(),
            Writer::start_paced(member.clone(), p2.clone(), pace),
        ),
    ];

    // The balancer moves one of them, and says so.
    let moved = wait_for("the balancer to move a shard", DEADLINE, || async {
        fleet
            .dir
            .decisions()
            .into_iter()
            .find(|d| d["result"] == "moved")
    })
    .await;
    println!("balancer decision: {moved}");
    let chosen = moved["chosen"].clone();
    let (moved_p, kept_p) = if chosen["perspective"] == p1.as_str() {
        (&p1, &p2)
    } else {
        assert_eq!(chosen["perspective"], p2.as_str(), "{moved}");
        (&p2, &p1)
    };
    assert_eq!(
        (chosen["from"].as_str(), chosen["to"].as_str()),
        (Some("acme"), Some("acme-b"))
    );
    let placed = fleet.dir.shard(moved_p).await;
    assert_eq!(placed["value"]["instance"], "acme-b", "{placed}");
    assert_eq!(placed["value"]["state"], "placed", "{placed}");

    // Looks that come after the move, with the writes going on: none moves anything.
    let moved_at = moved["atMs"].as_u64().unwrap();
    let later = wait_for("four looks after the move", DEADLINE, || async {
        let later: Vec<Value> = fleet
            .dir
            .decisions()
            .into_iter()
            .filter(|d| d["atMs"].as_u64().unwrap() > moved_at)
            .collect();
        (later.len() >= 4).then_some(later)
    })
    .await;
    for decision in &later {
        assert_eq!(decision["result"], "none", "{decision}");
    }
    for (p, instance) in [(moved_p, "acme-b"), (kept_p, "acme")] {
        let placed = fleet.dir.shard(p).await;
        assert_eq!(placed["value"]["instance"], instance, "{placed}");
    }

    // The client saw nothing: no write failed, every acknowledged write is there once, and a
    // live query on the moved perspective still gets updates.
    let mut acked = Vec::new();
    for (p, writer) in writers {
        let writes = writer.finish().await;
        assert!(writes.failed.is_empty(), "{p}: {:?}", writes.failed);
        acked.push((p, writes.acked.len()));
    }
    for (p, count) in acked {
        let present = member.written(&p).await;
        let numbered: Vec<_> = present.keys().filter(|n| **n < 1_000_000).collect();
        assert_eq!(
            numbered.len(),
            count,
            "{p}: every acknowledged write is there"
        );
        assert!(
            present.values().all(|c| *c == 1),
            "{p}: no write is doubled"
        );
    }
    let sub = if moved_p == &p1 { "sub-1" } else { "sub-2" };
    member.write(moved_p, 2_000_000).await.unwrap();
    wait_for(
        "an update of the moved perspective's live query",
        DEADLINE,
        || async {
            written_in(&member.updates(sub))
                .contains(&2_000_000)
                .then_some(())
        },
    )
    .await;
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_shard_moves_away_and_back_with_a_subscription_open() {
    let fleet = Fleet::start(&["acme", "acme-b"]).await;
    let gateway = fleet.gateway(true).await;
    let member = Client::open(
        &format!(
            "ws://127.0.0.1:{}/api/v1/ws?token=member",
            gateway.addr.port()
        ),
        Some(format!("acme.{BASE_DOMAIN}")),
    )
    .await
    .unwrap();
    let p = member.create_perspective("round-trips").await;
    member.write(&p, 0).await.unwrap();
    member.subscribe(&p, "sub-round").await;
    let mover = fleet.mover();
    let rounds = env_count("SHARD_ROUNDS", 50);
    let mut written = 1;
    for round in 0..rounds {
        for to in ["acme-b", "acme"] {
            let began = Instant::now();
            mover
                .move_shard(&p, to)
                .await
                .unwrap_or_else(|e| panic!("round {round}, move to {to}: {e}"));
            assert!(
                began.elapsed() < Duration::from_secs(10),
                "round {round}, move to {to} took {:?}",
                began.elapsed()
            );
            member.write(&p, written).await.unwrap();
            written += 1;
        }
    }
    let present = member.written(&p).await;
    assert_eq!(present.len(), written, "every write is on the perspective");
    assert!(present.values().all(|c| *c == 1), "no write is doubled");
    let placed = fleet.dir.shard(&p).await;
    assert_eq!(placed["value"]["instance"], "acme", "{placed}");
}

#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
#[ignore = "a measurement: STRESS_SECS, STRESS_MOVERS, STRESS_PERSPECTIVES; run by name"]
async fn shards_move_at_random_under_load() {
    let instances = ["acme", "acme-b", "acme-c"];
    // STRESS_BALANCER=<ms>: the directory runs the balancer with that interval, capacity
    // STRESS_BAL_CAP writes/s, marks STRESS_BAL_HIGH / STRESS_BAL_LOW (percent) and a cooldown of
    // STRESS_BAL_COOLDOWN ms. STRESS_MOVERS=0 then leaves every move to the balancer.
    let balancer_ms = env_count("STRESS_BALANCER", 0);
    let directory_args: Vec<String> = if balancer_ms > 0 {
        vec![
            "--balancer-interval-ms".into(),
            balancer_ms.to_string(),
            "--balancer-capacity".into(),
            env_count("STRESS_BAL_CAP", 200).to_string(),
            "--balancer-high".into(),
            (env_count("STRESS_BAL_HIGH", 50) as f64 / 100.0).to_string(),
            "--balancer-low".into(),
            (env_count("STRESS_BAL_LOW", 30) as f64 / 100.0).to_string(),
            "--balancer-cooldown-ms".into(),
            env_count("STRESS_BAL_COOLDOWN", 2000).to_string(),
            "--balancer-stale-move-ms".into(),
            env_count("STRESS_BAL_STALE", 3000).to_string(),
        ]
    } else {
        Vec::new()
    };
    let directory_args: Vec<&str> = directory_args.iter().map(String::as_str).collect();
    let fleet = Fleet::start_with(&instances, &directory_args).await;
    let gateway = fleet.gateway(true).await;
    let member = Arc::new(
        Client::open(
            &format!(
                "ws://127.0.0.1:{}/api/v1/ws?token=member",
                gateway.addr.port()
            ),
            Some(format!("acme.{BASE_DOMAIN}")),
        )
        .await
        .unwrap(),
    );
    member.compact_updates();
    member
        .ok(
            "events.watch",
            json!({"perspective-added": null, "perspective-removed": null}),
        )
        .await;
    eprintln!("stress: fleet and member are up");
    let count = env_count("STRESS_PERSPECTIVES", 20);
    let secs = env_count("STRESS_SECS", 30) as u64;
    let movers = env_count("STRESS_MOVERS", 3);
    let mut uuids = Vec::new();
    for p in 0..count {
        uuids.push(member.create_perspective(&format!("p{p}")).await);
    }
    eprintln!("stress: {count} perspectives created");
    // STRESS_BIG perspectives (the first ones) hold STRESS_BIG_LINKS links each before the run.
    let big = env_count("STRESS_BIG", 0).min(count);
    let big_links = env_count("STRESS_BIG_LINKS", 50_000);
    let loading = Instant::now();
    for uuid in uuids.iter().take(big) {
        member.load_links(uuid, big_links).await;
    }
    if big > 0 {
        println!(
            "stress: {big} perspectives loaded with {big_links} links each in {:?}",
            loading.elapsed()
        );
    }
    let mut first_results = Vec::new();
    for (n, uuid) in uuids.iter().enumerate() {
        first_results.push(member.subscribe(uuid, &format!("sub-{n}")).await);
    }
    eprintln!("stress: subscribed");
    let writers: Vec<_> = uuids
        .iter()
        .map(|u| Writer::start(member.clone(), u.clone()))
        .collect();
    let fleet = Arc::new(fleet);
    let busy: Arc<Mutex<BTreeSet<String>>> = Default::default();
    let moves = Arc::new(AtomicUsize::new(0));
    let failures: Arc<Mutex<Vec<String>>> = Default::default();
    let totals: Arc<Mutex<Vec<(u64, u64)>>> = Default::default();
    let end = Instant::now() + Duration::from_secs(secs);
    // STRESS_KILL=1: one instance's executor is killed (SIGKILL) halfway and the node agent
    // starts it again.
    // STRESS_KILLS=n: n SIGKILLs, evenly spread over the run, each of a random instance's
    // executor (STRESS_KILL_MOVING=1: of the source or target of a move in flight, when one is).
    let kills = env_count("STRESS_KILLS", 0).max(env_count("STRESS_KILL", 0));
    let kill_moving = env_count("STRESS_KILL_MOVING", 0) > 0;
    let killer = (kills > 0).then(|| {
        let fleet = fleet.clone();
        let uuids = uuids.clone();
        tokio::spawn(async move {
            let mut done = Vec::new();
            let mut state = 0x1234_5678_9abc_def1u64;
            for k in 0..kills {
                let until = Instant::now()
                    + Duration::from_secs(secs) * (k as u32 + 1) / (kills as u32 + 1);
                tokio::time::sleep_until(until.into()).await;
                let mut victim = if env_count("STRESS_KILLS", 0) == 0 {
                    "acme-b"
                } else {
                    state ^= state << 13;
                    state ^= state >> 7;
                    state ^= state << 17;
                    instances[(state % 3) as usize]
                };
                if kill_moving {
                    let end = Instant::now() + Duration::from_secs(10);
                    'seek: while Instant::now() < end {
                        for u in &uuids {
                            let s = fleet.dir.shard(u).await;
                            if s["value"]["state"] == "moving" {
                                state ^= state << 13;
                                state ^= state >> 7;
                                state ^= state << 17;
                                let side = if state % 2 == 0 {
                                    "instance"
                                } else {
                                    "movingTo"
                                };
                                println!("stress: move in flight {}", s["value"]);
                                if let Some(name) = s["value"][side].as_str() {
                                    victim = instances
                                        .iter()
                                        .find(|i| **i == name)
                                        .copied()
                                        .unwrap_or(victim);
                                }
                                break 'seek;
                            }
                        }
                        tokio::time::sleep(Duration::from_millis(20)).await;
                    }
                }
                let Some(old) = fleet.executor_pid(victim) else {
                    println!("stress: {victim} has no executor to kill");
                    continue;
                };
                let killed = Instant::now();
                println!("stress: kill {k}: {victim} pid {old}");
                kill_pid(old);
                let back = wait_for("the killed executor to run again", DEADLINE, || async {
                    fleet.executor_pid(victim).filter(|pid| *pid != old)
                })
                .await;
                done.push((old, back, killed.elapsed()));
            }
            done
        })
    });
    // STRESS_DIR_KILLS=n: the directory process (and with it the balancer) is SIGKILLed n times
    // and started again on its port.
    let dir_kills = env_count("STRESS_DIR_KILLS", 0);
    let dir_killer = (dir_kills > 0).then(|| {
        let fleet = fleet.clone();
        let uuids = uuids.clone();
        tokio::spawn(async move {
            let mut away = Vec::new();
            for k in 0..dir_kills {
                let until = Instant::now()
                    + Duration::from_secs(secs) * (k as u32 + 1) / (dir_kills as u32 + 1)
                    + Duration::from_millis(777);
                tokio::time::sleep_until(until.into()).await;
                if kill_moving {
                    // Kill it while a shard is moving: after the begin, before the finish.
                    let end = Instant::now() + Duration::from_secs(10);
                    'seek: while Instant::now() < end {
                        for u in &uuids {
                            let s = fleet.dir.shard(u).await;
                            if s["value"]["state"] == "moving" {
                                println!("stress: directory killed with {} moving", s["value"]);
                                break 'seek;
                            }
                        }
                    }
                }
                let fleet = fleet.clone();
                let took = tokio::task::spawn_blocking(move || fleet.dir.kill_and_restart())
                    .await
                    .unwrap();
                println!("stress: directory kill {k}: back after {took:?}");
                away.push(took);
            }
            away
        })
    });
    // STRESS_NODE_KILLS=n: the node agent process (not only its executors) is SIGKILLed n times,
    // alternating between the two nodes, and started again over the same folder after
    // STRESS_NODE_DOWN_MS (default 0; above the lease of 3000 the directory fails the node over).
    // STRESS_KILL_MOVING=1 aims the kill at the node of the source or target of a move in flight.
    let node_kills = env_count("STRESS_NODE_KILLS", 0);
    let node_down = Duration::from_millis(env_count("STRESS_NODE_DOWN_MS", 0) as u64);
    let node_killer = (node_kills > 0).then(|| {
        let fleet = fleet.clone();
        let uuids = uuids.clone();
        tokio::spawn(async move {
            let mut away = Vec::new();
            for k in 0..node_kills {
                let until = Instant::now()
                    + Duration::from_secs(secs) * (k as u32 + 1) / (node_kills as u32 + 1)
                    + Duration::from_millis(333);
                tokio::time::sleep_until(until.into()).await;
                let mut which = k % 2;
                if kill_moving {
                    let end = Instant::now() + Duration::from_secs(10);
                    'seek: while Instant::now() < end {
                        for u in &uuids {
                            let s = fleet.dir.shard(u).await;
                            if s["value"]["state"] == "moving" {
                                let side = if k % 2 == 0 { "instance" } else { "movingTo" };
                                if let Some(name) = s["value"][side].as_str() {
                                    which = usize::from(
                                        fleet.node_of(name).await.id != fleet.nodes[0].id,
                                    );
                                }
                                println!("stress: node killed with a move in flight {}", s["value"]);
                                break 'seek;
                            }
                        }
                        tokio::time::sleep(Duration::from_millis(20)).await;
                    }
                }
                let blocking = fleet.clone();
                let took = tokio::task::spawn_blocking(move || {
                    blocking.nodes[which].kill_and_restart(node_down)
                })
                .await
                .unwrap();
                // The outage the instances of that node see: until each answers through the
                // node's proxy again.
                let killed = Instant::now() - took;
                let mut served = Vec::new();
                for instance in instances {
                    let node = fleet.node_of(instance).await;
                    if node.id != fleet.nodes[which].id {
                        continue;
                    }
                    wait_for("an instance to answer after its node restarted", DEADLINE, || async {
                        let c = Client::open(&node.direct_url(instance), None).await.ok()?;
                        c.frame("perspective.all", json!({})).await.ok()?.get("result")?;
                        Some(())
                    })
                    .await;
                    served.push((instance, killed.elapsed()));
                }
                println!(
                    "stress: node kill {k}: n{which} listens again after {took:?}; instances answer after {served:?}"
                );
                away.push(took);
            }
            away
        })
    });
    let tasks: Vec<_> = (0..movers)
        .map(|m| {
            let (fleet, uuids, busy, moves, failures, totals) = (
                fleet.clone(),
                uuids.clone(),
                busy.clone(),
                moves.clone(),
                failures.clone(),
                totals.clone(),
            );
            tokio::spawn(async move {
                let mover = fleet.mover();
                let mut state =
                    0x9e37_79b9_7f4a_7c15u64 ^ (m as u64 + 1).wrapping_mul(0xbf58_476d_1ce4_e5b9);
                let mut next = move || {
                    state ^= state << 13;
                    state ^= state >> 7;
                    state ^= state << 17;
                    state
                };
                while Instant::now() < end {
                    let uuid = uuids[(next() % uuids.len() as u64) as usize].clone();
                    if !busy.lock().unwrap().insert(uuid.clone()) {
                        tokio::time::sleep(Duration::from_millis(20)).await;
                        continue;
                    }
                    let shard = fleet.dir.shard(&uuid).await;
                    let from = shard["value"]["instance"]
                        .as_str()
                        .unwrap_or("acme")
                        .to_string();
                    let to = loop {
                        let to = instances[(next() % 3) as usize];
                        if to != from {
                            break to;
                        }
                    };
                    let moved =
                        tokio::time::timeout(Duration::from_secs(150), mover.move_shard(&uuid, to))
                            .await
                            .unwrap_or_else(|_| {
                                Err(format!("move of {uuid} {from} -> {to} took over 150 s"))
                            });
                    match moved {
                        Ok(report) => {
                            moves.fetch_add(1, Ordering::Relaxed);
                            totals
                                .lock()
                                .unwrap()
                                .push((report.total_ms, report.held_ms));
                        }
                        Err(e) => failures.lock().unwrap().push(e),
                    }
                    busy.lock().unwrap().remove(&uuid);
                }
            })
        })
        .collect();
    for task in tasks {
        task.await.unwrap();
    }
    // With no movers the run lasts as long as the writers and the balancer are left to go.
    tokio::time::sleep_until(end.into()).await;
    if let Some(dir_killer) = dir_killer {
        dir_killer.await.unwrap();
    }
    if let Some(node_killer) = node_killer {
        node_killer.await.unwrap();
    }
    if let Some(killer) = killer {
        for (old, new, took) in killer.await.unwrap() {
            println!("stress: killed pid {old} (SIGKILL); pid {new} ran again after {took:?}");
        }
    }
    let mut all = Vec::new();
    for writer in writers {
        all.push(writer.finish().await);
    }
    eprintln!(
        "stress: movers done: {} moves, move failures {:?}",
        moves.load(Ordering::Relaxed),
        failures.lock().unwrap()
    );
    // The fleet after the run: the balancer's decisions, then every perspective placed (not
    // moving) and held by exactly the instance the directory names, on no other.
    if balancer_ms > 0 {
        let mut by_result: BTreeMap<String, usize> = BTreeMap::new();
        for d in fleet.dir.decisions() {
            let r = d["result"].as_str().unwrap_or("?");
            let r = r.split(':').next().unwrap_or(r).to_string();
            *by_result.entry(r).or_default() += 1;
        }
        println!("stress: balancer decisions {by_result:?}");
        for d in fleet
            .dir
            .decisions()
            .iter()
            .filter(|d| d["result"] != "none")
        {
            println!("stress: balancer {d}");
        }
    }
    // A move the last directory kill orphaned is ended by the balancer after its stale time:
    // the check waits for that, and for a move of the balancer's that is still under way.
    if balancer_ms > 0 {
        let until = Instant::now()
            + Duration::from_millis(env_count("STRESS_BAL_STALE", 3000) as u64 + 20_000);
        'settle: loop {
            let mut moving = false;
            for uuid in &uuids {
                moving |= fleet.dir.shard(uuid).await["value"]["state"] == "moving";
            }
            if !moving || Instant::now() > until {
                break 'settle;
            }
            tokio::time::sleep(Duration::from_millis(100)).await;
        }
    }
    let mover = fleet.mover();
    let mut held_on: BTreeMap<String, Vec<String>> = BTreeMap::new();
    for instance in instances {
        match mover.stats_of(instance).await {
            Ok(stats) => {
                for s in stats {
                    held_on
                        .entry(s.uuid)
                        .or_default()
                        .push(instance.to_string());
                }
            }
            Err(e) => println!("stress: INCONSISTENT: stats of {instance}: {e}"),
        }
    }
    {
        let events = member.events.lock().unwrap();
        let bytes: usize = events.iter().map(|e| e.to_string().len()).sum();
        let whole = events
            .iter()
            .filter(|e| e["type"] == "query-subscription-update" && e.get("result").is_some())
            .count();
        println!(
            "stress: the client kept {} events, {} MB as JSON, {whole} updates carry a whole result",
            events.len(),
            bytes / 1_000_000
        );
    }
    let mut inconsistent = 0;
    // Two owners of one instance: an executor process over its folder besides the node's.
    for instance in instances {
        let pids = fleet.executor_pids(instance);
        if pids.len() != 1 {
            inconsistent += 1;
            println!("stress: INCONSISTENT: {instance} has executors {pids:?}");
        }
    }
    for uuid in &uuids {
        let placed = fleet.dir.shard(uuid).await;
        let held = held_on.get(uuid).cloned().unwrap_or_default();
        let want = placed["value"]["instance"].as_str().unwrap_or("acme");
        // A shard a failover restored without is `lost`: the directory says so and no instance
        // holds it, which is consistent.
        let lost = placed["value"]["state"] == "lost" && held.is_empty();
        if !lost && (placed["value"]["state"] != "placed" || held != [want.to_string()]) {
            inconsistent += 1;
            println!(
                "stress: INCONSISTENT {uuid}: directory {} , held on {held:?}",
                placed["value"]
            );
        }
    }
    println!("stress: {inconsistent} perspectives unplaced, moving or held on the wrong instances");
    for (uuid, writes) in uuids.iter().zip(&all) {
        let placed = fleet.dir.shard(uuid).await;
        if !writes.failed.is_empty() || placed["value"]["state"] != "placed" {
            eprintln!(
                "stress: {uuid}: placement {} , {} failed writes, first {:?}",
                placed["value"],
                writes.failed.len(),
                writes.failed.first()
            );
        }
    }
    let mut lost = 0;
    let mut gone = 0;
    let mut doubled = 0;
    let mut failed_writes = 0;
    let mut acked = 0;
    let mut longest = 0.0f64;
    let mut waits = Vec::new();
    for (uuid, writes) in uuids.iter().zip(&all) {
        let Some(present) = member.written_if_present(uuid).await else {
            gone += 1;
            lost += writes.acked.len();
            acked += writes.acked.len();
            failed_writes += writes.failed.len();
            continue;
        };
        acked += writes.acked.len();
        failed_writes += writes.failed.len();
        lost += writes
            .acked
            .iter()
            .filter(|(n, _, _)| !present.contains_key(n))
            .count();
        doubled += present.values().filter(|c| **c > 1).count();
        for (n, c) in present.iter().filter(|(_, c)| **c > 1) {
            let position = uuids.iter().position(|u| u == uuid).unwrap_or(usize::MAX);
            let took = writes
                .acked
                .iter()
                .find(|(m, _, _)| m == n)
                .map(|(_, _, t)| *t);
            println!(
                "doubled: write {n} is on {uuid} {c} times (perspective #{position}, big: {}, acknowledged after {took:?})",
                position < big
            );
        }
        for (_, _, took) in &writes.acked {
            let ms = took.as_secs_f64() * 1000.0;
            longest = longest.max(ms);
            waits.push(ms);
        }
        for (n, e) in writes.failed.iter().take(2) {
            println!("failed write {n} on {uuid}: {e}");
        }
    }
    summary("stress: every write", waits);
    // Each subscription went on through the moves: no gap in its revisions, and it told of every
    // acknowledged write.
    let mut uncovered = 0;
    let mut gaps = 0;
    for (n, (first, writes)) in first_results.iter().zip(&all).enumerate() {
        let id = format!("sub-{n}");
        let until = Instant::now() + Duration::from_secs(20);
        loop {
            let mut told = written_in(std::slice::from_ref(first));
            told.extend(member.told(&id));
            if writes.acked.iter().all(|(w, _, _)| told.contains(w)) {
                break;
            }
            if Instant::now() >= until {
                uncovered += 1;
                break;
            }
            tokio::time::sleep(POLL).await;
        }
        let mut revision = first["revision"].as_u64().unwrap_or(0);
        for update in member.updates(&id) {
            let r = update["revision"].as_u64().unwrap_or(0);
            if r != revision + 1 {
                gaps += 1;
            }
            revision = r;
        }
    }
    println!("stress: {uncovered} subscriptions did not tell of every acknowledged write, {gaps} revision gaps");
    let totals = totals.lock().unwrap().clone();
    let held: Vec<f64> = totals.iter().map(|(_, h)| *h as f64).collect();
    let total: Vec<f64> = totals.iter().map(|(t, _)| *t as f64).collect();
    summary("stress: move total", total);
    summary("stress: move directory hold", held);
    let stats = gateway.shard_stats.as_ref().unwrap();
    println!(
        "stress: {} moves done, {} failed, {} writes acknowledged, {} failed, {} lost, {} doubled, \
         longest write {:.0} ms; gateway calls {} holds {} resubscribes {} dropped updates {} resent writes {} unsure writes {}; \
         member socket closed: {:?}",
        moves.load(Ordering::Relaxed),
        failures.lock().unwrap().len(),
        acked,
        failed_writes,
        lost,
        doubled,
        longest,
        stats.calls.load(Ordering::Relaxed),
        stats.holds.load(Ordering::Relaxed),
        stats.resubscribes.load(Ordering::Relaxed),
        stats.dropped_updates.load(Ordering::Relaxed),
        stats.resent_writes.load(Ordering::Relaxed),
        stats.unsure_writes.load(Ordering::Relaxed),
        member.closed.lock().unwrap()
    );
    println!("stress: {gone} perspectives are gone from the fleet");
    for failure in failures.lock().unwrap().iter().take(5) {
        println!("move failure: {failure}");
    }
    let _ = PathBuf::new();
    assert_eq!(inconsistent, 0, "the directory and the instances disagree");
    // A node away past the directory's lease (3000 ms) is failed over to its last snapshot:
    // the writes after it, and the shards that moved in after it, are gone by design.
    let failed_over = node_down > Duration::from_millis(3000);
    if !failed_over {
        assert_eq!(lost, 0, "acknowledged writes are gone");
    }
    assert_eq!(doubled, 0, "writes are on a perspective twice");
    if env_count("STRESS_KILL", 0) == 0 {
        if !failed_over {
            assert_eq!(uncovered, 0, "a subscription missed acknowledged writes");
        }
        assert_eq!(gaps, 0, "a subscription has a gap in its revisions");
    }
}

/// A large perspective moves under a write loop: the size of the archive, the move time, and
/// the wait the client sees. `LARGE_LINKS` sets the size (default 100000).
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
#[ignore = "a measurement: LARGE_LINKS; run by name"]
async fn a_large_shard_moves_under_load() {
    let links = env_count("LARGE_LINKS", 100_000);
    let fleet = Fleet::start(&["acme", "acme-b"]).await;
    let gateway = fleet.gateway(true).await;
    let member = Arc::new(
        Client::open(
            &format!(
                "ws://127.0.0.1:{}/api/v1/ws?token=member",
                gateway.addr.port()
            ),
            Some(format!("acme.{BASE_DOMAIN}")),
        )
        .await
        .unwrap(),
    );
    let p = member.create_perspective("large").await;
    let loading = Instant::now();
    member.load_links(&p, links).await;
    println!("large: {links} links loaded in {:?}", loading.elapsed());
    let writer = Writer::start(member.clone(), p.clone());
    tokio::time::sleep(Duration::from_millis(500)).await;
    let source_rss = PeakRss::start(fleet.executor_pid("acme").expect("the source runs"));
    let target_rss = PeakRss::start(fleet.executor_pid("acme-b").expect("the target runs"));
    // LARGE_MOVES moves in a row (default 1), to acme-b and back, one writer writing throughout;
    // each report is printed. The first failure ends the loop.
    let mover = fleet.mover();
    let mut reports = Vec::new();
    let mut report = Err("no move".to_string());
    for m in 0..env_count("LARGE_MOVES", 1) {
        let to = if m % 2 == 0 { "acme-b" } else { "acme" };
        report = mover.move_shard(&p, to).await;
        match &report {
            Ok(r) => {
                println!(
                    "large: move {m} to {to}: held {} ms, catch-ups {} ({} bytes), delta {} bytes, base {} bytes, prepare {} ms, export {} ms, import {} ms, release {} ms, total {} ms",
                    r.held_ms, r.catch_ups, r.catch_up_bytes, r.archive_bytes, r.base_bytes,
                    r.prepare_ms, r.export_ms, r.import_ms, r.release_ms, r.total_ms
                );
                reports.push(r.clone());
            }
            Err(_) => break,
        }
    }
    let report = report.map(|_| reports.len());
    let (source_kib, target_kib) = (source_rss.finish().await, target_rss.finish().await);
    println!(
        "large: peak RSS during the move: source {} MiB, target {} MiB",
        source_kib / 1024,
        target_kib / 1024
    );
    tokio::time::sleep(Duration::from_millis(500)).await;
    let writes = writer.finish().await;
    match &report {
        Ok(n) => println!("large: {n} moves done"),
        Err(e) => println!("large: the move failed: {e}"),
    }
    let longest = writes
        .acked
        .iter()
        .map(|(_, _, took)| took.as_secs_f64() * 1000.0)
        .fold(0.0, f64::max);
    let present = member.written(&p).await;
    let lost = writes
        .acked
        .iter()
        .filter(|(n, _, _)| !present.contains_key(n))
        .count();
    println!(
        "large: {} writes acknowledged, {} failed, {lost} lost; the longest write took {longest:.0} ms",
        writes.acked.len(),
        writes.failed.len()
    );
    let total = member
        .ok("perspective.queryLinks", json!({"uuid": p}))
        .await
        .as_array()
        .map_or(0, Vec::len);
    println!("large: {total} links on the perspective after the move");
    report.expect("the move");
    assert_eq!(lost, 0);
    assert!(present.values().all(|c| *c == 1), "no write is doubled");
    assert_eq!(total, links + present.len());
}

/// A shard whose archive is larger than one 16 MiB frame (the limit of the first design, which
/// sent the archive in one reply) moves in chunks, and the staging files are gone after.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_shard_larger_than_one_frame_moves_in_chunks() {
    // The base archive is 1.0 to 1.1 KB per link, and its size depends on when RocksDB
    // compacts (16.0 MB or 18.1 MB for 16,000 links on one machine): the count leaves a margin
    // over one frame (16 MiB) under either.
    let links = env_count("CHUNKED_LINKS", 24_000);
    let fleet = Fleet::start(&["acme", "acme-b"]).await;
    let gateway = fleet.gateway(true).await;
    let member = Client::open(
        &format!(
            "ws://127.0.0.1:{}/api/v1/ws?token=member",
            gateway.addr.port()
        ),
        Some(format!("acme.{BASE_DOMAIN}")),
    )
    .await
    .unwrap();
    let p = member.create_perspective("chunked").await;
    member.load_links(&p, links).await;
    member.write(&p, 0).await.unwrap();

    let report = fleet.mover().move_shard(&p, "acme-b").await.unwrap();
    assert!(
        report.base_bytes > 16 * 1024 * 1024,
        "the base must pass one frame to prove the chunks: {report:?}"
    );
    // When RocksDB compacts while the base travels it rewrites every table under a new name
    // (a delta of 17.4 MB for a base of 27.1 MB, in 3 runs of 25 before the catch-ups); the
    // catch-up carries them with the gate open, so the delta with the gate closed stays small.
    assert!(
        report.archive_bytes < report.base_bytes / 4,
        "the gate-closed delta is not the store: {report:?}"
    );
    let total = member
        .ok("perspective.queryLinks", json!({"uuid": p}))
        .await
        .as_array()
        .map_or(0, Vec::len);
    assert_eq!(total, links + 1, "every link arrived: {report:?}");
    println!("chunked: {report:?}");
    assert_eq!(
        member.written(&p).await,
        BTreeMap::from([(0, 1)]),
        "the write made before the move arrived, once: {report:?}"
    );
    for instance in ["acme", "acme-b"] {
        assert_eq!(
            fleet.staged_files(instance),
            Vec::<String>::new(),
            "{instance} keeps no staging file"
        );
    }
}

/// A move that fails in the import abandons cleanly: the source's staging file goes, its gate
/// opens, and the perspective takes writes where it was.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_failed_move_removes_its_staging_file_and_reopens_the_source() {
    let fleet = Fleet::start(&["acme", "acme-b"]).await;
    let gateway = fleet.gateway(true).await;
    let member = Client::open(
        &format!(
            "ws://127.0.0.1:{}/api/v1/ws?token=member",
            gateway.addr.port()
        ),
        Some(format!("acme.{BASE_DOMAIN}")),
    )
    .await
    .unwrap();
    let p = member.create_perspective("abandoned").await;
    member.write(&p, 0).await.unwrap();
    // A folder of that uuid on the target: the import refuses to merge.
    let blocker = fleet.data_folder("acme-b").join("perspectives").join(&p);
    std::fs::create_dir_all(&blocker).unwrap();

    let failed = fleet.mover().move_shard(&p, "acme-b").await.unwrap_err();
    assert!(failed.contains("never merges"), "{failed}");
    assert_eq!(fleet.staged_files("acme"), Vec::<String>::new());
    assert_eq!(fleet.staged_files("acme-b"), Vec::<String>::new());
    member.write(&p, 1).await.unwrap();
    assert_eq!(member.written(&p).await.len(), 2);
    let placed = fleet.dir.shard(&p).await;
    assert_eq!(placed["value"]["state"], "placed", "{placed}");
}

/// An executor killed between the directory's finish and the release comes back with the
/// perspective's row. The directory places the shard elsewhere, so the node agent has the
/// executor drop it when it starts.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_restarted_executor_drops_a_perspective_the_directory_places_elsewhere() {
    let fleet = Fleet::start(&["acme", "acme-b"]).await;
    let gateway = fleet.gateway(true).await;
    let member = Client::open(
        &format!(
            "ws://127.0.0.1:{}/api/v1/ws?token=member",
            gateway.addr.port()
        ),
        Some(format!("acme.{BASE_DOMAIN}")),
    )
    .await
    .unwrap();
    let p = member.create_perspective("left-behind").await;
    member.write(&p, 0).await.unwrap();
    let listed = |all: Value| -> BTreeSet<String> {
        all.as_array()
            .unwrap()
            .iter()
            .filter_map(|h| h["uuid"].as_str().map(str::to_string))
            .collect()
    };
    // The mover died after the finish: the directory places the shard on acme-b, and acme
    // still holds its row.
    let begun = fleet
        .dir
        .gateway(json!({"type": "beginShardMove", "perspective": p, "to": "acme-b"}))
        .await;
    let epoch = begun["value"]["epoch"].as_u64().expect("begun");
    let finished = fleet
        .dir
        .gateway(json!({"type": "finishShardMove", "perspective": p, "epoch": epoch}))
        .await;
    assert_eq!(finished["value"]["instance"], "acme-b", "{finished}");
    let home = Client::open(&fleet.node_of("acme").await.direct_url("acme"), None)
        .await
        .unwrap();
    assert!(listed(home.ok("perspective.all", json!({})).await).contains(&p));
    drop(home);

    let old = fleet
        .executor_pid("acme")
        .expect("the executor of acme runs");
    kill_pid(old);
    wait_for("the executor of acme to run again", DEADLINE, || async {
        fleet.executor_pid("acme").filter(|pid| *pid != old)
    })
    .await;
    let node = fleet.node_of("acme").await;
    wait_for(
        "acme to drop the perspective it does not hold",
        DEADLINE,
        || async {
            let home = Client::open(&node.direct_url("acme"), None).await.ok()?;
            let all = home.frame("perspective.all", json!({})).await.ok()?;
            all.get("result")
                .is_some_and(|r| !listed(r.clone()).contains(&p))
                .then_some(())
        },
    )
    .await;
}

/// The source is killed right after the directory finished the move: the mover repeats the
/// release until the node has the executor back, and the perspective moves back with the
/// target's latest data.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_shard_moves_back_after_its_source_was_killed_before_the_release() {
    let fleet = Arc::new(Fleet::start(&["acme", "acme-b"]).await);
    let gateway = fleet.gateway(true).await;
    let member = Client::open(
        &format!(
            "ws://127.0.0.1:{}/api/v1/ws?token=member",
            gateway.addr.port()
        ),
        Some(format!("acme.{BASE_DOMAIN}")),
    )
    .await
    .unwrap();
    let p = member.create_perspective("killed-source").await;
    for n in 0..3 {
        member.write(&p, n).await.unwrap();
    }
    let moving = {
        let (fleet, p) = (fleet.clone(), p.clone());
        tokio::spawn(async move { fleet.mover().move_shard(&p, "acme-b").await })
    };
    // As soon as the directory has the shard on acme-b, the source dies.
    wait_for("the shard to be placed on acme-b", DEADLINE, || async {
        let placed = fleet.dir.shard(&p).await;
        (placed["value"]["instance"] == "acme-b" && placed["value"]["state"] == "placed")
            .then_some(())
    })
    .await;
    if let Some(pid) = fleet.executor_pid("acme") {
        kill_pid(pid);
    }
    moving
        .await
        .unwrap()
        .expect("the move ends, release included");

    // A write on the target, then back.
    member.write(&p, 3).await.unwrap();
    fleet.mover().move_shard(&p, "acme").await.unwrap();
    let present = member.written(&p).await;
    assert_eq!(
        present.keys().copied().collect::<Vec<_>>(),
        vec![0, 1, 2, 3],
        "the perspective on acme is the target's latest"
    );
    assert!(present.values().all(|c| *c == 1), "no write is doubled");
    let placed = fleet.dir.shard(&p).await;
    assert_eq!(placed["value"]["instance"], "acme", "{placed}");
}

/// `perspective.queryLinks` of every link of a large perspective, asked of the executor through
/// its node's proxy and through the gateway: the reply is one frame of tens of MiB.
/// `LARGE_LINKS` sets the size (default 100000).
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
#[ignore = "a measurement: LARGE_LINKS; run by name"]
async fn a_query_of_every_link_of_a_large_perspective_replies() {
    let links = env_count("LARGE_LINKS", 100_000);
    let fleet = Fleet::start(&["acme"]).await;
    let gateway = fleet.gateway(true).await;
    let direct = Client::open(&fleet.node_of("acme").await.direct_url("acme"), None)
        .await
        .unwrap();
    let member = Client::open(
        &format!(
            "ws://127.0.0.1:{}/api/v1/ws?token=member",
            gateway.addr.port()
        ),
        Some(format!("acme.{BASE_DOMAIN}")),
    )
    .await
    .unwrap();
    let p = member.create_perspective("every-link").await;
    member.load_links(&p, links).await;
    for (route, client) in [("node proxy", &direct), ("gateway", &member)] {
        let began = Instant::now();
        let reply = client
            .frame("perspective.queryLinks", json!({"uuid": p}))
            .await;
        match reply {
            Ok(frame) => println!(
                "every-link: {route}: {} links in {:?}, {} bytes",
                frame["result"].as_array().map_or(0, Vec::len),
                began.elapsed(),
                frame.to_string().len()
            ),
            Err(e) => println!(
                "every-link: {route}: failed after {:?}: {e} (socket: {:?})",
                began.elapsed(),
                client.closed.lock().unwrap()
            ),
        }
    }
}

/// A shard left `moving` by a mover that died (the directory with its balancer killed in the
/// middle of a move) is taken back by the balancer once it has been `moving` for the stale
/// time; before, the row stayed `moving` for good and the balancer skipped every look.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn the_balancer_ends_a_move_whose_mover_died() {
    // A capacity this large keeps the balancer from moving anything itself.
    let fleet = Fleet::start_with(
        &["acme", "acme-b"],
        &[
            "--balancer-interval-ms",
            "200",
            "--balancer-capacity",
            "1000000000",
            "--balancer-stale-move-ms",
            "1500",
        ],
    )
    .await;
    let gateway = fleet.gateway(true).await;
    let member = Client::open(
        &format!(
            "ws://127.0.0.1:{}/api/v1/ws?token=member",
            gateway.addr.port()
        ),
        Some(format!("acme.{BASE_DOMAIN}")),
    )
    .await
    .unwrap();
    let p = member.create_perspective("orphan").await;
    // A mover begins the move and dies: only the directory row knows of it.
    let begun = fleet
        .dir
        .gateway(json!({"type": "beginShardMove", "perspective": p, "to": "acme-b"}))
        .await;
    assert_eq!(begun["value"]["state"], "moving", "{begun}");
    let deadline = Instant::now() + Duration::from_secs(30);
    loop {
        let shard = fleet.dir.shard(&p).await;
        if shard["value"]["state"] == "placed" {
            assert_eq!(shard["value"]["instance"], "acme", "{shard}");
            break;
        }
        assert!(
            Instant::now() < deadline,
            "the shard stayed moving: {shard}; decisions {:?}",
            fleet.dir.decisions()
        );
        tokio::time::sleep(Duration::from_millis(100)).await;
    }
    member
        .write(&p, 1)
        .await
        .expect("a write after the recovery");
}

/// A node that stays away past its lease has its instances failed over, each restored from its
/// newest snapshot. A shard that moved onto the instance after that snapshot is on no node: the
/// restored instance's start tells the directory, which marks the shard `lost`, and calls to it
/// answer `410` instead of a not-found that never ends. The perspective the snapshot holds is
/// served, and removing the lost one clears its record.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_shard_that_moved_in_after_the_snapshot_is_lost_when_its_instance_fails_over() {
    let fleet = Fleet::start(&["acme", "acme-b"]).await;
    let gateway = fleet.gateway(true).await;
    let url = format!(
        "ws://127.0.0.1:{}/api/v1/ws?token=member",
        gateway.addr.port()
    );
    let member = Client::open(&url, Some(format!("acme.{BASE_DOMAIN}")))
        .await
        .unwrap();
    let member_b = Client::open(&url, Some(format!("acme-b.{BASE_DOMAIN}")))
        .await
        .unwrap();
    let kept = member.create_perspective("in-the-snapshot").await;
    member.write(&kept, 0).await.unwrap();
    let arrived = member_b.create_perspective("after-the-snapshot").await;
    member_b.write(&arrived, 0).await.unwrap();

    // The move of the instance to the other node drains it: that snapshot holds `kept` only.
    let home = fleet.node_of("acme").await.id.clone();
    let other = if home == "n0" { "n1" } else { "n0" };
    let moved = fleet
        .dir
        .gateway(json!({"type": "moveTenant", "tenant": "acme", "to": other}))
        .await;
    assert_eq!(moved["type"], "moved", "{moved}");
    fleet.mover().move_shard(&arrived, "acme").await.unwrap();
    let placed = fleet.dir.shard(&arrived).await;
    assert_eq!(placed["value"]["instance"], "acme", "{placed}");
    assert_eq!(placed["value"]["state"], "placed", "{placed}");

    // The node of the instance goes away for good: past the lease the instance fails over to
    // the other node and is restored from the snapshot, which does not hold `arrived`.
    {
        let node = fleet.nodes.iter().find(|n| n.id == other).unwrap();
        let mut child = node.child.lock().unwrap();
        let _ = child.kill();
        let _ = child.wait();
    }
    wait_for("the shard to be marked lost", DEADLINE, || async {
        let shard = fleet.dir.shard(&arrived).await;
        (shard["value"]["state"] == "lost").then_some(())
    })
    .await;

    let frame = member_b
        .frame("perspective.queryLinks", json!({"uuid": arrived}))
        .await
        .unwrap();
    assert_eq!(frame["error"]["code"], 410, "{frame}");
    wait_for(
        "the snapshot's perspective to be served",
        DEADLINE,
        || async {
            let frame = member
                .frame("perspective.queryLinks", json!({"uuid": kept}))
                .await
                .ok()?;
            frame.get("error").is_none().then_some(())
        },
    )
    .await;
    assert_eq!(
        member
            .written(&kept)
            .await
            .keys()
            .copied()
            .collect::<Vec<_>>(),
        vec![0]
    );

    // Removing the lost perspective clears the record.
    assert_eq!(
        member_b
            .ok("perspective.remove", json!({"uuid": arrived}))
            .await,
        json!(true)
    );
    let gone = fleet.dir.shard(&arrived).await;
    assert_eq!(gone["type"], "notFound", "{gone}");
}
