//! The node agent (`rust_executor::node`, run as `ad4m-executor node`) against real processes:
//! the hosting backend, the node, and one executor child per tenant, over real sockets. The
//! tests drive the node through its control socket (`POST /node`) and talk to tenants through
//! its proxy (`/t/<tenant>/...`), as a placement layer and a client would.
//!
//! Numbers (wake time, RSS) are printed with `--nocapture`.
#![cfg(unix)]

use ad4m_client::types::LinkInput;
use ad4m_client::Ad4mClient;
use serde_json::{json, Value};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Stdio};
use std::time::{Duration, Instant};

const BACKEND_TOKEN: &str = "throwaway-backend-token";
const NODE_SECRET: &str = "throwaway-node-secret";
const CONTROL_TOKEN: &str = "throwaway-control-token";
const PASSPHRASE: &str = "throwaway-passphrase";
const EXECUTOR: &str = env!("CARGO_BIN_EXE_ad4m-executor");
const POLL: Duration = Duration::from_millis(100);
const DEADLINE: Duration = Duration::from_secs(180);

/// The hosting backend as a child process, ended when this drops.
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
        let deadline = Instant::now() + Duration::from_secs(60);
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
            assert!(
                Instant::now() < deadline,
                "the hosting backend did not listen"
            );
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

/// `ad4m-executor node` as a child process; SIGTERM ends it (it stops its tenants first).
struct Node {
    child: Child,
    control: u16,
    proxy: u16,
    data_root: PathBuf,
    http: reqwest::Client,
    _work: tempfile::TempDir,
}

impl Node {
    /// `executor_bin` is what tenants run (the node's own executor when `None`).
    fn start(backend: &Backend, idle: &str, extra: &[&str], executor_bin: Option<&Path>) -> Node {
        let work = tempfile::tempdir().unwrap();
        let data_root = work.path().join("tenants");
        let ports = work.path().join("ports.json");
        let mut cmd = Command::new(EXECUTOR);
        cmd.arg("node")
            .arg("--data-root")
            .arg(&data_root)
            .arg("--hosting-backend-url")
            .arg(format!("http://127.0.0.1:{}", backend.port))
            .args(["--idle", idle, "--sweep-secs", "1"])
            .arg("--ports-file")
            .arg(&ports)
            .args(extra);
        if let Some(bin) = executor_bin {
            cmd.arg("--executor-bin").arg(bin);
        }
        let child = cmd
            .env("INTERNAL_API_TOKEN", BACKEND_TOKEN)
            .env("AD4M_NODE_SECRET", NODE_SECRET)
            .env("AD4M_NODE_CONTROL_TOKEN", CONTROL_TOKEN)
            .env("AD4M_REAL_EXECUTOR", EXECUTOR)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::inherit())
            .spawn()
            .expect("start the node agent");
        let mut node = Node {
            child,
            control: 0,
            proxy: 0,
            data_root,
            http: reqwest::Client::new(),
            _work: work,
        };
        let deadline = Instant::now() + Duration::from_secs(60);
        loop {
            if let Some(status) = node.child.try_wait().unwrap() {
                panic!("the node agent exited with {status}");
            }
            if let Some(v) = std::fs::read_to_string(&ports)
                .ok()
                .and_then(|s| serde_json::from_str::<Value>(&s).ok())
            {
                node.control = v["control"].as_u64().unwrap() as u16;
                node.proxy = v["proxy"].as_u64().unwrap() as u16;
                return node;
            }
            assert!(Instant::now() < deadline, "the node agent did not listen");
            std::thread::sleep(POLL);
        }
    }

    /// One control call: the HTTP status and the JSON body.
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

    async fn ensure(&self, tenant: &str, epoch: u64) -> u16 {
        let (status, body) = self
            .call(json!({"type": "ensure", "tenant": tenant, "epoch": epoch}))
            .await;
        assert_eq!(status, 200, "ensure {tenant}: {body}");
        assert_eq!(body["type"], "ready", "{body}");
        body["apiPort"].as_u64().unwrap() as u16
    }

    async fn status(&self) -> Value {
        let (status, body) = self.call(json!({"type": "status"})).await;
        assert_eq!(status, 200, "{body}");
        body
    }

    async fn tenant(&self, tenant: &str) -> Value {
        self.status().await["tenants"]
            .as_array()
            .unwrap()
            .iter()
            .find(|t| t["tenant"] == tenant)
            .cloned()
            .unwrap_or(Value::Null)
    }

    /// Polls (every 100 ms) until the tenant's status row satisfies `done`.
    async fn wait_for(&self, tenant: &str, what: &str, done: impl Fn(&Value) -> bool) -> Value {
        let deadline = Instant::now() + DEADLINE;
        loop {
            let row = self.tenant(tenant).await;
            if done(&row) {
                return row;
            }
            assert!(
                Instant::now() < deadline,
                "{tenant}: waited for {what}, last row {row}"
            );
            tokio::time::sleep(POLL).await;
        }
    }

    fn proxy_url(&self, tenant: &str) -> String {
        format!("http://127.0.0.1:{}/t/{tenant}", self.proxy)
    }

    /// A client of the tenant through the proxy (this wakes a suspended tenant).
    async fn client(&self, tenant: &str) -> Ad4mClient {
        Ad4mClient::connect(self.proxy_url(tenant), admin_credential(tenant))
            .await
            .expect("connect through the proxy")
    }
}

impl Drop for Node {
    fn drop(&mut self) {
        let _ = Command::new("kill")
            .args(["-TERM", &self.child.id().to_string()])
            .status();
        let deadline = Instant::now() + Duration::from_secs(60);
        while Instant::now() < deadline {
            if matches!(self.child.try_wait(), Ok(Some(_))) {
                return;
            }
            std::thread::sleep(POLL);
        }
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

/// The operator credential the node gives a tenant.
fn admin_credential(tenant: &str) -> String {
    rust_executor::node::supervisor::tenant_admin_credential(NODE_SECRET, tenant)
}

/// A connected client whose agent is generated (first start) or unlocked (a wake: the passphrase
/// is not the node's to keep).
async fn ready(client: &Ad4mClient) -> String {
    let status = client.agent.status().await.unwrap();
    let status = if !status.is_initialized {
        client.agent.generate(PASSPHRASE.to_string()).await.unwrap()
    } else if !status.is_unlocked {
        client
            .agent
            .unlock(PASSPHRASE.to_string(), false)
            .await
            .unwrap()
    } else {
        status
    };
    assert!(status.is_unlocked, "agent status: {status:?}");
    client.agent.me().await.unwrap().did
}

async fn write_links(client: &Ad4mClient, uuid: &str, count: usize) {
    for i in 0..count {
        client
            .perspectives
            .add_link(
                uuid.to_string(),
                LinkInput {
                    source: format!("test://source/{i}"),
                    predicate: Some("test://knows".to_string()),
                    target: format!("test://target/{i}"),
                },
            )
            .await
            .unwrap();
    }
}

async fn link_count(client: &Ad4mClient, uuid: &str) -> usize {
    client
        .perspectives
        .query_links(uuid.to_string(), None, None, None, None, None, None)
        .await
        .unwrap()
        .len()
}

/// An HTTP GET through the proxy; the status line's code.
async fn proxy_get(node: &Node, tenant: &str, path: &str) -> u16 {
    reqwest::get(format!("{}{path}", node.proxy_url(tenant)))
        .await
        .expect("the proxy answers")
        .status()
        .as_u16()
}

fn is_phase(row: &Value, phase: &str) -> bool {
    row["phase"] == phase
}

#[tokio::test]
async fn an_idle_tenant_suspends_and_the_next_call_through_the_proxy_wakes_it() {
    let backend = Backend::start();
    let node = Node::start(&backend, "after:1", &[], None);
    node.ensure("acme", 1).await;

    let client = node.client("acme").await;
    let did = ready(&client).await;
    let uuid = client.perspectives.add("p".to_string()).await.unwrap().uuid;
    write_links(&client, &uuid, 5).await;
    let first_pid = node.tenant("acme").await["pid"].as_u64().unwrap();
    client.ws().close().await;
    drop(client);

    let suspended = node
        .wait_for("acme", "the idle suspend", |r| is_phase(r, "suspended"))
        .await;
    assert!(suspended["pid"].is_null() && suspended["apiPort"].is_null());
    assert!(
        std::fs::metadata(node.data_root.join("acme").join("ad4m_db.sqlite")).is_ok(),
        "a suspend keeps the local folder as the cache of its snapshot"
    );

    // The first byte wakes it: this plain request is answered by the woken executor.
    let t = Instant::now();
    assert_eq!(proxy_get(&node, "acme", "/health").await, 200);
    println!("NUMBERS wake_to_health_ms={}", t.elapsed().as_millis());
    let row = node.tenant("acme").await;
    assert!(is_phase(&row, "running"), "{row}");
    assert_ne!(row["pid"].as_u64().unwrap(), first_pid, "a new process");

    let client = node.client("acme").await;
    assert_eq!(ready(&client).await, did, "the same agent");
    assert_eq!(link_count(&client, &uuid).await, 5, "the data survived");
}

#[tokio::test]
async fn a_tenant_killed_with_a_signal_restarts() {
    let backend = Backend::start();
    let node = Node::start(&backend, "never", &[], None);
    node.ensure("acme", 1).await;
    let client = node.client("acme").await;
    let did = ready(&client).await;
    let uuid = client.perspectives.add("p".to_string()).await.unwrap().uuid;
    write_links(&client, &uuid, 3).await;
    client.ws().close().await;
    drop(client);

    let before = node.tenant("acme").await;
    let pid = before["pid"].as_u64().unwrap();
    let status = Command::new("kill")
        .args(["-KILL", &pid.to_string()])
        .status()
        .unwrap();
    assert!(status.success());

    let after = node
        .wait_for("acme", "the restart", |r| {
            is_phase(r, "running") && r["restarts"].as_u64().unwrap_or(0) >= 1
        })
        .await;
    assert_ne!(after["pid"].as_u64().unwrap(), pid);

    // The restarted executor answers, with its folder as the kill left it.
    assert_eq!(proxy_get(&node, "acme", "/health").await, 200);
    let client = node.client("acme").await;
    assert_eq!(ready(&client).await, did);
    assert_eq!(link_count(&client, &uuid).await, 3);
}

/// Whether this machine lets the node put a tenant in a memory-limited cgroup scope, and why not.
async fn cgroup_limit_unavailable() -> Option<String> {
    rust_executor::node::limits::Capability::probe()
        .await
        .cgroups
        .err()
}

#[tokio::test]
async fn a_tenant_over_its_memory_limit_is_stopped_and_another_tenant_is_not_hurt() {
    if let Some(why) = cgroup_limit_unavailable().await {
        panic!(
            "this machine cannot enforce a tenant memory limit, so the test cannot run: {why}. \
             (The node reports such limits as `not enforced`; it does not pretend.)"
        );
    }
    // `hog` runs the executor and, once it listens, a process that eats memory in the same
    // cgroup scope: the executor itself does not grow on demand. The limit is the real cgroup.
    let wrapper_dir = tempfile::tempdir().unwrap();
    let wrapper = wrapper_dir.path().join("tenant-executor.sh");
    std::fs::write(
        &wrapper,
        r#"#!/bin/sh
prev=""
for a in "$@"; do
  if [ "$prev" = "--app-data-path" ]; then dir="$a"; fi
  prev="$a"
done
if [ "$1" = run ]; then
  case "$dir" in
    */hog)
      ( while [ ! -s "$dir/executor-port" ]; do sleep 0.1; done; exec python3 -c "x = b'a' * (4 << 30); import time; time.sleep(600)" ) >/dev/null 2>&1 &
      ;;
  esac
fi
exec "$AD4M_REAL_EXECUTOR" "$@"
"#,
    )
    .unwrap();
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&wrapper, std::fs::Permissions::from_mode(0o755)).unwrap();
    }

    let backend = Backend::start();
    let node = Node::start(&backend, "never", &["--memory-mb", "2048"], Some(&wrapper));
    let status = node.status().await;
    assert!(
        status["limits"]["memory"].as_bool().unwrap_or(false),
        "the memory limit is enforced: {}",
        status["limits"]
    );

    node.ensure("calm", 1).await;
    let calm = node.client("calm").await;
    ready(&calm).await;
    node.ensure("hog", 1).await;

    let hog = node
        .wait_for("hog", "the memory limit to stop it", |r| {
            is_phase(r, "limited")
        })
        .await;
    assert!(
        hog["reason"].as_str().unwrap_or("").contains("memory"),
        "the reason names the limit: {hog}"
    );
    assert!(hog["pid"].is_null());

    // Another tenant was not hurt: it still runs, never restarted, and answers.
    let calm_row = node.tenant("calm").await;
    assert!(is_phase(&calm_row, "running"), "{calm_row}");
    assert_eq!(calm_row["restarts"], 0);
    assert!(calm.agent.status().await.unwrap().is_unlocked);
    // The limited tenant is refused through the proxy, not restarted by a client.
    assert_eq!(proxy_get(&node, "hog", "/health").await, 503);
    // The operator can start it again.
    assert!(is_phase(&node.tenant("hog").await, "limited"));
}

#[tokio::test]
async fn a_tenant_with_an_active_trigger_does_not_suspend() {
    let backend = Backend::start();
    let node = Node::start(&backend, "after-unless-triggers:1", &[], None);
    node.ensure("a-trigger", 1).await;
    node.ensure("z-plain", 1).await;

    // A granted notification is the trigger that outlives a connection.
    let client = node.client("a-trigger").await;
    ready(&client).await;
    let uuid = client.perspectives.add("p".to_string()).await.unwrap().uuid;
    let id: String = client
        .ws()
        .call(
            "runtime.createNotification",
            json!({
                "description": "a trigger",
                "appName": "test",
                "appUrl": "http://127.0.0.1:1",
                "trigger": "SELECT ?s WHERE { ?s ?p ?o }",
                "perspectiveIds": [uuid],
                "webhookUrl": "http://127.0.0.1:1/hook",
                "webhookAuth": "throwaway",
            }),
        )
        .await
        .unwrap();
    let granted: bool = client
        .ws()
        .call(
            "runtime.grantNotification",
            json!({"id": id, "granted": true}),
        )
        .await
        .unwrap();
    assert!(granted);
    client.ws().close().await;
    drop(client);
    let plain = node.client("z-plain").await;
    ready(&plain).await;
    plain.ws().close().await;
    drop(plain);

    // The plain tenant suspends; the idle check found the trigger on the other and kept it.
    node.wait_for("z-plain", "the idle suspend", |r| is_phase(r, "suspended"))
        .await;
    let held = node
        .wait_for("a-trigger", "the trigger to hold it", |r| {
            r["heldByTriggers"] == true || is_phase(r, "suspended")
        })
        .await;
    assert!(
        is_phase(&held, "running"),
        "suspended despite its trigger: {held}"
    );
    assert_eq!(proxy_get(&node, "a-trigger", "/health").await, 200);
}

#[tokio::test]
async fn a_request_with_a_stale_epoch_is_refused() {
    let backend = Backend::start();
    let node = Node::start(&backend, "never", &[], None);
    node.ensure("acme", 5).await;

    let (status, body) = node
        .call(json!({"type": "ensure", "tenant": "acme", "epoch": 4}))
        .await;
    assert_eq!(
        (status, body["kind"].as_str()),
        (409, Some("staleEpoch")),
        "{body}"
    );
    let (status, body) = node
        .call(json!({"type": "suspend", "tenant": "acme", "epoch": 3}))
        .await;
    assert_eq!(
        (status, body["kind"].as_str()),
        (409, Some("staleEpoch")),
        "{body}"
    );
    let (status, body) = node
        .call(json!({"type": "drain", "tenant": "acme", "epoch": 4}))
        .await;
    assert_eq!(
        (status, body["kind"].as_str()),
        (409, Some("staleEpoch")),
        "{body}"
    );
    // The refusals changed nothing.
    assert!(is_phase(&node.tenant("acme").await, "running"));

    // The same epoch and a higher one are accepted; a suspend at the held epoch answers with
    // the snapshot, and an ensure at a higher epoch wakes the tenant again.
    let (status, body) = node
        .call(json!({"type": "suspend", "tenant": "acme", "epoch": 5}))
        .await;
    assert_eq!(status, 200, "{body}");
    assert_eq!(body["type"], "suspended");
    assert_eq!(body["tenant"], "acme");
    node.ensure("acme", 6).await;
    let (status, body) = node
        .call(json!({"type": "ensure", "tenant": "acme", "epoch": 5}))
        .await;
    assert_eq!(
        (status, body["kind"].as_str()),
        (409, Some("staleEpoch")),
        "{body}"
    );

    // A wrong control token and a bad tenant name are refused too.
    let response = node
        .http
        .post(format!("http://127.0.0.1:{}/node", node.control))
        .bearer_auth("wrong")
        .json(&json!({"type": "status"}))
        .send()
        .await
        .unwrap();
    assert_eq!(response.status().as_u16(), 401);
    let (status, body) = node
        .call(json!({"type": "ensure", "tenant": "../x", "epoch": 1}))
        .await;
    assert_eq!(
        (status, body["kind"].as_str()),
        (400, Some("badTenantName")),
        "{body}"
    );
}

#[tokio::test]
async fn numbers_at_1_5_and_30_perspectives() {
    let backend = Backend::start();
    let node = Node::start(&backend, "after:1", &[], None);
    for count in [1usize, 5, 30] {
        let tenant = format!("t{count}");
        let t = Instant::now();
        node.ensure(&tenant, 1).await;
        let first_start = t.elapsed();
        let client = node.client(&tenant).await;
        ready(&client).await;
        for i in 0..count {
            let uuid = client
                .perspectives
                .add(format!("perspective-{i}"))
                .await
                .unwrap()
                .uuid;
            write_links(&client, &uuid, 20).await;
        }
        let resident = node.tenant(&tenant).await;
        let rss_resident_kb = resident["rssKb"].as_u64().unwrap();
        client.ws().close().await;
        drop(client);

        node.wait_for(&tenant, "the idle suspend", |r| is_phase(r, "suspended"))
            .await;
        let suspended = node.tenant(&tenant).await;
        assert!(
            suspended["rssKb"].is_null(),
            "a suspended tenant has no process"
        );

        let t = Instant::now();
        assert_eq!(proxy_get(&node, &tenant, "/health").await, 200);
        let wake_to_health = t.elapsed();
        let client = node.client(&tenant).await;
        let unlock = Instant::now();
        ready(&client).await;
        let unlock_ms = unlock.elapsed().as_millis();
        let wake_to_unlocked = t.elapsed();
        let woken = node.tenant(&tenant).await;
        let parts = &woken["lastStart"];
        let rss_woken_kb = woken["rssKb"].as_u64().unwrap();
        client.ws().close().await;
        drop(client);

        let log = node.data_root.join(&tenant).join("tenant-unit-child.log");
        println!(
            "NUMBERS perspectives={count} first_start_ms={} wake_to_health_ms={} wake_to_unlocked_ms={} unlock_ms={unlock_ms} wake_total_ms={} init_ms={} listen_ms={} perspectives_ms={} rss_resident_kb={rss_resident_kb} rss_after_wake_kb={rss_woken_kb} rss_suspended_kb=0 log={}",
            first_start.as_millis(),
            wake_to_health.as_millis(),
            wake_to_unlocked.as_millis(),
            woken["lastStartMs"],
            parts["initMs"],
            parts["listenMs"],
            parts["perspectivesMs"],
            log.display()
        );
        assert!(
            parts["listenMs"].as_u64().is_some() && woken["lastStartMs"].as_u64().is_some(),
            "the status carries the wake timings: {woken}"
        );
    }
}
