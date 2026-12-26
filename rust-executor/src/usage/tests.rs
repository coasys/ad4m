//! The billing sync against the platform's real billing Worker, run locally by
//! `scripts/usage-billing/billing-worker.mjs` (Miniflare, the engine of `wrangler dev
//! --local`, with the billing and the api Worker). Real processes, real sockets, a real
//! executor database file, and the executor's own `bill_compute`.
//!
//! Needs `PLATFORM_V2_DIR` (a checkout of the platform repo with `pnpm install` run) and
//! `node` 24 on the `PATH`. The tests that start the Worker are `#[ignore]`, so a plain
//! `cargo test` skips them. Run them with
//! `cargo test -p ad4m-executor --lib usage:: -- --ignored --test-threads=1`: they share the
//! executor's global database.

use std::path::{Path, PathBuf};
use std::process::Stdio;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::Arc;
use std::time::Duration;

use serde_json::{json, Value};
use tokio::io::{AsyncBufReadExt, AsyncReadExt, AsyncWriteExt, BufReader};
use tokio::net::{TcpListener, TcpStream};
use tokio::process::{Child, Command};

use super::*;
use crate::db::Ad4mDb;

const DID: &str = "did:test:tenant-1";
const ACCOUNT: &str = "acc-1";
/// The executor instance of [`ACCOUNT`] in the Worker's `hosted_executors` table.
const INSTANCE: &str = "acme-1";

fn kill_group(child: &Child) {
    if let Some(pid) = child.id() {
        // SAFETY: kill(2) on the process group of a child this test started.
        unsafe {
            libc::kill(-(pid as i32), libc::SIGKILL);
        }
    }
}

impl Drop for Worker {
    fn drop(&mut self) {
        if let Some(child) = &self.child {
            kill_group(child);
        }
    }
}

fn free_port() -> u16 {
    std::net::TcpListener::bind("127.0.0.1:0")
        .unwrap()
        .local_addr()
        .unwrap()
        .port()
}

fn secret() -> String {
    hex::encode(rand::random::<[u8; 24]>())
}

/// The billing Worker as a child process. Dropping it kills the process.
struct Worker {
    state: tempfile::TempDir,
    port: u16,
    control: u16,
    /// The Worker's `EXECUTOR_TOKEN_KEY`: a throwaway, the same for every start of one ledger.
    token_key: String,
    /// The instance token of [`INSTANCE`], minted by the harness script at the seed: the
    /// executor's `internal_api_token`.
    token: String,
    child: Option<Child>,
    http: reqwest::Client,
}

impl Worker {
    /// Starts the Worker with the account of [`DID`] seeded and no credits.
    async fn start() -> Worker {
        let mut worker = Worker {
            state: tempfile::tempdir().unwrap(),
            port: free_port(),
            control: free_port(),
            token_key: secret(),
            token: String::new(),
            child: None,
            http: reqwest::Client::new(),
        };
        worker.spawn().await;
        let seeded = worker
            .control_post(
                "seed",
                json!({"did": DID, "accountId": ACCOUNT, "instance": INSTANCE}),
            )
            .await;
        worker.token = seeded["token"].as_str().unwrap().to_string();
        worker
    }

    /// Starts the process (again) on the same ports and the same ledger files.
    async fn spawn(&mut self) {
        let platform = std::env::var("PLATFORM_V2_DIR")
            .expect("PLATFORM_V2_DIR must name a platform repo checkout with pnpm install run");
        let script = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../scripts/usage-billing/billing-worker.mjs");
        let mut child = Command::new("node")
            .arg(script)
            .args(["--platform", &platform])
            .arg("--state")
            .arg(self.state.path())
            .args(["--port", &self.port.to_string()])
            .args(["--control-port", &self.control.to_string()])
            .env("EXECUTOR_TOKEN_KEY", &self.token_key)
            .stdout(Stdio::piped())
            .stderr(Stdio::inherit())
            // Its own process group: Miniflare starts workerd as a child, and the whole group
            // must die when the test kills the service.
            .process_group(0)
            .spawn()
            .expect("node must be on the PATH");
        let mut lines = BufReader::new(child.stdout.take().unwrap()).lines();
        let ready = tokio::time::timeout(Duration::from_secs(90), async {
            while let Some(line) = lines.next_line().await.unwrap() {
                if line.trim() == "READY" {
                    return true;
                }
            }
            false
        })
        .await;
        assert!(
            matches!(ready, Ok(true)),
            "the billing Worker did not become ready"
        );
        // Keep draining the pipe so the child never blocks on it.
        tokio::spawn(async move { while let Ok(Some(_)) = lines.next_line().await {} });
        self.child = Some(child);
    }

    /// Kills the process and its children without a goodbye: the ledger files stay as they are.
    async fn kill(&mut self) {
        if let Some(mut child) = self.child.take() {
            kill_group(&child);
            let _ = child.wait().await;
        }
    }

    fn url(&self) -> String {
        format!("http://127.0.0.1:{}", self.port)
    }

    async fn control_post(&self, path: &str, body: Value) -> Value {
        let reply = self
            .http
            .post(format!("http://127.0.0.1:{}/{path}", self.control))
            .json(&body)
            .send()
            .await
            .unwrap();
        assert!(reply.status().is_success(), "{:?}", reply.text().await);
        reply.json().await.unwrap()
    }

    /// A top-up the platform made for the account.
    async fn grant(&self, micro: u64, key: &str) {
        self.control_post(
            "grant",
            json!({"accountId": ACCOUNT, "micro": micro, "key": key}),
        )
        .await;
    }

    /// A price on the platform's list, in force now.
    async fn rate(&self, name: &str, micro_per_unit: u64) {
        self.control_post(
            "rate",
            json!({"name": name, "micro_per_unit": micro_per_unit}),
        )
        .await;
    }

    async fn ledger(&self) -> Value {
        self.http
            .get(format!("http://127.0.0.1:{}/ledger", self.control))
            .send()
            .await
            .unwrap()
            .json()
            .await
            .unwrap()
    }

    /// The usage the ledger counted: `(entries, micro)`.
    async fn counted(&self) -> (usize, u64) {
        let ledger = self.ledger().await;
        let usage = ledger["usage"].as_array().unwrap();
        let micro = usage
            .iter()
            .map(|u| u["cost_micro"].as_u64().unwrap())
            .sum();
        (usage.len(), micro)
    }
}

/// The executor's database: a real file behind the global instance, as in a running executor.
struct Executor {
    dir: tempfile::TempDir,
}

impl Executor {
    /// A fresh database with the tenant's user and 10 credits, and free hosting off (a hosted
    /// tenant is billed).
    fn new() -> Executor {
        let executor = Executor {
            dir: tempfile::tempdir().unwrap(),
        };
        executor.open();
        {
            let guard = Ad4mDb::global_instance();
            let guard = guard.lock().unwrap();
            let db = guard.as_ref().unwrap();
            db.add_user(DID, None, None).unwrap();
            db.insert_tenant(&active_tenant("tenant-1", DID)).unwrap();
            db.set_agent_credits(DID, 10.0).unwrap();
            db.set_free_hosting_enabled(false).unwrap();
        }
        executor
    }

    fn path(&self) -> PathBuf {
        self.dir.path().join("ad4m.db")
    }

    fn open(&self) {
        Ad4mDb::init_global_instance(self.path().to_str().unwrap()).unwrap();
    }

    /// Closes the database, as a stopped executor does.
    fn close(&self) {
        *Ad4mDb::global_instance().lock().unwrap() = None;
    }

    /// A copy of the database file, as a backup holds it.
    fn backup(&self) -> PathBuf {
        self.close();
        let copy = self.dir.path().join("backup.db");
        std::fs::copy(self.path(), &copy).unwrap();
        self.open();
        copy
    }

    /// Puts a backup in place of the database: the log and `billing_sync.last_id` go back
    /// together.
    fn restore(&self, backup: &Path) {
        self.close();
        for suffix in ["-wal", "-shm"] {
            let _ = std::fs::remove_file(format!("{}{suffix}", self.path().display()));
        }
        std::fs::copy(backup, self.path()).unwrap();
        self.open();
    }

    /// One billed operation, through the executor's own billing.
    fn bill(&self, operation: &str, cost: f64, summary: &str) {
        crate::billing::bill_compute(DID, cost, operation, Some(summary)).unwrap();
    }

    fn credits(&self) -> f64 {
        db_backend().get_agent_credits(DID).unwrap()
    }

    fn last_id(&self) -> Option<String> {
        db_backend().get_setting(LAST_ID_SETTING).unwrap()
    }

    fn log_len(&self) -> usize {
        db_backend().compute_log_after(0, 10_000).unwrap().len()
    }
}

fn syncer(service_url: &str, token: &str) -> Syncer {
    Syncer::new(UsageSettings {
        service_url: service_url.to_string(),
        interval: Duration::from_millis(200),
        token: token.into(),
    })
    .unwrap()
    .with_backoff(Backoff {
        first: Duration::from_millis(50),
        max: Duration::from_millis(300),
    })
}

/// A tenant record in the state `active`, with `device_did` as its device key.
fn active_tenant(id: &str, device_did: &str) -> crate::db::TenantRow {
    crate::db::TenantRow {
        id: id.into(),
        did_scid: format!("did:scid:coasys:1:{id}"),
        device_key_name: Some(format!("key-{id}")),
        device_did: Some(device_did.into()),
        state: "active".into(),
        joined_via: r#"{"kind":"anyone"}"#.into(),
        created_at: 1,
        activated_at: Some(2),
        detached_at: None,
        pending_expires_at: None,
        moving_to: None,
    }
}

fn worker_syncer(worker: &Worker) -> Syncer {
    syncer(&worker.url(), &worker.token)
}

/// A TCP relay in front of the Worker. With `drop_replies` set it passes a request to the
/// Worker, waits for the Worker's first reply byte, and closes the client's connection
/// without passing the reply on: the Worker has counted the sync, the executor never learns.
struct Relay {
    port: u16,
    drop_replies: Arc<AtomicBool>,
    dropped: Arc<AtomicUsize>,
}

impl Relay {
    async fn start(upstream: u16) -> Relay {
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        let drop_replies = Arc::new(AtomicBool::new(false));
        let dropped = Arc::new(AtomicUsize::new(0));
        let (flag, count) = (drop_replies.clone(), dropped.clone());
        tokio::spawn(async move {
            loop {
                let Ok((mut client, _)) = listener.accept().await else {
                    return;
                };
                let (flag, count) = (flag.clone(), count.clone());
                tokio::spawn(async move {
                    let Ok(mut up) = TcpStream::connect(("127.0.0.1", upstream)).await else {
                        return;
                    };
                    let (mut cr, mut cw) = client.split();
                    let (mut ur, mut uw) = up.split();
                    let (mut a, mut b) = ([0u8; 8192], [0u8; 8192]);
                    loop {
                        tokio::select! {
                            n = cr.read(&mut a) => match n {
                                Ok(n) if n > 0 => {
                                    if uw.write_all(&a[..n]).await.is_err() {
                                        return;
                                    }
                                }
                                _ => return,
                            },
                            n = ur.read(&mut b) => match n {
                                Ok(n) if n > 0 => {
                                    if flag.load(Ordering::SeqCst) {
                                        count.fetch_add(1, Ordering::SeqCst);
                                        return;
                                    }
                                    if cw.write_all(&b[..n]).await.is_err() {
                                        return;
                                    }
                                }
                                _ => return,
                            },
                        }
                    }
                });
            }
        });
        Relay {
            port,
            drop_replies,
            dropped,
        }
    }

    fn url(&self) -> String {
        format!("http://127.0.0.1:{}", self.port)
    }
}

/// Polls every 50 ms until `check` is true.
async fn eventually<F: std::future::Future<Output = bool>>(
    what: &str,
    mut check: impl FnMut() -> F,
) {
    for _ in 0..600 {
        if check().await {
            return;
        }
        tokio::time::sleep(Duration::from_millis(50)).await;
    }
    panic!("gave up waiting for {what}");
}

fn row(id: i64, timestamp: &str, operation: &str, summary: Option<&str>) -> ComputeLogEntry {
    ComputeLogEntry {
        id,
        agent_did: DID.into(),
        email: None,
        timestamp: timestamp.into(),
        operation: operation.into(),
        summary: summary.map(String::from),
        cost: 0.25,
        credits_after: 9.0,
    }
}

#[test]
fn credits_become_the_nearest_micro_and_back() {
    assert_eq!(micro_of(0.0), 0);
    assert_eq!(micro_of(1.0), 1_000_000);
    assert_eq!(micro_of(0.1 + 0.2), 300_000);
    assert_eq!(micro_of(1.234_567_4), 1_234_567);
    assert_eq!(micro_of(1.234_567_6), 1_234_568);
    assert_eq!(micro_of(0.000_000_4), 0);
    assert_eq!(micro_of(0.000_000_6), 1);
    // Never negative, never a number that is not one; a huge amount saturates.
    assert_eq!(micro_of(-5.0), 0);
    assert_eq!(micro_of(f64::NAN), 0);
    assert_eq!(micro_of(f64::INFINITY), 0);
    assert_eq!(micro_of(1e30), u64::MAX);
    assert_eq!(credits_of(1_500_000), 1.5);
    assert_eq!(credits_of(micro_of(2.718_281)), 2.718_281);
}

#[test]
fn a_key_is_the_row_and_changes_with_any_part_of_it() {
    let base = row(7, "2026-12-01T10:00:00.123Z", "link.write", Some("a"));
    assert_eq!(entry_key(&base), entry_key(&base.clone()));
    assert!(entry_key(&base).starts_with("7-"));
    // After a restore the same id holds another row.
    for other in [
        row(8, "2026-12-01T10:00:00.123Z", "link.write", Some("a")),
        row(7, "2026-12-01T10:00:00.124Z", "link.write", Some("a")),
        row(7, "2026-12-01T10:00:00.123Z", "query", Some("a")),
        row(7, "2026-12-01T10:00:00.123Z", "link.write", Some("b")),
        row(7, "2026-12-01T10:00:00.123Z", "link.write", None),
        ComputeLogEntry {
            cost: 0.5,
            ..base.clone()
        },
        ComputeLogEntry {
            agent_did: "did:test:other".into(),
            ..base.clone()
        },
    ] {
        assert_ne!(entry_key(&base), entry_key(&other));
    }
    let entry = entry_of(&base);
    assert_eq!(entry.cost_micro, 250_000);
    assert_eq!(entry.at, 1_796_119_200_123);
}

#[test]
fn with_no_url_nothing_runs() {
    let config = Ad4mConfig::unprepared();
    assert!(UsageSettings::from_config(&config).unwrap().is_none());
    // `start` returns without a runtime: it would panic on `rt::spawn` if it tried to run.
    start(&config);
}

#[test]
fn a_url_without_the_executors_token_is_an_error_that_names_it() {
    let mut config = Ad4mConfig::unprepared();
    config.billing_url = Some("http://billing.test".into());
    let error = UsageSettings::from_config(&config).err().unwrap();
    assert!(error.contains("internal_api_token"), "{error}");
    // `start` logs it and runs nothing: it would panic on `rt::spawn` if it tried to run.
    start(&config);
    config.internal_api_token = Some("instance-token".into());
    let settings = UsageSettings::from_config(&config).unwrap().unwrap();
    assert_eq!(settings.token.expose(), "instance-token");
    assert_eq!(
        settings.interval,
        Duration::from_secs(DEFAULT_INTERVAL_SECS)
    );
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn billed_operations_reach_the_ledger_once() {
    let worker = Worker::start().await;
    let executor = Executor::new();
    executor.bill("link.write", 0.25, "a link");
    executor.bill("ai.completion", 1.5, "a chat");
    executor.bill("query", 0.000_001, "a query");
    let syncer = worker_syncer(&worker);

    let synced = syncer.sync_once().await.unwrap();
    assert_eq!((synced.sent, synced.counted, synced.duplicates), (3, 3, 0));
    assert_eq!(worker.counted().await, (3, 250_000 + 1_500_000 + 1));
    assert_eq!(executor.last_id().as_deref(), Some("3"));

    // Nothing new: nothing sent, nothing counted again.
    let synced = syncer.sync_once().await.unwrap();
    assert_eq!((synced.sent, synced.counted), (0, 0));
    assert_eq!(worker.counted().await.0, 3);

    // Billing stayed local: the balance is the executor's own, to the cent.
    assert!((executor.credits() - (10.0 - 0.25 - 1.5 - 0.000_001)).abs() < 1e-9);
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn a_resend_after_a_crash_between_send_and_reply_counts_once() {
    let worker = Worker::start().await;
    let executor = Executor::new();
    executor.bill("link.write", 0.25, "one");
    executor.bill("link.write", 0.25, "two");

    // The Worker counts the sync, the executor never sees the reply.
    let relay = Relay::start(worker.port).await;
    relay.drop_replies.store(true, Ordering::SeqCst);
    assert!(syncer(&relay.url(), &worker.token)
        .sync_once()
        .await
        .is_err());
    assert_eq!(relay.dropped.load(Ordering::SeqCst), 1);
    assert_eq!(worker.counted().await, (2, 500_000));
    assert_eq!(executor.last_id(), None, "no answer, so no progress");

    // The executor restarts (a new Syncer) and sends the same rows again.
    let synced = worker_syncer(&worker).sync_once().await.unwrap();
    assert_eq!((synced.sent, synced.counted, synced.duplicates), (2, 0, 2));
    assert_eq!(worker.counted().await, (2, 500_000));
    assert_eq!(executor.last_id().as_deref(), Some("2"));
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn a_restore_that_rewinds_the_log_does_not_lose_new_usage() {
    let worker = Worker::start().await;
    let executor = Executor::new();
    let syncer = worker_syncer(&worker);

    executor.bill("link.write", 0.25, "before backup 1");
    executor.bill("link.write", 0.25, "before backup 2");
    syncer.sync_once().await.unwrap();
    let backup = executor.backup();

    executor.bill("link.write", 0.5, "lost 3");
    executor.bill("link.write", 0.5, "lost 4");
    let synced = syncer.sync_once().await.unwrap();
    assert_eq!(synced.counted, 2);
    assert_eq!(executor.last_id().as_deref(), Some("4"));

    // The failover: the log and `last_id` go back to the backup together.
    executor.restore(&backup);
    assert_eq!(executor.log_len(), 2);
    assert_eq!(executor.last_id().as_deref(), Some("2"));

    // New usage reuses the ids 3 and 4 with other content.
    executor.bill("ai.completion", 2.0, "after restore 3");
    executor.bill("query", 0.125, "after restore 4");
    let rows = db_backend().compute_log_after(2, 10).unwrap();
    assert_eq!(rows.iter().map(|r| r.id).collect::<Vec<_>>(), [3, 4]);
    let synced = syncer.sync_once().await.unwrap();
    assert_eq!((synced.sent, synced.counted, synced.duplicates), (2, 2, 0));
    assert_eq!(
        worker.counted().await,
        (6, 250_000 * 2 + 500_000 * 2 + 2_000_000 + 125_000)
    );
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn a_grant_made_on_the_platform_reaches_the_balance_once() {
    let worker = Worker::start().await;
    let executor = Executor::new();
    worker.grant(5_000_000, "topup-1").await;
    let syncer = worker_syncer(&worker);

    let synced = syncer.sync_once().await.unwrap();
    assert_eq!(synced.grants_applied, 1);
    assert_eq!(executor.credits(), 15.0);
    // The grant is a settlement of the network `platform`, like a Unyt payment's.
    let settlement = db_backend()
        .get_unyt_settlement(&grant_settlement_id(1))
        .unwrap()
        .expect("the grant has a settlement row");
    assert_eq!(settlement.id, "platform:1");
    assert_eq!(settlement.network_id, "platform");
    assert_eq!(settlement.status, "settled");
    // The old parallel record is gone.
    assert_eq!(
        db_backend().get_setting("billing_sync.grant.1").unwrap(),
        None
    );

    // The ack goes with the next request, and the grant is not sent again.
    let synced = syncer.sync_once().await.unwrap();
    assert_eq!(synced.grants_applied, 0);
    assert_eq!(executor.credits(), 15.0);

    // An executor that restarted before the ack gets the grant again and applies it once.
    let restarted = worker_syncer(&worker);
    let synced = restarted.sync_once().await.unwrap();
    assert_eq!(synced.grants_applied, 0);
    assert_eq!(executor.credits(), 15.0);

    // A second top-up is a second grant.
    worker.grant(250_000, "topup-2").await;
    assert_eq!(restarted.sync_once().await.unwrap().grants_applied, 1);
    assert_eq!(executor.credits(), 15.25);
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn usage_above_the_balance_is_counted_in_full() {
    let worker = Worker::start().await;
    let executor = Executor::new();
    worker.grant(1_000_000, "small").await;
    executor.bill("ai.completion", 3.0, "more than the platform holds");
    let synced = worker_syncer(&worker).sync_once().await.unwrap();
    assert_eq!(synced.counted, 1);
    assert_eq!(worker.counted().await, (1, 3_000_000));
    assert_eq!(synced.balance_micro, 0);
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn a_bad_token_counts_nothing_and_loses_nothing() {
    let worker = Worker::start().await;
    let executor = Executor::new();
    executor.bill("link.write", 0.25, "one");

    let wrong_token = syncer(&worker.url(), &secret());
    let error = wrong_token.sync_once().await.unwrap_err().to_string();
    assert!(error.contains("401"), "{error}");
    assert_eq!(worker.counted().await.0, 0);
    assert_eq!(executor.last_id(), None);

    // The right token sends what waited.
    let synced = worker_syncer(&worker).sync_once().await.unwrap();
    assert_eq!(synced.counted, 1);
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn the_service_down_loses_nothing() {
    let mut worker = Worker::start().await;
    let executor = Executor::new();
    let syncer = Arc::new(worker_syncer(&worker));
    tokio::spawn(syncer.clone().run());

    executor.bill("link.write", 0.25, "while up");
    eventually("the first row in the ledger", || async {
        worker.counted().await.0 == 1
    })
    .await;

    worker.kill().await;
    executor.bill("link.write", 0.25, "while down 1");
    executor.bill("query", 0.5, "while down 2");
    // The executor goes on billing locally, with no service.
    assert!((executor.credits() - 9.0).abs() < 1e-9);
    // The loop tries and fails; nothing leaves the log.
    assert!(syncer.sync_once().await.is_err());
    assert_eq!(executor.last_id().as_deref(), Some("1"));

    worker.spawn().await;
    eventually("the rows of the outage in the ledger", || async {
        worker.counted().await == (3, 1_000_000)
    })
    .await;
    assert_eq!(executor.last_id().as_deref(), Some("3"));
}

/// A one-request platform: answers the first request it gets with `reply` and returns what
/// the executor sent, as the raw request text (head and body).
async fn answer_once(reply: Value) -> (String, tokio::task::JoinHandle<String>) {
    let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
    let url = format!("http://{}", listener.local_addr().unwrap());
    let served = tokio::spawn(async move {
        let (mut stream, _) = listener.accept().await.unwrap();
        let mut request = Vec::new();
        let mut chunk = [0u8; 4096];
        loop {
            let n = stream.read(&mut chunk).await.unwrap();
            request.extend_from_slice(&chunk[..n]);
            let text = String::from_utf8_lossy(&request).to_string();
            if let Some((head, body)) = text.split_once("\r\n\r\n") {
                let length = head
                    .lines()
                    .find_map(|l| {
                        l.to_ascii_lowercase()
                            .strip_prefix("content-length:")
                            .map(|v| v.trim().parse::<usize>().unwrap())
                    })
                    .unwrap_or(0);
                if body.len() >= length {
                    break;
                }
            }
            assert!(n > 0, "the request ended before its body");
        }
        let body = reply.to_string();
        let response = format!(
            "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
            body.len()
        );
        stream.write_all(response.as_bytes()).await.unwrap();
        String::from_utf8_lossy(&request).to_string()
    });
    (url, served)
}

fn ok_reply(grants: Value) -> Value {
    json!({"status": "ok", "counted": 0, "duplicates": 0, "balance_micro": 0, "grants": grants})
}

#[tokio::test]
async fn a_grant_credits_the_hosted_user_and_not_a_did_from_config() {
    let executor = Executor::new();
    // A second user, as a config-named account DID would have been: it gets nothing.
    db_backend()
        .add_user("did:test:person", None, None)
        .unwrap();
    db_backend()
        .set_agent_credits("did:test:person", 1.0)
        .unwrap();
    let (url, served) = answer_once(ok_reply(json!([{"id": 7, "micro": 5_000_000}]))).await;

    let synced = syncer(&url, "instance-token").sync_once().await.unwrap();

    assert_eq!(synced.grants_applied, 1);
    assert_eq!(executor.credits(), 15.0);
    assert_eq!(
        db_backend().get_agent_credits("did:test:person").unwrap(),
        1.0
    );
    let _ = served.await.unwrap();
}

#[tokio::test]
async fn the_request_carries_the_instance_token_and_no_account_or_signature() {
    let executor = Executor::new();
    executor.bill("link.write", 0.25, "a link");
    let (url, served) = answer_once(ok_reply(json!([]))).await;

    syncer(&url, "instance-token").sync_once().await.unwrap();

    let request = served.await.unwrap();
    let lower = request.to_ascii_lowercase();
    assert!(request.starts_with("POST /v1/internal/usage "), "{request}");
    assert!(
        lower.contains("authorization: bearer instance-token\r\n"),
        "{request}"
    );
    assert!(!lower.contains("x-coasys-"), "{request}");
    let body: Value = serde_json::from_str(request.split_once("\r\n\r\n").unwrap().1).unwrap();
    assert_eq!(
        body.as_object().unwrap().keys().collect::<Vec<_>>(),
        ["entries"]
    );
    let entry = &body["entries"][0];
    assert_eq!(entry["cost_micro"], 250_000);
    // The key holds the row and a hash: no DID.
    assert!(!entry["key"].as_str().unwrap().contains("did:"));
}

#[tokio::test]
async fn a_grant_with_no_single_hosted_user_fails_and_credits_nobody() {
    let executor = Executor::new();
    let grant = json!([{"id": 8, "micro": 1_000_000}]);

    // Two active tenants: no single user.
    db_backend()
        .add_user("did:test:second", None, None)
        .unwrap();
    db_backend()
        .insert_tenant(&active_tenant("tenant-2", "did:test:second"))
        .unwrap();
    let (url, served) = answer_once(ok_reply(grant.clone())).await;
    let error = syncer(&url, "t").sync_once().await.unwrap_err().to_string();
    served.await.unwrap();
    assert!(error.contains("more than one"), "{error}");
    assert_eq!(executor.credits(), 10.0);
    assert_eq!(
        db_backend().get_agent_credits("did:test:second").unwrap(),
        0.0
    );
}

#[tokio::test]
async fn a_grant_with_no_hosted_user_fails_and_credits_nobody() {
    let executor = Executor::new();
    let mut gone = active_tenant("tenant-1", DID);
    gone.state = "detached".into();
    let transitioned = db_backend()
        .transition_tenant("tenant-1", &["active"], &gone)
        .unwrap();
    assert!(transitioned);
    let (url, served) = answer_once(ok_reply(json!([{"id": 9, "micro": 1_000_000}]))).await;
    let error = syncer(&url, "t").sync_once().await.unwrap_err().to_string();
    served.await.unwrap();
    assert!(error.contains("no active hosted user"), "{error}");
    assert_eq!(executor.credits(), 10.0);
}

fn ok_reply_with_rates(rates: Value) -> Value {
    let mut reply = ok_reply(json!([]));
    reply["rates"] = rates;
    reply
}

fn host_rates() -> Vec<(String, f64)> {
    let mut rates = db_backend().get_host_rates().unwrap();
    rates.sort_by(|a, b| a.0.cmp(&b.0));
    rates
}

#[tokio::test]
async fn the_rates_of_a_reply_become_the_host_rates() {
    let _executor = Executor::new();
    db_backend()
        .set_host_rates(&[("stale".to_string(), 9.0), ("model-a".to_string(), 9.0)])
        .unwrap();
    let (url, served) = answer_once(ok_reply_with_rates(json!([
        {"name": "link write", "micro_per_unit": 250_000},
        {"name": "model-a", "micro_per_unit": 1_500},
    ])))
    .await;

    syncer(&url, "instance-token").sync_once().await.unwrap();

    // The list replaces the table: `stale` has no price any more, `model-a` has the new one.
    assert_eq!(
        host_rates(),
        vec![
            ("link write".to_string(), 0.25),
            ("model-a".to_string(), 0.0015)
        ]
    );
    let _ = served.await.unwrap();
}

#[tokio::test]
async fn a_reply_without_rates_leaves_the_host_rates() {
    let _executor = Executor::new();
    db_backend()
        .set_host_rates(&[("model-a".to_string(), 0.5)])
        .unwrap();
    // An older service sends no `rates`; a service with no price yet sends an empty list.
    for reply in [ok_reply(json!([])), ok_reply_with_rates(json!([]))] {
        let (url, served) = answer_once(reply).await;
        syncer(&url, "instance-token").sync_once().await.unwrap();
        let _ = served.await.unwrap();
        assert_eq!(host_rates(), vec![("model-a".to_string(), 0.5)]);
    }
}

#[tokio::test]
async fn a_failed_sync_changes_no_rate() {
    let executor = Executor::new();
    executor.bill("ai_prompt", 1.0, "row");
    db_backend()
        .set_host_rates(&[("model-a".to_string(), 0.5)])
        .unwrap();
    // A refusal, and an ok reply the executor cannot read: neither moves a rate.
    for reply in [
        json!({"status": "refused", "reason": "unknown-instance"}),
        json!({"status": "ok", "rates": [{"name": "model-a", "micro_per_unit": 1}]}),
    ] {
        let (url, served) = answer_once(reply).await;
        assert!(syncer(&url, "instance-token").sync_once().await.is_err());
        let _ = served.await.unwrap();
        assert_eq!(host_rates(), vec![("model-a".to_string(), 0.5)]);
        assert_eq!(executor.last_id(), None);
    }
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn the_price_list_of_the_platform_reaches_the_host_rates() {
    let worker = Worker::start().await;
    let _executor = Executor::new();
    worker.rate("model-a", 1_500).await;
    worker.rate("link write", 250_000).await;

    worker_syncer(&worker).sync_once().await.unwrap();

    assert_eq!(
        host_rates(),
        vec![
            ("link write".to_string(), 0.25),
            ("model-a".to_string(), 0.0015)
        ]
    );
}
