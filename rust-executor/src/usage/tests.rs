//! The usage client against the platform's real billing Worker, run locally by
//! `scripts/usage-billing/billing-worker.mjs` (Miniflare, the engine of `wrangler dev
//! --local`, with the billing and the api Worker). Real processes, real sockets.
//!
//! Needs `PLATFORM_V2_DIR` (a checkout of the platform repo with `pnpm install` run) and
//! `node` 24 on the `PATH`. The tests that start the Worker are `#[ignore]`, so a plain
//! `cargo test` skips them. Run them with `cargo test -p ad4m-executor --lib usage:: -- --ignored`.

use std::path::Path;
use std::process::Stdio;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::Arc;
use std::time::Duration;

use serde_json::{json, Value};
use tokio::io::{AsyncBufReadExt, AsyncReadExt, AsyncWriteExt, BufReader};
use tokio::net::{TcpListener, TcpStream};
use tokio::process::{Child, Command};

use super::client::{sign, Sent};
use super::*;
use crate::hosting::meter::IntervalUsage;
use crate::node::supervisor::Backoff;

const DID: &str = "did:test:tenant-1";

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
    token: String,
    hmac: String,
    child: Option<Child>,
    http: reqwest::Client,
}

impl Worker {
    async fn start() -> Worker {
        let mut worker = Worker {
            state: tempfile::tempdir().unwrap(),
            port: free_port(),
            control: free_port(),
            token: secret(),
            hmac: secret(),
            child: None,
            http: reqwest::Client::new(),
        };
        worker.spawn().await;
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
            .env("SERVICE_TOKEN", &self.token)
            .env("SERVICE_HMAC_SECRET", &self.hmac)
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

    async fn seed(&self, grant_micro: u64, rates: Value) {
        let reply = self
            .http
            .post(format!("http://127.0.0.1:{}/seed", self.control))
            .json(&json!({
                "did": DID,
                "accountId": "acc-1",
                "grantMicro": grant_micro,
                "rates": rates,
            }))
            .send()
            .await
            .unwrap();
        assert!(reply.status().is_success(), "{:?}", reply.text().await);
    }

    async fn seed_all_ops(&self, grant_micro: u64) {
        self.seed(
            grant_micro,
            json!({"cpu.ms": 1, "storage.mb": 100, "link.write": 10, "ai.completion": 500, "query": 1}),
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
}

fn client(service_url: &str, token: &str, hmac: &str, dir: &Path) -> UsageClient {
    let settings = UsageSettings {
        service_url: service_url.to_string(),
        account_did: DID.to_string(),
        executor_id: None,
        interval: Duration::from_millis(200),
        token: token.into(),
        hmac_secret: hmac.into(),
        buffer_dir: dir.join("usage"),
        data_folder: dir.to_path_buf(),
    };
    UsageClient::new(settings).unwrap().with_backoff(Backoff {
        first: Duration::from_millis(50),
        max: Duration::from_millis(300),
    })
}

fn data_folder() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("data.bin"), vec![7u8; 4096]).unwrap();
    dir
}

fn some_usage() -> IntervalUsage {
    IntervalUsage {
        ai_runs: 2,
        link_writes: 40,
        queries: 300,
        cpu_ms: 1500,
        storage_bytes: 5 * 1024 * 1024 + 1,
    }
}

fn batches(ledger: &Value) -> Vec<String> {
    ledger["batches"]
        .as_array()
        .unwrap()
        .iter()
        .map(|b| b["batch_id"].as_str().unwrap().to_string())
        .collect()
}

/// A TCP relay in front of the Worker. With `drop_replies` set it passes a request to the
/// Worker, waits for the Worker's first reply byte, and closes the client's connection
/// without passing the reply on: the Worker has counted the batch, the executor never learns.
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

#[test]
fn the_signature_covers_timestamp_method_path_and_body() {
    let signature = sign("key", 1_700_000_000_000, "post", "/v1/internal/usage", "{}");
    assert!(signature.starts_with("v1="));
    assert_eq!(signature.len(), 3 + 64);
    assert_eq!(
        signature,
        sign("key", 1_700_000_000_000, "POST", "/v1/internal/usage", "{}")
    );
    assert_ne!(
        signature,
        sign("key", 1_700_000_000_001, "post", "/v1/internal/usage", "{}")
    );
    assert_ne!(
        signature,
        sign("key", 1_700_000_000_000, "post", "/v1/internal/admit", "{}")
    );
    assert_ne!(
        signature,
        sign(
            "key",
            1_700_000_000_000,
            "post",
            "/v1/internal/usage",
            "{ }"
        )
    );
    assert_ne!(
        signature,
        sign(
            "other",
            1_700_000_000_000,
            "post",
            "/v1/internal/usage",
            "{}"
        )
    );
}

#[test]
fn without_a_url_nothing_is_set_up_and_every_ai_call_is_admitted() {
    uninstall();
    let config = Ad4mConfig::unprepared();
    assert!(UsageSettings::from_config(&config).unwrap().is_none());
    start(&config);
    assert!(installed().is_none());
    let rt = tokio::runtime::Builder::new_current_thread()
        .build()
        .unwrap();
    assert_eq!(rt.block_on(admit_ai(Some("did:test:agent"))), Ok(()));
}

#[test]
fn a_url_without_the_account_or_a_secret_is_an_error_that_names_it() {
    let mut config = Ad4mConfig::unprepared();
    config.usage_service_url = Some("http://billing.test".into());
    let missing = |c: &Ad4mConfig| UsageSettings::from_config(c).err().unwrap();
    assert!(missing(&config).contains("account_did"));
    config.usage_account_did = Some(DID.into());
    assert!(missing(&config).contains("token"));
    config.usage_service_token = Some("t".into());
    assert!(missing(&config).contains("HMAC"));
    config.usage_hmac_secret = Some("h".into());
    let settings = UsageSettings::from_config(&config).unwrap().unwrap();
    assert_eq!(
        settings.interval,
        Duration::from_secs(DEFAULT_INTERVAL_SECS)
    );
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn a_duplicate_batch_counts_once() {
    let worker = Worker::start().await;
    worker.seed_all_ops(10_000_000).await;
    let dir = data_folder();
    let client = client(&worker.url(), &worker.token, &worker.hmac, dir.path());

    let batch = client
        .collect_usage(&some_usage(), 1_000, 61_000)
        .unwrap()
        .unwrap();
    assert_eq!(client.send(&batch).await, Sent::Done { duplicate: false });
    assert_eq!(client.send(&batch).await, Sent::Done { duplicate: true });

    let ledger = worker.ledger().await;
    assert_eq!(batches(&ledger), vec![batch.batch_id.clone()]);
    assert_eq!(ledger["usageEntries"].as_array().unwrap().len(), 1);
    // The ledger prices quantity x rate: 1500 cpu + 6 MiB x 100 + 40 x 10 + 2 x 500 + 300 x 1.
    assert_eq!(
        ledger["batches"][0]["computed_micro"],
        1500 + 600 + 400 + 1000 + 300
    );
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn an_op_without_a_rate_is_left_out_and_the_rest_counts_under_the_same_id() {
    let worker = Worker::start().await;
    worker
        .seed(
            10_000_000,
            json!({"cpu.ms": 1, "storage.mb": 100, "link.write": 10, "ai.completion": 500}),
        )
        .await;
    let dir = data_folder();
    let client = client(&worker.url(), &worker.token, &worker.hmac, dir.path());
    let batch = client
        .collect_usage(&some_usage(), 1_000, 61_000)
        .unwrap()
        .unwrap();
    assert!(batch.lines.iter().any(|l| l.op == "query"));

    let drain = client.drain().await;
    assert_eq!((drain.sent, drain.remaining, drain.blocked), (1, 0, None));
    let ledger = worker.ledger().await;
    assert_eq!(batches(&ledger), vec![batch.batch_id]);
    assert!(ledger["lines"]
        .as_array()
        .unwrap()
        .iter()
        .all(|l| l["op"] != "query"));
    // The next interval leaves the op out from the start.
    let next = client
        .collect_usage(&some_usage(), 61_000, 121_000)
        .unwrap()
        .unwrap();
    assert!(next.lines.iter().all(|l| l.op != "query"));
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn a_bad_signature_counts_nothing_and_the_batch_stays_in_the_buffer() {
    let worker = Worker::start().await;
    worker.seed_all_ops(10_000_000).await;
    let dir = data_folder();
    let client = client(&worker.url(), &worker.token, &secret(), dir.path());
    client.collect_usage(&some_usage(), 1_000, 61_000).unwrap();

    let drain = client.drain().await;
    assert_eq!((drain.sent, drain.remaining), (0, 1));
    assert!(drain.blocked.is_some());
    assert!(batches(&worker.ledger().await).is_empty());
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn a_crash_between_send_and_reply_leaves_one_ledger_entry_after_the_resend() {
    let worker = Worker::start().await;
    worker.seed_all_ops(10_000_000).await;
    let relay = Relay::start(worker.port).await;
    let dir = data_folder();

    // Executor run 1: the batch reaches the Worker, the reply never reaches the executor.
    relay.drop_replies.store(true, Ordering::SeqCst);
    let first = client(&relay.url(), &worker.token, &worker.hmac, dir.path());
    let batch = first
        .collect_usage(&some_usage(), 1_000, 61_000)
        .unwrap()
        .unwrap();
    let id = first.executor_id().to_string();
    let drain = first.drain().await;
    assert!(drain.blocked.is_some(), "{drain:?}");
    assert!(relay.dropped.load(Ordering::SeqCst) >= 1);
    assert_eq!(first.pending(), 1, "no reply: the batch stays on disk");
    assert_eq!(
        batches(&worker.ledger().await),
        vec![batch.batch_id.clone()]
    );
    drop(first); // the process is gone

    // Executor run 2: same data folder, the reply path works.
    relay.drop_replies.store(false, Ordering::SeqCst);
    let second = client(&relay.url(), &worker.token, &worker.hmac, dir.path());
    assert_eq!(second.executor_id(), id, "the executor id is kept on disk");
    let drain = second.drain().await;
    assert_eq!((drain.sent, drain.remaining, drain.blocked), (1, 0, None));

    let ledger = worker.ledger().await;
    assert_eq!(batches(&ledger), vec![batch.batch_id]);
    assert_eq!(ledger["usageEntries"].as_array().unwrap().len(), 1);
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn a_billing_service_that_is_down_loses_no_report() {
    let mut worker = Worker::start().await;
    worker.seed_all_ops(100_000_000).await;
    let dir = data_folder();
    let client = Arc::new(client(
        &worker.url(),
        &worker.token,
        &worker.hmac,
        dir.path(),
    ));

    // The report loop runs on its short interval; the Worker is up, then killed, then back.
    let run = tokio::spawn(client.clone().run());
    eventually("the first batches to reach the ledger", || async {
        batches(&worker.ledger().await).len() >= 2
    })
    .await;

    worker.kill().await;
    let before = client.issued();
    eventually("five batches to wait on disk", || async {
        client.pending() >= 5
    })
    .await;
    assert!(client.issued() >= before + 5);

    worker.spawn().await;
    eventually("the buffer to drain", || async { client.pending() <= 1 }).await;
    // Stop the loop, then send the one batch it may still hold.
    run.abort();
    let _ = run.await;
    eventually("the last batch", || async {
        client.drain().await.remaining == 0
    })
    .await;

    let ledger = worker.ledger().await;
    let ids = batches(&ledger);
    let unique: std::collections::BTreeSet<_> = ids.iter().collect();
    assert_eq!(ids.len(), unique.len(), "no batch twice");
    assert_eq!(
        ids.len() as u64,
        client.issued(),
        "every batch is in the ledger"
    );
    assert_eq!(
        ledger["usageEntries"].as_array().unwrap().len() as u64,
        client.issued(),
        "one ledger entry per batch"
    );
}

#[tokio::test]
#[ignore = "needs PLATFORM_V2_DIR: run with --ignored"]
async fn an_admit_denial_blocks_an_ai_call_and_not_a_free_call() {
    let worker = Worker::start().await;
    // 100 micro-units of credit; an AI call costs 500.
    worker.seed_all_ops(100).await;
    let dir = data_folder();
    let client = Arc::new(client(
        &worker.url(),
        &worker.token,
        &worker.hmac,
        dir.path(),
    ));
    install(client.clone());

    assert_eq!(
        admit_ai(Some("did:test:agent")).await,
        Err(Refused {
            reason: "insufficient-credits".into()
        })
    );
    assert_eq!(
        admit_ai(Some("did:test:agent"))
            .await
            .unwrap_err()
            .to_string(),
        "Insufficient compute credits"
    );
    // An action with no rate is free.
    assert_eq!(client.admit("link.write.free").await, AdmitOutcome::Allowed);
    // A caller that pays nothing is not asked.
    assert_eq!(admit_ai(None).await, Ok(()));
    uninstall();
}

#[tokio::test]
async fn an_unreachable_service_admits_the_call() {
    let dir = data_folder();
    let closed = free_port();
    let client = Arc::new(client(
        &format!("http://127.0.0.1:{closed}"),
        &secret(),
        &secret(),
        dir.path(),
    ));
    install(client.clone());
    assert_eq!(admit_ai(Some("did:test:agent")).await, Ok(()));
    assert!(matches!(
        client.admit(AI_ACTION).await,
        AdmitOutcome::Unavailable(_)
    ));
    uninstall();
}

/// The numbers the interface note quotes: the size of a report and the cost of reading the
/// meter. The test asserts the bounds the note promises.
#[test]
fn a_report_is_small_and_reading_the_meter_is_cheap() {
    let dir = data_folder();
    let settings = UsageSettings {
        service_url: "http://billing.test".into(),
        account_did: "did:scid:coasys:1:abcdefghijklmnopqrstuvwxyz0123456789".into(),
        executor_id: Some("exec-0123456789abcdef0123456789abcdef".into()),
        interval: Duration::from_secs(DEFAULT_INTERVAL_SECS),
        token: "t".into(),
        hmac_secret: "h".into(),
        buffer_dir: dir.path().join("usage"),
        data_folder: dir.path().to_path_buf(),
    };
    let client = UsageClient::new(settings).unwrap();
    let batch = client
        .collect_usage(&some_usage(), 1_798_000_000_000, 1_798_000_060_000)
        .unwrap()
        .unwrap();
    let bytes = serde_json::to_vec(&batch).unwrap().len();
    println!("USAGE-NUMBERS batch bytes (5 lines): {bytes}");
    assert!(bytes < 1024);

    let mut reader = crate::hosting::meter::IntervalReader::new(dir.path().to_path_buf());
    reader.take();
    let rounds = 2000;
    let started = std::time::Instant::now();
    for _ in 0..rounds {
        std::hint::black_box(reader.take());
    }
    let per_take = started.elapsed() / rounds;
    println!("USAGE-NUMBERS IntervalReader::take: {per_take:?} per interval");
    assert!(per_take < Duration::from_millis(1));

    // The first read measures the data folder; a folder of 5,000 files in 50 folders.
    let big = tempfile::tempdir().unwrap();
    for d in 0..50 {
        let sub = big.path().join(format!("d{d}"));
        std::fs::create_dir(&sub).unwrap();
        for f in 0..100 {
            std::fs::write(sub.join(format!("f{f}")), [1u8; 2048]).unwrap();
        }
    }
    let mut cold = crate::hosting::meter::IntervalReader::new(big.path().to_path_buf());
    let started = std::time::Instant::now();
    let first = cold.take();
    println!(
        "USAGE-NUMBERS first take with a data folder of 5,000 files: {:?} ({} bytes)",
        started.elapsed(),
        first.storage_bytes
    );
    assert!(first.storage_bytes >= 5_000 * 2048);

    let rounds = 2000;
    let started = std::time::Instant::now();
    for _ in 0..rounds {
        std::hint::black_box(client.lines_of(&some_usage()));
    }
    println!("USAGE-NUMBERS lines_of: {:?}", started.elapsed() / rounds);
}

#[test]
fn the_config_file_reaches_the_executor_config() {
    let file = crate::config_file::ExecutorConfigFile::parse(
        r#"{"usage": {"service_url": "https://billing.example", "account_did": "did:test:t",
            "interval_secs": 30, "executor_id": "exec-a"}}"#,
    )
    .unwrap();
    let secrets = crate::config_file::ExecutorSecrets::from_env(|name| match name {
        "AD4M_USAGE_SERVICE_TOKEN" => Some("tok".to_string()),
        "AD4M_USAGE_HMAC_SECRET" => Some("mac".to_string()),
        _ => None,
    })
    .unwrap();
    let config = file.to_ad4m_config(&secrets).unwrap();
    let settings = UsageSettings::from_config(&config).unwrap().unwrap();
    assert_eq!(settings.service_url, "https://billing.example");
    assert_eq!(settings.account_did, "did:test:t");
    assert_eq!(settings.interval, Duration::from_secs(30));
    assert_eq!(settings.executor_id.as_deref(), Some("exec-a"));
    assert!(settings.token.expose_for_compare("tok"));
    assert!(settings.hmac_secret.expose_for_compare("mac"));
    // The file may not hold a secret: an unknown key fails the parse.
    let err = crate::config_file::ExecutorConfigFile::parse(
        r#"{"usage": {"service_url": "https://b", "service_token": "x"}}"#,
    )
    .unwrap_err()
    .to_string();
    assert!(err.contains("service_token"), "{err}");
}
