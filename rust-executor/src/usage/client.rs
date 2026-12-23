//! The client of the billing service: signed calls, a disk buffer of unsent batches, retries.
//!
//! **Signature.** Every call carries `Authorization: Bearer <service token>`,
//! `X-Coasys-Timestamp: <ms>` and `X-Coasys-Signature: v1=<hex HMAC-SHA256>`. The HMAC covers
//! `timestamp \n METHOD \n path \n raw body` (the platform's `service-auth.ts`).
//!
//! **Idempotency.** A batch gets its `batchId` (`<account did>:<interval start ms>:<seq>`)
//! when it is made, and the batch goes to disk with that id before any send. The id never
//! changes: a resend after a crash, a lost reply or a restart is the same batch, and the
//! ledger counts it once and answers `duplicate`.
//!
//! **Buffer.** `<data folder>/usage/pending/<interval start>-<seq>.json`, one file per batch,
//! sent oldest first, deleted only after the service answered `counted` or `duplicate`. A
//! batch the service refuses for good (`invalid-batch`) moves to `rejected/`. A buffer of more
//! than [`MAX_PENDING`] batches drops the oldest, with an error in the log.
//!
//! **Retries.** A failed send (no connection, a 5xx, 401, `insufficient-credits`,
//! `unknown-account`) stops the drain, and the next try comes after [`Backoff::delay`]
//! (1 s, doubling, at most 60 s), or at the next interval, whichever is first. A refusal
//! `unknown-op: <op>` drops that op's lines from the batch (the ledger has no rate for it) and
//! sends the rest under the same id.

use std::collections::HashSet;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Mutex;
use std::time::Duration;

use anyhow::{Context, Result};
use hmac::{Hmac, Mac};
use sha2::Sha256;

use super::{
    AdmitQuery, AdmitReply, UsageBatch, UsageLine, UsageReply, UsageSettings, ADMIT_PATH,
    AI_ACTION, USAGE_PATH,
};
use crate::hosting::meter::{IntervalReader, IntervalUsage};
use crate::node::supervisor::Backoff;

/// The most batches the buffer holds (about a week at the default interval).
pub const MAX_PENDING: usize = 10_080;
const BYTES_PER_MIB: u64 = 1024 * 1024;
const USAGE_TIMEOUT: Duration = Duration::from_secs(15);
const ADMIT_TIMEOUT: Duration = Duration::from_secs(3);
/// After an admit call fails to reach the service, the next calls skip it for this long.
const ADMIT_BLACKOUT: Duration = Duration::from_secs(10);

/// The text of the `X-Coasys-Signature` header for one request.
pub fn sign(secret: &str, timestamp_ms: u64, method: &str, path: &str, body: &str) -> String {
    let mut mac =
        Hmac::<Sha256>::new_from_slice(secret.as_bytes()).expect("HMAC takes a key of any length");
    mac.update(
        format!(
            "{timestamp_ms}\n{}\n{path}\n{body}",
            method.to_ascii_uppercase()
        )
        .as_bytes(),
    );
    format!("v1={}", hex::encode(mac.finalize().into_bytes()))
}

fn now_ms() -> u64 {
    crate::metrics::now_unix_ms()
}

/// What happened to one batch.
#[derive(Debug, PartialEq, Eq)]
pub(super) enum Sent {
    /// `counted` or `duplicate`: the ledger has the batch.
    Done { duplicate: bool },
    /// The ledger has no rate for this op: drop its lines and send again.
    StripOp(String),
    /// The service will never take this batch.
    Rejected(String),
    /// Try again later.
    Retry(String),
}

/// What one pass over the buffer did.
#[derive(Debug, PartialEq, Eq)]
pub struct Drain {
    /// Batches the ledger took (or already had) in this pass.
    pub sent: usize,
    /// Batches still on disk.
    pub remaining: usize,
    /// Why the pass stopped early; `None` when the buffer is empty.
    pub blocked: Option<String>,
}

/// The answer to an admit question.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AdmitOutcome {
    Allowed,
    /// The service refused; the reason is its own (`insufficient-credits`, ...).
    Denied(String),
    /// No answer: the service is down, or refused the call itself. The caller allows.
    Unavailable(String),
}

/// The disk buffer. One JSON file per batch.
struct Buffer {
    pending: PathBuf,
    rejected: PathBuf,
    state: PathBuf,
}

impl Buffer {
    fn open(dir: &Path) -> Result<Self> {
        let buffer = Buffer {
            pending: dir.join("pending"),
            rejected: dir.join("rejected"),
            state: dir.join("state.json"),
        };
        std::fs::create_dir_all(&buffer.pending)?;
        std::fs::create_dir_all(&buffer.rejected)?;
        Ok(buffer)
    }

    /// Writes `bytes` to `path` so a reader sees all of it or none of it.
    fn write_atomic(path: &Path, bytes: &[u8]) -> Result<()> {
        let tmp = path.with_extension("tmp");
        std::fs::write(&tmp, bytes)?;
        std::fs::rename(&tmp, path)?;
        Ok(())
    }

    fn next_seq(&self) -> u64 {
        std::fs::read_to_string(&self.state)
            .ok()
            .and_then(|text| serde_json::from_str::<serde_json::Value>(&text).ok())
            .and_then(|v| v["nextSeq"].as_u64())
            .unwrap_or(0)
    }

    fn save_next_seq(&self, seq: u64) -> Result<()> {
        Self::write_atomic(&self.state, format!("{{\"nextSeq\":{seq}}}").as_bytes())
    }

    fn file_of(&self, from: u64, seq: u64) -> PathBuf {
        self.pending.join(format!("{from:016}-{seq:08}.json"))
    }

    /// The pending files, oldest first.
    fn list(&self) -> Vec<PathBuf> {
        let mut files: Vec<PathBuf> = std::fs::read_dir(&self.pending)
            .map(|dir| {
                dir.filter_map(|e| e.ok())
                    .map(|e| e.path())
                    .filter(|p| p.extension().is_some_and(|x| x == "json"))
                    .collect()
            })
            .unwrap_or_default();
        files.sort();
        files
    }

    fn read(path: &Path) -> Result<UsageBatch> {
        let text = std::fs::read_to_string(path)?;
        Ok(serde_json::from_str(&text)?)
    }

    fn reject(&self, path: &Path) {
        if let Some(name) = path.file_name() {
            if let Err(e) = std::fs::rename(path, self.rejected.join(name)) {
                log::error!("usage: could not move {path:?} to rejected: {e}");
            }
        }
    }
}

struct Collect {
    reader: IntervalReader,
    /// The end of the last interval; the next one starts here.
    last_to: u64,
}

/// The billing client of one executor.
pub struct UsageClient {
    settings: UsageSettings,
    executor_id: String,
    http: reqwest::Client,
    buffer: Buffer,
    backoff: Backoff,
    collect: Mutex<Collect>,
    next_seq: AtomicU64,
    /// Ops the ledger has no rate for; their lines are left out.
    skipped_ops: Mutex<HashSet<String>>,
    /// Milliseconds since the epoch until which admit calls skip the service.
    admit_blackout_until: AtomicU64,
}

impl UsageClient {
    pub fn new(settings: UsageSettings) -> Result<Self> {
        let buffer = Buffer::open(&settings.buffer_dir)
            .with_context(|| format!("usage buffer at {:?}", settings.buffer_dir))?;
        let executor_id = match settings.executor_id.clone() {
            Some(id) => id,
            None => {
                let file = settings.buffer_dir.join("executor-id");
                match std::fs::read_to_string(&file) {
                    Ok(id) if !id.trim().is_empty() => id.trim().to_string(),
                    _ => {
                        let id = format!("exec-{}", uuid::Uuid::new_v4().simple());
                        Buffer::write_atomic(&file, id.as_bytes())?;
                        id
                    }
                }
            }
        };
        let http = reqwest::Client::builder().build()?;
        Ok(UsageClient {
            next_seq: AtomicU64::new(buffer.next_seq()),
            collect: Mutex::new(Collect {
                reader: IntervalReader::new(settings.data_folder.clone()),
                last_to: now_ms(),
            }),
            settings,
            executor_id,
            http,
            buffer,
            backoff: Backoff {
                first: Duration::from_secs(1),
                max: Duration::from_secs(60),
            },
            skipped_ops: Mutex::new(HashSet::new()),
            admit_blackout_until: AtomicU64::new(0),
        })
    }

    /// Another pause between retries (tests use short ones).
    pub fn with_backoff(mut self, backoff: Backoff) -> Self {
        self.backoff = backoff;
        self
    }

    pub fn executor_id(&self) -> &str {
        &self.executor_id
    }

    /// How many batches this client has made (the next sequence number).
    pub fn issued(&self) -> u64 {
        self.next_seq.load(Ordering::SeqCst)
    }

    /// The batches on disk, not yet taken by the ledger.
    pub fn pending(&self) -> usize {
        self.buffer.list().len()
    }

    /// The priced lines of one interval. An op with 0 is left out; so is an op the ledger
    /// has no rate for.
    pub fn lines_of(&self, usage: &IntervalUsage) -> Vec<UsageLine> {
        let skipped = self.skipped_ops.lock().unwrap_or_else(|e| e.into_inner());
        let line = |op: &str, quantity: u64| UsageLine {
            op: op.to_string(),
            model: None,
            quantity,
            micro: 0,
        };
        [
            ("cpu.ms", usage.cpu_ms),
            ("link.write", usage.link_writes),
            ("query", usage.queries),
            (AI_ACTION, usage.ai_runs),
            // MiB at the end of the interval, rounded up: the rate is per MiB per interval.
            ("storage.mb", usage.storage_bytes.div_ceil(BYTES_PER_MIB)),
        ]
        .into_iter()
        .filter(|(op, quantity)| *quantity > 0 && !skipped.contains(*op))
        .map(|(op, quantity)| line(op, quantity))
        .collect()
    }

    /// Reads the meter and writes the batch of the interval since the last call to disk.
    /// `None` when the interval used nothing.
    pub fn collect_interval(&self) -> Result<Option<UsageBatch>> {
        let (usage, from, to) = {
            let mut c = self.collect.lock().unwrap_or_else(|e| e.into_inner());
            let from = c.last_to;
            let to = now_ms().max(from);
            c.last_to = to;
            (c.reader.take(), from, to)
        };
        self.collect_usage(&usage, from, to)
    }

    /// Writes the batch of `usage` for the interval `from..to` to disk and returns it.
    pub fn collect_usage(
        &self,
        usage: &IntervalUsage,
        from: u64,
        to: u64,
    ) -> Result<Option<UsageBatch>> {
        let lines = self.lines_of(usage);
        if lines.is_empty() {
            return Ok(None);
        }
        let seq = self.next_seq.fetch_add(1, Ordering::SeqCst);
        let batch = UsageBatch {
            batch_id: format!("{}:{from}:{seq}", self.settings.account_did),
            executor_id: self.executor_id.clone(),
            account_did: self.settings.account_did.clone(),
            from,
            to,
            lease_id: None,
            lines,
        };
        // The file first, then the counter: a crash between them reuses a seq with another
        // `from`, so the id stays unique.
        Buffer::write_atomic(
            &self.buffer.file_of(from, seq),
            serde_json::to_string(&batch)?.as_bytes(),
        )?;
        self.buffer.save_next_seq(seq + 1)?;
        let files = self.buffer.list();
        if files.len() > MAX_PENDING {
            for old in &files[..files.len() - MAX_PENDING] {
                log::error!("usage: buffer full, dropping the oldest batch {old:?}");
                let _ = std::fs::remove_file(old);
            }
        }
        Ok(Some(batch))
    }

    /// One signed POST. Returns the HTTP status and the body.
    async fn post(&self, path: &str, body: String, timeout: Duration) -> Result<(u16, String)> {
        let url = format!("{}{path}", self.settings.service_url.trim_end_matches('/'));
        let signed_path = reqwest::Url::parse(&url)?.path().to_string();
        let timestamp = now_ms();
        let signature = sign(
            self.settings.hmac_secret.expose(),
            timestamp,
            "POST",
            &signed_path,
            &body,
        );
        let response = self
            .http
            .post(&url)
            .timeout(timeout)
            // The token must reach the service in the header: this is its one use.
            .bearer_auth(self.settings.token.expose())
            .header("X-Coasys-Timestamp", timestamp.to_string())
            .header("X-Coasys-Signature", signature)
            .header("Content-Type", "application/json")
            .body(body)
            .send()
            .await?;
        let status = response.status().as_u16();
        Ok((status, response.text().await?))
    }

    pub(super) async fn send(&self, batch: &UsageBatch) -> Sent {
        let body = match serde_json::to_string(batch) {
            Ok(body) => body,
            Err(e) => return Sent::Rejected(format!("cannot encode: {e}")),
        };
        let (status, text) = match self.post(USAGE_PATH, body, USAGE_TIMEOUT).await {
            Ok(reply) => reply,
            Err(e) => return Sent::Retry(format!("no answer: {e}")),
        };
        match serde_json::from_str::<UsageReply>(&text) {
            Ok(UsageReply::Counted { .. }) => Sent::Done { duplicate: false },
            Ok(UsageReply::Duplicate { .. }) => Sent::Done { duplicate: true },
            Ok(UsageReply::Refused { reason }) => {
                if let Some(op) = reason.strip_prefix("unknown-op: ") {
                    Sent::StripOp(op.to_string())
                } else if reason.starts_with("invalid-batch") {
                    Sent::Rejected(reason)
                } else {
                    // insufficient-credits, unknown-account: may change.
                    Sent::Retry(reason)
                }
            }
            Err(_) => Sent::Retry(format!("HTTP {status}: unreadable answer")),
        }
    }

    /// Sends the pending batches, oldest first, until one fails to arrive.
    pub async fn drain(&self) -> Drain {
        let mut sent = 0;
        for path in self.buffer.list() {
            let mut batch = match Buffer::read(&path) {
                Ok(batch) => batch,
                Err(e) => {
                    log::error!("usage: unreadable batch {path:?}: {e}");
                    self.buffer.reject(&path);
                    continue;
                }
            };
            loop {
                {
                    let skipped = self.skipped_ops.lock().unwrap_or_else(|e| e.into_inner());
                    batch.lines.retain(|l| !skipped.contains(&l.op));
                }
                if batch.lines.is_empty() {
                    let _ = std::fs::remove_file(&path);
                    break;
                }
                match self.send(&batch).await {
                    Sent::Done { .. } => {
                        let _ = std::fs::remove_file(&path);
                        sent += 1;
                        break;
                    }
                    Sent::StripOp(op) => {
                        log::warn!("usage: the ledger has no rate for {op}; leaving it out");
                        self.skipped_ops
                            .lock()
                            .unwrap_or_else(|e| e.into_inner())
                            .insert(op);
                        // The shortened batch keeps its id and replaces the file.
                        if let Ok(text) = serde_json::to_string(&batch) {
                            let _ = Buffer::write_atomic(&path, text.as_bytes());
                        }
                    }
                    Sent::Rejected(why) => {
                        log::error!("usage: the service refused batch {}: {why}", batch.batch_id);
                        self.buffer.reject(&path);
                        break;
                    }
                    Sent::Retry(why) => {
                        return Drain {
                            sent,
                            remaining: self.pending(),
                            blocked: Some(why),
                        };
                    }
                }
            }
        }
        Drain {
            sent,
            remaining: self.pending(),
            blocked: None,
        }
    }

    /// Asks whether the tenant may do `action` now.
    pub async fn admit(&self, action: &str) -> AdmitOutcome {
        if now_ms() < self.admit_blackout_until.load(Ordering::Relaxed) {
            return AdmitOutcome::Unavailable("the service did not answer a moment ago".into());
        }
        let query = AdmitQuery {
            tenant: self.settings.account_did.clone(),
            action: action.to_string(),
            lease_id: None,
            estimate_micro: None,
        };
        let body = match serde_json::to_string(&query) {
            Ok(body) => body,
            Err(e) => return AdmitOutcome::Unavailable(e.to_string()),
        };
        let unavailable = |why: String| {
            self.admit_blackout_until.store(
                now_ms() + ADMIT_BLACKOUT.as_millis() as u64,
                Ordering::Relaxed,
            );
            log::warn!("usage: admit for {action} got no answer ({why}); allowing the call");
            AdmitOutcome::Unavailable(why)
        };
        match self.post(ADMIT_PATH, body, ADMIT_TIMEOUT).await {
            Err(e) => unavailable(e.to_string()),
            Ok((status, text)) => match serde_json::from_str::<AdmitReply>(&text) {
                Ok(AdmitReply::Allowed) => AdmitOutcome::Allowed,
                Ok(AdmitReply::Denied { reason }) if reason.starts_with("invalid-query") => {
                    // The executor's own mistake, not the tenant's: do not block on it.
                    log::error!("usage: the service refused the admit query: {reason}");
                    AdmitOutcome::Unavailable(reason)
                }
                Ok(AdmitReply::Denied { reason }) => AdmitOutcome::Denied(reason),
                Err(_) => unavailable(format!("HTTP {status}: unreadable answer")),
            },
        }
    }

    /// The report loop: collect every interval, drain the buffer, retry with backoff.
    /// Batches left by an earlier run go first.
    pub async fn run(self: std::sync::Arc<Self>) {
        use crate::rt::time::{sleep, TimerInstant};
        let interval = self.settings.interval;
        let mut next = TimerInstant::now() + interval;
        let mut failures: u32 = 0;
        let mut wait = Duration::ZERO;
        loop {
            sleep(wait).await;
            if TimerInstant::now() >= next {
                if let Err(e) = self.collect_interval() {
                    log::error!("usage: could not write a batch: {e:#}");
                }
                while next <= TimerInstant::now() {
                    next += interval;
                }
            }
            let until_next = next.saturating_duration_since(TimerInstant::now());
            match self.drain().await.blocked {
                None => {
                    failures = 0;
                    wait = until_next;
                }
                Some(why) => {
                    failures = failures.saturating_add(1);
                    log::warn!("usage: send failed ({why}); try {failures} in a moment");
                    wait = self.backoff.delay(failures).min(until_next);
                }
            }
        }
    }
}
