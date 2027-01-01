use log::{debug, error, info};
use serde_json::Value as JsonValue;
use std::cell::OnceCell;
use std::collections::{HashMap, HashSet};
use std::future::Future;
use std::path::PathBuf;
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, LazyLock, Mutex};
use std::time::Duration;
use tokio::runtime::Builder;
use tokio::sync::{
    mpsc::{self, UnboundedSender},
    oneshot,
};
use tokio::time::Instant;

use crate::agent::AgentContext;
use crate::languages::capability::{parse_capability_list, Capability};
use crate::languages::language_log::{push_on_thread, set_thread_ring, LanguageLogRing};
use crate::languages::LanguageContext;

use super::language_runtime::{
    CallKind, LanguageOperation, LanguageRuntime, LanguageRuntimeRequest, QueuedRequests,
    RunningRequest, StopReason,
};

/// How long a script call into a language (`Execute`) may run before the calls behind it stop
/// waiting for it.
///
/// A language serves its ordered calls one at a time, and nothing interrupts a call once it
/// runs: an ordered call that never returns blocks every later ordered call to it. Once the
/// running ordered call has run for the deadline, a caller whose ordered call is still queued
/// gets an error, and a new ordered call fails at once instead of being queued. A concurrent
/// call runs beside them; one that has not started by the deadline after it was sent (it
/// waits behind loading, callback registration or teardown, the in-flight bound, or a JS CPU
/// loop that holds the thread) gets an error. The runtime never starts a call whose caller
/// has gone, so a
/// caller that got the error can retry without doing the work twice. The running call's own
/// caller waits until it ends: a call that keeps making progress (a file upload with one zome
/// call per chunk) has no total bound, and each of its waits has its own (a zome call 90 s, an
/// HTTP fetch 10 s). The deadline is for hangs, not slow calls: a large encrypted commit can
/// take over 30 s.
pub(crate) const LANGUAGE_CALL_DEADLINE: Duration = Duration::from_secs(60);

/// Ids for `LanguageRuntimeRequest::id`.
static NEXT_REQUEST_ID: AtomicU64 = AtomicU64::new(0);

/// Executor work a language's event starts (`spawn_host_task`).
type HostTask = Pin<Box<dyn Future<Output = ()> + Send>>;

thread_local! {
    /// On a language thread: the queue of its host tasks (`run_host_tasks_on`).
    static HOST_TASKS: OnceCell<UnboundedSender<HostTask>> = const { OnceCell::new() };
}

/// The task that runs the host tasks of the last thread started for each language address.
static HOST_QUEUES: LazyLock<Mutex<HashMap<String, tokio::task::JoinHandle<()>>>> =
    LazyLock::new(Default::default);

/// Makes the calling language thread run its host tasks on `host`, one at a time, in the
/// order it queued them. The queue's sender is the thread's: when the thread ends, the task
/// runs what is still queued and then ends. A reloaded language gets a new thread for the
/// same `address`: its queue starts only after the old thread's queue has run out, so an
/// old diff never applies after a newer one.
fn run_host_tasks_on(host: &tokio::runtime::Handle, address: &str) {
    let (tx, rx) = mpsc::unbounded_channel::<HostTask>();
    HOST_TASKS.with(|tasks| {
        let _ = tasks.set(tx);
    });
    let mut queues = HOST_QUEUES.lock().unwrap_or_else(|e| e.into_inner());
    let previous = queues.remove(address);
    let queue = host.spawn(host_queue(previous, rx));
    queues.insert(address.to_string(), queue);
}

/// Runs the tasks of `rx` one at a time, in order, once `previous` (the queue of the
/// language's last thread) has ended.
async fn host_queue(
    previous: Option<tokio::task::JoinHandle<()>>,
    mut rx: mpsc::UnboundedReceiver<HostTask>,
) {
    if let Some(previous) = previous {
        let _ = previous.await;
    }
    while let Some(task) = rx.recv().await {
        task.await;
    }
}

/// Runs `task`, executor work a language event starts (a synced diff, a sync state), on the
/// executor's runtime, after every task the same language queued before it.
///
/// In order: an ingest can wait (on the fetch of a signer's key log), and a later one must not
/// apply meanwhile. A diff that adds a link and a later one that removes it must apply in that
/// order (a removal of a link the store lacks applies nothing, so the add would stay), and a
/// sync state the language sets after a diff must follow it. Not on the language's thread:
/// when it ends (a reload, a removal), the tasks still queued on its runtime would be dropped,
/// and a link language that has moved its cursor past a diff does not send it again.
///
/// The queue has no bound: a bound would block the language's thread, or drop diffs.
/// A slow ingest delays the language's later ones; its store reads have their own timeouts
/// (`identity::backend::CALL_TIMEOUT`), and it is not cut off, as that would lose the diff.
/// On a thread with no queue (a language spawned outside a multi-thread runtime, as in
/// tests), `task` is spawned on the current runtime. After the executor's runtime has shut
/// down, `task` is dropped.
pub(crate) fn spawn_host_task(task: impl Future<Output = ()> + Send + 'static) {
    HOST_TASKS.with(|tasks| match tasks.get() {
        Some(queue) => {
            let _ = queue.send(Box::pin(task));
        }
        None => {
            tokio::spawn(task);
        }
    });
}

/// A call's entry in the queue report while its caller waits; removed when dropped. The
/// runtime also removes it when it starts the call.
struct QueuedEntry<'a> {
    queued: &'a QueuedRequests,
    id: u64,
}

impl Drop for QueuedEntry<'_> {
    fn drop(&mut self) {
        self.queued
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .remove(&self.id);
    }
}

/// What [`LanguageRuntimeHandle::queue_snapshot`] reports.
#[derive(Debug, Clone, Copy)]
pub(crate) struct QueueSnapshot {
    pub depth: usize,
    pub oldest_wait: Duration,
    pub running_for: Option<Duration>,
}

/// Handle to a per-language runtime running in its own thread.
/// Thin communication layer that sends requests to a LanguageRuntime
/// via a channel.
#[derive(Clone)]
pub struct LanguageRuntimeHandle {
    pub language_address: String,
    pub language_name: Option<String>,
    tx: UnboundedSender<LanguageRuntimeRequest>,
    /// `LANGUAGE_CALL_DEADLINE`.
    call_deadline: Duration,
    /// The request the runtime is running.
    running: RunningRequest,
    /// The requests sent and not yet started by the runtime (`queue_report`).
    queued: QueuedRequests,
    /// Set by the runtime when it stops for good: every call then fails with it.
    stopped: StopReason,
    /// Set by `load_module` (`is_wasm_bundle`): the language is wasm-bindgen
    /// output, so every call into it runs ordered, a concurrent-marked one
    /// included — `send` rewrites such a call's kind before it is sent.
    wasm: Arc<AtomicBool>,
    /// The script calls into this language (`GET /metrics`), shared by every clone.
    pub(crate) call_stats: Arc<crate::metrics::LanguageCallStats>,
    /// The runtime's newest log lines (`language_log`), shared by every clone and the
    /// runtime's thread.
    pub(crate) log: LanguageLogRing,
}

impl LanguageRuntimeHandle {
    /// Spawn a new LanguageRuntime in a dedicated thread.
    /// The storage_directory is the only filesystem path accessible to this sandbox.
    /// System/bootstrap languages additionally get CWD access.
    pub fn spawn(
        language_address: String,
        storage_directory: PathBuf,
        is_system_language: bool,
    ) -> Result<Self, String> {
        info!(
            "Spawning LanguageRuntime for: {} (system={})",
            language_address, is_system_language
        );

        let (tx, rx) = mpsc::unbounded_channel::<LanguageRuntimeRequest>();
        let addr = language_address.clone();
        let prefix_len = 8.min(addr.len());
        let running = RunningRequest::default();
        let runtime_running = running.clone();
        let queued = QueuedRequests::default();
        let runtime_queued = queued.clone();
        let log = LanguageLogRing::default();
        let thread_log = log.clone();
        // The executor's runtime runs this language's host tasks (`spawn_host_task`); a
        // current-thread one (another language's) ends with that language's thread.
        let host = tokio::runtime::Handle::try_current()
            .ok()
            .filter(|h| h.runtime_flavor() == tokio::runtime::RuntimeFlavor::MultiThread);
        let stopped = StopReason::default();
        let runtime_stopped = stopped.clone();

        std::thread::Builder::new()
            .name(format!("lang-{}", &addr[..prefix_len]))
            .spawn(move || {
                // Before the runtime exists: every console line of this thread is the
                // language's.
                set_thread_ring(thread_log);
                let rt = Builder::new_current_thread()
                    .enable_all()
                    .build()
                    .expect("Failed to create Tokio runtime for language");
                if let Some(host) = &host {
                    run_host_tasks_on(host, &addr);
                }

                rt.block_on(async {
                    let runtime =
                        LanguageRuntime::new(addr.clone(), storage_directory, is_system_language);

                    // Execute bootstrap module to make Deno ops available
                    if let Err(e) = runtime.init().await {
                        error!("[lang:{}] Bootstrap failed: {}", addr, e);
                        push_on_thread(log::Level::Error, &format!("Bootstrap failed: {e}"));
                        return;
                    }

                    runtime
                        .process_requests(rx, runtime_running, runtime_queued, runtime_stopped)
                        .await;
                });
            })
            .map_err(|e| format!("Failed to spawn language thread: {}", e))?;

        info!("LanguageRuntimeHandle spawned for: {}", language_address);
        Ok(Self {
            language_address,
            language_name: None,
            tx,
            call_deadline: LANGUAGE_CALL_DEADLINE,
            call_stats: Arc::default(),
            running,
            queued,
            stopped,
            wasm: Default::default(),
            log,
        })
    }

    /// Test-only: a handle with no runtime behind it. The test answers the
    /// requests that arrive on `tx`'s receiver, in whatever order it likes.
    #[cfg(test)]
    pub(crate) fn from_channel(
        language_address: String,
        tx: UnboundedSender<LanguageRuntimeRequest>,
    ) -> Self {
        Self {
            language_address,
            language_name: None,
            tx,
            call_deadline: LANGUAGE_CALL_DEADLINE,
            call_stats: Arc::default(),
            running: RunningRequest::default(),
            queued: QueuedRequests::default(),
            stopped: StopReason::default(),
            wasm: Default::default(),
            log: LanguageLogRing::default(),
        }
    }

    /// Test-only: a shorter deadline, so a test of it does not wait a minute.
    #[cfg(test)]
    pub(crate) fn with_call_deadline(mut self, deadline: Duration) -> Self {
        self.call_deadline = deadline;
        self
    }

    /// Test-only: the running request a `from_channel` test plays the runtime for.
    #[cfg(test)]
    pub(crate) fn running_request(&self) -> RunningRequest {
        self.running.clone()
    }

    /// How many calls wait in this runtime's queue, how long the oldest has waited, and how
    /// long the running ordered call has run; `None` when nothing waits.
    pub(crate) fn queue_snapshot(&self) -> Option<QueueSnapshot> {
        let queued = self.queued.lock().unwrap();
        let oldest = queued.values().min().copied()?;
        Some(QueueSnapshot {
            depth: queued.len(),
            oldest_wait: oldest.elapsed(),
            running_for: self
                .running
                .lock()
                .unwrap()
                .ordered
                .map(|(_, since)| since.elapsed()),
        })
    }

    /// Why the runtime stopped for good, once it has (`StopReason`).
    fn stopped(&self) -> Option<String> {
        self.stopped.get().cloned()
    }

    /// Test-only: mark the language WASM, as `load_module` does on a real bundle.
    #[cfg(test)]
    pub(crate) fn set_wasm(&self) {
        self.wasm.store(true, Ordering::SeqCst);
    }

    /// Whether the bundle is wasm-bindgen output (a Rust/ALDK language).
    /// wasm-bindgen's `__wbindgen`/`__wbg_` names are the wasm module's own
    /// import/export names, so bundling cannot rename them.
    fn is_wasm_bundle(source: &str) -> bool {
        source.contains("__wbindgen") || source.contains("__wbg_")
    }

    /// The error for a call that will not run because the language's running call has run for
    /// the deadline.
    fn busy_error(&self, running_since: Instant) -> String {
        format!(
            "Language {} is busy: its running call has run for {:?}, past the call deadline of {:?}",
            self.language_address,
            running_since.elapsed(),
            self.call_deadline
        )
    }

    /// Waits for the result of call `id`, sent at `queued_at`. While the call is queued, its
    /// caller gets an error at the deadline: an ordered call's once the ordered call running
    /// before it has run for the deadline, a concurrent call's (or an ordered call's with
    /// none running before it, its thread held by a concurrent call) once it has waited for
    /// the deadline. Once the call runs, its caller waits until it ends.
    async fn wait_for_call(
        &self,
        id: u64,
        kind: CallKind,
        queued_at: Instant,
        mut response_rx: oneshot::Receiver<Result<String, String>>,
    ) -> Result<Result<String, String>, oneshot::error::RecvError> {
        loop {
            let check_at = {
                let running = self.running.lock().unwrap();
                if running.ordered.map(|(running_id, _)| running_id) == Some(id)
                    || running.concurrent.contains(&id)
                {
                    break;
                }
                let (error, limit) = match (kind, running.ordered) {
                    (CallKind::Ordered, Some((_, since))) => {
                        (self.busy_error(since), since + self.call_deadline)
                    }
                    _ => (
                        format!(
                            "Language {} did not start the call within the call deadline of {:?}",
                            self.language_address, self.call_deadline
                        ),
                        queued_at + self.call_deadline,
                    ),
                };
                if Instant::now() >= limit {
                    // `finish` clears the running marker and sends the result
                    // under this lock, so a marker gone here means a finished
                    // call's result was already sent — take it over the
                    // deadline error.
                    if let Ok(result) = response_rx.try_recv() {
                        return Ok(result);
                    }
                    // Dropped under the lock the runtime starts a call under, so the runtime
                    // either has started this call (and the check above broke out) or will
                    // skip it.
                    drop(response_rx);
                    self.log.push(log::Level::Error, &error);
                    return Ok(Err(error));
                }
                limit
            };
            tokio::select! {
                biased;
                response = &mut response_rx => return response,
                // `Instant` is the tokio clock that this sleep uses: with `std::time::Instant`,
                // a paused test clock ends the sleep at once but never reaches the limit,
                // and the loop spins for the real deadline.
                _ = tokio::time::sleep_until(check_at) => {}
            }
        }
        response_rx.await
    }

    /// Send an operation and wait for the result.
    async fn send(&self, mut operation: LanguageOperation) -> Result<String, String> {
        let (response_tx, response_rx) = oneshot::channel();

        // Only script calls give up: loading a language and its teardown wait for it.
        // A call sent concurrent runs ordered on a WASM language (`is_wasm_bundle`):
        // rewritten here, once — the flag is set by `load_module`, which returns before
        // the first call is sent — so the runtime schedules the kind the operation says.
        let kind = match &mut operation {
            LanguageOperation::Execute(_, _, kind) => {
                if *kind == CallKind::Concurrent && self.wasm.load(Ordering::SeqCst) {
                    *kind = CallKind::Ordered;
                }
                Some(*kind)
            }
            _ => None,
        };

        // Formatted after the WASM rewrite so the log names the kind sent.
        debug!(
            "[handle:{}] Sending operation: {}",
            self.language_address,
            op_summary(&operation)
        );
        if let Some(reason) = self.stopped() {
            return Err(reason);
        }
        if kind == Some(CallKind::Ordered) {
            // Not queued behind a call that has run past the deadline: retries during a hang
            // would pile up in the channel. A concurrent call does not wait for that call.
            if let Some((_, since)) = self.running.lock().unwrap().ordered {
                if since.elapsed() >= self.call_deadline {
                    let error = self.busy_error(since);
                    self.log.push(log::Level::Error, &error);
                    return Err(error);
                }
            }
        }
        let id = NEXT_REQUEST_ID.fetch_add(1, Ordering::Relaxed);
        let queued_at = Instant::now();
        let started = Arc::new(std::sync::OnceLock::new());
        // Off the queue report however this call ends: answered, failed, or dropped by a
        // caller that stopped waiting (a timeout, a cancelled RPC).
        let _queued = QueuedEntry {
            queued: &self.queued,
            id,
        };
        {
            // The entry goes in and the request into the channel under one hold of the
            // lock, so a reader of the report that sees the entry knows the request is in the
            // channel. The send does not block (unbounded channel).
            let mut queued = self.queued.lock().unwrap();
            queued.insert(id, queued_at);
            self.tx
                .send(LanguageRuntimeRequest {
                    operation,
                    response_tx,
                    queued_at,
                    id,
                    started: started.clone(),
                })
                .map_err(|e| {
                    // A heap-limit stop is in the log ring already, once.
                    self.stopped().unwrap_or_else(|| {
                        let error = format!("Language runtime channel closed: {}", e);
                        self.log.push(log::Level::Error, &error);
                        error
                    })
                })?;
        }

        let response = if let Some(kind) = kind {
            self.wait_for_call(id, kind, queued_at, response_rx).await
        } else {
            response_rx.await
        };
        // For a caller that times its phases (`neighbourhood.sendBroadcast`): the time in
        // the queue, then the time the call ran.
        let ended = Instant::now();
        let ran_from = started.get().copied().unwrap_or(ended);
        crate::call_diag::phase(
            "language_queue",
            ran_from.saturating_duration_since(queued_at),
        );
        crate::call_diag::phase("language_call", ended.saturating_duration_since(ran_from));
        let result = response.map_err(|e| {
            self.stopped()
                .unwrap_or_else(|| format!("Language runtime dropped without responding: {}", e))
        })?;

        match &result {
            Ok(_) => debug!("[handle:{}] Operation completed OK", self.language_address),
            Err(e) => error!("[handle:{}] Operation failed: {}", self.language_address, e),
        }

        result
    }

    pub async fn execute(&self, script: String) -> Result<String, String> {
        self.execute_with_context(script, AgentContext::main_agent())
            .await
    }

    /// An ordered call as `agent_context`: it starts once the ordered calls sent before it
    /// have ended (`CallKind::Ordered`).
    pub async fn execute_with_context(
        &self,
        script: String,
        agent_context: AgentContext,
    ) -> Result<String, String> {
        self.call(script, agent_context, CallKind::Ordered).await
    }

    /// A script call as `agent_context`, scheduled as `kind`: `CallKind::Ordered` runs it
    /// one at a time with the language's other ordered calls, in send order;
    /// `CallKind::Concurrent` starts it at once beside the other calls — only for a call
    /// that changes no state a later call depends on and needs no position in the send
    /// order. On a WASM language every call runs ordered (`is_wasm_bundle`).
    pub(crate) async fn call(
        &self,
        script: String,
        agent_context: AgentContext,
        kind: CallKind,
    ) -> Result<String, String> {
        // A call refused (busy, channel closed) or dropped by its caller counts as an error.
        let counted = self.call_stats.start();
        let result = self.call_uncounted(script, agent_context, kind).await;
        counted.finish(result.is_ok());
        result
    }

    /// [`Self::call`], left out of `call_stats`: for the executor's own read of the language
    /// in `perspective.status`, which reports those counters and must not change them.
    pub(crate) async fn call_uncounted(
        &self,
        script: String,
        agent_context: AgentContext,
        kind: CallKind,
    ) -> Result<String, String> {
        self.send(LanguageOperation::Execute(script, agent_context, kind))
            .await
    }

    /// Load a language bundle into the runtime. `source` is the bundle's JS text. Marks the
    /// language WASM when the bundle is wasm-bindgen output, so `send` runs every later call
    /// ordered (`is_wasm_bundle`).
    pub async fn load_module(
        &self,
        source: String,
        context: LanguageContext,
    ) -> Result<(), String> {
        self.wasm
            .store(Self::is_wasm_bundle(&source), Ordering::SeqCst);
        self.send(LanguageOperation::LoadModule(source, context))
            .await
            .map(|_| ())
    }

    pub async fn load_language(&self, context: JsonValue) -> Result<(), String> {
        self.send(LanguageOperation::LoadLanguage(context))
            .await
            .map(|_| ())
    }

    pub async fn register_callbacks(&self) -> Result<HashSet<Capability>, String> {
        let result_str = self.send(LanguageOperation::RegisterCallbacks).await?;
        Ok(parse_capability_list(result_str.trim()))
    }

    pub async fn teardown(&self) -> Result<(), String> {
        self.send(LanguageOperation::Teardown).await.map(|_| ())
    }

    /// The isolate's heap. The runtime answers as the request arrives, beside its calls; a
    /// thread held by a JS loop answers when the loop yields, so callers bound the wait.
    pub async fn heap(&self) -> Result<super::language_runtime::LanguageHeap, String> {
        let answer = self.send(LanguageOperation::HeapStats).await?;
        serde_json::from_str(&answer).map_err(|e| e.to_string())
    }

    /// Query the language name from the JS runtime after initLanguage has run.
    pub async fn query_language_name(&mut self) -> Option<String> {
        // Wrap in JSON.stringify so the result round-trips through a
        // well-formed JSON string, not a raw v8 `to_rust_string_lossy`
        // capture. Also tolerate the Rust ALDK shape where `name` is an
        // exported zero-arg function (wasm-bindgen cannot export string
        // constants): call it when it's a function, read the value when
        // it's a string. The previous `trim().trim_matches('"')` path
        // mangled any name containing a `"` or leading/trailing
        // whitespace — rare for language names but trivial to fix
        // correctly via `serde_json::from_str`.
        let script = r#"
            JSON.stringify(
                (() => {
                    const l = globalThis.__ad4m_language_instance__;
                    if (!l) return "";
                    const n = l.name;
                    if (typeof n === "function") return String(n() ?? "");
                    return String(n ?? "");
                })()
            )
        "#
        .to_string();
        match self.execute(script).await {
            Ok(result) => {
                let name: String = serde_json::from_str(result.trim()).ok()?;
                if name.is_empty() {
                    None
                } else {
                    self.language_name = Some(name.clone());
                    Some(name)
                }
            }
            Err(_) => None,
        }
    }

    /// Return a human-readable label: "name (address)" or just "address"
    pub fn label(&self) -> String {
        match &self.language_name {
            Some(name) => format!("{} ({})", name, self.language_address),
            None => self.language_address.clone(),
        }
    }
}

/// The start of `operation`'s `{:?}` for a log line: a script can be long.
fn op_summary(operation: &LanguageOperation) -> String {
    format!("{:?}", operation).chars().take(100).collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A script with a multi-byte character across byte 100 of its `{:?}` (a name with an
    /// umlaut) is cut at a character, not in the middle of one.
    #[test]
    fn a_long_script_is_cut_at_a_character() {
        // `Execute("` is 9 bytes: 90 ASCII bytes put the `ü` at bytes 99..101.
        let script = format!("{}ü and more", "a".repeat(90));
        let op = LanguageOperation::Execute(script, AgentContext::main_agent(), CallKind::Ordered);
        let summary = op_summary(&op);
        assert_eq!(summary.chars().count(), 100);
        assert!(summary.ends_with('ü'), "{summary:?}");
    }

    /// A language's synced diffs apply in emit order, though the first one's ingest waits on
    /// the fetch of its signer's key log: the second, the removal of the link the first adds,
    /// starts only after it, and the link is gone. Run side by side, the removal would find no
    /// link, apply nothing, and the add would stay.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_removal_applies_after_the_waiting_ingest_of_the_add_it_removes() {
        use crate::identity::cache::tests::{store_key, FakeStore, TestLog};
        use crate::identity::cache::{global_key_map, KelCache};
        use crate::identity::resolver::Resolver;
        use crate::perspectives::sparql_store::EvalStop;
        use crate::types::{ExpressionProof, Link, LinkExpression, LinkStatus, PerspectiveDiff};
        use ad4m_identity_core::build::Signer;
        use tokio::sync::Notify;

        let (perspective, _, _) =
            crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
        // The signer's key log is not in the key map: the ingest of its link fetches it, and
        // the store holds the fetch until the test releases it.
        let log = TestLog::new(211);
        global_key_map().forget(&log.scid());
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let (fetching, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((fetching.clone(), release.clone()));
        let dir = tempfile::tempdir().unwrap();
        let cache = KelCache::open(
            dir.path().join("ad4m_db.sqlite"),
            vec![store_key().multikey()],
        )
        .unwrap();
        let resolver = Arc::new(Resolver::new(Arc::new(cache), store, None, false));

        let key = log.device.key();
        let data = Link {
            source: "order://s".into(),
            predicate: Some("order://p".into()),
            target: "order://t".into(),
        }
        .normalize();
        let at = chrono::Utc::now();
        let bytes = crate::agent::signatures::hash_data_and_timestamp(&data, &at);
        let link = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp: at.to_rfc3339_opts(chrono::SecondsFormat::Millis, true),
            data,
            proof: ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                anchor: None,
            },
            status: Some(LinkStatus::Shared),
        };

        let host = tokio::runtime::Handle::current();
        let (added, add_has_run) = oneshot::channel::<()>();
        let (removed, removal_has_run) = oneshot::channel::<()>();
        let (finish, finished) = oneshot::channel::<()>();
        let (adder, remover) = (perspective.clone(), perspective.clone());
        // A language thread: a current-thread runtime that goes on serving after it emits.
        let language = std::thread::spawn(move || {
            let rt = Builder::new_current_thread().enable_all().build().unwrap();
            run_host_tasks_on(&host, "ingest-order-language");
            rt.block_on(async move {
                let addition = PerspectiveDiff::from_additions(vec![link.clone()]);
                spawn_host_task(crate::identity::with_test_resolver(resolver, async move {
                    adder.diff_from_link_language(addition).await.unwrap();
                    let _ = added.send(());
                }));
                spawn_host_task(async move {
                    remover
                        .diff_from_link_language(PerspectiveDiff::from_removals(vec![link]))
                        .await
                        .unwrap();
                    let _ = removed.send(());
                });
                let _ = finished.await;
            });
        });

        tokio::time::timeout(Duration::from_secs(10), fetching.notified())
            .await
            .expect("the add's ingest fetches its signer's key log");
        release.notify_one();
        tokio::time::timeout(Duration::from_secs(10), async {
            add_has_run.await.unwrap();
            removal_has_run.await.unwrap();
        })
        .await
        .expect("both ingests run");
        finish.send(()).unwrap();
        tokio::task::spawn_blocking(move || language.join().unwrap())
            .await
            .unwrap();

        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        global_key_map().forget(&log.scid());
        assert!(
            stored.iter().all(|l| l.data.source != "order://s"),
            "the removal applied after the add: {stored:?}"
        );
    }

    /// The awaited form of a synced diff
    /// (`perspectives::apply_perspective_diff_from_link_language`, behind
    /// `perspectiveDiffApplied`) keeps the same emit order: the language does
    /// not await the promise — the two applies are in flight at once — and the
    /// add's ingest parks at the fetch of its signer's key log. The removal's
    /// apply, queued behind it on the language's host queue, cannot settle
    /// while the fetch is held; once it is released the add stores and the
    /// removal applies, or the store keeps a link the language removed.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn an_applied_diff_keeps_emit_order_for_a_language_that_does_not_await() {
        use crate::identity::cache::tests::{store_key, FakeStore, TestLog};
        use crate::identity::cache::{global_key_map, KelCache};
        use crate::identity::resolver::Resolver;
        use crate::perspectives::sparql_store::EvalStop;
        use crate::types::{ExpressionProof, Link, LinkExpression, LinkStatus, PerspectiveDiff};
        use ad4m_identity_core::build::Signer;
        use tokio::sync::Notify;

        let (perspective, _, _) =
            crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
        // Route the language's applies to it, as a neighbourhood's join does.
        crate::perspectives::register_perspective(perspective.uuid.clone(), perspective.clone());
        crate::perspectives::register_link_language_perspective(
            "apply-order-language".to_string(),
            (*perspective.persisted.load()).clone(),
        );
        // The signer's key log is not in the key map: the ingest of its link fetches it, and
        // the store holds the fetch until the test releases it.
        let log = TestLog::new(211);
        global_key_map().forget(&log.scid());
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let (fetching, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((fetching.clone(), release.clone()));
        let dir = tempfile::tempdir().unwrap();
        let cache = KelCache::open(
            dir.path().join("ad4m_db.sqlite"),
            vec![store_key().multikey()],
        )
        .unwrap();
        let resolver = Arc::new(Resolver::new(Arc::new(cache), store, None, false));

        let key = log.device.key();
        let data = Link {
            source: "apply-order://s".into(),
            predicate: Some("apply-order://p".into()),
            target: "apply-order://t".into(),
        }
        .normalize();
        let at = chrono::Utc::now();
        let bytes = crate::agent::signatures::hash_data_and_timestamp(&data, &at);
        let link = LinkExpression {
            author: format!("did:key:{key}"),
            timestamp: at.to_rfc3339_opts(chrono::SecondsFormat::Millis, true),
            data,
            proof: ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(log.device.sign(&bytes)),
                anchor: None,
            },
            status: Some(LinkStatus::Shared),
        };

        let host = tokio::runtime::Handle::current();
        let (added, add_has_run) = oneshot::channel::<Result<(), String>>();
        let (removed, mut removal_has_run) = oneshot::channel::<Result<(), String>>();
        let (finish, finished) = oneshot::channel::<()>();
        // A language thread: it emits the two diffs without awaiting the
        // applies, as a linkSyncAddCallback that is not awaited does.
        let language = std::thread::spawn(move || {
            let rt = Builder::new_current_thread().enable_all().build().unwrap();
            run_host_tasks_on(&host, "apply-order-language");
            rt.block_on(async move {
                let link_add = link.clone();
                // The `apply` call itself queues the ingest: it runs inside the
                // resolver scope so the queued ingest sees it too
                // (`propagate_test_resolver`), and before the removal's call so
                // the queue keeps the emit order.
                let applying_add = crate::identity::with_test_resolver(resolver, async move {
                    crate::perspectives::apply_perspective_diff_from_link_language(
                        PerspectiveDiff::from_additions(vec![link_add]),
                        "apply-order-language".to_string(),
                    )
                })
                .await;
                let applying_removal =
                    crate::perspectives::apply_perspective_diff_from_link_language(
                        PerspectiveDiff::from_removals(vec![link]),
                        "apply-order-language".to_string(),
                    );
                host.spawn(async move {
                    let _ = added.send(applying_add.await.map_err(|e| e.to_string()));
                });
                host.spawn(async move {
                    let _ = removed.send(applying_removal.await.map_err(|e| e.to_string()));
                });
                let _ = finished.await;
            });
        });

        // The add's apply is parked at the fetch of its signer's key log; the
        // removal's apply, queued behind it, cannot have settled.
        tokio::time::timeout(Duration::from_secs(10), fetching.notified())
            .await
            .expect("the add's ingest fetches its signer's key log");
        assert!(
            matches!(
                removal_has_run.try_recv(),
                Err(oneshot::error::TryRecvError::Empty)
            ),
            "the removal's apply does not overtake the parked add"
        );
        release.notify_one();
        tokio::time::timeout(Duration::from_secs(10), async {
            add_has_run
                .await
                .expect("the add's apply ran")
                .expect("the add's apply reports stored");
            removal_has_run
                .await
                .expect("the removal's apply ran")
                .expect("the removal's apply reports stored");
        })
        .await
        .expect("both applies settle");
        finish.send(()).unwrap();
        tokio::task::spawn_blocking(move || language.join().unwrap())
            .await
            .unwrap();

        let stored = perspective
            .sparql_store
            .get_all_links(&EvalStop::none())
            .unwrap();
        global_key_map().forget(&log.scid());
        crate::perspectives::unregister_perspective(&perspective.uuid);
        assert!(
            stored.iter().all(|l| l.data.source != "apply-order://s"),
            "the removal applied after the add: {stored:?}"
        );
    }

    /// When a language's thread ends, its queued host tasks still run, in order.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_language_threads_queued_host_tasks_run_after_it_ends() {
        let host = tokio::runtime::Handle::current();
        let ran = Arc::new(std::sync::Mutex::new(Vec::new()));
        let (open, gate) = oneshot::channel::<()>();
        let (all_ran, every_task_has_run) = oneshot::channel::<()>();
        let thread_ran = ran.clone();
        // A language thread: it queues two tasks on its current-thread runtime and ends.
        let language = std::thread::spawn(move || {
            let rt = Builder::new_current_thread().enable_all().build().unwrap();
            run_host_tasks_on(&host, "ended-language");
            rt.block_on(async move {
                let first = thread_ran.clone();
                spawn_host_task(async move {
                    gate.await.unwrap();
                    first.lock().unwrap().push(0);
                });
                spawn_host_task(async move {
                    thread_ran.lock().unwrap().push(1);
                    let _ = all_ran.send(());
                });
            });
        });
        tokio::task::spawn_blocking(move || language.join().unwrap())
            .await
            .unwrap();

        let _ = open.send(());
        tokio::time::timeout(Duration::from_secs(10), every_task_has_run)
            .await
            .expect("the queued tasks run after the thread ended")
            .expect("no queued task is dropped with the thread");
        assert_eq!(*ran.lock().unwrap(), vec![0, 1]);
    }

    /// A reloaded language's queue (`host_queue`) runs nothing until the queue of the
    /// language's previous thread has ended, so an old diff never applies after a newer one.
    /// The runner is polled by hand: a poll while the predecessor is pending must return
    /// `Pending` with no task run.
    #[tokio::test]
    async fn a_reloaded_languages_queue_waits_for_the_old_threads_queue() {
        use std::task::Poll;
        let (open, gate) = oneshot::channel::<()>();
        let previous = tokio::spawn(async move {
            gate.await.unwrap();
        });
        let ran = Arc::new(AtomicBool::new(false));
        let (tx, rx) = mpsc::unbounded_channel::<HostTask>();
        let task_ran = ran.clone();
        tx.send(Box::pin(
            async move { task_ran.store(true, Ordering::SeqCst) },
        ))
        .unwrap();
        drop(tx);

        let mut runner = Box::pin(host_queue(Some(previous), rx));
        let first = std::future::poll_fn(|cx| Poll::Ready(runner.as_mut().poll(cx))).await;
        assert!(first.is_pending(), "the runner waits for the old queue");
        assert!(
            !ran.load(Ordering::SeqCst),
            "no task runs before the old queue ends"
        );

        open.send(()).unwrap();
        runner.await;
        assert!(ran.load(Ordering::SeqCst));
    }
}
