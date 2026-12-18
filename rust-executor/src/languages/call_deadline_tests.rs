//! Calls into one language runtime: their deadline, their order and the agent each runs as.
//!
//! Everything here runs JS through a real `LanguageRuntimeHandle` (its own thread, Deno
//! isolate and request loop), the path every language call takes, except the test that a
//! refused call is not queued: it reads the channel, so it plays the runtime itself.
//!
//! The `#[ignore]` tests are the benchmarks behind the deadline change. Run them with
//! `cargo test --release -p ad4m-executor --lib call_deadline_bench -- --ignored --nocapture --test-threads=1`,
//! but `call_deadline_bench_e2` on its own: its looping threads spin until the process exits.
//!
//! The tests do not sleep to let a call start: they wait for the runtime's own record that it
//! has (`ordered_call_started`, `concurrent_calls_started`, which read the handle's running
//! marker; `calls_waiting`, which reads the queue report: an entry there means the request is
//! in the runtime's channel), so the deadline can be short (`SHORT_DEADLINE`) and a slow
//! machine does not make the test's own timing the thing that fails. The handle a test gets
//! (`spawn_warm_runtime`) keeps the default deadline, for the calls that must start; the call
//! whose expiry a test asserts goes through `short(&handle)`, a clone of it with the short
//! deadline (the deadline is the handle's field; the runtime, queue and running marker are
//! shared). A fresh runtime is answered once first: its isolate's start would otherwise count
//! against the deadline of the first call.
use super::language_runtime::{CallKind, MAX_CONCURRENT_CALLS};
use super::language_runtime_handle::LanguageRuntimeHandle;
use crate::agent::AgentContext;
use crate::languages::language_context::LanguageContext;
use std::sync::Arc;
use std::time::Duration;
use tokio::time::Instant;

/// The process-wide V8 start: a second `Once` here set the flags after another test had
/// started V8, which aborts the process (`Check failed: !IsFrozen()`).
fn init_v8_platform() {
    crate::test_utils::init_v8_platform();
}

fn spawn_runtime(name: &str) -> (LanguageRuntimeHandle, tempfile::TempDir) {
    init_v8_platform();
    let dir = tempfile::tempdir().unwrap();
    let handle =
        LanguageRuntimeHandle::spawn(name.to_string(), dir.path().to_path_buf(), false).unwrap();
    (handle, dir)
}

/// The call deadline of the calls whose expiry a test asserts. Only those calls get it: a call
/// that must start is sent on the handle's default deadline, which no scheduling delay
/// reaches.
const SHORT_DEADLINE: Duration = Duration::from_millis(200);

/// The same runtime, queue and running marker, with `SHORT_DEADLINE` for the calls sent
/// through it.
fn short(handle: &LanguageRuntimeHandle) -> LanguageRuntimeHandle {
    handle.clone().with_call_deadline(SHORT_DEADLINE)
}

/// Spawns a runtime and waits until it answers a call. A call sent to a runtime still
/// starting its isolate waits for that, and the wait counts against the deadline.
pub(super) async fn spawn_warm_runtime(name: &str) -> (LanguageRuntimeHandle, tempfile::TempDir) {
    let (handle, dir) = spawn_runtime(name);
    within(
        Duration::from_secs(10),
        "the runtime's start",
        handle.execute("0".into()),
    )
    .await
    .expect("the runtime answers its first call");
    (handle, dir)
}

/// Polls `ready` every 2 ms until it holds. `what` names it in the failure when it does not
/// within 10 s: the limit only bounds a failing test.
pub(super) async fn until(what: &str, mut ready: impl FnMut() -> bool) {
    within(Duration::from_secs(10), what, async {
        while !ready() {
            tokio::time::sleep(Duration::from_millis(2)).await;
        }
    })
    .await;
}

/// Waits until the runtime has started an ordered call (its script begins in the same poll
/// that sets the marker): a call sent now queues behind it.
async fn ordered_call_started(handle: &LanguageRuntimeHandle) {
    let running = handle.running_request();
    until("an ordered call to start", || {
        running.lock().unwrap().ordered.is_some()
    })
    .await;
}

/// Waits until the runtime has started `n` concurrent calls that have not ended.
async fn concurrent_calls_started(handle: &LanguageRuntimeHandle, n: usize) {
    let running = handle.running_request();
    until("the concurrent calls to start", || {
        running.lock().unwrap().concurrent.len() >= n
    })
    .await;
}

/// Waits until the runtime has been sent `n` calls it has not started: they are in its
/// channel or its queue. `send` puts the report's entry and the request in the channel under
/// one hold of the report's lock, so a depth seen here counts requests already in the channel.
async fn calls_waiting(handle: &LanguageRuntimeHandle, n: usize) {
    until("the calls to be queued", || {
        handle.queue_snapshot().is_some_and(|q| q.depth >= n)
    })
    .await;
}

/// Waits until `globalThis.__log`, read by a concurrent call, is `expected`:
/// the calls that push to it have started.
async fn log_reaches(handle: &LanguageRuntimeHandle, expected: &str) {
    within(Duration::from_secs(10), expected, async {
        loop {
            let log = concurrent(handle, "JSON.stringify(globalThis.__log)".into()).await;
            if log.expect("the log check answers").trim() == expected {
                return;
            }
            tokio::time::sleep(Duration::from_millis(2)).await;
        }
    })
    .await;
}

/// The CPU time, user and system, of the one thread of this process named
/// `name` (a runtime's thread is `lang-` plus the first 8 characters of its
/// address): other tests running in parallel do not count.
#[cfg(target_os = "linux")]
fn runtime_thread_cpu_time(name: &str) -> Duration {
    let threads = std::fs::read_dir("/proc/self/task").unwrap();
    let stats: Vec<String> = threads
        .filter_map(|t| {
            let path = t.ok()?.path();
            let comm = std::fs::read_to_string(path.join("comm")).ok()?;
            (comm.trim() == name).then(|| std::fs::read_to_string(path.join("stat")).ok())?
        })
        .collect();
    assert_eq!(stats.len(), 1, "one thread named {name}");
    // utime and stime are fields 14 and 15, counted after the ")" that ends
    // the thread name.
    let fields: Vec<u64> = stats[0]
        .rsplit_once(')')
        .unwrap()
        .1
        .split_whitespace()
        .skip(11)
        .take(2)
        .map(|f| f.parse().unwrap())
        .collect();
    // SAFETY: sysconf reads a constant.
    let ticks_per_second = unsafe { libc::sysconf(libc::_SC_CLK_TCK) } as u64;
    Duration::from_millis((fields[0] + fields[1]) * 1000 / ticks_per_second)
}

/// Drops the last handle and waits for the runtime to end: the runtime holds
/// its clone of the running request until `process_requests` returns.
async fn drop_and_await_end(handle: LanguageRuntimeHandle) {
    let running = handle.running_request();
    drop(handle);
    within(Duration::from_secs(10), "the runtime's end", async {
        while Arc::strong_count(&running) > 1 {
            tokio::time::sleep(Duration::from_millis(2)).await;
        }
    })
    .await;
}

/// A JS expression that resolves after `ms` without using the CPU: a file-storage upload,
/// a zome call or an HTTP round trip as the language sees it.
fn sleep_js(ms: u64) -> String {
    format!("await new Promise((resolve) => setTimeout(resolve, {ms}))")
}

/// A concurrent call as the main agent (`CallKind::Concurrent`): the read sent
/// beside other calls in the tests below.
async fn concurrent(handle: &LanguageRuntimeHandle, script: String) -> Result<String, String> {
    handle
        .call(script, AgentContext::main_agent(), CallKind::Concurrent)
        .await
}

/// `n` calls, sent in order; each logs its index when it starts and when it ends, after
/// awaiting a latency that differs from call to call. Returns the start and end logs.
async fn ordered_burst(handle: &LanguageRuntimeHandle, n: usize) -> (Vec<usize>, Vec<usize>) {
    handle
        .execute("(globalThis.__started = [], globalThis.__ended = [], 0)".into())
        .await
        .unwrap();
    let calls = (0..n).map(|i| {
        // "+x" on even calls, "-x" on odd ones, with latencies of 0..47 ms out of order.
        let op = if i % 2 == 0 { "+x" } else { "-x" };
        let latency = (i * 37) % 48;
        handle.execute(format!(
            r#"(async () => {{
                globalThis.__started.push({i});
                {sleep};
                globalThis.__ended.push({i});
                return "{op}";
            }})()"#,
            sleep = sleep_js(latency as u64)
        ))
    });
    for result in futures::future::join_all(calls).await {
        result.expect("every call in the burst succeeds");
    }
    let raw = handle
        .execute("JSON.stringify([globalThis.__started, globalThis.__ended])".into())
        .await
        .unwrap();
    serde_json::from_str(&raw).unwrap()
}

// ---------------------------------------------------------------------------
// Contract
// ---------------------------------------------------------------------------

/// Bounds a test that would otherwise wait for ever on a call that never returns.
async fn within<T>(limit: Duration, what: &str, fut: impl std::future::Future<Output = T>) -> T {
    tokio::time::timeout(limit, fut)
        .await
        .unwrap_or_else(|_| panic!("{what} did not return within {limit:?}"))
}

/// `setup_agent` makes new keys for the process's main agent. A test that calls it and then
/// acts as an agent holds this to its end, so another test's keys do not replace its own
/// under it when the tests run in one process side by side.
static AGENT_KEYS: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

/// Two managed users, Alice and Bob, with their own keys. Returns their DIDs.
fn two_users() -> (String, String) {
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    let user = |name: &str| {
        crate::test_utils::create_test_user(&format!("{name}.{}@example.org", uuid::Uuid::new_v4()))
    };
    (user("alice"), user("bob"))
}

struct SignerOutcome {
    /// `None`: her caller dropped the call before it ended.
    alice: Option<Result<String, String>>,
    bob: Result<String, String>,
    /// The author of the expression Alice's call signed after its await.
    signer: String,
}

/// Alice's call awaits 300 ms, then signs an expression; her caller drops the call (as an
/// outer timeout or a dropped request handler does) once it has started. Bob's call is sent
/// then and awaits 100 ms. Returns both outcomes and the agent Alice's call signed as.
async fn signer_of_a_call_whose_caller_has_gone(
    handle: &LanguageRuntimeHandle,
    alice: &str,
    bob: &str,
) -> SignerOutcome {
    handle
        .execute("(globalThis.__signer = null, 0)".into())
        .await
        .unwrap();
    let alice_call = tokio::spawn({
        let handle = handle.clone();
        let script = format!(
            r#"(async () => {{
                {};
                globalThis.__signer = AGENT.createSignedExpression({{ note: "from alice" }}).author;
                return "signed";
            }})()"#,
            sleep_js(300)
        );
        let alice = alice.to_string();
        async move {
            handle
                .execute_with_context(script, AgentContext::managed(alice))
                .await
        }
    });
    ordered_call_started(handle).await;
    alice_call.abort();
    // `None` when the abort took: her call had not ended.
    let alice_outcome = alice_call.await.ok();
    let bob_outcome = handle
        .execute_with_context(
            format!("({}, AGENT.did())", sleep_js(100)),
            AgentContext::managed(bob.to_string()),
        )
        .await;
    let signer = handle
        .execute("String(globalThis.__signer)".into())
        .await
        .unwrap()
        .trim()
        .to_string();
    SignerOutcome {
        alice: alice_outcome,
        bob: bob_outcome,
        signer,
    }
}

/// The hung call keeps its language and its own caller: nothing can tell it from a slow call.
/// The call queued behind it gets an error once the hung call has run for the deadline.
#[tokio::test(flavor = "multi_thread")]
async fn a_call_queued_behind_a_hung_call_gets_an_error_at_the_deadline() {
    let (handle, _dir) = spawn_warm_runtime("QmDeadlineHung").await;

    let hung = {
        let handle = handle.clone();
        tokio::spawn(async move { handle.execute("await new Promise(() => {})".into()).await })
    };
    ordered_call_started(&handle).await;
    let t = Instant::now();
    let behind = within(
        Duration::from_secs(10),
        "the call queued behind it",
        async { short(&handle).execute("1 + 1".into()).await },
    )
    .await;
    let waited = t.elapsed();

    let error = behind.expect_err("the call behind a hung call returns an error");
    assert!(error.contains("deadline"), "unexpected error: {error}");
    assert!(
        waited < Duration::from_secs(2),
        "the call behind waited {waited:?}, past the hung call's deadline"
    );
    // Past the deadline: the hung call's own caller must not have been answered.
    tokio::time::sleep(SHORT_DEADLINE).await;
    assert!(
        !hung.is_finished(),
        "the hung call's own caller got an answer: {:?}",
        hung.await
    );
    hung.abort();
}

/// A call that runs past the deadline answers its caller. The call queued behind it gets an
/// error and is never run, so its caller can retry without doing the work twice.
#[tokio::test(flavor = "multi_thread")]
async fn a_call_still_queued_at_its_deadline_is_not_run() {
    let (handle, _dir) = spawn_warm_runtime("QmDeadlineQueued").await;

    // Holds the isolate's thread for 800 ms: nothing on that thread can interrupt it.
    let busy = {
        let handle = handle.clone();
        tokio::spawn(async move {
            let t = Instant::now();
            let r = handle
                .execute(
                    "(() => { const end = Date.now() + 800; while (Date.now() < end) {} return 1; })()"
                        .into(),
                )
                .await;
            (t.elapsed(), r)
        })
    };
    ordered_call_started(&handle).await;
    let t = Instant::now();
    let queued = within(Duration::from_secs(10), "the queued call", async {
        short(&handle)
            .execute("(globalThis.__queuedRan = true)".into())
            .await
    })
    .await;
    let queued_after = t.elapsed();
    let (busy_after, busy) = within(Duration::from_secs(10), "the busy call", busy)
        .await
        .unwrap();

    assert_eq!(busy.expect("the busy call answers its caller").trim(), "1");
    assert!(busy_after >= Duration::from_millis(750), "{busy_after:?}");
    assert!(queued
        .expect_err("the call ahead ran past the deadline")
        .contains("deadline"));
    assert!(
        queued_after < Duration::from_millis(600),
        "the queued caller waited {queued_after:?}, past the deadline"
    );
    let ran = within(Duration::from_secs(10), "the check", async {
        handle
            .execute("String(globalThis.__queuedRan === true)".into())
            .await
    })
    .await
    .unwrap();
    assert_eq!(ran.trim(), "false", "a call ran after its caller gave up");
}

/// A file-storage upload makes one zome call per chunk inside one call: its total time is not
/// bounded, and its caller must get the address.
#[tokio::test(flavor = "multi_thread")]
async fn a_call_that_keeps_making_progress_past_the_deadline_returns_its_result() {
    let (handle, _dir) = spawn_warm_runtime("QmDeadlineLong").await;

    // The one call that must start on the short deadline: the test is that a call running
    // past it is not cut off, so no other deadline can stand in for it. The runtime is idle
    // and warm, so the call starts at once.
    let t = Instant::now();
    let upload = within(Duration::from_secs(10), "the upload", async {
        short(&handle)
            .execute(format!(
                r#"(async () => {{
                    for (let i = 0; i < 10; i++) {{ {}; }}
                    return "address";
                }})()"#,
                sleep_js(50)
            ))
            .await
    })
    .await;

    assert_eq!(
        upload.expect("the upload answers its caller").trim(),
        "address"
    );
    assert!(
        t.elapsed() >= Duration::from_millis(500),
        "{:?}",
        t.elapsed()
    );
}

/// While the running call is past the deadline, a new call fails at once and is not queued:
/// retries during a hang do not pile up in the channel.
#[tokio::test]
async fn a_call_sent_while_the_running_call_is_past_the_deadline_is_not_queued() {
    let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel();
    let handle = LanguageRuntimeHandle::from_channel("QmDeadlinePileUp".into(), tx)
        .with_call_deadline(Duration::from_millis(500));
    let running = handle.running_request();

    // A call that has run for 100 ms: the next call is queued behind it.
    running.lock().unwrap().ordered = Some((u64::MAX, Instant::now() - Duration::from_millis(100)));
    let queued = tokio::spawn({
        let handle = handle.clone();
        async move { handle.execute("1 + 1".into()).await }
    });
    within(Duration::from_secs(1), "the queued request", rx.recv())
        .await
        .expect("the call is queued");

    // The same call, 1 s on.
    running.lock().unwrap().ordered = Some((u64::MAX, Instant::now() - Duration::from_secs(1)));
    let refused = within(Duration::from_secs(1), "the refused call", async {
        handle.execute("1 + 1".into()).await
    })
    .await;
    assert!(refused
        .expect_err("the running call is past the deadline")
        .contains("deadline"));
    assert!(rx.try_recv().is_err(), "the refused call was queued");
    queued.abort();
}

/// The deadline follows the tokio clock: under a paused clock, a queued call that never
/// starts gets its error once the clock reaches the deadline, with no real wait.
#[tokio::test(start_paused = true)]
async fn the_deadline_follows_the_paused_tokio_clock() {
    let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel();
    let handle = LanguageRuntimeHandle::from_channel("QmDeadlinePausedClock".into(), tx);
    let real_start = std::time::Instant::now();
    let call = tokio::spawn({
        let handle = handle.clone();
        async move { handle.execute("1 + 1".into()).await }
    });
    // Held, never started: the caller waits for its start deadline.
    let _request = rx.recv().await.expect("the call is queued");
    let error = call.await.unwrap().expect_err("the call never started");
    assert!(error.contains("did not start the call"), "{error}");
    assert!(
        real_start.elapsed() < Duration::from_secs(10),
        "the 60 s deadline took {:?} of real time",
        real_start.elapsed()
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn calls_to_one_language_start_and_finish_in_send_order() {
    let (handle, _dir) = spawn_runtime("QmDeadlineOrder");
    let (started, ended) = ordered_burst(&handle, 20).await;
    let sent: Vec<usize> = (0..20).collect();
    assert_eq!(
        started, sent,
        "the language received the calls out of order"
    );
    assert_eq!(ended, sent, "a later call finished before an earlier one");
}

/// A commit whose caller has gone (an outer timeout) is queued again with the diffs made since.
/// The call still running must land before that retry, not after it.
#[tokio::test(flavor = "multi_thread")]
async fn a_started_call_whose_caller_has_gone_ends_before_the_next_call_starts() {
    let (handle, _dir) = spawn_runtime("QmDeadlineLateCommit");
    handle
        .execute("(globalThis.__log = [], 0)".into())
        .await
        .unwrap();

    let late = tokio::spawn({
        let handle = handle.clone();
        let script = format!("({}, globalThis.__log.push('+x landed'), 0)", sleep_js(300));
        async move { handle.execute(script).await }
    });
    // Its caller gives up once it runs, before it ends (an outer timeout, a dropped handler).
    ordered_call_started(&handle).await;
    late.abort();
    assert!(
        late.await.is_err_and(|e| e.is_cancelled()),
        "the caller gave up before the commit ended"
    );
    within(Duration::from_secs(10), "the retry", async {
        handle
            .execute("(globalThis.__log.push('+x -x landed'), 0)".into())
            .await
    })
    .await
    .expect("the retry runs");

    let log = handle
        .execute("JSON.stringify(globalThis.__log)".into())
        .await
        .unwrap();
    assert_eq!(log.trim(), r#"["+x landed","+x -x landed"]"#);
}

#[tokio::test(flavor = "multi_thread")]
async fn a_started_call_whose_caller_has_gone_signs_as_its_own_agent() {
    let _keys = AGENT_KEYS.lock().await;
    let (alice, bob) = two_users();
    let (handle, _dir) = spawn_runtime("QmDeadlineAgent");

    let outcome = within(
        Duration::from_secs(10),
        "the two calls",
        signer_of_a_call_whose_caller_has_gone(&handle, &alice, &bob),
    )
    .await;

    assert!(outcome.alice.is_none(), "alice's caller gave up first");
    assert_eq!(outcome.bob.expect("bob's call runs").trim(), bob);
    assert_eq!(
        outcome.signer, alice,
        "alice's call signed as another agent after her caller had gone"
    );
}

// ---------------------------------------------------------------------------
// Reads run beside other calls
// ---------------------------------------------------------------------------

/// An expression read does not wait for a slow call to the same language: a model query's
/// expression reads used to queue behind every upload and commit.
#[tokio::test(flavor = "multi_thread")]
async fn a_read_does_not_wait_for_a_slow_call() {
    let (handle, _dir) = spawn_runtime("QmConcurrentRead");
    let slow = {
        let handle = handle.clone();
        tokio::spawn(async move {
            handle
                .execute(format!("({}, \"slow\")", sleep_js(1000)))
                .await
        })
    };
    ordered_call_started(&handle).await;

    let t = Instant::now();
    let read = within(
        Duration::from_secs(10),
        "the read",
        concurrent(&handle, "1 + 1".into()),
    )
    .await;
    let read_after = t.elapsed();

    assert_eq!(read.expect("the read answers").trim(), "2");
    assert!(
        read_after < Duration::from_millis(500),
        "the read waited {read_after:?} for the slow call"
    );
    let slow = within(Duration::from_secs(10), "the slow call", slow)
        .await
        .unwrap();
    assert_eq!(slow.expect("the slow call answers").trim(), "slow");
}

/// A JS expression that resolves once `globalThis.__release` is set: a call that stays
/// pending until the test lets it end.
fn pending_until_released_js() -> String {
    "await new Promise((resolve) => { const t = setInterval(() => { \
       if (globalThis.__release) { clearInterval(t); resolve(); } }, 2); })"
        .to_string()
}

/// A read is not queued behind a call to its language that is still pending, an ordered
/// call or another read: it answers while both are pending, by order, with no time bound
/// (`reads_to_one_language_overlap` measures the overlap in the nightly). Read one at a time,
/// the second read would wait for calls that end only after it, and never answer.
#[tokio::test(flavor = "multi_thread")]
async fn a_read_answers_while_other_calls_to_its_language_are_pending() {
    let (handle, _dir) = spawn_runtime("QmConcurrentPending");
    let pending = |kind: CallKind, value: &str| {
        let handle = handle.clone();
        let script = format!("({}, \"{value}\")", pending_until_released_js());
        tokio::spawn(async move { handle.call(script, AgentContext::main_agent(), kind).await })
    };
    let ordered = pending(CallKind::Ordered, "ordered");
    ordered_call_started(&handle).await;
    let first_read = pending(CallKind::Concurrent, "first read");
    concurrent_calls_started(&handle, 1).await;

    let read = within(
        Duration::from_secs(10),
        "the read beside the pending calls",
        concurrent(&handle, "1 + 1".into()),
    )
    .await;
    assert_eq!(read.expect("the read answers").trim(), "2");
    assert!(
        !ordered.is_finished(),
        "the ordered call ended before its release"
    );
    assert!(
        !first_read.is_finished(),
        "the first read ended before its release"
    );

    concurrent(&handle, "(globalThis.__release = true, 0)".into())
        .await
        .expect("the release answers");
    let (ordered, first_read) = within(
        Duration::from_secs(10),
        "the released calls",
        futures::future::join(ordered, first_read),
    )
    .await;
    assert_eq!(
        ordered.unwrap().expect("the ordered call answers").trim(),
        "ordered"
    );
    assert_eq!(
        first_read.unwrap().expect("the first read answers").trim(),
        "first read"
    );
}

/// Reads overlap each other: 8 reads that each await 250 ms end together.
#[tokio::test(flavor = "multi_thread")]
async fn reads_to_one_language_overlap() {
    let (handle, _dir) = spawn_runtime("QmConcurrentReads");
    let t = Instant::now();
    let reads = (0..8).map(|i| concurrent(&handle, format!("({}, {i})", sleep_js(250))));
    let results = within(
        Duration::from_secs(10),
        "the reads",
        futures::future::join_all(reads),
    )
    .await;
    let wall = t.elapsed();

    for (i, result) in results.into_iter().enumerate() {
        assert_eq!(result.expect("every read answers").trim(), i.to_string());
    }
    assert!(
        wall < Duration::from_millis(1000),
        "8 reads of 250 ms took {wall:?}: they ran one at a time"
    );
}

/// A call that reads the agent it acts as, awaits `ms`, reads it again and signs. Logs `label`
/// in `globalThis.__ends` when it ends. Returns `[did before, did after, author]`.
fn agent_probe_js(label: &str, ms: u64) -> String {
    format!(
        r#"(async () => {{
            const before = AGENT.did();
            {sleep};
            const after = AGENT.did();
            const author = AGENT.createSignedExpression({{ note: "{label}" }}).author;
            globalThis.__ends.push("{label}");
            return JSON.stringify([before, after, author]);
        }})()"#,
        sleep = sleep_js(ms)
    )
}

/// Calls that overlap act each as its own agent, also after an await: Alice's call awaits
/// while a read as the main agent and a read as Bob start and end.
#[tokio::test(flavor = "multi_thread")]
async fn overlapping_calls_each_act_as_their_own_agent() {
    let _keys = AGENT_KEYS.lock().await;
    let (alice, bob) = two_users();
    let main = crate::agent::did();
    let (handle, _dir) = spawn_runtime("QmConcurrentAgents");
    handle
        .execute("(globalThis.__ends = [], 0)".into())
        .await
        .unwrap();

    // Alice: 0 to 500 ms. The main agent starts once Alice's call runs: 300 ms. Bob starts
    // once the main agent's call runs: 100 ms.
    let alice_call = handle.execute_with_context(
        agent_probe_js("alice", 500),
        AgentContext::managed(alice.clone()),
    );
    let main_call = async {
        ordered_call_started(&handle).await;
        concurrent(&handle, agent_probe_js("main", 300)).await
    };
    let bob_call = async {
        concurrent_calls_started(&handle, 1).await;
        handle
            .call(
                agent_probe_js("bob", 100),
                AgentContext::managed(bob.clone()),
                CallKind::Concurrent,
            )
            .await
    };
    let (alice_seen, main_seen, bob_seen) = within(
        Duration::from_secs(10),
        "the three calls",
        futures::future::join3(alice_call, main_call, bob_call),
    )
    .await;

    let seen = |result: Result<String, String>| -> Vec<String> {
        serde_json::from_str(result.expect("the call answers").trim()).unwrap()
    };
    assert_eq!(seen(alice_seen), vec![alice.clone(); 3], "alice's call");
    assert_eq!(
        seen(main_seen),
        vec![main.clone(); 3],
        "the main agent's call"
    );
    assert_eq!(seen(bob_seen), vec![bob.clone(); 3], "bob's call");
    let ends = handle
        .execute("JSON.stringify(globalThis.__ends)".into())
        .await
        .unwrap();
    assert_eq!(
        ends.trim(),
        r#"["bob","main","alice"]"#,
        "the calls did not overlap"
    );
}

/// Calls other than reads (commits, uploads, sync) still start and end in send order while
/// reads run beside them.
#[tokio::test(flavor = "multi_thread")]
async fn writes_stay_in_send_order_while_reads_run_beside_them() {
    let (handle, _dir) = spawn_runtime("QmConcurrentOrder");
    let reads = (0..20).map(|i| {
        let latency = (i * 29) % 40;
        concurrent(&handle, format!("({}, {i})", sleep_js(latency)))
    });
    let ((started, ended), reads) = within(
        Duration::from_secs(20),
        "the burst",
        futures::future::join(ordered_burst(&handle, 20), futures::future::join_all(reads)),
    )
    .await;

    let sent: Vec<usize> = (0..20).collect();
    assert_eq!(
        started, sent,
        "the language received the writes out of order"
    );
    assert_eq!(ended, sent, "a later write finished before an earlier one");
    for (i, read) in reads.into_iter().enumerate() {
        assert_eq!(read.expect("every read answers").trim(), i.to_string());
    }
}

/// The other direction: a commit sent after a slow read does not wait for it. A 20-person
/// call queued every telepresence signal behind commits and syncs (#1856).
#[tokio::test(flavor = "multi_thread")]
async fn a_call_sent_after_a_slow_concurrent_call_does_not_wait_for_it() {
    let (handle, _dir) = spawn_runtime("QmConcurrentBeforeOrdered");
    let slow = {
        let handle = handle.clone();
        tokio::spawn(
            async move { concurrent(&handle, format!("({}, \"slow\")", sleep_js(1000))).await },
        )
    };
    concurrent_calls_started(&handle, 1).await;

    let t = Instant::now();
    let commit = within(
        Duration::from_secs(10),
        "the ordered call",
        handle.execute("1 + 1".into()),
    )
    .await;
    let commit_after = t.elapsed();

    assert_eq!(commit.expect("the ordered call answers").trim(), "2");
    assert!(
        commit_after < Duration::from_millis(500),
        "the ordered call waited {commit_after:?} for the slow concurrent call"
    );
    let slow = within(Duration::from_secs(10), "the slow call", slow)
        .await
        .unwrap();
    assert_eq!(slow.expect("the slow call answers").trim(), "slow");
}

/// `finish` clears a call's running marker and sends its result under the one
/// lock. A caller whose deadline check runs in what was once the gap between
/// the two — marker gone, result on its way — takes the delivered result, not
/// "did not start" (a retried write would then apply twice). Played
/// deterministically: the thread below holds the lock across the call's whole
/// wait; the test sends the result, then the thread releases — the state the
/// waiter sees after `finish` — so the waiter's next check finds the marker gone, the deadline
/// (zero) past, and the result already there. Without the `try_recv`, the call
/// would return the "did not start" error below.
#[tokio::test(flavor = "multi_thread")]
async fn a_call_finished_as_its_deadline_passes_returns_its_result() {
    let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel();
    let handle = LanguageRuntimeHandle::from_channel("QmFinishRace".into(), tx)
        .with_call_deadline(Duration::ZERO);
    let running = handle.running_request();

    let (held_tx, held_rx) = std::sync::mpsc::channel::<()>();
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let holder = std::thread::spawn(move || {
        let _guard = running.lock().unwrap();
        held_tx.send(()).unwrap();
        release_rx.recv().unwrap();
    });
    held_rx.recv().unwrap();

    // Concurrent: `send`'s admission check does not lock for it, so the request
    // is queued while the thread holds `running`.
    let call = tokio::spawn({
        let handle = handle.clone();
        async move { concurrent(&handle, "1 + 1".into()).await }
    });
    let request = within(Duration::from_secs(5), "the request", rx.recv())
        .await
        .expect("the call is queued");

    // `finish` with the marker never set: the result sent under the lock the
    // waiter needs for its check, held past the deadline, then released.
    request.response_tx.send(Ok("2".to_string())).unwrap();
    release_tx.send(()).unwrap();
    holder.join().unwrap();

    let result = within(Duration::from_secs(10), "the call", call)
        .await
        .expect("the call task completes");
    assert_eq!(result.expect("the finished call answers").trim(), "2");
}

/// At the in-flight bound, the next concurrent call waits until a running one ends, without
/// holding up ordered calls: a burst cannot grow one runtime's futures without bound.
#[tokio::test(flavor = "multi_thread")]
async fn the_concurrent_call_past_the_bound_waits_for_a_slot() {
    let (handle, _dir) = spawn_runtime("QmConcurrentBound");
    handle
        .execute("(globalThis.__started = [], globalThis.__release = [], 0)".into())
        .await
        .unwrap();
    let gated = |i: usize| {
        let handle = handle.clone();
        tokio::spawn(async move {
            concurrent(
                &handle,
                format!(
                    r#"(async () => {{
                        globalThis.__started.push({i});
                        await new Promise((resolve) => globalThis.__release.push(resolve));
                        return {i};
                    }})()"#
                ),
            )
            .await
        })
    };
    let mut calls: Vec<_> = (0..MAX_CONCURRENT_CALLS).map(gated).collect();

    // Wait until all of them run.
    let started = || async {
        handle
            .execute("globalThis.__started.length".into())
            .await
            .unwrap()
            .trim()
            .parse::<usize>()
            .unwrap()
    };
    concurrent_calls_started(&handle, MAX_CONCURRENT_CALLS).await;

    // The call past the bound waits, and an ordered call does not wait for it. A depth the
    // queue report shows means the call is already in the runtime's channel (`send` puts the
    // entry and the request there under one lock), so the ordered call `started` sends is
    // behind it: the runtime takes requests in send order, so `started` is answered after the
    // runtime has taken the call in and held it back, and an ordered call is not held up by a
    // waiting concurrent one.
    let waiting = gated(MAX_CONCURRENT_CALLS);
    calls_waiting(&handle, 1).await;
    assert_eq!(
        started().await,
        MAX_CONCURRENT_CALLS,
        "a call past the bound started"
    );
    assert!(!waiting.is_finished(), "the call past the bound answered");

    // Release all of them; the waiting call takes the freed slot. It starts only after
    // this release, so a second release ends its wait too.
    handle
        .execute(
            "(globalThis.__release.forEach((resolve) => resolve()), globalThis.__release.splice(0), 0)"
                .into(),
        )
        .await
        .unwrap();
    let deadline = Instant::now() + Duration::from_secs(10);
    while started().await == MAX_CONCURRENT_CALLS {
        assert!(Instant::now() < deadline, "the waiting call never started");
        tokio::time::sleep(Duration::from_millis(2)).await;
    }
    handle
        .execute(
            "(globalThis.__release.forEach((resolve) => resolve()), globalThis.__release.splice(0), 0)"
                .into(),
        )
        .await
        .unwrap();
    let waited = within(Duration::from_secs(10), "the call past the bound", waiting)
        .await
        .unwrap();
    assert_eq!(
        waited.expect("the call past the bound answers").trim(),
        MAX_CONCURRENT_CALLS.to_string()
    );
    for call in calls.drain(..) {
        within(Duration::from_secs(10), "a gated call", call)
            .await
            .unwrap()
            .expect("a gated call answers");
    }
}

/// A read that cannot start by the deadline (a call holds the isolate's thread) gets an error
/// and is never run.
#[tokio::test(flavor = "multi_thread")]
async fn a_read_that_cannot_start_by_the_deadline_gets_an_error_and_is_not_run() {
    let (handle, dir) = spawn_warm_runtime("QmConcurrentReadDeadline").await;
    handle
        .execute("(globalThis.__ran = [], 0)".into())
        .await
        .unwrap();

    // The call holds the thread until the test opens the gate, which it does only
    // after the read has returned: the read's error comes at its deadline, not
    // when the call ends.
    let (blocker, gate) = hold_the_thread(&handle, dir.path()).await;
    let read = within(Duration::from_secs(10), "the read", async {
        concurrent(&short(&handle), "(globalThis.__readRan = true)".into()).await
    })
    .await;
    std::fs::write(&gate, b"").unwrap();
    blocker_ends(blocker).await;

    assert!(read
        .expect_err("the read could not start by its deadline")
        .contains("deadline"));
    let ran = handle
        .execute("String(globalThis.__readRan === true)".into())
        .await
        .unwrap();
    assert_eq!(ran.trim(), "false", "a read ran after its caller gave up");
}

/// A JS expression that holds the isolate's thread for `ms`, after logging `label` in
/// `globalThis.__ran`, and returns `label`.
fn busy_js(label: &str, ms: u64) -> String {
    format!(
        r#"(() => {{
            globalThis.__ran.push("{label}");
            const end = Date.now() + {ms};
            while (Date.now() < end) {{}}
            return "{label}";
        }})()"#
    )
}

/// A JS expression that holds the isolate's thread until the file at `gate` exists (10 s at
/// most, which only bounds a failing test), after logging `label` in `globalThis.__ran`, and
/// returns `label`.
fn held_js(label: &str, gate: &std::path::Path) -> String {
    format!(
        r#"(() => {{
            globalThis.__ran.push("{label}");
            const end = Date.now() + 10000;
            while (Date.now() < end) {{
                try {{ Deno.statSync({path}); break; }} catch {{}}
            }}
            return "{label}";
        }})()"#,
        path = serde_json::to_string(gate.to_str().unwrap()).unwrap()
    )
}

/// Sends an ordered call that holds the thread until the test opens the gate (writes the file
/// at the returned path), and waits until it runs. Every request sent before the gate opens
/// is in the channel when the runtime next receives: it admits them in one burst. The call
/// gives up after 10 s, which only bounds a failing test.
async fn hold_the_thread(
    handle: &LanguageRuntimeHandle,
    dir: &std::path::Path,
) -> (
    tokio::task::JoinHandle<Result<String, String>>,
    std::path::PathBuf,
) {
    let gate = dir.join("gate");
    let js = format!(
        r#"(() => {{
            globalThis.__ran.push("blocker");
            const end = Date.now() + 10000;
            while (Date.now() < end) {{
                try {{ Deno.statSync({path}); return "blocker"; }} catch {{}}
            }}
            return "the gate did not open";
        }})()"#,
        path = serde_json::to_string(gate.to_str().unwrap()).unwrap()
    );
    let blocker = {
        let handle = handle.clone();
        tokio::spawn(async move { handle.execute(js).await })
    };
    ordered_call_started(handle).await;
    (blocker, gate)
}

/// Waits for the blocker [`hold_the_thread`] sent, once its gate is open.
async fn blocker_ends(blocker: tokio::task::JoinHandle<Result<String, String>>) {
    let answer = within(Duration::from_secs(10), "the blocker", blocker)
        .await
        .unwrap()
        .expect("the blocker answers");
    assert_eq!(answer.trim(), "blocker");
}

/// Two reads admitted together: the first to start holds the thread past the deadline. The
/// other has not started, so its caller gets the deadline error, and it never runs.
#[tokio::test(flavor = "multi_thread")]
async fn a_read_admitted_beside_a_read_that_holds_the_thread_gets_an_error_at_the_deadline() {
    // The blocker holds the thread until both reads are in the channel; it is sent on the
    // default deadline, and only the reads carry the short one.
    let (handle, dir) = spawn_warm_runtime("QmReadBurstDeadline").await;
    let reads = handle
        .clone()
        .with_call_deadline(Duration::from_millis(300));
    handle
        .execute("(globalThis.__ran = [], 0)".into())
        .await
        .unwrap();

    let (blocker, gate) = hold_the_thread(&handle, dir.path()).await;
    // The read that starts holds the thread until the test opens this gate, which it
    // does after the other read has returned.
    let release = dir.path().join("release");
    let read = |label: &'static str| {
        let handle = reads.clone();
        let js = held_js(label, &release);
        tokio::spawn(async move { (label, concurrent(&handle, js).await) })
    };
    let (mut first, mut second) = (read("first"), read("second"));
    // Both are in the runtime's channel while the blocker holds the thread: the runtime
    // admits them in one burst when it ends.
    calls_waiting(&handle, 2).await;
    std::fs::write(&gate, b"").unwrap();
    // Either read may start first. The one that has not started returns at its deadline
    // while the other still holds the thread, so it is the first to return.
    let (first_returned, refused) =
        within(Duration::from_secs(10), "the first read to return", async {
            tokio::select! {
                r = &mut first => (0, r.unwrap()),
                r = &mut second => (1, r.unwrap()),
            }
        })
        .await;
    std::fs::write(&release, b"").unwrap();
    let started = within(
        Duration::from_secs(10),
        "the read that started",
        if first_returned == 0 { second } else { first },
    )
    .await
    .unwrap();
    blocker_ends(blocker).await;

    let error = refused.1.expect_err(
        "a read that had not started while another held the thread past the deadline answered",
    );
    assert!(error.contains("deadline"), "unexpected error: {error}");
    assert_eq!(
        started.1.expect("the read that started answers").trim(),
        started.0
    );
    let ran = handle
        .execute("JSON.stringify(globalThis.__ran)".into())
        .await
        .unwrap();
    assert_eq!(
        ran.trim(),
        format!(r#"["blocker","{}"]"#, started.0),
        "a read ran after its caller got the deadline error"
    );
}

/// A read whose caller stops waiting after the runtime admitted it, but before it started (a
/// read ahead of it holds the thread), is never run.
#[tokio::test(flavor = "multi_thread")]
async fn a_read_whose_caller_left_before_it_started_is_not_run() {
    let (handle, dir) = spawn_runtime("QmReadCallerLeft");
    handle
        .execute("(globalThis.__ran = [], 0)".into())
        .await
        .unwrap();

    let (blocker, gate) = hold_the_thread(&handle, dir.path()).await;
    // Sent while the blocker holds the thread, ahead of the read below: both are admitted when
    // it ends, and the holder starts first and holds the thread for 300 ms.
    let holder = {
        let handle = handle.clone();
        tokio::spawn(async move { concurrent(&handle, busy_js("holder", 300)).await })
    };
    calls_waiting(&handle, 1).await;
    let left = {
        let handle = handle.clone();
        tokio::spawn(async move {
            concurrent(&handle, "(globalThis.__ran.push(\"left\"), 0)".into()).await
        })
    };
    // The read itself is in the channel before its caller gives up: otherwise the abort could
    // land before the task first runs, and no request would ever be sent.
    calls_waiting(&handle, 2).await;
    std::fs::write(&gate, b"").unwrap();
    // Its caller gives up once the holder runs: after the admission, before the read can start.
    concurrent_calls_started(&handle, 1).await;
    left.abort();
    assert!(
        left.await.is_err_and(|e| e.is_cancelled()),
        "the read answered before its caller gave up"
    );
    within(Duration::from_secs(10), "the holder", holder)
        .await
        .unwrap()
        .expect("the holder answers");
    blocker_ends(blocker).await;

    let ran = handle
        .execute("JSON.stringify(globalThis.__ran)".into())
        .await
        .unwrap();
    assert_eq!(
        ran.trim(),
        r#"["blocker","holder"]"#,
        "a read ran after its caller had gone"
    );
}

// ---------------------------------------------------------------------------
// Isolate-level errors and WASM languages
// ---------------------------------------------------------------------------

/// A bundle whose top-level await can never settle stalls its module
/// evaluation: the load drives the evaluation itself (`JsCore::load_module_from_source`),
/// so the stall the event loop reports ends it instead of pending for ever.
/// Deno cannot retract the pending evaluation — it keeps reporting the stall on
/// every poll while the isolate is otherwise idle — so a load that fails this
/// way ends the language: the caller drops the handle, as
/// `LanguageController::load_language` does on any load error, the channel
/// closes and the runtime's thread ends.
#[tokio::test(flavor = "multi_thread")]
async fn a_module_stalled_on_top_level_await_fails_its_load() {
    let _keys = AGENT_KEYS.lock().await;
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    let address = "QmStalledLoad".to_string();
    let (handle, dir) = spawn_runtime(&address);
    let context = LanguageContext::new(
        crate::agent::did(),
        crate::agent::signing_key_id(),
        None,
        dir.path().to_path_buf(),
        address,
    );
    let bundle = "await new Promise(() => {});\nexport function init() {}\n";
    let result = within(
        Duration::from_secs(20),
        "the module load",
        handle.load_module(bundle.to_string(), context),
    )
    .await;
    let err = result.expect_err("the stalled module load fails");
    assert!(
        err.contains("never resolved") || err.contains("still pending"),
        "unexpected error: {err}"
    );

    drop_and_await_end(handle).await;
}

/// A stalled dynamic `import()` is an isolate-level error, not a call's — a
/// concurrent call that leaves one pending must not end the ordered call
/// running beside it. The ordered call keeps its slot until its own promise
/// settles: a call queued behind it does not start, and the call that stalled
/// stays pending with its own (never-settling) promise.
#[tokio::test(flavor = "multi_thread")]
async fn a_stalled_import_in_a_concurrent_call_does_not_free_the_ordered_call() {
    let (handle, dir) = spawn_runtime("QmImportStall");
    handle
        .execute("(globalThis.__log = [], 0)".into())
        .await
        .unwrap();
    // In the storage directory, the one path the sandbox may read.
    let stalled_module = dir.path().join("stalled.js");
    std::fs::write(
        &stalled_module,
        "await new Promise(() => {});\nexport const x = 1;\n",
    )
    .unwrap();
    let stalled_url = url::Url::from_file_path(&stalled_module).unwrap();

    // Ordered: starts, then awaits a resolver the test holds in a global.
    let ordered = {
        let handle = handle.clone();
        tokio::spawn(async move {
            handle
                .execute(
                    r#"(globalThis.__log.push("ordered"),
                        await new Promise((resolve) => (globalThis.__resolveOrdered = resolve)),
                        "ordered")"#
                        .into(),
                )
                .await
        })
    };
    log_reaches(&handle, r#"["ordered"]"#).await;

    // Concurrent: its `import()` stalls on the module's top-level await — the
    // event loop reports the stall as an isolate-level error.
    let stalled = {
        let handle = handle.clone();
        tokio::spawn(async move {
            concurrent(
                &handle,
                format!(r#"(globalThis.__log.push("stalled"), await import("{stalled_url}"))"#),
            )
            .await
        })
    };
    log_reaches(&handle, r#"["ordered","stalled"]"#).await;
    // Queued behind the ordered call: starts only when it ends.
    let behind = {
        let handle = handle.clone();
        tokio::spawn(async move {
            handle
                .execute(r#"(globalThis.__log.push("behind"), "behind")"#.into())
                .await
        })
    };
    // The loop now has nothing to do but report the stall: it waits for the
    // next request instead of polling again (`EventLoopFuture`), so the
    // process stays idle rather than spinning a core.
    #[cfg(target_os = "linux")]
    {
        let cpu_before = runtime_thread_cpu_time("lang-QmImport");
        tokio::time::sleep(Duration::from_millis(300)).await;
        let cpu_idle = runtime_thread_cpu_time("lang-QmImport") - cpu_before;
        assert!(
            cpu_idle < Duration::from_millis(150),
            "the runtime spun on the stall: {cpu_idle:?} of CPU in 300 ms idle"
        );
    }

    // The stall ended neither call: the ordered one still holds its slot, so
    // the queued call has not started, and the stalled call's own promise is
    // still pending.
    let log = within(Duration::from_secs(10), "the check", async {
        concurrent(&handle, "JSON.stringify(globalThis.__log)".into()).await
    })
    .await;
    assert_eq!(
        log.expect("the check answers").trim(),
        r#"["ordered","stalled"]"#,
        "a call ran before the ordered call's promise settled"
    );
    assert!(
        !ordered.is_finished(),
        "the ordered call ended on the stall"
    );
    assert!(!stalled.is_finished(), "the call that stalled answered");
    assert!(!behind.is_finished(), "the queued call answered");

    // A concurrent call starts a timer that resolves the global the ordered
    // call awaits, and returns: the timer still fires after the stall, with
    // no call sent to drive the loop. The ordered call ends with its own
    // result, then the queued call runs.
    concurrent(
        &handle,
        "(setTimeout(() => globalThis.__resolveOrdered(), 50), 0)".into(),
    )
    .await
    .unwrap();
    let ordered = within(Duration::from_secs(10), "the ordered call", ordered)
        .await
        .unwrap();
    assert_eq!(ordered.expect("the ordered call answers").trim(), "ordered");
    let behind = within(Duration::from_secs(10), "the call behind", behind)
        .await
        .unwrap();
    assert_eq!(behind.expect("the call behind answers").trim(), "behind");

    // The stalled call's promise never settles; the runtime ends with the isolate.
    stalled.abort();
    drop_and_await_end(handle).await;
}

/// An unhandled rejection is an isolate-level error, not a call's. A concurrent call that
/// leaves one behind must not end the ordered call running beside it: the ordered call keeps
/// its slot until its own promise settles, so a call queued behind it starts only after it,
/// and the offending call still answers its own caller. (Before `EventLoopErrors`, whichever
/// call's future polled the loop next took the error as its own result — ending a call whose
/// promise still ran and freeing its slot early.)
#[tokio::test(flavor = "multi_thread")]
async fn an_event_loop_error_in_a_concurrent_call_does_not_free_the_ordered_call() {
    let (handle, _dir) = spawn_runtime("QmEventLoopErr");
    handle
        .execute("(globalThis.__log = [], 0)".into())
        .await
        .unwrap();

    let ordered = {
        let handle = handle.clone();
        tokio::spawn(async move {
            handle
                .execute(format!(
                    "({}, globalThis.__log.push(\"ordered\"), \"ordered\")",
                    sleep_js(500)
                ))
                .await
        })
    };
    ordered_call_started(&handle).await;

    // Its own promise resolves; the rejected promise beside it is nobody's handler.
    let bad = within(Duration::from_secs(10), "the call that rejects", async {
        concurrent(
            &handle,
            "(Promise.reject(new Error(\"unhandled in test\")), \"bad done\")".into(),
        )
        .await
    })
    .await;
    assert_eq!(bad.expect("the call answers").trim(), "bad done");

    let behind = within(Duration::from_secs(10), "the call behind", async {
        handle
            .execute("(globalThis.__log.push(\"behind\"), \"behind\")".into())
            .await
    })
    .await;
    assert_eq!(behind.expect("the call behind answers").trim(), "behind");

    let ordered = within(Duration::from_secs(10), "the ordered call", ordered)
        .await
        .unwrap();
    assert_eq!(ordered.expect("the ordered call answers").trim(), "ordered");

    let log = handle
        .execute("JSON.stringify(globalThis.__log)".into())
        .await
        .unwrap();
    assert_eq!(
        log.trim(),
        r#"["ordered","behind"]"#,
        "the call behind ran before the ordered call ended: the event-loop error freed its slot"
    );
}

/// The generated bundle of `tests/rust-languages/test-wasm-language`, when
/// `bash tests/rust-languages/build.sh` has run — the JS suite
/// (`flat-language.test.ts`) gates on the same file.
fn wasm_language_bundle() -> Option<String> {
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../tests/rust-languages/test-wasm-language/build/bundle.js");
    std::fs::read_to_string(path).ok()
}

/// A Rust/ALDK (wasm-bindgen) language runs every call ordered, a `CallKind::Concurrent`
/// one included: wasm-bindgen-futures polls all of a module's futures from one queue that
/// does not restore each task's async context, and ALDK's async exports hold the instance's
/// lock across their awaits — a call beside another's reads would sign as the wrong agent,
/// and a sync export like `interactions()` would see the busy instance. Below, the read sent
/// concurrent still runs 600 ms when the create and the interactions() call behind it are
/// sent; both must wait for it, and the create must still sign as the managed user, not the
/// main agent.
#[tokio::test(flavor = "multi_thread")]
async fn a_wasm_language_runs_concurrent_calls_in_order_as_their_agents() {
    let Some(bundle) = wasm_language_bundle() else {
        eprintln!(
            "test-wasm-language bundle missing; run `bash tests/rust-languages/build.sh` — skipping"
        );
        return;
    };

    let _keys = AGENT_KEYS.lock().await;
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    let alice =
        crate::test_utils::create_test_user(&format!("alice.{}@example.org", uuid::Uuid::new_v4()));

    let address = "QmTestWasmOrdered".to_string();
    let (handle, dir) = spawn_runtime(&address);
    let context = LanguageContext::new(
        crate::agent::did(),
        crate::agent::signing_key_id(),
        None,
        dir.path().to_path_buf(),
        address.clone(),
    );
    handle
        .load_module(bundle, context.clone())
        .await
        .expect("the WASM bundle loads");
    handle
        .load_language(context.to_json())
        .await
        .expect("the language's init() runs");

    // Sent concurrent: would run beside the calls below on a JS language.
    let read = {
        let handle = handle.clone();
        tokio::spawn(async move {
            concurrent(
                &handle,
                "JSON.stringify(await globalThis.__ad4m_language_instance__.expressionGet(\"slow:600:x\"))"
                    .into(),
            )
            .await
        })
    };
    // The language runs it ordered, whatever the call says.
    ordered_call_started(&handle).await;

    // A sync export. Overlapping the read it would see the instance's lock
    // held (`try_with` → null); ordered, it runs after it and answers for real.
    let interactions = within(Duration::from_secs(10), "interactions", async {
        concurrent(
            &handle,
            "JSON.stringify(globalThis.__ad4m_language_instance__.interactions(\"expr://x\"))"
                .into(),
        )
        .await
    })
    .await;
    let interactions = interactions.expect("the interactions call answers");
    assert!(
        interactions.contains("echo"),
        "interactions() overlapped the read's lock and answered busy: {interactions}"
    );

    // Alice's create, sent while the read still runs, runs after it — and
    // signs as Alice, never as the agent whose call preceded it.
    let created = within(Duration::from_secs(10), "the create", async {
        handle
            .call(
                "globalThis.__ad4m_language_instance__.expressionCreate({note: \"from alice\"})"
                    .into(),
                AgentContext::managed(alice.clone()),
                CallKind::Concurrent,
            )
            .await
    })
    .await
    .expect("the create answers");
    let addr = created.trim().trim_matches('"').to_string();
    assert!(
        addr.starts_with("test:"),
        "unexpected expression address: {addr}"
    );

    let read = within(Duration::from_secs(10), "the slow read", read)
        .await
        .unwrap();
    read.expect("the read answers");

    let expression = handle
        .execute(format!(
            "JSON.stringify(await globalThis.__ad4m_language_instance__.expressionGet({}))",
            serde_json::to_string(&addr).unwrap()
        ))
        .await
        .expect("the get answers");

    let author = serde_json::from_str::<serde_json::Value>(&expression)
        .unwrap()
        .pointer("/author")
        .and_then(|a| a.as_str())
        .expect("the stored expression has an author")
        .to_string();
    assert_eq!(
        author, alice,
        "the create signed as {author}, not the managed user"
    );
}

/// A concurrent-marked call on a WASM language runs ordered, so its caller's
/// deadline is the ordered one: behind a running call already past the
/// deadline it is refused at once (not queued to wait out the concurrent
/// deadline); behind one approaching it, it gets the busy error when that
/// call passes the deadline — the error names the running call, not "did not
/// start". `set_wasm` plays `load_module`'s share of the flag.
#[tokio::test]
async fn a_concurrent_call_on_wasm_gets_the_ordered_deadline() {
    let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel();
    let handle = LanguageRuntimeHandle::from_channel("QmWasmDeadline".into(), tx)
        .with_call_deadline(Duration::from_millis(500));
    handle.set_wasm();
    let running = handle.running_request();

    // Already past the deadline: refused at once, never queued.
    running.lock().unwrap().ordered = Some((u64::MAX, Instant::now() - Duration::from_secs(1)));
    let refused = within(Duration::from_secs(1), "the refused call", async {
        concurrent(&handle, "1 + 1".into()).await
    })
    .await;
    assert!(refused
        .expect_err("the running call is past the deadline")
        .contains("is busy"));
    assert!(rx.try_recv().is_err(), "the refused call was queued");

    // Approaching it: the wait ends at the running call's deadline with the
    // busy error, not at the concurrent deadline with "did not start".
    running.lock().unwrap().ordered = Some((u64::MAX, Instant::now() - Duration::from_millis(450)));
    let queued = within(Duration::from_secs(1), "the queued call", async {
        concurrent(&handle, "1 + 1".into()).await
    })
    .await;
    assert!(queued
        .expect_err("the running call passed the deadline")
        .contains("is busy"));
}

// ---------------------------------------------------------------------------
// Benchmarks
// ---------------------------------------------------------------------------

const RUNS: usize = 5;

struct Stats {
    median: Duration,
    min: Duration,
    max: Duration,
}

fn stats(mut samples: Vec<Duration>) -> Stats {
    samples.sort();
    Stats {
        median: samples[samples.len() / 2],
        min: samples[0],
        max: samples[samples.len() - 1],
    }
}

fn report(scenario: &str, metric: &str, samples: Vec<Duration>) {
    let n = samples.len();
    let s = stats(samples);
    println!(
        "BENCH {scenario} | {metric} | n={n} | median {:.3} s | min {:.3} s | max {:.3} s",
        s.median.as_secs_f64(),
        s.min.as_secs_f64(),
        s.max.as_secs_f64()
    );
}

/// A: 16 slow calls in flight at once, each awaiting 1.4 s (an upload, not CPU).
#[tokio::test(flavor = "multi_thread")]
#[ignore]
async fn call_deadline_bench_a_concurrent_slow_reads() {
    const N: usize = 16;
    let mut wall = Vec::new();
    let mut per_call = Vec::new();
    for run in 0..RUNS {
        let (handle, _dir) = spawn_runtime(&format!("QmBenchA{run}"));
        let start = Instant::now();
        let calls = (0..N).map(|_| {
            let handle = handle.clone();
            async move {
                let t = Instant::now();
                handle
                    .execute(format!("({}, \"stored\")", sleep_js(1400)))
                    .await
                    .unwrap();
                t.elapsed()
            }
        });
        let latencies = futures::future::join_all(calls).await;
        wall.push(start.elapsed());
        per_call.extend(latencies);
        let _ = handle.teardown().await;
    }
    report("A", "wall time for 16 calls", wall);
    report("A", "latency per call", per_call);
}

/// B: a call that never resolves, then a fast call to the same language.
#[tokio::test(flavor = "multi_thread")]
#[ignore]
async fn call_deadline_bench_b_head_of_line() {
    // Longer than the deadline, so "after" shows the deadline and "before" shows the hang.
    const CAP: Duration = Duration::from_secs(70);
    let mut fast = Vec::new();
    let mut hung = Vec::new();
    let mut retry_answered = Vec::new();
    let mut retry_wall = Vec::new();
    for run in 0..RUNS {
        let (handle, _dir) = spawn_runtime(&format!("QmBenchB{run}"));
        let start = Instant::now();
        let hung_call = {
            let handle = handle.clone();
            tokio::spawn(async move {
                let r = handle.execute("await new Promise(() => {})".into()).await;
                (start.elapsed(), r)
            })
        };
        tokio::time::sleep(Duration::from_millis(50)).await;
        let t = Instant::now();
        let fast_outcome = tokio::time::timeout(CAP, handle.execute("1 + 1".into())).await;
        let fast_latency = t.elapsed();
        // Then 100 more calls, as retries arrive while the call still hangs: how many get an
        // answer within 1 s.
        let t = Instant::now();
        let retries =
            futures::future::join_all((0..100).map(|_| {
                tokio::time::timeout(Duration::from_secs(1), handle.execute("1 + 1".into()))
            }))
            .await;
        let answered = retries.iter().filter(|r| r.is_ok()).count();
        retry_answered.push(answered);
        retry_wall.push(t.elapsed());
        println!("B run {run}: {answered}/100 later calls answered within 1 s");
        let hung_outcome =
            tokio::time::timeout(CAP.saturating_sub(start.elapsed()), hung_call).await;
        println!(
            "B run {run}: fast call {:?} after {:.3} s; hung call {}",
            fast_outcome
                .as_ref()
                .map(|r| r.as_ref().map(|s| s.trim().to_string())),
            fast_latency.as_secs_f64(),
            match &hung_outcome {
                Ok(Ok((after, r))) =>
                    format!("returned {:?} after {:.3} s", r, after.as_secs_f64()),
                Ok(Err(e)) => format!("task failed: {e}"),
                Err(_) => format!("still pending after {:.0} s", CAP.as_secs_f64()),
            }
        );
        fast.push(fast_latency);
        if let Ok(Ok((after, _))) = hung_outcome {
            hung.push(after);
        }
    }
    report("B", "fast call latency behind a hung call", fast);
    report("B", "100 later calls, wall time (1 s cap)", retry_wall);
    println!("BENCH B | later calls answered within 1 s per run | {retry_answered:?}");
    if hung.is_empty() {
        println!("BENCH B | hung call | never returned within {CAP:?} in any run");
    } else {
        report("B", "hung call returns after", hung);
    }
}

/// C: 20 commits (+x / -x pairs) with varying latency: the order the language starts and
/// finishes them must be the send order.
#[tokio::test(flavor = "multi_thread")]
#[ignore]
async fn call_deadline_bench_c_commit_order() {
    const N: usize = 20;
    let mut wall = Vec::new();
    for run in 0..RUNS {
        let (handle, _dir) = spawn_runtime(&format!("QmBenchC{run}"));
        let start = Instant::now();
        let (started, ended) = ordered_burst(&handle, N).await;
        wall.push(start.elapsed());
        let expected: Vec<usize> = (0..N).collect();
        println!(
            "C run {run}: received in send order: {}, finished in send order: {}",
            started == expected,
            ended == expected
        );
        assert_eq!(started, expected);
        assert_eq!(ended, expected);
        let _ = handle.teardown().await;
    }
    report("C", "wall time for 20 ordered commits", wall);
}

/// D: a slow call on one language and a fast call on another.
#[tokio::test(flavor = "multi_thread")]
#[ignore]
async fn call_deadline_bench_d_two_languages() {
    let mut fast = Vec::new();
    for run in 0..RUNS {
        let (slow_lang, _d1) = spawn_runtime(&format!("QmBenchD{run}slow"));
        let (fast_lang, _d2) = spawn_runtime(&format!("QmBenchD{run}fast"));
        let slow = {
            let slow_lang = slow_lang.clone();
            tokio::spawn(async move { slow_lang.execute(format!("({}, 1)", sleep_js(5000))).await })
        };
        tokio::time::sleep(Duration::from_millis(50)).await;
        let t = Instant::now();
        fast_lang.execute("1 + 1".into()).await.unwrap();
        fast.push(t.elapsed());
        slow.await.unwrap().unwrap();
        let _ = slow_lang.teardown().await;
        let _ = fast_lang.teardown().await;
    }
    report(
        "D",
        "fast call on language 2 while language 1 is busy 5 s",
        fast,
    );
}

/// G: one healthy call whose total work passes the 60 s deadline: 70 sequential awaits of
/// 1 s, as a file-storage upload makes one zome call per chunk. Then a read of how many
/// "chunks" were stored.
#[tokio::test(flavor = "multi_thread")]
#[ignore]
async fn call_deadline_bench_g_long_healthy_call() {
    const CHUNKS: usize = 70;
    let mut latency = Vec::new();
    let mut ok = 0;
    for run in 0..RUNS {
        let (handle, _dir) = spawn_runtime(&format!("QmBenchG{run}"));
        handle
            .execute("(globalThis.__chunks = 0, 0)".into())
            .await
            .unwrap();
        let t = Instant::now();
        let upload = handle
            .execute(format!(
                r#"(async () => {{
                    for (let i = 0; i < {CHUNKS}; i++) {{ {}; globalThis.__chunks++; }}
                    return "address";
                }})()"#,
                sleep_js(1000)
            ))
            .await;
        latency.push(t.elapsed());
        let stored = handle.execute("globalThis.__chunks".into()).await;
        println!(
            "G run {run}: caller got {:?} after {:.3} s; chunks stored {:?}",
            upload.as_ref().map(|s| s.trim().to_string()),
            t.elapsed().as_secs_f64(),
            stored.as_ref().map(|s| s.trim().to_string())
        );
        if upload.is_ok() {
            ok += 1;
        }
        let _ = handle.teardown().await;
    }
    report("G", "caller of a 70 x 1 s healthy call", latency);
    println!("BENCH G | caller got Ok in {ok}/{RUNS} runs");
}

/// E: a call that keeps the isolate's CPU busy for 3 s, then a fast call to the same
/// language.
#[tokio::test(flavor = "multi_thread")]
#[ignore]
async fn call_deadline_bench_e_cpu_bound() {
    let mut fast = Vec::new();
    for run in 0..RUNS {
        let (handle, _dir) = spawn_runtime(&format!("QmBenchE{run}"));
        let busy = {
            let handle = handle.clone();
            tokio::spawn(async move {
                handle
                    .execute(
                        "(() => { const end = Date.now() + 3000; while (Date.now() < end) {} return 1; })()"
                            .into(),
                    )
                    .await
            })
        };
        tokio::time::sleep(Duration::from_millis(50)).await;
        let t = Instant::now();
        handle.execute("1 + 1".into()).await.unwrap();
        fast.push(t.elapsed());
        busy.await.unwrap().unwrap();
        let _ = handle.teardown().await;
    }
    report("E", "fast call behind a 3 s CPU-bound call", fast);
}

/// E2: a call that loops on the CPU for ever, then a fast call to the same language. Run it
/// on its own and last: the looping threads spin until the test process exits.
#[tokio::test(flavor = "multi_thread")]
#[ignore]
async fn call_deadline_bench_e2_endless_cpu_loop() {
    const CAP: Duration = Duration::from_secs(70);
    let mut fast = Vec::new();
    for run in 0..RUNS {
        let (handle, dir) = spawn_runtime(&format!("QmBenchE2{run}"));
        let looping = {
            let handle = handle.clone();
            tokio::spawn(
                async move { handle.execute("(() => { while (true) {} })()".into()).await },
            )
        };
        tokio::time::sleep(Duration::from_millis(50)).await;
        let t = Instant::now();
        let outcome = tokio::time::timeout(CAP, handle.execute("1 + 1".into())).await;
        fast.push(t.elapsed());
        println!(
            "E2 run {run}: fast call {:?} after {:.3} s",
            outcome,
            t.elapsed().as_secs_f64()
        );
        drop(looping);
        std::mem::forget(dir);
    }
    report("E2", "fast call behind an endless CPU loop", fast);
}

/// F: Alice's caller drops her call while it awaits; Bob's call is sent then. Counts the agent
/// Alice's call signed as when it resumed.
#[tokio::test(flavor = "multi_thread")]
#[ignore]
async fn call_deadline_bench_f_identity() {
    let (alice, bob) = two_users();
    let (mut as_alice, mut as_bob, mut other) = (0, 0, 0);
    for run in 0..RUNS {
        let (handle, _dir) = spawn_runtime(&format!("QmBenchF{run}"));
        let o = signer_of_a_call_whose_caller_has_gone(&handle, &alice, &bob).await;
        println!(
            "F run {run}: alice's caller got {:?}; bob's call {:?}; alice's call signed as {}",
            o.alice,
            o.bob.as_ref().map(|s| s.trim() == bob),
            if o.signer == alice {
                "alice"
            } else if o.signer == bob {
                "bob"
            } else {
                o.signer.as_str()
            }
        );
        if o.signer == alice {
            as_alice += 1
        } else if o.signer == bob {
            as_bob += 1
        } else {
            other += 1
        }
        let _ = handle.teardown().await;
    }
    println!("BENCH F | n={RUNS} | signed as alice {as_alice} | as bob {as_bob} | other {other}");
}

/// H: a fast call sent 100 ms into a 2 s call to the same language: its latency as an ordered
/// call (the path every call took before reads) and as a read.
#[tokio::test(flavor = "multi_thread")]
#[ignore]
async fn call_deadline_bench_h_fast_read_beside_a_slow_call() {
    let mut as_ordered = Vec::new();
    let mut as_read = Vec::new();
    for run in 0..RUNS {
        for read in [false, true] {
            let (handle, _dir) = spawn_runtime(&format!("QmBenchH{run}{read}"));
            let slow = {
                let handle = handle.clone();
                tokio::spawn(async move {
                    handle
                        .execute(format!("({}, \"slow\")", sleep_js(2000)))
                        .await
                })
            };
            tokio::time::sleep(Duration::from_millis(100)).await;
            let t = Instant::now();
            let fast = if read {
                concurrent(&handle, "1 + 1".into()).await
            } else {
                handle.execute("1 + 1".into()).await
            };
            let latency = t.elapsed();
            assert_eq!(fast.unwrap().trim(), "2");
            slow.await.unwrap().unwrap();
            if read {
                as_read.push(latency);
            } else {
                as_ordered.push(latency);
            }
            let _ = handle.teardown().await;
        }
    }
    report("H", "fast call beside a 2 s call, ordered", as_ordered);
    report("H", "fast call beside a 2 s call, read", as_read);
}
