//! A language whose isolate reaches its heap limit (`js_core::LANGUAGE_HEAP_LIMIT`) fails on
//! its own: its call errors, every later call errors at once, its isolate is dropped, and the
//! other languages and the process go on. Without the limit and the near-heap-limit callback
//! V8 aborts the whole process.
use super::language_runtime_handle::LanguageRuntimeHandle;
use std::sync::Arc;
use std::time::Duration;

fn spawn_runtime(name: &str) -> (LanguageRuntimeHandle, tempfile::TempDir) {
    crate::test_utils::init_v8_platform();
    let dir = tempfile::tempdir().unwrap();
    let handle =
        LanguageRuntimeHandle::spawn(name.to_string(), dir.path().to_path_buf(), false).unwrap();
    (handle, dir)
}

async fn within<T>(limit: Duration, what: &str, fut: impl std::future::Future<Output = T>) -> T {
    tokio::time::timeout(limit, fut)
        .await
        .unwrap_or_else(|_| panic!("{what} did not return within {limit:?}"))
}

/// Keeps every array it makes, so the heap only grows. An expression, as a call's script is.
const GROW_FOREVER: &str =
    "(() => { const kept = []; while (true) kept.push(new Array(100000).fill(Math.random())); })()";

/// How long a call to a stopped language may take to fail: it is refused before it is sent.
const PROMPT: Duration = Duration::from_millis(500);

async fn assert_stopped_alone(
    failed: LanguageRuntimeHandle,
    error: String,
    other: &LanguageRuntimeHandle,
) {
    assert!(
        error.contains(&failed.language_address) && error.contains("heap limit"),
        "the call that ran out of memory got: {error}"
    );

    let next = within(
        PROMPT,
        "a call to the stopped language",
        failed.execute("1".into()),
    )
    .await
    .expect_err("a stopped language runs no call");
    assert_eq!(next, error, "every later call gets the same error");

    // The runtime returned and dropped its isolate: only the handle and this clone hold the
    // marker now. The handle stays alive, so the channel did not end the runtime.
    let running = failed.running_request();
    within(Duration::from_secs(10), "the runtime's end", async {
        while Arc::strong_count(&running) > 2 {
            tokio::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await;

    let answer = within(
        Duration::from_secs(10),
        "the other language",
        other.execute("1 + 1".into()),
    )
    .await
    .expect("the other language still answers");
    assert_eq!(answer, "2");
}

#[tokio::test(flavor = "multi_thread")]
async fn a_call_past_the_heap_limit_stops_only_its_language() {
    let (other, _other_dir) = spawn_runtime("QmHeapLimitBystander");
    within(
        Duration::from_secs(10),
        "the bystander's start",
        other.execute("0".into()),
    )
    .await
    .unwrap();
    let (greedy, _dir) = spawn_runtime("QmHeapLimitGreedy");

    let error = within(
        Duration::from_secs(60),
        "the call that grows the heap",
        greedy.execute(GROW_FOREVER.into()),
    )
    .await
    .expect_err("the call fails");
    assert_stopped_alone(greedy, error, &other).await;
}

/// The heap grows in a timer, outside any call: no call ends with the error, so the runtime
/// itself has to see the stop and answer the call still waiting.
#[tokio::test(flavor = "multi_thread")]
async fn a_timer_past_the_heap_limit_fails_the_calls_waiting() {
    let (other, _other_dir) = spawn_runtime("QmHeapLimitBystander2");
    within(
        Duration::from_secs(10),
        "the bystander's start",
        other.execute("0".into()),
    )
    .await
    .unwrap();
    let (greedy, _dir) = spawn_runtime("QmHeapLimitTimer");

    let error = within(
        Duration::from_secs(60),
        "the call waiting on the timer",
        greedy.execute(format!(
            "await new Promise(() => setTimeout(() => {{ {GROW_FOREVER} }}, 0))"
        )),
    )
    .await
    .expect_err("the waiting call fails");
    assert_stopped_alone(greedy, error, &other).await;
}

/// The script the limit stopped tries to grow the heap again while it unwinds (a `finally`),
/// and the call queued behind it would too. Termination runs no more of the script,
/// so the one headroom (`OutOfMemory::near_heap_limit`) is enough: the language fails alone
/// and the process goes on.
#[tokio::test(flavor = "multi_thread")]
async fn a_script_that_allocates_while_it_unwinds_still_stops_alone() {
    let (other, _other_dir) = spawn_runtime("QmHeapLimitBystander3");
    within(
        Duration::from_secs(10),
        "the bystander's start",
        other.execute("0".into()),
    )
    .await
    .unwrap();
    let (greedy, _dir) = spawn_runtime("QmHeapLimitUnwind");

    let (error, queued) = within(
        Duration::from_secs(60),
        "the call that grows the heap",
        async {
            tokio::join!(
                greedy.execute(format!(
                    "(() => {{ try {{ {GROW_FOREVER} }} finally {{ {GROW_FOREVER} }} }})()"
                )),
                greedy.execute(GROW_FOREVER.into()),
            )
        },
    )
    .await;
    let error = error.expect_err("the call fails");
    assert_eq!(
        queued.expect_err("the queued call never runs"),
        error,
        "the queued call gets the same error"
    );
    assert_stopped_alone(greedy, error, &other).await;
}
