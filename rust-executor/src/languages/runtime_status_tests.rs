//! What a live language runtime reports about itself for `perspective.status` and
//! `perspective.languageLog`: its heap, and its log ring.
use super::call_deadline_tests::{spawn_warm_runtime, until};
use super::language::{sync_status_script, MAX_REPORT_BYTES};
use super::language_log::LanguageLogLevel;
use super::language_runtime::CallKind;
use crate::agent::AgentContext;
use std::sync::atomic::Ordering;
use std::time::Duration;

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn the_heap_request_answers_on_a_live_language() {
    let (handle, _dir) = spawn_warm_runtime("heap-language").await;
    let heap = tokio::time::timeout(Duration::from_secs(10), handle.heap())
        .await
        .expect("the heap request answers")
        .expect("the heap figures");
    assert!(heap.used_bytes > 0, "{heap:?}");
    assert!(heap.total_bytes >= heap.used_bytes, "{heap:?}");
    assert!(heap.limit_bytes >= heap.total_bytes, "{heap:?}");
}

/// A script call counts in the language's call counters; the status's own read of the
/// language (`call_uncounted`) does not, so a status read leaves the figures it reports.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn an_uncounted_call_leaves_the_call_counters() {
    let (handle, _dir) = spawn_warm_runtime("uncounted-language").await;
    let calls = || handle.call_stats.calls.load(Ordering::Relaxed);
    let before = calls();
    let script = || r#"(() => "done")()"#.to_string();
    let main = AgentContext::main_agent;
    handle
        .call_uncounted(script(), main(), CallKind::Concurrent)
        .await
        .unwrap();
    assert_eq!(calls(), before, "the uncounted call is not counted");
    handle
        .call(script(), main(), CallKind::Concurrent)
        .await
        .unwrap();
    assert_eq!(calls(), before + 1, "a call is counted");
}

/// The report script runs in the language: a report over `MAX_REPORT_BYTES` of JSON, or one
/// that is not JSON, comes back as `null` and never crosses into the executor.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn the_report_script_keeps_a_large_report_in_the_language() {
    let (handle, _dir) = spawn_warm_runtime("report-language").await;
    let run = |report: String| {
        let script = format!(
            "await (async (language) => {})({{ perspectiveSyncStatus: async () => {report} }})",
            sync_status_script()
        );
        handle.call_uncounted(script, AgentContext::main_agent(), CallKind::Concurrent)
    };
    assert_eq!(
        run(r#"({ cursor: 3 })"#.into()).await.unwrap(),
        r#"{"cursor":3}"#
    );
    let large = format!(r#"({{ big: "x".repeat({MAX_REPORT_BYTES}) }})"#);
    assert_eq!(run(large).await.unwrap(), "null");
    assert_eq!(run("(() => 1)".into()).await.unwrap(), "null", "a function");
}

/// Two languages log at once: each one's console lines land in its own ring, at the level the
/// console call gives them, and the executor's line about a failed call lands there too.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn console_lines_land_in_their_own_languages_ring() {
    let (first, _first_dir) = spawn_warm_runtime("log-language-one").await;
    let (second, _second_dir) = spawn_warm_runtime("log-language-two").await;
    let script = |name: &str| {
        format!(
            r#"(() => {{ for (let i = 0; i < 50; i++) {{ console.log("{name} log " + i); console.warn("{name} warn " + i); }} return "done"; }})()"#
        )
    };
    let (one, two) = tokio::join!(first.execute(script("one")), second.execute(script("two")));
    one.unwrap();
    two.unwrap();

    for (handle, name, other) in [(&first, "one", "two"), (&second, "two", "one")] {
        let log = handle.log.read(None, None);
        let console: Vec<_> = log
            .lines
            .iter()
            .filter(|line| line.text.contains(" log ") || line.text.contains(" warn "))
            .collect();
        assert_eq!(console.len(), 100, "{name}: {:?}", log.lines);
        assert!(
            console.iter().all(|line| line.text.starts_with(name)),
            "a line of {other} in {name}'s ring: {console:?}"
        );
        assert!(console
            .iter()
            .filter(|line| line.text.contains(" log "))
            .all(|line| line.level == LanguageLogLevel::Debug));
        let warnings = handle.log.read(None, Some(LanguageLogLevel::Warn));
        assert_eq!(warnings.lines.len(), 50, "{name}: {:?}", warnings.lines);
    }

    let before = first.log.read(None, None).next;
    first
        .execute(r#"(() => { throw new Error("boom in one") })()"#.into())
        .await
        .expect_err("the call throws");
    until("the failed call's line", || {
        first
            .log
            .read(Some(before), Some(LanguageLogLevel::Error))
            .lines
            .iter()
            .any(|line| line.text.contains("Operation failed") && line.text.contains("boom in one"))
    })
    .await;
    assert!(
        second
            .log
            .read(None, None)
            .lines
            .iter()
            .all(|line| !line.text.contains("boom in one")),
        "the failure is the first language's"
    );
}
