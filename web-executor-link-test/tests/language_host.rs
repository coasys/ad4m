//! The language host channel (S13): `expressionGet` through a registered host
//! answers with its JSON result, a rejected call surfaces the host's error, a
//! missing capability gets the native absent answer, and each request
//! completes once. The fixture host's `call` also re-enters a synchronous host
//! function (`language_host::is_registered`) while its request is in flight.
//! One queue per language: a call that never returns blocks only its own
//! language, a queued caller gets the busy error once the running call passes
//! the deadline, the running call's own caller gets the unanswered error at
//! the deadline (the promise runs on, holding the send order), a new call
//! fails at once, and a request whose caller gave up is never served.
//! Concurrent calls (`CallKind::Concurrent`, the exports
//! native marks) run beside the ordered call — a held ordered call does not
//! hold a read — up to `MAX_CONCURRENT_CALLS` in flight per language; a
//! concurrent call that still holds no slot at its deadline gets the
//! not-started error.
#![cfg(target_arch = "wasm32")]

use std::cell::{Cell, RefCell};
use std::collections::HashSet;
use std::time::Duration;

use rust_executor::agent::AgentContext;
use rust_executor::language_host as host;
use rust_executor::languages::capability::Capability;
use rust_executor::languages::LanguageController;
use rust_executor::rt;
use serde_json::{json, Value as JsonValue};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

const FIXTURE: &str = "QmWebFixtureLanguage";
/// A registered language with no exports: every capability is absent.
const EMPTY: &str = "QmWebEmptyLanguage";
/// A language registered by export names, the way `registerLanguage` does.
const BY_EXPORTS: &str = "QmWebByExportsLanguage";
/// The flat exports the TS host's dispatch table serves
/// (web-executor/js/language-host.ts `EXPORTS`).
const DISPATCHED: [&str; 17] = [
    "expressionGet",
    "expressionCreate",
    "languageGetSource",
    "perspectiveCommit",
    "perspectiveSyncSync",
    "perspectiveSyncRender",
    "perspectiveSyncCurrentRevision",
    "perspectiveSyncMissing",
    "perspectiveQueryRun",
    "peersSetLocal",
    "peersRemote",
    "telepresenceSetOnlineStatus",
    "telepresenceGetOnlineAgents",
    "telepresenceSendSignal",
    "telepresenceSendBroadcast",
    "identityLog",
    "identityKeyOwner",
];
const REJECT_URL: &str = "fixture://reject";
/// A language whose first export never returns.
const HANGS: &str = "QmWebHangingLanguage";
/// A language that answers, beside the hanging one.
const ANSWERS: &str = "QmWebAnsweringLanguage";
/// A language on a short call deadline, for the deadline test.
const TIMED: &str = "QmWebTimedLanguage";
/// A language on a short call deadline whose running call never settles.
const MUTE: &str = "QmWebMuteLanguage";

thread_local! {
    /// The calls the fixture host has served, over all tests of this binary
    /// (the host registers once; tests share it).
    static CALLS: Cell<usize> = const { Cell::new(0) };
    /// The requests that reached the host, `language:export:argsJson` each: a
    /// request the owner task skipped never lands here.
    static SERVED: RefCell<Vec<String>> = const { RefCell::new(Vec::new()) };
    /// The `hold` export's controls, set by the deadline test: the moment the
    /// call began serving — the running call's actual start — and the held
    /// promise the test resolves to release it.
    static HOLD_STARTED: Cell<Option<rt::time::Instant>> = const { Cell::new(None) };
    static HOLD_WAIT: RefCell<Option<futures::channel::oneshot::Receiver<()>>> =
        const { RefCell::new(None) };
    static HOLD_RELEASE: RefCell<Option<futures::channel::oneshot::Sender<()>>> =
        const { RefCell::new(None) };
}

fn calls() -> usize {
    CALLS.with(|c| c.get())
}

fn served() -> Vec<String> {
    SERVED.with(|s| s.borrow().clone())
}

/// The fixture language's JS host: `call(language, export, argsJson)`,
/// resolved with a JSON string as `web-executor/js/language-host.ts` answers.
/// Rejects an unregistered language, the reject URL, and a missing export.
/// `hang` never answers (the promise stays pending); `sleep` answers `null`
/// after `args[0]` ms.
fn fixture_host() -> js_sys::Function {
    let closure = Closure::wrap(Box::new(
        |language: String, export: String, args_json: String| -> js_sys::Promise {
            SERVED.with(|s| {
                s.borrow_mut()
                    .push(format!("{language}:{export}:{args_json}"));
            });
            if export == "hang" {
                return js_sys::Promise::new(&mut |_, _| {});
            }
            js_sys::Promise::new(&mut move |resolve, reject| {
                let language = language.clone();
                let export = export.clone();
                let args_json = args_json.clone();
                wasm_bindgen_futures::spawn_local(async move {
                    match serve_fixture(&language, &export, &args_json).await {
                        Ok(text) => {
                            // The host's reply envelope (`language-host.ts`:
                            // `{ok, undefined}`); the fixture never answers
                            // `undefined`.
                            let text = format!("{{\"ok\":{text},\"undefined\":false}}");
                            let _ = resolve.call1(&JsValue::NULL, &JsValue::from_str(&text));
                        }
                        Err(message) => {
                            let _ = reject.call1(&JsValue::NULL, &JsValue::from_str(&message));
                        }
                    }
                });
            })
        },
    )
        as Box<dyn Fn(String, String, String) -> js_sys::Promise>);
    closure.into_js_value().unchecked_into()
}

async fn serve_fixture(language: &str, export: &str, args_json: &str) -> Result<String, String> {
    CALLS.with(|c| c.set(c.get() + 1));
    // A language callback re-entering a synchronous host function while its
    // call is in flight: the channel answers it without ending the request.
    let registered = host::is_registered(language);
    if !registered {
        return Err(format!("the fixture does not serve {language}"));
    }
    let args: Vec<JsonValue> = serde_json::from_str(args_json).map_err(|e| e.to_string())?;
    match export {
        "sleep" => {
            let ms = args.first().and_then(JsonValue::as_u64).unwrap_or_default();
            rt::time::sleep(Duration::from_millis(ms)).await;
            Ok("null".to_string())
        }
        "hold" => {
            // A call the test ends explicitly: it parks on the held promise
            // until released, so a test measures the queue's deadline
            // against the running call's actual start instead of racing a
            // timer.
            HOLD_STARTED.with(|s| s.set(Some(rt::time::Instant::now())));
            if let Some(wait) = HOLD_WAIT.with(|h| h.borrow_mut().take()) {
                let _ = wait.await;
            }
            Ok("null".to_string())
        }
        "expressionGet" => {
            let url = args.first().and_then(JsonValue::as_str).unwrap_or_default();
            if url == REJECT_URL {
                return Err("the fixture rejected the read".to_string());
            }
            Ok(json!({
                "author": "did:example:fixture",
                "timestamp": "2026-11-26T00:00:00Z",
                "data": { "url": url, "registered": registered },
                "proof": { "signature": "fixture" },
            })
            .to_string())
        }
        other => Err(format!("the fixture has no export {other}")),
    }
}

/// Registers the host (once per binary) and the two fixture languages. The
/// test agent is for the host functions that sign (`host_agent_sign`).
fn boot_host() {
    if !host::host_registered() {
        host::register_language_host(fixture_host()).expect("the host registers once");
        // `unprepared`, not `default`: `Ad4mConfig::default` runs `prepare`,
        // which fills `app_data_path` from `home_dir` — absent under wasm.
        // The key paths a test agent reads live under the languages dir
        // (same fallback), so name it first.
        rust_executor::config::set_global_config(rust_executor::config::Ad4mConfig {
            app_data_path: Some("test-host".to_string()),
            ..rust_executor::config::Ad4mConfig::unprepared()
        });
        rust_executor::utils::set_languages_directory("test-host");
        rust_executor::agent::AgentService::init_global_test_instance();
    }
    host::register_language(FIXTURE, HashSet::from([Capability::ExpressionGet]));
    host::register_language(EMPTY, HashSet::new());
}

#[wasm_bindgen_test]
async fn expression_get_answers_through_the_registered_host() {
    boot_host();
    let before = calls();
    let controller = LanguageController::global_instance();
    let expression = controller
        .get_expression(FIXTURE, "fixture://expression-1")
        .await
        .expect("the registered host answers expressionGet")
        .expect("the fixture holds the expression");
    assert_eq!(expression["data"]["url"], "fixture://expression-1");
    // The fixture re-entered `is_registered` mid-call and read true.
    assert_eq!(expression["data"]["registered"], true);
    assert_eq!(calls() - before, 1, "one request completed exactly once");
    assert!(controller.is_language_loaded(FIXTURE).await);
    assert!(controller.is_language_loaded(EMPTY).await);
    assert!(!controller.is_language_loaded("QmNoSuchLanguage").await);
    let language = LanguageController::language_by_address(FIXTURE.to_string())
        .await
        .expect("a registered address answers")
        .expect("the fixture is a language");
    assert_eq!(language.address(), FIXTURE);
}

#[wasm_bindgen_test]
async fn a_rejected_call_surfaces_the_hosts_error() {
    boot_host();
    let before = calls();
    let error = LanguageController::global_instance()
        .get_expression(FIXTURE, REJECT_URL)
        .await
        .expect_err("the host's rejection comes back as the call's error");
    assert!(
        error.to_string().contains("the fixture rejected the read"),
        "{error}"
    );
    assert_eq!(calls() - before, 1, "the rejected request completed once");
}

#[wasm_bindgen_test]
async fn a_missing_capability_gets_the_absent_answer() {
    boot_host();
    let before = calls();
    let controller = LanguageController::global_instance();
    // The fixture has only expression-get: a write gets native's "read-only"
    // error without the host ever being called.
    let error = controller
        .expression_create(FIXTURE, json!({ "x": 1 }), &AgentContext::Main)
        .await
        .expect_err("a language without expression writes refuses the call");
    assert!(
        error
            .to_string()
            .contains("does not implement expression writes"),
        "{error}"
    );
    // A language with no exports answers "absent", as native does for a
    // language without the capability.
    assert_eq!(
        controller
            .get_expression(EMPTY, "fixture://anything")
            .await
            .expect("an empty language still answers"),
        None
    );
    // And an address nobody registered gets native's answer for a language
    // that is not loaded (`execute_on_language_with_context`).
    let error = controller
        .get_expression("QmNoSuchLanguage", "fixture://x")
        .await
        .expect_err("an unregistered language is not found");
    assert!(error.to_string().contains("Language not found"), "{error}");
    assert_eq!(
        calls() - before,
        0,
        "no missing-capability call reached the host"
    );
}

#[wasm_bindgen_test]
async fn each_request_completes_once_and_in_send_order() {
    boot_host();
    let before = calls();
    let controller = LanguageController::global_instance();
    for url in ["fixture://a", "fixture://b", REJECT_URL] {
        let _ = controller.get_expression(FIXTURE, url).await;
    }
    assert_eq!(calls() - before, 3);
    let expression = controller
        .get_expression(FIXTURE, "fixture://last")
        .await
        .expect("the queue still answers")
        .expect("the fixture holds it");
    assert_eq!(expression["data"]["url"], "fixture://last");
}

/// Each language's calls are served one at a time on its own queue: a call
/// that never returns blocks that language, not the others (native's
/// per-language runtimes).
#[wasm_bindgen_test]
async fn a_hung_call_blocks_only_its_own_language() {
    boot_host();
    host::register_language(HANGS, HashSet::from([Capability::ExpressionGet]));
    host::register_language(ANSWERS, HashSet::from([Capability::ExpressionGet]));
    // The hanging call runs for ever: its caller waits on, detached.
    rt::spawn(async move {
        let _ = host::call(HANGS, "hang", vec![]).await;
    });
    // The overlap the case asserts: the hung request reached the host before
    // the healthy language is called — the fixture records it on entry, so
    // SERVED is the signal, not a guess off the caller's clock.
    rt::time::timeout(Duration::from_secs(5), async {
        while !served()
            .iter()
            .any(|s| s.starts_with(&format!("{HANGS}:hang")))
        {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the hung call never reached the host");
    let expression = rt::time::timeout(
        Duration::from_secs(5),
        LanguageController::global_instance().get_expression(ANSWERS, "fixture://b"),
    )
    .await
    .expect("the healthy language is not stuck behind the hung call")
    .expect("the registered host answers expressionGet")
    .expect("the fixture holds the expression");
    assert_eq!(expression["data"]["url"], "fixture://b");
    assert!(
        served()
            .iter()
            .any(|s| s.starts_with(&format!("{HANGS}:hang"))),
        "the hung call did reach the host"
    );
}

/// `registerLanguage` takes only the flat exports the TS host's dispatch
/// table serves: every other capability export is refused, so the registry
/// never claims a capability the host cannot dispatch.
#[wasm_bindgen_test]
async fn registration_refuses_exports_the_host_does_not_dispatch() {
    boot_host();
    // Every dispatched export registers, the 13 together.
    host::register_language_exports(
        BY_EXPORTS,
        DISPATCHED.iter().map(|export| export.to_string()).collect(),
    )
    .expect("the dispatched exports register");
    assert!(host::is_registered(BY_EXPORTS));
    // Every other capability export is refused, and registers nothing.
    for cap in Capability::ALL {
        let export = cap.export_name();
        if DISPATCHED.contains(&export) {
            continue;
        }
        let error =
            host::register_language_exports("QmWebRefusedLanguage", vec![export.to_string()])
                .expect_err("an export the host does not dispatch is refused");
        assert!(error.contains(export), "{error}");
        assert!(
            !host::is_registered("QmWebRefusedLanguage"),
            "{export} registered anyway"
        );
    }
    // And a name that is no export at all stays an unknown export.
    host::register_language_exports("QmWebRefusedLanguage", vec!["noSuchExport".to_string()])
        .expect_err("an unknown export is refused");
}

/// `LANGUAGE_CALL_DEADLINE`: once the running call has run for the deadline a
/// queued caller gets the busy error, a new call fails at once instead of
/// being queued, and a request whose caller gave up is never started. The
/// running call is the fixture's `hold`: it parks until the test releases it,
/// so nothing here is timed but the queue's own deadline — the busy error
/// reports the elapsed on the queue's clock, and every assertion runs while
/// the call is still parked.
#[wasm_bindgen_test]
async fn a_queued_call_errors_after_the_deadline_and_never_runs() {
    boot_host();
    host::register_language_with_deadline(
        TIMED,
        HashSet::from([Capability::ExpressionGet]),
        Duration::from_millis(100),
    );
    HOLD_STARTED.with(|s| s.set(None));
    let (release, wait) = futures::channel::oneshot::channel();
    HOLD_WAIT.with(|h| *h.borrow_mut() = Some(wait));
    HOLD_RELEASE.with(|h| *h.borrow_mut() = Some(release));
    let running = rt::spawn(async move {
        let _ = host::call(TIMED, "hold", vec![]).await;
    });
    // The running call's actual start — the fixture records it on entry —
    // not a guess off the caller's clock.
    rt::time::timeout(Duration::from_secs(5), async {
        while HOLD_STARTED.with(|s| s.get()).is_none() {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the running call never reached the host");

    // Queued behind the held call — and confirmed queued: the request is on
    // the queue before the deadline passes, proved by the queue's admission
    // counter, not presumed. (A late poll would fail `call()`'s pre-enqueue
    // busy check — never counted — and still answer the same busy error, so
    // "not in SERVED" alone does not prove admission.)
    let admitted = host::enqueued_calls(TIMED);
    let queued = rt::spawn(async move {
        host::call(TIMED, "expressionGet", vec![json!("timed://queued")]).await
    });
    rt::time::timeout(Duration::from_secs(5), async {
        while host::enqueued_calls(TIMED) == admitted {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the queued call was never admitted: its busy error is the pre-enqueue check's, not the deadline's");
    assert!(
        !served().iter().any(|s| s.contains("timed://queued")),
        "the queued request was served while the call held"
    );

    // The caller gives up once the running call has run the deadline — while
    // `hold` is still parked, so the give-up is the deadline's, not the
    // call's end. The error carries the queue's own measure of the running
    // call's age: it exists only once that passes the configured deadline.
    let error = rt::time::timeout(Duration::from_secs(5), queued)
        .await
        .expect("the queued caller never answered")
        .expect("the queued task did not panic")
        .expect_err("the queued caller gets the deadline error");
    let message = error.to_string();
    assert!(
        message.contains("is busy") && message.contains("past the call deadline of 100ms"),
        "{message}"
    );

    // The running call is past the deadline, so a new call fails at once
    // instead of being queued.
    let error = host::call(TIMED, "expressionGet", vec![json!("timed://fail-fast")])
        .await
        .expect_err("a call behind a call past the deadline fails fast");
    assert!(error.to_string().contains("busy"), "{error}");

    // Only now is the hold released: the asserts above all ran with the
    // running call parked. The owner task skips the queued request (its
    // caller is gone) and serves the next one.
    if let Some(release) = HOLD_RELEASE.with(|h| h.borrow_mut().take()) {
        let _ = release.send(());
    }
    rt::time::timeout(Duration::from_secs(5), running)
        .await
        .expect("the released call never ended")
        .expect("the running task did not panic");
    // `running` clears when the released call's promise settles, a poll after
    // the caller's end: a call admitted before the clear still meets the busy
    // check, so the next call retries past it rather than asserting on it.
    let answer = rt::time::timeout(Duration::from_secs(5), async {
        loop {
            match host::call(TIMED, "expressionGet", vec![json!("timed://after")]).await {
                Err(error) if error.to_string().contains("busy") => {
                    rt::time::sleep(Duration::from_millis(5)).await
                }
                other => break other,
            }
        }
    })
    .await
    .expect("the queue serves the next call")
    .expect("the queue serves the next call");
    assert_eq!(answer["data"]["url"], "timed://after");
    let served = served();
    assert!(
        served.iter().any(|s| s.contains("timed://after")),
        "the later call was not served: {served:?}"
    );
    for gone in ["timed://queued", "timed://fail-fast"] {
        assert!(
            !served.iter().any(|s| s.contains(gone)),
            "a call whose caller gave up was served: {served:?}"
        );
    }
}

/// `LANGUAGE_CALL_DEADLINE` also bounds the running call's own caller: a JS
/// promise that never settles would leave the caller — an RPC handler whose
/// client sees only silence — pending forever, so at the deadline the caller
/// gets the unanswered error while the promise runs on. The call is not
/// cancelled: it still holds the language's send order, so a call behind it
/// waits on it and fails fast once the running call is past the deadline.
#[wasm_bindgen_test]
async fn a_running_call_errors_at_the_deadline_and_still_holds_the_order() {
    boot_host();
    host::register_language_with_deadline(
        MUTE,
        HashSet::from([Capability::ExpressionGet]),
        Duration::from_millis(100),
    );
    // `hang` never settles: the caller's wait ends at the deadline anyway.
    let error = rt::time::timeout(Duration::from_secs(5), host::call(MUTE, "hang", vec![]))
        .await
        .expect("the running caller never answered")
        .expect_err("the running caller gets the deadline error");
    let message = error.to_string();
    assert!(
        message.contains("did not answer its call within the call deadline of 100ms"),
        "{message}"
    );
    // The hung promise still runs and still holds the send order: a call
    // behind it never runs — it fails fast, the running call being past the
    // deadline.
    let error = host::call(MUTE, "expressionGet", vec![json!("mute://queued")])
        .await
        .expect_err("a call behind the still-running call fails fast");
    assert!(error.to_string().contains("busy"), "{error}");
    assert!(
        !served().iter().any(|s| s.contains("mute://queued")),
        "the queued call was served while the hung call still ran"
    );
}

/// A language whose ordered call parks while concurrent reads run beside it.
const PARKED: &str = "QmWebParkedLanguage";
/// A language with every concurrent slot held, for the not-started deadline.
const FULL: &str = "QmWebFullLanguage";
/// A language whose full lane frees after a waiting caller gave up.
const GAVE_UP: &str = "QmWebGaveUpLanguage";

/// A concurrent call whose caller gives up while it waits for a slot is never
/// served once a slot frees (#2128 review): the cancel is checked again at the
/// actual start, as the ordered path and native `LanguageRuntime::begin` do.
#[wasm_bindgen_test]
async fn a_concurrent_call_cancelled_while_waiting_for_a_slot_never_runs() {
    boot_host();
    host::register_language_with_deadline(
        GAVE_UP,
        HashSet::from([Capability::ExpressionGet]),
        Duration::from_secs(10),
    );
    for _ in 0..host::MAX_CONCURRENT_CALLS {
        rt::spawn(async move {
            let _ = host::call_concurrent(GAVE_UP, "sleep", vec![json!(300)]).await;
        });
    }
    rt::time::timeout(Duration::from_secs(5), async {
        while served()
            .iter()
            .filter(|s| s.starts_with(&format!("{GAVE_UP}:sleep:")))
            .count()
            < host::MAX_CONCURRENT_CALLS
        {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the lane never filled");

    // The caller gives up while every slot is held: its future is dropped.
    let gave_up = rt::time::timeout(
        Duration::from_millis(50),
        host::call_concurrent(GAVE_UP, "expressionGet", vec![json!("gave-up://read")]),
    )
    .await;
    assert!(gave_up.is_err(), "the lane was not full");

    // The slots free; a later call still gets one and is served.
    let later = rt::time::timeout(
        Duration::from_secs(5),
        host::call_concurrent(GAVE_UP, "expressionGet", vec![json!("gave-up://later")]),
    )
    .await
    .expect("a later call never got a slot")
    .expect("the later call answers");
    assert_eq!(later["data"]["url"], "gave-up://later");
    assert!(
        !served().iter().any(|s| s.contains("gave-up://read")),
        "a call whose caller gave up was served: {:?}",
        served()
    );
}

/// `CallKind::Concurrent` runs beside the language's ordered call, as
/// native's language runtime serves the same exports: `get_expression` (the
/// helper route, `language::expression_get`) answers while `hold` keeps the
/// ordered call parked, and an ordered call behind it still waits its turn.
#[wasm_bindgen_test]
async fn a_concurrent_call_runs_beside_the_running_ordered_call() {
    boot_host();
    host::register_language(PARKED, HashSet::from([Capability::ExpressionGet]));
    HOLD_STARTED.with(|s| s.set(None));
    let (release, wait) = futures::channel::oneshot::channel();
    HOLD_WAIT.with(|h| *h.borrow_mut() = Some(wait));
    HOLD_RELEASE.with(|h| *h.borrow_mut() = Some(release));
    // `hold` parks the ordered queue until the test releases it — the shape
    // of a long-running install or commit.
    let running = rt::spawn(async move {
        let _ = host::call(PARKED, "hold", vec![]).await;
    });
    rt::time::timeout(Duration::from_secs(5), async {
        while HOLD_STARTED.with(|s| s.get()).is_none() {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the running call never reached the host");

    // The concurrent read — the controller's own route
    // (`language::expression_get` → `call_concurrent`) — answers while the
    // ordered call holds the queue. Serialized behind `hold`, this await
    // would never end.
    let expression = rt::time::timeout(
        Duration::from_secs(5),
        LanguageController::global_instance().get_expression(PARKED, "parked://concurrent"),
    )
    .await
    .expect("the concurrent read waited behind the parked ordered call")
    .expect("the registered host answers expressionGet")
    .expect("the fixture holds the expression");
    assert_eq!(expression["data"]["url"], "parked://concurrent");

    // An ordered call still takes its place behind the parked one: admitted
    // onto the queue, but not served until `hold` ends.
    let admitted = host::enqueued_calls(PARKED);
    let queued = rt::spawn(async move {
        host::call(PARKED, "expressionGet", vec![json!("parked://queued")]).await
    });
    rt::time::timeout(Duration::from_secs(5), async {
        while host::enqueued_calls(PARKED) == admitted {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the ordered call was never admitted");
    assert!(
        !served().iter().any(|s| s.contains("parked://queued")),
        "the ordered call ran beside the parked one"
    );

    // Release the parked call: it ends, then the queued ordered call runs.
    if let Some(release) = HOLD_RELEASE.with(|h| h.borrow_mut().take()) {
        let _ = release.send(());
    }
    rt::time::timeout(Duration::from_secs(5), running)
        .await
        .expect("the released call never ended")
        .expect("the running task did not panic");
    let answer = rt::time::timeout(Duration::from_secs(5), queued)
        .await
        .expect("the queued call never answered")
        .expect("the queued task did not panic")
        .expect("the queued call answers after the parked one ends");
    assert_eq!(answer["data"]["url"], "parked://queued");
}

/// A concurrent call that still holds no slot once its deadline passes gets
/// the not-started error (native's answer for a call the runtime did not
/// start in time) — and a full lane blocks only concurrent callers, never
/// the ordered queue.
#[wasm_bindgen_test]
async fn a_concurrent_call_without_a_slot_errors_at_the_deadline() {
    boot_host();
    host::register_language_with_deadline(
        FULL,
        HashSet::from([Capability::ExpressionGet]),
        Duration::from_millis(100),
    );
    // Fill every concurrent slot with a parked sleep.
    for _ in 0..host::MAX_CONCURRENT_CALLS {
        rt::spawn(async move {
            let _ = host::call_concurrent(FULL, "sleep", vec![json!(30_000)]).await;
        });
    }
    rt::time::timeout(Duration::from_secs(5), async {
        while served()
            .iter()
            .filter(|s| s.starts_with(&format!("{FULL}:sleep:")))
            .count()
            < host::MAX_CONCURRENT_CALLS
        {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the lane never filled");

    // The next concurrent call waits for a slot that never frees: at the
    // language's deadline it gets the not-started error, and its request
    // never reaches the host.
    let error = rt::time::timeout(
        Duration::from_secs(5),
        host::call_concurrent(FULL, "expressionGet", vec![json!("full://read")]),
    )
    .await
    .expect("the waiting call never answered")
    .expect_err("a call that never got a slot gets the deadline error");
    let message = error.to_string();
    assert!(
        message.contains("did not start the call within the call deadline"),
        "{message}"
    );
    assert!(
        !served().iter().any(|s| s.contains("full://read")),
        "a call that never started was served"
    );

    // The ordered queue is untouched: it still takes calls.
    let answer = host::call(FULL, "expressionGet", vec![json!("full://ordered")])
        .await
        .expect("the ordered queue still answers with the lane full");
    assert_eq!(answer["data"]["url"], "full://ordered");
}

/// A language whose `sleep` holds the queue while a diff emit lands.
const EMITS: &str = "QmWebEmittingLanguage";

/// The emit functions are fire-and-forget (S13b): `language_emit_perspective_diff`
/// hands its event to the perspectives registry and answers — it never waits
/// on the language's call queue, so a diff the language emits mid-commit does
/// not block on, or deadlock, its own call. The fuller case — a non-empty,
/// routed diff emitted from inside the JS `perspectiveCommit`, observed
/// ingested — lives in tests/web-executor/language-sync.test.mjs ("signing
/// inside a held commit"), where a real executor attaches the perspective.
#[wasm_bindgen_test]
async fn a_diff_emit_during_a_call_does_not_wait_for_the_call() {
    boot_host();
    host::register_language(EMITS, HashSet::from([Capability::PerspectiveCommit]));
    // A 300 ms call holds this language's queue, as a slow commit would.
    rt::spawn(async move {
        let _ = host::call(EMITS, "sleep", vec![json!(300)]).await;
    });
    rt::time::timeout(Duration::from_secs(5), async {
        while !served()
            .iter()
            .any(|s| s.starts_with(&format!("{EMITS}:sleep:")))
        {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the running call never reached the host");
    // The emit answers at once: queued behind the running call it would wait
    // out the 300 ms sleep.
    let waited = rt::time::Instant::now();
    host::language_emit_perspective_diff(
        EMITS.to_string(),
        json!({ "additions": [], "removals": [] }).to_string(),
    )
    .expect("the emit answers");
    assert!(
        waited.elapsed() < Duration::from_millis(100),
        "the emit waited on the running call: {:?}",
        waited.elapsed()
    );
    // And a sync-state emit takes the same path.
    host::language_emit_sync_state(EMITS.to_string(), "Synced".to_string())
        .expect("the sync-state emit answers");
}

/// A language that gets unregistered and re-registered, as a reload does.
const RELOAD: &str = "QmWebReloadLanguage";

/// Unregistering a language must not let the old owner task drain the
/// requests queued behind its running call into the next registration (two
/// owners for one address): the queued caller gets the unregistered error at
/// once, the request never reaches the host, and the new registration's
/// calls are served by the new owner.
#[wasm_bindgen_test]
async fn an_unregister_fails_queued_calls_and_stops_the_old_owner() {
    boot_host();
    host::register_language_with_deadline(
        RELOAD,
        HashSet::from([Capability::ExpressionGet]),
        Duration::from_secs(60),
    );
    // A slow call holds the queue, as a running commit would.
    rt::spawn(async move {
        let _ = host::call(RELOAD, "sleep", vec![json!(300)]).await;
    });
    rt::time::timeout(Duration::from_secs(5), async {
        while !served()
            .iter()
            .any(|s| s.starts_with(&format!("{RELOAD}:sleep:")))
        {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the running call never reached the host");
    // Queued behind it — and confirmed queued: the request is on the queue
    // before the unregister, proved by the queue's admission counter, not by
    // a wait the caller guesses at.
    let admitted = host::enqueued_calls(RELOAD);
    let queued = rt::spawn(async move {
        host::call(RELOAD, "expressionGet", vec![json!("reload://queued")]).await
    });
    rt::time::timeout(Duration::from_secs(5), async {
        while host::enqueued_calls(RELOAD) == admitted {
            rt::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("the queued call was never admitted to the queue");

    // The reload: unregister, then register the address again.
    host::unregister_language(RELOAD);
    host::register_language(RELOAD, HashSet::from([Capability::ExpressionGet]));

    // The queued caller fails at once — it does not wait out the 300 ms
    // running call — with the unregistered error.
    let waited = rt::time::Instant::now();
    let error = rt::time::timeout(Duration::from_secs(5), queued)
        .await
        .expect("the queued caller never answered")
        .expect("the queued task did not panic")
        .expect_err("a queued call fails when its language unregisters");
    assert!(error.to_string().contains("unregistered"), "{error}");
    assert!(
        waited.elapsed() < Duration::from_millis(200),
        "the queued caller waited for the running call: {:?}",
        waited.elapsed()
    );
    // The new registration's owner serves its calls.
    let answer = host::call(RELOAD, "expressionGet", vec![json!("reload://after")])
        .await
        .expect("the re-registered language answers");
    assert_eq!(answer["data"]["url"], "reload://after");
    // The queued request never reached the host: the old owner did not
    // drain it into the new registration.
    let served = served();
    assert!(
        !served.iter().any(|s| s.contains("reload://queued")),
        "the old owner served a queued call after unregister: {served:?}"
    );
}

/// `ad4m:host`'s `agentSign` on the web executor: the raw-payload signature
/// the `agent_sign` op answers on native — the agent languages sign their
/// expression proofs through it. The test agent signs as the main agent, the
/// only agent the web executor holds.
#[wasm_bindgen_test]
fn agent_sign_signs_the_raw_payload_as_the_main_agent() {
    boot_host();
    let signature =
        host::host_agent_sign(b"the raw payload").expect("the main agent signs the payload");
    assert_eq!(signature.len(), 64, "an ed25519 signature is 64 bytes");
    // Deterministic: the same payload re-signs to the same bytes.
    let again = host::host_agent_sign(b"the raw payload").expect("the same payload re-signs");
    assert_eq!(signature, again);
    // And a different payload signs differently.
    let other = host::host_agent_sign(b"another payload").expect("another payload signs");
    assert_ne!(signature, other);
}
