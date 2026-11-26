//! The language host channel (S13): `expressionGet` through a registered host
//! answers with its JSON result, a rejected call surfaces the host's error, a
//! missing capability gets the native absent answer, and each request
//! completes once. The fixture host's `call` also re-enters a synchronous host
//! function (`language_host::is_registered`) while its request is in flight.
#![cfg(target_arch = "wasm32")]

use std::cell::Cell;
use std::collections::HashSet;

use rust_executor::agent::AgentContext;
use rust_executor::language_host as host;
use rust_executor::languages::capability::Capability;
use rust_executor::languages::LanguageController;
use serde_json::{json, Value as JsonValue};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

const FIXTURE: &str = "QmWebFixtureLanguage";
/// A registered language with no exports: every capability is absent.
const EMPTY: &str = "QmWebEmptyLanguage";
const REJECT_URL: &str = "fixture://reject";

thread_local! {
    /// The calls the fixture host has served, over all tests of this binary
    /// (the host registers once; tests share it).
    static CALLS: Cell<usize> = const { Cell::new(0) };
}

fn calls() -> usize {
    CALLS.with(|c| c.get())
}

/// The fixture language's JS host: `call(language, export, argsJson)`,
/// resolved with a JSON string as `web-executor/js/language-host.ts` answers.
/// Rejects an unregistered language, the reject URL, and a missing export.
fn fixture_host() -> js_sys::Function {
    let closure = Closure::wrap(Box::new(
        |language: String, export: String, args_json: String| -> js_sys::Promise {
            js_sys::Promise::new(&mut move |resolve, reject| {
                let language = language.clone();
                let export = export.clone();
                let args_json = args_json.clone();
                wasm_bindgen_futures::spawn_local(async move {
                    let answer = serve_fixture(&language, &export, &args_json);
                    match answer {
                        Ok(text) => {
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

fn serve_fixture(language: &str, export: &str, args_json: &str) -> Result<String, String> {
    CALLS.with(|c| c.set(c.get() + 1));
    // A language callback re-entering a synchronous host function while its
    // call is in flight: the channel answers it without ending the request.
    let registered = host::is_registered(language);
    if !registered {
        return Err(format!("the fixture does not serve {language}"));
    }
    let args: Vec<JsonValue> = serde_json::from_str(args_json).map_err(|e| e.to_string())?;
    match export {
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

/// Registers the host (once per binary) and the two fixture languages.
fn boot_host() {
    if !host::host_registered() {
        host::register_language_host(fixture_host()).expect("the host registers once");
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
    // And an address nobody registered stays unavailable.
    let error = controller
        .get_expression("QmNoSuchLanguage", "fixture://x")
        .await
        .expect_err("an unregistered language is not available");
    assert!(error.to_string().contains("not available"), "{error}");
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
