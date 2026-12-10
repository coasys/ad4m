//! The web executor's endpoint scan (`ai.detectEndpoints`) on wasm32: it probes
//! `localhost` and `127.0.0.1` — never the `[::1]` literal, which a page's CSP that
//! names loopback refuses before the fetch is sent — and reports what each probe saw.
//! Under Node there is no CORS, so a listening server probes `ANSWERED`; `BLOCKED`
//! (the `no-cors` probe's opaque answer) is exercised in the browser e2e.
#![cfg(target_arch = "wasm32")]

use js_sys::{Function, Promise, Reflect};
use rust_executor::ai_service::endpoints::detect::{detect_on, HOSTS};
use rust_executor::types::{EndpointKind, EndpointProbeState};
use url::Url;
use wasm_bindgen::{JsCast, JsValue};
use wasm_bindgen_futures::JsFuture;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen_test]
fn the_scan_probes_localhost_and_ipv4_never_the_ipv6_literal() {
    assert_eq!(HOSTS, ["127.0.0.1", "localhost"]);
}

#[wasm_bindgen_test]
async fn a_dead_port_probes_refused() {
    let scan = detect_on(vec![Url::parse("http://127.0.0.1:1").unwrap()]).await;
    assert!(scan.endpoints.is_empty());
    assert_eq!(scan.probes.len(), 1);
    assert_eq!(scan.probes[0].state, EndpointProbeState::Refused);
}

#[wasm_bindgen_test]
async fn a_listening_server_probes_answered_and_is_classified() {
    let (server, port, _handler) = node_http_server().await;
    let scan = detect_on(vec![
        Url::parse(&format!("http://127.0.0.1:{port}")).unwrap()
    ])
    .await;
    let _ = call(&server, "close", &[]);
    assert_eq!(scan.probes.len(), 1);
    assert_eq!(scan.probes[0].state, EndpointProbeState::Answered);
    assert_eq!(scan.endpoints.len(), 1);
    assert_eq!(scan.endpoints[0].kind, EndpointKind::Ollama);
}

#[wasm_bindgen_test]
async fn a_server_that_sends_headers_and_stalls_the_body_does_not_hold_the_scan() {
    let (server, port, _handler) = node_http_server_with(|res| {
        call(&res, "writeHead", &[200.into()]);
        // Headers out, body started, never finished.
        call(&res, "write", &[r#"{"vers"#.into()]);
    })
    .await;
    let scan = rust_executor_timeout(
        std::time::Duration::from_secs(5),
        detect_on(vec![
            Url::parse(&format!("http://127.0.0.1:{port}")).unwrap()
        ]),
    )
    .await;
    let _ = call(&server, "closeAllConnections", &[]);
    let _ = call(&server, "close", &[]);
    let scan = scan.expect("the scan finishes though the body never does");
    assert!(scan.endpoints.is_empty());
}

#[wasm_bindgen_test]
async fn an_ollama_delete_whose_error_body_stalls_fails_at_the_deadline() {
    let (server, port, _handler) = node_http_server_with(|res| {
        call(&res, "writeHead", &[500.into()]);
        // An error status, body started, never finished.
        call(&res, "write", &[r#"{"error":"bo"#.into()]);
    })
    .await;
    let base = Url::parse(&format!("http://127.0.0.1:{port}")).unwrap();
    // The outer 10 s only guards the test; the call's own deadline is 1 s.
    let outcome = rust_executor_timeout(
        std::time::Duration::from_secs(10),
        rust_executor::ai_service::providers::ollama::delete_model_within(
            &base,
            "qwen3:8b",
            std::time::Duration::from_secs(1),
        ),
    )
    .await;
    let _ = call(&server, "closeAllConnections", &[]);
    let _ = call(&server, "close", &[]);
    let error = outcome
        .expect("the delete gives up at its own deadline, not the test's")
        .expect_err("a stalled error body is a failure");
    let error = error.to_string();
    assert!(error.contains("no complete answer"), "{error}");
}

async fn rust_executor_timeout<F: std::future::Future>(
    d: std::time::Duration,
    f: F,
) -> Option<F::Output> {
    rust_executor::rt::time::timeout(d, f).await.ok()
}

/// `import(specifier)`: a `Function` built at run time may call it, so a test reaches
/// Node's modules without `web_sys`.
async fn import_module(specifier: &str) -> JsValue {
    let loader = Function::new_with_args("specifier", "return import(specifier)");
    let promise: Promise = loader
        .call1(&JsValue::UNDEFINED, &specifier.into())
        .unwrap()
        .unchecked_into();
    JsFuture::from(promise).await.unwrap()
}

/// `object.<name>(args)` through `Reflect` + `Function::call*`.
fn call(object: &JsValue, name: &str, args: &[JsValue]) -> JsValue {
    let function: Function = Reflect::get(object, &name.into()).unwrap().unchecked_into();
    match args {
        [] => function.call0(object).unwrap(),
        [a] => function.call1(object, a).unwrap(),
        [a, b] => function.call2(object, a, b).unwrap(),
        [a, b, c] => function.call3(object, a, b, c).unwrap(),
        _ => unreachable!("call with {} args", args.len()),
    }
}

/// A `node:http` server that answers every request `{"version": "…"}` — an Ollama
/// answer to the probe's `/api/version`. Returns the server, its port, and the request
/// handler's `Closure` (dropping it would detach the handler while the server runs).
async fn node_http_server() -> (
    JsValue,
    u16,
    wasm_bindgen::closure::Closure<dyn FnMut(JsValue, JsValue)>,
) {
    node_http_server_with(|res| {
        call(&res, "end", &[r#"{"version":"9.9.9"}"#.into()]);
    })
    .await
}

async fn node_http_server_with(
    on_request: impl Fn(JsValue) + 'static,
) -> (
    JsValue,
    u16,
    wasm_bindgen::closure::Closure<dyn FnMut(JsValue, JsValue)>,
) {
    let http = import_module("node:http").await;
    let handler = wasm_bindgen::closure::Closure::wrap(Box::new(move |_: JsValue, res: JsValue| {
        on_request(res);
    }) as Box<dyn FnMut(JsValue, JsValue)>);
    let server = call(
        &http,
        "createServer",
        &[handler.as_ref().unchecked_ref::<Function>().clone().into()],
    );
    let listening = Promise::new(&mut |resolve, _reject| {
        call(
            &server,
            "listen",
            &[0.into(), "127.0.0.1".into(), resolve.clone().into()],
        );
    });
    JsFuture::from(listening).await.unwrap();
    let address = call(&server, "address", &[]);
    let port = Reflect::get(&address, &"port".into())
        .unwrap()
        .as_f64()
        .unwrap() as u16;
    (server, port, handler)
}
