//! The first auto-processor tick after `perspective.create` must not abort the
//! module. The watch loop waits one tick, then reads. On wasm32 that read runs
//! on the caller: there is no Tokio runtime for `Handle::current`.
#![cfg(target_arch = "wasm32")]

use rust_executor::web::boot::{boot, dispatch};
use serde_json::{json, Value};
use std::time::Duration;
use wasm_bindgen_test::wasm_bindgen_test;

async fn call(method: &str, params: Value) -> Value {
    let frame = json!({ "id": 1, "type": method, "params": params }).to_string();
    let reply: Value = serde_json::from_str(&dispatch(frame).await).expect("a JSON reply frame");
    match reply.get("result") {
        Some(result) => result.clone(),
        None => panic!("{method} failed: {reply}"),
    }
}

#[wasm_bindgen_test]
async fn creating_a_perspective_does_not_abort_on_the_first_auto_processor_tick() {
    boot("{}").expect("boot");
    call("agent.generate", json!({ "passphrase": "p" })).await;
    let uuid = call("perspective.create", json!({ "name": "tick" })).await["uuid"]
        .as_str()
        .expect("a perspective uuid")
        .to_string();
    // The loop's first wait is the tick interval. Nothing publishes that the
    // tick has run, so this wait is the signal that the interval has elapsed.
    rust_executor::rt::time::sleep(Duration::from_millis(1200)).await;
    let links = call("perspective.queryLinks", json!({ "uuid": uuid })).await;
    assert!(
        links.as_array().is_some(),
        "the executor answered after the first tick: {links}"
    );
}
