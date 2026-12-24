//! When the redirect guard cannot be installed, a provider call is an error, never a
//! panic: a panic traps the Worker. This file is its own wasm binary because the fixture
//! freezes the realm's `fetch` for good.
#![cfg(target_arch = "wasm32")]

use js_sys::Function;
use rust_executor::ai_service::providers::anthropic::{AnthropicChat, AnthropicDiscover};
use rust_executor::ai_service::providers::discovery::Discover;
use rust_executor::ai_service::providers::openai::OpenAiDiscover;
use rust_executor::ai_service::providers::{ChatRequest, ChatTurn, RemoteChat};
use rust_executor::types::EndpointKind;
use std::time::Duration;
use url::Url;
use wasm_bindgen::JsValue;
use wasm_bindgen_test::wasm_bindgen_test;

fn freeze_fetch() {
    Function::new_no_args(
        "Object.defineProperty(globalThis, 'fetch', \
         {value: globalThis.fetch, writable: false, configurable: false});",
    )
    .call0(&JsValue::UNDEFINED)
    .unwrap();
}

#[wasm_bindgen_test]
async fn after_an_install_failure_provider_calls_error_and_the_worker_stays_usable() {
    freeze_fetch();
    let base = Url::parse("https://127.0.0.1:1/").unwrap();

    // Constructors do not panic; each public call answers with an error.
    let chat = AnthropicChat::new("sk-secret", base.clone());
    let reply = chat
        .chat(ChatRequest::new("m", vec![ChatTurn::user("hi")]))
        .await;
    let error = reply.expect_err("chat fails closed").to_string();
    assert!(error.contains("unavailable"), "{error}");
    assert!(!error.contains("sk-secret"));

    let anthropic = AnthropicDiscover::new("k", base.clone(), Duration::from_secs(1));
    assert!(anthropic.list_models().await.is_err());
    let openai = OpenAiDiscover::new(EndpointKind::OpenAi, "k", base, Duration::from_secs(1));
    assert!(openai.list_models().await.is_err());

    // The Worker is still usable: the next call runs and answers.
    let again = anthropic.list_models().await;
    assert!(again.is_err(), "same clean error, no trap");
    let next = Function::new_no_args("return Promise.resolve(1)")
        .call0(&JsValue::UNDEFINED)
        .unwrap();
    let next = wasm_bindgen_futures::JsFuture::from(js_sys::Promise::from(next))
        .await
        .unwrap();
    assert_eq!(next.as_f64(), Some(1.0));
}
