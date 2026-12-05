//! The agent language the executor publishes profiles through is the seed's
//! `agentLanguage` pin, `LanguageError::NotFound` before a seed boots, as
//! `system_addresses.agent_language` answers on native.
#![cfg(target_arch = "wasm32")]

use rust_executor::languages::error::LanguageError;
use rust_executor::languages::LanguageController;
use rust_executor::web::boot;
use serde_json::json;
use wasm_bindgen_test::wasm_bindgen_test;

const AGENT_LANGUAGE: &str = "QmWebAgentLanguage";

#[wasm_bindgen_test]
async fn the_agent_language_is_the_seed_pin() {
    let controller = LanguageController::global_instance();
    let error = controller
        .get_agent_language()
        .await
        .err()
        .expect("before a seed boots there is no agent language");
    assert!(
        matches!(error, LanguageError::NotFound { .. }),
        "the absent answer is NotFound, as native: {error}"
    );

    boot::boot(
        &json!({ "seed": { "agentLanguage": AGENT_LANGUAGE } }).to_string(),
    )
    .expect("boot");

    let language = controller
        .get_agent_language()
        .await
        .expect("a seeded executor answers its agent language");
    assert_eq!(language.address(), AGENT_LANGUAGE);
}
