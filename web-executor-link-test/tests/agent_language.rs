//! The agent language the executor publishes profiles through is the seed's
//! `agentLanguage` pin, `LanguageError::NotFound` before a seed boots, as
//! `system_addresses.agent_language` answers on native. Its settings carry
//! the seed's `identityStore` as `storeUrl`/`storeKeys` — what
//! `write_agent_language_settings` writes into `settings.json` on every
//! native start — merged over whatever `languageSettings` names.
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
        &json!({
            "seed": {
                "agentLanguage": AGENT_LANGUAGE,
                "identityStore": {
                    "url": "https://store.test",
                    "keys": ["z6MkTestStoreKey"]
                },
                "languageSettings": {
                    AGENT_LANGUAGE: { "storeUrl": "https://stale.test", "other": 1 },
                    "QmOtherLanguage": { "x": 2 }
                }
            }
        })
        .to_string(),
    )
    .expect("boot");

    // `get_agent_language` waits on the pin's install record, which only
    // lands once the language installed through the host. A test has no
    // host to install through, so it registers the language itself — the
    // state the install ends in.
    rust_executor::language_host::register_language(
        AGENT_LANGUAGE,
        std::collections::HashSet::new(),
    );

    let language = controller
        .get_agent_language()
        .await
        .expect("a seeded executor answers its agent language");
    assert_eq!(language.address(), AGENT_LANGUAGE);

    // The seed's `identityStore` wins over `languageSettings[address]`, as
    // `write_agent_language_settings` wins on native; other fields stay.
    let settings = controller.get_settings_public(AGENT_LANGUAGE).await;
    assert_eq!(settings["storeUrl"], "https://store.test");
    assert_eq!(settings["storeKeys"], json!(["z6MkTestStoreKey"]));
    assert_eq!(settings["other"], 1);

    // An address that is not the agent language keeps its own settings.
    assert_eq!(
        controller.get_settings_public("QmOtherLanguage").await,
        json!({ "x": 2 })
    );
    assert_eq!(
        controller.get_settings_public("QmNoSettings").await,
        serde_json::Value::Null
    );
}
