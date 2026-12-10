//! The web boot checks the identity settings as native start does: a seed naming an empty
//! identity store URL fails the boot with the configuration error.
#![cfg(target_arch = "wasm32")]

use rust_executor::web::boot;
use serde_json::json;
use wasm_bindgen_test::wasm_bindgen_test;

/// Turns red on: the boot path not calling `IdentitySettings::check`.
#[wasm_bindgen_test]
fn a_seed_with_an_empty_store_url_fails_the_boot() {
    let error = boot::boot(
        &json!({
            "seed": {
                "identityStore": { "url": "", "keys": [] }
            }
        })
        .to_string(),
    )
    .expect_err("an empty identity store URL must stop the boot");
    assert!(error.starts_with("identity settings:"), "{error}");
    assert!(error.contains("identityStore.url"), "{error}");
}
