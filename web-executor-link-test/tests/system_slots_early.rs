//! The system slots are set before boot waits on the language language
//! (#2120 review): a neighbourhood join made while the language language is
//! still loading finds `neighbourhood_language()` and waits on that
//! address's record, and a language-language failure surfaces as that
//! failure, not as "Neighbourhood language not loaded".
#![cfg(target_arch = "wasm32")]

use rust_executor::language_host::install;
use rust_executor::web::boot;
use serde_json::json;
use wasm_bindgen_test::wasm_bindgen_test;

const NEIGHBOURHOOD_LANGUAGE: &str = "QmEarlyNeighbourhoodLanguage";

#[wasm_bindgen_test]
async fn slots_are_set_even_when_the_language_language_fails() {
    // No language loader is registered, so the language language's load
    // fails: the case where the old order left every slot unset.
    boot::boot(
        &json!({
            "seed": {
                "languageLanguageBundle": "not a loadable bundle",
                "neighbourhoodLanguage": NEIGHBOURHOOD_LANGUAGE,
            }
        })
        .to_string(),
    )
    .expect("boot");

    let load = install::wait_system_languages().await;
    assert!(load.is_err(), "the language language cannot load here");

    assert_eq!(
        install::neighbourhood_language().as_deref(),
        Some(NEIGHBOURHOOD_LANGUAGE),
        "the slot is set although the language language failed"
    );
    let error = install::wait_language_ready(NEIGHBOURHOOD_LANGUAGE)
        .await
        .expect_err("the neighbourhood language needs the language language");
    assert!(
        error.contains("language language"),
        "the join reports the language language's failure: {error}"
    );
}
