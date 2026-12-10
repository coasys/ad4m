//! An empty `secret` is refused by the executor's config parsing, as the page-side
//! validator refuses it: both sides agree that no secret is the absent one.
#![cfg(target_arch = "wasm32")]

use rust_executor::config_file::parse_ice_servers;
use rust_executor::sfu::IceServerSetting;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen_test]
fn an_empty_secret_is_refused() {
    let empty = serde_json::json!({"urls": ["turn:r.example:3478"], "secret": ""});
    assert!(serde_json::from_value::<IceServerSetting>(empty).is_err());
    assert!(parse_ice_servers(r#"[{"urls":["turn:r.example:3478"],"secret":""}]"#).is_err());
}

#[wasm_bindgen_test]
fn a_null_or_present_secret_is_accepted() {
    let null = serde_json::json!({"urls": ["turn:r.example:3478"], "secret": null});
    assert!(serde_json::from_value::<IceServerSetting>(null)
        .unwrap()
        .secret
        .is_none());
    let some = serde_json::json!({"urls": ["turn:r.example:3478"], "secret": "s"});
    assert!(serde_json::from_value::<IceServerSetting>(some)
        .unwrap()
        .secret
        .is_some());
}
