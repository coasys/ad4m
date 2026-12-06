//! The web Prolog stub has no pools. Removing one is the native answer for a pool
//! that is not there: success, not an error.
#![cfg(target_arch = "wasm32")]

use rust_executor::prolog_service::get_prolog_service;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen_test]
async fn remove_perspective_pool_is_ok_when_none_exists() {
    let service = get_prolog_service().await;
    service
        ._remove_perspective_pool("p".to_string())
        .await
        .expect("removing a pool that does not exist succeeds");
}
