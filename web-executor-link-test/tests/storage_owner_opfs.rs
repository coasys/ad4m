//! Phase A2: the recorded owner wins over a fresh choice. The file store says the database
//! lives in OPFS (an earlier Worker chose it), but this Worker has no OPFS: the choice is
//! `memory`, with that reason, never a new file-store snapshot that would hide the OPFS copy.
//!
//! Its own test binary: the storage choice and the file store are per Worker.
#![cfg(target_arch = "wasm32")]

use rust_executor::rt::fs;
use rust_executor::web::db;
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen(inline_js = r#"
const stored = new Map([['/ad4m-web/db-backend', new TextEncoder().encode('opfs')]]);
export function fakeStore() {
  return {
    load() { return Promise.resolve([...stored.entries()]); },
    put(path, bytes) { stored.set(path, bytes.slice()); return Promise.resolve(); },
  };
}
export function storedBytes(path) { return stored.get(path) ?? null; }
"#)]
extern "C" {
    #[wasm_bindgen(js_name = fakeStore)]
    fn fake_store() -> js_sys::Object;
    #[wasm_bindgen(js_name = storedBytes)]
    fn stored_bytes(path: &str) -> Option<Vec<u8>>;
}

#[wasm_bindgen_test]
async fn a_database_recorded_in_opfs_is_not_replaced_by_a_snapshot() {
    fs::restore(fake_store()).await.unwrap();
    let opened = db::open_storage(true).await.expect("open_storage");
    assert_eq!(opened.backend, db::Backend::Memory, "{:?}", opened.skipped);
    let reasons: Vec<String> = opened
        .skipped
        .iter()
        .map(|(b, r)| format!("{}: {r}", b.name()))
        .collect();
    assert!(
        reasons
            .iter()
            .any(|r| r.starts_with("file-store: ") && r.contains("opfs")),
        "{reasons:?}"
    );
    fs::flush().await.unwrap();
    assert_eq!(stored_bytes(db::OWNER_PATH).as_deref(), Some(&b"opfs"[..]));
    assert!(stored_bytes(db::SNAPSHOT_PATH).is_none());
}
