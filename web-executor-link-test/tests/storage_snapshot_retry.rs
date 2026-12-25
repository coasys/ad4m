//! Phase A2: a snapshot whose put fails is written again. The fake store rejects the first
//! put of the snapshot; `flush` reports it, and the next `flush` writes the snapshot again
//! (the database did not change in between), so it reaches the store.
//!
//! Its own test binary: the storage choice and the file store are per Worker.
#![cfg(target_arch = "wasm32")]

use rust_executor::rt::fs;
use rust_executor::web::{boot, db};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen(inline_js = r#"
const stored = new Map();
let failNext = false;
export function fakeStore() {
  return {
    load() { return Promise.resolve([]); },
    put(path, bytes) {
      if (path === '/ad4m-web/ad4m_db.sqlite' && failNext) {
        failNext = false;
        return Promise.reject(new Error('quota'));
      }
      stored.set(path, bytes.slice());
      return Promise.resolve();
    },
  };
}
export function failNextSnapshot() { failNext = true; stored.delete('/ad4m-web/ad4m_db.sqlite'); }
export function storedBytes(path) { return stored.get(path) ?? null; }
"#)]
extern "C" {
    #[wasm_bindgen(js_name = fakeStore)]
    fn fake_store() -> js_sys::Object;
    #[wasm_bindgen(js_name = failNextSnapshot)]
    fn fail_next_snapshot();
    #[wasm_bindgen(js_name = storedBytes)]
    fn stored_bytes(path: &str) -> Option<Vec<u8>>;
}

#[wasm_bindgen_test]
async fn a_failed_snapshot_is_written_again() {
    fs::restore(fake_store()).await.unwrap();
    assert_eq!(
        db::open_storage(true).await.expect("open_storage").backend,
        db::Backend::FileStore
    );
    boot::boot("{}").expect("boot");
    db::flush().await.unwrap();
    fs::flush().await.unwrap();

    {
        let db = rust_executor::db::Ad4mDb::global_instance();
        let db = db.lock().unwrap();
        db.as_ref()
            .unwrap()
            .connection()
            .execute_batch("CREATE TABLE marker (v TEXT); INSERT INTO marker VALUES ('x');")
            .unwrap();
    }
    fail_next_snapshot();
    let err = db::flush().await.expect_err("the failed put is reported");
    assert!(err.contains("quota"), "{err}");
    assert!(stored_bytes(db::SNAPSHOT_PATH).is_none());

    // No change since, but the last snapshot never landed: flush writes it again.
    db::flush().await.unwrap();
    let bytes = stored_bytes(db::SNAPSHOT_PATH).expect("the snapshot, written again");
    let mut check = rusqlite::Connection::open_in_memory().unwrap();
    check
        .deserialize_read_exact(rusqlite::MAIN_DB, &bytes[..], bytes.len(), true)
        .unwrap();
    let rows: i64 = check
        .query_row("SELECT count(*) FROM marker", [], |r| r.get(0))
        .unwrap();
    assert_eq!(rows, 1);
}
