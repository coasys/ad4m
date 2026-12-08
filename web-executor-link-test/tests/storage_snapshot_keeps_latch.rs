//! Phase A2: a snapshot pass waits for its own put only. A failed put of another file (the
//! agent file) stays latched through it, so the next `fs::flush` still reports the failure
//! (the snapshot loop, which only logs, must not consume it).
//!
//! Its own test binary: the storage choice and the file store are per Worker.
#![cfg(target_arch = "wasm32")]

use rust_executor::rt::fs;
use rust_executor::web::{boot, db};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen(inline_js = r#"
export function fakeStore() {
  return {
    load() { return Promise.resolve([]); },
    put(path, bytes) {
      if (path === '/ad4m-web/agent.json') return Promise.reject(new Error('quota'));
      return Promise.resolve();
    },
  };
}
"#)]
extern "C" {
    #[wasm_bindgen(js_name = fakeStore)]
    fn fake_store() -> js_sys::Object;
}

#[wasm_bindgen_test]
async fn a_snapshot_pass_does_not_drain_another_failed_put() {
    fs::restore(fake_store()).await.unwrap();
    assert_eq!(
        db::open_storage(true).await.expect("open_storage").backend,
        db::Backend::FileStore
    );
    boot::boot("{}").expect("boot");
    db::flush().await.unwrap();
    fs::flush().await.unwrap();

    fs::write("/ad4m-web/agent.json", b"{}").unwrap();
    {
        let db = rust_executor::db::Ad4mDb::global_instance();
        let db = db.lock().unwrap();
        db.as_ref()
            .unwrap()
            .connection()
            .execute_batch("CREATE TABLE marker (v TEXT); INSERT INTO marker VALUES ('x');")
            .unwrap();
    }
    // A snapshot pass, as the loop runs it: its own put succeeds.
    db::flush().await.expect("the snapshot's own put succeeded");
    assert_eq!(fs::unsettled_puts(), 0);
    let err = fs::flush()
        .await
        .expect_err("the agent file's failed put is still reported");
    assert!(err.contains("agent.json") && err.contains("quota"), "{err}");
}
