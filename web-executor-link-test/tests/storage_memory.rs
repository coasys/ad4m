//! Phase A2: the database's storage choice when nothing can persist it. Under Node there is
//! no OPFS sync access handles, and this Worker attaches no file store, so the choice falls
//! through every persistent backend to `memory`, and the executor still boots on it.
//!
//! Its own test binary: the storage choice is made once per Worker.
#![cfg(target_arch = "wasm32")]

use rust_executor::web::{boot, db};
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen_test]
async fn without_opfs_or_a_file_store_the_database_is_in_memory() {
    assert_eq!(db::backend(), None, "no choice before open_storage");
    let opened = db::open_storage(true).await.expect("open_storage");
    assert_eq!(opened.backend, db::Backend::Memory);
    assert!(!opened.backend.persistent());
    // Every rung that was tried says why it was passed over, in order.
    let tried: Vec<&str> = opened.skipped.iter().map(|(b, _)| b.name()).collect();
    assert_eq!(tried, ["opfs", "file-store"], "{:?}", opened.skipped);
    // A second call keeps the first choice.
    assert_eq!(
        db::open_storage(true).await.expect("open_storage").backend,
        db::Backend::Memory
    );
    assert_eq!(db::backend(), Some(db::Backend::Memory));
    // Even a later `persist: false` does not change it.
    assert_eq!(
        db::open_storage(false).await.expect("open_storage").backend,
        db::Backend::Memory
    );

    boot::boot("{}").expect("boot on the in-memory database");
    // Snapshots are a file-store matter: flush has nothing to do here.
    db::flush().await.unwrap();
    assert!(!rust_executor::rt::fs::exists(db::SNAPSHOT_PATH).unwrap());
    // Memory owns nothing: no owner record, so a later Worker with a store chooses afresh.
    assert!(!rust_executor::rt::fs::exists(db::OWNER_PATH).unwrap());
}
