//! Phase A2: with no OPFS (Node) but a file store attached (phase A1), the
//! database lives in memory and its snapshot is a file of that store: restored from it before
//! boot, written back after changes and on `flush`. The store is a JS fake that already holds
//! a database with a `marker` table, as a Worker that ran before would have left it.
//!
//! Its own test binary: the storage choice and the file store are per Worker.
#![cfg(target_arch = "wasm32")]

use rust_executor::rt::fs;
use rust_executor::web::{boot, db};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen(inline_js = r#"
const stored = new Map();
export function fakeStore() {
  return {
    load() { return Promise.resolve([...stored.entries()]); },
    put(path, bytes) { stored.set(path, bytes.slice()); return Promise.resolve(); },
  };
}
export function seed(path, bytes) { stored.set(path, bytes); }
export function storedBytes(path) { return stored.get(path) ?? null; }
"#)]
extern "C" {
    #[wasm_bindgen(js_name = fakeStore)]
    fn fake_store() -> js_sys::Object;
    fn seed(path: &str, bytes: &[u8]);
    #[wasm_bindgen(js_name = storedBytes)]
    fn stored_bytes(path: &str) -> Option<Vec<u8>>;
}

/// A database image with a `marker` row, as a serialized SQLite file.
fn previous_run() -> Vec<u8> {
    let conn = rusqlite::Connection::open_in_memory().unwrap();
    conn.execute_batch("CREATE TABLE marker (v TEXT); INSERT INTO marker VALUES ('from before');")
        .unwrap();
    conn.serialize(rusqlite::MAIN_DB).unwrap().to_vec()
}

fn with_db<R>(f: impl FnOnce(&rusqlite::Connection) -> R) -> R {
    let db = rust_executor::db::Ad4mDb::global_instance();
    let db = db.lock().unwrap();
    f(db.as_ref().expect("the database is open").connection())
}

#[wasm_bindgen_test]
async fn the_database_snapshot_round_trips_through_the_file_store() {
    seed(db::SNAPSHOT_PATH, &previous_run());
    fs::restore(fake_store()).await.unwrap();

    let opened = db::open_storage(true).await.expect("open_storage");
    assert_eq!(
        opened.backend,
        db::Backend::FileStore,
        "{:?}",
        opened.skipped
    );
    assert!(opened.backend.persistent());
    let tried: Vec<&str> = opened.skipped.iter().map(|(b, _)| b.name()).collect();
    // The snapshot (no record: an older build) is the owner, so OPFS is not even tried.
    assert_eq!(tried, ["opfs"]);
    assert!(
        opened.skipped[0].1.contains("recorded"),
        "{:?}",
        opened.skipped
    );
    // The choice is recorded, so a later boot reopens this backend even if OPFS appears.
    fs::flush().await.unwrap();
    assert_eq!(
        stored_bytes(db::OWNER_PATH).as_deref(),
        Some(&b"file-store"[..])
    );

    boot::boot("{}").expect("boot on the restored database");
    // The earlier run's row is there, beside the executor's own schema.
    let marker: String =
        with_db(|c| c.query_row("SELECT v FROM marker", [], |r| r.get(0))).unwrap();
    assert_eq!(marker, "from before");

    // A change reaches the store on flush, as a whole SQLite file.
    with_db(|c| c.execute("INSERT INTO marker VALUES ('from now')", [])).unwrap();
    db::flush().await.unwrap();
    fs::flush().await.unwrap();
    let bytes = stored_bytes(db::SNAPSHOT_PATH).expect("a snapshot in the store");
    assert!(bytes.starts_with(b"SQLite format 3\0"));
    let mut check = rusqlite::Connection::open_in_memory().unwrap();
    check
        .deserialize_read_exact(rusqlite::MAIN_DB, &bytes[..], bytes.len(), true)
        .unwrap();
    let rows: i64 = check
        .query_row("SELECT count(*) FROM marker", [], |r| r.get(0))
        .unwrap();
    assert_eq!(rows, 2);
    let has_schema: i64 = check
        .query_row(
            "SELECT count(*) FROM sqlite_master WHERE name = 'perspective_handle'",
            [],
            |r| r.get(0),
        )
        .unwrap();
    assert_eq!(has_schema, 1, "the executor's schema is in the snapshot");
}
