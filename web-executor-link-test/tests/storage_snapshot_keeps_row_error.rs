//! Lal round 2 (#2092): a failed snapshot put does not drop a latched row-write error. The
//! first `flush` reports the put; the next one, whose snapshot succeeds, still reports the
//! row that SQLite did not take.
//!
//! Its own test binary: the storage choice and the file store are per Worker.
#![cfg(target_arch = "wasm32")]

use rust_executor::perspectives::link_rows;
use rust_executor::perspectives::sparql_store::SparqlStore;
use rust_executor::rt::fs;
use rust_executor::types::{ExpressionProof, Link, LinkExpression, LinkStatus};
use rust_executor::web::{boot, db};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen(inline_js = r#"
let failNext = false;
export function fakeStore() {
  return {
    load() { return Promise.resolve([]); },
    put(path, bytes) {
      if (path === '/ad4m-web/ad4m_db.sqlite' && failNext) {
        failNext = false;
        return Promise.reject(new Error('quota'));
      }
      return Promise.resolve();
    },
  };
}
export function failNextSnapshot() { failNext = true; }
"#)]
extern "C" {
    #[wasm_bindgen(js_name = fakeStore)]
    fn fake_store() -> js_sys::Object;
    #[wasm_bindgen(js_name = failNextSnapshot)]
    fn fail_next_snapshot();
}

#[wasm_bindgen_test]
async fn a_failed_snapshot_keeps_the_row_error_for_the_next_flush() {
    fs::restore(fake_store()).await.unwrap();
    assert_eq!(
        db::open_storage(true).await.expect("open_storage").backend,
        db::Backend::FileStore
    );
    boot::boot("{}").expect("boot");
    db::flush().await.unwrap();

    let link = LinkExpression {
        author: "did:key:z6Mk".into(),
        timestamp: "2026-12-05T00:00:00.000Z".into(),
        data: Link {
            source: "test://a3/s".into(),
            predicate: Some("test://a3/p".into()),
            target: "test://a3/t".into(),
        },
        proof: ExpressionProof {
            key: "#key".into(),
            signature: "00".into(),
            anchor: None,
        },
        status: Some(LinkStatus::Shared),
    };
    let live = SparqlStore::new(None).expect("in-memory store");
    live.add_link(&link).unwrap();
    {
        let db = rust_executor::db::Ad4mDb::global_instance();
        let db = db.lock().unwrap();
        db.as_ref()
            .unwrap()
            .connection()
            .execute_batch(
                "CREATE TRIGGER no_insert BEFORE INSERT ON link BEGIN SELECT RAISE(ABORT, 'boom'); END;",
            )
            .unwrap();
    }
    link_rows::mirror("a3-snap", &live, &[], std::slice::from_ref(&link), true)
        .expect_err("the row was not written");
    // A change the snapshot has to write (the failed row write left none).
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
    let first = db::flush().await.expect_err("the snapshot put failed");
    assert!(first.contains("quota"), "{first}");
    let second = db::flush()
        .await
        .expect_err("the row error is still reported");
    assert!(second.contains("a3-snap"), "{second}");
    db::flush().await.expect("reported once");
}
