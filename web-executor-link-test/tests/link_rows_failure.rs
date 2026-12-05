//! Lal P1 (#2092): a link row that SQLite did not take is not only logged. `mirror` fails,
//! and the failure is latched so the next `db::flush` (the host's `files.flush`, run by
//! `terminate`) reports it once.
//!
//! Its own test binary: it breaks the database.
#![cfg(target_arch = "wasm32")]

use rust_executor::perspectives::link_rows;
use rust_executor::perspectives::sparql_store::SparqlStore;
use rust_executor::types::{ExpressionProof, Link, LinkExpression, LinkStatus};
use rust_executor::web::{boot, db};
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen_test]
async fn a_failed_row_write_fails_the_mirror_and_the_next_flush() {
    db::open_storage(true).await;
    boot::boot("{}").expect("boot");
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
            .execute_batch("DROP TABLE link")
            .unwrap();
    }
    link_rows::mirror("a3-fail", &live, &[], std::slice::from_ref(&link), true)
        .expect_err("the row was not written");
    let err = db::flush().await.expect_err("flush reports the lost row");
    assert!(err.contains("a3-fail"), "{err}");
    db::flush().await.expect("reported once");
}
