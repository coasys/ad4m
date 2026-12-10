//! Lal P1 (#2092): a link row that SQLite did not take is not only logged. `mirror` fails,
//! and the failure is latched so the next `db::flush` (the host's `files.flush`, run by
//! `terminate`) reports it once.
//!
//! Its own test binary: it breaks the database (triggers, dropped again).
#![cfg(target_arch = "wasm32")]

use rust_executor::perspectives::link_rows;
use rust_executor::perspectives::sparql_store::SparqlStore;
use rust_executor::types::{ExpressionProof, Link, LinkExpression, LinkStatus};
use rust_executor::web::{boot, db};
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen_test]
async fn a_failed_row_write_fails_the_mirror_and_the_next_flush() {
    setup().await;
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
    sql("CREATE TRIGGER no_insert_fail BEFORE INSERT ON link BEGIN SELECT RAISE(ABORT, 'boom'); END;");
    link_rows::mirror("a3-fail", &live, &[], std::slice::from_ref(&link), true)
        .expect_err("the row was not written");
    sql("DROP TRIGGER no_insert_fail;");
    let err = db::flush().await.expect_err("flush reports the lost row");
    assert!(err.contains("a3-fail"), "{err}");
    db::flush().await.expect("reported once");
}

/// Boots once per test binary; the tests share the Worker's database.
async fn setup() {
    thread_local!(static BOOTED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) });
    if !BOOTED.with(|b| b.replace(true)) {
        db::open_storage(true).await.expect("open_storage");
        boot::boot("{}").expect("boot");
    }
}

fn link(target: &str) -> LinkExpression {
    LinkExpression {
        author: "did:key:z6Mk".into(),
        timestamp: "2026-12-05T00:00:00.000Z".into(),
        data: Link {
            source: "test://a3/s".into(),
            predicate: Some("test://a3/p".into()),
            target: target.into(),
        },
        proof: ExpressionProof {
            key: "#key".into(),
            signature: "00".into(),
            anchor: None,
        },
        status: Some(LinkStatus::Shared),
    }
}

fn sql(batch: &str) {
    let db = rust_executor::db::Ad4mDb::global_instance();
    let db = db.lock().unwrap();
    db.as_ref()
        .unwrap()
        .connection()
        .execute_batch(batch)
        .unwrap();
}

fn targets(store: &SparqlStore) -> Vec<String> {
    let mut t: Vec<String> = store
        .get_all_links(&rust_executor::perspectives::sparql_store::EvalStop::none())
        .unwrap()
        .into_iter()
        .map(|l| LinkExpression::from(l).data.target)
        .collect();
    t.sort();
    t
}

/// Lal round 2 (#2092): a row write that fails leaves the live store as the rows are, so a
/// failed addition is not served until the next restart drops it.
#[wasm_bindgen_test]
async fn a_failed_addition_is_rolled_back_in_the_live_store() {
    setup().await;
    let live = SparqlStore::new(None).expect("in-memory store");
    let kept = link("test://a3/kept");
    live.add_link(&kept).unwrap();
    link_rows::mirror("a3-roll-add", &live, &[], std::slice::from_ref(&kept), true).unwrap();

    sql("CREATE TRIGGER no_insert BEFORE INSERT ON link BEGIN SELECT RAISE(ABORT, 'boom'); END;");
    let lost = link("test://a3/lost");
    live.add_link(&lost).unwrap();
    link_rows::mirror("a3-roll-add", &live, &[], std::slice::from_ref(&lost), true)
        .expect_err("the row was not written");
    sql("DROP TRIGGER no_insert;");
    let _ = db::flush().await;
    assert_eq!(targets(&live), vec!["test://a3/kept".to_string()]);
}

/// The same for a removal: the link whose row stayed is back in the live store.
#[wasm_bindgen_test]
async fn a_failed_removal_is_rolled_back_in_the_live_store() {
    setup().await;
    let live = SparqlStore::new(None).expect("in-memory store");
    let kept = link("test://a3/kept");
    live.add_link(&kept).unwrap();
    link_rows::mirror("a3-roll-rm", &live, &[], std::slice::from_ref(&kept), true).unwrap();

    sql("CREATE TRIGGER no_delete BEFORE DELETE ON link BEGIN SELECT RAISE(ABORT, 'boom'); END;");
    live.remove_link(&kept).unwrap();
    link_rows::mirror("a3-roll-rm", &live, std::slice::from_ref(&kept), &[], true)
        .expect_err("the row was not deleted");
    sql("DROP TRIGGER no_delete;");
    let _ = db::flush().await;
    assert_eq!(targets(&live), vec!["test://a3/kept".to_string()]);
}
