//! Phase A3: a perspective's links survive a restart. On wasm32 Oxigraph is in memory, so
//! every link write is mirrored into SQLite's `link` table (one transaction per write) and a
//! booting executor rebuilds each perspective's store from those rows.
//!
//! Its own test binary: the database is chosen once per Worker.
#![cfg(target_arch = "wasm32")]

use rust_executor::db::LinkRow;
use rust_executor::perspectives::link_rows;
use rust_executor::perspectives::sparql_store::SparqlStore;
use rust_executor::types::{ExpressionProof, Link, LinkExpression, LinkStatus};
use rust_executor::web::{boot, db};
use wasm_bindgen_test::wasm_bindgen_test;

fn link(target: &str, status: LinkStatus) -> LinkExpression {
    LinkExpression {
        author: "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK".into(),
        timestamp: "2026-12-05T00:00:00.000Z".into(),
        data: Link {
            source: "test://a3/s".into(),
            predicate: Some("test://a3/p".into()),
            target: target.into(),
        },
        proof: ExpressionProof {
            key: "#key".into(),
            signature: "00".into(),
            anchor: Some(7),
        },
        status: Some(status),
    }
}

fn targets(store: &SparqlStore) -> Vec<(String, Option<LinkStatus>, Option<u64>)> {
    let mut all: Vec<_> = store
        .get_all_links(&rust_executor::perspectives::sparql_store::EvalStop::none())
        .expect("read links")
        .into_iter()
        .map(|l| (l.data.target, l.status, l.proof.anchor))
        .collect();
    all.sort_by(|a, b| a.0.cmp(&b.0));
    all
}

/// One boot per test binary (Worker); the tests share it.
async fn booted() {
    thread_local!(static BOOTED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) });
    if !BOOTED.with(|b| b.replace(true)) {
        db::open_storage(true).await.expect("open_storage");
        boot::boot("{}").expect("boot");
    }
}

fn rows(uuid: &str) -> Vec<LinkRow> {
    rust_executor::db_backend::db_backend()
        .get_link_rows(uuid)
        .expect("read rows")
}

#[wasm_bindgen_test]
async fn links_written_through_the_mirror_come_back_in_a_new_store() {
    booted().await;
    let uuid = "a3-perspective";
    let live = SparqlStore::new(None).expect("in-memory store");

    let one = link("test://a3/one", LinkStatus::Shared);
    let two = link("test://a3/two", LinkStatus::Local);
    let gone = link("test://a3/gone", LinkStatus::Shared);
    let added = [one.clone(), two.clone(), gone.clone()];
    live.apply_diff(&[], &added, false).unwrap();
    link_rows::mirror(uuid, &live, &[], &added, false).unwrap();
    live.apply_diff(std::slice::from_ref(&gone), &[], false)
        .unwrap();
    link_rows::mirror(uuid, &live, &[gone], &[], false).unwrap();
    // A link written again (its status changed) replaces its row.
    let two_shared = link("test://a3/two", LinkStatus::Shared);
    live.apply_diff(
        std::slice::from_ref(&two),
        std::slice::from_ref(&two_shared),
        false,
    )
    .unwrap();
    link_rows::mirror(uuid, &live, &[two], &[two_shared], false).unwrap();

    // A new, empty store: what a restarted Worker has before the rebuild.
    let store = SparqlStore::new(None).expect("in-memory store");
    assert!(targets(&store).is_empty());
    assert_eq!(
        link_rows::restore(uuid, &store, None)
            .expect("restore")
            .rows,
        2
    );
    assert_eq!(targets(&store), targets(&live));
    assert_eq!(
        targets(&store),
        vec![
            ("test://a3/one".into(), Some(LinkStatus::Shared), Some(7)),
            ("test://a3/two".into(), Some(LinkStatus::Shared), Some(7)),
        ]
    );

    // Another perspective's rows stay out.
    let other = SparqlStore::new(None).expect("in-memory store");
    assert_eq!(
        link_rows::restore("another", &other, None)
            .expect("restore")
            .rows,
        0
    );

    // Dropping the perspective's rows leaves nothing to restore.
    link_rows::forget(uuid).unwrap();
    let empty = SparqlStore::new(None).expect("in-memory store");
    assert_eq!(
        link_rows::restore(uuid, &empty, None)
            .expect("restore")
            .rows,
        0
    );
}

/// Lal P1 (#2092): the row holds the proof the store kept and never loses `own`.
#[wasm_bindgen_test]
async fn a_row_holds_the_proof_the_store_kept_and_keeps_own() {
    booted().await;
    let uuid = "a3-kept";
    let live = SparqlStore::new(None).expect("in-memory store");

    let signed = link("test://a3/kept", LinkStatus::Shared);
    live.add_link(&signed).unwrap();
    link_rows::mirror(uuid, &live, &[], std::slice::from_ref(&signed), true).unwrap();
    // The same expression handed in again (addLinkExpression): not `own`, same proof.
    live.apply_diff(&[], std::slice::from_ref(&signed), false)
        .unwrap();
    link_rows::mirror(uuid, &live, &[], std::slice::from_ref(&signed), false).unwrap();
    // The same link with another signature: the store keeps the first proof.
    let mut resubmitted = signed.clone();
    resubmitted.proof.signature = "11".into();
    live.apply_diff(&[], std::slice::from_ref(&resubmitted), false)
        .unwrap();
    link_rows::mirror(uuid, &live, &[], std::slice::from_ref(&resubmitted), false).unwrap();

    let stored = rows(uuid);
    assert_eq!(stored.len(), 1, "{stored:?}");
    assert_eq!(
        stored[0].link.proof.signature, "00",
        "the kept proof, not the resubmitted one"
    );
    assert!(stored[0].own, "own is not downgraded");

    // An import's resync keeps `own` and the kept proof, in one write.
    link_rows::resync(uuid, &live).unwrap();
    let stored = rows(uuid);
    assert_eq!(stored.len(), 1, "{stored:?}");
    assert_eq!(stored[0].link.proof.signature, "00");
    assert!(stored[0].own, "a resync keeps own");
}

/// Lal P2 (#2092): rows are keyed on the target as the store normalises it.
#[wasm_bindgen_test]
async fn a_removal_by_the_canonical_spelling_removes_the_row() {
    booted().await;
    let uuid = "a3-canonical";
    let live = SparqlStore::new(None).expect("in-memory store");

    let raw = link("literal:string:a b", LinkStatus::Shared);
    live.add_link(&raw).unwrap();
    link_rows::mirror(uuid, &live, &[], std::slice::from_ref(&raw), true).unwrap();
    // The signed bytes are kept as they were signed.
    assert_eq!(rows(uuid)[0].link.data.target, "literal:string:a b");

    let canonical = link("literal:string:a%20b", LinkStatus::Shared);
    live.remove_link(&canonical).unwrap();
    assert!(targets(&live).is_empty());
    link_rows::mirror(uuid, &live, std::slice::from_ref(&canonical), &[], false).unwrap();

    let store = SparqlStore::new(None).expect("in-memory store");
    assert_eq!(
        link_rows::restore(uuid, &store, None)
            .expect("restore")
            .rows,
        0
    );
}
