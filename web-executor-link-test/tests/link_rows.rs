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
use std::cell::RefCell;
use std::rc::Rc;
use std::time::Duration;
use wasm_bindgen::closure::Closure;
use wasm_bindgen::{JsCast, JsValue};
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

/// A row whose store kept no verdict (`verdict: None` — a row written before
/// verdicts were persisted): the rebuild judges its proof again, so it counts
/// on the restore's verify meter and, for a labelled restore, its goal.
fn unverdicted_row(link: &LinkExpression) -> LinkRow {
    LinkRow {
        link: link.clone(),
        target_key: rust_executor::perspectives::sparql_store::canonical_target(&link.data.target),
        own: false,
        verdict: None,
        received_at: Some(1_765_000_000_000),
    }
}

/// Interleaved boot restores each keep their own verify meter.
/// `Duration::ZERO` slices run one row per slice, so the futures polled
/// together alternate slice for slice; the second restore with no rows
/// interleaves its plan and finish just the same. A tally or goal left in
/// the thread across a yield would let one restore's plan reset another's
/// counts and its goal replace or clear another's.
#[wasm_bindgen_test]
async fn interleaved_boot_restores_keep_their_own_verify_meters() {
    booted().await;

    // The page's progress callback, captured as the BootProgressEvent JSONs.
    let emitted = Rc::new(RefCell::new(Vec::<serde_json::Value>::new()));
    let seen = emitted.clone();
    let sink = Closure::wrap(Box::new(move |json: JsValue| {
        let json = json.as_string().expect("progress json is a string");
        seen.borrow_mut()
            .push(serde_json::from_str(&json).expect("progress json"));
    }) as Box<dyn FnMut(JsValue)>);
    rust_executor::language_host::install::register_progress_sink(
        sink.as_ref().unchecked_ref::<js_sys::Function>().clone(),
    )
    .expect("register progress sink");
    sink.forget();

    // How many checks one rejudged row costs, measured on a restore of its
    // own, so the assertions below do not hardcode the rebuild's internals.
    let calibrate = SparqlStore::new(None).expect("in-memory store");
    rust_executor::db_backend::db_backend()
        .apply_link_rows(
            "meter-calibrate",
            &[],
            &[unverdicted_row(&link(
                "test://meter/calibrate",
                LinkStatus::Shared,
            ))],
        )
        .expect("seed row");
    let per_row = link_rows::restore("meter-calibrate", &calibrate, None)
        .expect("calibration restore")
        .verified;
    assert!(per_row > 0, "a rejudged row is checked");

    for (uuid, n) in [("meter-a", 3), ("meter-b", 2)] {
        let rows: Vec<_> = (0..n)
            .map(|i| {
                unverdicted_row(&link(
                    &format!("test://meter/{uuid}/{i}"),
                    LinkStatus::Shared,
                ))
            })
            .collect();
        rust_executor::db_backend::db_backend()
            .apply_link_rows(uuid, &[], &rows)
            .expect("seed rows");
    }
    // "meter-e" seeds no rows: the second, empty restore.

    let store_a = SparqlStore::new(None).expect("in-memory store");
    let store_b = SparqlStore::new(None).expect("in-memory store");
    let store_e = SparqlStore::new(None).expect("in-memory store");
    let (a, b, e) = futures::future::join3(
        link_rows::restore_boot_sliced("meter-a", &store_a, Some("interleave-a"), Duration::ZERO),
        link_rows::restore_boot_sliced("meter-b", &store_b, Some("interleave-b"), Duration::ZERO),
        link_rows::restore_boot_sliced("meter-e", &store_e, Some("interleave-e"), Duration::ZERO),
    )
    .await;
    let (a, b, e) = (
        a.expect("a restored"),
        b.expect("b restored"),
        e.expect("e restored"),
    );

    // Each restore's counts are its own slices' checks — not what was in the
    // thread's tally when its neighbours yielded.
    assert_eq!((a.rows, a.rejudged), (3, 3));
    assert_eq!((b.rows, b.rejudged), (2, 2));
    assert_eq!((e.rows, e.rejudged), (0, 0));
    assert_eq!(a.verified, 3 * per_row, "a's verified counts a's checks");
    assert_eq!(b.verified, 2 * per_row, "b's verified counts b's checks");
    assert_eq!(e.verified, 0, "the empty restore checked nothing");

    // The goal its `add`s report against is the restore's own too: every
    // `verifying` step of a phase counts to that phase's own goal, and the
    // empty restore (no rejudged rows, no goal) posts none.
    let emitted = emitted.borrow();
    let verify: Vec<_> = emitted
        .iter()
        .filter(|event| event["status"].as_str() == Some("verifying"))
        .collect();
    for (phase, goal) in [
        ("perspective interleave-a", 3u64),
        ("perspective interleave-b", 2u64),
    ] {
        assert!(
            verify
                .iter()
                .all(|event| event["phase"].as_str() != Some(phase)
                    || event["total"].as_u64() == Some(goal)),
            "a verifying step of {phase} under another goal: {verify:?}"
        );
        assert!(
            verify
                .iter()
                .any(|event| event["phase"].as_str() == Some(phase)
                    && event["total"].as_u64() == Some(goal)
                    && event["index"].as_u64() == Some(goal)),
            "{phase} did not report its own goal of {goal}: {verify:?}"
        );
    }
    assert!(
        verify
            .iter()
            .all(|event| event["phase"].as_str() != Some("perspective interleave-e")),
        "the empty restore posted a verifying step: {verify:?}"
    );
}
