//! Phase A3: a perspective's links survive a restart. On wasm32 Oxigraph is in memory, so
//! every link write is mirrored into SQLite's `link` table (one transaction per write) and a
//! booting executor rebuilds each perspective's store from those rows.
//!
//! Its own test binary: the database is chosen once per Worker.
#![cfg(target_arch = "wasm32")]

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

#[wasm_bindgen_test]
async fn links_written_through_the_mirror_come_back_in_a_new_store() {
    db::open_storage(true).await;
    boot::boot("{}").expect("boot");
    let uuid = "a3-perspective";

    let one = link("test://a3/one", LinkStatus::Shared);
    let two = link("test://a3/two", LinkStatus::Local);
    let gone = link("test://a3/gone", LinkStatus::Shared);
    link_rows::mirror(uuid, &[], &[one.clone(), two.clone(), gone.clone()], false);
    link_rows::mirror(uuid, &[gone], &[], false);
    // A link written again (its status changed) replaces its row.
    let two_shared = link("test://a3/two", LinkStatus::Shared);
    link_rows::mirror(uuid, &[two], &[two_shared], false);

    // A new, empty store: what a restarted Worker has before the rebuild.
    let store = SparqlStore::new(None).expect("in-memory store");
    assert!(targets(&store).is_empty());
    assert_eq!(link_rows::restore(uuid, &store).expect("restore"), 2);
    assert_eq!(
        targets(&store),
        vec![
            ("test://a3/one".into(), Some(LinkStatus::Shared), Some(7)),
            ("test://a3/two".into(), Some(LinkStatus::Shared), Some(7)),
        ]
    );

    // Another perspective's rows stay out.
    let other = SparqlStore::new(None).expect("in-memory store");
    assert_eq!(link_rows::restore("another", &other).expect("restore"), 0);

    // Dropping the perspective's rows leaves nothing to restore.
    link_rows::forget(uuid);
    let empty = SparqlStore::new(None).expect("in-memory store");
    assert_eq!(link_rows::restore(uuid, &empty).expect("restore"), 0);
}
