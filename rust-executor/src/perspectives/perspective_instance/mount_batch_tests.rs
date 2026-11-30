//! Batched snapshot reads must produce the same mirror as per-record deltas.

use super::super::mounts_tests::{create, lang_links, mounted, things};
use super::*;
use crate::languages::mount_tests::{interact, load_mount_test_language};
use crate::types::{ExpressionProof, LinkStatus};
use serde_json::json;

fn canonical(links: Vec<DecoratedLinkExpression>) -> Vec<String> {
    let mut links: Vec<_> = links
        .iter()
        .map(|l| serde_json::to_string(l).unwrap())
        .collect();
    links.sort();
    links
}

#[tokio::test]
async fn mount_resync_batches_changed_record_reads_and_matches_deltas() {
    let lang = load_mount_test_language().await;
    let project = format!("{lang}://project");
    let author = "mounttest://user/original";
    let timestamp = "2026-11-20T10:00:00.000Z";
    interact(
        &project,
        "setProvenance",
        json!({"author": author, "timestamp": timestamp}),
    )
    .await
    .unwrap();
    // Five changed records and one unchanged record, which must not be read.
    for i in 1..=6 {
        create(
            &lang,
            json!({"title": format!("old {i}"), "tags": ["a", "b"]}),
        )
        .await;
    }
    let (mut batched, _) = mounted(&lang).await;
    let (mut reference, _) = mounted(&lang).await;
    for p in [&mut batched, &mut reference] {
        crate::perspectives::unregister_mount(&lang, &p.uuid);
        // A later copy of a wanted triple must be removed, keeping the
        // original expression and its provenance. An unmarked copy stays.
        let duplicate = LinkExpression {
            author: "mounttest://user/duplicate".to_string(),
            timestamp: "2026-11-21T10:00:00.000Z".to_string(),
            data: Link {
                source: format!("{lang}://t1"),
                predicate: Some("rdf://type".to_string()),
                target: "mounttest://MountThing".to_string(),
            },
            proof: ExpressionProof::default(),
            status: Some(LinkStatus::Local),
        };
        p.sparql_store
            .add_mount_links(&[duplicate.clone()], &lang)
            .unwrap();
        let mut foreign = duplicate;
        foreign.author = "mounttest://user/foreign".to_string();
        p.sparql_store.add_link(&foreign).unwrap();
    }

    let mut changed = Vec::new();
    for i in 1..=5 {
        let data = json!({"title": format!("new {i}"), "done": true, "tags": ["b", "a", "c"]});
        interact(
            &project,
            "outsideChange",
            json!({"address": format!("t{i}"), "data": data}),
        )
        .await
        .unwrap();
        changed.push(MountEntry {
            r#class: "MountThing".to_string(),
            address: format!("t{i}"),
            data,
            author: Some("mounttest://user/editor".to_string()),
            timestamp: Some("2026-11-22T10:00:00.000Z".to_string()),
        });
    }
    interact(
        &project,
        "setProvenance",
        json!({
            "author": changed[0].author, "timestamp": changed[0].timestamp
        }),
    )
    .await
    .unwrap();

    let before = batched.sparql_store.link_source_reads().len();
    let actual_report = batched.sync_mount(&lang).await.unwrap();
    let reads = batched.sparql_store.link_source_reads();
    let prefix = format!("{lang}://");
    let record_reads: Vec<_> = reads[before..]
        .iter()
        .filter(|sources| sources.iter().any(|s| s.starts_with(&prefix)))
        .cloned()
        .collect();

    let generation = reference.active_mount_generation(&lang).await.unwrap();
    let expected_report = reference
        .apply_mount_delta(
            &lang,
            &MountDelta {
                changed,
                ..Default::default()
            },
            generation,
            next_mount_seq(),
        )
        .await
        .unwrap();
    assert_eq!(actual_report, expected_report);
    assert!(actual_report.added > 0 && actual_report.removed > 0);
    // Compare full expressions (including proof, provenance and status),
    // ledger identities, and the hydrated collection order.
    assert_eq!(
        canonical(lang_links(&batched, &lang).await),
        canonical(lang_links(&reference, &lang).await)
    );
    assert_eq!(
        batched.sparql_store.mount_written(&lang).unwrap(),
        reference.sparql_store.mount_written(&lang).unwrap()
    );
    assert_eq!(things(&batched).await, things(&reference).await);
    assert_eq!(
        record_reads,
        vec![(1..=5)
            .map(|i| format!("{lang}://t{i}"))
            .collect::<Vec<_>>()],
        "all changed records must share one store read"
    );

    let before = batched.sparql_store.link_source_reads().len();
    let report = batched.sync_mount(&lang).await.unwrap();
    assert_eq!((report.added, report.removed), (0, 0));
    assert!(batched.sparql_store.link_source_reads()[before..]
        .iter()
        .all(|sources| sources.iter().all(|s| !s.starts_with(&prefix))));
}

#[tokio::test]
async fn mount_snapshot_repeated_addresses_see_preceding_writes() {
    let lang = load_mount_test_language().await;
    let author = "mounttest://user/original";
    let timestamp = "2026-11-20T10:00:00.000Z";
    interact(
        &format!("{lang}://project"),
        "setProvenance",
        json!({"author": author, "timestamp": timestamp}),
    )
    .await
    .unwrap();
    create(&lang, json!({"title": "a"})).await;
    let (mut batched, _) = mounted(&lang).await;
    let (mut reference, _) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &batched.uuid);
    crate::perspectives::unregister_mount(&lang, &reference.uuid);

    // Restore the pre-snapshot digest after a change, then change again.
    // Also include a source with no current links.
    let entries: Vec<_> = [("t1", "b"), ("t1", "a"), ("t1", "c"), ("t2", "new")]
        .into_iter()
        .map(|(address, title)| MountEntry {
            r#class: "MountThing".to_string(),
            address: address.to_string(),
            data: json!({"title": title, "done": false, "tags": []}),
            author: Some(author.to_string()),
            timestamp: Some(timestamp.to_string()),
        })
        .collect();
    let own = batched.mount_own_classes(&lang).await.unwrap();
    let (records, skipped) = batched.stage_records(&lang, &own, &entries);
    assert!(skipped.is_empty());
    let before = batched.sparql_store.link_source_reads().len();
    let mut slot = batched.mount_lifecycles.lock(&lang).await;
    let actual = batched
        .write_snapshot(&lang, &mut slot, records, skipped, next_mount_seq())
        .await
        .unwrap();
    drop(slot);
    assert_eq!(
        &batched.sparql_store.link_source_reads()[before..],
        &[vec![format!("{lang}://t1"), format!("{lang}://t2")]],
    );
    let generation = reference.active_mount_generation(&lang).await.unwrap();
    let mut expected = MountSyncReport::default();
    for entry in entries {
        let report = reference
            .apply_mount_delta(
                &lang,
                &MountDelta {
                    changed: vec![entry],
                    ..Default::default()
                },
                generation,
                next_mount_seq(),
            )
            .await
            .unwrap();
        expected.added += report.added;
        expected.removed += report.removed;
        assert!(report.skipped.is_empty());
    }
    assert_eq!(actual, expected);
    assert_eq!(
        canonical(lang_links(&batched, &lang).await),
        canonical(lang_links(&reference, &lang).await)
    );
    assert_eq!(
        batched.sparql_store.mount_written(&lang).unwrap(),
        reference.sparql_store.mount_written(&lang).unwrap()
    );
}

#[test]
fn mount_batch_store_read_matches_single_source_metadata() {
    use crate::perspectives::sparql_store::SparqlStore;
    let store = SparqlStore::new(None).unwrap();
    for source in ["mounttest://one", "mounttest://two", "other://unrelated"] {
        for (i, target) in [
            "literal:string:hello%20world",
            "literal:number:1.0",
            "test://iri",
        ]
        .into_iter()
        .enumerate()
        {
            store
                .add_link(&LinkExpression {
                    author: format!("did:key:author{i}"),
                    timestamp: format!("2026-11-20T10:00:0{i}.000Z"),
                    data: Link {
                        source: source.to_string(),
                        predicate: Some("test://value".to_string()),
                        target: target.to_string(),
                    },
                    proof: ExpressionProof {
                        key: "key".to_string(),
                        signature: "00".to_string(),
                    },
                    status: Some(if i == 1 {
                        LinkStatus::Shared
                    } else {
                        LinkStatus::Local
                    }),
                })
                .unwrap();
        }
    }
    let sources: Vec<_> = [
        "mounttest://one",
        "mounttest://two",
        "mounttest://one",
        "mounttest://missing",
    ]
    .into_iter()
    .map(str::to_string)
    .collect();
    let mut batch = store
        .query_links_by_sources(&EvalStop::none(), &sources)
        .unwrap();
    for source in &sources {
        let expected = store
            .query_links(
                &EvalStop::none(),
                Some(source),
                None,
                None,
                None,
                None,
                None,
            )
            .unwrap();
        assert_eq!(
            canonical(batch.get(source).cloned().unwrap_or_default()),
            canonical(expected)
        );
    }
    batch.remove("mounttest://one");
    batch.remove("mounttest://two");
    assert!(batch.is_empty());
    let before = store.link_source_reads().len();
    assert!(store
        .query_links_by_sources(&EvalStop::none(), &[])
        .unwrap()
        .is_empty());
    assert_eq!(store.link_source_reads().len(), before);
}
