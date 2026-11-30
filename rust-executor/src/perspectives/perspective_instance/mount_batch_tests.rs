//! Batched snapshot reads must produce the same mirror as per-record deltas.

use super::super::mounts_tests::{create, lang_links, mounted, things};
use super::*;
use crate::languages::mount_tests::{interact, load_mount_test_language};
use crate::types::{ExpressionProof, LinkStatus};
use serde_json::json;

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
    let canonical = |links: Vec<DecoratedLinkExpression>| {
        let mut links: Vec<_> = links
            .iter()
            .map(|l| serde_json::to_string(l).unwrap())
            .collect();
        links.sort();
        links
    };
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
