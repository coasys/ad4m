//! Batched snapshot reads must produce the same mirror as per-record deltas.

use super::super::mounts_tests::{create, lang_links, things};
use super::*;
use crate::languages::mount_tests::{interact, load_mount_test_language};
use crate::types::{ExpressionProof, LinkStatus};
use serde_json::json;

/// Two perspectives with `lang` mounted by the same main agent. Each test
/// perspective setup makes a new main agent, and the mirror is in its owner's
/// private store: set both up before either mounts.
async fn mounted_pair(lang: &str) -> (PerspectiveInstance, PerspectiveInstance) {
    let (a, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let (b, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let did = crate::agent::did();
    let mut a = a.viewed_as(Some(&did));
    let mut b = b.viewed_as(Some(&did));
    a.mount(lang).await.unwrap();
    b.mount(lang).await.unwrap();
    (a, b)
}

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
    // Five property changes and one provenance-only change share one read.
    for i in 1..=5 {
        create(
            &lang,
            json!({"title": format!("old {i}"), "tags": ["a", "b"]}),
        )
        .await;
    }
    // The fixture changes provenance for every record, including this one.
    create(&lang, json!({"title": "unchanged"})).await;
    let (mut batched, mut reference) = mounted_pair(&lang).await;
    for p in [&mut batched, &mut reference] {
        crate::perspectives::unregister_mount(&lang, &p.uuid);
        // A later copy of a wanted triple must be removed, keeping the
        // original expression and its provenance. An unmarked copy stays.
        let duplicate = LinkExpression {
            author: "mounttest://user/duplicate".to_string(),
            timestamp: "2026-11-21T10:00:00.000Z".to_string(),
            data: Link {
                source: format!("{lang}://t1"),
                predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string()),
                target: "mounttest://MountThing".to_string(),
            },
            proof: ExpressionProof::default(),
            status: Some(LinkStatus::Local),
        };
        p.sparql_store
            .replace_mount_links(&[], &[duplicate.clone()], &lang)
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

    changed.push(MountEntry {
        r#class: "MountThing".into(),
        address: "t6".into(),
        data: json!({"title": "unchanged", "done": false, "tags": []}),
        author: changed[0].author.clone(),
        timestamp: changed[0].timestamp.clone(),
    });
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
        batched
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap(),
        reference
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap()
    );
    assert_eq!(things(&batched).await, things(&reference).await);
    assert_eq!(
        record_reads,
        vec![(1..=6)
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
    let (mut batched, mut reference) = mounted_pair(&lang).await;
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
        batched
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap(),
        reference
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap()
    );
}

#[tokio::test]
async fn mount_snapshot_repeated_address_with_empty_author_stays_visible() {
    repeated_address_with_empty_provenance(true).await;
}

#[tokio::test]
async fn mount_snapshot_repeated_address_with_empty_timestamp_stays_visible() {
    repeated_address_with_empty_provenance(false).await;
}

async fn repeated_address_with_empty_provenance(empty_author: bool) {
    let lang = load_mount_test_language().await;
    let (mut batched, mut reference) = mounted_pair(&lang).await;
    for p in [&batched, &reference] {
        crate::perspectives::unregister_mount(&lang, &p.uuid);
    }
    let author = "mounttest://user/original";
    let timestamp = "2026-11-20T10:00:00.000Z";
    let entries: Vec<_> = ["first", "second"]
        .into_iter()
        .enumerate()
        .map(|(i, title)| MountEntry {
            r#class: "MountThing".to_string(),
            address: "t1".to_string(),
            data: json!({"title": title}),
            author: Some(if i == 0 && empty_author { "" } else { author }.to_string()),
            timestamp: Some(
                if i == 0 && !empty_author {
                    ""
                } else {
                    timestamp
                }
                .to_string(),
            ),
        })
        .collect();
    let own = batched.mount_own_classes(&lang).await.unwrap();
    let (records, skipped) = batched.stage_records(&lang, &own, &entries);
    assert!(skipped.is_empty());
    let mut slot = batched.mount_lifecycles.lock(&lang).await;
    let actual = batched
        .write_snapshot(&lang, &mut slot, records, skipped, next_mount_seq())
        .await
        .unwrap();
    drop(slot);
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
    assert_eq!(
        actual, expected,
        "cached and freshly read links must yield the same diff"
    );
    let mut mirrors = Vec::new();
    for p in [&batched, &reference] {
        let instances = things(p).await;
        assert_eq!(
            instances.len(),
            1,
            "the repeated record must remain a class instance"
        );
        assert_eq!(instances[0]["title"], "second");
        let mut links = lang_links(p, &lang).await;
        assert_eq!(
            links.len(),
            2,
            "the type flag and final title must be visible"
        );
        assert_eq!(
            p.mirror_view()
                .unwrap()
                .sparql_store
                .mount_written(&lang)
                .unwrap()
                .len(),
            links.len(),
            "only visible record links remain owned"
        );
        for link in &mut links {
            assert_eq!(link.author, author);
            assert_eq!(link.timestamp, timestamp);
        }
        mirrors.push(canonical(links));
    }
    assert_eq!(mirrors[0], mirrors[1]);
}

#[tokio::test]
async fn mount_equal_timestamp_resync_keeps_same_provenance_as_delta() {
    let lang = load_mount_test_language().await;
    let timestamp = "2026-11-20T10:00:00.000Z";
    let project = format!("{lang}://project");
    interact(
        &project,
        "setProvenance",
        json!({
            "author": "mounttest://user/z", "timestamp": timestamp
        }),
    )
    .await
    .unwrap();
    create(&lang, json!({"title": "old"})).await;
    let (mut batched, mut reference) = mounted_pair(&lang).await;
    for p in [&batched, &reference] {
        crate::perspectives::unregister_mount(&lang, &p.uuid);
        p.sparql_store
            .replace_mount_links(
                &[],
                &[LinkExpression {
                    author: "mounttest://user/a".to_string(),
                    timestamp: timestamp.to_string(),
                    data: Link {
                        source: format!("{lang}://t1"),
                        predicate: Some(
                            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string(),
                        ),
                        target: "mounttest://MountThing".to_string(),
                    },
                    proof: ExpressionProof::default(),
                    status: Some(LinkStatus::Local),
                }],
                &lang,
            )
            .unwrap();
    }
    let entry = MountEntry {
        r#class: "MountThing".to_string(),
        address: "t1".to_string(),
        data: json!({"title": "new", "done": false, "tags": []}),
        author: Some("mounttest://user/z".to_string()),
        timestamp: Some(timestamp.to_string()),
    };
    interact(
        &project,
        "outsideChange",
        json!({"address": "t1", "data": entry.data}),
    )
    .await
    .unwrap();
    let actual = batched.sync_mount(&lang).await.unwrap();
    let generation = reference.active_mount_generation(&lang).await.unwrap();
    let expected = reference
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
    assert_eq!(actual, expected);
    assert_eq!((actual.added, actual.removed), (1, 2));
    assert_eq!(
        canonical(lang_links(&batched, &lang).await),
        canonical(lang_links(&reference, &lang).await)
    );
    assert_eq!(
        batched
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap(),
        reference
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap()
    );
    for p in [&batched, &reference] {
        let flags = p
            .with_unadmitted()
            .get_links(&LinkQuery {
                source: Some(format!("{lang}://t1")),
                predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert_eq!(flags.len(), 1);
        assert_eq!(flags[0].author, "mounttest://user/z");
    }
}

#[tokio::test]
async fn mount_equal_timestamp_winner_is_independent_of_reader_order() {
    let lang = load_mount_test_language().await;
    let (mut batched, mut reference) = mounted_pair(&lang).await;
    let source = format!("{lang}://t1");
    let copies: Vec<_> = ["mounttest://user/a", "mounttest://user/z"]
        .into_iter()
        .map(|author| LinkExpression {
            author: author.to_string(),
            timestamp: "2026-11-20T10:00:00.000Z".to_string(),
            data: Link {
                source: source.clone(),
                predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string()),
                target: "mounttest://MountThing".to_string(),
            },
            proof: ExpressionProof::default(),
            status: Some(LinkStatus::Local),
        })
        .collect();
    for (p, batch) in [(&mut batched, true), (&mut reference, false)] {
        crate::perspectives::unregister_mount(&lang, &p.uuid);
        p.sparql_store
            .replace_mount_links(&[], &copies, &lang)
            .unwrap();
        let mut current = if batch {
            p.sparql_store
                .with_unadmitted()
                .query_links_by_sources(&EvalStop::none(), &[source.clone()])
                .unwrap()
                .remove(&source)
                .unwrap()
        } else {
            p.with_unadmitted()
                .get_links(&LinkQuery {
                    source: Some(source.clone()),
                    ..Default::default()
                })
                .await
                .unwrap()
        };
        // Neither reader promises an order for equal timestamps. Exercise
        // opposite legal orders explicitly instead of depending on the index layout.
        current.sort_by(|a, b| a.author.cmp(&b.author));
        if batch {
            current.reverse();
        }
        let mut written = p.mount_written(&lang).unwrap();
        let (report, complete) = p
            .write_record(
                &lang,
                &mut written,
                StagedRecord {
                    address: "t1".to_string(),
                    source: source.clone(),
                    links: vec![copies[0].data.clone()],
                    author: Some(copies[0].author.clone()),
                    timestamp: Some(copies[0].timestamp.clone()),
                },
                &mut current,
            )
            .await
            .unwrap();
        assert!(complete);
        assert_eq!((report.added, report.removed), (0, 1));
        assert_eq!(current.len(), 1);
        assert_eq!(current[0].author, copies[0].author);
    }
    assert_eq!(
        canonical(lang_links(&batched, &lang).await),
        canonical(lang_links(&reference, &lang).await)
    );
    assert_eq!(
        batched
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap(),
        reference
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap()
    );
}

/// A Shared link and the mount's Local mirror of it have the same identity,
/// so both stores hold one reifier. A decorated read over the overlay joins
/// the reifier's annotations across the two stores: the signed copy's
/// verdict crosses with the mirror's `Local` status into a row that exists
/// in neither store, and the duplicate `Local` rows make `write_record`
/// keep one and doom the other — removing the real mirror copy by its
/// reifier. Each store must be read on its own.
#[tokio::test]
async fn mount_batch_read_does_not_doom_a_mirror_beside_its_shared_copy() {
    use crate::agent::signatures::TestSigner;
    use crate::perspectives::model_query::utils::literal_target;
    use chrono::{SecondsFormat, TimeZone};

    let lang = load_mount_test_language().await;
    let (mut batched, mut reference) = mounted_pair(&lang).await;
    let source = format!("{lang}://t1");
    let signer = TestSigner::generate();
    let when = chrono::Utc.with_ymd_and_hms(2026, 6, 1, 0, 0, 0).unwrap();
    let timestamp = when.to_rfc3339_opts(SecondsFormat::Millis, true);
    let data = Link {
        source: source.clone(),
        predicate: Some("mounttest://title".into()),
        target: literal_target(&json!("kept")).unwrap(),
    }
    .normalize();
    let mut shared = LinkExpression::from(signer.sign_at(data.clone(), when));
    shared.status = Some(LinkStatus::Shared);
    // The mirror copy repeats the record's provenance without signing it.
    let mut mirror = shared.clone();
    mirror.status = Some(LinkStatus::Local);
    mirror.proof = ExpressionProof::default();
    for p in [&mut batched, &mut reference] {
        crate::perspectives::unregister_mount(&lang, &p.uuid);
        p.sparql_store.add_link(&shared).unwrap();
        p.sparql_store
            .replace_mount_links(&[], &[mirror.clone()], &lang)
            .unwrap();
    }
    for (p, batch) in [(&mut batched, true), (&mut reference, false)] {
        let mut current = if batch {
            p.sparql_store
                .with_unadmitted()
                .query_links_by_sources(&EvalStop::none(), &[source.clone()])
                .unwrap()
                .remove(&source)
                .unwrap()
        } else {
            p.with_unadmitted()
                .get_links(&LinkQuery {
                    source: Some(source.clone()),
                    ..Default::default()
                })
                .await
                .unwrap()
        };
        let mut written = p.mount_written(&lang).unwrap();
        let (report, complete) = p
            .write_record(
                &lang,
                &mut written,
                StagedRecord {
                    address: "t1".to_string(),
                    source: source.clone(),
                    links: vec![data.clone()],
                    author: Some(signer.did.clone()),
                    timestamp: Some(timestamp.clone()),
                },
                &mut current,
            )
            .await
            .unwrap();
        assert!(complete);
        assert_eq!((report.added, report.removed), (0, 0));
        assert_eq!(current.len(), 1, "{current:?}");
        assert_eq!(current[0].status, Some(LinkStatus::Local));
        assert_eq!(
            p.mirror_view()
                .unwrap()
                .sparql_store
                .mount_written(&lang)
                .unwrap()
                .len(),
            1
        );
    }
}

#[tokio::test]
async fn mount_resync_with_non_iri_source_matches_deltas() {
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
    // Mount empty first so the reference mirror can be seeded entirely
    // through the per-record path, including the non-numeric port ID.
    let (mut batched, mut reference) = mounted_pair(&lang).await;
    let entries = |title: &str| -> Vec<MountEntry> {
        ["one", "string:xyz", "two"]
            .into_iter()
            .map(|address| MountEntry {
                r#class: "MountThing".to_string(),
                address: address.to_string(),
                data: json!({"title": title, "tags": ["b", "a"]}),
                author: Some(author.to_string()),
                timestamp: Some(timestamp.to_string()),
            })
            .collect()
    };
    assert!(oxigraph::model::NamedNode::new(format!("{lang}://string:xyz")).is_err());
    for p in [&mut batched, &mut reference] {
        crate::perspectives::unregister_mount(&lang, &p.uuid);
        let generation = p.active_mount_generation(&lang).await.unwrap();
        p.apply_mount_delta(
            &lang,
            &MountDelta {
                changed: entries("old"),
                ..Default::default()
            },
            generation,
            next_mount_seq(),
        )
        .await
        .unwrap();
    }
    let changed = entries("new");
    for entry in &changed {
        interact(
            &project,
            "outsideChange",
            json!({"address": entry.address, "data": entry.data}),
        )
        .await
        .unwrap();
    }
    let actual = batched
        .sync_mount(&lang)
        .await
        .expect("one non-IRI source must not fail the snapshot");
    let generation = reference.active_mount_generation(&lang).await.unwrap();
    let expected = reference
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
    assert_eq!(actual, expected);
    assert!(actual.added > 0 && actual.removed > 0);
    assert!(actual.skipped.is_empty());
    assert_eq!(
        canonical(lang_links(&batched, &lang).await),
        canonical(lang_links(&reference, &lang).await)
    );
    assert_eq!(
        batched
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap(),
        reference
            .mirror_view()
            .unwrap()
            .sparql_store
            .mount_written(&lang)
            .unwrap()
    );
}

#[tokio::test]
async fn mount_batch_store_read_matches_get_links_metadata_and_visibility() {
    let (perspective, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let writer = &perspective.sparql_store;
    // Unsigned links: the owner reads them, from its private store and the unadmitted graph.
    let owner = writer.local_owner("did:key:author");
    let store = &writer.view_for(&owner).with_unadmitted();
    let perspective = perspective.viewed_as(Some(&owner)).with_unadmitted();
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
                        anchor: None,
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
    // These are stored but the index reader excludes empty required metadata.
    // A removed link, and legacy links without proof/wire-target annotations,
    // must also have the same visibility and decoration through both readers.
    for (author, timestamp, target) in [
        ("", "2026-11-20T10:00:00.000Z", "test://empty-author"),
        ("did:key:author", "", "test://empty-timestamp"),
        (
            "did:key:author",
            "2026-11-20T10:00:00.000Z",
            "test://removed",
        ),
        (
            "did:key:author",
            "2026-11-20T10:00:00.000Z",
            "literal:string:hello world",
        ),
    ] {
        let link = LinkExpression {
            author: author.to_string(),
            timestamp: timestamp.to_string(),
            data: Link {
                source: "mounttest://one".to_string(),
                predicate: None,
                target: target.to_string(),
            },
            proof: ExpressionProof::default(),
            status: Some(LinkStatus::Local),
        };
        store.add_link(&link).unwrap();
        if target == "test://removed" {
            store.remove_link(&link).unwrap();
        } else if target == "literal:string:hello world" {
            // An unsigned Local link is stored in its owner's private store.
            store
                .view_private_of(&owner)
                .unwrap()
                .remove_wire_target_annotation(&link)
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
        let expected = perspective
            .get_links(&LinkQuery {
                source: Some(source.clone()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert!(expected.iter().all(|l| !l.author.is_empty()
            && !l.timestamp.is_empty()
            && l.data.target != "test://removed"));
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

#[test]
fn mount_batch_store_read_accepts_unchecked_source_ids() {
    use crate::perspectives::sparql_store::SparqlStore;
    let writer = SparqlStore::new(None).unwrap();
    // Unsigned Local links: the owner reads them, from its private store, unadmitted.
    let store = writer
        .view_for(&writer.local_owner("did:key:author"))
        .with_unadmitted();
    let sources: Vec<String> = [
        "mounttest://valid",
        "literal://string:xyz",
        "mounttest://has spaces\"<>",
    ]
    .into_iter()
    .map(str::to_string)
    .collect();
    for source in &sources {
        store
            .add_link(&LinkExpression {
                author: "did:key:author".to_string(),
                timestamp: "2026-11-20T10:00:00.000Z".to_string(),
                data: Link {
                    source: source.clone(),
                    predicate: Some("test://value".to_string()),
                    target: "literal:string:hello".to_string(),
                },
                proof: ExpressionProof::default(),
                status: Some(LinkStatus::Local),
            })
            .unwrap();
    }
    let mut requested = sources.clone();
    requested.push(sources[1].clone());
    let batch = store
        .query_links_by_sources(&EvalStop::none(), &requested)
        .unwrap();
    assert_eq!(batch.len(), sources.len());
    assert_eq!(
        store.link_source_reads(),
        sources.iter().map(|s| vec![s.clone()]).collect::<Vec<_>>(),
        "batch valid IDs once and fall back once per distinct unchecked ID"
    );
    for source in &sources {
        let expected = store
            .get_links_by_source(&EvalStop::none(), source)
            .unwrap();
        assert_eq!(expected.len(), 1);
        assert_eq!(canonical(batch[source].clone()), canonical(expected));
    }
}

/// A scalar array is one literal. A collection array is one link per element.
/// A metadata predicate fails the record before any link is returned.
#[tokio::test]
async fn expand_entry_keeps_scalars_whole_and_rejects_metadata() {
    use crate::perspectives::model_query::utils::literal_target;
    use crate::perspectives::shacl_parser::SHACLShape;

    let (mut perspective, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let shape: SHACLShape = serde_json::from_value(json!({
        "target_class": "meta://Thing",
        "properties": [
            {"path": "meta://title", "name": "title", "max_count": 1},
            {"path": "meta://tag", "name": "tags", "collection": true},
            {"path": "ad4m://ontology/proofValid", "name": "verdict", "max_count": 1}
        ]
    }))
    .unwrap();
    perspective
        .register_shapes(vec![shape], &ctx)
        .await
        .unwrap();

    let scalar = MountEntry {
        r#class: "meta://Thing".into(),
        address: "t".into(),
        data: json!({"title": ["a", "b"], "tags": ["x", "y"]}),
        author: None,
        timestamp: None,
    };
    let links = perspective
        .expand_entry("meta://Thing", &scalar, "meta://t")
        .unwrap();
    let titles: Vec<_> = links
        .iter()
        .filter(|l| l.predicate.as_deref() == Some("meta://title"))
        .map(|l| l.target.clone())
        .collect();
    assert_eq!(
        titles,
        vec![literal_target(&json!(["a", "b"])).unwrap()],
        "a scalar array must be one literal: {links:?}"
    );
    let tags: Vec<_> = links
        .iter()
        .filter(|l| l.predicate.as_deref() == Some("meta://tag"))
        .map(|l| l.target.clone())
        .collect();
    assert_eq!(
        tags.len(),
        2,
        "a collection stays one link per element: {links:?}"
    );

    let metadata = MountEntry {
        data: json!({"title": "a", "verdict": "true"}),
        ..scalar
    };
    let err = perspective
        .expand_entry("meta://Thing", &metadata, "meta://t")
        .unwrap_err();
    assert!(
        err.to_string().contains("metadata"),
        "a metadata predicate must fail the record: {err}"
    );
}

/// A repeated collection target is ordered once, in first-seen order.
#[tokio::test]
async fn a_duplicate_collection_target_is_ordered_once() {
    use crate::perspectives::model_query::utils::literal_target;
    use crate::perspectives::ordering::{
        create_strategy, parse_ordering_entries, COLLECTION_ORDER_PREDICATE,
    };
    use crate::perspectives::shacl_parser::SHACLShape;

    let (mut perspective, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let shape: SHACLShape = serde_json::from_value(json!({
        "target_class": "meta://Thing",
        "properties": [
            {"path": "meta://tag", "name": "tags", "collection": true, "ordering": "linkedList"}
        ]
    }))
    .unwrap();
    perspective
        .register_shapes(vec![shape], &ctx)
        .await
        .unwrap();
    let entry = MountEntry {
        r#class: "meta://Thing".into(),
        address: "t".into(),
        data: json!({"tags": ["z", "z", "a"]}),
        author: None,
        timestamp: None,
    };
    let links = perspective
        .expand_entry("meta://Thing", &entry, "meta://t")
        .unwrap();
    let z = literal_target(&json!("z")).unwrap();
    let a = literal_target(&json!("a")).unwrap();
    let order: Vec<String> = links
        .iter()
        .filter(|l| l.predicate.as_deref() == Some(COLLECTION_ORDER_PREDICATE))
        .map(|l| l.target.clone())
        .collect();
    let entries = parse_ordering_entries(&order, "meta://tag");
    let members = vec![(z.clone(), "0".into()), (a.clone(), "0".into())];
    let got = create_strategy("linkedList")
        .unwrap()
        .reconstruct(&members, &entries);
    assert_eq!(
        got,
        vec![z, a],
        "duplicate target ordered itself: {entries:?}"
    );
}
