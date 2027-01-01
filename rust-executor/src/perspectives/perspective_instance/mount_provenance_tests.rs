//! Every link of an updated record must carry that record's effective provenance.
use super::*;

#[tokio::test]
async fn mount_author_time_only_resync_rewrites_every_link() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    for (author, timestamp) in [
        ("test://alice", "2026-11-20T10:00:00.000Z"),
        ("test://bob", "2026-11-20T10:00:00.000Z"),
        ("test://bob", "2026-11-21T10:00:00.000Z"),
    ] {
        let count = lang_links(&p, &lang).await.len();
        interact(
            &format!("{lang}://project"),
            "setProvenance",
            json!({"author": author, "timestamp": timestamp}),
        )
        .await
        .unwrap();
        let report = p.sync_mount(&lang).await.unwrap();
        assert_eq!((report.added, report.removed), (count, count));
        for link in lang_links(&p, &lang).await {
            assert_eq!(link.author, author);
            assert_eq!(link.timestamp, timestamp);
        }
        let report = p.sync_mount(&lang).await.unwrap();
        assert_eq!((report.added, report.removed), (0, 0));
    }
}

#[tokio::test]
async fn mount_delta_updates_provenance_on_unchanged_flag_links() {
    use crate::languages::mount_types::{MountDelta, MountEntry};
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "old"})).await;
    let (mut p, _) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let generation = p.active_mount_generation(&lang).await.unwrap();
    let author = "test://bob";
    let timestamp = "2026-11-21T10:00:00.000Z";
    p.apply_mount_delta(
        &lang,
        &MountDelta {
            address: None,
            changed: vec![MountEntry {
                r#class: "MountThing".into(),
                address: "t1".into(),
                data: json!({"title": "new", "done": false, "tags": []}),
                author: Some(author.into()),
                timestamp: Some(timestamp.into()),
            }],
            removed: vec![],
        },
        generation,
        super::super::mount_lifecycle::next_mount_seq(),
    )
    .await
    .unwrap();
    let links = lang_links(&p, &lang).await;
    assert!(links
        .iter()
        .any(|l| l.data.predicate.as_deref()
            == Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type")));
    for link in links {
        assert_eq!(link.author, author);
        assert_eq!(link.timestamp, timestamp);
    }
    assert_eq!(things(&p).await[0]["title"], "new");
}
