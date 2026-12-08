//! Shared mounts (design 2026-11-27, §2 and §4): the mount writes its shapes
//! through `register_shapes` as the caller.

use super::mounts_tests::{create, lang_links, mounted, things};
use super::*;
use crate::languages::mount_tests::{interact, load_mount_test_language};
use crate::perspectives::shacl_parser::SUBJECT_CLASS;
use serde_json::{json, Value};

/// Every link `rdf://type ad4m://SubjectClass` on `class`.
async fn class_index(p: &PerspectiveInstance, class: &str) -> Vec<DecoratedLinkExpression> {
    p.get_links(&LinkQuery {
        source: Some(class.to_string()),
        predicate: Some("rdf://type".to_string()),
        target: Some(SUBJECT_CLASS.to_string()),
        ..Default::default()
    })
    .await
    .unwrap()
}

// --- Step 1: shapes through register_shapes (#1981) ------------------------

/// The mount's shapes are registered classes, as `register_shapes` writes
/// them: the class reads back by its IRI and its name, and the old
/// name-keyed writer's `ad4m://has_subject_class` link is not written.
#[tokio::test]
async fn mount_shapes_are_registered_classes() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);

    let shapes = p
        .shapes(Some(vec!["mounttest://MountThing".into()]))
        .unwrap();
    assert_eq!(shapes.len(), 1, "{shapes:?}");
    assert_eq!(shapes[0].name, "MountThing");
    let old_writer = p
        .get_links(&LinkQuery {
            source: Some("ad4m://self".to_string()),
            predicate: Some("ad4m://has_subject_class".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert!(old_writer.is_empty(), "add_sdna wrote: {old_writer:?}");
    assert_eq!(things(&p).await.len(), 1);
}

/// #1981: a mount shape's name must be the last segment of its target
/// class. A shape that breaks the rule refuses the mount, names the class
/// and both values, and writes nothing.
#[tokio::test]
async fn a_shape_name_that_is_not_its_class_segment_is_refused() {
    let lang = load_mount_test_language().await;
    interact(
        &format!("{lang}://project"),
        "setShapes",
        json!({"shapes": [{"name": "MountThing", "target": "mounttest://Thing"}]}),
    )
    .await
    .unwrap();
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;

    let error = p.mount(&lang).await.unwrap_err().to_string();
    for part in ["mounttest://Thing", "MountThing", "Thing"] {
        assert!(
            error.contains(part),
            "the refusal must name {part}: {error}"
        );
    }
    assert!(class_index(&p, "mounttest://Thing").await.is_empty());
    assert!(p.mounts().await.unwrap().is_empty());
}

/// The shape links are signed by the agent that mounts (the perspective's
/// owner, the caller of `mount_by`), not by the main agent.
#[tokio::test]
async fn mount_shapes_are_signed_by_the_caller() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let email = format!("mounter-{}@example.org", uuid::Uuid::new_v4().simple());
    let alice_did = crate::test_utils::create_test_user(&email);
    p.persisted.update(|h| h.add_owner(&alice_did)).await;
    let alice = AgentContext::managed(alice_did.clone());

    p.mount_by(&lang, &alice).await.unwrap();
    crate::perspectives::unregister_mount(&lang, &p.uuid);

    let index = class_index(&p, "mounttest://MountThing").await;
    assert_eq!(index.len(), 1, "{index:?}");
    assert_eq!(
        index[0].author, alice_did,
        "shape links signed by the main agent"
    );
    assert_eq!(index[0].status, Some(LinkStatus::Shared));
}

// --- Step 2: the shared mount entry (design §2.2-2.6) ------------------------

/// Every `ad4m://dna -[ad4m://mount]->` link in the store.
async fn entry_links(p: &PerspectiveInstance) -> Vec<DecoratedLinkExpression> {
    p.get_links(&LinkQuery {
        source: Some(super::mount_entry::MOUNT_ENTRY_SOURCE.to_string()),
        predicate: Some(super::mount_entry::MOUNT_ENTRY_PREDICATE.to_string()),
        ..Default::default()
    })
    .await
    .unwrap()
}

/// A mount writes one Shared entry, signed by the agent that mounts, that
/// names the purpose, the language, the shapes version and the classes.
#[tokio::test]
async fn a_mount_writes_a_shared_entry_with_its_shapes() {
    let lang = load_mount_test_language().await;
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let email = format!("entry-{}@example.org", uuid::Uuid::new_v4().simple());
    let alice_did = crate::test_utils::create_test_user(&email);
    p.persisted.update(|h| h.add_owner(&alice_did)).await;
    let alice = AgentContext::managed(alice_did.clone());

    p.mount_purpose_by(&lang, Some("tasks"), &alice)
        .await
        .unwrap();
    crate::perspectives::unregister_mount(&lang, &p.uuid);

    let links = entry_links(&p).await;
    assert_eq!(links.len(), 1, "{links:?}");
    assert_eq!(links[0].author, alice_did);
    assert_eq!(links[0].status, Some(LinkStatus::Shared));
    let entry = super::mount_entry::SharedMount::from_link(&links[0].data).unwrap();
    assert_eq!(entry.purpose, "tasks");
    assert_eq!(entry.language.as_deref(), Some(lang.as_str()));
    assert_eq!(entry.shapes_version.as_deref(), Some("2"));
    assert_eq!(entry.classes, vec!["mounttest://MountThing".to_string()]);
    // The shapes are there, by the same author.
    let index = class_index(&p, "mounttest://MountThing").await;
    assert_eq!(index[0].author, alice_did);
}

/// A refused mount writes no entry (the shapes and the entry are one diff).
#[tokio::test]
async fn a_refused_mount_writes_no_entry() {
    let lang = load_mount_test_language().await;
    interact(
        &format!("{lang}://project"),
        "setShapes",
        json!({"shapes": [{"name": "Wrong", "target": "mounttest://MountThing"}]}),
    )
    .await
    .unwrap();
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.mount(&lang).await.unwrap_err();
    assert!(entry_links(&p).await.is_empty());
}

/// `perspective.mounts` lists each purpose in force with its language,
/// shapes version, classes, phase, author and time. Without a purpose the
/// mount uses the language's name, or its address when it has none.
#[tokio::test]
async fn mounts_lists_the_purposes_in_force() {
    let lang = load_mount_test_language().await;
    let (p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);

    let list = p.mount_list().await.unwrap();
    assert_eq!(list.len(), 1, "{list:?}");
    let info = &list[0];
    assert!(!info.purpose.is_empty());
    assert_eq!(info.language, lang);
    assert_eq!(info.shapes_version.as_deref(), Some("2"));
    assert_eq!(info.classes, vec!["mounttest://MountThing".to_string()]);
    assert_eq!(
        info.phase,
        crate::languages::mount_types::MountState::Active
    );
    assert_eq!(
        info.author,
        crate::agent::did_for_context(&AgentContext::main_agent()).unwrap()
    );
}

/// H1: only an owner of the perspective may change its mounts.
#[tokio::test]
async fn a_caller_who_is_not_an_owner_may_not_mount() {
    let lang = load_mount_test_language().await;
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let email = format!("stranger-{}@example.org", uuid::Uuid::new_v4().simple());
    let stranger = AgentContext::managed(crate::test_utils::create_test_user(&email));

    let error = p
        .mount_purpose_by(&lang, Some("tasks"), &stranger)
        .await
        .unwrap_err();
    assert!(error.to_string().contains("owner"), "{error}");
    assert!(entry_links(&p).await.is_empty());
    assert!(class_index(&p, "mounttest://MountThing").await.is_empty());
}

// --- Step 3: reconcile from the entries (design §4.1-4.4) ---------------------

/// Every Shared link of `p`: what its link language would carry to a peer.
async fn shared_links(p: &PerspectiveInstance) -> Vec<LinkExpression> {
    p.get_links(&LinkQuery::default())
        .await
        .unwrap()
        .into_iter()
        .filter(|l| l.status == Some(LinkStatus::Shared))
        .map(LinkExpression::from)
        .collect()
}

/// A peer node: a fresh perspective that received `links` as a remote diff.
async fn peer_with(links: Vec<LinkExpression>) -> PerspectiveInstance {
    let (p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.persist_remote_diff(crate::types::PerspectiveDiff {
        additions: links,
        removals: Vec::new(),
    })
    .unwrap();
    p
}

/// A remote diff with an entry and its shapes activates the mount on the
/// peer with no local `mount` call: the diff wakes the mount loop, and
/// reconcile installs nothing new (the language is there), reads the
/// snapshot as the peer's owner and mirrors it.
#[tokio::test]
async fn a_peer_activates_a_mount_from_a_remote_entry() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p1, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p1.uuid);

    let mut p2 = peer_with(shared_links(&p1).await).await;
    // The diff asked the loop for a reconcile.
    tokio::time::timeout(
        std::time::Duration::from_secs(1),
        p2.mount_lifecycles.reconcile.notified(),
    )
    .await
    .expect("the remote entry did not wake the mount loop");
    p2.reconcile_mounts().await;
    let list = p2.mount_list().await.unwrap();
    let mirrored = things(&p2).await;
    crate::perspectives::unregister_mount(&lang, &p2.uuid);
    assert_eq!(list.len(), 1, "{list:?}");
    assert_eq!(
        list[0].phase,
        crate::languages::mount_types::MountState::Active
    );
    assert_eq!(mirrored.len(), 1, "{mirrored:?}");
}

/// An unmount on one node empties the mirror and removes the shapes on a
/// peer that receives it.
#[tokio::test]
async fn a_remote_unmount_empties_the_peers_mirror_and_shapes() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p1, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p1.uuid);
    let before = shared_links(&p1).await;
    let mut p2 = peer_with(before.clone()).await;
    p2.reconcile_mounts().await;
    assert_eq!(things(&p2).await.len(), 1);

    p1.unmount(&lang).await.unwrap();
    let after = shared_links(&p1).await;
    let added: Vec<LinkExpression> = after
        .iter()
        .filter(|l| !before.contains(l))
        .cloned()
        .collect();
    let removed: Vec<LinkExpression> = before
        .iter()
        .filter(|l| !after.contains(l))
        .cloned()
        .collect();
    assert_eq!(added.len(), 1, "one empty entry: {added:?}");
    assert!(!removed.is_empty(), "the shapes go in the same diff");
    p2.persist_remote_diff(crate::types::PerspectiveDiff {
        additions: added,
        removals: removed,
    })
    .unwrap();
    p2.reconcile_mounts().await;

    assert!(lang_links(&p2, &lang).await.is_empty());
    assert!(p2.get_shape("mounttest://MountThing").is_err());
    assert!(p2.mount_list().await.unwrap().is_empty());
    assert!(crate::perspectives::perspectives_for_mount(&lang).is_empty());
}

/// An empty snapshot leaves no mirror ledger entries. Reconcile must
/// still find the active mount and stop routing deltas to it on unmount.
#[tokio::test]
async fn a_remote_unmount_deactivates_a_peer_with_an_empty_mirror() {
    let lang = load_mount_test_language().await;
    let (mut p1, _ctx) = mounted(&lang).await;
    let before = shared_links(&p1).await;
    let mut p2 = peer_with(before.clone()).await;
    p2.reconcile_mounts().await;
    assert!(p2.active_mount_generation(&lang).await.is_some());
    assert!(p2.sparql_store.mounted_languages().unwrap().is_empty());
    assert!(crate::perspectives::perspectives_for_mount(&lang).contains(&p2.uuid));

    p1.unmount(&lang).await.unwrap();
    let after = shared_links(&p1).await;
    p2.persist_remote_diff(crate::types::PerspectiveDiff {
        additions: after
            .iter()
            .filter(|link| !before.contains(link))
            .cloned()
            .collect(),
        removals: before
            .iter()
            .filter(|link| !after.contains(link))
            .cloned()
            .collect(),
    })
    .unwrap();
    assert!(p2.mounts().await.unwrap().is_empty());

    p2.reconcile_mounts().await;
    let active = p2.active_mount_generation(&lang).await.is_some();
    let registered = crate::perspectives::perspectives_for_mount(&lang).contains(&p2.uuid);
    crate::perspectives::unregister_mount(&lang, &p2.uuid);
    assert!(!active, "an empty mirror left the peer's mount active");
    assert!(!registered, "an empty mirror left the peer registered");
}

/// Finding 3: the unmount entry is written first, so reconcile never
/// activates the language again, and a mirror link left behind (a cleanup
/// that failed) is removed on the next run.
#[tokio::test]
async fn an_unmounted_language_is_never_reactivated_and_leftovers_go() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    p.unmount(&lang).await.unwrap();
    // What a failed cleanup leaves.
    p.add_mount_links(
        &lang,
        vec![Link {
            source: format!("{lang}://t1"),
            predicate: Some("mounttest://title".to_string()),
            target: "literal:string:left".to_string(),
        }],
    )
    .await
    .unwrap();

    p.reconcile_mounts().await;
    assert!(lang_links(&p, &lang).await.is_empty());
    assert!(p.active_mount_generation(&lang).await.is_none());
    assert!(crate::perspectives::perspectives_for_mount(&lang).is_empty());
}

/// Finding 7: a new build mounted in the same purpose takes over the
/// purpose's classes, the old build's mirror goes, and a class the new
/// build dropped loses its shapes.
#[tokio::test]
async fn a_new_build_in_the_same_purpose_replaces_the_old_one() {
    let old = load_mount_test_language().await;
    let new = load_mount_test_language().await;
    interact(
        &format!("{old}://project"),
        "setShapes",
        json!({"shapes": [
            {"name": "MountThing", "target": "mounttest://MountThing"},
            {"name": "Retired", "target": "mounttest://Retired"}
        ]}),
    )
    .await
    .unwrap();
    create(&old, json!({"title": "old"})).await;
    let (mut p, ctx) = {
        let (mut p, _shapes, ctx) =
            crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
        p.mount_purpose_by(&old, Some("things"), &ctx)
            .await
            .unwrap();
        (p, ctx)
    };
    assert!(p.get_shape("mounttest://Retired").is_ok());

    p.mount_purpose_by(&new, Some("things"), &ctx)
        .await
        .unwrap();
    let list = p.mount_list().await.unwrap();
    let old_links = lang_links(&p, &old).await;
    let retired = p.get_shape("mounttest://Retired");
    for lang in [&old, &new] {
        crate::perspectives::unregister_mount(lang, &p.uuid);
    }
    assert_eq!(list.len(), 1, "{list:?}");
    assert_eq!(list[0].language, new);
    assert_eq!(list[0].classes, vec!["mounttest://MountThing".to_string()]);
    assert!(old_links.is_empty(), "the old build's mirror stayed");
    assert!(
        retired.is_err(),
        "a class the new build dropped kept its shapes"
    );
    assert!(p.get_shape("mounttest://MountThing").is_ok());
}

/// The refusal `language_by_ref` gives an untrusted, untemplated language
/// names its author; that is what puts a mount in `PendingApproval`.
#[test]
fn the_untrusted_install_refusal_names_the_author() {
    let message = "Language not created by trusted agent: did:key:z6MkAuthor and is not \
                   templated... aborting language install. Language metadata: {}";
    assert_eq!(
        super::mounts::untrusted_author(message).as_deref(),
        Some("did:key:z6MkAuthor")
    );
    assert_eq!(super::mounts::untrusted_author("timeout"), None);
}

// --- Step 4: findings 2 and 5 (findings 4 and 6: mount_ws_tests, mount_init) --

/// Finding 2: one bad record does not freeze the mirror. The others are
/// written; the bad one is skipped and reported.
#[tokio::test]
async fn a_bad_record_is_skipped_and_the_others_are_written() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    interact(
        &format!("{lang}://project"),
        "setSnapshotFault",
        json!({"extra": [{"class": "NoSuchClass", "address": "bad", "data": {}}]}),
    )
    .await
    .unwrap();
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    assert_eq!(things(&p).await.len(), 1);

    let report = p.sync_mount(&lang).await.unwrap();
    assert_eq!(report.skipped.len(), 1, "{report:?}");
    assert_eq!(report.skipped[0].address, "bad");
    assert_eq!(report.skipped[0].class, "NoSuchClass");
    assert!(
        report.skipped[0].reason.contains("NoSuchClass"),
        "{report:?}"
    );
}

/// Finding 2: a skipped record keeps its last good mirror version; the
/// sweep does not remove it.
#[tokio::test]
async fn a_skipped_record_keeps_its_last_good_version() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({"title": "b"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    assert_eq!(things(&p).await.len(), 2);

    // t2 turns bad in the language: its record names no class it holds.
    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t2"}),
    )
    .await
    .unwrap();
    interact(
        &format!("{lang}://project"),
        "setSnapshotFault",
        json!({"extra": [{"class": "NoSuchClass", "address": "t2", "data": {}}]}),
    )
    .await
    .unwrap();
    let report = p.sync_mount(&lang).await.unwrap();

    assert_eq!(report.skipped.len(), 1, "{report:?}");
    let instances = things(&p).await;
    assert_eq!(
        instances.len(),
        2,
        "the skipped record lost its mirror: {instances:?}"
    );
}

/// Finding 5: a delta that arrives while the mount is `Mounting` is queued
/// and applied right after the first snapshot, without waiting a tick.
#[tokio::test]
async fn a_delta_during_mounting_is_visible_right_after_activation() {
    use super::mount_gates::{gates, MountPoint};
    use crate::languages::mount_types::{MountDelta, MountEntry};
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    crate::perspectives::register_perspective(p.uuid.clone(), p.clone());

    let gate = gates::arm(&lang, MountPoint::InitialSnapshotFetched);
    let mut mounting = p.clone();
    let l = lang.clone();
    let mount = tokio::spawn(async move { mounting.mount(&l).await });
    gate.arrived().await;
    crate::perspectives::handle_mount_delta_from_language_impl(
        MountDelta {
            address: Some("t1".to_string()),
            changed: vec![MountEntry {
                r#class: "MountThing".to_string(),
                address: "t1".to_string(),
                data: json!({"title": "pushed"}),
                author: None,
                timestamp: None,
            }],
            removed: vec![],
        },
        lang.clone(),
        AgentContext::main_agent(),
    )
    .await;
    gate.release();
    mount.await.unwrap().unwrap();

    let instances = things(&p).await;
    crate::perspectives::remove_perspective(&p.uuid).await;
    assert_eq!(instances.len(), 1, "{instances:?}");
    assert_eq!(
        instances[0]["title"], "pushed",
        "the queued delta was dropped"
    );
}

// --- Step 5: finding 1 (cost of a resync) -------------------------------------

/// Finding 1: a resync whose snapshot did not change reads no link and the
/// ledger not at all, and writes nothing.
#[tokio::test]
async fn an_unchanged_resync_reads_and_writes_nothing() {
    use std::sync::atomic::Ordering;
    let lang = load_mount_test_language().await;
    for i in 0..10 {
        create(&lang, json!({"title": format!("t{i}")})).await;
    }
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);

    let reads = super::mounts::MIRROR_READS.load(Ordering::SeqCst);
    let ledger = super::mount_links::LEDGER_READS.load(Ordering::SeqCst);
    let report = p.sync_mount(&lang).await.unwrap();
    assert_eq!((report.added, report.removed), (0, 0));
    assert_eq!(
        super::mounts::MIRROR_READS.load(Ordering::SeqCst) - reads,
        0,
        "an unchanged resync read mirror links"
    );
    assert_eq!(
        super::mount_links::LEDGER_READS.load(Ordering::SeqCst) - ledger,
        0,
        "an unchanged resync read the ledger"
    );

    // A changed record is written; a record that left the snapshot goes.
    interact(
        &format!("{lang}://project"),
        "outsideChange",
        json!({"address": "t1", "data": {"title": "changed"}}),
    )
    .await
    .unwrap();
    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t2"}),
    )
    .await
    .unwrap();
    let report = p.sync_mount(&lang).await.unwrap();
    assert_eq!(report.added, 1, "{report:?}");
    let instances = things(&p).await;
    assert_eq!(instances.len(), 9, "{instances:?}");
    assert!(instances.iter().any(|i| i["title"] == "changed"));
}

/// Finding 1: cleanup reads the mirror through the ledger mark, not by a
/// scan of every link: with many unrelated links in the perspective an
/// unmount removes exactly the mirror.
#[tokio::test]
async fn an_unmount_removes_only_marked_links_among_many_others() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, ctx) = mounted(&lang).await;
    let unrelated: Vec<Link> = (0..200)
        .map(|i| Link {
            source: format!("ex://note/{i}"),
            predicate: Some("ex://says".to_string()),
            target: format!("literal:string:{i}"),
        })
        .collect();
    p.add_links(unrelated, LinkStatus::Local, None, &ctx)
        .await
        .unwrap();
    let before = p.get_links(&LinkQuery::default()).await.unwrap().len();
    let mirror = lang_links(&p, &lang).await.len();

    p.unmount(&lang).await.unwrap();
    assert!(lang_links(&p, &lang).await.is_empty());
    let notes = p
        .get_links(&LinkQuery {
            predicate: Some("ex://says".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(notes.len(), 200);
    assert!(before > mirror);
}

// --- Step 6: provenance (design §6) -------------------------------------------

/// The instances of `class` a model query returns without `includeUnverified`.
async fn default_query(p: &PerspectiveInstance, class: &str) -> Vec<Value> {
    let result = p.model_query(class, "{}").await.expect("model_query");
    serde_json::from_str::<Value>(&result).unwrap()["instances"]
        .as_array()
        .unwrap()
        .clone()
}

/// A mirror link carries the record's author and time, as the language gave
/// them, and no signature: its stored verdict is false. The default model
/// query still returns the mirrored instance.
#[tokio::test]
async fn mirror_links_carry_the_records_provenance_and_no_signature() {
    let lang = load_mount_test_language().await;
    let author = "mounttest://user/octocat";
    let time = "2026-11-20T10:00:00.000Z";
    interact(
        &format!("{lang}://project"),
        "setProvenance",
        json!({"author": author, "timestamp": time}),
    )
    .await
    .unwrap();
    create(&lang, json!({"title": "a"})).await;
    let (p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);

    let links = lang_links(&p, &lang).await;
    assert!(!links.is_empty());
    for link in &links {
        assert_eq!(link.author, author, "{link:?}");
        assert_eq!(link.timestamp, time, "{link:?}");
        assert_ne!(
            link.proof.valid,
            Some(true),
            "a mirror link verified: {link:?}"
        );
    }
    assert_eq!(
        default_query(&p, "MountThing").await.len(),
        1,
        "the default query hid the mirror"
    );
}

/// A record without provenance is shown as said by the language: its
/// address is the author, never this node's agent.
#[tokio::test]
async fn a_record_without_provenance_is_authored_by_the_language() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let main = crate::agent::did_for_context(&AgentContext::main_agent()).unwrap();
    for link in lang_links(&p, &lang).await {
        assert_eq!(link.author, lang, "{link:?}");
        assert_ne!(link.author, main);
    }
}

/// The exemption is the ledger mark, not "unsigned": an unsigned Local link
/// a caller wrote by hand stays hidden from the default model query.
#[tokio::test]
async fn a_hand_written_unsigned_link_stays_hidden() {
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.register_shape_json(
        &json!({
            "target_class": "app://Note",
            "properties": [
                {"path": "rdf://type", "name": "type", "has_value": "app://Note", "min_count": 1, "max_count": 1}
            ]
        })
        .to_string(),
        &ctx,
    )
    .await
    .unwrap();
    let unsigned = LinkExpression {
        author: "did:key:z6MkNobodySigned".to_string(),
        timestamp: "2026-11-20T10:00:00.000Z".to_string(),
        data: Link {
            source: "app://note/1".to_string(),
            predicate: Some("rdf://type".to_string()),
            target: "app://Note".to_string(),
        },
        proof: Default::default(),
        status: Some(LinkStatus::Local),
    };
    p.add_link_expression(unsigned, LinkStatus::Local, None)
        .await
        .unwrap();
    let rows = default_query(&p, "Note").await;
    assert!(
        rows.is_empty(),
        "an unsigned hand-written link showed: {rows:?}"
    );
}

#[tokio::test]
async fn mount_h2_requires_shared_and_verified_through_storage() {
    use super::mount_entry::SharedMount;
    use crate::agent::signatures::TestSigner;
    let (mut p, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    for (purpose, status, signed) in [
        ("signed-shared", LinkStatus::Shared, true),
        ("signed-local", LinkStatus::Local, true),
        ("unsigned-shared", LinkStatus::Shared, false),
        ("unsigned-local", LinkStatus::Local, false),
    ] {
        let data = SharedMount::mount(purpose, "test-language", None, vec![])
            .to_link()
            .unwrap();
        let mut link = LinkExpression::from(TestSigner::generate().sign(data));
        if !signed {
            link.proof.signature.clear();
        }
        p.add_link_expression(link, status, None).await.unwrap();
    }
    assert_eq!(
        entry_links(&p).await.len(),
        4,
        "all expressions reached real storage"
    );
    let purposes = p.purposes_in_force().await.unwrap();
    assert_eq!(
        purposes.keys().cloned().collect::<Vec<_>>(),
        vec!["signed-shared"]
    );
}

#[path = "mount_revision_tests.rs"]
mod revision_tests;

#[path = "mount_provenance_tests.rs"]
mod provenance_tests;

#[tokio::test]
async fn mount_list_exposes_shapes_behind_until_adoption() {
    let lang = load_mount_test_language().await;
    let (mut p, _) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let listed = serde_json::to_value(p.mount_list().await.unwrap()).unwrap();
    assert_eq!(listed[0]["shapesBehind"], false);
    interact(
        &format!("{lang}://project"),
        "setVersion",
        json!({"version": "3"}),
    )
    .await
    .unwrap();
    p.sync_mount(&lang).await.unwrap();
    let listed = serde_json::to_value(p.mount_list().await.unwrap()).unwrap();
    assert_eq!(listed[0]["shapesBehind"], true);
    assert_eq!(listed[0]["shapesVersion"], "2");
    p.mount(&lang).await.unwrap();
    let listed = serde_json::to_value(p.mount_list().await.unwrap()).unwrap();
    assert_eq!(listed[0]["shapesBehind"], false);
    assert_eq!(listed[0]["shapesVersion"], "3");
}

// --- Step 7: purposes in use (design §3.3, §3.4) ------------------------------

/// A language whose `expressionCreate` answers `counted://<n>`.
async fn load_counting_language() -> String {
    crate::test_utils::init_v8_platform();
    crate::test_utils::test_languages_directory();
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    let source = format!(
        "export const name = \"counting-purpose\";\n\
         let count = 0; const values = new Map();\n\
         export async function init() {{}}\n\
         export function isPublic() {{ return false; }}\n\
         export async function expressionCreate(content) {{ count++; const id = \"counted://\" + count; values.set(id, content); return id; }}\n\
         export async function expressionGet(id) {{ return {{ author: \"did:key:counting\", timestamp: new Date(0).toISOString(), data: values.get(id), proof: {{ signature: \"\", key: \"\" }} }}; }}\n\
         export function interactions(a) {{ return []; }}\n\
         // instance {}\n",
        uuid::Uuid::new_v4()
    );
    let controller = crate::languages::LanguageController::global_instance();
    let address = crate::content_hash::content_hash(&source);
    let path = controller
        .save_language_bundle(&address, &source, None)
        .unwrap();
    controller.load_language(path, false).await.unwrap()
}

/// A perspective with class `Doc` whose `file` property names
/// `resolveLanguage: "purpose:files"`.
async fn doc_perspective() -> (PerspectiveInstance, AgentContext) {
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.register_shape_json(
        &json!({
            "target_class": "app://Doc",
            "properties": [
                {"path": "rdf://type", "name": "type", "has_value": "app://Doc", "min_count": 1, "max_count": 1},
                {"path": "app://file", "name": "file", "max_count": 1, "writable": true,
                 "resolve_language": "purpose:files"}
            ]
        })
        .to_string(),
        &ctx,
    )
    .await
    .unwrap();
    (p, ctx)
}

/// `resolveLanguage: "purpose:<name>"` writes through the language the
/// purpose holds in this neighbourhood.
#[tokio::test]
async fn a_purpose_resolve_language_writes_through_the_mounted_language() {
    let files = load_counting_language().await;
    let (mut p, ctx) = doc_perspective().await;
    p.mount_purpose_by(&files, Some("files"), &ctx)
        .await
        .unwrap();
    let list = serde_json::to_value(p.mount_list().await.unwrap()).unwrap();
    assert!(list[0].get("mirrors").is_none());
    assert_eq!(list[0]["phase"]["kind"], "active");
    assert_eq!(list[0]["classes"], json!([]));
    assert!(list[0].get("shapesVersion").is_none());
    let entries = entry_links(&p).await;
    assert_eq!(entries.len(), 1);
    assert_eq!(entries[0].status, Some(LinkStatus::Shared));
    assert_eq!(entries[0].proof.valid, Some(true));
    assert!(p.sparql_store.mounted_languages().unwrap().is_empty());
    assert!(crate::perspectives::perspectives_for_mount(&files).is_empty());

    let stored = p
        .resolve_property_value("Doc", "file", &json!("hello"), &ctx)
        .await
        .unwrap();
    assert!(
        stored.starts_with(&format!("{files}://")) && stored.contains("counted://"),
        "{stored}"
    );
    p.add_links(
        vec![
            Link {
                source: "app://doc".into(),
                predicate: Some("rdf://type".into()),
                target: "app://Doc".into(),
            },
            Link {
                source: "app://doc".into(),
                predicate: Some("app://file".into()),
                target: stored,
            },
        ],
        LinkStatus::Shared,
        None,
        &ctx,
    )
    .await
    .unwrap();
    let data: Value =
        serde_json::from_str(&p.model_query("app://Doc", "{}").await.unwrap()).unwrap();
    assert_eq!(data["instances"][0]["file"], "hello");

    // Reconcile and unmount must not enter the mirror at all.
    super::mounts::MIRROR_READS.store(0, std::sync::atomic::Ordering::SeqCst);
    assert_eq!(p.sync_mount(&files).await.unwrap(), Default::default());
    p.mount_purpose_by(&files, Some("files"), &ctx)
        .await
        .unwrap();
    p.deactivate(&files).await.unwrap();
    p.reconcile_mounts().await;
    assert_eq!(
        p.mount_list().await.unwrap()[0].phase,
        crate::languages::mount_types::MountState::Active
    );
    assert!(crate::perspectives::perspectives_for_mount(&files).is_empty());
    p.unmount_purpose_by("files", &ctx).await.unwrap();
    p.reconcile_mounts().await;
    assert!(p.mount_list().await.unwrap().is_empty());
    assert!(p.sparql_store.mounted_languages().unwrap().is_empty());
    assert_eq!(
        super::mounts::MIRROR_READS.load(std::sync::atomic::Ordering::SeqCst),
        0
    );
}

/// Mirroring and binding-only languages share one list, including a binding
/// built from a template. A binding contributes no classes of its own.
#[tokio::test]
async fn mount_list_includes_mirrors_and_template_bindings_without_a_kind_flag() {
    let mirror = load_mount_test_language().await;
    let files = load_counting_language().await;
    let (mut p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.mount_purpose_by(&mirror, Some("things"), &ctx)
        .await
        .unwrap();
    let binding = p
        .mount_template_by(
            super::mount_entry::MountTemplate {
                source: files,
                data: json!({"uid": "binding-only"}),
            },
            Some("files"),
            &ctx,
        )
        .await
        .unwrap();
    crate::perspectives::unregister_mount(&mirror, &p.uuid);

    let list = serde_json::to_value(p.mount_list().await.unwrap()).unwrap();
    let rows = list.as_array().unwrap();
    assert_eq!(rows.len(), 2, "{list}");
    for (purpose, language, classes) in [
        ("things", mirror, json!(["mounttest://MountThing"])),
        ("files", binding, json!([])),
    ] {
        let row = rows.iter().find(|row| row["purpose"] == purpose).unwrap();
        assert_eq!(row["language"], language);
        assert_eq!(row["classes"], classes);
        assert_eq!(row["phase"]["kind"], "active");
        assert!(row.get("mirrors").is_none(), "{row}");
        assert!(row.get("kind").is_none(), "{row}");
    }
}

/// The list reports the classes the signed entry claims; it does not check them
/// against the language. `perspective.mount` derives an entry's classes from the
/// language's shapes, so a binding-only mount it writes claims none, but a
/// hand-written entry can claim classes its language does not bring (current
/// behaviour, pinned here; whether activation should refuse that is open).
/// Conflicting claims appear on refused rows too.
#[tokio::test]
async fn mount_list_reports_entry_class_claims_on_in_force_and_refused_rows() {
    use super::mount_entry::SharedMount;
    let mirror = load_mount_test_language().await;
    let files = load_counting_language().await;
    let (mut p, _, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    // Explicit timestamps fix log order without waiting for the clock to tick.
    for (index, (purpose, language)) in [
        ("files", &files),
        ("refused-things", &mirror),
        ("refused-files", &files),
    ]
    .into_iter()
    .enumerate()
    {
        let entry = SharedMount::mount(
            purpose,
            language.clone(),
            None,
            vec!["mounttest://MountThing".into()],
        );
        let link = crate::agent::signatures::TestSigner::generate().sign_at(
            entry.to_link().unwrap(),
            format!("2026-01-01T00:00:0{index}.000Z").parse().unwrap(),
        );
        p.add_link_expression(link.into(), LinkStatus::Shared, None)
            .await
            .unwrap();
    }
    p.reconcile_mounts().await;
    let list = serde_json::to_value(p.mount_list().await.unwrap()).unwrap();
    let rows = list.as_array().unwrap();
    assert_eq!(rows.len(), 3, "{list}");
    for row in rows {
        assert_eq!(row["classes"], json!(["mounttest://MountThing"]));
        assert_eq!(
            row["phase"]["kind"],
            if row["purpose"] == "files" {
                "active"
            } else {
                "refused"
            }
        );
        assert!(row.get("mirrors").is_none(), "{row}");
    }
}

/// Without a mount for the purpose the write fails with a clear error.
#[tokio::test]
async fn a_purpose_with_no_mount_refuses_the_write() {
    let (p, ctx) = doc_perspective().await;
    let error = p
        .resolve_property_value("Doc", "file", &json!("hello"), &ctx)
        .await
        .unwrap_err()
        .to_string();
    assert!(error.contains("purpose files"), "{error}");
}

/// A mount from a template: the executor builds the language locally and
/// the entry carries the template, so a peer can build the same address.
#[tokio::test]
async fn a_template_mount_carries_its_template_in_the_entry() {
    let source = load_mount_test_language().await;
    create(&source, json!({"title": "a"})).await;
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let template = super::mount_entry::MountTemplate {
        source: source.clone(),
        data: json!({"uid": uuid::Uuid::new_v4().to_string()}),
    };
    let lang = p
        .mount_template_by(template.clone(), Some("things"), &ctx)
        .await
        .unwrap();
    let links = entry_links(&p).await;
    let entry = super::mount_entry::SharedMount::from_link(&links[0].data).unwrap();
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    assert_eq!(entry.language.as_deref(), Some(lang.as_str()));
    assert_eq!(entry.template, Some(template));
}

/// A peer builds the language from the entry's template; when the result
/// is not the address the entry names, the mount is refused (a retry does
/// not help until a new entry).
#[tokio::test]
async fn a_template_that_gives_another_address_is_refused() {
    use crate::languages::mount_types::MountState;
    for (source, classes) in [
        (
            load_mount_test_language().await,
            vec!["mounttest://MountThing".to_string()],
        ),
        (load_counting_language().await, vec![]),
    ] {
        let (mut p, _shapes, ctx) =
            crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
        let mut entry = super::mount_entry::SharedMount::mount(
            "things",
            "QmNotWhatTheTemplateGives",
            None,
            classes.clone(),
        );
        entry.template = Some(super::mount_entry::MountTemplate {
            source,
            data: json!({"uid": "x"}),
        });
        p.add_links(
            vec![entry.to_link().unwrap()],
            LinkStatus::Shared,
            None,
            &ctx,
        )
        .await
        .unwrap();

        p.reconcile_mounts().await;
        let list = p.mount_list().await.unwrap();
        assert_eq!(list.len(), 1);
        assert!(
            matches!(&list[0].phase, MountState::Refused { reason } if reason.contains("template")),
            "{list:?}"
        );
        assert_eq!(list[0].classes, classes);
        assert!(serde_json::to_value(&list[0])
            .unwrap()
            .get("mirrors")
            .is_none());
    }
}

#[tokio::test]
async fn m2d_mount_activation_between_delta_routing_and_queue_keeps_the_delta() {
    use super::mount_gates::{gates, MountPoint};
    use crate::languages::mount_types::{MountDelta, MountEntry};
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "before"})).await;
    let (p, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    crate::perspectives::register_perspective(p.uuid.clone(), p.clone());
    let snapshot = gates::arm(&lang, MountPoint::InitialSnapshotFetched);
    let mut mounting = p.clone();
    let l = lang.clone();
    let mount = tokio::spawn(async move { mounting.mount(&l).await });
    snapshot.arrived().await;
    let queue = gates::arm(&lang, MountPoint::DeltaQueue);
    let l = lang.clone();
    let push = tokio::spawn(async move {
        crate::perspectives::handle_mount_delta_from_language_impl(
            MountDelta {
                changed: vec![MountEntry {
                    r#class: "MountThing".into(),
                    address: "t1".into(),
                    data: json!({"title":"after"}),
                    author: None,
                    timestamp: None,
                }],
                ..Default::default()
            },
            l,
            AgentContext::main_agent(),
        )
        .await;
    });
    queue.arrived().await;
    snapshot.release();
    mount.await.unwrap().unwrap();
    queue.release();
    push.await.unwrap();
    let rows = things(&p).await;
    crate::perspectives::remove_perspective(&p.uuid).await;
    assert_eq!(
        rows[0]["title"], "after",
        "activation dropped the queued delta"
    );
}

#[tokio::test]
async fn m2d_cancelled_mount_sync_keeps_its_read_in_flight() {
    use super::mount_gates::{gates, MountPoint};
    use crate::languages::mount_init::MountError;
    let lang = load_mount_test_language().await;
    let (mut p, _) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let read = gates::arm(&lang, MountPoint::SnapshotReading);
    let mut syncing = p.clone();
    let l = lang.clone();
    let first = tokio::spawn(async move { syncing.sync_mount(&l).await });
    read.arrived().await;
    first.abort();
    assert!(first.await.unwrap_err().is_cancelled());
    let second = p.sync_mount(&lang).await;
    read.release();
    assert!(
        matches!(
            second
                .as_ref()
                .err()
                .and_then(|e| e.downcast_ref::<MountError>()),
            Some(MountError::ReadStillRunning { .. })
        ),
        "a cancelled waiter released admission: {second:?}"
    );
    tokio::time::timeout(std::time::Duration::from_secs(5), async {
        loop {
            match p.sync_mount(&lang).await {
                Ok(_) => break,
                Err(e)
                    if matches!(
                        e.downcast_ref::<MountError>(),
                        Some(MountError::ReadStillRunning { .. })
                    ) =>
                {
                    tokio::time::sleep(std::time::Duration::from_millis(10)).await
                }
                Err(e) => panic!("{e}"),
            }
        }
    })
    .await
    .expect("settled read must release admission");
}
