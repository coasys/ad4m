//! Shared mounts (design 2026-11-27, §2 and §4): the mount writes its shapes
//! through `register_shapes` as the caller.

use super::mounts_tests::{create, mounted, things};
use super::*;
use crate::languages::mount_tests::{interact, load_mount_test_language};
use crate::perspectives::shacl_parser::SUBJECT_CLASS;
use serde_json::json;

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
    let (mut p, _ctx) = mounted(&lang).await;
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
