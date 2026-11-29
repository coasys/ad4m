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
