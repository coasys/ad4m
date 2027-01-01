//! The mount engine (design §1, §2): `mount(lang)` installs the language's
//! `mountShapes` and mirrors its `mountSnapshot` records as `Local` links —
//! model queries and subscriptions then see them like any other instances.
//! `mount-test` stands in for Acorn's language; its `project` address
//! serves `outsideChange`/`outsideRemove`/`setVersion` to drive syncs
//! without depending on signals.

use super::*;
use crate::languages::mount_tests::{interact, load_mount_test_language};
use crate::languages::mount_types::MountSyncReport;
use crate::perspectives::model_query::QueryClasses;
use crate::pubsub::get_global_pubsub;
use serde_json::{json, Value};
use tokio::sync::broadcast;

use crate::perspectives::instances::mutate::mutate;

pub(super) const UNVERIFIED: &str = r#"{"includeUnverified":true}"#;

/// A private perspective with `lang` mounted.
pub(super) async fn mounted(lang: &str) -> (PerspectiveInstance, AgentContext) {
    let (p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let mut p = p.viewed_as(Some(&crate::agent::did()));
    p.mount(lang).await.unwrap();
    (p, ctx)
}

/// A private perspective with `lang` mounted, registered in the global
/// map so `get_perspective` — and with it the pushed-delta routing —
/// finds it. Remove it with `crate::perspectives::remove_perspective`.
pub(super) async fn mounted_and_registered(lang: &str) -> (PerspectiveInstance, AgentContext) {
    let (p, ctx) = mounted(lang).await;
    crate::perspectives::register_perspective(p.uuid.clone(), p.clone());
    (p, ctx)
}

/// `model_query("MountThing")`'s instances parsed to JSON.
pub(super) async fn things(p: &PerspectiveInstance) -> Vec<Value> {
    // As the owner sees it: the mirror is in the owner's private store, unadmitted.
    let result = p
        .mirror_view()
        .unwrap_or_else(|_| p.admitting(Some(true)))
        .model_query("MountThing", UNVERIFIED)
        .await
        .expect("model_query");
    serde_json::from_str::<Value>(&result).unwrap()["instances"]
        .as_array()
        .unwrap()
        .clone()
}

/// Create a record straight in the language — the perspective learns of it
/// through `mount`/`sync_mount`, not through this call.
pub(super) async fn create(lang: &str, params: Value) {
    interact(&format!("{lang}://class/MountThing"), "create", params)
        .await
        .unwrap();
}

/// Every stored link whose source sits under `lang`.
pub(super) async fn lang_links(
    p: &PerspectiveInstance,
    lang: &str,
) -> Vec<DecoratedLinkExpression> {
    let prefix = format!("{lang}://");
    p.with_unadmitted()
        .get_links(&LinkQuery::default())
        .await
        .unwrap()
        .into_iter()
        .filter(|l| l.data.source.starts_with(&prefix))
        .collect()
}

#[tokio::test]
async fn mounted_records_are_instances() {
    let lang = load_mount_test_language().await;
    create(
        &lang,
        json!({"title": "a", "done": true, "tags": ["x", "y"]}),
    )
    .await;
    let (p, _ctx) = mounted(&lang).await;
    assert!(!lang_links(&p, &lang).await.is_empty());
    assert!(lang_links(&p.viewed_as(None), &lang).await.is_empty());
    assert!(lang_links(&p.viewed_as(Some("did:test:second")), &lang)
        .await
        .is_empty());

    let instances = things(&p).await;
    assert_eq!(instances.len(), 1, "{instances:?}");
    let thing = &instances[0];
    assert_eq!(thing["id"], json!(format!("{lang}://t1")));
    assert_eq!(thing["title"], "a");
    assert_eq!(thing["done"], true);
    assert_eq!(thing["tags"], json!(["x", "y"]));
}

/// A mounted class's instances are the records whose links satisfy its
/// flag and required properties, matched by the model query itself. A record
/// without the required value has its flag link and is no instance.
#[tokio::test]
async fn a_mounted_record_needs_its_flag_and_required_properties() {
    let lang = load_mount_test_language().await;
    interact(
        &format!("{lang}://project"),
        "setShapes",
        json!({"shapes": [{
            "name": "MountThing",
            "target": "mounttest://MountThing",
            "properties": [
                {"path": "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", "name": "type", "has_value": "mounttest://MountThing", "min_count": 1, "max_count": 1},
                {"path": "mounttest://title", "name": "title", "min_count": 1, "max_count": 1}
            ]
        }]}),
    )
    .await
    .unwrap();
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({})).await;
    let (p, _ctx) = mounted(&lang).await;

    let flagged: Vec<String> = lang_links(&p, &lang)
        .await
        .into_iter()
        .filter(|l| l.data.target == "mounttest://MountThing")
        .map(|l| l.data.source)
        .collect();
    assert_eq!(flagged.len(), 2, "{flagged:?}");
    let instances = things(&p).await;
    assert_eq!(instances.len(), 1, "{instances:?}");
    assert_eq!(instances[0]["id"], json!(format!("{lang}://t1")));
    assert_eq!(instances[0]["title"], "a");
}

#[tokio::test]
async fn mounted_links_are_local_and_never_committed() {
    let lang = load_mount_test_language().await;
    create(
        &lang,
        json!({"title": "a", "done": true, "tags": ["x", "y"]}),
    )
    .await;
    let (p, _ctx) = mounted(&lang).await;

    // Every link under the language's address space is a Local cache link.
    let links = lang_links(&p, &lang).await;
    assert!(!links.is_empty());
    for link in &links {
        assert_eq!(
            link.status,
            Some(LinkStatus::Local),
            "mounted link must be Local: {:?}",
            link.data
        );
    }

    // The mount entry is the shared part: no local mount link is written.
    let local_mount_links = p
        .get_links(&LinkQuery {
            source: Some("ad4m://self".to_string()),
            predicate: Some("ad4m://mount".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert!(local_mount_links.is_empty());

    // Only the shapes and the entry were queued for a commit, no record.
    let (diff, _ids) = crate::db_backend::db_backend()
        .get_pending_diffs(&p.uuid, None)
        .unwrap();
    let prefix = format!("{lang}://");
    assert!(
        diff.additions
            .iter()
            .chain(diff.removals.iter())
            .all(|l| !l.data.source.starts_with(&prefix)),
        "mirror writes queued pending diffs: {diff:?}"
    );
}

/// A mirror link is published through `pubsub_publish_diff` like any write, so
/// it reaches the flow bookkeeping seeder — which must not take it for a mint.
/// A language that reports `flow/flow_uri` with this executor's DID as the
/// record's author writes a link that counts for nothing: no signature, so the
/// row is never seeded. A `flow/flow_uri` link the agent itself signed — the
/// mint — seeds as ever.
#[tokio::test]
async fn a_mounted_flow_uri_link_seeds_no_flow_bookkeeping() {
    use crate::perspectives::flow_classes::FLOW_URI_PREDICATE;
    use crate::perspectives::flow_instance::replica_state::FlowReplicaState;

    let lang = load_mount_test_language().await;
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let did = crate::agent::did_for_context(&ctx).expect("main did");
    let mounted_instance = format!("{lang}://flow-instance");
    p.add_mount_links_by(
        &lang,
        vec![Link {
            source: mounted_instance.clone(),
            predicate: Some(FLOW_URI_PREDICATE.to_string()),
            target: "mounttest://AFlow".to_string(),
        }],
        Some(&did),
        None,
    )
    .await
    .unwrap();
    assert!(
        !FlowReplicaState::has_derived(&p.uuid, &did, &mounted_instance).expect("has_derived"),
        "an unsigned mirror link seeded this agent's flow bookkeeping"
    );

    // The control: the same predicate the agent itself signs — what a
    // client's `FlowInstance.start` writes through `perspective.mutate`.
    let minted = "ad4m://flow/instance/signed-mint";
    p.add_link(
        Link {
            source: minted.to_string(),
            predicate: Some(FLOW_URI_PREDICATE.to_string()),
            target: "mounttest://AFlow".to_string(),
        },
        LinkStatus::Shared,
        None,
        &ctx,
    )
    .await
    .unwrap();
    assert!(
        FlowReplicaState::has_derived(&p.uuid, &did, minted).expect("has_derived"),
        "a mint the agent signed did not seed its row"
    );
}

/// A mirror link's raw events go to the mount's owner — the agent whose
/// private store holds the link and the only one whose queries can widen to
/// see it. Not to a DID the language reported as the record's author (a local
/// agent who stores no copy of it), and not to the main-DID fallback
/// `local_owner` lands on for a language address.
#[tokio::test]
async fn mirror_link_events_go_to_the_mounts_owner() {
    let lang = load_mount_test_language().await;
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let alice = crate::test_utils::create_test_user("mirror-events-owner@mount.test");
    p.persisted.update(|h| h.add_owner(&alice)).await;
    let bob = crate::test_utils::create_test_user("mirror-events-peer@mount.test");

    let mut events = get_global_pubsub().await.subscribe_events();
    let mut written = Vec::new();
    for (i, author) in [lang.as_str(), bob.as_str()].into_iter().enumerate() {
        written.extend(
            p.add_mount_links_by(
                &lang,
                vec![Link {
                    source: format!("{lang}://thing-{i}"),
                    predicate: Some("mounttest://title".to_string()),
                    target: "literal:string:x".to_string(),
                }],
                Some(author),
                None,
            )
            .await
            .unwrap(),
        );
    }
    p.replace_mount_record(&lang, written, Vec::new(), None, None)
        .await
        .unwrap();

    let mut heard = Vec::new();
    while let Ok(event) = events.try_recv() {
        if event.perspective.as_deref() == Some(p.uuid.as_str())
            && matches!(event.topic, Topic::LinkAdded | Topic::LinkRemoved)
        {
            heard.push((event.topic, event.audience.clone()));
        }
    }
    assert_eq!(
        heard,
        vec![
            (Topic::LinkAdded, Audience::Dids(vec![alice.clone()])),
            (Topic::LinkAdded, Audience::Dids(vec![alice.clone()])),
            (Topic::LinkRemoved, Audience::Dids(vec![alice.clone()])),
            (Topic::LinkRemoved, Audience::Dids(vec![alice])),
        ],
        "each mirror link's event must reach only the mount's owner"
    );
}

/// A removal is re-checked against the ledger mark inside the removal's own
/// transaction: the `mount_written` set a sync computes `doomed` from is
/// stale the moment it is read, and a reifier whose mark meanwhile went —
/// the owner removed the mirror's copy and stored the identical link
/// himself — is not the mount's, whoever asks for it.
#[tokio::test]
async fn a_mount_removal_leaves_a_link_whose_mark_is_gone() {
    let lang = "mount-removal-mark".to_string();
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let source = format!("{lang}://kept");
    let written = p
        .add_mount_links_by(
            &lang,
            vec![Link {
                source: source.clone(),
                predicate: Some("mounttest://title".to_string()),
                target: "literal:string:kept".to_string(),
            }],
            Some("mounttest://user/a"),
            Some("2026-11-20T10:00:00.000Z"),
        )
        .await
        .unwrap();
    let link = written[0].clone();

    // The owner removes the mirror's copy — every reifier quad goes, the
    // mark included — and stores the identical link unmarked.
    let mut mirror = p.mirror_view().unwrap();
    mirror.remove_link(link.clone(), None).await.unwrap();
    mirror.sparql_store.add_link(&link).unwrap();

    let (_written, removed) = p
        .replace_mount_record(&lang, vec![link], Vec::new(), None, None)
        .await
        .unwrap();
    assert!(
        removed.is_empty(),
        "a link without the mount's mark was removed: {removed:?}"
    );
    let left = mirror
        .get_links(&LinkQuery {
            source: Some(source),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(left.len(), 1, "{left:?}");

    // The control: a still-marked link in the same store is removed.
    let written = p
        .add_mount_links_by(
            &lang,
            vec![Link {
                source: format!("{lang}://doomed"),
                predicate: Some("mounttest://title".to_string()),
                target: "literal:string:doomed".to_string(),
            }],
            Some("mounttest://user/a"),
            Some("2026-11-20T10:00:00.000Z"),
        )
        .await
        .unwrap();
    let (_written, removed) = p
        .replace_mount_record(&lang, written, Vec::new(), None, None)
        .await
        .unwrap();
    assert_eq!(removed.len(), 1);
}

#[tokio::test]
async fn a_shared_mount_link_mounts_nothing() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    // What a peer would share: a mount link that is not this agent's.
    p.add_links(
        vec![Link {
            source: "ad4m://self".to_string(),
            predicate: Some("ad4m://mount".to_string()),
            target: format!("{lang}://project"),
        }],
        LinkStatus::Shared,
        None,
        &ctx,
    )
    .await
    .unwrap();

    p.restore_mounts().await;
    let registered = crate::perspectives::perspectives_for_mount(&lang);
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    assert!(registered.is_empty(), "a shared mount link was activated");
    assert!(p.mounts().await.unwrap().is_empty());
    assert!(
        lang_links(&p, &lang).await.is_empty(),
        "records were mirrored"
    );
    assert!(p.sync_mount(&lang).await.is_err(), "a sync ran on it");
}

#[tokio::test]
async fn sync_applies_a_change_as_one_link() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;

    interact(
        &format!("{lang}://project"),
        "outsideChange",
        json!({"address": "t1", "data": {"title": "b"}, "emit": false}),
    )
    .await
    .unwrap();

    let report = p.sync_mount(&lang).await.unwrap();
    assert_eq!(
        report,
        MountSyncReport {
            added: 1,
            removed: 1,
            skipped: vec![],
        }
    );

    let instances = things(&p).await;
    assert_eq!(instances.len(), 1);
    assert_eq!(instances[0]["title"], "b");
}

#[tokio::test]
async fn sync_removes_a_vanished_record() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;

    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t1", "emit": false}),
    )
    .await
    .unwrap();

    p.sync_mount(&lang).await.unwrap();
    assert!(things(&p).await.is_empty());
    assert!(
        p.get_links(&LinkQuery {
            source: Some(format!("{lang}://t1")),
            ..Default::default()
        })
        .await
        .unwrap()
        .is_empty(),
        "a link under {lang}://t1 survived the sync"
    );
}

#[tokio::test]
async fn mount_mutate_create_is_visible_before_it_returns() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted(&lang).await;

    let created = mutate(
        &mut p,
        &ctx,
        vec![serde_json::from_value(json!({
            "op": "create", "class": "mounttest://MountThing", "values": {"title": "n"}
        }))
        .unwrap()],
        None,
    )
    .await
    .unwrap();
    let url = &created[0].id;

    let instances = things(&p).await;
    let thing = instances
        .iter()
        .find(|i| i["id"] == json!(url))
        .expect("the created record is not queryable yet");
    assert_eq!(thing["title"], "n");
}

#[tokio::test]
async fn unmount_leaves_nothing_under_the_language() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;

    p.unmount(&lang).await.unwrap();

    assert!(lang_links(&p, &lang).await.is_empty());
    // The mount link itself is gone.
    assert!(p
        .get_links(&LinkQuery {
            source: Some("ad4m://self".to_string()),
            predicate: Some("ad4m://mount".to_string()),
            ..Default::default()
        })
        .await
        .unwrap()
        .is_empty());
    assert!(p.mounts().await.unwrap().is_empty());
    assert!(crate::perspectives::perspectives_for_mount(&lang).is_empty());
}

/// `a://Thing` property `x.y` and `a://Thing.x` property `y` are the same
/// property node, `a://Thing.x.y`. Dropping the mounted class must keep
/// the links the registered class stores on that node.
#[tokio::test]
async fn unmount_keeps_a_registered_class_on_a_shared_property_node() {
    use crate::perspectives::shacl_parser::SHACLShape;
    let lang = load_mount_test_language().await;
    let (p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let mut p = p.viewed_as(Some(&crate::agent::did()));
    p.register_shapes(
        vec![serde_json::from_value::<SHACLShape>(json!({
            "target_class": "a://Thing.x",
            "properties": [{
                "path": "mounttest://nested",
                "name": "y",
                "max_count": 1,
                "writable": true
            }]
        }))
        .unwrap()],
        &ctx,
    )
    .await
    .unwrap();
    interact(
        &format!("{lang}://project"),
        "setShapes",
        json!({"shapes": [{
            "name": "Thing",
            "target": "a://Thing",
            "properties": [{
                "path": "mounttest://shared",
                "name": "x.y",
                "max_count": 1,
                "writable": true
            }]
        }]}),
    )
    .await
    .unwrap();
    p.mount(&lang).await.unwrap();

    p.unmount(&lang).await.unwrap();

    // The surviving class still resolves its property with path and
    // settings from the shared node.
    let shape = p.get_shape("a://Thing.x").expect("a://Thing.x dropped");
    let property = shape
        .properties
        .iter()
        .find(|p| p.name == "y")
        .expect("property y lost");
    assert_eq!(property.predicate, "mounttest://nested");
    let stored = p
        .shapes(Some(vec!["a://Thing.x".to_string()]))
        .unwrap()
        .into_iter()
        .next()
        .expect("a://Thing.x unregistered")
        .shape;
    let property = stored
        .properties
        .iter()
        .find(|p| p.name.as_deref() == Some("y"))
        .expect("property y lost");
    assert_eq!(property.path, "mounttest://nested");
    assert_eq!(property.max_count, Some(1));
    assert_eq!(property.writable, Some(true));
    // The mounted class is gone, and so is every link only it wrote.
    assert!(p.get_shape("a://Thing").is_err());
    let node_links = p
        .get_links(&LinkQuery {
            source: Some("a://Thing.x.y".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert!(
        !node_links
            .iter()
            .any(|l| l.data.target == "mounttest://shared"),
        "the dropped class's link stayed: {node_links:?}"
    );
}

/// The same shared node, the other way around: the registered class is
/// the outer one, the mounted class `a://Thing.x` is dropped.
#[tokio::test]
async fn unmount_keeps_the_outer_class_on_a_shared_property_node() {
    use crate::perspectives::shacl_parser::SHACLShape;
    let lang = load_mount_test_language().await;
    let (p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let mut p = p.viewed_as(Some(&crate::agent::did()));
    p.register_shapes(
        vec![serde_json::from_value::<SHACLShape>(json!({
            "target_class": "a://Thing",
            "properties": [{
                "path": "mounttest://shared",
                "name": "x.y",
                "max_count": 1,
                "writable": true
            }]
        }))
        .unwrap()],
        &ctx,
    )
    .await
    .unwrap();
    interact(
        &format!("{lang}://project"),
        "setShapes",
        json!({"shapes": [{
            "name": "Thing.x",
            "target": "a://Thing.x",
            "properties": [{
                "path": "mounttest://nested",
                "name": "y",
                "max_count": 1,
                "writable": true
            }]
        }]}),
    )
    .await
    .unwrap();
    p.mount(&lang).await.unwrap();

    p.unmount(&lang).await.unwrap();

    // `a://Thing` still works: its `x.y` keeps a path and the settings the
    // node holds. On a shared node the classes resolve the least path —
    // `a://Thing` read `mounttest://nested` for `x.y` ever since the mount
    // wrote it — so that is the link that stays; `mounttest://shared`, the
    // path no class's stored shape resolves to any more, is removed.
    let stored = p
        .shapes(Some(vec!["a://Thing".to_string()]))
        .unwrap()
        .into_iter()
        .next()
        .expect("a://Thing unregistered")
        .shape;
    let property = stored
        .properties
        .iter()
        .find(|p| p.name.as_deref() == Some("x.y"))
        .expect("property x.y lost");
    assert_eq!(property.path, "mounttest://nested");
    assert_eq!(property.max_count, Some(1));
    assert_eq!(property.writable, Some(true));
    assert!(p.get_shape("a://Thing").is_ok());
    assert!(p.get_shape("a://Thing.x").is_err());
    let node_links = p
        .get_links(&LinkQuery {
            source: Some("a://Thing.x.y".to_string()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert!(
        !node_links
            .iter()
            .any(|l| l.data.target == "mounttest://shared"),
        "a link no surviving class claims stayed: {node_links:?}"
    );
}

/// A remount drops the classes the old install held through
/// `install_mount_shapes`' `dropped` — the same shared-node rule holds on
/// that path.
#[tokio::test]
async fn remount_keeps_a_registered_class_on_a_shared_property_node() {
    use crate::perspectives::shacl_parser::SHACLShape;
    let lang = load_mount_test_language().await;
    let project = format!("{lang}://project");
    let (p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let mut p = p.viewed_as(Some(&crate::agent::did()));
    p.register_shapes(
        vec![serde_json::from_value::<SHACLShape>(json!({
            "target_class": "a://Thing",
            "properties": [{
                "path": "mounttest://shared",
                "name": "x.y",
                "max_count": 1,
                "writable": true
            }]
        }))
        .unwrap()],
        &ctx,
    )
    .await
    .unwrap();
    interact(
        &project,
        "setShapes",
        json!({"shapes": [{
            "name": "Thing.x",
            "target": "a://Thing.x",
            "properties": [{
                "path": "mounttest://nested",
                "name": "y",
                "max_count": 1,
                "writable": true
            }]
        }]}),
    )
    .await
    .unwrap();
    p.mount(&lang).await.unwrap();

    // A new mountShapes version replaces `a://Thing.x` with `a://Other`:
    // the install drops the old class on the shared node.
    interact(
        &project,
        "setShapes",
        json!({"shapes": [{"name": "Other", "target": "a://Other", "properties": []}]}),
    )
    .await
    .unwrap();
    interact(&project, "setVersion", json!({"version": "3"}))
        .await
        .unwrap();
    p.mount(&lang).await.unwrap();

    // `a://Thing` keeps its property on the shared node (the merge
    // resolution, `mounttest://nested`) and `a://Thing.x` is gone.
    let stored = p
        .shapes(Some(vec!["a://Thing".to_string()]))
        .unwrap()
        .into_iter()
        .next()
        .expect("a://Thing unregistered")
        .shape;
    let property = stored
        .properties
        .iter()
        .find(|p| p.name.as_deref() == Some("x.y"))
        .expect("property x.y lost");
    assert_eq!(property.path, "mounttest://nested");
    assert_eq!(property.max_count, Some(1));
    assert_eq!(property.writable, Some(true));
    assert!(p.get_shape("a://Thing").is_ok());
    assert!(p.get_shape("a://Other").is_ok());
    assert!(p.get_shape("a://Thing.x").is_err());
}

/// Control: nothing else uses the node — an unmount removes the dropped
/// class's links on it.
#[tokio::test]
async fn unmount_removes_a_property_node_nothing_else_uses() {
    let lang = load_mount_test_language().await;
    interact(
        &format!("{lang}://project"),
        "setShapes",
        json!({"shapes": [{
            "name": "Thing",
            "target": "a://Thing",
            "properties": [{
                "path": "mounttest://shared",
                "name": "x.y",
                "max_count": 1,
                "writable": true
            }]
        }]}),
    )
    .await
    .unwrap();
    let (mut p, _ctx) = mounted(&lang).await;

    p.unmount(&lang).await.unwrap();

    assert!(p.get_shape("a://Thing").is_err());
    assert!(
        p.get_links(&LinkQuery {
            source: Some("a://Thing.x.y".to_string()),
            ..Default::default()
        })
        .await
        .unwrap()
        .is_empty(),
        "links stayed on the property node"
    );
}

#[tokio::test]
async fn a_mount_survives_a_restart() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;

    // "Restart" only means something if the store is file-backed: tests
    // leave APP_DATA_PATH unset (in-memory stores), so point it at a temp
    // dir for this test and put it back afterwards.
    let dir = tempfile::tempdir().unwrap();
    let previous = crate::perspectives::get_app_data_path();
    crate::perspectives::set_app_data_path(dir.path().to_str().unwrap().to_string());

    let check = async {
        let (p, _ctx) = mounted(&lang).await;

        // "Restart": drop the instance, then build a new one on the same
        // uuid — the same RocksDB path. Tasks spawned by the mount's writes
        // hold clones of the instance, so hold a handle on the store and
        // wait for their clones to go before reopening (a second store on
        // the path while one is open is a RocksDB LOCK failure).
        let handle = (*p.persisted.load()).clone();
        let uuid = handle.uuid.clone();
        let store = p.sparql_store.clone();
        crate::perspectives::unregister_mount(&lang, &uuid);
        drop(p);
        for _ in 0..200 {
            if std::sync::Arc::strong_count(&store) == 1 {
                break;
            }
            tokio::time::sleep(Duration::from_millis(50)).await;
        }
        drop(store);

        let mut reopened = PerspectiveInstance::new(handle, None);
        reopened.restore_mounts().await;

        let instances = things(&reopened).await;
        assert_eq!(instances.len(), 1, "{instances:?}");
        assert_eq!(instances[0]["title"], "a");
        assert_eq!(
            crate::perspectives::perspectives_for_mount(&lang),
            vec![uuid.clone()]
        );
        crate::perspectives::unregister_mount(&lang, &uuid);
    }
    .await;
    *crate::perspectives::APP_DATA_PATH.write().unwrap() = previous;
    check
}

#[tokio::test]
async fn a_subscription_fires_on_sync() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;

    let subscription_id = uuid::Uuid::new_v4().to_string();
    let mut rx = get_global_pubsub().await.subscribe_events();
    let (id, _rev, initial) = p
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            QueryClasses::One("MountThing".to_string()),
            UNVERIFIED.to_string(),
            subscription_id,
            "c".to_string(),
            None,
            Some(true),
        )
        .await
        .expect("subscribe");
    let initial: Value = serde_json::from_str(&initial).unwrap();
    assert_eq!(initial["instances"][0]["title"], "a");

    interact(
        &format!("{lang}://project"),
        "outsideChange",
        json!({"address": "t1", "data": {"title": "b"}, "emit": false}),
    )
    .await
    .unwrap();

    // The sync itself must schedule the delivery: run the loop that drains
    // the change maps its record_write filled, and await the push.
    let looper = p.clone();
    let loop_handle = tokio::spawn(async move { looper.subscribed_queries_loop().await });
    p.sync_mount(&lang).await.unwrap();

    let update = tokio::time::timeout(Duration::from_secs(10), async {
        loop {
            let event = match rx.recv().await {
                Ok(event) => event,
                Err(broadcast::error::RecvError::Lagged(_)) => continue,
                Err(e) => panic!("pubsub receiver closed: {e}"),
            };
            if event.topic == Topic::PerspectiveQuerySubscription
                && event.payload["subscriptionId"] == id
            {
                return event.payload.to_string();
            }
        }
    })
    .await
    .expect("the subscription never pushed the sync's change");
    loop_handle.abort();
    assert!(
        update.contains("\"b\""),
        "update misses the new title: {update}"
    );
}

#[tokio::test]
async fn a_second_mount_of_the_same_classes_is_refused() {
    let lang = load_mount_test_language().await;
    let lang2 = load_mount_test_language().await;
    let (mut p, _ctx) = mounted(&lang).await;

    let error = p.mount(&lang2).await.unwrap_err();
    assert!(
        error.to_string().contains("MountThing"),
        "the refusal must name the colliding class: {error}"
    );
}

#[tokio::test]
async fn a_language_without_mount_exports_is_refused() {
    crate::test_utils::init_v8_platform();
    crate::test_utils::test_languages_directory();
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();

    let source = format!(
        "export const name = \"plain\"; export async function init() {{}}\n// instance {}\n",
        uuid::Uuid::new_v4()
    );
    let controller = LanguageController::global_instance();
    let address = crate::content_hash::content_hash(&source);
    let path = controller
        .save_language_bundle(&address, &source, None)
        .unwrap();
    let lang = controller.load_language(path, false).await.unwrap();

    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let error = p.mount(&lang).await.unwrap_err();
    assert!(error.to_string().contains("cannot be mounted"), "{error}");
    assert!(
        p.get_links(&LinkQuery {
            predicate: Some("ad4m://mount".to_string()),
            ..Default::default()
        })
        .await
        .unwrap()
        .is_empty(),
        "a refused mount wrote a mount link"
    );
}

#[tokio::test]
async fn a_version_change_reinstalls_shapes() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;

    interact(
        &format!("{lang}://project"),
        "setVersion",
        json!({"version": "3"}),
    )
    .await
    .unwrap();
    // A member adopts the new version by mounting again: a new entry in
    // the same purpose, with the new shapes (design §2.4).
    p.mount(&lang).await.unwrap();
    crate::perspectives::unregister_mount(&lang, &p.uuid);

    let list = p.mount_list().await.unwrap();
    assert_eq!(list.len(), 1, "{list:?}");
    assert_eq!(list[0].shapes_version.as_deref(), Some("3"));
}

/// Design R4: the first sync of a large language must not take minutes.
/// Ignored (runs on demand): it creates 2 000 records.
#[tokio::test]
#[ignore]
async fn two_thousand_records_first_sync() {
    let lang = load_mount_test_language().await;
    for i in 0..2000 {
        create(
            &lang,
            json!({"title": format!("record {i}"), "done": i % 2 == 0, "tags": ["a", "b"]}),
        )
        .await;
    }
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;

    let start = std::time::Instant::now();
    p.mount(&lang).await.unwrap();
    let first_sync = start.elapsed();
    println!("two_thousand_records_first_sync: mount+first sync took {first_sync:?}");

    assert_eq!(things(&p).await.len(), 2000);
}
