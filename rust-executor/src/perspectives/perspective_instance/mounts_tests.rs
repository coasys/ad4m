//! The mount engine (design §1, §2): `mount(lang)` installs the language's
//! `mountShapes` and mirrors its `mountSnapshot` records as `Local` links —
//! model queries and subscriptions then see them like any other instances.
//! `mount-test` stands in for Acorn's language; its `project` address
//! serves `outsideChange`/`outsideRemove`/`setVersion` to drive syncs
//! without depending on signals.

use super::subscription_triggers;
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

/// Poll `things` every 50 ms until `done` holds or `within` elapses;
/// returns the last result either way.
async fn eventually(
    p: &PerspectiveInstance,
    within: Duration,
    done: impl Fn(&[Value]) -> bool,
) -> Vec<Value> {
    let deadline = tokio::time::Instant::now() + within;
    loop {
        let instances = things(p).await;
        if done(&instances) || tokio::time::Instant::now() >= deadline {
            return instances;
        }
        tokio::time::sleep(Duration::from_millis(50)).await;
    }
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

/// Every call the language has served, in order: `{address, name, params}`.
async fn calls(lang: &str) -> Vec<Value> {
    interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap()
        .as_array()
        .unwrap()
        .clone()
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
    p.sync_mount(&lang).await.unwrap();

    // subscribed_queries_loop is not running; drive one pass over the
    // links the sync wrote (its -a +b title change).
    let mut writes = subscription_triggers::Writes::new();
    writes.record(
        &format!("{lang}://t1"),
        "mounttest://title",
        "literal:string:a",
    );
    writes.record(
        &format!("{lang}://t1"),
        "mounttest://title",
        "literal:string:b",
    );
    p.check_subscribed_queries(ChangedPredicates::Specific(writes))
        .await;

    let update = tokio::time::timeout(Duration::from_secs(5), async {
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

/// Design §1.5 path 2: a `mountDelta` the language pushes through
/// `emitSignal` lands in the mounting perspective — no `sync_mount` call.
/// Break check: dropping the `mountDelta` branch in `ad4m_signal_emitted`
/// turns this red.
#[tokio::test]
async fn a_pushed_delta_shows_without_sync() {
    let lang = load_mount_test_language().await;
    let (p, _ctx) = mounted_and_registered(&lang).await;

    interact(
        &format!("{lang}://project"),
        "outsideChange",
        json!({"address": "t1", "data": {"title": "pushed"}, "emit": true}),
    )
    .await
    .unwrap();

    let instances = eventually(&p, Duration::from_secs(3), |i| {
        i.len() == 1 && i[0]["title"] == "pushed"
    })
    .await;
    assert_eq!(instances.len(), 1, "{instances:?}");
    assert_eq!(instances[0]["title"], "pushed");

    crate::perspectives::remove_perspective(&p.uuid).await;
}

#[tokio::test]
async fn a_pushed_removal_shows_without_sync() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p, _ctx) = mounted_and_registered(&lang).await;
    assert_eq!(things(&p).await.len(), 1);

    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t1", "emit": true}),
    )
    .await
    .unwrap();

    let instances = eventually(&p, Duration::from_secs(3), |i| i.is_empty()).await;
    assert!(instances.is_empty(), "{instances:?}");

    crate::perspectives::remove_perspective(&p.uuid).await;
}

/// Design §1.5 path 3: a change the language did not signal is caught by
/// the resync loop on its next tick.
#[tokio::test]
async fn a_silent_change_shows_after_the_resync_interval() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p, _ctx) = mounted(&lang).await;
    super::mounts::set_mount_resync_interval_for_test(Duration::from_secs(1));
    let instance = p.clone();
    let loop_handle = tokio::spawn(async move { instance.mount_resync_loop().await });

    interact(
        &format!("{lang}://project"),
        "outsideChange",
        json!({"address": "t1", "data": {"title": "silent"}, "emit": false}),
    )
    .await
    .unwrap();

    let instances = eventually(&p, Duration::from_secs(3), |i| {
        i.len() == 1 && i[0]["title"] == "silent"
    })
    .await;
    assert_eq!(instances.len(), 1, "{instances:?}");
    assert_eq!(instances[0]["title"], "silent");

    p.teardown_background_tasks().await;
    loop_handle.await.unwrap();
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    super::mounts::set_mount_resync_interval_for_test(Duration::from_secs(15));
}

#[tokio::test]
async fn removing_the_perspective_stops_the_loop() {
    let lang = load_mount_test_language().await;
    let (p, _ctx) = mounted(&lang).await;
    super::mounts::set_mount_resync_interval_for_test(Duration::from_millis(200));
    let instance = p.clone();
    let loop_handle = tokio::spawn(async move { instance.mount_resync_loop().await });

    p.teardown_background_tasks().await;

    let stopped = tokio::time::timeout(Duration::from_secs(1), loop_handle).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    super::mounts::set_mount_resync_interval_for_test(Duration::from_secs(15));
    assert!(
        stopped.is_ok(),
        "the resync loop did not stop within 1 s of teardown"
    );
}

/// A `mountDelta` that does not parse is dropped with a warning: the
/// perspective keeps its records and the language keeps working.
#[tokio::test]
async fn an_invalid_delta_is_dropped_with_a_warning() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p, _ctx) = mounted_and_registered(&lang).await;

    interact(
        &format!("{lang}://project"),
        "emitRaw",
        json!({"mountDelta": {"changed": "nope"}}),
    )
    .await
    .unwrap();

    // Were a malformed payload routed, its apply would be async — give it
    // a moment to land before checking the store is unchanged.
    tokio::time::sleep(Duration::from_millis(300)).await;
    let instances = things(&p).await;
    assert_eq!(instances.len(), 1, "{instances:?}");
    assert_eq!(instances[0]["title"], "a");

    // The language is unharmed: a `create` still answers with its delta.
    let result = interact(
        &format!("{lang}://class/MountThing"),
        "create",
        json!({"title": "b"}),
    )
    .await
    .unwrap();
    assert_eq!(result["address"], "t2");

    crate::perspectives::remove_perspective(&p.uuid).await;
}

#[tokio::test]
async fn a_delta_reaches_every_perspective_that_mounts_the_language() {
    let lang = load_mount_test_language().await;
    let (p1, _c1) = mounted_and_registered(&lang).await;
    let (p2, _c2) = mounted_and_registered(&lang).await;

    interact(
        &format!("{lang}://project"),
        "outsideChange",
        json!({"address": "t1", "data": {"title": "for all"}, "emit": true}),
    )
    .await
    .unwrap();

    for p in [&p1, &p2] {
        let instances = eventually(p, Duration::from_secs(3), |i| {
            i.len() == 1 && i[0]["title"] == "for all"
        })
        .await;
        assert_eq!(instances.len(), 1, "{instances:?}");
        assert_eq!(instances[0]["title"], "for all");
    }

    crate::perspectives::remove_perspective(&p1.uuid).await;
    crate::perspectives::remove_perspective(&p2.uuid).await;
}

/// `model_query` instances of `class_name` parsed to JSON (the `things`
/// helper for one class).
async fn query_instances(p: &PerspectiveInstance, class_name: &str) -> Vec<Value> {
    let result = p
        .admitting(Some(true))
        .model_query(class_name, UNVERIFIED)
        .await
        .expect("model_query");
    serde_json::from_str::<Value>(&result).unwrap()["instances"]
        .as_array()
        .unwrap()
        .clone()
}

/// Design §3.5: a mounted record reads through the built-in abstract class
/// `ad4m://TextContent` — `MountThing.title` answers to `text` through the
/// shape's `TextContent` alias.
#[tokio::test]
async fn mounted_records_read_as_text_content() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "hello"})).await;
    let (p, _ctx) = mounted(&lang).await;

    let instances = query_instances(&p, "ad4m://TextContent").await;
    let row = instances
        .iter()
        .find(|i| i["id"] == json!(format!("{lang}://t1")))
        .unwrap_or_else(|| panic!("the mounted record is not a TextContent row: {instances:?}"));
    assert_eq!(row["text"], "hello", "{row}");
}

/// The break test of design §3.5: a write through `ad4m://TextContent`
/// reaches the language as one `update` call keyed by the *concrete*
/// property name (`title`, not `text`), and the call's delta lands in the
/// store without a `sync_mount`. Passing the abstract name `text` to the
/// call turns this red.
#[tokio::test]
async fn a_text_content_write_is_one_call_with_the_concrete_key() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "hello"})).await;
    let (p, ctx) = mounted(&lang).await;
    // The mirror is unverified: the write opts in to see it.
    let mut p = p.admitting(Some(true));

    mutate(&mut p, &ctx, vec![serde_json::from_value(json!({
        "op": "update", "class": "ad4m://TextContent", "id": format!("{lang}://t1"), "set": {"text": "bye"}
    })).unwrap()], None).await.unwrap();

    let calls = calls(&lang).await;
    let updates: Vec<&Value> = calls.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(updates.len(), 1, "one grouped update call: {calls:?}");
    assert_eq!(updates[0]["address"], "t1", "{calls:?}");
    assert_eq!(
        updates[0]["params"],
        json!({"title": "bye"}),
        "the call's params must key the concrete name `title`, not `text`: {calls:?}"
    );

    let instances = things(&p).await;
    assert_eq!(instances.len(), 1, "{instances:?}");
    assert_eq!(
        instances[0]["title"], "bye",
        "the call's delta was applied without a sync_mount"
    );
}

/// Two writes through `ad4m://TextContent` are two calls, applied in order.
#[tokio::test]
async fn two_writes_through_text_content_in_a_row() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "hello"})).await;
    let (p, ctx) = mounted(&lang).await;
    // The mirror is unverified: the write opts in to see it.
    let mut p = p.admitting(Some(true));

    for text in ["a", "b"] {
        mutate(&mut p, &ctx, vec![serde_json::from_value(json!({
            "op": "update", "class": "ad4m://TextContent", "id": format!("{lang}://t1"), "set": {"text": text}
        })).unwrap()], None).await.unwrap();
    }

    let calls = calls(&lang).await;
    let updates: Vec<&Value> = calls.iter().filter(|c| c["name"] == "update").collect();
    assert_eq!(updates.len(), 2, "{calls:?}");
    assert_eq!(updates[0]["params"], json!({"title": "a"}));
    assert_eq!(updates[1]["params"], json!({"title": "b"}));

    let instances = things(&p).await;
    assert_eq!(instances[0]["title"], "b", "{instances:?}");
}

/// `MountThing.children` is a `mounttest://child` relation aliased to
/// `Container.children`: a mounted record holding a child reads through
/// `ad4m://Container`.
#[tokio::test]
async fn mounted_records_read_as_containers() {
    let lang = load_mount_test_language().await;
    create(
        &lang,
        json!({"title": "parent", "children": [format!("{lang}://t2")]}),
    )
    .await;
    create(&lang, json!({"title": "kid"})).await;
    let (p, _ctx) = mounted(&lang).await;

    let instances = query_instances(&p, "ad4m://Container").await;
    let row = instances
        .iter()
        .find(|i| i["id"] == json!(format!("{lang}://t1")))
        .unwrap_or_else(|| panic!("the mounted record is not a Container row: {instances:?}"));
    assert_eq!(row["children"], json!([format!("{lang}://t2")]), "{row}");
}

/// `ad4m://TextContent` names what a record has, not what it is: creating
/// through it is refused by validation and no call is made.
#[tokio::test]
async fn creating_through_text_content_is_still_refused() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "hello"})).await;
    let (mut p, ctx) = mounted(&lang).await;

    let before = calls(&lang).await;
    let err = mutate(
        &mut p,
        &ctx,
        vec![serde_json::from_value(json!({
            "op": "create", "class": "ad4m://TextContent", "values": {"text": "new"}
        }))
        .unwrap()],
        None,
    )
    .await
    .err()
    .expect("abstract create must fail");
    assert_eq!(err.op_index, Some(0));
    assert!(
        matches!(
            err.error,
            crate::perspectives::instances::InstanceError::Validation { .. }
        ),
        "{err:?}"
    );
    assert_eq!(calls(&lang).await, before, "a refused create made a call");
}

/// A managed user can write a `Local` link into a perspective they own. A
/// mount link written that way is not marked in the mount ledger, so no
/// restore, resync tick or sync acts on it.
#[tokio::test]
async fn a_managed_users_raw_mount_link_mounts_nothing() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let email = format!("alice-{}@example.org", uuid::Uuid::new_v4().simple());
    let alice = AgentContext::managed(crate::test_utils::create_test_user(&email));
    p.add_link(
        Link {
            source: "ad4m://self".to_string(),
            predicate: Some("ad4m://mount".to_string()),
            target: format!("{lang}://project"),
        },
        LinkStatus::Local,
        None,
        &alice,
    )
    .await
    .unwrap();

    p.restore_mounts().await;
    let registered = crate::perspectives::perspectives_for_mount(&lang);
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    assert!(registered.is_empty(), "the raw mount link was activated");
    assert!(p.mounts().await.unwrap().is_empty());
    assert!(p.sync_mount(&lang).await.is_err(), "a sync ran on it");

    // The resync loop activates nothing either.
    super::mounts::set_mount_resync_interval_for_test(Duration::from_millis(200));
    let instance = p.clone();
    let loop_handle = tokio::spawn(async move { instance.mount_resync_loop().await });
    tokio::time::sleep(Duration::from_millis(900)).await;
    let registered = crate::perspectives::perspectives_for_mount(&lang);
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    p.teardown_background_tasks().await;
    loop_handle.await.unwrap();
    super::mounts::set_mount_resync_interval_for_test(Duration::from_secs(15));
    assert!(registered.is_empty(), "the resync loop activated it");
    assert!(
        lang_links(&p, &lang).await.is_empty(),
        "records were mirrored"
    );
}

/// `mount` next to a raw mount link still mounts, through its own marked
/// link.
#[tokio::test]
async fn mount_works_next_to_a_raw_mount_link() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.add_link(
        Link {
            source: "ad4m://self".to_string(),
            predicate: Some("ad4m://mount".to_string()),
            target: format!("{lang}://project"),
        },
        LinkStatus::Local,
        None,
        &ctx,
    )
    .await
    .unwrap();

    p.mount(&lang).await.unwrap();
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    assert_eq!(p.mounts().await.unwrap(), vec![lang.clone()]);
    assert_eq!(things(&p).await.len(), 1);
}

// --- A resync reads the ledger once per snapshot -----------------------------

/// The mount ledger is read a fixed number of times per sync, not once per
/// record: an unchanged snapshot of ten records costs the same reads as
/// one of a single record.
#[tokio::test]
async fn a_resync_reads_the_ledger_once_per_snapshot() {
    let lang = load_mount_test_language().await;
    for i in 0..10 {
        create(&lang, json!({"title": format!("t{i}")})).await;
    }
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);

    use std::sync::atomic::Ordering;
    let before = super::mount_links::LEDGER_READS.load(Ordering::SeqCst);
    let report = p.sync_mount(&lang).await.unwrap();
    let reads = super::mount_links::LEDGER_READS.load(Ordering::SeqCst) - before;
    assert_eq!((report.added, report.removed), (0, 0));
    assert!(
        reads <= 3,
        "an unchanged sync of ten records read the ledger {reads} times"
    );
}

// Two distinct classes allow both languages to be mounted in one perspective.
async fn deadline_mount_pair() -> (PerspectiveInstance, AgentContext, String, String) {
    let first = load_mount_test_language().await;
    let controller = crate::languages::LanguageController::global_instance();
    let source = format!(
        "{}\n// instance {}\n",
        crate::languages::mount_tests::MOUNT_TEST_SOURCE
            .replace("MountThing", "DeadlineOtherThing")
            .replace("mounttest://Thing", "deadlineother://DeadlineOtherThing")
            .replace("mounttest://", "deadlineother://"),
        uuid::Uuid::new_v4(),
    );
    let address = crate::content_hash::content_hash(&source);
    let path = controller
        .save_language_bundle(&address, &source, None)
        .unwrap();
    let second = controller.load_language(path, false).await.unwrap();
    let (mut p, ctx) = mounted(&first).await;
    p.mount(&second).await.unwrap();
    for (lang, class) in [(&first, "MountThing"), (&second, "DeadlineOtherThing")] {
        interact(
            &format!("{lang}://class/{class}"),
            "create",
            json!({"title": "new"}),
        )
        .await
        .unwrap();
    }
    // Use the actual traversal order, not hash/address ordering assumptions.
    let langs = p.mounts().await.unwrap();
    (p, ctx, langs[0].clone(), langs[1].clone())
}

/// Advance only while the read is stopped; the Deno fixture setup uses real time.
async fn expire_mount_read(gate: &super::mount_gates::gates::Gate) {
    tokio::time::timeout(Duration::from_secs(5), gate.arrived())
        .await
        .unwrap();
    tokio::time::pause();
    tokio::time::advance(Duration::from_secs(76)).await;
    tokio::task::yield_now().await;
    tokio::time::resume();
}

#[tokio::test]
async fn pending_sync_read_times_out_and_resync_reaches_next_language() {
    use super::mount_gates::{gates::arm, MountPoint};
    use crate::languages::mount_init::MountError;
    let (p, _ctx, stuck, healthy) = deadline_mount_pair().await;
    let gate = arm(&stuck, MountPoint::SnapshotReading);
    let mut syncing = p.clone();
    let lang = stuck.clone();
    let sync = tokio::spawn(async move { syncing.sync_mount(&lang).await });
    expire_mount_read(&gate).await;
    let result = tokio::time::timeout(Duration::from_secs(2), sync).await;
    assert!(result.is_ok(), "pending sync did not release its waiter");
    let error = result.unwrap().unwrap().unwrap_err();
    assert!(matches!(error.downcast_ref::<MountError>(),
        Some(MountError::ReadTimeout { language_address, after_ms: 75_000 })
        if language_address == &stuck));

    // Review finding 6: the timed-out read still holds the language, so the
    // real sequential resync loop starts no second read of it and reaches
    // the next language in the same pass.
    let next = arm(&healthy, MountPoint::SnapshotFetched);
    super::mounts::set_mount_resync_interval_for_test(Duration::from_millis(1));
    let instance = p.clone();
    let loop_handle = tokio::spawn(async move { instance.mount_resync_loop().await });
    tokio::time::timeout(Duration::from_secs(5), next.arrived())
        .await
        .expect("resync must reach the next language in the same pass");
    super::mounts::set_mount_resync_interval_for_test(Duration::from_secs(15));
    next.release();
    // Let the stuck read settle.
    gate.release();
    p.teardown_background_tasks().await;
    loop_handle.await.unwrap();
    assert!(lang_links(&p, &healthy)
        .await
        .iter()
        .any(|l| l.data.source == format!("{healthy}://t1")));
    for lang in [stuck, healthy] {
        crate::perspectives::unregister_mount(&lang, &p.uuid);
    }
}

#[tokio::test]
async fn restore_continues_past_pending_mount_read() {
    use super::mount_gates::{gates::arm, MountPoint};
    let (p, _ctx, stuck, healthy) = deadline_mount_pair().await;
    // A restarted node: both entries in force, nothing active here.
    for lang in [&stuck, &healthy] {
        p.clone().deactivate(lang).await.unwrap();
    }
    let gate = arm(&stuck, MountPoint::SnapshotReading);
    let mut restoring = p.clone();
    let restore = tokio::spawn(async move { restoring.restore_mounts().await });
    expire_mount_read(&gate).await;
    tokio::time::timeout(Duration::from_secs(5), restore)
        .await
        .expect("restore must continue past the pending language")
        .unwrap();
    assert!(lang_links(&p, &healthy)
        .await
        .iter()
        .any(|l| l.data.source == format!("{healthy}://t1")));
    for lang in [stuck, healthy] {
        crate::perspectives::unregister_mount(&lang, &p.uuid);
    }
}

/// A scalar array is stored as one JSON value. A collection still expands.
#[tokio::test]
async fn a_scalar_array_is_one_value_and_a_collection_still_expands() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": ["a", "b"], "tags": ["x", "y"]})).await;
    let (p, _ctx) = mounted(&lang).await;
    let instances = things(&p).await;
    assert_eq!(instances.len(), 1, "{instances:?}");
    assert_eq!(instances[0]["title"], json!(["a", "b"]));
    assert_eq!(instances[0]["tags"], json!(["x", "y"]));
}

/// Two classes that share a bare name: the bare name is skipped, the IRI is written.
#[tokio::test]
async fn an_ambiguous_bare_class_name_is_skipped() {
    let lang = load_mount_test_language().await;
    let project = format!("{lang}://project");
    interact(
        &project,
        "setShapes",
        json!({
            "shapes": [
                {"name": "Foo", "target": "a://Foo"},
                {"name": "Foo", "target": "b://Foo"}
            ]
        }),
    )
    .await
    .unwrap();
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    interact(
        &project,
        "setSnapshotFault",
        json!({
            "extra": [
                {"class": "Foo", "address": "bare", "data": {"title": "no"}},
                {"class": "a://Foo", "address": "iri", "data": {"title": "yes"}}
            ]
        }),
    )
    .await
    .unwrap();
    let report = p.sync_mount(&lang).await.unwrap();
    assert!(
        report
            .skipped
            .iter()
            .any(|s| { s.address == "bare" && s.reason.contains("more than one") }),
        "{:?}",
        report.skipped
    );
    let links = lang_links(&p, &lang).await;
    assert!(
        links
            .iter()
            .any(|l| l.data.source == format!("{lang}://iri")),
        "the IRI-named record was not written: {links:?}"
    );
    assert!(
        links
            .iter()
            .all(|l| l.data.source != format!("{lang}://bare")),
        "the ambiguous record was written: {links:?}"
    );
}

/// Wakes during the wait must not push the snapshot past its deadline.
#[tokio::test]
async fn a_wake_does_not_postpone_a_due_snapshot() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    super::mounts::set_mount_resync_interval_for_test(Duration::from_millis(400));
    let instance = p.clone();
    let loop_handle = tokio::spawn(async move { instance.mount_resync_loop().await });

    interact(
        &format!("{lang}://project"),
        "outsideChange",
        json!({"address": "t1", "data": {"title": "due"}, "emit": false}),
    )
    .await
    .unwrap();

    let waking = p.clone();
    let waker = tokio::spawn(async move {
        let start = tokio::time::Instant::now();
        while start.elapsed() < Duration::from_secs(2) {
            waking.wake_mount_reconcile();
            tokio::time::sleep(Duration::from_millis(30)).await;
        }
    });

    let instances = eventually(&p, Duration::from_secs(2), |rows| {
        rows.len() == 1 && rows[0]["title"] == "due"
    })
    .await;

    waker.abort();
    p.teardown_background_tasks().await;
    loop_handle.await.unwrap();
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    super::mounts::set_mount_resync_interval_for_test(Duration::from_secs(15));
    assert_eq!(instances.len(), 1, "{instances:?}");
    assert_eq!(instances[0]["title"], "due");
}

/// A sync that loses the race to a newer sync must not clear `shapesBehind`.
#[tokio::test]
async fn a_stale_sync_does_not_clear_shapes_behind() {
    use super::mount_gates::{gates::arm, MountPoint};
    let lang = load_mount_test_language().await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let gate = arm(&lang, MountPoint::SnapshotFetched);
    let mut older = p.clone();
    let older_lang = lang.clone();
    let older_sync = tokio::spawn(async move { older.sync_mount(&older_lang).await });
    gate.arrived().await;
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
    gate.release();
    older_sync.await.unwrap().unwrap();
    let listed = serde_json::to_value(p.mount_list().await.unwrap()).unwrap();
    assert_eq!(listed[0]["shapesBehind"], true, "{listed}");
    assert_eq!(listed[0]["shapesVersion"], "2");
}

/// A failed sweep keeps the address, so the next sync removes it.
#[tokio::test]
async fn a_failed_removal_does_not_forget_the_address() {
    use super::mount_gates::gates;
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({"title": "b"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t1", "emit": false}),
    )
    .await
    .unwrap();
    gates::fail_next_removal();
    let err = p.sync_mount(&lang).await.unwrap_err();
    assert!(err.to_string().contains("injected"), "{err}");
    assert_eq!(things(&p).await.len(), 2);
    p.sync_mount(&lang).await.unwrap();
    let left = things(&p).await;
    assert_eq!(left.len(), 1, "{left:?}");
    assert_eq!(left[0]["title"], "b");
}

/// A failed delta removal leaves the address for the next apply.
#[tokio::test]
async fn a_failed_delta_removal_does_not_forget_the_address() {
    use super::mount_gates::gates;
    use super::mount_lifecycle::next_mount_seq;
    use crate::languages::mount_types::MountDelta;
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({"title": "b"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let generation = p.active_mount_generation(&lang).await.unwrap();
    let seq = next_mount_seq();
    gates::fail_next_removal();
    let err = p
        .apply_mount_delta(
            &lang,
            &MountDelta {
                removed: vec!["t1".to_string()],
                ..Default::default()
            },
            generation,
            seq,
        )
        .await
        .unwrap_err();
    assert!(err.to_string().contains("injected"), "{err}");
    assert_eq!(things(&p).await.len(), 2);
    // The same sequence: a retry must still apply. A new sequence would hide
    // a first attempt that recorded itself before the removal failed.
    p.apply_mount_delta(
        &lang,
        &MountDelta {
            removed: vec!["t1".to_string()],
            ..Default::default()
        },
        generation,
        seq,
    )
    .await
    .unwrap();
    assert_eq!(things(&p).await.len(), 1);
}

/// Removing a marked link outside the mount drops the record's digest,
/// so the next sync writes the record again.
#[tokio::test]
async fn removing_a_marked_link_invalidates_the_record_digest() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let title = lang_links(&p, &lang)
        .await
        .into_iter()
        .find(|l| l.data.predicate.as_deref() == Some("mounttest://title"))
        .expect("title link");
    p.remove_link(LinkExpression::from(title), None)
        .await
        .unwrap();
    let report = p.sync_mount(&lang).await.unwrap();
    assert!(report.added >= 1, "{report:?}");
    assert!(lang_links(&p, &lang)
        .await
        .iter()
        .any(|l| { l.data.predicate.as_deref() == Some("mounttest://title") }));
}

/// A shared link already stored under the record's identity is left
/// unmarked (the mirror writes its copy to the owner's private store), and
/// unmount does not remove it.
#[tokio::test]
async fn an_existing_link_with_the_records_identity_stays_unmarked() {
    use crate::agent::signatures::TestSigner;
    use crate::perspectives::model_query::utils::literal_target;
    use chrono::{SecondsFormat, TimeZone};

    let lang = load_mount_test_language().await;
    let signer = TestSigner::generate();
    let when = chrono::Utc.with_ymd_and_hms(2026, 6, 1, 0, 0, 0).unwrap();
    let timestamp = when.to_rfc3339_opts(SecondsFormat::Millis, true);
    interact(
        &format!("{lang}://project"),
        "setProvenance",
        json!({"author": signer.did, "timestamp": timestamp}),
    )
    .await
    .unwrap();
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);

    let data = Link {
        source: format!("{lang}://t1"),
        predicate: Some("mounttest://title".into()),
        target: literal_target(&json!("kept")).unwrap(),
    }
    .normalize();
    let mut link = LinkExpression::from(signer.sign_at(data, when));
    link.status = Some(LinkStatus::Shared);
    p.sparql_store.add_link(&link).unwrap();

    create(&lang, json!({"title": "kept"})).await;
    p.sync_mount(&lang).await.unwrap();
    let title: Vec<_> = lang_links(&p, &lang)
        .await
        .into_iter()
        .filter(|l| {
            l.data.source == format!("{lang}://t1")
                && l.data.predicate.as_deref() == Some("mounttest://title")
                // The mirror's own copy is in the owner's private store, beside it.
                && l.status == Some(LinkStatus::Shared)
        })
        .collect();
    assert_eq!(title.len(), 1, "{title:?}");
    assert!(
        // Asked of the shared store: the mirror's copy in the private store is marked.
        !p.sparql_store
            .shared_only()
            .is_mount_link(&title[0])
            .unwrap(),
        "the existing link was marked"
    );

    p.unmount(&lang).await.unwrap();
    let left = p
        .get_links(&LinkQuery {
            source: Some(format!("{lang}://t1")),
            predicate: Some("mounttest://title".into()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(left.len(), 1, "unmount removed the unmarked link: {left:?}");
    assert_eq!(left[0].status, Some(LinkStatus::Shared));
}

/// Unmount of a language writes nothing once another entry owns the purpose.
#[tokio::test]
async fn unmount_writes_nothing_when_the_entry_no_longer_owns_the_purpose() {
    use super::mount_gates::{gates, MountPoint};
    let a = load_mount_test_language().await;
    let b = load_mount_test_language().await;
    interact(
        &format!("{b}://project"),
        "setShapes",
        json!({"shapes": [{"name": "Other", "target": "mounttest://Other"}]}),
    )
    .await
    .unwrap();
    let (mut p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.mount_purpose_by(&a, Some("tasks"), &ctx).await.unwrap();
    let gate = gates::arm("tasks", MountPoint::UnmountWriting);
    let mut unmounting = p.clone();
    let lang = a.clone();
    let caller = ctx.clone();
    let run = tokio::spawn(async move { unmounting.unmount_by(&lang, &caller).await });
    gate.arrived().await;
    p.mount_purpose_by(&b, Some("tasks"), &ctx).await.unwrap();
    gate.release();
    let err = run.await.unwrap().unwrap_err();
    assert!(err.to_string().contains("no longer owns"), "{err}");
    assert_eq!(p.purpose_of(&b).await.unwrap().as_deref(), Some("tasks"));
    assert!(p.get_shape("mounttest://Other").is_ok());
}

/// Adopting shapes writes nothing when the entry is gone before the install.
#[tokio::test]
async fn adopt_writes_nothing_when_the_entry_changes_during_the_read() {
    use super::mount_gates::{gates, MountPoint};
    let lang = load_mount_test_language().await;
    let (mut p, _ctx) = mounted(&lang).await;
    interact(
        &format!("{lang}://project"),
        "setVersion",
        json!({"version": "3"}),
    )
    .await
    .unwrap();
    let gate = gates::arm(&lang, MountPoint::BeforeShapeInstall);
    let mut adopting = p.clone();
    let adopting_lang = lang.clone();
    let run = tokio::spawn(async move { adopting.mount(&adopting_lang).await });
    gate.arrived().await;
    p.unmount(&lang).await.unwrap();
    gate.release();
    let err = run.await.unwrap().unwrap_err();
    assert!(err.to_string().contains("changed"), "{err}");
    assert!(p.purpose_of(&lang).await.unwrap().is_none());
}

/// A future-dated entry in force blocks a shape install before any write.
#[tokio::test]
async fn a_future_entry_refuses_shape_install() {
    use super::mount_entry::SharedMount;
    use crate::agent::signatures::TestSigner;
    let lang = load_mount_test_language().await;
    let (mut p, _, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let when = chrono::Utc::now() + chrono::Duration::seconds(90);
    let data = SharedMount::mount(
        "tasks",
        &lang,
        Some("9".to_string()),
        vec!["mounttest://MountThing".to_string()],
    )
    .to_link()
    .unwrap();
    let link = LinkExpression::from(TestSigner::generate().sign_at(data, when));
    p.add_link_expression(link, LinkStatus::Shared, None)
        .await
        .unwrap();
    let err = p.mount(&lang).await.unwrap_err();
    assert!(err.to_string().contains("future"), "{err}");
    assert!(p.get_shape("mounttest://MountThing").is_err());
    assert_eq!(p.purpose_of(&lang).await.unwrap().as_deref(), Some("tasks"));
}

/// A newer sync that fails its snapshot still records the shapes version it
/// read. An older sync, resumed afterwards, must not overwrite that.
#[tokio::test]
async fn an_older_sync_does_not_overwrite_a_newer_shapes_observation() {
    use super::mount_gates::{gates, MountPoint};
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({"title": "b"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let gate = gates::arm(&lang, MountPoint::SnapshotFetched);
    let mut older = p.clone();
    let older_lang = lang.clone();
    let older_sync = tokio::spawn(async move { older.sync_mount(&older_lang).await });
    gate.arrived().await;
    interact(
        &format!("{lang}://project"),
        "setVersion",
        json!({"version": "3"}),
    )
    .await
    .unwrap();
    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t1", "emit": false}),
    )
    .await
    .unwrap();
    gates::fail_next_removal();
    let err = p.sync_mount(&lang).await.unwrap_err();
    assert!(err.to_string().contains("injected"), "{err}");
    gate.release();
    older_sync.await.unwrap().unwrap();
    let listed = serde_json::to_value(p.mount_list().await.unwrap()).unwrap();
    // `shapesVersion` is the entry, which still names 2. `shapesBehind` stays
    // set only while the newer observation (3) is the one the slot kept.
    assert_eq!(listed[0]["shapesBehind"], true, "{listed}");
    assert_eq!(listed[0]["shapesVersion"], "2", "{listed}");
}

fn removal_input(link: &DecoratedLinkExpression) -> crate::types::LinkExpressionInput {
    crate::types::LinkExpressionInput {
        author: link.author.clone(),
        timestamp: link.timestamp.clone(),
        status: link.status.clone(),
        data: crate::types::LinkInput {
            source: link.data.source.clone(),
            predicate: link.data.predicate.clone(),
            target: link.data.target.clone(),
        },
        proof: crate::types::ExpressionProofInput {
            key: Some(link.proof.key.clone()),
            signature: Some(link.proof.signature.clone()),
            anchor: link.proof.anchor,
            ..Default::default()
        },
    }
}

async fn marked_title(p: &PerspectiveInstance, lang: &str) -> Option<DecoratedLinkExpression> {
    lang_links(p, lang).await.into_iter().find(|l| {
        l.data.predicate.as_deref() == Some("mounttest://title")
            && p.sparql_store.is_mount_link(l).unwrap_or(false)
    })
}

/// `perspective.removeLinks` goes through `link_mutations`, not `remove_links`.
#[tokio::test]
async fn a_bulk_removal_drops_the_record_digest() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let title = marked_title(&p, &lang).await.expect("marked title");
    p.link_mutations(
        crate::types::LinkMutations {
            additions: vec![],
            removals: vec![removal_input(&title)],
        },
        LinkStatus::Local,
        &ctx,
    )
    .await
    .unwrap();
    p.sync_mount(&lang).await.unwrap();
    assert!(
        marked_title(&p, &lang).await.is_some(),
        "the bulk removal left the digest, so the sync skipped the record"
    );
}

/// A removal that lands while a sync holds the apply lock is still consumed
/// before the next digest comparison.
#[tokio::test]
async fn a_removal_during_a_sync_drops_the_record_digest() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let title = marked_title(&p, &lang).await.expect("marked title");
    let slot = p.mount_lifecycles.existing(&lang).expect("slot");
    let guard = slot.lock_owned().await;
    p.remove_link(LinkExpression::from(title), None)
        .await
        .unwrap();
    drop(guard);
    p.sync_mount(&lang).await.unwrap();
    assert!(
        marked_title(&p, &lang).await.is_some(),
        "the removal was dropped because the apply lock was held"
    );
}

/// A batched removal counts when the batch commits, not when it is staged.
#[tokio::test]
async fn a_batch_commit_drops_the_record_digest() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let title = marked_title(&p, &lang).await.expect("marked title");
    let batch = p.create_batch().await;
    p.remove_link(LinkExpression::from(title), Some(batch.clone()))
        .await
        .unwrap();
    p.commit_batch(batch, &ctx).await.unwrap();
    p.sync_mount(&lang).await.unwrap();
    assert!(
        marked_title(&p, &lang).await.is_some(),
        "the committed batch left the digest, so the sync skipped the record"
    );
}

fn signed_title(
    lang: &str,
    address: &str,
    title: &str,
    signer: &crate::agent::signatures::TestSigner,
    when: chrono::DateTime<chrono::Utc>,
) -> LinkExpression {
    use crate::perspectives::model_query::utils::literal_target;
    let data = Link {
        source: format!("{lang}://{address}"),
        predicate: Some("mounttest://title".into()),
        target: literal_target(&json!(title)).unwrap(),
    }
    .normalize();
    let mut link = LinkExpression::from(signer.sign_at(data, when));
    link.status = Some(LinkStatus::Shared);
    link
}

/// A replacement that cannot finish clears the digest of the record it replaced.
#[tokio::test]
async fn an_incomplete_replacement_clears_the_old_digest() {
    use crate::agent::signatures::TestSigner;
    use chrono::{SecondsFormat, TimeZone};
    let lang = load_mount_test_language().await;
    let signer = TestSigner::generate();
    let when = chrono::Utc.with_ymd_and_hms(2026, 6, 1, 0, 0, 0).unwrap();
    let timestamp = when.to_rfc3339_opts(SecondsFormat::Millis, true);
    interact(
        &format!("{lang}://project"),
        "setProvenance",
        json!({"author": signer.did, "timestamp": timestamp}),
    )
    .await
    .unwrap();
    create(&lang, json!({"title": "old"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    p.sparql_store
        .add_link(&signed_title(&lang, "t1", "new", &signer, when))
        .unwrap();
    interact(&format!("{lang}://t1"), "update", json!({"title": "new"}))
        .await
        .unwrap();
    p.sync_mount(&lang).await.unwrap();
    interact(&format!("{lang}://t1"), "update", json!({"title": "old"}))
        .await
        .unwrap();
    p.sync_mount(&lang).await.unwrap();
    let title = marked_title(&p, &lang)
        .await
        .expect("the old title was not restored");
    assert!(title.data.target.contains("old"), "{title:?}");
}

/// A record that was only partly mirrored is removed when it leaves the snapshot.
#[tokio::test]
async fn a_partial_mirror_is_swept_when_the_record_leaves() {
    use crate::agent::signatures::TestSigner;
    use chrono::{SecondsFormat, TimeZone};
    let lang = load_mount_test_language().await;
    let signer = TestSigner::generate();
    let when = chrono::Utc.with_ymd_and_hms(2026, 6, 1, 0, 0, 0).unwrap();
    let timestamp = when.to_rfc3339_opts(SecondsFormat::Millis, true);
    interact(
        &format!("{lang}://project"),
        "setProvenance",
        json!({"author": signer.did, "timestamp": timestamp}),
    )
    .await
    .unwrap();
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({"title": "b"})).await;
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.sparql_store
        .add_link(&signed_title(&lang, "t1", "a", &signer, when))
        .unwrap();
    p.mount(&lang).await.unwrap();
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t1", "emit": false}),
    )
    .await
    .unwrap();
    p.sync_mount(&lang).await.unwrap();
    let marked: Vec<_> = lang_links(&p, &lang)
        .await
        .into_iter()
        .filter(|l| {
            l.data.source == format!("{lang}://t1")
                && p.sparql_store.is_mount_link(l).unwrap_or(false)
        })
        .collect();
    assert!(
        marked.is_empty(),
        "the partial record was not swept: {marked:?}"
    );
    assert_eq!(things(&p).await.len(), 1);
}

fn marked_at<'a>(
    p: &'a PerspectiveInstance,
    links: &'a [DecoratedLinkExpression],
    source: &str,
) -> Vec<&'a DecoratedLinkExpression> {
    links
        .iter()
        .filter(|l| l.data.source == source && p.sparql_store.is_mount_link(l).unwrap_or(false))
        .collect()
}

/// A snapshot entry with an empty address is not written as `lang://`.
#[tokio::test]
async fn an_empty_address_is_not_mirrored() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    interact(
        &format!("{lang}://project"),
        "setSnapshotFault",
        json!({
            "extra": [{
                "class": "MountThing",
                "address": "",
                "data": {"title": "ghost"}
            }]
        }),
    )
    .await
    .unwrap();
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let links = lang_links(&p, &lang).await;
    let ghost = marked_at(&p, &links, &format!("{lang}://"));
    assert!(ghost.is_empty(), "an empty address was mirrored: {ghost:?}");
    let report = p.sync_mount(&lang).await.unwrap();
    assert!(
        report.skipped.iter().any(|s| s.address.is_empty()),
        "the empty address was not reported: {:?}",
        report.skipped
    );
    assert_eq!(things(&p).await.len(), 1);
}

/// A marked `lang://` link already in the store is swept once one of its
/// links is removed, even while another record still has a digest.
#[tokio::test]
async fn an_empty_address_mark_is_swept_after_removal() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({"title": "b"})).await;
    let (mut p, ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let source = format!("{lang}://");
    let planted = p
        .add_mount_links(
            &lang,
            vec![
                Link {
                    source: source.clone(),
                    predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".into()),
                    target: "mounttest://MountThing".into(),
                },
                Link {
                    source: source.clone(),
                    predicate: Some("mounttest://done".into()),
                    target: "literal:boolean:true".into(),
                },
            ],
        )
        .await
        .unwrap();
    let done = planted
        .into_iter()
        .find(|l| l.data.predicate.as_deref() == Some("mounttest://done"))
        .expect("planted done link");
    let decorated = DecoratedLinkExpression::from((done, LinkStatus::Local));
    p.link_mutations(
        crate::types::LinkMutations {
            additions: vec![],
            removals: vec![removal_input(&decorated)],
        },
        LinkStatus::Local,
        &ctx,
    )
    .await
    .unwrap();
    // The snapshot still lists the empty address. A skip must not protect
    // the stored mark.
    interact(
        &format!("{lang}://project"),
        "setSnapshotFault",
        json!({
            "extra": [{
                "class": "MountThing",
                "address": "",
                "data": {"title": "ghost"}
            }]
        }),
    )
    .await
    .unwrap();
    let report = p.sync_mount(&lang).await.unwrap();
    assert!(
        report.skipped.iter().any(|s| s.address.is_empty()),
        "the empty address was not reported: {:?}",
        report.skipped
    );
    let links = lang_links(&p, &lang).await;
    let left = marked_at(&p, &links, &source);
    assert!(
        left.is_empty(),
        "the empty-address mark was not swept: {left:?}"
    );
    assert_eq!(things(&p).await.len(), 2);
}

/// Removing one marked link of a record, then deleting that record in the
/// language, still sweeps the links that remain while another record's
/// digest is current.
#[tokio::test]
async fn a_dropped_digest_is_swept_while_another_record_remains() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({"title": "b"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let title = lang_links(&p, &lang)
        .await
        .into_iter()
        .find(|l| {
            l.data.source == format!("{lang}://t1")
                && l.data.predicate.as_deref() == Some("mounttest://title")
                && p.sparql_store.is_mount_link(l).unwrap_or(false)
        })
        .expect("marked title");
    p.remove_link(LinkExpression::from(title), None)
        .await
        .unwrap();
    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t1", "emit": false}),
    )
    .await
    .unwrap();
    p.sync_mount(&lang).await.unwrap();
    let links = lang_links(&p, &lang).await;
    let left = marked_at(&p, &links, &format!("{lang}://t1"));
    assert!(
        left.is_empty(),
        "the dropped record was not swept: {left:?}"
    );
    assert_eq!(things(&p).await.len(), 1);
}

/// A slot that has not swept this generation still reads the ledger after a
/// snapshot stores a digest. A sweep whose removal fails is retried.
#[tokio::test]
async fn a_failed_ledger_sweep_is_retried() {
    use super::mount_gates::gates;
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({"title": "b"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    {
        let slot = p.mount_lifecycles.existing(&lang).expect("slot");
        let mut guard = slot.lock_owned().await;
        guard.digests.clear();
        guard.partial.clear();
        guard.ledger_swept = false;
    }
    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t1", "emit": false}),
    )
    .await
    .unwrap();
    gates::fail_next_removal();
    let err = p.sync_mount(&lang).await.unwrap_err();
    assert!(err.to_string().contains("injected"), "{err}");
    p.sync_mount(&lang).await.unwrap();
    let links = lang_links(&p, &lang).await;
    let left = marked_at(&p, &links, &format!("{lang}://t1"));
    assert!(
        left.is_empty(),
        "the retried sweep left the record: {left:?}"
    );
    assert_eq!(things(&p).await.len(), 1);
}

/// A restart's first ledger sweep keeps a skipped record. A later snapshot
/// that no longer lists it removes that mirror.
#[tokio::test]
async fn a_skipped_record_is_swept_once_it_leaves() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    create(&lang, json!({"title": "b"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    {
        let slot = p.mount_lifecycles.existing(&lang).expect("slot");
        let mut guard = slot.lock_owned().await;
        guard.digests.clear();
        guard.partial.clear();
        guard.ledger_swept = false;
    }
    interact(
        &format!("{lang}://project"),
        "outsideRemove",
        json!({"address": "t1", "emit": false}),
    )
    .await
    .unwrap();
    interact(
        &format!("{lang}://project"),
        "setSnapshotFault",
        json!({
            "extra": [{
                "class": "NotAClass",
                "address": "t1",
                "data": {"title": "a"}
            }]
        }),
    )
    .await
    .unwrap();
    let report = p.sync_mount(&lang).await.unwrap();
    assert!(
        report.skipped.iter().any(|s| s.address == "t1"),
        "the skipped record was not reported: {:?}",
        report.skipped
    );
    let during = lang_links(&p, &lang).await;
    assert!(
        !marked_at(&p, &during, &format!("{lang}://t1")).is_empty(),
        "the first sweep removed the skipped record"
    );
    interact(&format!("{lang}://project"), "setSnapshotFault", json!({}))
        .await
        .unwrap();
    p.sync_mount(&lang).await.unwrap();
    let links = lang_links(&p, &lang).await;
    let left = marked_at(&p, &links, &format!("{lang}://t1"));
    assert!(
        left.is_empty(),
        "the skipped record stayed after the snapshot omitted it: {left:?}"
    );
    assert_eq!(things(&p).await.len(), 1);
}
