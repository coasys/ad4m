//! The mirror's read surface and its bookkeeping (design §3.5, §6): mounted
//! records through model queries — text content, containers, scalar and
//! collection expansion — raw mount links beside them, and the ledger marks
//! and digests a resync keeps (`marked_at`, sweeps).
use super::mounts_tests::{create, lang_links, mounted, things, UNVERIFIED};
use super::*;
use crate::languages::mount_tests::{interact, load_mount_test_language};
use crate::perspectives::instances::mutate::mutate;
use serde_json::{json, Value};

/// Every call the language has served, in order: `{address, name, params}`.
async fn calls(lang: &str) -> Vec<Value> {
    interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap()
        .as_array()
        .unwrap()
        .clone()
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

    // The resync loop activates nothing either: check after one whole pass
    // ran, not after a delay that may cover none.
    super::mounts::set_mount_resync_interval_for_test(Duration::from_millis(200));
    let instance = p.clone();
    let passes_before = super::mounts::RESYNC_PASSES.load(Ordering::SeqCst);
    let loop_handle = tokio::spawn(async move { instance.mount_resync_loop().await });
    tokio::time::timeout(Duration::from_secs(5), async {
        while super::mounts::RESYNC_PASSES.load(Ordering::SeqCst) == passes_before {
            tokio::time::sleep(Duration::from_millis(50)).await;
        }
    })
    .await
    .expect("the resync loop never completed a pass");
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
