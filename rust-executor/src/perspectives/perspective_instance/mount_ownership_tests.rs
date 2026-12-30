//! What a mount owns, and what it leaves alone: links someone else wrote
//! under `<lang>://`, whatever their timestamp, the schema a newer sync
//! installed, another mount's shape nodes, and a mirror an older build
//! wrote.

use super::mount_gates::gates;
use super::mount_gates::MountPoint;
use super::mount_lifecycle_tests::{links_at, project};
use super::mounts_tests::{create, mounted};
use super::*;
use crate::agent::{did_for_context, sign_for_context, signing_key_id_for_context};
use crate::languages::mount_tests::load_mount_test_language;
use serde_json::json;

const EPOCH: &str = "1970-01-01T00:00:00.000Z";
/// The mount ledger's mark (`SparqlStore::replace_mount_links`).
const MOUNTED_BY: &str = "ad4m://ontology/mountedBy";

/// `link` signed by the main agent at the Unix epoch, the timestamp A9's
/// mount used as its marker.
fn main_agent_link_at_epoch(link: Link) -> LinkExpression {
    let context = AgentContext::main_agent();
    let data = link.normalize();
    let signature = hex::encode(
        sign_for_context(
            &crate::agent::signatures::hash_data_and_timestamp(
                &data,
                &chrono::DateTime::<chrono::Utc>::UNIX_EPOCH,
            ),
            &context,
        )
        .unwrap(),
    );
    LinkExpression::from(Expression {
        author: did_for_context(&context).unwrap(),
        timestamp: EPOCH.to_string(),
        data,
        proof: ExpressionProof {
            anchor: None,
            key: signing_key_id_for_context(&context).unwrap(),
            signature,
        },
    })
}

/// Whether the store holds a link with exactly this author and timestamp
/// on `source -[predicate]-> target`.
async fn holds(p: &PerspectiveInstance, expected: &LinkExpression) -> bool {
    links_at(
        p,
        &expected.data.source,
        expected.data.predicate.as_deref().unwrap(),
    )
    .await
    .iter()
    .any(|l| {
        l.author == expected.author
            && l.timestamp == expected.timestamp
            && l.data.target == expected.data.target
    })
}

// --- Only the mount's own links are the mount's ---------------------------

#[tokio::test]
async fn an_epoch_dated_link_of_a_foreign_author_survives_sync_and_unmount() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    let foreign = LinkExpression::from(Expression {
        author: "did:key:z6MkForeignAuthorOfAnAnnotation".to_string(),
        timestamp: EPOCH.to_string(),
        data: Link {
            source: format!("{lang}://t1"),
            predicate: Some("ex://note".to_string()),
            target: "literal:string:theirs".to_string(),
        },
        proof: ExpressionProof {
            anchor: None,
            key: "did:key:z6MkForeignAuthorOfAnAnnotation#key".to_string(),
            signature: "00".to_string(),
        },
    });
    p.add_link_expression(foreign.clone(), LinkStatus::Local, None)
        .await
        .unwrap();

    p.sync_mount(&lang).await.unwrap();
    assert!(holds(&p, &foreign).await, "sync removed it");
    p.unmount(&lang).await.unwrap();
    assert!(holds(&p, &foreign).await, "unmount removed it");
}

#[tokio::test]
async fn an_epoch_dated_link_of_the_main_agent_survives_sync_and_unmount() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, _ctx) = mounted(&lang).await;
    // The same triple the mount wrote for t1's title, through the ordinary
    // `perspective.addLinkExpression` path.
    let mine = main_agent_link_at_epoch(Link {
        source: format!("{lang}://t1"),
        predicate: Some("mounttest://title".to_string()),
        target: "literal:string:a".to_string(),
    });
    p.add_link_expression(mine.clone(), LinkStatus::Local, None)
        .await
        .unwrap();

    project(
        &lang,
        "outsideChange",
        json!({"address": "t1", "data": {"title": "b"}, "emit": false}),
    )
    .await;
    p.sync_mount(&lang).await.unwrap();
    assert!(holds(&p, &mine).await, "sync removed it");
    p.unmount(&lang).await.unwrap();
    assert!(holds(&p, &mine).await, "unmount removed it");
}

// --- No caller can set the mount mark ---------------------------------------

/// The link that would mark `link`'s reifier as written by the mount of
/// `lang`: `<link:…> -[mountedBy]-> "<lang>"`, as the ledger stores it.
fn forged_mark(link: &LinkExpression, lang: &str) -> Link {
    let reifier = crate::perspectives::sparql_store::SparqlStore::reifier_of(link);
    Link {
        source: reifier
            .trim_start_matches('<')
            .trim_end_matches('>')
            .to_string(),
        predicate: Some(MOUNTED_BY.to_string()),
        target: format!("literal:string:{lang}"),
    }
}

/// A user's Local note on `t1`, as stored.
async fn users_note(p: &mut PerspectiveInstance, lang: &str) -> LinkExpression {
    let mut note = LinkExpression::from(
        p.add_links(
            vec![Link {
                source: format!("{lang}://t1"),
                predicate: Some("ex://note".to_string()),
                target: "literal:string:mine".to_string(),
            }],
            LinkStatus::Local,
            None,
            &AgentContext::main_agent(),
        )
        .await
        .unwrap()
        .remove(0),
    );
    note.status = Some(LinkStatus::Local);
    note
}

#[tokio::test]
async fn a_link_stating_the_mount_mark_is_never_stored() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted(&lang).await;
    let note = users_note(&mut p, &lang).await;
    let forged = forged_mark(&note, &lang);

    // Each path either refuses the link or stores nothing: the store
    // refuses the mark (`refuse_link_metadata`), and `write_link_diff`
    // logs a store refusal instead of returning it.
    let stored = |p: &PerspectiveInstance| {
        let p = p.clone();
        let source = forged.source.clone();
        async move { !links_at(&p, &source, MOUNTED_BY).await.is_empty() }
    };

    // `perspective.addLink` / `addLinks`.
    let _ = p
        .add_links(vec![forged.clone()], LinkStatus::Local, None, &ctx)
        .await;
    assert!(!stored(&p).await, "add_links stored the mount mark");

    // `perspective.addLinkExpression`: a caller-signed expression.
    let mut expression =
        LinkExpression::from(crate::agent::create_signed_expression(forged.clone(), &ctx).unwrap());
    let _ = p
        .add_link_expression(expression.clone(), LinkStatus::Local, None)
        .await;
    assert!(
        !stored(&p).await,
        "add_link_expression stored the mount mark"
    );

    // A batch commit, an import and a link-language diff all write through
    // `apply_diff`, which refuses the whole diff.
    expression.status = Some(LinkStatus::Local);
    assert!(
        p.sparql_store
            .apply_diff(&[], &[expression], false)
            .is_err(),
        "apply_diff took the mount mark"
    );
    assert!(
        links_at(&p, &forged.source, MOUNTED_BY).await.is_empty(),
        "a mount mark link is in the store"
    );
}

#[tokio::test]
async fn a_caller_cannot_make_its_link_mount_written() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, ctx) = mounted(&lang).await;
    let note = users_note(&mut p, &lang).await;

    // Try to mark the note as the mount's through each write path; the
    // outcome of each try does not matter, only what the mount thinks.
    let forged = forged_mark(&note, &lang);
    let _ = p
        .add_links(vec![forged.clone()], LinkStatus::Local, None, &ctx)
        .await;
    let mut expression =
        LinkExpression::from(crate::agent::create_signed_expression(forged, &ctx).unwrap());
    let _ = p
        .add_link_expression(expression.clone(), LinkStatus::Local, None)
        .await;
    expression.status = Some(LinkStatus::Local);
    let _ = p.sparql_store.apply_diff(&[], &[expression], false);

    let decorated = DecoratedLinkExpression::from((note.clone(), LinkStatus::Local));
    assert!(
        !p.mount_written(&lang).unwrap().contains(&decorated),
        "the caller's note counts as written by the mount"
    );
    p.sync_mount(&lang).await.unwrap();
    assert!(holds(&p, &note).await, "sync removed the caller's note");
    p.unmount(&lang).await.unwrap();
    assert!(holds(&p, &note).await, "unmount removed the caller's note");
}

// --- A stale sync never rolls the schema back -------------------------------

/// Only the member who mounts writes shapes: a sync that reads a new
/// shapes version writes no shape link and keeps the entry's version.
#[tokio::test]
async fn a_sync_never_writes_shapes() {
    let lang = load_mount_test_language().await;
    let (mut p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let before = links_at(&p, "mounttest://MountThing", "ad4m://shape").await;

    project(&lang, "setVersion", json!({"version": "3"})).await;
    p.sync_mount(&lang).await.unwrap();

    let after = links_at(&p, "mounttest://MountThing", "ad4m://shape").await;
    assert_eq!(before.len(), after.len());
    let list = p.mount_list().await.unwrap();
    assert_eq!(list[0].shapes_version.as_deref(), Some("2"));
}

// --- Shape nodes and declared names are owned too ---------------------------

#[tokio::test]
async fn a_shape_node_of_another_mount_is_refused() {
    let lang = load_mount_test_language().await;
    let lang2 = load_mount_test_language().await;
    project(
        &lang,
        "setShapes",
        json!({"shapes": [{"name": "XFoo", "target": "a://XFoo"}]}),
    )
    .await;
    // Name, basename and IRI all differ; only the shape node is `lang`'s.
    project(
        &lang2,
        "setShapes",
        json!({"shapes": [{"name": "Foo", "target": "b://Foo", "nodeShapeUri": "a://XFooShape"}]}),
    )
    .await;
    let (mut p, _ctx) = mounted(&lang).await;

    let error = p.mount(&lang2).await.unwrap_err();
    assert!(error.to_string().contains("a://XFooShape"), "{error}");
}

#[tokio::test]
async fn one_shape_set_naming_a_class_twice_is_refused() {
    let lang = load_mount_test_language().await;
    project(
        &lang,
        "setShapes",
        json!({"shapes": [
            {"name": "Dup", "target": "mounttest://Dup"},
            {"name": "Dup", "target": "mounttest://Dup"}
        ]}),
    )
    .await;
    let (mut p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;

    let error = p.mount(&lang).await.unwrap_err();
    assert!(error.to_string().contains("Dup"), "{error}");
}

// --- The ownership check and the install are one SDNA change ----------------

/// A `register_shapes` that arrives after a mount's class ownership check
/// waits for the mount's install: it cannot land in between and have its
/// class replaced by a check that no longer holds.
#[tokio::test]
async fn register_shapes_waits_for_a_mount_between_check_and_install() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;

    let gate = gates::arm(&lang, MountPoint::OwnershipChecked);
    let mut mounting = p.clone();
    let l = lang.clone();
    let mount = tokio::spawn(async move { mounting.mount(&l).await });
    gate.arrived().await;

    let thing: crate::perspectives::shacl_parser::SHACLShape = serde_json::from_value(json!({
        "target_class": "app://Gadget",
        "properties": [{"path": "app://title", "name": "title", "datatype": "xsd:string", "max_count": 1}]
    }))
    .unwrap();
    // Signals when the spawned register_shapes is parked on the SDNA lock the
    // mount still holds, in place of a fixed sleep.
    let (tx, rx) = tokio::sync::oneshot::channel();
    *p.sdna_lock_hook.lock().unwrap() = Some(Box::new(move || {
        Box::pin(async move {
            let _ = tx.send(());
        })
    }));
    let mut registering = p.clone();
    let register =
        tokio::spawn(async move { registering.register_shapes(vec![thing], &ctx).await });
    tokio::time::timeout(Duration::from_secs(10), rx)
        .await
        .expect("register_shapes never waited on the mount's lock")
        .unwrap();
    let landed_between = register.is_finished();
    gate.release();

    let mounted = tokio::time::timeout(Duration::from_secs(10), mount)
        .await
        .expect("the mount deadlocked")
        .unwrap();
    let registered = tokio::time::timeout(Duration::from_secs(10), register)
        .await
        .expect("register_shapes deadlocked")
        .unwrap();
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    assert!(
        !landed_between,
        "register_shapes ran between the mount's ownership check and its install"
    );
    mounted.unwrap();
    registered.unwrap();
}

// --- A record names only this mount's classes -------------------------------

/// A record whose `class` is a class the app registered, not one the mount
/// installed, writes nothing: no flag or property links of the app's
/// class under the language's address.
#[tokio::test]
async fn a_record_of_a_class_the_mount_did_not_install_writes_nothing() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut p, ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    p.register_shape_json(
        &json!({
                "target_class": "app://AppNote",
                "properties": [
                    {"path": "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", "name": "type", "has_value": "app://AppNote", "min_count": 1, "max_count": 1},
                    {"path": "app://title", "name": "title", "max_count": 1}
                ]
            })
        .to_string(),
        &ctx,
    )
    .await
    .unwrap();

    let generation = p.active_mount_generation(&lang).await.unwrap();
    for class in ["AppNote", "app://AppNote"] {
        let delta = crate::languages::mount_types::MountDelta {
            address: Some("t9".to_string()),
            changed: vec![crate::languages::mount_types::MountEntry {
                r#class: class.to_string(),
                address: "t9".to_string(),
                data: json!({"title": "forged"}),
                author: None,
                timestamp: None,
            }],
            removed: vec![],
        };
        let result = p
            .apply_mount_delta(
                &lang,
                &delta,
                generation,
                super::mount_lifecycle::next_mount_seq(),
            )
            .await
            .unwrap();
        assert_eq!(
            result.skipped.len(),
            1,
            "a record of {class} was applied: {result:?}"
        );
        assert_eq!(result.added, 0);
    }
    let forged = p
        .get_links(&LinkQuery {
            source: Some(format!("{lang}://t9")),
            ..Default::default()
        })
        .await
        .unwrap();
    assert!(
        forged.is_empty(),
        "links of another class were written: {forged:?}"
    );
}

// --- A peer claim between the check and the write ---------------------------

/// A peer's claim of the same class that lands between the mount's
/// ownership check and its write — while the entry is being signed — is
/// caught by the write's expected-links check: the write commits only
/// where the log it replayed still stands, the same signed entry is
/// replayed against the changed log, where the claim refuses it, and the
/// claimant's shapes stay as it wrote them.
#[tokio::test]
async fn a_claim_landing_during_entry_signing_keeps_its_shapes() {
    use super::mount_entry::SharedMount;
    use crate::agent::signatures::TestSigner;
    use crate::perspectives::shacl_parser::{shape_links, SHACLShape};
    let lang = load_mount_test_language().await;
    let (p, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;

    // The claim and the shapes it wrote land together in one peer diff,
    // while the mount is parked after its ownership check. Dated older than
    // the entry the mount is about to sign, so it holds the class first.
    let claimant = TestSigner::generate();
    let at = chrono::Utc::now() - chrono::Duration::seconds(1);
    let sign = |link: Link| {
        let mut link = LinkExpression::from(claimant.sign_at(link, at));
        link.status = Some(LinkStatus::Shared);
        assert!(link.compute_proof_valid());
        link
    };
    let claim = sign(
        SharedMount::mount(
            "a",
            "lang://other",
            None,
            vec!["mounttest://MountThing".to_string()],
        )
        .to_link()
        .unwrap(),
    );
    let their_shape: SHACLShape = serde_json::from_value(json!({
        "target_class": "mounttest://MountThing",
        "properties": [{"path": "mounttest://claimed", "name": "claimed", "datatype": "xsd:string", "max_count": 1}]
    }))
    .unwrap();
    let mut theirs = vec![claim.clone()];
    theirs.extend(
        shape_links(their_shape, "MountThing")
            .unwrap()
            .into_iter()
            .map(sign),
    );

    let gate = gates::arm(&lang, MountPoint::OwnershipChecked);
    let mut mounting = p.clone();
    let l = lang.clone();
    let mount = tokio::spawn(async move { mounting.mount(&l).await });
    tokio::time::timeout(Duration::from_secs(10), gate.arrived())
        .await
        .expect("the mount did not reach the ownership check");
    p.persist_remote_diff(crate::types::PerspectiveDiff::from_additions(
        theirs.clone(),
    ))
    .unwrap();
    gate.release();

    let error = tokio::time::timeout(Duration::from_secs(10), mount)
        .await
        .expect("the mount deadlocked")
        .unwrap()
        .expect_err("a mount refused for a class already held returned Ok");
    assert!(error.to_string().contains("held by purpose a"), "{error}");
    for link in &theirs {
        assert!(
            holds(&p, link).await,
            "the claimant's link was removed: {link:?}"
        );
    }
    let entries = links_at(
        &p,
        mount_entry::MOUNT_ENTRY_SOURCE,
        mount_entry::MOUNT_ENTRY_PREDICATE,
    )
    .await;
    assert_eq!(
        entries.len(),
        1,
        "the refused mount wrote its entry: {entries:?}"
    );
    assert_eq!(entries[0].author, claimant.did);
}
