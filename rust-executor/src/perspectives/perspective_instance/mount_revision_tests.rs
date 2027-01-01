//! Reconcile must apply the current entry, even when a language read yields.
use super::*;
use crate::perspectives::perspective_instance::mount_gates::{gates, MountPoint};

#[tokio::test]
async fn remote_unmount_during_activation_snapshot_never_ends_active() {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (mut origin, _) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &origin.uuid);
    let before = shared_links(&origin).await;
    let peer = peer_with(before.clone()).await;
    let gate = gates::arm(&lang, MountPoint::SnapshotReading);
    let mut reconciling = peer.clone();
    let run = tokio::spawn(async move { reconciling.reconcile_mounts().await });
    gate.arrived().await;
    origin.unmount(&lang).await.unwrap();
    let after = shared_links(&origin).await;
    peer.persist_remote_diff(crate::types::PerspectiveDiff {
        additions: after
            .iter()
            .filter(|l| !before.contains(l))
            .cloned()
            .collect(),
        // Keep the shapes to prove intent, rather than a missing shape, stops activation.
        removals: vec![],
    })
    .unwrap();
    gate.release();
    run.await.unwrap();
    assert!(peer.active_mount_generation(&lang).await.is_none());
    assert!(lang_links(&peer, &lang).await.is_empty());
    assert!(!crate::perspectives::perspectives_for_mount(&lang).contains(&peer.uuid));
}

#[tokio::test]
async fn local_unmount_before_later_activation_in_same_pass_wins() {
    let mut langs = vec![
        load_mount_test_language().await,
        load_mount_test_language().await,
    ];
    langs.sort();
    let (a, b) = (&langs[0], &langs[1]);
    interact(
        &format!("{b}://project"),
        "setShapes",
        json!({"shapes": [{"name": "Other", "target": "mounttest://Other"}]}),
    )
    .await
    .unwrap();
    let (mut origin, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    origin.mount_purpose_by(a, Some("a"), &ctx).await.unwrap();
    origin.mount_purpose_by(b, Some("b"), &ctx).await.unwrap();
    for lang in &langs {
        crate::perspectives::unregister_mount(lang, &origin.uuid);
    }
    let mut peer = peer_with(shared_links(&origin).await).await;
    let gate = gates::arm(a, MountPoint::SnapshotReading);
    let mut reconciling = peer.clone();
    let run = tokio::spawn(async move { reconciling.reconcile_mounts().await });
    gate.arrived().await;
    peer.unmount_purpose_by("b", &ctx).await.unwrap();
    // Restore the shape without restoring intent: a missing shape must not mask this race.
    let shapes: Vec<_> = shared_links(&origin)
        .await
        .into_iter()
        .filter(|l| {
            l.data.predicate.as_deref() != Some(super::super::mount_entry::MOUNT_ENTRY_PREDICATE)
        })
        .collect();
    peer.persist_remote_diff(crate::types::PerspectiveDiff::from_additions(shapes))
        .unwrap();
    gate.release();
    run.await.unwrap();
    crate::perspectives::unregister_mount(a, &peer.uuid);
    assert!(peer.active_mount_generation(b).await.is_none());
    assert!(!crate::perspectives::perspectives_for_mount(b).contains(&peer.uuid));
}

#[tokio::test]
async fn obsolete_mount_is_deactivated_before_replacement_snapshot() {
    let old = load_mount_test_language().await;
    let new = load_mount_test_language().await;
    create(&old, json!({"title": "old"})).await;
    let (mut origin, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    origin
        .mount_purpose_by(&old, Some("tasks"), &ctx)
        .await
        .unwrap();
    let mut peer = peer_with(shared_links(&origin).await).await;
    peer.reconcile_mounts().await;
    origin
        .mount_purpose_by(&new, Some("tasks"), &ctx)
        .await
        .unwrap();
    peer.persist_remote_diff(crate::types::PerspectiveDiff::from_additions(
        shared_links(&origin).await,
    ))
    .unwrap();
    let gate = gates::arm(&new, MountPoint::SnapshotReading);
    let mut reconciling = peer.clone();
    let run = tokio::spawn(async move { reconciling.reconcile_mounts().await });
    gate.arrived().await;
    let active = peer.active_mount_generation(&old).await.is_some();
    let links = lang_links(&peer, &old).await;
    gate.release();
    run.await.unwrap();
    for lang in [&old, &new] {
        for p in [&origin, &peer] {
            crate::perspectives::unregister_mount(lang, &p.uuid);
        }
    }
    assert!(
        !active,
        "obsolete mount stayed active while replacement read waited"
    );
    assert!(links.is_empty());
}

#[tokio::test]
async fn remote_unmount_during_local_first_mirror_write_wins() {
    use super::super::mount_entry::SharedMount;
    use crate::agent::signatures::TestSigner;
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "a"})).await;
    let (p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let gate = gates::arm(&lang, MountPoint::EntryRead);
    let mut mounting = p.clone();
    let l = lang.clone();
    let run = tokio::spawn(async move { mounting.mount_purpose_by(&l, Some("tasks"), &ctx).await });
    gate.arrived().await;
    let empty = SharedMount::empty("tasks").to_link().unwrap();
    let mut link = LinkExpression::from(
        TestSigner::generate().sign_at(empty, chrono::Utc::now() + chrono::Duration::seconds(1)),
    );
    link.status = Some(LinkStatus::Shared);
    p.persist_remote_diff(crate::types::PerspectiveDiff::from_additions(vec![link]))
        .unwrap();
    gate.release();
    let error = run.await.unwrap().unwrap_err().to_string();
    assert!(
        error.contains("mount entry changed during activation"),
        "{error}"
    );
    assert!(p.active_mount_generation(&lang).await.is_none());
    assert!(lang_links(&p, &lang).await.is_empty());
    assert!(!crate::perspectives::perspectives_for_mount(&lang).contains(&p.uuid));
}

/// Final review P2-1: an unmount dated before the entry in force would
/// lose the log rule, yet remove the purpose's shapes. It is refused
/// before it writes anything when the entry in force is dated in the
/// future.
#[tokio::test]
async fn unmount_refuses_while_the_entry_in_force_is_dated_in_the_future() {
    let lang = load_mount_test_language().await;
    let (mut p, ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let purpose = p.purpose_of(&lang).await.unwrap().unwrap();
    let classes = p.purposes_in_force().await.unwrap()[&purpose]
        .classes()
        .to_vec();
    let ahead = chrono::Utc::now() + chrono::Duration::minutes(3);
    p.hold_purpose_at(&purpose, &lang, classes.clone(), ahead)
        .await;
    let before = p.get_links(&LinkQuery::default()).await.unwrap().len();

    let error = p
        .unmount_purpose_by(&purpose, &ctx)
        .await
        .unwrap_err()
        .to_string();
    assert!(error.contains("dated in the future"), "{error}");
    assert_eq!(p.purpose_of(&lang).await.unwrap(), Some(purpose));
    assert_eq!(
        p.get_links(&LinkQuery::default()).await.unwrap().len(),
        before,
        "the refused unmount wrote or removed links"
    );
    assert!(p.get_shape(&classes[0]).is_ok(), "the shapes were removed");
}

/// A release of a class dated after the mount's entry frees the class in
/// the final state the ownership check reads — skew inside `future_slack`
/// admits such a release — while the log rule still refuses the new entry
/// where it lands: at its position, the class is held. The refused mount
/// writes nothing: orphaned shapes are held by no purpose, so they block
/// the class for every later mount, and they sync to peers.
#[tokio::test]
async fn a_mount_refused_by_a_later_release_writes_nothing() {
    use super::super::mount_entry::SharedMount;
    use crate::agent::signatures::TestSigner;
    let lang = load_mount_test_language().await;
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    // Purpose "a" claims the class the mount wants; the release of it is
    // dated after the entry the mount is about to sign.
    p.hold_purpose_at(
        "a",
        "lang://other",
        vec!["mounttest://MountThing".to_string()],
        chrono::Utc::now() - chrono::Duration::seconds(1),
    )
    .await;
    let release = SharedMount::empty("a").to_link().unwrap();
    let mut release = LinkExpression::from(
        TestSigner::generate().sign_at(release, chrono::Utc::now() + chrono::Duration::minutes(2)),
    );
    release.status = Some(LinkStatus::Shared);
    assert!(release.compute_proof_valid());
    p.persist_remote_diff(crate::types::PerspectiveDiff::from_additions(vec![release]))
        .unwrap();
    let before = p.get_links(&LinkQuery::default()).await.unwrap().len();

    p.mount_purpose_by(&lang, Some("b"), &ctx)
        .await
        .unwrap_err();
    assert_eq!(
        p.get_links(&LinkQuery::default()).await.unwrap().len(),
        before,
        "the refused mount wrote links"
    );
    assert!(
        p.get_shape("mounttest://MountThing").is_err(),
        "the refused mount left its class shapes behind"
    );
    // The orphan blocks the class: the next mount of it meets
    // "it exists and is not from a mount".
    let error = p
        .mount_purpose_by(&lang, Some("c"), &ctx)
        .await
        .unwrap_err()
        .to_string();
    assert!(
        !error.contains("it exists and is not from a mount"),
        "orphaned shapes block the class: {error}"
    );
}

/// A mount replacing a purpose's entry in the entry's own millisecond can
/// lose the hash tie with the shapes already written: like an unmount, it
/// waits the millisecond out first, then rechecks. The frozen mount clock
/// puts the entry in force in the decision's millisecond every run; the
/// gate proves the wait ran.
#[tokio::test]
async fn a_replacing_mount_waits_out_the_entry_in_forces_millisecond() {
    let old = load_mount_test_language().await;
    let new = load_mount_test_language().await;
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.mount_purpose_by(&old, Some("tasks"), &ctx).await.unwrap();
    let in_force = p.purposes_in_force().await.unwrap();
    let entry = in_force["tasks"].entry.clone().unwrap();
    let classes = in_force["tasks"].classes().to_vec();
    // Leave the old entry's millisecond, then freeze the mount clock in
    // the millisecond the replacement's entry is backdated into.
    while chrono::Utc::now() < entry.timestamp + chrono::Duration::milliseconds(1) {
        std::hint::spin_loop();
    }
    let this_ms =
        chrono::DateTime::from_timestamp_millis(chrono::Utc::now().timestamp_millis()).unwrap();
    let _frozen = gates::freeze_mount_clock(this_ms);
    p.hold_purpose_at("tasks", &old, classes, this_ms).await;
    let gate = gates::arm(&new, MountPoint::SameMsWait);
    let mut mounting = p.clone();
    let (n, c) = (new.clone(), ctx.clone());
    let run = tokio::spawn(async move { mounting.mount_purpose_by(&n, Some("tasks"), &c).await });
    tokio::time::timeout(std::time::Duration::from_secs(5), gate.arrived())
        .await
        .expect("the mount did not enter the same-millisecond wait");
    gate.release();
    run.await.unwrap().unwrap();
    assert_eq!(p.purpose_of(&new).await.unwrap(), Some("tasks".to_string()));
    assert_eq!(p.purpose_of(&old).await.unwrap(), None);
    for lang in [&old, &new] {
        crate::perspectives::unregister_mount(lang, &p.uuid);
    }
}

/// An unmount right after a mount signed in the same millisecond must not
/// tie with it (a tie goes to the greater hash): it waits the millisecond
/// out first. The frozen mount clock puts the entry in force in the
/// decision's millisecond every run; the gate proves the wait ran.
#[tokio::test]
async fn unmount_in_the_millisecond_of_the_entry_in_force_wins() {
    let lang = load_mount_test_language().await;
    let (p, ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let purpose = p.purpose_of(&lang).await.unwrap().unwrap();
    let classes = p.purposes_in_force().await.unwrap()[&purpose]
        .classes()
        .to_vec();
    let now = chrono::Utc::now();
    let this_ms = chrono::DateTime::from_timestamp_millis(now.timestamp_millis()).unwrap();
    let _frozen = gates::freeze_mount_clock(this_ms);
    p.hold_purpose_at(&purpose, &lang, classes, this_ms).await;
    let gate = gates::arm(&purpose, MountPoint::SameMsWait);
    let mut unmounting = p.clone();
    let (pu, c) = (purpose.clone(), ctx.clone());
    let run = tokio::spawn(async move { unmounting.unmount_purpose_by(&pu, &c).await });
    tokio::time::timeout(std::time::Duration::from_secs(5), gate.arrived())
        .await
        .expect("the unmount did not enter the same-millisecond wait");
    gate.release();
    run.await.unwrap().unwrap();
    assert_eq!(p.purpose_of(&lang).await.unwrap(), None);
}

/// The replay judges the entry where the log lands it, but the entry is
/// signed on a worker with a fresh clock, later than that position. A
/// stored claim dated in the gap — after the judged position, before the
/// signing — with its release dated after the signing, lets the judged
/// candidate pass while the signed entry itself lands refused, its
/// shapes already written. Freeze the mount clock in the past so the
/// signing falls between the stored claim and the stored release: the
/// refused mount must write nothing.
#[tokio::test]
async fn a_mount_signed_across_a_stored_claim_writes_nothing() {
    use super::super::mount_entry::SharedMount;
    use crate::agent::signatures::TestSigner;
    let lang = load_mount_test_language().await;
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let frozen = chrono::Utc::now() - chrono::Duration::seconds(10);
    let _frozen_clock = gates::freeze_mount_clock(frozen);
    // The claim is dated after the position the replay judges at (the
    // frozen clock) but before the signing for real; the release of the
    // class is dated after it. Between them the class is held by "a".
    p.hold_purpose_at(
        "a",
        "lang://other",
        vec!["mounttest://MountThing".to_string()],
        frozen + chrono::Duration::seconds(1),
    )
    .await;
    let release = SharedMount::empty("a").to_link().unwrap();
    let mut release = LinkExpression::from(
        TestSigner::generate().sign_at(release, frozen + chrono::Duration::minutes(2)),
    );
    release.status = Some(LinkStatus::Shared);
    assert!(release.compute_proof_valid());
    p.persist_remote_diff(crate::types::PerspectiveDiff::from_additions(vec![release]))
        .unwrap();
    let before = p.get_links(&LinkQuery::default()).await.unwrap().len();

    let error = p
        .mount_purpose_by(&lang, Some("b"), &ctx)
        .await
        .unwrap_err()
        .to_string();
    assert!(error.contains("refused"), "{error}");
    assert_eq!(
        p.get_links(&LinkQuery::default()).await.unwrap().len(),
        before,
        "the refused mount wrote links"
    );
    assert!(
        p.get_shape("mounttest://MountThing").is_err(),
        "the refused mount left its class shapes behind"
    );
}

/// A peer diff commits under `persist_lock` alone, so a replacement for the
/// purpose can land between the unmount's locked mount-log recheck and its
/// removal write. The write must commit only where the log the classes were
/// read from still stands: the recheck fails the call and nothing is
/// written, so the class the replacement shares keeps its shapes.
#[tokio::test]
async fn a_replacement_during_the_unmounts_recheck_keeps_its_shapes() {
    use super::super::mount_entry::SharedMount;
    use crate::agent::signatures::TestSigner;
    let lang = load_mount_test_language().await;
    let (p, _ctx) = mounted(&lang).await;
    crate::perspectives::unregister_mount(&lang, &p.uuid);
    let purpose = p.purpose_of(&lang).await.unwrap().unwrap();
    let classes = p.purposes_in_force().await.unwrap()[&purpose]
        .classes()
        .to_vec();
    let gate = gates::arm(&purpose, MountPoint::UnmountRechecked);
    let mut unmounting = p.clone();
    let l = lang.clone();
    let run = tokio::spawn(async move { unmounting.unmount(&l).await });
    tokio::time::timeout(std::time::Duration::from_secs(5), gate.arrived())
        .await
        .expect("the unmount did not reach the locked recheck");
    // A replacement for the same purpose, dated after the empty entry the
    // unmount signs can be (up to `future_slack` ahead), claiming the same
    // class: its shapes are the ones the removal would strip.
    let entry = SharedMount::mount(&purpose, &lang, None, classes)
        .to_link()
        .unwrap();
    let mut link = LinkExpression::from(
        TestSigner::generate().sign_at(entry, chrono::Utc::now() + chrono::Duration::seconds(90)),
    );
    link.status = Some(LinkStatus::Shared);
    assert!(link.compute_proof_valid());
    p.persist_remote_diff(crate::types::PerspectiveDiff::from_additions(vec![link]))
        .unwrap();
    gate.release();
    let error = run.await.unwrap().unwrap_err().to_string();
    assert!(error.contains("no longer owns"), "{error}");
    assert_eq!(p.purpose_of(&lang).await.unwrap(), Some(purpose));
    assert!(
        p.get_shape("mounttest://MountThing").is_ok(),
        "the replacement's shapes were removed"
    );
}
