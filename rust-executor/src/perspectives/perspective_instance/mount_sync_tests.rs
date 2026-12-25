//! Sync and resync (design §2.3, §4): pushed deltas, the resync loop's
//! interval and wake, snapshot deadlines and stale-vs-current handling.
use super::mounts_tests::{create, lang_links, mounted, mounted_and_registered, things};
use super::*;
use crate::languages::mount_tests::{interact, load_mount_test_language};
use serde_json::{json, Value};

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
