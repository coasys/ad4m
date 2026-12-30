//! `PerspectiveInstance::status`: the records of the sync loop and the inbound path, and the
//! activity time. The queue counts are tested with the queue
//! (`perspective_instance_pending_diffs_tests.rs`), the access rule with the method matrix.

use super::super::*;
use crate::agent::signatures::TestSigner;
use crate::db::Ad4mDb;
use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
use crate::perspectives::sparql_store::EvalStop;
use crate::types::DecoratedNeighbourhoodExpression;

/// Polls `status` every 20 ms until `done` holds, for at most 10 s.
async fn status_when(
    perspective: &PerspectiveInstance,
    done: impl Fn(&PerspectiveStatus) -> bool,
) -> PerspectiveStatus {
    let deadline = Instant::now() + Duration::from_secs(10);
    loop {
        let status = perspective.status(&EvalStop::none()).await.expect("status");
        if done(&status) {
            return status;
        }
        assert!(
            Instant::now() < deadline,
            "status never matched: {status:?}"
        );
        sleep(Duration::from_millis(20)).await;
    }
}

/// The sync loop records a failed `sync()` with its error, then a good one, and when it
/// syncs next: after the doubled interval on a failure, the base interval on a success.
#[tokio::test]
async fn the_sync_record_follows_a_failed_and_a_good_sync() {
    Ad4mDb::init_global_instance(":memory:").unwrap();
    let perspective = PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            neighbourhood: Some(DecoratedNeighbourhoodExpression::default()),
            state: PerspectiveState::LinkLanguageInstalledButNotSynced,
            ..Default::default()
        },
        None,
    );
    let failing = Arc::new(AtomicBool::new(true));
    let fails = failing.clone();
    *perspective.link_language.write().await = Some(
        Language::new("fake-sync-language".to_string()).with_test_sync(Arc::new(move || {
            if fails.load(Ordering::SeqCst) {
                Err(anyhow!("link server unreachable"))
            } else {
                Ok(())
            }
        })),
    );
    assert_eq!(
        perspective.status(&EvalStop::none()).await.unwrap().sync,
        status::SyncStatus::default(),
        "nothing recorded before the first sync"
    );
    let looping = perspective.clone();
    let task = tokio::spawn(async move { looping.nh_sync_loop().await });

    let failed = status_when(&perspective, |s| s.sync.last_error_at.is_some())
        .await
        .sync;
    let failed_at = failed.last_error_at.unwrap();
    assert_eq!(failed.last_at, None);
    assert!(
        failed
            .last_error
            .as_deref()
            .is_some_and(|e| e.contains("link server unreachable")),
        "{failed:?}"
    );
    assert_eq!(
        failed.next_at,
        Some(failed_at + 6_000),
        "the interval doubles"
    );

    failing.store(false, Ordering::SeqCst);
    perspective.wakes.sync.notify_one();
    let synced = status_when(&perspective, |s| s.sync.last_at.is_some())
        .await
        .sync;
    task.abort();
    let synced_at = synced.last_at.unwrap();
    assert!(synced_at >= failed_at);
    assert_eq!(
        synced.next_at,
        Some(synced_at + 3_000),
        "back to the base interval"
    );
    assert_eq!(
        (synced.last_error_at, synced.last_error),
        (failed.last_error_at, failed.last_error),
        "the last failure stays: a reader compares its time with the last success"
    );
}

/// The language's storage size is measured once per `STORAGE_SIZE_MAX_AGE`: a file written
/// after the walk shows only after it. Another language's directory is measured apart.
#[tokio::test]
async fn the_storage_size_is_reused_for_its_max_age() {
    let (perspective, _, _) = setup_perspective_no_llm(&[]).await;
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("a"), b"1234").unwrap();
    let stop = EvalStop::none();
    let size = |address: &'static str| {
        perspective.language_storage_bytes(&stop, address, dir.path().to_path_buf())
    };
    assert_eq!(size("language").await, Some(4));
    std::fs::write(dir.path().join("b"), b"56").unwrap();
    assert_eq!(size("language").await, Some(4), "measured once per max age");
    assert_eq!(size("another language").await, Some(6));
}

/// A read whose stop fires while another walk holds the size stops waiting and has no size;
/// the next read measures once the walk is done.
#[tokio::test]
async fn a_stopped_read_does_not_wait_for_the_storage_walk() {
    let (perspective, _, _) = setup_perspective_no_llm(&[]).await;
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("a"), b"1234").unwrap();
    let walking = perspective.language_storage.clone().lock_owned().await;

    let stop = EvalStop::none();
    let reading = perspective.clone();
    let (read_stop, path) = (stop.clone(), dir.path().to_path_buf());
    let read = tokio::spawn(async move {
        reading
            .language_storage_bytes(&read_stop, "language", path)
            .await
    });
    stop.cancel();
    let size = tokio::time::timeout(Duration::from_secs(10), read)
        .await
        .expect("the stopped read waited for the walk")
        .unwrap();
    assert_eq!(size, None);

    drop(walking);
    assert_eq!(
        perspective
            .language_storage_bytes(&EvalStop::none(), "language", dir.path().to_path_buf())
            .await,
        Some(4)
    );
}

/// An inbound diff sets the inbound record, the counters, the store counts and the activity
/// time (a client query and a local write set it too: `metrics` tests them). Reading the
/// status is not activity. A diff that changes no link held (the room sends an agent's own
/// commit back) counts no link.
#[tokio::test]
async fn an_inbound_diff_is_recorded_and_the_status_read_is_not_activity() {
    let (perspective, _, _) = setup_perspective_no_llm(&[]).await;
    let before = perspective.status(&EvalStop::none()).await.unwrap();
    assert_eq!(before.inbound.last_diff_at, None);
    assert_eq!(before.store, status::StoreStatus::default());
    let read_before = perspective
        .status(&EvalStop::none())
        .await
        .unwrap()
        .last_activity_at;
    assert_eq!(
        read_before, before.last_activity_at,
        "a status read is not activity"
    );

    let signer = TestSigner::generate();
    let mut link = LinkExpression::from(
        signer.sign(
            Link {
                source: "ad4m://self".to_string(),
                predicate: Some("test://likes".to_string()),
                target: "test://peer".to_string(),
            }
            .normalize(),
        ),
    );
    link.status = Some(LinkStatus::Shared);
    perspective
        .diff_from_link_language(PerspectiveDiff::from_additions(vec![link.clone()]))
        .await
        .unwrap();

    let after = perspective.status(&EvalStop::none()).await.unwrap();
    let diff_at = after
        .inbound
        .last_diff_at
        .expect("the inbound diff is recorded");
    assert_eq!(
        after.store,
        status::StoreStatus {
            links: before.store.links + 1,
            shared_links: before.store.shared_links + 1,
            links_added: before.store.links_added + 1,
            links_removed: before.store.links_removed,
        }
    );
    assert!(after.last_activity_at >= Some(diff_at));

    let echo = PerspectiveDiff::from_additions(vec![link.clone()]);
    perspective.diff_from_link_language(echo).await.unwrap();
    let removal = PerspectiveDiff::from_removals(vec![link]);
    for _ in 0..2 {
        perspective
            .diff_from_link_language(removal.clone())
            .await
            .unwrap();
    }
    let last = perspective.status(&EvalStop::none()).await.unwrap();
    assert_eq!(
        (last.store.links_added, last.store.links_removed),
        (after.store.links_added, after.store.links_removed + 1),
        "a link held already, and a removal of a link not held, count nothing"
    );
    assert_eq!(
        (last.store.links, last.store.shared_links),
        (before.store.links, before.store.shared_links)
    );
}

/// A local write counts in the store's writes and leaves `inbound` empty: the inbound
/// record names only what the link language delivered.
#[tokio::test]
async fn a_local_write_counts_in_the_store_not_in_inbound() {
    let (perspective, _, _) = setup_perspective_no_llm(&[]).await;
    let before = perspective.status(&EvalStop::none()).await.unwrap();
    perspective
        .clone()
        .add_link(
            Link {
                source: "ad4m://self".to_string(),
                predicate: Some("test://likes".to_string()),
                target: "test://local".to_string(),
            },
            LinkStatus::Local,
            None,
            &AgentContext::main_agent(),
        )
        .await
        .unwrap();

    let after = perspective.status(&EvalStop::none()).await.unwrap();
    assert_eq!(after.store.links_added, before.store.links_added + 1);
    assert_eq!(
        serde_json::to_value(&after).unwrap()["inbound"],
        serde_json::json!({}),
        "no inbound diff: nothing in inbound"
    );
}

/// A local write counts only the links it changed: the same signed link added twice counts
/// once, and a removal of a link the store does not hold counts nothing.
#[tokio::test]
async fn a_local_write_counts_only_the_links_it_changed() {
    let (perspective, _, _) = setup_perspective_no_llm(&[]).await;
    let before = perspective.status(&EvalStop::none()).await.unwrap().store;
    let link = LinkExpression::from(
        TestSigner::generate().sign(
            Link {
                source: "ad4m://self".to_string(),
                predicate: Some("test://likes".to_string()),
                target: "test://twice".to_string(),
            }
            .normalize(),
        ),
    );
    for _ in 0..2 {
        perspective
            .clone()
            .add_link_expression(link.clone(), LinkStatus::Local, None)
            .await
            .unwrap();
    }
    let added = perspective.status(&EvalStop::none()).await.unwrap().store;
    assert_eq!(added.links_added, before.links_added + 1, "added once");

    let mut held = link;
    held.status = Some(LinkStatus::Local);
    let removal = PerspectiveDiff::from_removals(vec![held]);
    for _ in 0..2 {
        perspective
            .persist_link_diff(&removal, &|_| false)
            .await
            .unwrap();
    }
    let removed = perspective.status(&EvalStop::none()).await.unwrap().store;
    assert_eq!(
        (removed.links_added, removed.links_removed),
        (added.links_added, added.links_removed + 1),
        "removed once"
    );
}
