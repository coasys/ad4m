//! What `PerspectiveInstance::import_links_file` leaves behind after the
//! store write: the import publishes no diff, so the instance flags every
//! derived state a real write would have invalidated — the notification
//! check and every live query. Prolog engines
//! rebuild lazily (`mark_prolog_engine_dirty` / dropping the pools), which
//! leaves nothing observable in the `Disabled` mode these tests run under.

use super::*;
use crate::agent::signatures::TestSigner;
use std::sync::atomic::Ordering;

/// A private perspective with a real main agent: the notification check
/// resolves owner DIDs against `AgentService`'s.
fn import_test_perspective() -> PerspectiveInstance {
    crate::test_utils::setup_wallet();
    crate::test_utils::setup_agent();
    PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            name: Some("import test".to_string()),
            shared_url: None,
            neighbourhood: None,
            state: PerspectiveState::Private,
            owners: None,
        },
        None,
    )
}

/// The `{"links":[…]}` document `runtime.exportData` writes, containing
/// `links`, in a tempfile for `import_links_file`.
fn export_file(links: Vec<crate::types::DecoratedLinkExpression>) -> tempfile::NamedTempFile {
    let file = tempfile::NamedTempFile::new().unwrap();
    let snapshot = crate::types::domain::Perspective { links };
    std::fs::write(file.path(), serde_json::to_string(&snapshot).unwrap()).unwrap();
    file
}

/// One Shared link signed by `signer`.
fn link(signer: &TestSigner, source: &str, predicate: &str, target: &str) -> LinkExpression {
    let signed = signer.sign(
        crate::types::Link {
            source: source.to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        }
        .normalize(),
    );
    LinkExpression {
        author: signed.author,
        timestamp: signed.timestamp,
        data: signed.data,
        proof: signed.proof,
        status: Some(LinkStatus::Shared),
    }
}

/// Holds `persist_lock` on a blocking thread until `release` is sent. The test's
/// future then holds no `MutexGuard` across an `await`.
fn hold_persist_lock(
    perspective: &PerspectiveInstance,
) -> (std::sync::mpsc::Sender<()>, std::thread::JoinHandle<()>) {
    let lock = perspective.persist_lock.clone();
    let (acquired_tx, acquired_rx) = std::sync::mpsc::channel::<()>();
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let blocker = std::thread::spawn(move || {
        let _held = lock
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let _ = acquired_tx.send(());
        let _ = release_rx.recv();
    });
    acquired_rx.recv().unwrap();
    (release_tx, blocker)
}

/// An import takes `persist_lock` like every perspective-level write: while a diff's
/// write holds it, the import waits, and it commits once the lock is free.
#[tokio::test(flavor = "multi_thread")]
async fn import_waits_for_persist_lock() {
    let perspective = import_test_perspective();
    let signer = TestSigner::generate();
    let file = export_file(vec![(
        link(&signer, "ad4m://s", "ad4m://p", "ad4m://t"),
        LinkStatus::Shared,
    )
        .into()]);
    let (release, blocker) = hold_persist_lock(&perspective);
    let importing = perspective.clone();
    let path = file.path().to_path_buf();
    let mut task = tokio::spawn(async move { importing.import_links_file(&path, None).await });
    // Nothing signals "still waiting": the bound is how long the import gets to
    // show it did not wait.
    assert!(
        tokio::time::timeout(std::time::Duration::from_millis(300), &mut task)
            .await
            .is_err(),
        "the import finished while persist_lock was held"
    );
    assert_eq!(perspective.sparql_store.quad_count(), 0);
    release.send(()).unwrap();
    blocker.join().unwrap();
    let stats = task.await.unwrap().expect("the import succeeds");
    assert_eq!(stats.imported, 1);
}

/// A live query that reads the imported links, and none yet.
async fn watch_imported(perspective: &PerspectiveInstance, source: &str) -> String {
    let id = Uuid::new_v4().to_string();
    perspective
        .subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            format!("SELECT ?o WHERE {{ <{source}> <ad4m://p> ?o }}"),
            id.clone(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("subscribe");
    id
}

/// Run what the import woke, and require `target` in the live query's result.
async fn assert_live_query_sees(perspective: &PerspectiveInstance, id: &str, target: &str) {
    perspective.check_subscribed_queries().await;
    let (revision, result) = perspective.held_result(id).expect("subscribed");
    assert_eq!(revision, 1, "the live query did not run again");
    assert!(result.to_string().contains(target), "{result}");
}

/// A caller that gives up (the socket drops the RPC's future) does not stop a load that
/// already started: it still clears the caches and queues the checks.
#[tokio::test(flavor = "multi_thread")]
async fn a_cancelled_import_still_queues_its_checks() {
    let perspective = import_test_perspective();
    let signer = TestSigner::generate();
    crate::identity::cache::global_key_map().note_no_log(&signer.multikey());
    let watched = watch_imported(&perspective, "ad4m://s").await;
    let file = export_file(vec![(
        link(&signer, "ad4m://s", "ad4m://p", "ad4m://t"),
        LinkStatus::Shared,
    )
        .into()]);
    let (release, blocker) = hold_persist_lock(&perspective);
    {
        // One poll starts the import; dropping the future then is what a cancelled
        // RPC does. The held lock keeps the load from finishing before the drop.
        let mut call = Box::pin(perspective.import_links_file(file.path(), None));
        assert!(futures::poll!(&mut call).is_pending());
    }
    assert_eq!(
        perspective.held_result(&watched).expect("subscribed").0,
        0,
        "nothing woke the live query while the lock was held"
    );
    release.send(()).unwrap();
    blocker.join().unwrap();

    tokio::time::timeout(std::time::Duration::from_secs(30), async {
        // The last check the import queues.
        while !perspective
            .trigger_notification_check
            .load(Ordering::Acquire)
        {
            tokio::time::sleep(std::time::Duration::from_millis(10)).await;
        }
    })
    .await
    .expect("the cancelled import never queued its checks");
    assert!(perspective.sparql_store.has_data());
    assert_live_query_sees(&perspective, &watched, "ad4m://t").await;
}

/// After an import, a notification whose trigger only the imported links
/// satisfy is queued for evaluation, live queries run again,
/// and the imported link answers the trigger — all without a published
/// diff.
#[tokio::test(flavor = "multi_thread")]
async fn import_queues_every_derived_state_check_a_diff_would_have() {
    let perspective = import_test_perspective();
    let main_did =
        AgentService::with_global_instance(|a| a.did.clone()).expect("the test agent has a DID");
    // The trigger matches only the imported link's triple.
    crate::db_backend::db_backend()
        .add_notification(
            crate::types::NotificationInput {
                description: "fires on the imported link".to_string(),
                app_name: "import-test".to_string(),
                app_url: "https://example.org".to_string(),
                app_icon_path: String::new(),
                trigger: "SELECT ?p ?o WHERE { <ad4m://notify/s> ?p ?o }".to_string(),
                perspective_ids: vec![perspective.uuid.clone()],
                webhook_url: "http://localhost:1/hook".to_string(),
                webhook_auth: crate::Secret::new(""),
            },
            &main_did,
            true,
        )
        .expect("register the notification");

    let before = perspective.notification_trigger_snapshot().await;
    assert!(
        before.values().all(|matches| matches.is_empty()),
        "nothing matches before the import"
    );

    let watched = watch_imported(&perspective, "ad4m://notify/s").await;
    let signer = TestSigner::generate();
    // An import judges a link of a signer the executor holds nothing about as `cantCheck`, and a
    // notification trigger reads admitted links only: the signer has no key log.
    crate::identity::cache::global_key_map().note_no_log(&signer.multikey());
    let file = export_file(vec![(
        link(&signer, "ad4m://notify/s", "ad4m://p", "ad4m://notify/t"),
        LinkStatus::Shared,
    )
        .into()]);
    perspective
        .import_links_file(file.path(), None)
        .await
        .expect("the import succeeds");

    assert!(
        perspective
            .trigger_notification_check
            .load(Ordering::Acquire),
        "the notification check was not queued"
    );
    assert_live_query_sees(&perspective, &watched, "ad4m://notify/t").await;

    let after = perspective
        .calc_notification_trigger_matches()
        .await
        .unwrap();
    assert!(
        after.values().any(|matches| !matches.is_empty()),
        "the imported link satisfies the notification's trigger"
    );
}

/// An imported `Local` instance is classified for its owner's reads only, as an imported
/// `Shared` one is for every read: here the owner of a stranger's links is the main agent.
#[tokio::test(flavor = "multi_thread")]
async fn an_imported_local_instance_is_classified_for_its_owner() {
    use crate::perspectives::interpretation_test_support::{ensure_db_init, TASK_SDNA};
    use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
    use crate::perspectives::subject_classes_of::subject_class_iris_of_with_pending;
    ensure_db_init();
    let mut perspective = import_test_perspective();
    let main = AgentContext::main_agent();
    perspective
        .register_shape_json(TASK_SDNA, &main)
        .await
        .expect("register Task");
    let signer = TestSigner::generate();
    let local = |predicate: &str, target: &str| {
        let signed = link(&signer, "ad4m://task", predicate, target);
        (signed, LinkStatus::Local).into()
    };

    let file = export_file(vec![
        local("ns://type", "ns://task"),
        local("ns://title", "literal:string:t"),
    ]);
    let owner = crate::agent::did_for_context(&main).unwrap();
    perspective
        .import_links_file(file.path(), Some(&owner))
        .await
        .unwrap();

    perspective
        .import_links_file(file.path(), Some(&owner))
        .await
        .expect("retry");
    let owners = perspective.sparql_store.view_for(&owner);
    let classes_in = |store: &SparqlStore| {
        subject_class_iris_of_with_pending(
            &EvalStop::none(),
            store,
            &perspective.shape_resolver(),
            &["ad4m://task".to_string()],
            &[],
        )
        .unwrap()
        .remove("ad4m://task")
        .unwrap_or_default()
    };
    assert!(classes_in(&owners).contains(&"ns://Task".to_string()));
    assert!(classes_in(&perspective.sparql_store).is_empty());
}

// ---------------------------------------------------------------------------------------------
// Verdicts of imported links. The import reads its file's signers before it judges the links; a
// signer that reading gets no answer for leaves an unanchored link `cantCheck`, for the periodic
// re-check (`Recheck::CantCheck`) to judge with the log fetched.
// ---------------------------------------------------------------------------------------------

mod verdicts {
    use super::*;
    use crate::identity::cache::tests::{store_key, FakeStore, TestLog};
    use crate::identity::cache::{global_key_map, TrustedLog};
    use crate::identity::resolver::{Resolver, DISCOVERY_PER_BATCH};
    use crate::identity::verdict::LinkVerdict;
    use ad4m_identity_core::build::Signer;
    use std::sync::Arc;

    /// A link by `signer`, a key of `log`: anchored at `anchor`, or over the old signed bytes
    /// (no anchor).
    fn device_link(
        signer: &dyn Signer,
        anchor: Option<u64>,
        target: &str,
    ) -> crate::types::DecoratedLinkExpression {
        let key = signer.key();
        let data = crate::types::Link {
            source: "ad4m://s".to_string(),
            predicate: Some("ad4m://p".to_string()),
            target: target.to_string(),
        }
        .normalize();
        let at = chrono::Utc::now();
        let timestamp = at.to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
        let bytes = match anchor {
            Some(anchor) => {
                crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, anchor).unwrap()
            }
            None => crate::agent::signatures::hash_data_and_timestamp(&data, &at),
        };
        (
            LinkExpression {
                author: format!("did:key:{key}"),
                timestamp,
                data,
                proof: crate::types::ExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(signer.sign(&bytes)),
                    anchor,
                },
                status: Some(LinkStatus::Shared),
            },
            LinkStatus::Shared,
        )
            .into()
    }

    /// A resolver on a fake store serving `log`, as the agent language would; `down`: the key
    /// index never answers. Its cache feeds the process-wide key map, which the import and the
    /// sweep judge by; the directory holds the cache's database.
    fn resolver_for(log: &TestLog, down: bool) -> (Arc<Resolver>, tempfile::TempDir) {
        let store = Arc::new(FakeStore::new(log.events.clone()));
        if down {
            store
                .key_index_down
                .store(true, std::sync::atomic::Ordering::SeqCst);
        }
        let backend: Arc<dyn crate::identity::backend::IdentityBackend> = store;
        let dir = tempfile::tempdir().unwrap();
        let cache = Arc::new(
            crate::identity::cache::KelCache::open(
                dir.path().join("ad4m_db.sqlite"),
                vec![store_key().multikey()],
            )
            .unwrap(),
        );
        (Arc::new(Resolver::new(cache, backend, None, false)), dir)
    }

    /// Imports `links` through the entry the RPC reaches (`import_links_file`).
    async fn import(
        perspective: &PerspectiveInstance,
        links: Vec<crate::types::DecoratedLinkExpression>,
    ) {
        let file = export_file(links);
        let stats = perspective
            .import_links_file(file.path(), None)
            .await
            .expect("the import succeeds");
        assert_eq!(stats.imported, 1);
    }

    fn stored_verdict(perspective: &PerspectiveInstance) -> Option<LinkVerdict> {
        let links = perspective
            .sparql_store
            .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
            .unwrap();
        assert_eq!(links.len(), 1);
        links[0].verdict.clone()
    }

    /// A correctly signed, unanchored link by a device key its identity log has revoked, imported
    /// while nothing can read that log (no identity module): stored `cantCheck` (never `valid`),
    /// and the sweep, once the log is available, judges it as the live path would — `flagged`.
    #[tokio::test(flavor = "multi_thread")]
    async fn an_unanchored_link_of_an_unfetched_revoked_key_is_cant_check_until_the_sweep() {
        let perspective = import_test_perspective();
        let mut log = TestLog::new(171);
        log.revoke_d1();
        let map = global_key_map();
        map.forget(&log.scid());

        import(
            &perspective,
            vec![device_link(&log.device, None, "ad4m://t")],
        )
        .await;
        assert_eq!(stored_verdict(&perspective), Some(LinkVerdict::CantCheck));

        let (resolver, _dir) = resolver_for(&log, false);
        let changed = crate::identity::with_test_resolver(
            resolver,
            perspective.recheck_links(&crate::perspectives::Recheck::CantCheck),
        )
        .await
        .unwrap();
        assert_eq!(changed, 1, "the sweep rewrites the imported link");
        assert_eq!(stored_verdict(&perspective), Some(LinkVerdict::Flagged));
        map.forget(&log.scid());
    }

    /// The key index never answers: the sweep cannot learn the log, and the link stays
    /// `cantCheck` — not `valid`.
    #[tokio::test(flavor = "multi_thread")]
    async fn an_imported_link_stays_cant_check_while_the_index_never_answers() {
        let perspective = import_test_perspective();
        let mut log = TestLog::new(172);
        log.revoke_d1();
        global_key_map().forget(&log.scid());

        let (resolver, _dir) = resolver_for(&log, true);
        crate::identity::with_test_resolver(
            resolver.clone(),
            import(
                &perspective,
                vec![device_link(&log.device, None, "ad4m://t")],
            ),
        )
        .await;
        assert_eq!(stored_verdict(&perspective), Some(LinkVerdict::CantCheck));

        for _ in 0..2 {
            let changed = crate::identity::with_test_resolver(
                resolver.clone(),
                perspective.recheck_links(&crate::perspectives::Recheck::CantCheck),
            )
            .await
            .unwrap();
            assert_eq!(changed, 0);
            assert_eq!(stored_verdict(&perspective), Some(LinkVerdict::CantCheck));
        }
        global_key_map().forget(&log.scid());
    }

    /// The store's verdict of the link `… -> target`.
    fn verdict_of(perspective: &PerspectiveInstance, target: &str) -> Option<LinkVerdict> {
        perspective
            .sparql_store
            .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
            .unwrap()
            .into_iter()
            .find(|link| link.data.target == target)
            .unwrap_or_else(|| panic!("{target} is not stored"))
            .verdict
    }

    /// Links by signers this executor has never seen are judged right after the import, as a
    /// peer's are: more signers than one prepare asks about ([`DISCOVERY_PER_BATCH`]) that no
    /// log lists, and a device key of a log only the store holds. All count at once.
    #[tokio::test(flavor = "multi_thread")]
    async fn imported_links_of_unseen_signers_are_valid_right_after_the_import() {
        let perspective = import_test_perspective();
        let listed = TestLog::new(175);
        global_key_map().forget(&listed.scid());
        let (resolver, _dir) = resolver_for(&listed, false);

        let unlisted: Vec<TestSigner> = (0..DISCOVERY_PER_BATCH + 6)
            .map(|_| TestSigner::generate())
            .collect();
        let mut links: Vec<crate::types::DecoratedLinkExpression> = unlisted
            .iter()
            .enumerate()
            .map(|(i, signer)| {
                (
                    link(signer, "ad4m://s", "ad4m://p", &format!("ad4m://u/{i}")),
                    LinkStatus::Shared,
                )
                    .into()
            })
            .collect();
        links.push(device_link(&listed.device, Some(0), "ad4m://anchored"));
        links.push(device_link(&listed.device, None, "ad4m://unanchored"));
        let file = export_file(links);

        let stats = crate::identity::with_test_resolver(
            resolver,
            perspective.import_links_file(file.path(), None),
        )
        .await
        .expect("the import succeeds");
        assert_eq!(stats.imported, unlisted.len() + 2);

        for i in 0..unlisted.len() {
            assert_eq!(
                verdict_of(&perspective, &format!("ad4m://u/{i}")),
                Some(LinkVerdict::Valid),
                "unlisted signer {i}"
            );
        }
        for target in ["ad4m://anchored", "ad4m://unanchored"] {
            assert_eq!(
                verdict_of(&perspective, target),
                Some(LinkVerdict::Valid),
                "{target}"
            );
        }
        global_key_map().forget(&listed.scid());
    }

    /// The same for a key the log revoked: the import reads the log and judges the link
    /// `flagged` at once, as the live path does.
    #[tokio::test(flavor = "multi_thread")]
    async fn an_imported_link_of_an_unfetched_revoked_key_is_flagged_at_once() {
        let perspective = import_test_perspective();
        let mut log = TestLog::new(176);
        log.revoke_d1();
        global_key_map().forget(&log.scid());
        let (resolver, _dir) = resolver_for(&log, false);

        crate::identity::with_test_resolver(
            resolver,
            import(
                &perspective,
                vec![device_link(&log.device, None, "ad4m://t")],
            ),
        )
        .await;
        assert_eq!(stored_verdict(&perspective), Some(LinkVerdict::Flagged));
        global_key_map().forget(&log.scid());
    }

    /// A signer whose log the store holds is judged normally on import: no `cantCheck`.
    /// An anchored link by a live key is `valid` with its person; an unanchored link by a
    /// revoked key is `flagged` at once.
    #[tokio::test(flavor = "multi_thread")]
    async fn a_signer_with_a_held_log_is_judged_normally_on_import() {
        let map = global_key_map();

        let live = TestLog::new(173);
        let chain = live.chain();
        map.publish(
            &live.scid(),
            TrustedLog {
                state: chain.state().clone(),
                trusted: chain.head().seq,
            },
        );
        map.note_confirmed(&live.scid(), chrono::Utc::now().timestamp() as u64);
        let perspective = import_test_perspective();
        import(
            &perspective,
            vec![device_link(&live.device, Some(0), "ad4m://t")],
        )
        .await;
        assert_eq!(stored_verdict(&perspective), Some(LinkVerdict::Valid));
        map.forget(&live.scid());

        let mut revoked = TestLog::new(174);
        revoked.revoke_d1();
        let chain = revoked.chain();
        map.publish(
            &revoked.scid(),
            TrustedLog {
                state: chain.state().clone(),
                trusted: chain.head().seq,
            },
        );
        map.note_confirmed(&revoked.scid(), chrono::Utc::now().timestamp() as u64);
        let perspective = import_test_perspective();
        import(
            &perspective,
            vec![device_link(&revoked.device, None, "ad4m://t")],
        )
        .await;
        assert_eq!(stored_verdict(&perspective), Some(LinkVerdict::Flagged));
        map.forget(&revoked.scid());
    }

    /// A write (here: a bulk import) judges its links under `persist_lock` and commits them
    /// later. A revocation's re-check that starts in between must wait for the commit: a page
    /// read before it misses the link, which then stays `valid` for good.
    #[tokio::test(flavor = "multi_thread")]
    async fn a_revocation_recheck_waits_for_the_write_in_progress() {
        let perspective = import_test_perspective();
        let mut log = TestLog::new(178);
        let map = global_key_map();
        map.forget(&log.scid());
        let publish = |log: &TestLog| {
            let chain = log.chain();
            map.publish(
                &log.scid(),
                TrustedLog {
                    state: chain.state().clone(),
                    trusted: chain.head().seq,
                },
            );
            map.note_confirmed(&log.scid(), chrono::Utc::now().timestamp() as u64);
        };
        publish(&log);
        let link = LinkExpression::from(device_link(&log.device, Some(0), "ad4m://t"));
        let signers = std::collections::BTreeSet::from([link.author.clone()]);

        let (release, blocker) = hold_persist_lock(&perspective);
        let rechecking = perspective.clone();
        let mut recheck = tokio::spawn(async move {
            rechecking
                .recheck_links(&crate::perspectives::Recheck::Signers(signers))
                .await
        });
        // Nothing signals "still waiting": the bound is how long the re-check gets to show it
        // did not wait.
        assert!(
            tokio::time::timeout(std::time::Duration::from_millis(300), &mut recheck)
                .await
                .is_err(),
            "the re-check read its page while a write was in progress"
        );
        // The write commits what it judged before the revocation; the revocation (`since`:
        // everything received from the start) is then in the map.
        perspective.sparql_store.add_link_supplied(&link).unwrap();
        assert_eq!(stored_verdict(&perspective), Some(LinkVerdict::Valid));
        log.revoke_d1_since(Some(0));
        publish(&log);
        release.send(()).unwrap();
        blocker.join().unwrap();

        assert_eq!(recheck.await.unwrap().unwrap(), 1);
        assert_eq!(stored_verdict(&perspective), Some(LinkVerdict::Flagged));
        map.forget(&log.scid());
    }
}
