//! A remote unmount ends intent before it retires the owner's local mirror.
use super::*;
use crate::agent::signatures::TestSigner;
use crate::neighbourhoods::install_neighbourhood_with_context;
use crate::perspectives::perspective_instance::mount_entry::SharedMount;

async fn mounted_neighbourhood() -> (PerspectiveInstance, String, String, String) {
    let lang = load_mount_test_language().await;
    create(&lang, json!({"title": "Alice's private record"})).await;
    let (mut p, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let alice = crate::test_utils::create_test_user("alice-retiring@mount.test");
    let url = format!("neighbourhood://retiring-{}", p.uuid);
    p.persisted
        .update(|h| {
            h.add_owner(&alice);
            h.shared_url = Some(url.clone());
            h.state = PerspectiveState::Synced;
            crate::db::Ad4mDb::with_global_instance(|db| db.add_perspective(h)).unwrap();
        })
        .await;
    p.mount_purpose_by(&lang, Some("tasks"), &AgentContext::managed(alice.clone()))
        .await
        .unwrap();
    // No background loop: each reconcile below is explicitly gated or awaited.
    crate::perspectives::register_perspective(p.uuid.clone(), p.clone());
    assert!(!p
        .mirror_view()
        .unwrap()
        .sparql_store
        .mount_marked_links(&lang)
        .unwrap()
        .is_empty());
    (p, lang, url, alice)
}

fn remote_unmount(p: &PerspectiveInstance) {
    let empty = SharedMount::empty("tasks").to_link().unwrap();
    let mut link = LinkExpression::from(
        TestSigner::generate().sign_at(empty, chrono::Utc::now() + chrono::Duration::seconds(1)),
    );
    link.status = Some(LinkStatus::Shared);
    assert!(link.compute_proof_valid());
    let (applied, _) = p
        .persist_remote_diff(crate::types::PerspectiveDiff::from_additions(vec![link]))
        .unwrap();
    assert_eq!(applied.additions.len(), 1);
}

fn stored_owners(p: &PerspectiveInstance) -> Vec<String> {
    crate::db_backend::db_backend()
        .get_all_perspectives()
        .unwrap()
        .into_iter()
        .find(|h| h.uuid == p.uuid)
        .unwrap()
        .get_owners()
}

#[tokio::test]
async fn joining_after_remote_unmount_waits_for_mirror_retirement() {
    let (p, lang, url, alice) = mounted_neighbourhood().await;
    remote_unmount(&p);
    assert!(p.mounts().await.unwrap().is_empty());
    let gate = gates::arm(&lang, MountPoint::BeforeRetirement);
    let mut retiring = p.clone();
    let cleanup = tokio::spawn(async move { retiring.reconcile_mounts().await });
    tokio::time::timeout(Duration::from_secs(10), gate.arrived())
        .await
        .expect("reconcile never reached retirement");
    assert!(p.active_mount_generation(&lang).await.is_some());
    assert!(!p
        .mirror_view()
        .unwrap()
        .sparql_store
        .mount_marked_links(&lang)
        .unwrap()
        .is_empty());
    let bob = AgentContext::managed("did:key:z6MkBobDuringRetirement".into());
    let joined = tokio::time::timeout(
        Duration::from_secs(5),
        install_neighbourhood_with_context(url.clone(), &bob),
    )
    .await;
    let owners = p.persisted.load().get_owners();
    let stored = stored_owners(&p);
    gate.release();
    cleanup.await.unwrap();
    assert!(p.active_mount_generation(&lang).await.is_none());
    assert!(p
        .mirror_view()
        .unwrap()
        .sparql_store
        .mounted_languages()
        .unwrap()
        .is_empty());
    let after_cleanup = install_neighbourhood_with_context(url, &bob).await;
    crate::perspectives::remove_perspective(&p.uuid).await;

    let error = joined
        .expect("join waited on retirement")
        .expect_err("Bob read Alice's retiring mirror");
    assert!(
        error.to_string().contains("mount requires a single owner"),
        "{error}"
    );
    assert_eq!(owners, vec![alice.clone()]);
    assert_eq!(stored, vec![alice]);
    assert!(after_cleanup
        .unwrap()
        .get_owners()
        .contains(&bob.managed_did().unwrap().to_string()));
}

#[tokio::test]
async fn joining_after_failed_mount_cleanup_refuses_residual_ledger_data() {
    let (mut p, lang, url, alice) = mounted_neighbourhood().await;
    remote_unmount(&p);
    gates::fail_next_cleanup(&lang);
    p.reconcile_mounts().await;
    assert!(p.mounts().await.unwrap().is_empty());
    assert_eq!(
        p.mount_lifecycles.lock(&lang).await.phase,
        super::super::mount_lifecycle::MountPhase::Inactive
    );
    assert!(!p
        .mirror_view()
        .unwrap()
        .sparql_store
        .mount_marked_links(&lang)
        .unwrap()
        .is_empty());
    let bob = AgentContext::managed("did:key:z6MkBobAfterCleanupFailure".into());
    let joined = install_neighbourhood_with_context(url.clone(), &bob).await;
    let owners = p.persisted.load().get_owners();
    let stored = stored_owners(&p);
    p.reconcile_mounts().await;
    assert!(p
        .mirror_view()
        .unwrap()
        .sparql_store
        .mounted_languages()
        .unwrap()
        .is_empty());
    let after_cleanup = install_neighbourhood_with_context(url, &bob).await;
    crate::perspectives::remove_perspective(&p.uuid).await;

    let error = joined.expect_err("Bob read the residual mirror after failed cleanup");
    assert!(
        error.to_string().contains("mount requires a single owner"),
        "{error}"
    );
    assert_eq!(owners, vec![alice.clone()]);
    assert_eq!(stored, vec![alice]);
    assert!(after_cleanup.is_ok(), "{:?}", after_cleanup.err());
}

/// A space with several owners and a mount binding in force: an owner who
/// rejoins adds no owner — it is not the second owner the single-owner rule
/// refuses.
#[tokio::test]
async fn an_existing_owner_rejoins_a_mounted_space() {
    let (p, _lang, url, alice) = mounted_neighbourhood().await;
    let bob = "did:key:z6MkBobCoOwner".to_string();
    p.persisted.update(|h| h.add_owner(&bob)).await;
    let joined =
        install_neighbourhood_with_context(url, &AgentContext::managed(alice.clone())).await;
    crate::perspectives::remove_perspective(&p.uuid).await;
    let handle = joined.unwrap_or_else(|e| panic!("an existing owner was refused: {e}"));
    assert!(handle.get_owners().contains(&alice));
    assert!(handle.get_owners().contains(&bob));
}

/// The owner check belongs under `mount_membership_lock`: an owner joining
/// between the caller's authorise and the lock must be seen.
#[tokio::test]
async fn a_mount_refuses_when_ownership_changed_before_the_membership_lock() {
    let lang = load_mount_test_language().await;
    let (p, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let gate = gates::arm(&lang, MountPoint::BeforeMembershipLock);
    let mut mounting = p.clone();
    let (l, c) = (lang.clone(), ctx.clone());
    let run = tokio::spawn(async move { mounting.mount_purpose_by(&l, Some("tasks"), &c).await });
    tokio::time::timeout(Duration::from_secs(5), gate.arrived())
        .await
        .expect("the mount did not reach the membership check");
    let alice = crate::test_utils::create_test_user("owner-during-mount@mount.test");
    p.persisted.update(|h| h.add_owner(&alice)).await;
    gate.release();
    let error = run.await.unwrap().unwrap_err().to_string();
    assert!(error.contains("only the owner"), "{error}");
    assert!(p.mounts().await.unwrap().is_empty());
}
