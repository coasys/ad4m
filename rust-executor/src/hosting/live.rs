//! [`LiveEnv`]: the host's side effects on the real executor (wallet, users table,
//! identity service, grants).

use async_trait::async_trait;

use super::{ClaimFacts, HostEnv, HostEvent, HostRefusal, KeyStanding, LeaveResult};
use crate::agent::{AgentContext, AgentService};
use crate::identity::cache::{scid_from, CacheError};
use crate::identity::types::OfferKind;

/// The executor's real [`HostEnv`].
pub struct LiveEnv;

/// Writes the wallet to the agent file, so a key made or destroyed here outlives a restart. A
/// failed write is the caller's error: a leave then stays in its leaving state and the sweep
/// saves again. Without a passphrase there is nothing to write with: an unlocked executor
/// always has one (`unlock` keeps it), so that is a wallet that only lives in memory.
fn save_wallet() -> Result<(), String> {
    AgentService::with_global_instance(|s| match &s.passphrase {
        Some(p) => s
            .try_save(p)
            .map_err(|e| format!("Failed to save the wallet: {e}")),
        None => Ok(()),
    })
}

/// The DID of the account of the tenant `tenant_id`: the device key its record names, kept
/// by a `Detached` or leaving record. `None` when there is no record or no key yet.
fn account_did(tenant_id: &str) -> Result<Option<String>, String> {
    Ok(crate::db_backend::db_backend()
        .tenant(tenant_id)
        .map_err(db_error)?
        .and_then(|row| row.device_did)
        .filter(|did| !did.is_empty()))
}

/// The uuids of the perspectives `did` owns, in the database, once the start-up has opened the
/// perspectives (`perspectives::opened`): one still opening has no instance to move or to
/// delete yet. Those the start-up did not open are in the list too. A perspective the start-up
/// could not open has no instance to guard its owners, and its files are not ours to judge: when
/// one is owned by `did`, the answer is an error, so a leave or a move of the owner's data fails
/// and a later one retries once it opens.
async fn owned_perspectives_all_open(did: &str) -> Result<Vec<String>, String> {
    crate::perspectives::opened().await;
    let owned: Vec<String> = crate::db_backend::db_backend()
        .get_all_perspectives()
        .map_err(db_error)?
        .into_iter()
        .filter(|h| {
            h.owners
                .as_ref()
                .is_some_and(|o| o.iter().any(|o| o == did))
        })
        .map(|h| h.uuid)
        .collect();
    if let Some(uuid) = owned
        .iter()
        .find(|uuid| crate::perspectives::failed_to_open(uuid))
    {
        return Err(format!(
            "perspective {uuid} did not open: its owners cannot be changed"
        ));
    }
    Ok(owned)
}

/// Deletes the perspectives of the tenant whose account is `did`: every perspective it solely owns
/// (files and store rows, as `perspectives::remove_perspective` does), and its name out of the
/// owners of every perspective it shares. The caller has ended the tenant's sessions first, so
/// no write of the tenant runs meanwhile.
async fn delete_tenant_data(did: Option<&str>) -> Result<LeaveResult, String> {
    let db = crate::db_backend::db_backend();
    let mut left = LeaveResult {
        kept: false,
        removed_perspectives: 0,
        left_shared_perspectives: 0,
    };
    let Some(did) = did.map(str::to_string) else {
        return Ok(left);
    };
    let owned = owned_perspectives_all_open(&did).await?;
    for uuid in owned {
        // The owners are read again where the write happens: no decision rests on the list above.
        match leave_owner(&uuid, &did).await? {
            crate::db::OwnerLeave::NotOwner => {}
            crate::db::OwnerLeave::Left => left.left_shared_perspectives += 1,
            crate::db::OwnerLeave::Last => {
                remove_gone(db, &uuid).await?;
                left.removed_perspectives += 1;
            }
        }
    }
    Ok(left)
}

/// Removes the perspective `uuid`. `remove_perspective` logs a failed row delete and goes on; a
/// row that is still there is not removed, and the leave ends in an error to retry.
async fn remove_gone(db: &dyn crate::db_backend::DbBackend, uuid: &str) -> Result<(), String> {
    crate::perspectives::remove_perspective(uuid).await;
    if db
        .get_all_perspectives()
        .map_err(db_error)?
        .iter()
        .any(|h| h.uuid == uuid)
    {
        return Err(format!("perspective {uuid} was not deleted"));
    }
    Ok(())
}

/// Takes `did` out of the owners of perspective `uuid` in one step, deciding on the owners as they
/// are where the write happens: `Left` when others remain, `Last` when `did` is the only owner
/// (nothing is written, the caller deletes the perspective), `NotOwner` when it is not an owner.
/// A loaded perspective is changed under its instance lock; one with no instance, in one DB
/// transaction.
async fn leave_owner(uuid: &str, did: &str) -> Result<crate::db::OwnerLeave, String> {
    use crate::db::OwnerLeave;
    if crate::perspectives::get_perspective(uuid).is_none() {
        return crate::db_backend::db_backend()
            .leave_perspective_owner(uuid, did)
            .map_err(db_error);
    }
    let mut verdict = OwnerLeave::NotOwner;
    crate::perspectives::update_perspective_with(uuid, |h| {
        let owners = h.owners.get_or_insert_with(Vec::new);
        if !owners.iter().any(|o| o == did) {
            return;
        }
        if owners.iter().all(|o| o == did) {
            verdict = OwnerLeave::Last;
        } else {
            owners.retain(|o| o != did);
            verdict = OwnerLeave::Left;
        }
    })
    .await?;
    Ok(verdict)
}

fn db_error(e: impl std::fmt::Display) -> String {
    e.to_string()
}

#[async_trait]
impl HostEnv for LiveEnv {
    fn now(&self) -> u64 {
        chrono::Utc::now().timestamp().max(0) as u64
    }

    fn multi_user(&self) -> bool {
        crate::user_management::is_multi_user_enabled()
    }

    fn entitlement_gate(&self) -> Option<&super::entitlement_gate::EntitlementGate> {
        super::entitlement_gate::installed()
    }

    async fn log_known(&self, did_scid: &str) -> Result<(), HostRefusal> {
        let service = crate::identity::service().map_err(|_| HostRefusal::StoreUnreachable)?;
        match service
            .cache
            .refresh(service.backend.as_ref(), did_scid)
            .await
        {
            Ok(_) => {}
            Err(CacheError::NotFound) => return Err(HostRefusal::UnknownIdentity),
            Err(e) => {
                // A cached log answers a store that is down; none means no verdict.
                let cached = service
                    .cache
                    .chain(scid_from(did_scid))
                    .await
                    .map_err(|_| HostRefusal::StoreUnreachable)?;
                if cached.is_none() {
                    log::info!("hosting: the log of {did_scid} cannot be read: {e}");
                    return Err(HostRefusal::StoreUnreachable);
                }
            }
        }
        Ok(())
    }

    async fn make_device(&self, tenant_id: &str) -> Result<(String, String), String> {
        crate::user_management::check_executor_unlocked()?;
        // A shared wallet names the key by the tenant's id: a tenant has no email.
        let did = AgentService::create_managed_agent_key(Some(tenant_id))
            .map_err(|e| format!("Failed to create the tenant's key: {e}"))?;
        save_wallet()?;
        let name = AgentService::wallet_key_for_did(&did).map_err(db_error)?;
        Ok((name, did))
    }

    fn make_account(&self, device_did: &str) -> Result<(), String> {
        crate::db_backend::db_backend()
            .add_user(device_did, None, None)
            .map(|_| ())
            .map_err(db_error)
    }

    async fn move_kept_account(&self, from: &str, to: &str) -> Result<(), String> {
        let db = crate::db_backend::db_backend();
        // The data is owned by `from`; the account takes `to`, and `to` takes its perspectives,
        // notifications, flow bookkeeping, tasks, AI sessions and billing rows over, as a re-key
        // does. Every step skips what is done, so a run after a failure or a stop moves the rest;
        // that is also how a move is undone (the roles swapped). With no kept account (`from`
        // empty), the account is made as a first join's is.
        let from = Some(from).filter(|old| !old.is_empty() && *old != to);
        // The move enumerates the loaded perspectives, so one that did not open at start-up
        // would stay with `from` while the move reports done: nothing moves until it opens.
        if let Some(old) = from {
            owned_perspectives_all_open(old).await?;
        }
        let mut has = db.get_user_by_did(to).map_err(db_error)?.is_some();
        if let Some(old) = from {
            if db.rekey_user(old, to).map_err(db_error)? {
                has = true;
            }
        }
        if !has {
            db.add_user(to, None, None).map_err(db_error)?;
        }
        if let Some(old) = from {
            let failed = crate::identity::rekey::move_from_retired(&[old.to_string()], to).await;
            if !failed.is_empty() {
                return Err(format!(
                    "the kept data did not move to the new key: {}",
                    failed.join("; ")
                ));
            }
        }
        Ok(())
    }

    fn holds_account(&self, did: &str) -> Result<bool, String> {
        Ok(crate::db_backend::db_backend()
            .get_user_by_did(did)
            .map_err(db_error)?
            .is_some())
    }

    async fn claim(&self, device_did: &str, offer: &str) -> Result<ClaimFacts, HostRefusal> {
        let service = crate::identity::service().map_err(|_| HostRefusal::StoreUnreachable)?;
        let offer =
            crate::identity::service::parse_offer(offer).map_err(|_| HostRefusal::OfferInvalid)?;
        let claimed = service
            .claims()
            .claim_for_tenant(device_did, &offer)
            .await
            .map_err(|e| match e.code {
                404 | 400 | 410 => HostRefusal::OfferInvalid,
                503 => HostRefusal::StoreUnreachable,
                _ => HostRefusal::Internal(e.message),
            })?;
        Ok(ClaimFacts {
            is_node: claimed.kind == OfferKind::Node,
            expires: claimed.expires,
        })
    }

    async fn key_standing(&self, did_scid: &str, device_did: &str) -> KeyStanding {
        let Ok(service) = crate::identity::service() else {
            return KeyStanding::Unknown;
        };
        key_standing_on(
            &service.cache,
            service.backend.as_ref(),
            did_scid,
            device_did,
        )
        .await
    }

    fn bind_device(&self, device_did: &str, did_scid: &str, now: u64) -> Result<(), String> {
        crate::db_backend::db_backend()
            // The binding is keyed by the bare scid, as key logins and `agents_of_identity` read it.
            .set_agent_identity(device_did, scid_from(did_scid), now)
            .map_err(db_error)
    }

    fn unbind_device(&self, device_did: &str) -> Result<(), String> {
        crate::db_backend::db_backend()
            .unbind_agent_identity(device_did)
            .map(|_| ())
            .map_err(db_error)
    }

    fn end_device(&self, device_did: &str, key_name: &str) -> Result<(), String> {
        crate::agent::grants::Grants::global()
            .revoke_agent(&AgentContext::managed(device_did.to_string()))
            .map_err(|e| e.to_string())?;
        crate::db_backend::db_backend()
            .unbind_agent_identity(device_did)
            .map_err(db_error)?;
        let wallet = crate::wallet::wallet_backend();
        // A locked wallet lists no key: that is not a key that is gone.
        if !wallet.is_unlocked() {
            return Err("the wallet is locked".into());
        }
        // An earlier run may have destroyed the key and stopped before it finished the leave.
        if wallet.key_exists(key_name) {
            wallet.destroy_key(key_name).map_err(db_error)?;
        }
        // Also when the key was already gone: the earlier run may have stopped before its save.
        save_wallet()
    }

    async fn undo_first_join(
        &self,
        _tenant_id: &str,
        device: Option<(&str, &str)>,
    ) -> Result<(), String> {
        // An account is keyed by its device DID: with no recorded device there is none to find.
        let Some((did, name)) = device else {
            return Ok(());
        };
        self.end_device(did, name)?;
        delete_tenant_data(Some(did)).await?;
        crate::db_backend::db_backend()
            .delete_user(did)
            .map_err(db_error)?;
        Ok(())
    }

    fn guest_device(&self, guest_did: &str) -> Result<(String, String), String> {
        let name = AgentService::wallet_key_for_did(guest_did).map_err(db_error)?;
        Ok((name, guest_did.to_string()))
    }

    async fn leave_person(&self, tenant_id: &str, keep_data: bool) -> Result<LeaveResult, String> {
        if keep_data {
            return Ok(LeaveResult {
                kept: true,
                removed_perspectives: 0,
                left_shared_perspectives: 0,
            });
        }
        let did = account_did(tenant_id)?;
        let left = delete_tenant_data(did.as_deref()).await?;
        if let Some(did) = did {
            // The account's AI turns end and settle first, and no send is admitted until its
            // rows are gone: a turn could not write its rows once they are deleted.
            let _no_new_turns = crate::ai_sessions::service::cancel_turns_of(&did)
                .await
                .map_err(|e| format!("the AI turns of the tenant did not end: {e:#}"))?;
            let db = crate::db_backend::db_backend();
            db.delete_agent_rows(&did).map_err(db_error)?;
            db.delete_user(&did).map_err(db_error)?;
        }
        Ok(left)
    }

    fn publish_profile(&self, device_did: &str) {
        if let Err(e) = AgentService::init_managed_agent_profile(device_did) {
            log::warn!("the profile of the tenant {device_did} was not stored: {e}");
        }
    }

    fn emit(&self, event: HostEvent) {
        event.publish();
    }
}

/// Whether the identity's log, read now, lists `device_did` as a key in good standing. A log
/// the store could not be read for is `Unknown`, whatever the cache holds: the cached log is
/// older than the read that failed, and the key it lists may have been revoked since (held
/// promotion refuses on `Unknown`; the revocation sweep leaves the tenant as it is). The
/// store's `NotFound` is no outage: with no log cached either, `trusted` finds nothing and the
/// answer is `Unknown` as well.
async fn key_standing_on(
    cache: &crate::identity::cache::KelCache,
    backend: &dyn crate::identity::backend::IdentityBackend,
    did_scid: &str,
    device_did: &str,
) -> KeyStanding {
    match cache.refresh(backend, did_scid).await {
        Ok(_) | Err(CacheError::NotFound) => {}
        Err(_) => return KeyStanding::Unknown,
    }
    let key = match crate::identity::device::multikey_of(device_did) {
        Ok(key) => key,
        Err(_) => return KeyStanding::Gone,
    };
    match cache.trusted(scid_from(did_scid)).await {
        Ok(Some((chain, head))) => {
            let state = chain.state();
            let Some(id) = state.device_key_id_of(&key).cloned() else {
                return KeyStanding::Gone;
            };
            if state.speaks_for_person(&id) && state.key_valid_at(&id, head) {
                KeyStanding::Valid
            } else {
                KeyStanding::Gone
            }
        }
        _ => KeyStanding::Unknown,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::interpretation_test_support::ensure_db_init;
    use crate::types::PerspectiveHandle;

    fn owned_by(name: &str, owners: &[&str]) -> PerspectiveHandle {
        let mut handle = PerspectiveHandle::new_from_name(name.to_string());
        handle.owners = Some(owners.iter().map(|o| o.to_string()).collect());
        crate::db_backend::db_backend()
            .add_perspective(&handle)
            .unwrap();
        handle
    }

    fn owners_of(uuid: &str) -> Option<Vec<String>> {
        crate::db_backend::db_backend()
            .get_all_perspectives()
            .unwrap()
            .into_iter()
            .find(|h| h.uuid == uuid)
            .map(|h| h.owners.unwrap_or_default())
    }

    /// The real standing check: a key the store has revoked is `Gone` while the store answers,
    /// and while it is down a cached log that still lists the key is no verdict (`Unknown`),
    /// not `Valid`.
    #[tokio::test]
    async fn a_store_outage_gives_no_standing_from_the_cached_log() {
        use crate::identity::cache::tests::{accept_signed, in_memory, FakeStore, TestLog};
        use std::sync::atomic::Ordering;

        let mut log = TestLog::new(81);
        let store = FakeStore::new(log.events.clone());
        let cache = in_memory(vec![store.key.multikey()]);
        accept_signed(&cache, &log.events).await;
        let scid = log.scid();
        let device_did = format!(
            "did:key:{}",
            ad4m_identity_core::build::Signer::key(&log.device)
        );

        assert_eq!(
            key_standing_on(&cache, &store, &scid, &device_did).await,
            KeyStanding::Valid
        );

        // The key is revoked on the store; the store then goes down before the next read.
        log.revoke_d1();
        *store.events.lock().unwrap() = log.events.clone();
        store.store_down.store(true, Ordering::SeqCst);
        assert_eq!(
            key_standing_on(&cache, &store, &scid, &device_did).await,
            KeyStanding::Unknown,
            "the cached log still lists the revoked key: no verdict, not Valid"
        );

        store.store_down.store(false, Ordering::SeqCst);
        assert_eq!(
            key_standing_on(&cache, &store, &scid, &device_did).await,
            KeyStanding::Gone
        );
    }

    #[tokio::test]
    async fn leaving_a_shared_perspective_keeps_an_owner_added_since_the_list_was_read() {
        ensure_db_init();
        let read = owned_by("shared-late", &["did:key:leaver-l1", "did:key:other-l1"]);
        // An owner joins after `read` was taken.
        let mut now = read.clone();
        now.owners = Some(vec![
            "did:key:leaver-l1".into(),
            "did:key:other-l1".into(),
            "did:key:late-l1".into(),
        ]);
        crate::db_backend::db_backend()
            .update_perspective(&now)
            .unwrap();
        assert_eq!(
            leave_owner(&read.uuid, "did:key:leaver-l1").await.unwrap(),
            crate::db::OwnerLeave::Left
        );
        assert_eq!(
            owners_of(&read.uuid),
            Some(vec![
                "did:key:other-l1".to_string(),
                "did:key:late-l1".to_string()
            ])
        );
    }

    /// A sole owner whose list entry was read when others still owned the perspective: the others
    /// have left since. The leave decides on the owners as they are now, so it is the last owner
    /// out and nothing is written (the owners are never empty); the caller deletes.
    #[tokio::test]
    async fn a_leave_decides_on_the_owners_at_the_write_not_on_an_earlier_list() {
        ensure_db_init();
        let read = owned_by("shared-stale", &["did:key:me-l3", "did:key:gone-l3"]);
        let mut now = read.clone();
        now.owners = Some(vec!["did:key:me-l3".into()]);
        crate::db_backend::db_backend()
            .update_perspective(&now)
            .unwrap();
        assert_eq!(
            leave_owner(&read.uuid, "did:key:me-l3").await.unwrap(),
            crate::db::OwnerLeave::Last
        );
        assert_eq!(owners_of(&read.uuid), Some(vec!["did:key:me-l3".into()]));
        assert_eq!(
            leave_owner(&read.uuid, "did:key:stranger-l3")
                .await
                .unwrap(),
            crate::db::OwnerLeave::NotOwner
        );
    }

    /// Two tenants that leave one perspective at once: exactly one is the last owner out, and the
    /// owners are never empty in between.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn of_two_owners_leaving_at_once_exactly_one_is_the_last() {
        ensure_db_init();
        let read = owned_by("shared-race", &["did:key:first-l4", "did:key:second-l4"]);
        let (uuid_a, uuid_b) = (read.uuid.clone(), read.uuid.clone());
        let a = tokio::spawn(async move { leave_owner(&uuid_a, "did:key:first-l4").await });
        let b = tokio::spawn(async move { leave_owner(&uuid_b, "did:key:second-l4").await });
        let (a, b) = (a.await.unwrap().unwrap(), b.await.unwrap().unwrap());
        let lasts = [a, b]
            .iter()
            .filter(|v| **v == crate::db::OwnerLeave::Last)
            .count();
        assert_eq!(lasts, 1, "{a:?} {b:?}");
        assert_eq!(owners_of(&read.uuid).unwrap().len(), 1);
    }

    /// A perspective with a loaded instance decides under the instance's lock: the owners go one
    /// at a time, and of two that leave at once exactly one is the last, with the owners never
    /// emptied.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn a_loaded_perspective_decides_the_owner_leave_under_its_lock() {
        use crate::db::OwnerLeave;
        ensure_db_init();
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let mut handle = PerspectiveHandle::new_from_name("loaded-leave".into());
        handle.owners = Some(vec!["did:key:one-l5".into(), "did:key:two-l5".into()]);
        crate::perspectives::add_perspective(handle.clone(), None)
            .await
            .unwrap();
        assert!(crate::perspectives::get_perspective(&handle.uuid).is_some());
        assert_eq!(
            leave_owner(&handle.uuid, "did:key:stranger-l5")
                .await
                .unwrap(),
            OwnerLeave::NotOwner
        );
        let (uuid_a, uuid_b) = (handle.uuid.clone(), handle.uuid.clone());
        let a = tokio::spawn(async move { leave_owner(&uuid_a, "did:key:one-l5").await });
        let b = tokio::spawn(async move { leave_owner(&uuid_b, "did:key:two-l5").await });
        let verdicts = [a.await.unwrap().unwrap(), b.await.unwrap().unwrap()];
        assert_eq!(
            verdicts.iter().filter(|v| **v == OwnerLeave::Last).count(),
            1,
            "{verdicts:?}"
        );
        assert_eq!(owners_of(&handle.uuid).unwrap().len(), 1);
        crate::perspectives::remove_perspective(&handle.uuid).await;
    }

    /// The owners go one at a time; the last one out finds itself the only owner.
    #[tokio::test]
    async fn the_last_owner_to_leave_a_shared_perspective_is_told_none_is_left() {
        ensure_db_init();
        let read = owned_by("shared-last", &["did:key:first-l2", "did:key:second-l2"]);
        assert_eq!(
            leave_owner(&read.uuid, "did:key:first-l2").await.unwrap(),
            crate::db::OwnerLeave::Left
        );
        assert_eq!(
            owners_of(&read.uuid),
            Some(vec!["did:key:second-l2".into()])
        );
        assert_eq!(
            leave_owner(&read.uuid, "did:key:second-l2").await.unwrap(),
            crate::db::OwnerLeave::Last
        );
        assert_eq!(
            owners_of(&read.uuid),
            Some(vec!["did:key:second-l2".into()])
        );
    }

    /// A tenant's record `tenant` with the device `did`, its `users` account, and three
    /// perspectives: its own, one it shares with `other`, and one of `other` alone.
    fn tenant_with_data(
        tenant: &str,
        did: &str,
        other: &str,
    ) -> (PerspectiveHandle, PerspectiveHandle, PerspectiveHandle) {
        ensure_db_init();
        crate::perspectives::set_opened(true);
        let db = crate::db_backend::db_backend();
        db.add_user(did, None, None).unwrap();
        db.insert_tenant(&crate::db::TenantRow {
            id: tenant.into(),
            did_scid: format!("did:scid:coasys:1:{tenant}"),
            device_key_name: None,
            device_did: Some(did.into()),
            state: "detached".into(),
            joined_via: "{\"kind\":\"anyone\"}".into(),
            created_at: 1,
            activated_at: Some(1),
            detached_at: Some(2),
            pending_expires_at: None,
            moving_to: None,
        })
        .unwrap();
        (
            owned_by("sole", &[did]),
            owned_by("shared", &[did, other]),
            owned_by("theirs", &[other]),
        )
    }

    #[tokio::test]
    async fn leave_with_delete_removes_sole_perspectives_and_leaves_shared_ones() {
        let (sole, shared, theirs) = tenant_with_data(
            "leave-delete",
            "did:key:leave-delete",
            "did:key:leave-delete-other",
        );
        let (did, other) = ("did:key:leave-delete", "did:key:leave-delete-other");
        let db = crate::db_backend::db_backend();
        for owner in [did, other] {
            db.add_task(
                "t".into(),
                "m".into(),
                "p".into(),
                vec![],
                None,
                Some(owner),
            )
            .unwrap();
            db.create_ai_session(&crate::ai_sessions::types::AiSession {
                id: format!("session-of-{owner}"),
                owner_did: Some(owner.into()),
                title: "t".into(),
                model: None,
                default_perspective: None,
                library_perspective: None,
                capabilities: vec![],
                created_at: "2026-01-01T00:00:00Z".into(),
                updated_at: "2026-01-01T00:00:00Z".into(),
            })
            .unwrap();
        }
        let left = LiveEnv.leave_person("leave-delete", false).await.unwrap();
        assert!(db.get_tasks_owned_by(Some(did)).unwrap().is_empty());
        assert!(db.list_ai_sessions(Some(did)).unwrap().is_empty());
        assert_eq!(db.get_tasks_owned_by(Some(other)).unwrap().len(), 1);
        assert_eq!(db.list_ai_sessions(Some(other)).unwrap().len(), 1);
        assert_eq!(
            left,
            LeaveResult {
                kept: false,
                removed_perspectives: 1,
                left_shared_perspectives: 1,
            }
        );
        assert_eq!(owners_of(&sole.uuid), None);
        assert_eq!(
            owners_of(&shared.uuid),
            Some(vec!["did:key:leave-delete-other".to_string()])
        );
        assert_eq!(
            owners_of(&theirs.uuid),
            Some(vec!["did:key:leave-delete-other".to_string()])
        );
        assert!(crate::db_backend::db_backend()
            .get_user_by_did("did:key:leave-delete")
            .unwrap()
            .is_none());
    }

    #[tokio::test]
    async fn leave_with_keep_deletes_nothing() {
        let (sole, shared, _) = tenant_with_data(
            "leave-keep",
            "did:key:leave-keep",
            "did:key:leave-keep-other",
        );
        let left = LiveEnv.leave_person("leave-keep", true).await.unwrap();
        assert_eq!(
            left,
            LeaveResult {
                kept: true,
                removed_perspectives: 0,
                left_shared_perspectives: 0,
            }
        );
        assert_eq!(
            owners_of(&sole.uuid),
            Some(vec!["did:key:leave-keep".to_string()])
        );
        assert_eq!(
            owners_of(&shared.uuid),
            Some(vec![
                "did:key:leave-keep".to_string(),
                "did:key:leave-keep-other".to_string()
            ])
        );
        assert!(crate::db_backend::db_backend()
            .get_user_by_did("did:key:leave-keep")
            .unwrap()
            .is_some());
    }

    /// A rejoin after `leave(keep_data)` gives the tenant a new device DID; the kept task and
    /// AI session answer to it, so listings and the ownership guards still find them.
    #[tokio::test]
    async fn a_rejoin_after_keep_data_moves_the_tasks_and_ai_sessions_to_the_new_did() {
        let (old, new) = ("did:key:rejoin-old", "did:key:rejoin-new");
        tenant_with_data("rejoin-keep", old, "did:key:rejoin-other");
        let db = crate::db_backend::db_backend();
        let task = db
            .add_task("t".into(), "m".into(), "p".into(), vec![], None, Some(old))
            .unwrap();
        db.create_ai_session(&crate::ai_sessions::types::AiSession {
            id: "rejoin-session".into(),
            owner_did: Some(old.into()),
            title: "kept".into(),
            model: None,
            default_perspective: None,
            library_perspective: None,
            capabilities: vec![],
            created_at: "2026-01-01T00:00:00Z".into(),
            updated_at: "2026-01-01T00:00:00Z".into(),
        })
        .unwrap();
        LiveEnv.leave_person("rejoin-keep", true).await.unwrap();

        let failed = crate::identity::rekey::move_from_retired(&[old.to_string()], new).await;
        assert!(failed.is_empty(), "{failed:?}");

        assert_eq!(db.get_task_owner(&task).unwrap(), Some(Some(new.into())));
        assert!(db
            .get_ai_session(Some(new), "rejoin-session")
            .unwrap()
            .is_some());
        assert!(db
            .get_ai_session(Some(old), "rejoin-session")
            .unwrap()
            .is_none());
    }

    #[tokio::test]
    async fn undo_first_join_deletes_the_key_the_tenant_data_and_the_account() {
        ensure_db_init();
        AgentService::init_global_test_instance();
        let wallet = crate::wallet::wallet_backend();
        let did = wallet.generate_keypair_named_by_did().unwrap();
        let (sole, _, _) = tenant_with_data("undo-join", &did, "did:key:undo-other");
        let name = AgentService::wallet_key_for_did(&did).unwrap();
        LiveEnv
            .undo_first_join("undo-join", Some((&did, &name)))
            .await
            .unwrap();
        assert_eq!(owners_of(&sole.uuid), None);
        assert!(
            wallet.get_secret_key(&did).is_none(),
            "the key outlived the undo"
        );
        assert!(crate::db_backend::db_backend()
            .get_user_by_did(&did)
            .unwrap()
            .is_none());
    }

    /// An account is keyed by its device DID: a join that stopped before its device was
    /// recorded names none, so the undo touches no account.
    #[tokio::test]
    async fn undo_of_a_join_with_no_recorded_device_touches_no_account() {
        crate::test_utils::setup_wallet();
        let (sole, _, _) =
            tenant_with_data("undo-nodev", "did:key:undo-nodev", "did:key:undo-other");
        LiveEnv.undo_first_join("undo-nodev", None).await.unwrap();
        assert!(owners_of(&sole.uuid).is_some());
        assert!(crate::db_backend::db_backend()
            .get_user_by_did("did:key:undo-nodev")
            .unwrap()
            .is_some());
    }

    /// A rejoin gives the kept account (its credits, its tasks) the new key, and the account
    /// of the old key is gone.
    #[tokio::test]
    async fn a_rejoin_moves_the_account_to_the_new_key() {
        ensure_db_init();
        crate::perspectives::set_opened(true);
        AgentService::init_global_test_instance();
        let db = crate::db_backend::db_backend();
        let old = "did:key:rejoin-acct-old";
        db.add_user(old, None, None).unwrap();
        db.set_agent_credits(old, 7.5).unwrap();

        let (_, new) = LiveEnv.make_device("t-rejoin-acct").await.unwrap();
        // The key alone: nothing moves before the offer is claimed.
        assert!(db.get_user_by_did(old).unwrap().is_some());
        assert!(db.get_user_by_did(&new).unwrap().is_none());
        LiveEnv.move_kept_account(old, &new).await.unwrap();

        assert_ne!(new, old);
        assert!(db.get_user_by_did(old).unwrap().is_none());
        assert!(db.get_user_by_did(&new).unwrap().is_some());
        assert_eq!(db.get_agent_credits(&new).unwrap(), 7.5);
    }

    /// The host a rejoin runs against: the real keys and accounts (`LiveEnv`), a store that knows
    /// every identity and a claim that always succeeds.
    struct RejoinEnv;

    #[async_trait]
    impl HostEnv for RejoinEnv {
        fn now(&self) -> u64 {
            1_000
        }
        fn multi_user(&self) -> bool {
            true
        }
        async fn log_known(&self, _did_scid: &str) -> Result<(), HostRefusal> {
            Ok(())
        }
        async fn make_device(&self, tenant_id: &str) -> Result<(String, String), String> {
            LiveEnv.make_device(tenant_id).await
        }
        fn make_account(&self, device_did: &str) -> Result<(), String> {
            LiveEnv.make_account(device_did)
        }
        async fn move_kept_account(&self, previous_did: &str, did: &str) -> Result<(), String> {
            LiveEnv.move_kept_account(previous_did, did).await
        }
        fn holds_account(&self, did: &str) -> Result<bool, String> {
            LiveEnv.holds_account(did)
        }
        async fn claim(&self, _device_did: &str, _offer: &str) -> Result<ClaimFacts, HostRefusal> {
            Ok(ClaimFacts {
                is_node: true,
                expires: 1_300,
            })
        }
        async fn key_standing(&self, _did_scid: &str, _device_did: &str) -> KeyStanding {
            KeyStanding::Unknown
        }
        fn bind_device(&self, _device_did: &str, _did_scid: &str, _now: u64) -> Result<(), String> {
            Ok(())
        }
        fn unbind_device(&self, _device_did: &str) -> Result<(), String> {
            Ok(())
        }
        fn end_device(&self, device_did: &str, key_name: &str) -> Result<(), String> {
            LiveEnv.end_device(device_did, key_name)
        }
        async fn undo_first_join(
            &self,
            tenant_id: &str,
            device: Option<(&str, &str)>,
        ) -> Result<(), String> {
            LiveEnv.undo_first_join(tenant_id, device).await
        }
        fn guest_device(&self, guest_did: &str) -> Result<(String, String), String> {
            LiveEnv.guest_device(guest_did)
        }
        async fn leave_person(
            &self,
            tenant_id: &str,
            keep_data: bool,
        ) -> Result<LeaveResult, String> {
            LiveEnv.leave_person(tenant_id, keep_data).await
        }
        fn publish_profile(&self, _device_did: &str) {}
        fn emit(&self, _event: HostEvent) {}
    }

    /// A rejoin with kept data whose final AI sweep fails answers an error and leaves the
    /// account and the sessions with the key the record names; the retried join then finds the
    /// account (its credits) and moves it and the sessions to the new key.
    #[tokio::test]
    async fn a_rejoin_whose_final_sweep_fails_keeps_the_account_for_the_retry() {
        use crate::hosting::policy::{self, HostPolicyPatch, SignupPolicy};
        use crate::hosting::tenants::{join, JoinRequest, RateLimiter};
        ensure_db_init();
        crate::perspectives::set_opened(true);
        AgentService::init_global_test_instance();
        let db = crate::db_backend::db_backend();
        crate::db::Ad4mDb::with_global_instance(|db| db.clear_hosting_for_test().unwrap());
        policy::set(HostPolicyPatch {
            signup: Some(SignupPolicy::Anyone),
            max_tenants: Some(0),
            ..Default::default()
        })
        .unwrap();

        let scid = ad4m_hash_chain::hash_bytes(b"rejoin-flow");
        let old = "did:key:rejoin-flow-old";
        db.add_user(old, None, None).unwrap();
        db.set_agent_credits(old, 7.5).unwrap();
        db.create_ai_session(&crate::ai_sessions::types::AiSession {
            id: "rejoin-flow-session".into(),
            owner_did: Some(old.into()),
            title: "kept".into(),
            model: None,
            default_perspective: None,
            library_perspective: None,
            capabilities: vec![],
            created_at: "2026-01-01T00:00:00Z".into(),
            updated_at: "2026-01-01T00:00:00Z".into(),
        })
        .unwrap();
        db.insert_tenant(&crate::db::TenantRow {
            id: "t-rejoin-flow".into(),
            did_scid: ad4m_identity_core::did_of(&scid),
            device_key_name: None,
            device_did: Some(old.into()),
            state: "detached".into(),
            joined_via: "{\"kind\":\"anyone\"}".into(),
            created_at: 1,
            activated_at: Some(1),
            detached_at: Some(2),
            pending_expires_at: None,
            moving_to: None,
        })
        .unwrap();
        let request = || JoinRequest {
            did_scid: ad4m_identity_core::did_of(&scid),
            offer: ad4m_identity_core::link::OfferString {
                store: "https://store.test".into(),
                scid: scid.clone(),
                offer_id: bs58::encode([5u8; 16]).into_string(),
                s: bs58::encode([7u8; 32]).into_string(),
            }
            .encode(),
            invite_secret: None,
            join_handle: None,
            entitlement: None,
        };
        let limiter = RateLimiter::new(1000, 3600);

        crate::ai_sessions::store::FAILING_SWEEPS.store(1, std::sync::atomic::Ordering::SeqCst);
        assert!(join(&RejoinEnv, &limiter, "10.0.0.1", request(), None)
            .await
            .is_err());
        assert_eq!(db.get_agent_credits(old).unwrap(), 7.5, "the account stays");
        assert!(db
            .get_ai_session(Some(old), "rejoin-flow-session")
            .unwrap()
            .is_some());

        let joined = join(&RejoinEnv, &limiter, "10.0.0.1", request(), None)
            .await
            .unwrap();
        let new = joined.device_did;
        assert_ne!(new, old);
        assert!(db.get_user_by_did(old).unwrap().is_none());
        assert_eq!(db.get_agent_credits(&new).unwrap(), 7.5);
        assert!(db
            .get_ai_session(Some(&new), "rejoin-flow-session")
            .unwrap()
            .is_some());
        assert!(db
            .get_ai_session(Some(old), "rejoin-flow-session")
            .unwrap()
            .is_none());
    }

    /// A tenant that turns active gets the empty profile of a managed agent stored (a read of
    /// the agent fails without one) and published; a profile it already has is kept.
    #[tokio::test]
    async fn an_active_tenant_gets_a_stored_profile_for_the_agent_language() {
        ensure_db_init();
        AgentService::init_global_test_instance();
        let (_, did) = LiveEnv.make_device("t-profile").await.unwrap();
        LiveEnv.make_account(&did).unwrap();
        assert!(AgentService::load_managed_agent_profile(&did)
            .unwrap()
            .is_none());
        LiveEnv.publish_profile(&did);
        let stored = AgentService::load_managed_agent_profile(&did)
            .unwrap()
            .expect("the profile is stored");
        assert_eq!(stored.did, did);
        assert!(stored.perspective.is_some_and(|p| p.links.is_empty()));

        let named = crate::types::domain::Agent {
            did: did.clone(),
            direct_message_language: Some("lang://dm".into()),
            perspective: None,
        };
        AgentService::store_managed_agent_profile(&did, &named).unwrap();
        LiveEnv.publish_profile(&did);
        let kept = AgentService::load_managed_agent_profile(&did)
            .unwrap()
            .unwrap();
        assert_eq!(kept.direct_message_language.as_deref(), Some("lang://dm"));
    }

    /// A first join makes the account of the new key, with no email and no password.
    #[tokio::test]
    async fn a_first_join_makes_an_account_keyed_by_the_new_key() {
        ensure_db_init();
        AgentService::init_global_test_instance();
        let (_, did) = LiveEnv.make_device("t-first-acct").await.unwrap();
        // The key alone has no account: the join records the key before it makes one.
        assert!(crate::db_backend::db_backend()
            .get_user_by_did(&did)
            .unwrap()
            .is_none());
        LiveEnv.make_account(&did).unwrap();
        let user = crate::db_backend::db_backend()
            .get_user_by_did(&did)
            .unwrap()
            .expect("the account exists");
        assert_eq!(user.email, None);
    }

    fn stop_updates_of(table: &str, trigger: &str) {
        crate::db::Ad4mDb::with_global_instance(|db| {
            db.exec_for_test(&format!(
                "CREATE TRIGGER {trigger} BEFORE UPDATE ON {table}
                 BEGIN SELECT RAISE(ABORT, 'injected failure'); END;"
            ))
            .unwrap()
        });
    }

    fn drop_trigger(trigger: &str) {
        crate::db::Ad4mDb::with_global_instance(|db| {
            db.exec_for_test(&format!("DROP TRIGGER {trigger};"))
                .unwrap()
        });
    }

    /// A move that stops after the notifications moved to the new key (the tasks do not) leaves
    /// the data in two places; running the move again, in either direction, finishes it or
    /// puts it back, and the account follows.
    #[tokio::test]
    async fn a_move_that_stops_after_one_ownership_moved_is_finished_or_reversed_by_running_it_again(
    ) {
        ensure_db_init();
        crate::perspectives::set_opened(true);
        AgentService::init_global_test_instance();
        let db = crate::db_backend::db_backend();
        let (old, new) = ("did:key:partial-old", "did:key:partial-new");
        db.add_user(old, None, None).unwrap();
        db.set_agent_credits(old, 3.0).unwrap();
        db.add_notification(
            crate::types::domain::NotificationInput {
                description: "kept".into(),
                app_name: "app".into(),
                app_url: "https://app.test".into(),
                app_icon_path: String::new(),
                trigger: "SELECT ?source ?target WHERE { ?source <test://notify> ?target }".into(),
                perspective_ids: vec![],
                webhook_url: "https://webhook.test".into(),
                webhook_auth: "x".into(),
            },
            old,
            true,
        )
        .unwrap();
        let task = db
            .add_task("t".into(), "m".into(), "p".into(), vec![], None, Some(old))
            .unwrap();

        stop_updates_of("tasks", "stop_task_move");
        let err = LiveEnv.move_kept_account(old, new).await.unwrap_err();
        assert!(err.contains("did not move"), "{err}");
        assert_eq!(db.get_notifications_for_owner(new).unwrap().len(), 1);
        assert_eq!(db.get_task_owner(&task).unwrap(), Some(Some(old.into())));

        // The move back puts the part that moved back.
        LiveEnv.move_kept_account(new, old).await.unwrap();
        assert_eq!(db.get_notifications_for_owner(old).unwrap().len(), 1);
        assert!(db.get_notifications_for_owner(new).unwrap().is_empty());
        assert!(db.get_user_by_did(new).unwrap().is_none());
        assert_eq!(db.get_agent_credits(old).unwrap(), 3.0);

        // The move forward, once what stopped it is gone, runs to the end.
        drop_trigger("stop_task_move");
        LiveEnv.move_kept_account(old, new).await.unwrap();
        assert_eq!(db.get_task_owner(&task).unwrap(), Some(Some(new.into())));
        assert_eq!(db.get_notifications_for_owner(new).unwrap().len(), 1);
        assert_eq!(db.get_agent_credits(new).unwrap(), 3.0);
        assert!(db.get_user_by_did(old).unwrap().is_none());
        // And running it once more moves nothing and fails nothing.
        LiveEnv.move_kept_account(old, new).await.unwrap();
    }

    /// A perspective the start-up did not open has no instance to guard its owners: a delete
    /// that reaches it fails, with the account and the perspective untouched, and the retry
    /// after it opened deletes.
    #[tokio::test]
    async fn a_leave_fails_for_a_perspective_that_did_not_open_and_the_retry_deletes() {
        let (sole, _, _) = tenant_with_data(
            "leave-unopened",
            "did:key:leave-unopened",
            "did:key:leave-unopened-other",
        );
        crate::perspectives::note_open(&sole.uuid, false);
        let failed = LiveEnv.leave_person("leave-unopened", false).await;
        assert!(failed.is_err(), "the perspective is not counted as handled");
        assert_eq!(
            owners_of(&sole.uuid),
            Some(vec!["did:key:leave-unopened".to_string()])
        );
        assert!(crate::db_backend::db_backend()
            .get_user_by_did("did:key:leave-unopened")
            .unwrap()
            .is_some());

        crate::perspectives::note_open(&sole.uuid, true);
        let left = LiveEnv.leave_person("leave-unopened", false).await.unwrap();
        assert_eq!(left.removed_perspectives, 1);
        assert_eq!(owners_of(&sole.uuid), None);
    }

    /// A rejoin's move enumerates loaded perspectives only: while a perspective of the old key
    /// did not open at start-up, the move fails and moves nothing, as the delete does, and it
    /// runs through once the perspective opens.
    #[tokio::test]
    async fn a_move_fails_while_a_perspective_of_the_old_key_did_not_open() {
        let (sole, _, _) = tenant_with_data(
            "move-unopened",
            "did:key:move-unopened-old",
            "did:key:move-unopened-other",
        );
        let db = crate::db_backend::db_backend();
        crate::perspectives::note_open(&sole.uuid, false);
        let failed = LiveEnv
            .move_kept_account("did:key:move-unopened-old", "did:key:move-unopened-new")
            .await;
        assert!(failed.is_err(), "the move does not report done");
        assert!(db
            .get_user_by_did("did:key:move-unopened-old")
            .unwrap()
            .is_some());
        assert!(db
            .get_user_by_did("did:key:move-unopened-new")
            .unwrap()
            .is_none());
        assert_eq!(
            owners_of(&sole.uuid),
            Some(vec!["did:key:move-unopened-old".to_string()])
        );

        crate::perspectives::note_open(&sole.uuid, true);
        LiveEnv
            .move_kept_account("did:key:move-unopened-old", "did:key:move-unopened-new")
            .await
            .unwrap();
        assert!(db
            .get_user_by_did("did:key:move-unopened-new")
            .unwrap()
            .is_some());
    }

    /// A perspective still opening has no instance and is not marked failed: a move or a delete
    /// waits for the start-up barrier, so it does not pass the perspective by.
    #[tokio::test]
    async fn a_move_and_a_delete_wait_for_the_start_up_to_open_the_perspectives() {
        use futures::FutureExt;
        let (sole, _, _) = tenant_with_data(
            "wait-open",
            "did:key:wait-open-old",
            "did:key:wait-open-other",
        );
        let db = crate::db_backend::db_backend();
        crate::perspectives::set_opened(false);
        let mut moving =
            Box::pin(LiveEnv.move_kept_account("did:key:wait-open-old", "did:key:wait-open-new"));
        assert!(moving.as_mut().now_or_never().is_none());
        let mut leaving = Box::pin(delete_tenant_data(Some("did:key:wait-open-old")));
        assert!(leaving.as_mut().now_or_never().is_none());
        assert!(db
            .get_user_by_did("did:key:wait-open-new")
            .unwrap()
            .is_none());
        assert_eq!(
            owners_of(&sole.uuid),
            Some(vec!["did:key:wait-open-old".to_string()])
        );

        crate::perspectives::set_opened(true);
        moving.await.unwrap();
        assert!(db
            .get_user_by_did("did:key:wait-open-new")
            .unwrap()
            .is_some());
    }

    /// A delete whose last step fails removes nothing of the perspective and keeps the owner on
    /// it, so the leave that comes again (the sweep of a `leaving_delete` record) finds it and
    /// deletes it.
    #[tokio::test]
    async fn a_perspective_delete_that_fails_keeps_its_rows_and_owner_for_the_retry() {
        let (sole, _, _) = tenant_with_data(
            "leave-retry",
            "did:key:leave-retry",
            "did:key:leave-retry-other",
        );
        let db = crate::db_backend::db_backend();
        crate::db::Ad4mDb::with_global_instance(|d| {
            d.exec_for_test(&format!(
                "INSERT INTO link (perspective, source, predicate, target, author, timestamp, signature, key, status)
                 VALUES ('{}', 's', 'p', 't', 'a', 'ts', 'sig', 'k', 'shared')",
                sole.uuid
            ))
            .unwrap()
        });
        crate::db::Ad4mDb::with_global_instance(|d| {
            d.exec_for_test(
                "CREATE TRIGGER stop_handle_delete BEFORE DELETE ON perspective_handle
                 BEGIN SELECT RAISE(ABORT, 'injected failure'); END;",
            )
            .unwrap()
        });
        assert!(LiveEnv.leave_person("leave-retry", false).await.is_err());
        assert!(
            db.link_bytes(&sole.uuid).unwrap() > 0,
            "the links stay with the handle that was not deleted"
        );
        assert_eq!(
            owners_of(&sole.uuid),
            Some(vec!["did:key:leave-retry".to_string()]),
            "the owner stays, so the retry knows whose it is"
        );

        crate::db::Ad4mDb::with_global_instance(|d| {
            d.exec_for_test("DROP TRIGGER stop_handle_delete;").unwrap()
        });
        let left = LiveEnv.leave_person("leave-retry", false).await.unwrap();
        assert_eq!(left.removed_perspectives, 1);
        assert_eq!(owners_of(&sole.uuid), None);
        assert_eq!(db.link_bytes(&sole.uuid).unwrap(), 0);
    }

    /// A key that an earlier run of the teardown already destroyed counts as ended, so a
    /// leave that stopped after the key went is finished by the retry.
    #[test]
    fn ending_a_device_whose_key_is_already_gone_is_done() {
        ensure_db_init();
        AgentService::init_global_test_instance();
        let wallet = crate::wallet::wallet_backend();
        let did = wallet.generate_keypair_named_by_did().unwrap();
        LiveEnv.end_device(&did, &did).unwrap();
        assert!(!wallet.key_exists(&did));
        LiveEnv.end_device(&did, &did).unwrap();
    }

    /// A wallet that cannot be saved fails the key's end, so the leave stays to be tried again;
    /// the retry, with the key already gone from memory, saves and finishes.
    #[test]
    fn ending_a_device_whose_wallet_cannot_be_saved_fails_then_the_retry_saves() {
        ensure_db_init();
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(dir.path().join("ad4m")).unwrap();
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        AgentService::init_global_instance(dir.path().to_string_lossy().into_owned());
        AgentService::with_mutable_global_instance(|svc| {
            svc.create_new_keys();
            svc.passphrase = Some("p".into());
            svc.store_agent_profile();
            svc.save("p".into());
        });
        let wallet = crate::wallet::wallet_backend();
        let did = wallet.generate_keypair_named_by_did().unwrap();
        // A folder where the agent file is: the save cannot replace it.
        let agent_file = dir.path().join("ad4m/agent.json");
        std::fs::remove_file(&agent_file).unwrap();
        std::fs::create_dir(&agent_file).unwrap();

        assert!(
            LiveEnv.end_device(&did, &did).is_err(),
            "a failed save fails the end"
        );
        assert!(!wallet.key_exists(&did));

        std::fs::remove_dir(&agent_file).unwrap();
        LiveEnv.end_device(&did, &did).unwrap();
        assert!(agent_file.is_file(), "the retry saved the wallet");
    }

    /// A locked wallet shows no key: ending a device then fails, so the leave is tried again,
    /// instead of counting the key as gone.
    #[test]
    fn ending_a_device_in_a_locked_wallet_fails() {
        ensure_db_init();
        AgentService::init_global_test_instance();
        let wallet = crate::wallet::wallet_backend();
        let did = wallet.generate_keypair_named_by_did().unwrap();
        wallet.lock("pw");
        let ended = LiveEnv.end_device(&did, &did);
        wallet.unlock("pw").unwrap();
        assert!(ended.is_err(), "a locked wallet is not a gone key");
        assert!(wallet.key_exists(&did));
    }

    /// A locked wallet cannot end the key: the undo fails and keeps the account, so a later
    /// try can still find the key.
    #[tokio::test]
    async fn undo_of_a_join_fails_while_the_wallet_is_locked() {
        ensure_db_init();
        AgentService::init_global_test_instance();
        let wallet = crate::wallet::wallet_backend();
        let did = wallet.generate_keypair_named_by_did().unwrap();
        tenant_with_data("undo-locked", &did, "did:key:undo-other");
        wallet.lock("pw");
        let undone = LiveEnv
            .undo_first_join("undo-locked", Some((&did, &did)))
            .await;
        wallet.unlock("pw").unwrap();
        assert!(undone.is_err());
        assert!(crate::db_backend::db_backend()
            .get_user_by_did(&did)
            .unwrap()
            .is_some());
        assert!(wallet.key_exists(&did), "the key stays");
    }
}
