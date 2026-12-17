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

/// A password hash nobody can match: a tenant logs in with its key, never a password.
fn unusable_password_hash() -> String {
    let mut bytes = [0u8; 32];
    rand::RngCore::fill_bytes(&mut rand::thread_rng(), &mut bytes);
    format!("!{}", bs58::encode(bytes).into_string())
}

/// Deletes the data of the tenant `tenant_id`: every perspective it solely owns (files and
/// store rows, as `perspectives::remove_perspective` does), and its name out of the owners
/// of every perspective it shares. The caller has ended the tenant's sessions first, so no
/// write of the tenant runs meanwhile.
async fn delete_tenant_data(tenant_id: &str) -> Result<LeaveResult, String> {
    let db = crate::db_backend::db_backend();
    let mut left = LeaveResult {
        kept: false,
        removed_perspectives: 0,
        left_shared_perspectives: 0,
    };
    let Some(did) = db
        .get_user(tenant_id)
        .ok()
        .map(|user| user.did)
        .filter(|did| !did.is_empty())
    else {
        return Ok(left);
    };
    for handle in db.get_all_perspectives().map_err(db_error)? {
        let owners = handle.owners.clone().unwrap_or_default();
        if !owners.contains(&did) {
            continue;
        }
        let others: Vec<String> = owners.into_iter().filter(|o| *o != did).collect();
        if others.is_empty() {
            crate::perspectives::remove_perspective(&handle.uuid).await;
            left.removed_perspectives += 1;
        } else {
            leave_shared(&handle, others).await?;
            left.left_shared_perspectives += 1;
        }
    }
    Ok(left)
}

/// Takes the tenant out of the owners of a perspective that keeps `others`.
async fn leave_shared(
    handle: &crate::types::PerspectiveHandle,
    others: Vec<String>,
) -> Result<(), String> {
    if crate::perspectives::get_perspective(&handle.uuid).is_some() {
        crate::perspectives::update_perspective_with(&handle.uuid, |h| {
            h.owners = Some(others);
        })
        .await
        .map(|_| ())
    } else {
        let mut handle = handle.clone();
        handle.owners = Some(others);
        crate::db_backend::db_backend()
            .update_perspective(&handle)
            .map_err(db_error)
    }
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

    async fn make_device(
        &self,
        tenant_id: &str,
        first_join: bool,
    ) -> Result<(String, String), String> {
        crate::user_management::check_executor_unlocked()?;
        let did = AgentService::create_managed_agent_key(tenant_id)
            .map_err(|e| format!("Failed to create the tenant's key: {e}"))?;
        save_wallet()?;
        let name = AgentService::wallet_key_for_did(&did).map_err(db_error)?;
        let db = crate::db_backend::db_backend();
        if first_join {
            db.add_user_prehashed(tenant_id, &did, &unusable_password_hash())
                .map_err(db_error)?;
        } else {
            // A rejoin: the kept data is owned by the key the tenant had. The new key takes
            // its perspectives, notifications, flow bookkeeping, tasks, AI sessions and billing
            // rows over, as a re-key does.
            let previous = db
                .get_user(tenant_id)
                .map(|user| user.did)
                .ok()
                .filter(|old| !old.is_empty() && *old != did);
            db.set_user_did(tenant_id, &did).map_err(db_error)?;
            if let Some(old) = previous {
                let failed = crate::identity::rekey::move_from_retired(&[old], &did).await;
                if !failed.is_empty() {
                    return Err(format!(
                        "the kept data did not move to the new key: {}",
                        failed.join("; ")
                    ));
                }
            }
        }
        Ok((name, did))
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
        let _ = service
            .cache
            .refresh(service.backend.as_ref(), did_scid)
            .await;
        let key = match crate::identity::device::multikey_of(device_did) {
            Ok(key) => key,
            Err(_) => return KeyStanding::Gone,
        };
        match service.cache.trusted(scid_from(did_scid)).await {
            Ok(Some((chain, head))) => {
                let state = chain.state();
                let Some(id) = state.device_key_id_of(&key).cloned() else {
                    return KeyStanding::Gone;
                };
                if !state.is_bot(&id) && state.key_valid_at(&id, head) {
                    KeyStanding::Valid
                } else {
                    KeyStanding::Gone
                }
            }
            _ => KeyStanding::Unknown,
        }
    }

    fn bind_device(&self, device_did: &str, did_scid: &str, now: u64) -> Result<(), String> {
        crate::db_backend::db_backend()
            // The binding is keyed by the bare scid, as key logins and `agents_of_identity` read it.
            .set_agent_identity(device_did, scid_from(did_scid), now)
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
        tenant_id: &str,
        device: Option<(&str, &str)>,
    ) -> Result<(), String> {
        match device {
            Some((did, name)) => self.end_device(did, name)?,
            // A join that stopped before its device was recorded may still have made the
            // person's key: end the key of the person's row, if one exists.
            None => {
                if let Ok(user) = crate::db_backend::db_backend().get_user(tenant_id) {
                    match AgentService::wallet_key_for_did(&user.did) {
                        Ok(name) => self.end_device(&user.did, &name)?,
                        // A locked wallet cannot name the key: the row stays, for a later try.
                        Err(_) if !crate::wallet::wallet_backend().is_unlocked() => {
                            return Err("the wallet is locked".into());
                        }
                        Err(_) => {}
                    }
                }
            }
        }
        delete_tenant_data(tenant_id).await?;
        crate::db_backend::db_backend()
            .delete_user(tenant_id)
            .map_err(db_error)?;
        Ok(())
    }

    fn guest_device(&self, username: &str) -> Result<(String, String), String> {
        let user = crate::db_backend::db_backend()
            .get_user(username)
            .map_err(db_error)?;
        let name = AgentService::wallet_key_for_did(&user.did).map_err(db_error)?;
        Ok((name, user.did))
    }

    async fn leave_person(&self, tenant_id: &str, keep_data: bool) -> Result<LeaveResult, String> {
        if keep_data {
            return Ok(LeaveResult {
                kept: true,
                removed_perspectives: 0,
                left_shared_perspectives: 0,
            });
        }
        let left = delete_tenant_data(tenant_id).await?;
        crate::db_backend::db_backend()
            .delete_user(tenant_id)
            .map_err(db_error)?;
        Ok(left)
    }

    fn emit(&self, event: HostEvent) {
        event.publish();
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

    /// A tenant's `users` row with `did`, and three perspectives: its own, one it shares with
    /// `other`, and one of `other` alone.
    fn tenant_with_data(
        tenant: &str,
        did: &str,
        other: &str,
    ) -> (PerspectiveHandle, PerspectiveHandle, PerspectiveHandle) {
        ensure_db_init();
        crate::db_backend::db_backend()
            .add_user_prehashed(tenant, did, &unusable_password_hash())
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
        let left = LiveEnv.leave_person("leave-delete", false).await.unwrap();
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
            .get_user("leave-delete")
            .is_err());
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
            .get_user("leave-keep")
            .is_ok());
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
    async fn undo_first_join_deletes_the_tenant_data_and_row() {
        crate::test_utils::setup_wallet();
        let (sole, _, _) = tenant_with_data("undo-join", "did:key:undo-join", "did:key:undo-other");
        LiveEnv.undo_first_join("undo-join", None).await.unwrap();
        assert_eq!(owners_of(&sole.uuid), None);
        assert!(crate::db_backend::db_backend()
            .get_user("undo-join")
            .is_err());
    }

    #[tokio::test]
    async fn undo_of_a_join_with_no_recorded_device_ends_the_key_of_the_row() {
        ensure_db_init();
        AgentService::init_global_test_instance();
        let wallet = crate::wallet::wallet_backend();
        let did = wallet.generate_keypair_named_by_did().unwrap();
        crate::db_backend::db_backend()
            .add_user_prehashed("undo-keyed", &did, &unusable_password_hash())
            .unwrap();
        assert!(AgentService::wallet_key_for_did(&did).is_ok());
        LiveEnv.undo_first_join("undo-keyed", None).await.unwrap();
        assert!(
            wallet.get_secret_key(&did).is_none(),
            "the key outlived the undo"
        );
        assert!(crate::db_backend::db_backend()
            .get_user("undo-keyed")
            .is_err());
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

    /// With no recorded device, a locked wallet cannot say whether the person has a key: the
    /// undo fails and keeps the person's row, so a later try can still find the key.
    #[tokio::test]
    async fn undo_of_a_join_with_no_recorded_device_fails_while_the_wallet_is_locked() {
        ensure_db_init();
        AgentService::init_global_test_instance();
        let wallet = crate::wallet::wallet_backend();
        let did = wallet.generate_keypair_named_by_did().unwrap();
        crate::db_backend::db_backend()
            .add_user_prehashed("undo-locked", &did, &unusable_password_hash())
            .unwrap();
        wallet.lock("pw");
        let undone = LiveEnv.undo_first_join("undo-locked", None).await;
        wallet.unlock("pw").unwrap();
        assert!(undone.is_err());
        assert!(crate::db_backend::db_backend()
            .get_user("undo-locked")
            .is_ok());
        assert!(wallet.key_exists(&did), "the key stays");
    }
}
