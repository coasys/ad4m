//! The vault of a device that keeps no master key.
//!
//! `record::read` takes a `Vault` for the marks that refuse a record older than one it read
//! (`record_seen`). The browser keeps no master key, so every master-key call refuses and every
//! list is empty; only the record marks are kept, in memory for the page's life.

use std::collections::HashMap;
use std::sync::Mutex;

use ad4m_hash_chain::Head;
use ad4m_identity_client::{
    CustodyNote, Forgot, MasterUse, PendingPush, Secret, StageToken, Stored, Unlocked, Vault,
    VaultError, VaultId,
};
use ad4m_identity_core::record::{HolderFact, Seen};
use ad4m_identity_core::Event;

const NO_MASTER: &str = "this browser keeps no master key";

fn refused<T>() -> Result<T, VaultError> {
    Err(VaultError::Unavailable(NO_MASTER.into()))
}

#[derive(Default)]
pub struct NoMasterVault {
    seen: Mutex<HashMap<String, Seen>>,
}

impl Vault for NoMasterVault {
    fn store_master(&self, _: &str, _: u32, _: Secret<[u8; 32]>) -> Result<Stored, VaultError> {
        refused()
    }
    fn master_index(&self, _: &str) -> Result<Option<u32>, VaultError> {
        Ok(None)
    }
    fn keeps_master(&self, _: &str) -> Result<bool, VaultError> {
        Ok(false)
    }
    fn stage_master(
        &self,
        _: &str,
        _: u32,
        _: Secret<[u8; 32]>,
        _: &StageToken,
    ) -> Result<(), VaultError> {
        refused()
    }
    fn staged_index(&self, _: &str) -> Result<Option<u32>, VaultError> {
        Ok(None)
    }
    fn promote_master(&self, _: &str, _: u32) -> Result<Stored, VaultError> {
        refused()
    }
    fn discard_staged(&self, _: &str, _: u32, _: Option<&StageToken>) -> Result<(), VaultError> {
        Ok(())
    }
    fn custody_epoch(&self, _: &str) -> Result<u64, VaultError> {
        Ok(0)
    }
    fn reserve_removal(&self, _: &str) -> Result<u64, VaultError> {
        refused()
    }
    fn forget_master_at(&self, _: &str, _: u64) -> Result<Forgot, VaultError> {
        refused()
    }
    fn unlock(&self, _: &str, _: MasterUse, _: u64) -> Result<Unlocked, VaultError> {
        Err(VaultError::NotFound)
    }
    fn keep_holder_fact(&self, _: &HolderFact, _: u64) -> Result<bool, VaultError> {
        refused()
    }
    fn holder_fact(&self, _: &str) -> Result<Option<HolderFact>, VaultError> {
        Ok(None)
    }
    fn store_pending_incept(&self, _: &Event) -> Result<(), VaultError> {
        refused()
    }
    fn pending_incepts(&self) -> Result<Vec<Event>, VaultError> {
        Ok(Vec::new())
    }
    fn incept_published(&self, _: &str) -> Result<(), VaultError> {
        Ok(())
    }
    fn keep_push(&self, _: &PendingPush) -> Result<(), VaultError> {
        refused()
    }
    fn pending_pushes(&self) -> Result<Vec<PendingPush>, VaultError> {
        Ok(Vec::new())
    }
    fn push_done(&self, _: &PendingPush) -> Result<(), VaultError> {
        Ok(())
    }
    fn record_seen(&self, scid: &str) -> Result<Seen, VaultError> {
        Ok(self
            .seen
            .lock()
            .unwrap()
            .get(scid)
            .cloned()
            .unwrap_or_default())
    }
    fn mark_record_seen(&self, scid: &str, seen: &Seen) -> Result<(), VaultError> {
        self.seen
            .lock()
            .unwrap()
            .insert(scid.to_string(), seen.clone());
        Ok(())
    }
    fn record_seen_reset(&self, scid: &str) -> Result<(), VaultError> {
        self.seen.lock().unwrap().remove(scid);
        Ok(())
    }
    fn custody_note(&self, _: &str, _: &str) -> Result<Option<CustodyNote>, VaultError> {
        Ok(None)
    }
    fn swap_custody_note(
        &self,
        _: &str,
        _: &str,
        _: Option<&CustodyNote>,
        _: Option<&CustodyNote>,
    ) -> Result<bool, VaultError> {
        refused()
    }
    fn vault_id(&self, _: &str) -> Result<VaultId, VaultError> {
        refused()
    }
    fn head_used(&self, _: &str) -> Result<Option<Head>, VaultError> {
        Ok(None)
    }
    fn mark_head_used(
        &self,
        _: &str,
        _: &Head,
        _: &dyn Fn(&Head) -> bool,
    ) -> Result<bool, VaultError> {
        refused()
    }
    fn keep_publish(&self, _: &Event, _: Option<&Head>) -> Result<bool, VaultError> {
        refused()
    }
    fn pending_publish(&self, _: &str) -> Result<Option<Event>, VaultError> {
        Ok(None)
    }
    fn publish_done(&self, _: &str, _: &Head) -> Result<(), VaultError> {
        Ok(())
    }
    fn mark_publish_refused(&self, _: &str, _: &Head) -> Result<(), VaultError> {
        refused()
    }
    fn publish_refused(&self, _: &str, _: &Head) -> Result<bool, VaultError> {
        Ok(false)
    }
}
