//! `revoke`: end device keys of the identity with a `revoke` signed by
//! the current master key, published through the executor. The revoked keys stop speaking
//! for the person from that event on. Earlier signatures stay valid only where they name the
//! seq they were made at: did:key links, and profiles whose `proof.record` anchors them. A
//! did:scid expression without an anchor is judged at the trusted head, so it turns invalid.
//!
//! A key that is lost or stolen, not just retired, gets a `since`: the time (ms) from which the
//! person no longer trusts it. A reader flags the key's links it first received at or after
//! `since`. The store takes a `since` up to the revoke's append time and no
//! earlier than the key's `add`. A key that is only retired is better `unlink`ed first
//! (`flows::unlink`): its older links stay valid.
//!
//! The vault keeps the `revoke` before it is published (`request::publish_by_master`): no later
//! use of the master key accepts a log without it. One the store refused (a `since` ahead of its
//! clock) is not sent again, so the corrected `since` is what the log gets. Where it can no
//! longer land (refused, or another event took its seq), it is forgotten if the log already revokes all its
//! keys, and else revoking the keys it does not yet revoke replaces it, with a `since` again
//! when it had one; an `unlink` never does (`request::master_log_ending`). Of two flows of one
//! vault that sign on the same log, one publishes and the other answers
//! [`ClientError::SignedMeanwhile`](crate::ClientError::SignedMeanwhile). A broken vault does not stop a revocation: it is published
//! also when the vault cannot keep it or raise the mark.
//!
//! Then the private record is written again: the revoked devices leave it, with any pending
//! revocation of theirs (an `unlink` takes the device out and leaves its pending revocation),
//! and the new version's record key is wrapped to the remaining devices only, so a revoked device cannot read it. The write reads the newest version with its
//! receipt, so a version a revoked key wrote still opens and is built on (the writer is checked
//! at the seq the store accepted it), unless the revoke's `since` refuses that writer
//! ([`record::write`]).

use ad4m_hash_chain::Head;
use ad4m_identity_core::build::revoke as revoke_event;
use ad4m_identity_core::{KelChain, KeyId};
use ad4m_ldk::identity::SignedHead;

use crate::executor::{ExecutorRpc, ViaExecutor};
use crate::record;
use crate::request::{master_log_ending, publish_by_master, scid_of, Ending, MasterLog};
use crate::vault::{MasterSigner, MasterUse, Vault};
use crate::{fold, ClientError, Clock, Random};

/// A revocation published.
#[derive(Debug)]
pub struct Revoked {
    pub head: SignedHead,
    /// The record write without the revoked devices. The revocation stands either way.
    pub record: Result<u64, ClientError>,
}

/// Revokes the device keys `key_ids` of the identity `did`. `since` (ms since the epoch) is the
/// time from which the keys are no longer trusted; `None` is the revoke's own append time.
pub async fn revoke<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    key_ids: &[KeyId],
    since: Option<u64>,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Revoked, ClientError> {
    let scid = scid_of(did)?;
    let how = match since {
        Some(_) => Ending::RevokeSince,
        None => Ending::Revoke,
    };
    let MasterLog {
        chain, replaces, ..
    } = master_log_ending(executor, vault, did, key_ids, how).await?;
    check_keys(&chain, did, key_ids)?;
    let unlocked = vault.unlock(&scid, MasterUse::Revoke, clock.now())?;
    revoke_with(
        executor,
        vault,
        did,
        &chain,
        unlocked.signer(clock.now())?,
        key_ids,
        since,
        replaces.as_ref(),
        random,
    )
    .await
}

/// Every key of `key_ids` is a key of the log: checked before the unlock, so the person is not
/// asked for a revocation that cannot pass.
fn check_keys(chain: &KelChain, did: &str, key_ids: &[KeyId]) -> Result<(), ClientError> {
    match key_ids
        .iter()
        .find(|id| !chain.state().keys.contains_key(*id))
    {
        Some(id) => Err(ClientError::Protocol(format!(
            "{id} is no device key of {did}"
        ))),
        None => Ok(()),
    }
}

/// [`revoke`] under an unlock the caller holds, once the caller checked `key_ids` against the
/// log. The `revoke` stands whatever the record write after it answers.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn revoke_with<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &KelChain,
    signer: &dyn MasterSigner,
    key_ids: &[KeyId],
    since: Option<u64>,
    replaces: Option<&Head>,
    random: &dyn Random,
) -> Result<Revoked, ClientError> {
    let event = revoke_event(chain, signer, key_ids, since)?;
    let head = publish_by_master(executor, vault, chain, &event, replaces).await?;
    let record = record::write(executor, vault, did, &[], random).await;
    Ok(Revoked { head, record })
}

/// The id of the device key `device_key` (a multikey) in the log of `did`, if the log lists it.
pub async fn key_id_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
    device_key: &str,
) -> Result<Option<KeyId>, ClientError> {
    let chain = fold(&executor.events(did).await?)?;
    Ok(chain.state().key_id_of(&device_key.to_string()).cloned())
}
