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
//! at the seq the store accepted it). When a revoked key wrote it at or after `since`, it does
//! not open (K17): nothing in it is used, and the write goes over it with a record that lists
//! only the writing device ([`record::write`]).
//!
//! "Also rotate my master key" ([`revoke_and_rotate`]): a `rotate` rotates the master key
//! first (it needs the 12 words), unlinking the keys to revoke that are still valid (so the log
//! shows them ended at the rotation) and never sending the new master to them; then the `revoke` of those keys follows, signed by the new master, with the
//! person's `since`. Rotating first is what lets it recover a frozen identity: after a rival
//! event by the current master the store accepts only a `rotate`, so a revoke signed by the
//! current master would be refused. A device that may have held the master key is revoked
//! this way, so the key it held signs nothing more. A plain rotation ([`super::rotate`])
//! that drops keys only unlinks them: revoking is always this explicit action.

use ad4m_hash_chain::Head;
use ad4m_identity_core::build::revoke as revoke_event;
use ad4m_identity_core::{KelChain, KeyId};
use ad4m_ldk::identity::SignedHead;

use crate::executor::{ExecutorRpc, ViaExecutor};
use crate::flows::master::unanswered;
use crate::flows::rotate::MAX_TRIES;
use crate::record;
use crate::request::{
    chain_of, fold_checked, master_log_ending, publish_by_master, scid_of, Ending, MasterLog,
};
use crate::vault::{MasterSigner, MasterUse, Vault};
use crate::{ClientError, Clock, Random};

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
    let how = Ending::revoking(since);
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

/// Revokes the device keys `key_ids` of `did`, after rotating to master *n*+1 from the 12
/// `words` ("Also rotate my master key"). The `rotate` ([`super::rotate::rotate`]) comes first
/// and unlinks the keys to revoke that are still valid at the head (those already unlinked
/// ended earlier); it never sends the new master to them; then the `revoke`
/// of those keys follows as its own event, signed by master *n*+1 (the words derive it, so no
/// vault unlock is needed), with the person's `since` (as [`revoke`]). Every call rotates: an
/// earlier call's rotation is not a reason to keep the current master, since a device
/// that was sent it may be the one to revoke.
///
/// Refused before anything is published when `key_ids` is empty or names no key of the log,
/// when the words do not derive the current master, when it names this device's own key, or
/// when `since` is later than now (the store would refuse it after the rotation). A key already
/// revoked is not revoked again; with none left it is only the rotation.
///
/// The rotation is public once published. A failure of the revoke after it is
/// [`ClientError::RotatedNotRevoked`]: the master key is rotated and the devices are not
/// yet revoked (they are unlinked by the rotation, so no longer valid for new links). It carries the [`PendingRevoke`] for [`finish_revoke`], which publishes only
/// the revoke (with a `since` the caller may correct); calling this again would rotate again.
/// The returned `head` is the revoke's and `record` the write after it, which drops the
/// revoked devices.
#[allow(clippy::too_many_arguments)]
pub async fn revoke_and_rotate<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    key_ids: &[KeyId],
    since: Option<u64>,
    words: &ad4m_identity_core::words::Words,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<super::rotate::Rotated, ClientError> {
    if key_ids.is_empty() {
        return Err(ClientError::Protocol("a revocation names a key".into()));
    }
    check_since(since, clock)?;
    let status = executor.status().await?;
    if status.did.as_deref() != Some(did) {
        return Err(ClientError::Protocol(format!(
            "the executor's device key is no device of {did}"
        )));
    }
    if status
        .key_id
        .as_ref()
        .is_some_and(|own| key_ids.contains(own))
    {
        return Err(ClientError::Protocol(
            "a device does not revoke its own key in a rotation it keeps".into(),
        ));
    }
    let chain = chain_of(executor, did).await?;
    check_keys(&chain, did, key_ids)?;
    // A key the log already revoked stays as it is (an unlinked one may still be revoked).
    let key_ids = still_valid(&chain, key_ids);
    // Rotate first, unlinking the keys still valid at the head (the rotation drops the ones
    // already unlinked or revoked from its list) and never sending them the new master: the log
    // then shows them ended at the rotation. The revoke follows, signed by the new master. A
    // frozen log (a rival event by the current master) accepts only a rotation, so a revoke
    // signed by the current master would be refused. With nothing left to revoke it is only the
    // rotation.
    let how = Ending::revoking(since);
    let rotated = super::rotate::rotate_excluding(
        executor, vault, did, words, &key_ids, &key_ids, how, clock, random,
    )
    .await?;
    if key_ids.is_empty() {
        return Ok(rotated);
    }
    let pending = PendingRevoke {
        did: did.to_string(),
        index: rotated.index,
        key_ids,
    };
    let revoked = finish_revoke(executor, vault, did, words, &pending, since, clock, random)
        .await
        .map_err(|e| unfinished(&pending, e))?;
    Ok(super::rotate::Rotated {
        head: revoked.head,
        record: revoked.record,
        ..rotated
    })
}

/// The revoke a rotation left to publish ([`ClientError::RotatedNotRevoked`]): the index of the
/// master that rotation made current, which must sign it, and the keys to revoke.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingRevoke {
    /// The identity: a master index and key ids repeat from one identity to the next.
    pub did: String,
    pub index: u32,
    pub key_ids: Vec<KeyId>,
}

/// The resume of [`revoke_and_rotate`] after [`ClientError::RotatedNotRevoked`]: publishes only
/// the revoke of `pending`, signed by the master the 12 `words` derive, with `since` (ms; the
/// caller may correct the one the failed call used, as when the store refused it for being
/// before a key's add; `None` is the revoke's append time). No second rotation. Then the record
/// is written without the revoked devices, as in [`revoke_and_rotate`].
///
/// Refused before anything is published when `pending` is of another identity than `did`, when
/// `since` is later than now, when the words do not
/// derive the current master, and when that master is not `pending.index` (the log moved on:
/// start a new [`revoke_and_rotate`]). A key revoked meanwhile is left out; with none left the
/// head is answered. A log that does not read, and a failure of the revoke itself, are
/// [`ClientError::RotatedNotRevoked`] again, with the same `pending`. A `None` `since` does not replace a kept `revoke` that had one
/// (`request::Ending`).
#[allow(clippy::too_many_arguments)]
pub async fn finish_revoke<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    words: &ad4m_identity_core::words::Words,
    pending: &PendingRevoke,
    since: Option<u64>,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Revoked, ClientError> {
    let seed = ad4m_identity_core::words::seed(words);
    let (head, _) = publish_pending(executor, vault, did, &seed, pending, since, clock).await?;
    // The revoked devices leave the record, which is wrapped to the rest only.
    let record = record::write(executor, vault, did, &[], random).await;
    Ok(Revoked { head, record })
}

/// [`finish_revoke`]'s checks and publish, without the record write (restore's enrolment writes
/// it). `seed` is the words'. Answers as [`publish_revoke`] does.
pub(crate) async fn publish_pending<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    seed: &ad4m_identity_core::words::Seed,
    pending: &PendingRevoke,
    since: Option<u64>,
    clock: &dyn Clock,
) -> Result<(SignedHead, Vec<(KeyId, Option<u64>)>), ClientError> {
    if pending.did != did {
        return Err(ClientError::Protocol(format!(
            "the pending revoke is of {}, not of {did}",
            pending.did
        )));
    }
    check_since(since, clock)?;
    // The rotation is public: a log that does not read leaves its revoke pending.
    let chain = chain_of(executor, did)
        .await
        .map_err(|e| unfinished(pending, e))?;
    check_pending(&chain, seed, pending)?;
    publish_revoke(executor, vault, did, seed, pending, since)
        .await
        .map_err(|e| unfinished(pending, e))
}

/// `e` as a failure of the revoke of `pending`, whose rotation is published.
pub(crate) fn unfinished(pending: &PendingRevoke, e: ClientError) -> ClientError {
    match e {
        ClientError::RotatedNotRevoked { .. } => e,
        e => ClientError::RotatedNotRevoked {
            pending: pending.clone(),
            cause: Box::new(e),
        },
    }
}

/// Refused unless the current master of `chain` is the one the rotation of `pending` made.
fn check_pending(
    chain: &KelChain,
    seed: &ad4m_identity_core::words::Seed,
    pending: &PendingRevoke,
) -> Result<(), ClientError> {
    let current = super::rotate::current_index(chain, seed)?;
    if current != pending.index {
        return Err(ClientError::Protocol(format!(
            "master #{current} is current, not #{} that the rotation made; the log moved on: \
             start a new revoke and rotate",
            pending.index
        )));
    }
    Ok(())
}

/// The keys of `key_ids` that the log holds and has not revoked (an unlinked one may still be
/// revoked), each once.
pub(crate) fn still_valid(chain: &KelChain, key_ids: &[KeyId]) -> Vec<KeyId> {
    let state = chain.state();
    let mut keys: Vec<KeyId> = Vec::new();
    for id in key_ids {
        if state.keys.get(id).is_some_and(|k| k.revoked.is_none()) && !keys.contains(id) {
            keys.push(id.clone());
        }
    }
    keys
}

/// Refused when `since` (ms) is later than the clock's now: the store refuses it too, and a
/// rotation must not stand without its revoke for that.
pub(crate) fn check_since(since: Option<u64>, clock: &dyn Clock) -> Result<(), ClientError> {
    match since {
        Some(since) if since / 1000 > clock.now() => {
            Err(ClientError::Protocol("since is later than now".into()))
        }
        _ => Ok(()),
    }
}

/// The head the executor accepted for the log of `did`.
pub(crate) async fn chain_head<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
) -> Result<SignedHead, ClientError> {
    executor
        .log(did, 0, true)
        .await?
        .head
        .ok_or_else(|| ClientError::Protocol("the executor accepted no head for the log".into()))
}

/// Publishes the `revoke` of the keys of `pending` that are not revoked, signed by master
/// `pending.index` of the words `seed`. A log that moved on to a later master is refused
/// unsigned. The vault keeps it and raises the mark as for a [`revoke`] signed by the vault's
/// key (`request::publish_by_master`), though the words sign it, so no later use of the master
/// key accepts a log without it. A `409`, or an answer that never came, reads the log again and
/// builds it on the new head, at most [`MAX_TRIES`] times, then [`ClientError::LogBusy`]; a
/// log without what the vault used the master key at is refused unsigned
/// ([`ClientError::ServedLog`]); keys revoked by then are left out, and when none is left the
/// head is answered. Answers the head after the revoke, and the keys of `pending` that a revoke
/// had already ended with another `since` than the one given, each with that `since`.
pub(crate) async fn publish_revoke<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    seed: &ad4m_identity_core::words::Seed,
    pending: &PendingRevoke,
    since: Option<u64>,
) -> Result<(SignedHead, Vec<(KeyId, Option<u64>)>), ClientError> {
    for _ in 0..MAX_TRIES {
        // Raises the mark to the head read, so a revoke that landed with its answer lost counts.
        let MasterLog {
            chain, replaces, ..
        } = master_log_ending(
            executor,
            vault,
            did,
            &pending.key_ids,
            Ending::revoking(since),
        )
        .await?;
        let keys = still_valid(&chain, &pending.key_ids);
        let before: Vec<(KeyId, Option<u64>)> = pending
            .key_ids
            .iter()
            .filter_map(|id| {
                let key = chain.state().keys.get(id)?;
                key.revoked?;
                (key.revoked_since != since).then(|| (id.clone(), key.revoked_since))
            })
            .collect();
        if keys.is_empty() {
            return Ok((chain_head(executor, did).await?, before));
        }
        // On every log read: another rotation may have landed since the caller's check.
        check_pending(&chain, seed, pending)?;
        let signer = super::rotate::master_of(seed, pending.index)?;
        let event = revoke_event(&chain, &signer, &keys, since)?;
        match publish_by_master(executor, vault, &chain, &event, replaces.as_ref()).await {
            Ok(head) => return Ok((head, before)),
            Err(ClientError::Rpc(e)) if e.code == 409 => {}
            Err(e) if unanswered(&e) => {}
            Err(e) => return Err(e),
        }
    }
    Err(ClientError::LogBusy)
}

/// Every key of `key_ids` is a key of the log: checked before the unlock, so the person is not
/// asked for a revocation that cannot pass.
pub(crate) fn check_keys(
    chain: &KelChain,
    did: &str,
    key_ids: &[KeyId],
) -> Result<(), ClientError> {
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
    let chain = fold_checked(executor, &executor.events(did).await?).await?;
    Ok(chain.state().key_id_of(&device_key.to_string()).cloned())
}
