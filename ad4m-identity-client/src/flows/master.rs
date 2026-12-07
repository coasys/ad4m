//! The master key for a device that keeps it (spec section 17): a device the key log lets keep it
//! ([`ad4m_identity_core::link::may_keep_master`]: a standing key of the incept, or an `add`
//! whose claim co-signature said `canKeepMaster`), sent at the link (a `device` offer), by the
//! person's choice, or on its `send-master` request. The private record's device kind never
//! decides it: any linked device can write the record.
//!
//! The holder's side ([`send_master`], and inside [`super::link::LinkFlow::confirm`]): the
//! current master key seals itself ([`crate::MasterSigner::seal_self`]) into
//! `InboxBody::Master`, signed by itself, to the `enc` key the log lists for the device key, and
//! goes into that device's joined inbox (`identity.inboxPut`, a store request the master key
//! signs). The record then marks the device `holdsMaster: "offered"` ([`mark_offered`]), never
//! over `true`: a device that took the key before that write landed stays `true`.
//!
//! **The retry list.** Each push is kept on the vault's retry list before the put and forgotten
//! once the store takes it, or when the store refuses it for good; a failure before the put
//! forgets nothing. The caller calls [`retry_pushes`] at each start and unlock (nothing in this
//! crate does), which pushes what is left again until the store takes it or the key is no longer
//! a device of the log.
//!
//! A key goes only to a device the record lists when it is sent: a device that took the key
//! could not mark an entry that is not there, and would hold it with no record of it.
//!
//! The device's side ([`take_master`]): its custody service opens the key with its own enc key
//! (`identity.takeMaster`, answered by [`crate::WithEncKey`] from the sealed inbox; the executor
//! opens nothing), checks it against its own fold of the log, keeps it in the vault
//! — under the vault's never-go-back rule, so an older key taken late never replaces a newer
//! one already kept — marks itself `holdsMaster: true` with the `masterIndex` the vault keeps
//! in the record ([`hold_mark`], fenced by the custody epoch, so the mark never stands for a
//! copy a `remove_master` on the shared vault already took), and only then acknowledges the
//! message: until the record says so, the message is what brings the next take back to write
//! it. A mark that follows a vault which no longer keeps the key, or cannot say which it
//! keeps, confirms nothing ([`ClientError::CustodyMoved`]) and the message stays. A write refused because the record's recovery pair is stale after a rotation
//! ([`ClientError::RecoveryNeedsReattest`]) leaves the key stored and the message in place,
//! and the take answers the marking owed ([`Taken::record_pending`]): [`complete_taken`]
//! signs the fenced mark with the master just taken, re-attesting the recovery key and
//! landing the mark, and then acknowledges; [`refresh_master`] calls it on such a take.
//!
//! **The holder fact is proven where a flow has the master in hand.** A holder's entry
//! carries its own signed word ([`ad4m_identity_core::record::HolderFact`], which the
//! executor signs for the custody service only, so another caller's entry has none), and a
//! claim to keep a master is signed by that master too. The create, a take, a rotation (the
//! rotating device's own fact) and a restore prove it once ([`HolderFact::prove`]) and the
//! vault keeps it beside the key ([`Vault::keep_holder_fact`]). Every later write carries
//! that fact unchanged, so none needs an unlock; a fact that says "keeps none" is signed by
//! the device key alone. A vault refuses to keep a fact once custody moved: where it still
//! keeps that key with no proven fact, a take stops ([`ClientError::CustodyMoved`]), and a
//! create, rotation, restore or promote writes the record with this device holding none and
//! signs no fact for it.
//!
//! **After a rotation** ([`refresh_master`]): a device whose own rotation was cut off after
//! its publish promotes the key its vault staged once the log's current master index is the
//! staged one, leaves a key staged ahead of the log (its publish may still land) and discards
//! one behind it; a device whose vault keeps a master key the
//! log has replaced takes the new one when the rotating app sent it; when none waits (the push
//! failed, or the device was offline past it), it forgets the replaced key and asks for the
//! new one with a `send-master` request, which a holder answers ([`super::requests::answer`]).
//! It forgets a key only when the vault's authenticated index ([`Vault::master_index`]) is
//! known and behind the log's current master: never on an unknown index.
//!
//! **Removing the master key from a device** ([`remove_master`]): refused when no other
//! device valid at the head holds the current master key: one the record lists as
//! `holdsMaster: true` with the log's current `masterIndex`, whose own holder fact says the
//! same, and that the log lets keep it ([`may_keep_master`], never the record's kind; a key
//! only offered, an entry without an index or with a replaced one, a mark another key wrote,
//! or the 12 words, do not count). Otherwise the record marks this device `holdsMaster:
//! false`, with its own fact saying so, after it reserved the removal in the vault
//! ([`Vault::reserve_removal`], which stops the holder marks and proofs in flight), first; then every master-key message waiting in this
//! device's inbox is acknowledged, so a later take cannot bring the removed key back; then the
//! vault forgets the key and its retry list for the identity. The check runs on the version the record write builds on, again after
//! each stale version, so two holders removing it at once leave one copy.

use ad4m_identity_core::build::Signer;
use ad4m_identity_core::inbox::{InboxAddress, InboxError, MASTER_TTL_S};
use ad4m_identity_core::link::may_keep_master;
use ad4m_identity_core::record::{
    held_master, next_fact_n, HolderFact, HoldsMaster, PrivateRecord, RecordError,
};
use ad4m_identity_core::{Event, KelChain, KeyId, Multikey};
use ad4m_ldk::identity::InboxWrite;

use crate::executor::{ExecutorRpc, RpcError, ViaExecutor};
use crate::record::{self, Change, Reader};
use crate::request::{
    body_bytes, chain_of, check_used, log_of, master_at_head, master_log_accepting, master_log_of,
    master_request, scid_of, store_of, MasterPosition,
};
use crate::vault::{
    Forgot, KeySigner, MasterSigner, MasterUse, PendingPush, Stored, Unlocked, Vault, VaultError,
};
use crate::{ClientError, Clock, Random};

/// A master key put into a device's inbox.
#[derive(Debug)]
pub struct Sent {
    /// The inbox message's id.
    pub message_id: String,
    /// The record write that marks the device `holdsMaster: "offered"`, after the push;
    /// [`ClientError::HoldsMaster`] when the device took the key first. The push stands
    /// either way.
    pub record: Result<u64, ClientError>,
}

/// What [`retry_pushes`] did.
#[derive(Debug)]
pub struct Retried {
    /// Each push tried, by device key id: the message id, or why it failed (a failure that may
    /// pass later stays on the retry list).
    pub pushes: Vec<(KeyId, Result<String, ClientError>)>,
    /// The record write after the pushes that passed, if any did ([`mark_offered`]).
    pub record: Option<Result<u64, ClientError>>,
}

/// The master key a device took and stored in its vault.
#[derive(Debug)]
pub struct Taken {
    pub did: String,
    /// The index of the master key taken, or of a newer one the vault already kept
    /// ([`Vault::store_master`] never replaces a newer kept key). Where `record` is `Ok`, it
    /// is the index the record names.
    pub index: u32,
    /// The record write that marks this device `holdsMaster: true` with `index`, or the version
    /// that says so already. On an error the message is not acknowledged, so the next
    /// [`take_master`] takes a message still in the inbox again.
    /// [`ClientError::CustodyMoved`]: custody changed under the take, or the vault does not
    /// confirm that it keeps the key.
    pub record: Result<u64, ClientError>,
    /// The record's `holdsMaster` write is still owed: refused
    /// [`ClientError::RecoveryNeedsReattest`], since the record's recovery pair went stale
    /// with a rotation and waits for the new master's attestation. The key is stored and the
    /// message stays in the inbox; [`complete_taken`], which [`refresh_master`] calls on
    /// a take that answers so, re-attests, lands the mark and acknowledges. There is no persistent repair
    /// queue: a caller must act on a pending take — a later refresh answers
    /// [`Refreshed::Current`] without repairing it, and the next [`take_master`] after the
    /// repair stores the same key again, skips the record write and acknowledges the message.
    pub record_pending: bool,
    /// The acknowledgement of the message, sent only once the record says `true`: `None` when
    /// `record` is an error. On an error here the message may stay, and the next
    /// [`take_master`] stores the same key again, skips the record write and acknowledges it.
    pub ack: Option<Result<(), ClientError>>,
    /// The inbox message the key came in.
    message_id: String,
}

/// What a take's mark `(version, held)` confirms. The take counts only where the vault says it
/// keeps `index`, the key the take kept, or a later one (another app sharing the vault replaced
/// it): `index` then names what the write named. A vault that keeps an older key or none, or
/// cannot say, confirms nothing: the mark written from it stands, and the take answers
/// [`ClientError::CustodyMoved`], so its message is not acknowledged.
fn confirm_take(index: &mut u32, mark: (u64, Option<u32>)) -> Result<u64, ClientError> {
    match mark {
        (version, Some(held)) if held >= *index => {
            *index = held;
            Ok(version)
        }
        _ => Err(ClientError::CustodyMoved),
    }
}

/// Acknowledges the message a master key came in, only once `record` says this device holds it.
async fn ack_recorded<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    message_id: &str,
    record: &Result<u64, ClientError>,
) -> Option<Result<(), ClientError>> {
    match record {
        Ok(_) => Some(
            executor
                .inbox_ack(message_id)
                .await
                .map_err(ClientError::from),
        ),
        Err(_) => None,
    }
}

/// An answer a later try may change: the store or the executor unreachable or busy, or a served
/// log without what the master key was used at or signed (`request::check_used`). A publish
/// answered so may still land.
pub(crate) fn unanswered(e: &ClientError) -> bool {
    matches!(e, ClientError::Rpc(RpcError { code, .. }) if *code >= 500 || *code == 429)
        || matches!(
            e,
            ClientError::ServedLog { .. } | ClientError::ForkedLog { .. }
        )
}

/// A master key that signs (a push's seal, a master-signed record write), asked for at each
/// use.
#[derive(Clone, Copy)]
pub(crate) enum Sealer<'a> {
    /// The vault's master key, for as long as its unlock lasts.
    Unlocked(&'a Unlocked),
    /// A master key that needs no unlock: derived from the 12 words by a rotation, a create or
    /// a restore.
    Words(&'a dyn MasterSigner),
}

impl<'a> Sealer<'a> {
    /// The signer at `now`.
    pub(crate) fn signer(self, now: u64) -> Result<&'a dyn MasterSigner, VaultError> {
        match self {
            Sealer::Unlocked(unlocked) => unlocked.signer(now),
            Sealer::Words(signer) => Ok(signer),
        }
    }
}

/// The device key `key_id` of `chain` that may be sent the master key: valid at the head,
/// without the bot mark, with an `enc` key, and let keep it by the log `events` (`chain`'s
/// events, [`may_keep_master`]). Answers its signing key and `enc` key.
fn keeper<'c>(
    events: &[Event],
    chain: &'c KelChain,
    key_id: &str,
) -> Result<(&'c str, &'c str), ClientError> {
    let state = chain.state();
    state
        .keys
        .get(key_id)
        .filter(|k| k.scopes.is_empty() && state.key_valid_at(key_id, chain.head().seq))
        .filter(|_| may_keep_master(events, key_id))
        .and_then(|k| Some((k.sign.as_str(), k.enc.as_deref()?)))
        .ok_or_else(|| ClientError::NotAKeeper(key_id.to_string()))
}

/// Puts the master key of `sealer` (the current one at `chain`'s head) into the joined inbox of
/// device `key_id` of `did`, sealed to its `enc` key in the log; refused unless the log
/// `events` lets the device keep it ([`keeper`]). The push is on the vault's retry list from
/// the start and leaves it only when the store takes it or refuses it for good: it stays when
/// the push fails before the put (the log or the vault does not serve this flow yet), or the
/// executor or the store is unreachable or busy. Answers the inbox message's id.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn push<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    events: &[Event],
    chain: &KelChain,
    did: &str,
    sealer: Sealer<'_>,
    key_id: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<String, ClientError> {
    let (sign, enc) = keeper(events, chain, key_id)?;
    let scid = chain.id().to_string();
    let pending = PendingPush {
        scid: scid.clone(),
        key_id: key_id.to_string(),
    };
    vault.keep_push(&pending)?;
    let prepared = async {
        let store = store_of(executor, did).await?;
        // Another flow may have used the master key at a later head since `chain` was read.
        check_used(vault, &scid, chain, None)?;
        // After the last read: the unlock may have expired while the executor answered.
        let signer = sealer.signer(clock.now())?;
        let by = master_at_head(chain, signer)?;
        let address = InboxAddress::Joined {
            scid: scid.clone(),
            key_id: key_id.to_string(),
        };
        let write = InboxWrite {
            sealed: signer.seal_self(did, sign, enc, &address, by.clone(), clock.now(), random)?,
            bind: None,
            // The store drops the key when it stops being good ([`MASTER_TTL_S`]).
            ttl: Some(MASTER_TTL_S),
        };
        let at = MasterPosition {
            did,
            store: &store,
            by: &by,
        };
        let path = format!("/v1/inbox/{scid}/{key_id}");
        let body = body_bytes(&write)?;
        let request = master_request(&at, signer, "PUT", &path, &body, random, clock.now())?;
        Ok::<_, ClientError>((address, write, request))
    };
    // A failure before the put (a log or a vault that does not serve this flow yet) settles
    // nothing: only the store's own answer does.
    let (address, write, request) = prepared.await?;
    let stored = executor.inbox_put(&address, &write, &request).await;
    if !matches!(&stored, Err(e) if e.code >= 500 || e.code == 429) {
        vault.push_done(&pending)?;
    }
    Ok(stored?.id)
}

/// Sends the current master key of `did` to its device `key_id` (the person chose it: "Keep my
/// master key on this device too", or "send it again"), with one unlock, and marks the device
/// `holdsMaster: "offered"` in the record. Refused before the unlock unless [`check_keeper`]
/// passes. A record that does not list the device lists it before the key goes; when that
/// write fails, nothing is sent.
pub async fn send_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    key_id: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Sent, ClientError> {
    let scid = scid_of(did)?;
    let (events, chain) = master_log_of(executor, vault, did).await?;
    check_keeper(&events, &chain, key_id)?;
    let unlocked = vault.unlock(&scid, MasterUse::SendMaster, clock.now())?;
    send_with(
        executor, vault, &events, &chain, did, &unlocked, key_id, clock, random,
    )
    .await
}

/// Refused unless the device key `key_id` may be sent the master key: a device key of `chain`,
/// valid at the head, that the log `events` lets keep it ([`keeper`], [`may_keep_master`]). The
/// record's device kind is not read: any linked device can write it.
pub(crate) fn check_keeper(
    events: &[Event],
    chain: &KelChain,
    key_id: &str,
) -> Result<(), ClientError> {
    keeper(events, chain, key_id).map(|_| ())
}

/// Writes the entry of device `key_id`, `holdsMaster: false`, while the record lacks one,
/// checked on every attempt of the write: a device whose entry is there (holding the key, say)
/// keeps it, and nothing is written. Called right before a push, which does not go when this
/// fails.
async fn ensure_listed<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    key_id: &str,
    random: &dyn Random,
) -> Result<(), ClientError> {
    let absent = |record: Option<&PrivateRecord>, _: &KelChain| match record
        .and_then(|r| r.devices.get(key_id))
    {
        Some(_) => Err(ClientError::Listed(key_id.to_string())),
        None => Ok(()),
    };
    let entry = record::write_if(
        executor,
        vault,
        did,
        &[Change::Device {
            key_id: key_id.to_string(),
            // No name or kind to give: no flow wrote this device's entry.
            entry: record::generic_entry(key_id),
        }],
        &absent,
        random,
    )
    .await;
    match entry {
        Ok(_) | Err(ClientError::Listed(_)) => Ok(()),
        Err(e) => Err(e),
    }
}

/// [`send_master`] under an unlock the caller holds, after [`check_keeper`].
#[allow(clippy::too_many_arguments)]
pub(crate) async fn send_with<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    events: &[Event],
    chain: &KelChain,
    did: &str,
    unlocked: &Unlocked,
    key_id: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Sent, ClientError> {
    ensure_listed(executor, vault, did, key_id, random).await?;
    let message_id = push(
        executor,
        vault,
        events,
        chain,
        did,
        Sealer::Unlocked(unlocked),
        key_id,
        clock,
        random,
    )
    .await?;
    let offered = vec![key_id.to_string()];
    let record = mark_offered(executor, vault, did, chain, offered, random).await;
    Ok(Sent { message_id, record })
}

/// Marks the devices `key_ids`, just pushed the master key, `holdsMaster: "offered"` in one
/// record write; answers the version written. An `"offered"` never replaces `true`: the write
/// holds only on a version where none of their entries says `true` ([`record::write_if`], so
/// also on every newer version it reads after a stale one). A device whose entry says `true`
/// took the key before this write landed: it is left out and the rest are written; when none
/// is left, the answer is [`ClientError::HoldsMaster`] of the last one left out. A device the
/// record does not list is left out the same way ([`ClientError::NotListed`]), so one cannot
/// block the rest.
///
/// `true` counts only for the master pushed (the current one of `chain`, the log it was pushed
/// on) or a later one: a device
/// whose entry says `true` with the index of a replaced master holds a stale key and is
/// offered the current one like any other ([`Change::Offered`]).
pub(crate) async fn mark_offered<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &KelChain,
    mut key_ids: Vec<KeyId>,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    // The master pushed is the current one of the log [`push`] sealed it on, not of a log
    // read now: a rotation since then was not sent.
    let current = u32::try_from(chain.state().masters.len().saturating_sub(1))
        .map_err(|_| ClientError::Protocol("the log lists too many masters".into()))?;
    loop {
        let changes: Vec<Change> = key_ids
            .iter()
            .map(|key_id| Change::Offered {
                key_id: key_id.clone(),
                index: current,
            })
            .collect();
        let not_held = |record: Option<&PrivateRecord>, _: &KelChain| {
            let held = key_ids.iter().find(|key_id| {
                record
                    .and_then(|r| r.devices.get(*key_id))
                    .is_some_and(|entry| {
                        entry.holds_master == HoldsMaster::Yes
                            && entry.master_index.is_none_or(|held| held >= current)
                    })
            });
            match held {
                Some(key_id) => Err(ClientError::HoldsMaster(key_id.clone())),
                None => Ok(()),
            }
        };
        let written = record::write_if(executor, vault, did, &changes, &not_held, random).await;
        match written {
            Err(ClientError::HoldsMaster(held)) | Err(ClientError::NotListed(held))
                if key_ids.len() > 1 =>
            {
                key_ids.retain(|key_id| *key_id != held);
            }
            answer => return answer,
        }
    }
}

/// Pushes again what the retry list keeps for `did`, the executor's identity, with one unlock
/// when anything is left: a push whose device key is no longer a device of the log is
/// forgotten; each push that passes marks its device `holdsMaster: "offered"` in one record
/// write. Right before each push, a device the record does not list (its entry write and its
/// fallback both failed when it first ran, or a later version left it out) gets its entry
/// written ([`ensure_listed`]). When that write fails the push is skipped and stays on the
/// retry list.
/// A record that cannot be read stops the retry before the unlock; a distrusted writer's does
/// not, as the entry write replaces it (`crate::record`).
pub async fn retry_pushes<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Retried, ClientError> {
    let scid = scid_of(did)?;
    let pending: Vec<PendingPush> = vault
        .pending_pushes()?
        .into_iter()
        .filter(|p| p.scid == scid)
        .collect();
    let mut retried = Retried {
        pushes: Vec::new(),
        record: None,
    };
    if pending.is_empty() {
        return Ok(retried);
    }
    // Before any push is judged: an older log lists no key added since, and would drop its push.
    let (events, chain) = master_log_of(executor, vault, did).await?;
    let mut live = Vec::new();
    for push in pending {
        if keeper(&events, &chain, &push.key_id).is_ok() {
            live.push(push.key_id);
        } else {
            vault.push_done(&push)?;
        }
    }
    if live.is_empty() {
        return Ok(retried);
    }
    // Before the unlock: a record that does not read is not worth a prompt.
    match record::read(executor, vault, did).await {
        Ok(_) | Err(ClientError::Record(RecordError::Distrusted(_))) => {}
        Err(e) => return Err(e),
    }
    let unlocked = vault.unlock(&scid, MasterUse::SendMaster, clock.now())?;
    let mut offered: Vec<KeyId> = Vec::new();
    for key_id in live {
        if let Err(e) = ensure_listed(executor, vault, did, &key_id, random).await {
            retried.pushes.push((key_id, Err(e)));
            continue;
        }
        let sent = push(
            executor,
            vault,
            &events,
            &chain,
            did,
            Sealer::Unlocked(&unlocked),
            &key_id,
            clock,
            random,
        )
        .await;
        if sent.is_ok() {
            offered.push(key_id.clone());
        }
        retried.pushes.push((key_id, sent));
    }
    if !offered.is_empty() {
        retried.record = Some(mark_offered(executor, vault, did, &chain, offered, random).await);
    }
    Ok(retried)
}

/// The device's side, after its own unlock: takes the master key sealed to its enc key
/// (`identity.takeMaster`, which only [`crate::WithEncKey`] answers), checks that it is the
/// current master of the log as this app folds it, notes that log's head in `vault` as a use of
/// the master key does (`request::master_log_of`, which refuses a log that does not hold what the
/// vault marked or signed), keeps the key in `vault`, marks this device
/// `holdsMaster: true` in the record ([`hold_mark`], fenced by the custody epoch), and then
/// acknowledges the message. `None` when no master key waits. A key that does not check, a
/// vault that refuses it, or a record write that fails ([`Taken::record`]) leaves the message
/// for the next try; a write refused [`ClientError::RecoveryNeedsReattest`] — the record's
/// recovery pair waiting on the new master — is also answered owed ([`Taken::record_pending`]),
/// and [`complete_taken`] completes it. A repeat of a take whose record write landed
/// stores the checked key again (the same key), skips the record write and acknowledges.
pub async fn take_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    random: &dyn Random,
) -> Result<Option<Taken>, ClientError> {
    let Some(taken) = executor.take_master().await? else {
        return Ok(None);
    };
    let scid = scid_of(&taken.did)?;
    // In hand until the vault takes the secret and the holder fact is proven.
    let master = KeySigner::new(taken.secret.expose(), taken.index);
    // The key is the current master of `chain`.
    let check = |chain: &KelChain| {
        let state = chain.state();
        let listed = state.masters.get(taken.index as usize);
        let current = state.current_master().map(|m| &m.id);
        match listed {
            Some(listed) if master.key() == listed.sign && current == Some(&listed.id) => Ok(()),
            _ => Err(ClientError::Inbox(InboxError::Master(taken.index))),
        }
    };
    let key_id =
        executor.status().await?.key_id.ok_or_else(|| {
            ClientError::Protocol("the executor's device key is in no log".into())
        })?;
    // Noted before the key is kept, though the take may never use it: a later `refresh_master`
    // compares against the mark before it forgets the key. Nothing is asked of the executor
    // between this read and the install, so a head another flow noted meanwhile is checked.
    let (_, chain) = master_log_accepting(executor, vault, &taken.did, &check).await?;
    // Another app sharing the vault may keep a newer master already (its own take or promote
    // landed while this take was in flight): the older key never replaces it, and the answer
    // and the record name the index the vault keeps.
    let (mut index, installed) = match vault.store_master(&scid, taken.index, taken.secret)? {
        Stored::Stored { epoch } => (taken.index, Some(epoch)),
        Stored::AlreadyNewer { kept } => (kept, None),
    };
    // Read first: an earlier take whose write landed and whose acknowledgement did not has
    // nothing left to write. Only an entry that names this index, with the device's own fact
    // saying the same, counts. A record that does not read is written over, as any other write.
    let record = match record::read(executor, vault, &taken.did).await {
        Ok(Some(opened))
            if opened.record.devices.get(&key_id).is_some_and(|entry| {
                entry.holds_master == HoldsMaster::Yes
                    && entry.master_index == Some(index)
                    && held_master(&chain, &key_id, entry) == Some(index)
            }) =>
        {
            Ok(opened.version)
        }
        _ => {
            let marked = async {
                // Proven now, while the master is in hand, and kept by the vault: a mark owed
                // is completed later with this fact.
                if let Some(epoch) = installed {
                    let proven =
                        prove_custody(executor, vault, &scid, &key_id, &master, epoch).await?;
                    // Custody moved on and left this key kept with no proven fact: the message
                    // stays, and the next take proves it. Where the key is gone, replaced or
                    // proven by another flow, the mark below follows the vault.
                    if !proven && kept_unproven(vault, &scid, taken.index)? {
                        return Err(ClientError::CustodyMoved);
                    }
                }
                hold_mark_as(
                    executor,
                    vault,
                    &taken.did,
                    &scid,
                    &key_id,
                    &Reader::Executor,
                    random,
                )
                .await
            }
            .await;
            marked.and_then(|mark| confirm_take(&mut index, mark))
        }
    };
    drop(master);
    // A write refused because the record's recovery pair waits for the new master's
    // attestation is owed still: reported pending, the key stored and the message kept.
    let record_pending = matches!(record, Err(ClientError::RecoveryNeedsReattest));
    let ack = ack_recorded(executor, &taken.message_id, &record).await;
    Ok(Some(Taken {
        did: taken.did,
        index,
        record,
        record_pending,
        ack,
        message_id: taken.message_id,
    }))
}

/// Proves this device's holder fact for `master`, a key the flow has in hand and whose store
/// or promote moved the custody epoch to `epoch`: the device key signs the fact
/// ([`ViaExecutor::sign_holder_fact`]), `master` signs it too ([`HolderFact::prove`]), and the
/// vault keeps it beside the key ([`Vault::keep_holder_fact`]). Record writes then carry it
/// unchanged ([`Change::HolderFact`]), with no unlock. `n` is one above the vault's mark for
/// this device and the fact it keeps, so call it after the flow read the record.
///
/// `false`: custody moved since `epoch`, and the vault kept nothing. A flow that then still
/// finds its key kept with no proven fact ([`kept_unproven`]) writes no claim to keep it: a
/// take stops, and [`write_custody`] lists the device as holding none. `true` too where the
/// caller is not the custody service, which gets no fact at all.
pub(crate) async fn prove_custody<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    master: &dyn MasterSigner,
    epoch: u64,
) -> Result<bool, ClientError> {
    let seen = vault.record_seen(scid)?;
    let kept = vault.holder_fact(scid)?;
    let highest = seen.holder_facts.get(key_id).copied().unwrap_or(0).max(
        kept.filter(|fact| fact.key_id == key_id)
            .map_or(0, |fact| fact.n),
    );
    let n = next_fact_n(key_id, highest)?;
    let Some(signed) = executor.sign_holder_fact(Some(master.index()), n).await? else {
        return Ok(true);
    };
    let mut fact = HolderFact {
        sig: signed.sig,
        ..HolderFact::unsigned(scid, key_id, Some(master.index()), n)
    };
    fact.prove(master)?;
    Ok(vault.keep_holder_fact(&fact, epoch)?)
}

/// Whether the vault keeps master `index` of `scid` with no proven holder fact beside it.
fn kept_unproven(vault: &dyn Vault, scid: &str, index: u32) -> Result<bool, VaultError> {
    Ok(vault.master_index(scid)? == Some(index) && vault.holder_fact(scid)?.is_none())
}

/// This device's `holdsMaster` of `did` as the vault's custody, fenced by the custody
/// epoch. Only the operation that kept the key (a take's [`Vault::store_master`], a
/// [`Vault::promote_master`]) writes through here — never a bare re-attestation, which
/// asserts no custody. Each write names the index [`Vault::master_index`] authenticates
/// (`holdsMaster: true` with it, `false` when the vault keeps none). The custody epoch is
/// read before the index and again after each record read, before the put: where it moved,
/// that snapshot writes nothing. With the same key still kept the mark stops,
/// [`ClientError::CustodyMoved`], since a removal may have reserved it ([`remove_master`]
/// lists the interleavings); where the vault keeps something else now, the entry is written
/// again from that, so a `true` never stands for a copy a `remove_master` already took. Each
/// write carries the device's holder fact for the same index ([`Change::HolderFact`]): the
/// proven one the vault keeps, unchanged, so no write here needs the master. Public for a
/// custody service whose keep landed but whose mark write failed: it calls this again later,
/// and the write follows
/// what the vault keeps then. The device marked is the executor's own: refused
/// [`ClientError::Protocol`], with nothing written, when the executor's status does not
/// speak for `did` or names no key id.
pub async fn hold_mark<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    reader: &Reader<'_>,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    let scid = scid_of(did)?;
    let key_id = record::device_key_id(executor, did).await?;
    hold_mark_as(executor, vault, did, &scid, &key_id, reader, random)
        .await
        .map(|(version, _)| version)
}

/// [`hold_mark`] for a flow that already has `did`'s `scid` and this device's `key_id`.
pub(crate) async fn hold_mark_as<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    key_id: &KeyId,
    reader: &Reader<'_>,
    random: &dyn Random,
) -> Result<(u64, Option<u32>), ClientError> {
    write_custody(
        executor,
        vault,
        did,
        scid,
        key_id,
        reader,
        &[],
        None,
        None,
        random,
    )
    .await
}

/// The write behind [`hold_mark`]: `first` (a flow's own changes, such as this device's entry)
/// and then this device's `holdsMaster` as the vault keeps it, in one record write, fenced by
/// the custody epoch. `recovery_key` as in [`record::write_as`].
///
/// `unproven`: the index the flow installed and whose proof the vault refused
/// ([`prove_custody`] answered `false`). While the vault keeps that key with no proven fact
/// ([`kept_unproven`]), the entry is written `holdsMaster: false`, with no holder fact of this
/// write: the vault cannot back a claim, and the key is kept, so none says it keeps none.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn write_custody<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    key_id: &str,
    reader: &Reader<'_>,
    first: &[Change],
    recovery_key: Option<&Multikey>,
    unproven: Option<u32>,
    random: &dyn Random,
) -> Result<(u64, Option<u32>), ClientError> {
    for _ in 0..record::MAX_WRITES {
        // The epoch first: a custody change after it lands in `held` or in the re-read.
        let fenced = vault.custody_epoch(scid)?;
        let held = vault.master_index(scid)?;
        let mut changes = first.to_vec();
        changes.push(Change::HoldsMaster {
            key_id: key_id.to_string(),
            holds: HoldsMaster::No,
        });
        let withheld = match unproven {
            Some(index) => kept_unproven(vault, scid, index)?,
            None => false,
        };
        if !withheld {
            if let Some(kept) = held {
                // `Change::Holds` alone never lowers a stale `masterIndex`: the entry is
                // cleared first, so it ends naming exactly the index the vault keeps.
                changes.push(Change::Holds {
                    key_id: key_id.to_string(),
                    index: kept,
                });
            }
            // The device's own signed word, the one another device acts on.
            changes.push(Change::HolderFact { kept: held });
        }
        // Asked after each record read and before its put: a snapshot of the vault that is
        // no longer current writes nothing.
        let unmoved = |_: Option<&PrivateRecord>, _: &KelChain| {
            if vault.custody_epoch(scid)? == fenced {
                Ok(())
            } else {
                Err(ClientError::CustodyMoved)
            }
        };
        let written = record::write_checked(
            executor,
            vault,
            did,
            reader,
            &changes,
            recovery_key,
            &unmoved,
            random,
        )
        .await;
        // The same key still kept: a write that landed says so already, and one that did not
        // stops, since the epoch may have moved for a removal that reserved. Anything else
        // kept now is mirrored instead: that never claims a key a removal is giving up.
        let same = vault.master_index(scid)? == held;
        match written {
            Ok(written) if same => return Ok((written, held)),
            Err(ClientError::CustodyMoved) if !same => {}
            Ok(_) => {}
            Err(e) => return Err(e),
        }
    }
    Err(ClientError::RecordBusy)
}

/// Re-attests the record's recovery key with the current master key this device's vault
/// keeps — the write a device is refused with [`ClientError::RecoveryNeedsReattest`] while
/// the stored recovery pair is stale after a rotation. One unlock; the master signs the
/// record write itself ([`record::Reader::Master`]), so it attests the key the stored
/// record names. **It writes no `holdsMaster` mark**: a re-attestation asserts no custody —
/// an unlocked signer outlives its kept slot, so a mark here could re-advertise a copy a
/// `remove_master` on the shared vault already took, and the last other holder's only-copy
/// check would trust it. The holder mark comes only from the operation that kept the key
/// ([`hold_mark`]); a take's owed mark is [`complete_pending_mark`]'s. Answers the version
/// written.
pub async fn reattest_recovery<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    let scid = scid_of(did)?;
    master_log_of(executor, vault, did).await?;
    let unlocked = vault.unlock(&scid, MasterUse::Record, clock.now())?;
    record::write_as(
        executor,
        vault,
        did,
        &Reader::Master {
            master: &unlocked,
            clock,
        },
        &[],
        None,
        random,
    )
    .await
}

/// Completes the mark a pending take owes ([`Taken::record_pending`]), and any other
/// caller's `holdsMaster` write refused [`ClientError::RecoveryNeedsReattest`]: one unlock,
/// then this device's `holdsMaster` as the vault's custody, signed by the master the vault
/// keeps ([`record::Reader::Master`]) — the same write re-attests the record's recovery
/// pair when it is stale. The holder fact written is the one proven when the key was
/// installed ([`Vault::holder_fact`]); where the vault keeps none (a promote whose own mark
/// failed at the unlock or the signing), the unlocked master proves it first. The mark is fenced by the
/// custody epoch ([`hold_mark`]): it names the index the vault keeps when it lands, and a
/// `remove_master` that won meanwhile leaves the entry `holdsMaster: false` (a removal still
/// running answers [`ClientError::CustodyMoved`] or
/// [`ClientError::HolderFactSuperseded`]). There is no
/// persistent repair queue — a caller with a pending take must call this or [`complete_taken`]
/// (a later `refresh_master` may answer [`Refreshed::Current`] without repairing anything).
/// Answers the version written.
pub async fn complete_pending_mark<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    mark_by_master(executor, vault, did, None, clock, random)
        .await
        .map(|(version, _)| version)
}

/// [`complete_pending_mark`]. With `installed`, the custody epoch a promote just moved to,
/// the unlocked master also proves the holder fact first ([`prove_custody`]). Without it, the
/// same proof runs when the vault keeps no proven fact for its key ([`Vault::holder_fact`]):
/// a promote whose own mark failed at the unlock or the signing dropped the old key's fact and
/// proved none, and the repair is the one place that holds the master again. The epoch of that
/// proof is read before the unlock, so a custody change after it refuses the keep. A fact the
/// vault already keeps is carried forward unchanged.
async fn mark_by_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    installed: Option<u64>,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<(u64, Option<u32>), ClientError> {
    let scid = scid_of(did)?;
    let key_id =
        executor.status().await?.key_id.ok_or_else(|| {
            ClientError::Protocol("the executor's device key is in no log".into())
        })?;
    master_log_of(executor, vault, did).await?;
    let proof_epoch = match installed {
        Some(epoch) => Some(epoch),
        None => {
            let epoch = vault.custody_epoch(&scid)?;
            vault.holder_fact(&scid)?.is_none().then_some(epoch)
        }
    };
    let unlocked = vault.unlock(&scid, MasterUse::Record, clock.now())?;
    let mut unproven = None;
    if let Some(epoch) = proof_epoch {
        // Read first, for the highest fact `n` seen of this device. A record that does not
        // read fails the write below.
        let _ = record::read(executor, vault, did).await;
        // Custody that moved on keeps nothing, and the mark below follows the vault.
        let master = unlocked.signer(clock.now())?;
        if !prove_custody(executor, vault, &scid, &key_id, master, epoch).await? {
            unproven = Some(master.index());
        }
    }
    write_custody(
        executor,
        vault,
        did,
        &scid,
        &key_id,
        &Reader::Master {
            master: &unlocked,
            clock,
        },
        &[],
        None,
        unproven,
        random,
    )
    .await
}

/// Finishes a take that answered its mark owed ([`Taken::record_pending`]), with the key it
/// already took: [`complete_pending_mark`], then, once the record says so, the acknowledgement
/// of the take's message. `taken` answers as a take: `record`, `record_pending` (still `true`
/// when this write fails too) and `ack`. A take that owes nothing is left as it is.
pub async fn complete_taken<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    taken: &mut Taken,
    clock: &dyn Clock,
    random: &dyn Random,
) {
    if !taken.record_pending {
        return;
    }
    taken.record = mark_by_master(executor, vault, &taken.did, None, clock, random)
        .await
        .and_then(|mark| confirm_take(&mut taken.index, mark));
    taken.record_pending = taken.record.is_err();
    taken.ack = ack_recorded(executor, &taken.message_id, &taken.record).await;
}

/// What [`refresh_master`] found.
#[derive(Debug)]
pub enum Refreshed {
    /// The vault keeps the current master key.
    Current,
    /// A rotation of this device had staged the current master key and was cut off before it
    /// promoted it: the vault keeps a master key now, and the record marks this device
    /// holding it — by the master itself, re-attesting the recovery key, when the record's
    /// stored pair went stale with the rotation.
    Promoted {
        /// The index the vault keeps: the staged key's, or a newer one another app sharing
        /// the vault kept first.
        index: u32,
        /// The record write (`holdsMaster: true` with `index`; `false` where the vault
        /// refused the holder fact and keeps the key with none). The key is kept either way.
        record: Result<u64, ClientError>,
    },
    /// The current master key was waiting in this device's inbox: the vault keeps it now.
    /// A take whose record write was refused while the record's recovery pair waited on the
    /// new master is completed with it ([`complete_taken`]).
    Taken(Taken),
    /// None waited: the vault forgot the replaced key, and a `send-master` request (its id)
    /// asks a holder for the current one.
    Asked(String),
    /// The identity ended, so no master key is current and none is asked for: the vault forgot
    /// the key it kept.
    Ended,
    /// None waited, and the vault keeps no master key of the identity, cannot tell which one
    /// it keeps ([`Vault::master_index`] is `None`), or keeps a still-replaced key at another
    /// index than the one read (installed by another app in between: [`Forgot::Kept`]).
    /// Nothing was forgotten and nothing asked. A device that never held it asks with
    /// [`super::requests::ask_for_master`].
    Unknown,
}

/// A device whose vault may keep a replaced master key of `did`, its executor's identity, or a
/// staged one: brings the vault to the log's current master where it can, in this order.
///
/// 1. A key staged by a rotation on this computer (cut off between its publish and its
///    promote, or whose publish answer was lost), by its master index against the log's
///    current one: **equal**, promoted ([`Refreshed::Promoted`]; a promote another app on the
///    computer made first counts), once the log passed the vault's used-head mark and kept
///    event; **ahead**, left staged (a publish may still be on its way,
///    in this app or another one sharing the vault); **behind**, or the identity ended,
///    discarded (a later rotation superseded it, or its publish was refused long ago). The
///    promotion goes by index only: the words derive the key at each index, and the staged key
///    is not checked against the log's commitment. The `holdsMaster` write that follows is
///    fenced by the custody epoch ([`hold_mark`]). Where this call installed the key, the
///    master itself writes it, proves the holder fact and re-attests the recovery key. Where
///    another app promoted first, it goes as the device, or — when the
///    record's recovery pair went stale with the rotation — as the kept master.
/// 2. The vault keeps the current master: [`Refreshed::Current`].
/// 3. The identity has ended: no master is current, so none is taken and none asked for (the
///    store takes no request). The vault forgets the key it keeps ([`Refreshed::Ended`]).
/// 4. The current master waits in the inbox: taken ([`take_master`], [`Refreshed::Taken`]);
///    a take whose record write was refused [`ClientError::RecoveryNeedsReattest`] is
///    completed by [`complete_taken`] with the master just taken.
/// 5. The vault's key is **known** to be replaced ([`Vault::master_index`], authenticated,
///    names an index behind the log's current master): a `send-master` request asks a holder
///    for the current one, and then the vault forgets the old key ([`Refreshed::Asked`]), so
///    a post that fails leaves it for the next refresh.
///
/// Before a staged key is discarded or a kept one forgotten, the log is checked against the
/// vault's used-head mark and its kept event (`request::check_used`): a sibling branch, an ended
/// one included, folds like the real one and is refused ([`ClientError::ServedLog`],
/// [`ClientError::ForkedLog`]) with the key where it was. Each forget is
/// [`Vault::forget_master_at`] the custody epoch read with what the vault keeps, so a key another
/// app sharing the vault installed since, the same one included, is never removed. An unknown
/// index (`None`) never forgets a key: [`Refreshed::Unknown`].
pub async fn refresh_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Refreshed, ClientError> {
    let scid = scid_of(did)?;
    let chain = chain_of(executor, did).await?;
    let state = chain.state();
    let live = state.current_master().is_some();
    let current = u32::try_from(state.masters.len().saturating_sub(1))
        .map_err(|_| ClientError::Protocol("the log lists too many masters".into()))?;
    match vault.staged_index(&scid)? {
        // The rotation to it landed: promote (or another app on this computer did first).
        Some(staged) if live && staged == current => {
            // The promote replaces the kept key and takes the stage: only on a log the vault's
            // mark and kept event allow, one that still has the staged index current.
            let listed = state.masters.len();
            master_log_accepting(executor, vault, did, &|chain: &KelChain| {
                let state = chain.state();
                match state.current_master().is_some() && state.masters.len() == listed {
                    true => Ok(()),
                    false => Err(ClientError::Protocol(
                        "the log changed while the staged key was checked: nothing was promoted"
                            .into(),
                    )),
                }
            })
            .await?;
            let (mut index, installed) = super::rotate::promote(vault, &scid, staged)?;
            let record = async {
                // This call installed the key: the master itself writes the mark, so the
                // holder fact is proven while it is in hand.
                if installed.is_some() {
                    return mark_by_master(executor, vault, did, installed, clock, random).await;
                }
                let key_id = executor.status().await?.key_id.ok_or_else(|| {
                    ClientError::Protocol("the executor's device key is in no log".into())
                })?;
                match hold_mark_as(
                    executor,
                    vault,
                    did,
                    &scid,
                    &key_id,
                    &Reader::Executor,
                    random,
                )
                .await
                {
                    // The record's recovery pair went stale with the rotation that made this
                    // key current: a device write is refused rather than seal the record
                    // without it, so the master signs the fenced mark that re-attests it and
                    // lands it.
                    Err(ClientError::RecoveryNeedsReattest) => {
                        mark_by_master(executor, vault, did, None, clock, random).await
                    }
                    other => other,
                }
            }
            .await
            .map(|(version, held)| {
                index = held.unwrap_or(index);
                version
            });
            return Ok(Refreshed::Promoted { index, record });
        }
        // Behind the log (a later rotation superseded it, or its publish was refused long
        // ago), or the identity ended: it can never become current.
        Some(staged) if !live || staged < current => {
            check_used(vault, &scid, &chain, None)?;
            vault.discard_staged(&scid, staged, None)?
        }
        // Ahead of the log: a rotation's publish may be on its way (in this app or another one
        // sharing the vault). Left as it is; the rotating flow discards it when its publish is
        // refused, and the next stage replaces it.
        Some(_) | None => {}
    }
    // Read together, before the take: the forget below is bound to this custody state.
    let epoch = vault.custody_epoch(&scid)?;
    let kept = vault.master_index(&scid)?;
    if live && kept == Some(current) {
        return Ok(Refreshed::Current);
    }
    if !live {
        // No master is current, so none waits and the store takes no request.
        if kept.is_none() {
            return Ok(Refreshed::Unknown);
        }
        check_used(vault, &scid, &chain, None)?;
        return Ok(match vault.forget_master_at(&scid, epoch)? {
            Forgot::Forgot => Refreshed::Ended,
            Forgot::Kept(_) => Refreshed::Unknown,
        });
    }
    if let Some(mut taken) = take_master(executor, vault, random).await? {
        if taken.did == did {
            complete_taken(executor, vault, &mut taken, clock, random).await;
            return Ok(Refreshed::Taken(taken));
        }
    }
    match kept {
        Some(index) if index < current => {
            // Asked before the forget: a post that fails leaves the stale key, so the next
            // refresh asks again. `kept` was read before the take and the post, and another app
            // sharing the vault may have installed a key since (its take, or its promote), the
            // same index included: the forget holds only while the custody epoch read with
            // `kept` is unchanged, so it never takes a key installed after the check.
            check_used(vault, &scid, &chain, None)?;
            let id = executor
                .post_request(&ad4m_ldk::identity::DeviceRequestBody::SendMaster {}, None)
                .await?;
            match vault.forget_master_at(&scid, epoch)? {
                Forgot::Forgot => Ok(Refreshed::Asked(id)),
                Forgot::Kept(kept) => Ok(if kept == current {
                    Refreshed::Current
                } else {
                    Refreshed::Unknown
                }),
            }
        }
        _ => Ok(Refreshed::Unknown),
    }
}

/// Removes the master key of `did`, its executor's identity, from this device. Refused with
/// [`ClientError::OnlyCopy`] unless another device valid at the head holds the current master
/// key ([`another_copy`]): the record lists it as `holdsMaster: true` with the log's current
/// master index, its own holder fact says the same, and the log lets it keep the master key
/// ([`may_keep_master`]; the record's device kind grants nothing, any linked device can write
/// the record). The check runs on the
/// record version the write builds on, again after each stale version ([`record::write_if`]),
/// so of two holders removing it at once at most one does. Writes the record (this device
/// `holdsMaster: false`) before the vault forgets the key, so a failed write leaves the key
/// where it was; from the custody service, the same write carries this device's holder fact
/// that it keeps none, so a later writer that lists it as a holder again gets it no master
/// key.
///
/// Between the write and the forget it acknowledges every master-key message waiting in this
/// device's inbox ([`ViaExecutor::waiting_masters`]): a take whose record write failed leaves
/// its message there, and a later take would store the removed key again. A failed read or
/// acknowledgement is the answer, with the key still in the vault, so the caller calls again.
/// A key a holder sends after the removal is a new delivery. Only [`crate::WithEncKey`] names a
/// message's kind, so through a plain executor connection the removal acknowledges nothing: no
/// app takes a master key through one.
///
/// The removal first reserves ([`Vault::reserve_removal`]), which moves the custody epoch;
/// the forget is [`Vault::forget_master_at`] that epoch, so a key another app sharing the
/// vault installed since, the same one included, is never removed. Answers the record
/// version written.
///
/// A [`Vault::master_index`] of `None` is no key, or a key whose index the vault cannot tell:
/// nothing is forgotten and the answer is [`ClientError::Protocol`]. The staged key at or
/// behind the log and the retry list of `did` are still cleared, as after a forget: a removal
/// whose forget landed and whose mark failed leaves them, and no retry would reach them
/// otherwise. The record says already that this device keeps none. A removal over a vault that
/// keeps no key of `did` answers the same. The [`Forgot::Kept`] answer clears neither: a key is
/// kept, and its owed pushes can still be sent.
///
/// # Against a holder mark and a proof on the same computer
///
/// A holder mark ([`hold_mark`]) reads the custody epoch, then what the vault keeps, then the
/// record, then the epoch again, then writes. The store takes only the stored version plus
/// one. So, by where the reservation falls:
///
/// - **Between the mark's first epoch read and its second:** the mark writes nothing. With the
///   same key still kept it answers [`ClientError::CustodyMoved`]; with the key gone or
///   another one kept it starts again from that.
/// - **After the mark's second epoch read, before its put:** the mark's record read is older
///   than the removal's write, so the two compete for one version. Mark first: the removal
///   reads again, repeats the only-copy check and writes over it. Removal first: the mark's put
///   is stale, it reads again, and the epoch check above stops it.
/// - **A mark that begins after the reservation, its put before the removal's:** it may say the
///   key is held, which is still true; the removal writes over it.
/// - **A mark that begins after the removal's write, before the forget:** the proven fact it
///   would carry is older than the removal's `holdsMaster: false`, so it is refused
///   [`ClientError::HolderFactSuperseded`]. (A removal outside the custody service signs no
///   fact; there this mark can say "held" until the forget, after which the removal marks
///   again.)
/// - **A flow with the master that stored the key before the reservation and proves after it:**
///   [`Vault::keep_holder_fact`] refuses the proof, so no kept fact is newer than the
///   removal's.
/// - **A key stored after the reservation:** new custody. The forget answers [`Forgot::Kept`],
///   the record is marked from that key, and the removal answers
///   [`ClientError::CustodyMoved`] with its retry list kept: the caller removes again.
pub async fn remove_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    let scid = scid_of(did)?;
    let own =
        executor.status().await?.key_id.ok_or_else(|| {
            ClientError::Protocol("the executor's device key is in no log".into())
        })?;
    // Before the record is read: holder marks and proofs that began before this stop, and the
    // forget below holds only while this custody state lasts.
    let reserved = vault.reserve_removal(&scid)?;
    let (events, log_chain) = log_of(executor, did).await?;
    let check = |record: Option<&PrivateRecord>, chain: &KelChain| {
        // The events may lag the chain the write read; a key `add`ed since is no copy yet.
        if record.is_some_and(|r| another_copy(r, &events, chain, &own)) {
            Ok(())
        } else {
            Err(ClientError::OnlyCopy)
        }
    };
    // The device's own word goes with the mark: no writer can make it a holder again.
    let changes = [
        Change::HoldsMaster {
            key_id: own.clone(),
            holds: HoldsMaster::No,
        },
        Change::HolderFact { kept: None },
    ];
    record::write_if(executor, vault, did, &changes, &check, random).await?;
    // After the only-copy check, which the write carries, and before the forget: a stop here
    // leaves the key in the vault, never a removed key waiting to be taken again.
    for id in executor.waiting_masters().await? {
        executor.inbox_ack(&id).await?;
    }
    // Compare-and-delete on the epoch the reservation moved to: a key another
    // app sharing the vault installed since (a duplicate delivery of the same master taken, a
    // promote) is never removed, whatever its index, since the check did not see it. An
    // unknown index (`None`) forgets nothing, and is no removal either: a key may be kept.
    if vault.master_index(&scid)?.is_none() {
        // A removal whose forget landed and whose later step failed finds the vault empty: its
        // cleanup still runs, so the stage and the retry list do not outlive the key.
        clear_after_removal(vault, &scid, &log_chain)?;
        return Err(ClientError::Protocol(
            "the vault cannot tell which master key it keeps, if any: none was forgotten".into(),
        ));
    }
    let forgot = vault.forget_master_at(&scid, reserved)?;
    // A holder mark that read the custody before this forget (between the write above and
    // here) may have written `true` back, and a copy installed since the reservation (a
    // take, a promote) is kept: mark again from what the vault keeps now.
    let (version, _) =
        hold_mark_as(executor, vault, did, &scid, &own, &Reader::Executor, random).await?;
    if let Forgot::Kept(_) = forgot {
        // Nothing was forgotten: the person removes again.
        return Err(ClientError::CustodyMoved);
    }
    clear_after_removal(vault, &scid, &log_chain)?;
    Ok(version)
}

/// What a removal leaves behind: a stage at or behind `chain`'s current master, which the next
/// refresh would promote or keep, bringing back the key the person removed (one ahead is a
/// rotation in flight, and its owner decides), and the retry list of `scid`, whose pushes need
/// a key. Safe whether or not the vault keeps a key; it claims no deletion.
fn clear_after_removal(vault: &dyn Vault, scid: &str, chain: &KelChain) -> Result<(), ClientError> {
    let current = chain.state().masters.len().saturating_sub(1);
    if let Some(staged) = vault.staged_index(scid)? {
        if usize::try_from(staged).is_ok_and(|staged| staged <= current) {
            vault.discard_staged(scid, staged, None)?;
        }
    }
    for push in vault.pending_pushes()? {
        if push.scid == scid {
            vault.push_done(&push)?;
        }
    }
    Ok(())
}

/// Whether `record` lists a device other than `own` that holds the current master key of
/// `chain`: `holdsMaster: true` with `masterIndex` the index of the log's current master (an
/// entry without an index, or with an older one, proves no current copy), the same said by the
/// device's own holder fact ([`held_master`], which also needs its key valid at the head), and
/// let keep it by the log `events` ([`may_keep_master`]).
pub(crate) fn another_copy(
    record: &PrivateRecord,
    events: &[Event],
    chain: &KelChain,
    own: &str,
) -> bool {
    let state = chain.state();
    let Some(current) = state
        .current_master()
        .and_then(|_| u32::try_from(state.masters.len() - 1).ok())
    else {
        return false;
    };
    record.devices.iter().any(|(id, entry)| {
        id != own
            && entry.holds_master == HoldsMaster::Yes
            && entry.master_index == Some(current)
            && held_master(chain, id, entry) == Some(current)
            && may_keep_master(events, id)
    })
}
