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
//! in the record, with its signed holder fact
//! ([`ad4m_identity_core::record::HolderFact`], which the executor signs for the custody
//! service only, so another caller's entry has none; [`hold_mark`], fenced by the custody
//! epoch, so the mark never stands for a copy a `remove_master` on the shared vault already
//! took), and only then acknowledges the message: until the record says so, the message is
//! what brings the next take back to write it. A write refused because the record's recovery
//! pair is stale after a rotation ([`ClientError::RecoveryNeedsReattest`]) leaves the key
//! stored and the message in place, and the take answers the marking owed
//! ([`Taken::record_pending`]): [`complete_pending_mark`] signs the fenced mark with the
//! master just taken, re-attesting the recovery key and landing the mark, and
//! [`refresh_master`] makes it on such a take and then acknowledges.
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
//! false`, with its own fact saying so, first; then every master-key message waiting in this
//! device's inbox is acknowledged, so a later take cannot bring the removed key back; then the
//! vault forgets the key and its retry list for the identity. The check runs on the version the record write builds on, again after
//! each stale version, so two holders removing it at once leave one copy.

use ad4m_identity_core::build::Signer;
use ad4m_identity_core::inbox::{InboxAddress, InboxError, MASTER_TTL_S};
use ad4m_identity_core::link::may_keep_master;
use ad4m_identity_core::record::{held_master, HoldsMaster, PrivateRecord, RecordError};
use ad4m_identity_core::{Event, KelChain, KeyId};
use ad4m_ldk::identity::InboxWrite;

use crate::executor::{ExecutorRpc, RpcError, ViaExecutor};
use crate::record::{self, Change, Reader};
use crate::request::{
    body_bytes, chain_of, check_used, log_of, master_at_head, master_log_of, master_request,
    scid_of, store_of, MasterPosition,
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

/// The master key a device took: the vault keeps it, whatever the two fields below say.
#[derive(Debug)]
pub struct Taken {
    pub did: String,
    /// The index of the master key the vault keeps now: the key taken, or a newer one the
    /// vault already kept ([`Vault::store_master`] never replaces a newer kept key).
    pub index: u32,
    /// The record write that marks this device `holdsMaster: true` with `index`, or the version
    /// that says so already. The vault keeps the key either way. On an error the message stays
    /// in the inbox, and the next [`take_master`] takes it again.
    pub record: Result<u64, ClientError>,
    /// The record's `holdsMaster` write is still owed: refused
    /// [`ClientError::RecoveryNeedsReattest`], since the record's recovery pair went stale
    /// with a rotation and waits for the new master's attestation. The key is stored and the
    /// message stays in the inbox; [`complete_pending_mark`], which [`refresh_master`] makes on
    /// a take that answers so, re-attests and lands the mark. There is no persistent repair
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

/// Who seals a push.
#[derive(Clone, Copy)]
pub(crate) enum Sealer<'a> {
    /// The vault's master key, for as long as its unlock lasts.
    Unlocked(&'a Unlocked),
    /// The master key the 12 words derive: a rotation's hand-over, which opens no unlock.
    Words(&'a KeySigner),
}

impl<'a> Sealer<'a> {
    /// The signer at `now`.
    fn signer(self, now: u64) -> Result<&'a dyn MasterSigner, VaultError> {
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
    let record = mark_offered(executor, vault, did, vec![key_id.to_string()], random).await;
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
/// `true` counts only for the master pushed (the log's current one) or a later one: a device
/// whose entry says `true` with the index of a replaced master holds a stale key and is
/// offered the current one like any other ([`Change::Offered`]).
pub(crate) async fn mark_offered<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    mut key_ids: Vec<KeyId>,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    // The master pushed is the log's current one; a rotation landing between this read and the
    // write leaves a take of the newer master standing all the same (`Change::Offered`).
    let current = chain_of(executor, did)
        .await?
        .state()
        .masters
        .len()
        .saturating_sub(1);
    let current = u32::try_from(current)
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
        retried.record = Some(mark_offered(executor, vault, did, offered, random).await);
    }
    Ok(retried)
}

/// The device's side, after its own unlock: takes the master key sealed to its enc key
/// (`identity.takeMaster`, which only [`crate::WithEncKey`] answers), checks that it is the
/// current master of the log as this app folds it, keeps it in `vault`, marks this device
/// `holdsMaster: true` in the record ([`hold_mark`], fenced by the custody epoch), and then
/// acknowledges the message. `None` when no master key waits. A key that does not check, a
/// vault that refuses it, or a record write that fails ([`Taken::record`]) leaves the message
/// for the next try; a write refused [`ClientError::RecoveryNeedsReattest`] — the record's
/// recovery pair waiting on the new master — is also answered owed ([`Taken::record_pending`]),
/// and [`complete_pending_mark`] completes it. A repeat of a take whose record write landed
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
    let chain = chain_of(executor, &taken.did).await?;
    let state = chain.state();
    let wrong = || ClientError::Inbox(InboxError::Master(taken.index));
    let listed = state.masters.get(taken.index as usize).ok_or_else(wrong)?;
    let key = KeySigner::new(taken.secret.expose(), taken.index).key();
    if key != listed.sign || state.current_master().map(|m| &m.id) != Some(&listed.id) {
        return Err(wrong());
    }
    let key_id =
        executor.status().await?.key_id.ok_or_else(|| {
            ClientError::Protocol("the executor's device key is in no log".into())
        })?;
    // Another app sharing the vault may keep a newer master already (its own take or promote
    // landed while this take was in flight): the older key never replaces it, and the answer
    // and the record name the index the vault keeps.
    let mut index = match vault.store_master(&scid, taken.index, taken.secret)? {
        Stored::Stored => taken.index,
        Stored::AlreadyNewer { kept } => kept,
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
            let written = hold_mark_as(
                executor,
                vault,
                &taken.did,
                &scid,
                &key_id,
                &Reader::Executor,
                random,
            )
            .await;
            // The mark names the index the vault kept when it landed, which can be a later
            // one than `store_master` reported: another app can promote between the store and
            // the mark. The no-write path above already proved `index`.
            if written.is_ok() {
                if let Some(kept) = vault.master_index(&scid)? {
                    index = kept;
                }
            }
            written
        }
    };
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

/// This device's `holdsMaster` of `did` as the vault's custody, fenced by the custody
/// epoch. Only the operation that kept the key (a take's [`Vault::store_master`], a
/// [`Vault::promote_master`]) writes through here — never a bare re-attestation, which
/// asserts no custody. Each write names the index [`Vault::master_index`] authenticates
/// (`holdsMaster: true` with it, `false` when the vault keeps none), with the custody
/// epoch read before it and again after: while it moved under a write, a custody
/// operation won in between — a removal the record may not advertise past, or another
/// app's store — and the entry is written again from what the vault keeps then, so a
/// `true` never stands for a copy a `remove_master` already took. Each write carries the
/// device's holder fact for the same index, signed by its device key, when the caller is
/// the custody service ([`ViaExecutor::sign_holder_fact`]). Public for a custody service whose
/// keep landed but whose mark write failed: it calls this again later, and the write follows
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
    hold_mark_as(executor, vault, did, &scid, &key_id, reader, random).await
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
) -> Result<u64, ClientError> {
    for _ in 0..record::MAX_WRITES {
        // The epoch first: a custody change after it lands in `held` or in the re-read.
        let fenced = vault.custody_epoch(scid)?;
        let held = vault.master_index(scid)?;
        let mut changes = vec![Change::HoldsMaster {
            key_id: key_id.clone(),
            holds: HoldsMaster::No,
        }];
        if let Some(kept) = held {
            // `Change::Holds` alone never lowers a stale `masterIndex`: the entry is
            // cleared first, so it ends naming exactly the index the vault keeps.
            changes.push(Change::Holds {
                key_id: key_id.clone(),
                index: kept,
            });
        }
        // The device's own signed word, the one another device acts on.
        changes.push(Change::HolderFact { kept: held });
        let written =
            record::write_as(executor, vault, did, reader, &changes, None, random).await?;
        if vault.custody_epoch(scid)? == fenced {
            return Ok(written);
        }
        // Custody moved under the write: mirror what it moved to.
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
    let signer = unlocked.signer(clock.now())?;
    record::write_as(
        executor,
        vault,
        did,
        &Reader::Master {
            master: signer,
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
/// pair when it is stale. The mark is fenced by the custody epoch ([`hold_mark`]): it
/// names the index the vault keeps when it lands, and a `remove_master` that won meanwhile
/// leaves the entry `holdsMaster: false`. There is no persistent repair queue — a caller
/// with a pending take must call this (a later `refresh_master` may answer
/// [`Refreshed::Current`] without repairing anything). Answers the version written.
pub async fn complete_pending_mark<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    let scid = scid_of(did)?;
    let key_id =
        executor.status().await?.key_id.ok_or_else(|| {
            ClientError::Protocol("the executor's device key is in no log".into())
        })?;
    master_log_of(executor, vault, did).await?;
    let unlocked = vault.unlock(&scid, MasterUse::Record, clock.now())?;
    let signer = unlocked.signer(clock.now())?;
    hold_mark_as(
        executor,
        vault,
        did,
        &scid,
        &key_id,
        &Reader::Master {
            master: signer,
            clock,
        },
        random,
    )
    .await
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
        /// The record write (`holdsMaster: true` with `index`). The key is kept either way.
        record: Result<u64, ClientError>,
    },
    /// The current master key was waiting in this device's inbox: the vault keeps it now.
    /// A take whose record write was refused while the record's recovery pair waited on the
    /// new master is completed with it ([`complete_pending_mark`]).
    Taken(Taken),
    /// None waited: the vault forgot the replaced key, and a `send-master` request (its id)
    /// asks a holder for the current one.
    Asked(String),
    /// None waited, and the vault keeps no master key of the identity, cannot tell which one
    /// it keeps ([`Vault::master_index`] is `None`), or keeps a still-replaced key at another
    /// index than the one read (installed by another app in between: [`Forgot::Kept`]).
    /// Nothing was asked. An ended identity's replaced key is forgotten on this path and
    /// nothing is asked, because the log has no master left to send one. A device that never
    /// held it asks with [`super::requests::ask_for_master`].
    Unknown,
}

/// A device whose vault may keep a replaced master key of `did`, its executor's identity, or a
/// staged one: brings the vault to the log's current master where it can, in this order.
///
/// 1. A key staged by a rotation on this computer (cut off between its publish and its
///    promote, or whose publish answer was lost), by its master index against the log's
///    current one: **equal**, promoted ([`Refreshed::Promoted`]; a promote another app on the
///    computer made first counts); **ahead**, left staged (a publish may still be on its way,
///    in this app or another one sharing the vault); **behind**, or the identity ended,
///    discarded (a later rotation superseded it, or its publish was refused long ago). The
///    promotion goes by index only: the words derive the key at each index, and the staged key
///    is not checked against the log's commitment. The `holdsMaster` write that follows is
///    fenced by the custody epoch ([`hold_mark`]) and goes as the device, or — when the
///    record's recovery pair went stale with the rotation — as the promoted master itself,
///    re-attesting it ([`complete_pending_mark`]).
/// 2. The vault keeps the current master: [`Refreshed::Current`].
/// 3. The current master waits in the inbox, and a master is current: taken
///    ([`take_master`], [`Refreshed::Taken`]); a take whose record write was refused
///    [`ClientError::RecoveryNeedsReattest`] is completed by [`complete_pending_mark`] with
///    the master just taken. An ended identity skips this read: its device key is no longer
///    valid at the head, and the log has no current master a take would accept.
/// 4. The vault's key is **known** to be replaced ([`Vault::master_index`], authenticated,
///    names an index behind the log's current master, or the identity has ended): the vault
///    forgets it — [`Vault::forget_master_at`] the custody epoch read with `kept`, so a key
///    another app sharing the vault installed since, the same one included, is never removed
///    — and a `send-master` request asks a holder for
///    the current one ([`Refreshed::Asked`]). An ended identity has no master to ask, so the
///    kept key is forgotten without a post ([`Refreshed::Unknown`]). An unknown index (`None`)
///    never forgets a key: [`Refreshed::Unknown`].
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
            let index = super::rotate::promote(vault, &scid, staged)?;
            let record = async {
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
                    // without it, so the promoted master signs the fenced mark that
                    // re-attests it and lands it.
                    Err(ClientError::RecoveryNeedsReattest) => {
                        complete_pending_mark(executor, vault, did, clock, random).await
                    }
                    other => other,
                }
            }
            .await;
            return Ok(Refreshed::Promoted { index, record });
        }
        // Behind the log (a later rotation superseded it, or its publish was refused long
        // ago), or the identity ended: it can never become current.
        Some(staged) if !live || staged < current => vault.discard_staged(&scid, staged, None)?,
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
    // An ended log has no current master, and ending it revokes this device key, so the
    // sealed inbox read is refused. A take accepts only the current master, so nothing there
    // could be kept; the forget below still runs.
    if live {
        if let Some(mut taken) = take_master(executor, vault, random).await? {
            if taken.did == did {
                // The take stored the key though its record write was refused: the record's
                // recovery pair waited on the new master's attestation. The repair re-attests it
                // and lands the held mark, fenced by the custody epoch; the message is
                // acknowledged only then.
                if taken.record_pending {
                    taken.record = complete_pending_mark(executor, vault, did, clock, random).await;
                    taken.record_pending = taken.record.is_err();
                    taken.ack = ack_recorded(executor, &taken.message_id, &taken.record).await;
                }
                return Ok(Refreshed::Taken(taken));
            }
        }
    }
    match kept {
        Some(index) if index < current || !live => {
            // `kept` was read before the take. Another app sharing the vault may have
            // installed a key since (its take, or its promote), the same index included: the
            // forget holds only while the custody epoch read with `kept` is unchanged, so it
            // never takes a key installed after the check.
            // Posted before the forget when a master is current: a post that fails leaves the
            // key, and the next refresh asks again. An ended identity has no master to ask, and
            // the store refuses the post, so the key is forgotten directly. The forget still
            // holds only while the epoch read with `kept` is unchanged, so a key installed
            // during the post survives.
            let asked = if live {
                Some(
                    executor
                        .post_request(&ad4m_ldk::identity::DeviceRequestBody::SendMaster {}, None)
                        .await?,
                )
            } else {
                None
            };
            match vault.forget_master_at(&scid, epoch)? {
                Forgot::Forgot => Ok(match asked {
                    Some(id) => Refreshed::Asked(id),
                    None => Refreshed::Unknown,
                }),
                Forgot::Kept(kept) => Ok(if live && kept == current {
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
/// The forget is [`Vault::forget_master_at`] the custody epoch read before the
/// check, so a key another app sharing the vault installed in between, the same one
/// included, is never removed. Answers the
/// record version written.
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
    // Before the only-copy check: the forget below holds only while this custody state lasts.
    let epoch = vault.custody_epoch(&scid)?;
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
    let version = record::write_if(executor, vault, did, &changes, &check, random).await?;
    // After the only-copy check, which the write carries, and before the forget: a stop here
    // leaves the key in the vault, never a removed key waiting to be taken again.
    for id in executor.waiting_masters().await? {
        executor.inbox_ack(&id).await?;
    }
    // Compare-and-delete on the custody epoch read before the only-copy check: a key another
    // app sharing the vault installed since (a duplicate delivery of the same master taken, a
    // promote) is never removed, whatever its index, since the check did not see it; an
    // unknown index (`None`) forgets nothing.
    let mut version = version;
    if vault.master_index(&scid)?.is_some()
        && matches!(vault.forget_master_at(&scid, epoch)?, Forgot::Forgot)
    {
        // A holder mark that read the custody before this forget (between the write above and
        // here) may have written `true` back: mark again from what the vault keeps now, so the
        // record matches the vault once the key is gone. A copy installed since (a take, a
        // promote) moved the epoch and is marked `true` with its index.
        version =
            hold_mark_as(executor, vault, did, &scid, &own, &Reader::Executor, random).await?;
    }
    // A stage at or behind the log would be promoted or kept by the next refresh, bringing back
    // the key the person just removed. One ahead is a rotation in flight: its owner decides.
    let current = log_chain.state().masters.len().saturating_sub(1);
    if let Some(staged) = vault.staged_index(&scid)? {
        if usize::try_from(staged).is_ok_and(|staged| staged <= current) {
            vault.discard_staged(&scid, staged, None)?;
        }
    }
    for push in vault.pending_pushes()? {
        if push.scid == scid {
            vault.push_done(&push)?;
        }
    }
    Ok(version)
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
