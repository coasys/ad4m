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
//! ([`crate::KeyCalls::take_master`], answered by [`crate::WithEncKey`] from the sealed inbox, or on a
//! phone by `ViaStore` from the store's inbox, both through one `take_from`; the executor
//! opens nothing), checks it against its own fold of the log, notes the mark it owes
//! (an intent, before the key exists), keeps it in the vault — under the vault's
//! never-go-back rule, so an older key taken late never replaces a newer one already kept —
//! marks itself `holdsMaster: true` with the `masterIndex` the vault keeps in the record
//! ([`hold_mark`], fenced by the custody epoch and the note, so the mark never stands for a
//! copy a `remove_master` on the shared vault already took), then clears the note, and only
//! then acknowledges the message: until the record says so, the message is what brings the
//! next take back to write it. A mark that follows a vault which no longer keeps the key, or
//! cannot say which it keeps, confirms nothing ([`ClientError::CustodyMoved`]) and the
//! message stays. A record write that fails leaves the key stored, the note and the message
//! in place. When the write is refused because the record's recovery pair is stale after a
//! rotation ([`ClientError::RecoveryNeedsReattest`]), the take answers the marking owed
//! ([`Taken::record_pending`]): [`complete_taken`] signs the fenced mark with the master just
//! taken, re-attesting the recovery key and landing the mark, and then acknowledges;
//! [`refresh_master`] calls it on such a take.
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
//! **The custody note** ([`CustodyNote`], kept by the vault per identity and per device key
//! id, so two apps with their own executors on one shared vault never read each other's). The
//! note is a stack of layers. Each operation puts one layer on top and keeps the note below in
//! that layer. Each layer has a random token ([`crate::NoteToken`]). An operation changes,
//! removes or clears only its own layer, found by its token, with a compare-and-swap of the
//! whole note. It never puts back a note that another operation owns. The one exception is what
//! a removal owes the other apps (below). The layers:
//!
//! - an **intent** ([`CustodyNote::MarkOwed`], `acquired: false`): an acquisition read the
//!   custody epoch and will store or promote a key. An intent proves nothing. It never lets a
//!   mark say `holdsMaster: true`, and a release below it stays in effect.
//! - a **receipt** (`MarkOwed`, `acquired: true`): this operation's own store or promote
//!   answered [`crate::Stored::Stored`], or a removal owes this device its mark again. Only a
//!   receipt lets a mark say `holdsMaster: true`, and only for its own index, while the vault
//!   keeps that index. A `create`'s receipt also carries the words' recovery key. A version
//!   without a recovery pair does not clear it ([`clear_own`]), and the key goes only into a
//!   record that names none, so one installed since stays.
//! - a **release** ([`CustodyNote::Released`]): a removal read the custody epoch and will
//!   forget the key at it.
//!
//! The standing of the note ([`CustodyNote::standing`]) comes from the top: open intents are
//! passed over, and the first release or receipt decides.
//!
//! The lifecycle:
//!
//! - **take** ([`take_master`]): read the custody epoch → push the intent with it → store the
//!   key → settle ([`settle`]: a receipt when this store answered `Stored`, else the intent is
//!   removed; a take whose store fails leaves it) → mark → clear when the mark met this receipt
//!   ([`clear_own`]: the receipt and the layers below it go) → ack the inbox message when the
//!   record write passed. A rotation's promote or store
//!   ([`super::rotate::rotate`], a restore's enrolment), a `create`'s store (before its publish)
//!   and the promote of a staged rotation in [`refresh_master`] do the same around their
//!   acquisition. A promote that another app made first is not an acquisition of this device:
//!   its intent is removed. A rotation, restore or `create` whose store or promote failed
//!   removes its intent only where the vault does not keep that index ([`abandon`]).
//! - **remove** ([`remove_master`]): read the custody epoch → push the release with it → read
//!   the epoch again (when it moved, a store came between: the release is removed and the
//!   steps start again) → record `holdsMaster: false`, only while the release is still the top
//!   layer → acknowledge the waiting master-key messages → forget at that epoch → mark again
//!   from the vault and the note. A removal that is
//!   refused or fails removes only its own release, wherever it is. A forget that finds a key
//!   installed since ([`Forgot::Kept`]) released nothing: the release is removed and the
//!   record is marked from the vault and the note in place. A removal that finished retires
//!   the releases below its own ([`retire_below`]): each is removed or superseded by a receipt
//!   whenever the newer release goes, so no flow can see them again, and repeat
//!   removals on an empty vault keep one release. Intents and receipts stay.
//! - **repair** ([`refresh_master`], on a vault that keeps the current master): a `MarkOwed`
//!   note first takes a master key that still waits in the inbox (an acquisition cut off
//!   before its ack). A note that stands released never marks. A note that has not landed
//!   (open intents only, or a receipt for another index than the vault keeps) and holds no
//!   intent for the kept index is cleared, a removal pending or not, and counts as no note.
//!   A note that has landed ([`CustodyNote::landed`]), or holds such an intent, is left as it
//!   is while a removal of the vault is pending (the vault's release, below). Else a landed
//!   note marks this device. Such an intent owes the mark only where this device's own holder
//!   fact says that it keeps none ("A lost key", below): it becomes a receipt. Else it proves
//!   nothing, and is cleared only after a proven mark that this repair wrote
//!   ([`Marked::met`]), or where the record does not list this device holding on this vault.
//!   Until then the repair goes on as with no note, and writes a listed entry again even when it
//!   shows the mark. With no note, only a device that the
//!   record lists `holdsMaster: true` on this vault already, and whose own holder fact says that
//!   it keeps a key in this vault ([`keeps_here`]), is re-attested or carried forward.
//!   An entry on another vault, or without a vault id, is not carried. A device with
//!   no note that the record does not list holding never unlocks or prompts.
//!
//! **What a removal owes the other apps** ([`owe_restore`]). A removal's write also marks
//! `false` the other device keys on this vault, and those apps asked for nothing. So before that
//! write the removal puts a receipt, for the index the vault keeps, on the note of each whose
//! own holder fact says that it keeps a key in this vault ([`keeps_here`]): under its open
//! intents, and never over its release. Any linked device can write an entry's `holdsMaster` and
//! `vault`, so those fields alone earn no receipt. A removal that releases nothing marks every
//! entry it cleared again, one that says `true` already included, and then takes its receipts
//! out. Where that fails too (the store stays
//! down, or the app stops before the forget), the receipt stays and that app's own refresh makes
//! the mark while the vault keeps the key, as for any mark it owes. That mark is written even when
//! the entry says `true` already: a store between the removal's custody check and its write
//! ends the vault's release while that write is still on its way. A removal that forgot the key takes out what removals owed, its own and those of
//! earlier attempts ([`retire_forgotten`]). Limits: like any receipt it is for one index, so a
//! rotation before that refresh ends it, and the entry stays `false`. After a removal that was
//! cut off, the vault's release (below) keeps the refresh from marking until the custody epoch
//! moves. A removal cut off between its forget and taking them out leaves them until a later
//! removal on the vault finishes; meanwhile they can mark only while the vault keeps that
//! index again.
//!
//! **Which layer wins.** A receipt removes the releases above it whose epoch is not later than
//! its intent's ([`commit_own`]): its store moved the epoch past them, so their forget cannot
//! take its key. A release with a later epoch stays above the receipt and wins. A receipt also
//! defeats every release below it (written before its intent, so before its store). A removal
//! that reads the epoch, and then sees it move, starts again: so its release never goes over a
//! store that it did not see.
//!
//! **The vault's release.** A removal also puts its release on the note of the vault itself
//! ([`VAULT_NOTE`]), after its own and before its record write. Every app sharing the vault
//! reads it. It holds while its epoch is the current custody epoch ([`vault_emptying`]); a
//! store, a promote or a forget moves the epoch past it. The removal takes it out right after
//! its forget, and on every failure before it takes out its own release. A removal cut off
//! before that leaves it: marks on the vault under-claim until the epoch moves, or until the
//! same device's next removal retires it with its older releases. A refresh never takes it
//! out: it cannot tell a removal that was cut off from one still in flight in another flow of
//! the same app.
//!
//! **The mark** ([`hold_mark`]) writes `holdsMaster: true` with the vault id only for a
//! receipt whose index the vault keeps, while the vault's release does not hold, and `false`
//! for a release or for a vault that keeps no key. Otherwise it leaves
//! the device's holding unchanged: a key in a shared vault without a receipt of this device can
//! be another device's, and a key in a vault that a removal is emptying can be gone soon.
//!
//! **A lost key.** A vault can lose its key with no removal: it is wiped, or the app is
//! installed again and the device key survives. The record then still lists the device holding,
//! and another holder's removal counts that entry. So a [`refresh_master`] that finds no key
//! lists its own device `false`, with its "keeps none" fact ([`sweep_emptied`]). A read that
//! must not acquire a key or prompt (a device list) calls [`unlist_lost_master`], which makes
//! that write and nothing else: a refresh takes a master key that waits in the inbox. A caller
//! that is not the custody service writes the `false` without the fact, and the next such call
//! of the custody service writes the fact. A device that can no longer sign writes nothing: it
//! counts until the log revokes it.
//!
//! That `false` never lands over a key acquired again. [`sweep_emptied`] checks the vault on the
//! version its write builds on, and the store takes only that version plus one. So an
//! acquisition writes its mark before it clears its receipt, even when the record lists the
//! device so already ([`take_master`], [`repair_mark`]): a sweep that checked before the key
//! was back meets a newer version, checks again and writes nothing, or lands first and the mark
//! replaces it.
//!
//! The device's custody note does not stop a sweep. An intent or a receipt can stay on it for
//! good: its take stopped, or its mark failed, and then the vault lost the key. Nothing in the
//! vault tells such a layer from one of an acquisition still running, since a store is bound to
//! no custody epoch. A guard on the note would not order the two either: a sweep that read the
//! note just before the intent can put its `false` at any later time, so the version rule above
//! and the repair below must hold for it already. The sweep leaves the note as it is.
//!
//! A promote cut off before its receipt (a rotation's or a restore's too) wrote no mark, so a
//! sweep that was on its way can land its `false` over the key now kept. The next
//! [`refresh_master`] closes both orders ([`repair_mark`]). When the `false` landed first, the
//! device's open intent for the kept index beside its own "keeps none" fact owes the mark. When
//! it has not landed yet, a listed entry is carried to the kept index, and that newer version
//! stops it. The intent stays until that write lands with its proof, so a `false` that lands
//! first (under the write, or after it failed) is repaired from the intent. A `false` written without the fact
//! is the exception: the intent is cleared and the entry stays `false`.
//!
//! Why a mark never outlives a release (a happens-before argument, not one atomic step): every
//! holder mark reads the note again inside its record write, after the record version it
//! builds on was read ([`record::write_if`]). A removal writes its release before its
//! `false`. So a `true` either builds on a version older than the `false` — and the `false`,
//! written on a newer version, replaces it — or it read that version after the `false`
//! landed, hence after the release was written, and its check sees the release and writes
//! `false` instead. The same holds for the vault's release and the marks through every other
//! device key on the vault: the removal writes it before its `VaultEmptied` write, so a
//! sibling's `true` either builds on a version that write replaces, or its check sees the
//! vault's release and writes no `true`. So while a removal of the vault can still forget the
//! key, no other removal counts an entry on that vault as a copy.
//!
//! **After a rotation** ([`refresh_master`]): a device whose own rotation was cut off after
//! its publish promotes the key its vault staged once the log's current master index is the
//! staged one, leaves a key staged ahead of the log (its publish may still land) and discards
//! one behind it; a device whose vault keeps a master key the
//! log has rotated out takes the new one when the rotating app sent it; when none waits (the push
//! failed, or the device was offline past it), it forgets the rotated-out key and asks for the
//! new one with a `send-master` request, which a holder answers ([`super::requests::answer`]).
//! It forgets a key only when the vault's authenticated index ([`Vault::master_index`]) is
//! known and behind the log's current master: never on an unknown index.
//!
//! **Copies are vaults.** Each `holdsMaster: true` entry names the vault that keeps the key
//! ([`DeviceEntry::vault`], the id [`Vault::vault_id`] gives). Two apps on one shared vault
//! are two device keys but one copy. Every mark of `true` writes the vault id. When a mark
//! lists index *n* on vault V, every other `true` entry on V with a lower index or no index
//! moves to *n*: V keeps one key, so it keeps no older one. A repair without a note
//! carries a listed `true` forward only when the entry and the device's own holder fact name
//! this vault.
//!
//! **Removing the master key from a device** ([`remove_master`]): refused when no other
//! vault keeps the current master key: no entry the record lists as `holdsMaster: true` with
//! the log's current `masterIndex`, a vault id that is not this device's vault, whose own
//! holder fact says the same, on a device
//! key valid at the head that the log lets keep it ([`may_keep_master`], never the record's
//! kind; a key only offered, an entry without an index, with a rotated-out one or without a vault
//! id, a mark another key wrote, another device key on this vault, or the 12 words, do not
//! count). The removal first reserves itself in the vault ([`Vault::reserve_removal`], which
//! stops the holder marks and proofs in flight) and answers an error when the vault cannot say
//! which key it keeps. Then the record
//! marks this device `holdsMaster: false`, with its own fact saying so, and every other entry
//! on this vault `false` in one
//! write; then every master-key message waiting in this device's inbox is acknowledged, so a
//! later take cannot bring the removed key back; then the vault forgets the key and its retry
//! list for the identity. A failed record write, acknowledgement or forget releases nothing:
//! the key stays and the entries are marked from the vault again ([`mark_kept_again`]). This
//! device's is marked again only when the write found it listed holding here with its own
//! holder fact saying so ([`keeps_here`]), by its next refresh, which proves custody anew;
//! another app's entry that could not
//! be marked then is marked by that app's refresh (what a removal owes, above). When the custody
//! epoch moved between the release and that write (a store came between), the write marks only
//! this device: the other entries can name the new key. Before that write the release goes on
//! the vault's own note too, so no mark through another device key on this vault writes `true`
//! while the removal is pending. After the forget, entries on this vault that a mark wrote in
//! between go `false` while the vault keeps no key ([`sweep_emptied`]). A forget that keeps a
//! key installed since released nothing: the other entries on this vault that the write marked
//! `false` are marked `true` again with the index the vault keeps ([`mark_cleared_again`]).
//! The check runs on the version the record write builds on, again after each stale version,
//! so two holders removing it at once leave one copy.

use std::cell::{Cell, RefCell};

use ad4m_identity_core::build::Signer;
use ad4m_identity_core::inbox::{InboxAddress, InboxError, MASTER_TTL_S};
use ad4m_identity_core::link::may_keep_master;
use ad4m_identity_core::record::{
    claims_master, next_fact_n, own_fact, DeviceEntry, HolderFact, HoldsMaster, PrivateRecord,
    RecordError, VaultId,
};
use ad4m_identity_core::{Event, KelChain, KeyId};
use ad4m_ldk::identity::InboxWrite;

use crate::executor::{ExecutorRpc, RpcError, ViaExecutor};
use crate::record::{self, signed_copy, Change, Reader, RecoveryWrite};
use crate::request::{
    body_bytes, chain_of, check_used, log_of, master_at_head, master_log_accepting, master_log_of,
    master_request, scid_of, store_of, MasterPosition,
};
use crate::vault::{
    CustodyNote, Forgot, KeySigner, MasterSigner, MasterUse, NoteToken, PendingPush, Standing,
    Stored, Unlocked, Vault, VaultError, VAULT_NOTE,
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
    /// that says so already. The write follows the custody note ([`hold_mark`]): after a removal
    /// that won over this take it says `false`. The vault keeps the key whether the write passes
    /// or not. On an error the message is not acknowledged, so the next [`take_master`] takes a
    /// message still in the inbox again.
    /// [`ClientError::CustodyMoved`]: custody changed under the take, or the vault does not
    /// confirm that it keeps the key.
    pub record: Result<u64, ClientError>,
    /// The record's `holdsMaster` write is still owed: refused
    /// [`ClientError::RecoveryNeedsReattest`], since the record's recovery pair went stale
    /// with a rotation and waits for the new master's attestation. The key is stored and the
    /// message stays in the inbox; [`complete_taken`], which [`refresh_master`] calls on
    /// a take that answers so, re-attests, lands the mark and acknowledges. The obligation is
    /// this device's [`CustodyNote::MarkOwed`] note, kept by the vault from before the store: if
    /// the completion is cancelled, fails or never runs, the next [`refresh_master`] takes the
    /// waiting message again, or, when none waits, makes the mark from the note
    /// ([`Refreshed::Repaired`]). The next [`take_master`] after the repair stores the same key
    /// again, writes the mark again and acknowledges the message.
    pub record_pending: bool,
    /// The acknowledgement of the message, sent only once the record write passed: `None` when
    /// `record` is an error. On an error here the message may stay, and the next
    /// [`take_master`] stores the same key again, writes the mark again and acknowledges it.
    pub ack: Option<Result<(), ClientError>>,
    /// The inbox message the key came in.
    message_id: String,
}

/// What a take's mark confirms ([`Marked::kept`], the index the vault kept when the mark was
/// decided). The take counts only where the vault says it keeps `index`, the key the take kept,
/// or a later one (another app sharing the vault replaced it): `index` then names what the
/// vault keeps. A vault that keeps an older key or none, or cannot say, confirms nothing, and
/// neither does a mark that denied this device's custody ([`Marked::denied`]): the mark stands,
/// and the take answers [`ClientError::CustodyMoved`], so its message is not acknowledged.
fn confirm_take(index: &mut u32, marked: &Marked) -> Result<u64, ClientError> {
    match marked.kept {
        Some(kept) if kept >= *index && !marked.denied => {
            *index = kept;
            Ok(marked.version)
        }
        _ => Err(ClientError::CustodyMoved),
    }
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
        .and_then(|marked| confirm_take(&mut taken.index, &marked));
    taken.record_pending = taken.record.is_err();
    taken.ack = ack_recorded(executor, &taken.message_id, &taken.record).await;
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
/// with an `enc` key, and let keep it by the log `events` (`chain`'s events,
/// [`may_keep_master`], which lets no bot's and no browser's key). Answers its signing key and `enc` key.
fn keeper<'c>(
    events: &[Event],
    chain: &'c KelChain,
    key_id: &str,
) -> Result<(&'c str, &'c str), ClientError> {
    let state = chain.state();
    state
        .keys
        .get(key_id)
        .filter(|_| state.key_valid_at(key_id, chain.head().seq))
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
/// whose entry says `true` with the index of a rotated-out master holds a stale key and is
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
/// ([`crate::KeyCalls::take_master`], which [`crate::WithEncKey`] answers, or a phone's
/// `ViaStore`; never the executor), checks that it is the current master of the log as this app
/// folds it, notes that log's head in `vault` as a use of the master key does
/// (`request::master_log_accepting`, which refuses a log that does not hold what the vault
/// marked or signed), puts its intent on the custody note ([`CustodyNote::MarkOwed`] with the
/// custody epoch read before it), keeps the key in `vault`, makes the intent a receipt when this
/// store answered [`Stored::Stored`] ([`settle`]; else the intent is removed: a newer key that
/// the vault keeps is another acquisition), proves the device's holder fact with the key in hand
/// ([`prove_custody`]), marks this device in the record ([`hold_mark`], fenced by the custody
/// epoch and the note: `holdsMaster: true` only for the receipt's index), clears its receipt
/// once that mark met it ([`clear_own`]) and then acknowledges the message. `None` when no
/// master key waits. A key that does not check, a vault that refuses it or its note, or a
/// record write that fails ([`Taken::record`]) leaves the message for the next try. A store or
/// a record write that fails also leaves the note, and the next refresh takes the waiting
/// message again ([`refresh_master`]). A write refused [`ClientError::RecoveryNeedsReattest`]
/// — the record's recovery pair waiting on the new master — is also answered owed
/// ([`Taken::record_pending`]), and [`complete_taken`] completes it. A repeat of a take whose
/// record write landed stores the checked key again (the same key), writes the mark again and
/// acknowledges.
///
/// A removal of this device's copy ([`remove_master`]) whose release went over this take's
/// receipt with a later epoch wins: its [`CustodyNote::Released`] stays on top, and the mark
/// mirrors it (`holdsMaster: false`); the take then answers [`ClientError::CustodyMoved`] and
/// the message stays. So does a take whose mark finds a removal still emptying the vault.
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
    master_log_accepting(executor, vault, &taken.did, &check).await?;
    // The intent before the store: the obligation exists before the key does. Its epoch is
    // read before the note. A crash between the store and the receipt leaves an open intent
    // and an unacknowledged message: the next refresh takes the message again.
    let owed = CustodyNote::owed(taken.index, vault.custody_epoch(&scid)?, random);
    note_owed(vault, &scid, &key_id, &owed)?;
    // Another app sharing the vault may keep a newer master already (its own take or promote
    // landed while this take was in flight): the older key never replaces it, and the answer
    // names the index the vault keeps. Only this take's own `Stored` makes its receipt: a
    // newer key that another app kept is not this device's acquisition.
    let (mut index, installed) = match vault.store_master(&scid, taken.index, taken.secret)? {
        Stored::Stored { epoch } => (taken.index, Some(epoch)),
        Stored::AlreadyNewer { kept } => (kept, None),
    };
    settle(vault, &scid, &key_id, &owed, installed.is_some())?;
    // Written even when the record lists this device so already: the version must move before
    // the receipt goes (module docs, "A lost key").
    let marked = async {
        // Read first, for the highest fact `n` seen of this device. A record that does not read
        // fails the write after it.
        let _ = record::read(executor, vault, &taken.did).await;
        // Proven now, while the master is in hand, and kept by the vault: a mark owed is
        // completed later with this fact.
        if let Some(epoch) = installed {
            let proven = prove_custody(executor, vault, &scid, &key_id, &master, epoch).await?;
            // Custody moved on and left this key kept with no proven fact: the message stays,
            // and the next take proves it. Where the key is gone, replaced or proven by
            // another flow, the mark below follows the vault.
            if !proven && kept_unproven(vault, &scid, &key_id, taken.index)? {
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
    drop(master);
    let record = match marked {
        // The mark landed under this take's own note: the obligation is met. A mark decided
        // under another note (a release since) leaves this note to whoever wrote the one in
        // place. A vault that fails here leaves the note and the message to the next refresh;
        // the key is kept.
        Ok(marked) => confirm_take(&mut index, &marked).and_then(|version| {
            clear_own(vault, &scid, &key_id, owed.token(), &marked).map(|()| version)
        }),
        Err(e) => Err(e),
    };
    // A write refused because the record's recovery pair waits for the new master's
    // attestation is owed still: reported pending, the key, the note and the message kept.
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

/// Puts `owed`(a [`CustodyNote::MarkOwed`] intent, written before the store or promote it
/// announces) on top of device `key_id`'s custody note for `scid`. The note in place stays
/// below it. A release below an intent stays in effect until the intent becomes a receipt
/// ([`settle`]), so the intent alone never lets a mark say `holdsMaster: true`.
pub(crate) fn note_owed(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    owed: &CustodyNote,
) -> Result<(), ClientError> {
    if !matches!(owed, CustodyNote::MarkOwed { .. }) {
        return Err(ClientError::Protocol(
            "a release is not an owed mark".into(),
        ));
    }
    push_note(vault, scid, key_id, owed)
}

/// Puts `note` (one layer) on top of device `key_id`'s custody note for `scid`.
fn push_note(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    note: &CustodyNote,
) -> Result<(), ClientError> {
    swap_layers(vault, scid, key_id, |layers| {
        layers.insert(0, note.clone());
        Some(())
    })?
    .ok_or_else(note_busy)
}

/// Changes the layers of device `key_id`'s custody note for `scid` with `change` and writes
/// them back by compare-and-swap, from a fresh read each time another write came between.
/// `change` answers `None` to leave the note as it is. Answers what `change` answered.
fn swap_layers<T>(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    mut change: impl FnMut(&mut Vec<CustodyNote>) -> Option<T>,
) -> Result<Option<T>, ClientError> {
    for _ in 0..NOTE_SWAPS {
        let now = vault.custody_note(scid, key_id)?;
        let mut layers = now.as_ref().map(CustodyNote::layers).unwrap_or_default();
        let Some(answer) = change(&mut layers) else {
            return Ok(None);
        };
        let next = CustodyNote::stacked(layers);
        if next == now || vault.swap_custody_note(scid, key_id, now.as_ref(), next.as_ref())? {
            return Ok(Some(answer));
        }
    }
    Err(note_busy())
}

/// Takes the layer that `token`'s operation wrote out of device `key_id`'s custody note, where
/// it is: on top, the note below it comes back; under other layers, they stay. Answers whether
/// the layer was there. Another operation's layer is never touched, so a failed operation never
/// puts back a note that another operation owns.
fn pop_own(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    token: NoteToken,
) -> Result<bool, ClientError> {
    Ok(swap_layers(vault, scid, key_id, |layers| {
        let at = layers.iter().position(|layer| layer.token() == token)?;
        layers.remove(at);
        Some(())
    })?
    .is_some())
}

/// Settles the intent `owed` after its acquisition. `acquired`: this operation's own store or
/// promote answered [`Stored::Stored`], so the intent becomes a receipt ([`commit_own`]).
/// Otherwise (the vault kept a newer key, or another app promoted first) this operation
/// acquired nothing, and its intent is taken out ([`pop_own`]).
pub(crate) fn settle(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    owed: &CustodyNote,
    acquired: bool,
) -> Result<(), ClientError> {
    if acquired {
        commit_own(vault, scid, key_id, owed)
    } else {
        pop_own(vault, scid, key_id, owed.token()).map(|_| ())
    }
}

/// Takes the intent `owed` out after its store or promote failed, only where the vault says
/// that it does not keep that index: an error does not prove that nothing was written. A vault
/// that keeps it, or cannot say, leaves the intent, which proves nothing; the next refresh
/// judges it ([`repair_mark`]).
pub(crate) fn abandon(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    owed: &CustodyNote,
) -> Result<(), ClientError> {
    let CustodyNote::MarkOwed { index, .. } = owed else {
        return Ok(());
    };
    let absent = match vault.master_index(scid) {
        Ok(Some(kept)) => kept != *index,
        Ok(None) => matches!(vault.keeps_master(scid), Ok(false)),
        Err(_) => false,
    };
    if absent {
        pop_own(vault, scid, key_id, owed.token())?;
    }
    Ok(())
}

/// Makes `owed`, this operation's intent, a receipt: its own store or promote of the index
/// landed. A release written over the intent with an epoch read no later than the intent's
/// (`epoch`) lost to this store: the store moved the custody epoch past it, so its forget
/// cannot take this key. Such a release is taken out. A release with a later epoch can have
/// been read after the store, so it stays, and the receipt stays below it.
///
/// When the intent is no longer in the note (a mark under another receipt cleared it), the
/// receipt is put on top, unless a release remains: then the device stays unmarked (an
/// under-claim, never a copy that the record names without one).
pub(crate) fn commit_own(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    owed: &CustodyNote,
) -> Result<(), ClientError> {
    let CustodyNote::MarkOwed {
        index,
        epoch: read,
        token,
        recovery,
        ..
    } = owed
    else {
        return Err(ClientError::Protocol(
            "a release is not an owed mark".into(),
        ));
    };
    let receipt = CustodyNote::MarkOwed {
        index: *index,
        epoch: *read,
        token: *token,
        acquired: true,
        recovery: recovery.clone(),
        restores: None,
    };
    swap_layers(vault, scid, key_id, |layers| {
        let at = layers.iter().position(|layer| layer.token() == *token);
        let above = at.unwrap_or(layers.len());
        let mut kept = Vec::with_capacity(layers.len());
        for (i, layer) in layers.drain(..).enumerate() {
            let lost =
                i < above && matches!(layer, CustodyNote::Released { epoch, .. } if epoch <= *read);
            if !lost {
                kept.push(layer);
            }
        }
        *layers = kept;
        match layers.iter().position(|layer| layer.token() == *token) {
            Some(at) => layers[at] = receipt.clone(),
            None if layers
                .iter()
                .any(|layer| matches!(layer, CustodyNote::Released { .. })) =>
            {
                return None
            }
            None => layers.insert(0, receipt.clone()),
        }
        Some(())
    })?;
    Ok(())
}

/// Clears the obligation of `token`'s layer once `marked` met it ([`Marked::met`]): that layer
/// and the layers below it that the mark checked ([`Marked::checked`]) go. This is the one place
/// a mark clears the note. Those layers are met by the same mark (older receipts and intents of
/// this device) or lost to its store (releases written before its intent). Layers above it stay
/// to their operations, and so does a layer written after the mark checked the note. A mark that
/// met another layer, or none, leaves the note as it is.
///
/// A receipt that carries a recovery key (a create's) also owes the record a recovery pair:
/// after a version without one ([`Marked::recoverable`]) it stays, whether the mark met it or a
/// newer receipt above it, and a refresh installs the key as the master. Only for the index the
/// vault keeps: after a rotation the rotated-out master's attestation installs nothing.
pub(crate) fn clear_own(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    token: NoteToken,
    marked: &Marked,
) -> Result<(), ClientError> {
    if marked.met != Some(token) {
        return Ok(());
    }
    if !marked.checked.iter().any(|layer| layer.token() == token) {
        return Ok(());
    }
    swap_layers(vault, scid, key_id, |layers| {
        let at = layers.iter().position(|layer| layer.token() == token)?;
        let below = layers.split_off(at);
        for layer in below {
            // Only what the mark checked: a layer written since (a receipt a removal owes under
            // an intent) was no part of it.
            let checked = layer.token() == token || marked.checked.contains(&layer);
            let owes_pair = !marked.recoverable
                && matches!(
                    &layer,
                    CustodyNote::MarkOwed { index, acquired: true, recovery: Some(_), .. }
                        if marked.kept == Some(*index)
                );
            if !checked || owes_pair {
                layers.push(layer);
            }
        }
        Some(())
    })?;
    Ok(())
}

/// Compare-and-swaps of a custody note tried before giving up: another flow of the same device
/// wrote it in between every time.
const NOTE_SWAPS: usize = 8;

fn note_busy() -> ClientError {
    ClientError::Vault(crate::VaultError::Unavailable(
        "the device's custody note kept changing".into(),
    ))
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
/// take stops, and [`mark_this`] lists the device as holding none. `true` too where the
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
    let kept = Some((master.index(), vault.vault_id(scid)?));
    let Some(signed) = executor.sign_holder_fact(kept, n).await? else {
        return Ok(true);
    };
    let mut fact = HolderFact {
        sig: signed.sig,
        ..HolderFact::unsigned(scid, key_id, kept, n)
    };
    fact.prove(master)?;
    Ok(vault.keep_holder_fact(&fact, epoch)?)
}

/// Whether `vault` keeps a proven holder fact ([`Vault::holder_fact`]) that device `key_id` can
/// write: its own (the vault keeps one, and the apps sharing it have a device key each), and not
/// older than a fact of this device already seen in the record (a removal's "keeps none" is
/// newer than the proof it ends).
fn has_proven_fact(vault: &dyn Vault, scid: &str, key_id: &str) -> Result<bool, VaultError> {
    let seen = vault.record_seen(scid)?.holder_facts.get(key_id).copied();
    Ok(vault
        .holder_fact(scid)?
        .is_some_and(|fact| fact.key_id == key_id && Some(fact.n) >= seen))
}

/// Whether the vault keeps master `index` of `scid` with no proven holder fact of device
/// `key_id` beside it ([`has_proven_fact`]).
fn kept_unproven(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    index: u32,
) -> Result<bool, VaultError> {
    Ok(vault.master_index(scid)? == Some(index) && !has_proven_fact(vault, scid, key_id)?)
}

/// The custody epoch to prove custody at ([`prove_custody`]) when the vault keeps no proven
/// holder fact of device `key_id` ([`has_proven_fact`]), else `None`. Read before the unlock,
/// so a custody change after it refuses the keep.
fn unproven_epoch(vault: &dyn Vault, scid: &str, key_id: &str) -> Result<Option<u64>, ClientError> {
    let epoch = vault.custody_epoch(scid)?;
    Ok((!has_proven_fact(vault, scid, key_id)?).then_some(epoch))
}

/// Whether the proof that `vault` keeps for device `key_id` and master `index` is spent: the
/// entry carries a fact of the device at the same `n` or a higher one that says otherwise, so a
/// write cannot put the proof in ([`ClientError::HolderFactSuperseded`]). The same `n` happens
/// when an unlisting signed its "keeps none" before the proof was made and landed after it, so
/// [`has_proven_fact`] cannot tell the two apart by `n`.
fn proof_spent(
    vault: &dyn Vault,
    chain: &KelChain,
    key_id: &str,
    entry: &DeviceEntry,
    index: u32,
) -> Result<bool, VaultError> {
    let Some(own) = own_fact(chain, key_id, entry) else {
        return Ok(false);
    };
    Ok(vault.holder_fact(chain.id())?.is_some_and(|proof| {
        proof.key_id == key_id
            && proof.master_index == Some(index)
            && own.n >= proof.n
            && own.master_index != Some(index)
    }))
}

/// With a `proof_epoch`, the unlocked master proves the holder fact ([`prove_custody`]).
/// Answers the index the vault keeps with no proven fact when custody moved since the epoch
/// ([`mark_this`] then lists the device as holding none), else `None`.
#[allow(clippy::too_many_arguments)]
async fn prove_unlocked<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    key_id: &str,
    unlocked: &Unlocked,
    proof_epoch: Option<u64>,
    clock: &dyn Clock,
) -> Result<Option<u32>, ClientError> {
    let Some(epoch) = proof_epoch else {
        return Ok(None);
    };
    // Read first, for the highest fact `n` seen of this device. A record that does not read
    // fails the write after it.
    let _ = record::read(executor, vault, did).await;
    // Custody that moved on keeps nothing, and the mark follows the vault.
    let master = unlocked.signer(clock.now())?;
    if prove_custody(executor, vault, scid, key_id, master, epoch).await? {
        Ok(None)
    } else {
        Ok(Some(master.index()))
    }
}

/// [`hold_mark_as`] for a caller outside this crate: a custody service whose keep landed but
/// whose mark write failed calls this again later, and the write follows what the vault keeps
/// and what the custody note says then. A receipt that the mark met is cleared with the layers
/// below it ([`clear_own`]). Each write carries the device's holder fact for the same index
/// ([`Change::HolderFact`]): the proven one the vault keeps, unchanged, so no write here needs
/// the master. The device marked is the executor's own: refused [`ClientError::Protocol`], with
/// nothing written, when the executor's status does not speak for `did` or names no key id.
/// Answers the version written.
pub async fn hold_mark<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    reader: &Reader<'_>,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    let scid = scid_of(did)?;
    let key_id = record::device_key_id(executor, did).await?;
    let marked = hold_mark_as(executor, vault, did, &scid, &key_id, reader, random).await?;
    if let Some(token) = marked.met {
        clear_own(vault, &scid, &key_id, token, &marked)?;
    }
    Ok(marked.version)
}

/// This device's `holdsMaster` as the vault's custody of `scid`, fenced by the custody
/// epoch and this device's custody note. Only the operation that kept the key (a take's
/// [`Vault::store_master`], a [`Vault::promote_master`], a rotation's hand-over) or a repair of
/// the mark it owes writes through here — never a bare re-attestation, which asserts no
/// custody. The note's standing ([`CustodyNote::standing`]) decides the write:
///
/// - a receipt for the index that [`Vault::master_index`] authenticates: `holdsMaster: true`
///   with that index. The mark meets that receipt ([`Marked::met`]), unless the version
///   written lacks the holder fact that proves it for this index in this vault
///   ([`record::lacks_fact`]: another app on the vault replaced the proven one): then the
///   receipt stays owed. Not while a removal of
///   the vault is pending ([`vault_emptying`]): then the holding is left as the record says,
///   and the receipt stays owed;
/// - a release ([`CustodyNote::Released`]), or a vault that keeps no key: `false`. A copy this
///   device gave up is not its own, whoever installed the key in the shared vault since;
/// - else (open intents only, a receipt for another index, no note): the device's holding is
///   left as the record says. A key in a shared vault without a receipt of this device can be
///   another device's.
///
/// A write that decides the holding carries the device's holder fact for the same index,
/// signed by its device key, when the caller is the custody service
/// ([`ViaExecutor::sign_holder_fact`]).
///
/// Two fences:
///
/// - the note, the vault's note ([`VAULT_NOTE`]) and the custody epoch are read again inside
///   the record write, after the version it builds on was read (a precondition of
///   [`record::write_if`]): a release written since, or a custody change (a whole removal of
///   the vault included), is seen there, and the mark is decided again — so a `true` decided
///   before a removal's release never lands after that removal's `false`, which is written
///   only after the release;
/// - the custody epoch is read before and after: while it moved under a write, a custody
///   operation won in between — a forget, or another app's store — and the entry is written
///   again from what the vault keeps then.
///
/// Answers the version written and the note it was written under ([`Marked`]).
pub(crate) async fn hold_mark_as<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    key_id: &KeyId,
    reader: &Reader<'_>,
    random: &dyn Random,
) -> Result<Marked, ClientError> {
    mark_this(
        executor,
        vault,
        did,
        scid,
        key_id,
        reader,
        None,
        RecoveryWrite::Keep,
        None,
        random,
    )
    .await
}

/// [`hold_mark`] that may also list the device anew (`entry`, its whole entry with
/// `holdsMaster` and `masterIndex` set from the custody) and, master-signed, give the record
/// a recovery key (`recovery`: a create's or a rotation's replaces, the one a receipt kept only
/// fills a record that names none).
///
/// `unproven`: the index the flow installed and whose proof the vault refused
/// ([`prove_custody`] answered `false`). While the vault keeps that key with no proven fact
/// ([`kept_unproven`]), the entry is written `holdsMaster: false`, with no holder fact of this
/// write: the vault cannot back a claim, and the key is kept, so none says it keeps none.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn mark_this<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    key_id: &KeyId,
    reader: &Reader<'_>,
    entry: Option<&DeviceEntry>,
    recovery: RecoveryWrite<'_>,
    unproven: Option<u32>,
    random: &dyn Random,
) -> Result<Marked, ClientError> {
    hold_mark_gated(
        executor,
        vault,
        did,
        scid,
        key_id,
        reader,
        Gate::Custody,
        entry,
        recovery,
        unproven,
        random,
    )
    .await
}

/// A holder mark written ([`hold_mark`]).
#[derive(Debug)]
pub(crate) struct Marked {
    /// The record version written.
    pub version: u64,
    /// The index the vault kept when the mark was decided: what a take confirms
    /// ([`confirm_take`]).
    pub kept: Option<u32>,
    /// The mark said `holdsMaster: false`, or left the holding because a removal is emptying
    /// the vault: whatever the vault still keeps, a take is not confirmed.
    pub denied: bool,
    /// The layer whose obligation this mark met (its token), for [`clear_own`]: the receipt
    /// whose index it wrote, or under [`Gate::Carry`] the top of the open intents it wrote
    /// over. Only for a `holdsMaster: true` with the index the vault keeps and the proof of it
    /// ([`record::lacks_fact`]; under [`Gate::Carry`] also the entry's own signed copy of it,
    /// [`record::signed_copy`], which a caller that cannot get a fact signed never has): after
    /// any other write the layer stays.
    pub met: Option<NoteToken>,
    /// The layers of the custody note the mark was decided on and written under: [`clear_own`]
    /// takes no other layer.
    pub checked: Vec<CustodyNote>,
    /// The version written carries a recovery pair that counts: without one, a receipt that
    /// carries a recovery key stays ([`clear_own`]).
    pub recoverable: bool,
}

/// What a holder mark may assume about this device's custody note ([`hold_mark_gated`]).
#[derive(Clone, Debug)]
enum Gate {
    /// The operation that kept the key, or a removal mirroring what it left: the mark follows
    /// the custody whatever the note is (a release mirrors as none), decided again when the
    /// note changes under the write.
    Custody,
    /// A refresh's repair of the mark that this receipt owes. Written only while the note is
    /// still exactly this one, else refused [`ClientError::CustodyNoteMoved`]: nothing is
    /// written.
    Repair(CustodyNote),
    /// A refresh carrying a listed holder's `true` forward with no receipt for the kept index:
    /// the note is absent, or has not landed and holds an intent for that index. Written only
    /// while the note is still exactly this one and the record still lists the device
    /// `holdsMaster: true` on this vault, else refused [`ClientError::CustodyNoteMoved`]. So is
    /// a carry whose proof the vault refused: it never lists a kept key `false`.
    Carry(Option<CustodyNote>),
}

/// [`mark_this`] under `gate`.
#[allow(clippy::too_many_arguments)]
async fn hold_mark_gated<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    key_id: &KeyId,
    reader: &Reader<'_>,
    gate: Gate,
    entry: Option<&DeviceEntry>,
    recovery: RecoveryWrite<'_>,
    unproven: Option<u32>,
    random: &dyn Random,
) -> Result<Marked, ClientError> {
    // Written with every `true`: the copy this mark names is this vault's.
    let here = vault.vault_id(scid)?;
    for _ in 0..record::MAX_WRITES {
        // The epoch first: a custody change after it lands in `held` or in the re-read.
        let fenced = vault.custody_epoch(scid)?;
        let note = vault.custody_note(scid, key_id)?;
        // A removal of this vault pending at this epoch: whatever this device's note says, the
        // vault is about to be emptied, so no mark on it says `true` now.
        let emptying = vault_emptying(vault, scid, fenced)?;
        let moved = match &gate {
            Gate::Custody => false,
            Gate::Repair(receipt) => note.as_ref() != Some(receipt),
            Gate::Carry(decided) => note != *decided,
        };
        if moved {
            return Err(ClientError::CustodyNoteMoved);
        }
        // `Some(held)`: the mark to write (`None` inside: `holdsMaster: false`). `None`: leave
        // the device's holding as the record says.
        let kept = vault.master_index(scid)?;
        let held = match (&gate, note.as_ref().map(CustodyNote::standing)) {
            (_, Some(Standing::Released)) => Some(None),
            // Another device key's removal of this vault is pending: its write marks every
            // entry on the vault `false`, and its forget follows. This device's holding is
            // left as the record says (`false` once that write landed).
            _ if emptying => None,
            // A listed holder without a receipt: the write is guarded by its listed `true`.
            (Gate::Carry(_), _) => Some(kept),
            (_, Some(Standing::Acquired(index))) if kept == Some(index) => Some(kept),
            // No receipt for the key the vault keeps: it can be another device's on the same
            // vault, so nothing here says this device holds it. When the vault keeps none,
            // this device holds none.
            _ if kept.is_none() => Some(None),
            _ => None,
        };
        // The key the flow installed is kept with no proven fact: the vault cannot back a claim
        // to keep it, so the entry says `false` with no fact of this write.
        let withheld = match unproven {
            Some(index) => kept_unproven(vault, scid, key_id, index)?,
            None => false,
        };
        // A carry has no receipt to prove from again: a `false` here would end the listing.
        if withheld && matches!(gate, Gate::Carry(_)) {
            return Err(ClientError::CustodyNoteMoved);
        }
        let held = if withheld { Some(None) } else { held };
        // The layer this mark meets once its `true` is proven ([`Marked::met`]).
        let met = match (&gate, &held) {
            (_, None | Some(None)) => None,
            (Gate::Carry(open), _) => open.as_ref().map(CustodyNote::token),
            _ => note
                .as_ref()
                .and_then(CustodyNote::receipt)
                .map(|receipt| receipt.token()),
        };
        let mut changes = match entry {
            // Listed anew: the whole entry. With a decided holding, holding exactly what this
            // device is known to keep; else as the record already says (`false` for a device
            // it does not list yet).
            Some(entry) => match held {
                Some(held) => vec![Change::Device {
                    key_id: key_id.clone(),
                    entry: DeviceEntry {
                        holds_master: if held.is_some() {
                            HoldsMaster::Yes
                        } else {
                            HoldsMaster::No
                        },
                        master_index: held,
                        vault: held.map(|_| here),
                        ..entry.clone()
                    },
                }],
                None => vec![Change::Describe {
                    key_id: key_id.clone(),
                    entry: entry.clone(),
                }],
            },
            None => match held {
                Some(held) => {
                    let mut changes = vec![Change::HoldsMaster {
                        key_id: key_id.clone(),
                        holds: HoldsMaster::No,
                    }];
                    if let Some(kept) = held {
                        // `Change::Holds` alone never lowers a stale `masterIndex`: the entry
                        // is cleared first, so it ends naming exactly the index the vault keeps.
                        changes.push(Change::Holds {
                            key_id: key_id.clone(),
                            index: kept,
                            vault: here,
                        });
                    }
                    changes
                }
                None => Vec::new(),
            },
        };
        // The device's own signed word, the one another device acts on: for the holding this
        // write decides. A write that leaves the holding as the record says leaves it too.
        if let (Some(kept), false) = (held, withheld) {
            changes.push(Change::HolderFact { kept });
        }
        // Checked on the version the write builds on, after it was read. The epoch too: while it
        // is `fenced`, what the mark was decided on (`emptying`, `kept`) still holds; a removal
        // that came and went, or one that read a later epoch, moved it.
        let still = |record: Option<&PrivateRecord>, _: &KelChain| {
            if vault.custody_note(scid, key_id)? != note
                || vault.custody_epoch(scid)? != fenced
                || vault_emptying(vault, scid, fenced)? != emptying
            {
                return Err(ClientError::CustodyNoteMoved);
            }
            // A listed `true` is carried only on the vault it names: on another vault the key
            // kept here is no acquisition of this device.
            let listed_holding = record
                .and_then(|r| r.devices.get(key_id))
                .is_some_and(|entry| {
                    entry.holds_master == HoldsMaster::Yes && entry.vault == Some(here)
                });
            if matches!(&gate, Gate::Carry(_)) && !listed_holding {
                return Err(ClientError::CustodyNoteMoved);
            }
            Ok(())
        };
        let written = record::write_checked(
            executor, vault, did, reader, &changes, recovery, &still, random,
        )
        .await;
        match written {
            // The note changed under the write: decide the mark again from the new one.
            Err(ClientError::CustodyNoteMoved) if matches!(&gate, Gate::Custody) => continue,
            Err(e) => return Err(e),
            Ok(written) if vault.custody_epoch(scid)? == fenced => {
                let denied = emptying || matches!(held, Some(None));
                return Ok(Marked {
                    version: written.version,
                    kept,
                    denied,
                    // A `true` with no fact behind it meets nothing: the next refresh
                    // proves one.
                    // A carry has no receipt: its `true` also needs this vault's signed copy.
                    met: met.filter(|_| {
                        !written.unbacked && (!matches!(gate, Gate::Carry(_)) || !written.unsigned)
                    }),
                    checked: note.as_ref().map(CustodyNote::layers).unwrap_or_default(),
                    recoverable: written.recoverable,
                });
            }
            // Custody moved under the write: mirror what it moved to.
            Ok(_) => {}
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
/// pair when it is stale, and installs the recovery key a `create`'s receipt carries when the
/// record names none (that write also adds this device's entry to a record without one). The holder fact written is the one proven when the key was
/// installed ([`Vault::holder_fact`]); where the vault keeps no usable one of this device (a
/// promote whose own mark failed at the unlock or the signing, another app's proof on a shared
/// vault, a removal's newer "keeps none"), the unlocked master proves it first. The mark is
/// fenced by the custody epoch and this device's custody note ([`hold_mark`]): it names the
/// index the vault keeps when it lands, and a `remove_master` that won meanwhile leaves the
/// entry `holdsMaster: false` (a removal still running answers
/// [`ClientError::CustodyMoved`] or [`ClientError::HolderFactSuperseded`]). On success the
/// receipt that the mark met is cleared with the layers below it ([`clear_own`]); an open
/// intent whose store is still to come stays for that store's mark. A caller with a pending
/// take calls this or [`complete_taken`] right away; when it is cancelled or fails, the note
/// stays, and the holder's next [`refresh_master`] makes this same write from it
/// ([`Refreshed::Repaired`]). Answers the version written.
pub async fn complete_pending_mark<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    mark_by_master(executor, vault, did, None, clock, random)
        .await
        .map(|marked| marked.version)
}

/// [`complete_pending_mark`]. With `installed`, the custody epoch a promote just moved to,
/// the unlocked master also proves the holder fact first ([`prove_custody`]). Without it, the
/// same proof runs when the vault keeps no proven fact of this device ([`has_proven_fact`]):
/// a promote whose own mark failed at the unlock or the signing dropped the old key's fact and
/// proved none, and the repair is the one place that holds the master again. The epoch of that
/// proof is read before the unlock, so a custody change after it refuses the keep. A usable
/// fact is carried forward unchanged. A receipt that the mark met is cleared.
async fn mark_by_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    installed: Option<u64>,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Marked, ClientError> {
    let scid = scid_of(did)?;
    let key_id =
        executor.status().await?.key_id.ok_or_else(|| {
            ClientError::Protocol("the executor's device key is in no log".into())
        })?;
    let (_, chain) = master_log_of(executor, vault, did).await?;
    let recovery_key = vault
        .custody_note(&scid, &key_id)?
        .and_then(|note| note.recovery_key(&chain));
    let proof_epoch = match installed {
        Some(epoch) => Some(epoch),
        None => unproven_epoch(vault, &scid, &key_id)?,
    };
    let unlocked = vault.unlock(&scid, MasterUse::Record, clock.now())?;
    let unproven = prove_unlocked(
        executor,
        vault,
        did,
        &scid,
        &key_id,
        &unlocked,
        proof_epoch,
        clock,
    )
    .await?;
    let marked = mark_this(
        executor,
        vault,
        did,
        &scid,
        &key_id,
        &Reader::Master {
            master: &unlocked,
            clock,
        },
        None,
        recovery_key
            .as_ref()
            .map_or(RecoveryWrite::Keep, RecoveryWrite::IfMissing),
        unproven,
        random,
    )
    .await?;
    if let Some(token) = marked.met {
        clear_own(vault, &scid, &key_id, token, &marked)?;
    }
    Ok(marked)
}

/// What [`refresh_master`] found.
#[derive(Debug)]
pub enum Refreshed {
    /// The vault keeps the current master key, and nothing was owed: no record write, no
    /// unlock.
    Current,
    /// The vault keeps the current master key, and the record owed this device's mark for it,
    /// made now. Only two things owe it:
    ///
    /// - this device's custody note has landed ([`CustodyNote::landed`]: a receipt for the
    ///   index the vault keeps): a take (or a promote) kept the key and its mark has not
    ///   landed — its completion cancelled, its put failed, the app restarted. The mark is
    ///   written as the device, or as the master when the record's recovery pair is stale or
    ///   the note carries a recovery key the record lacks ([`CustodyNote::recovery_key`];
    ///   [`MasterUse::Record`], one unlock), while the note is still that one, then the
    ///   receipt is cleared. A note with open intents only proves nothing. One for the index the
    ///   vault keeps owes the mark beside this device's own holder fact that it keeps none, and
    ///   becomes a receipt; else it counts as no note, and is cleared after the proven mark
    ///   written for a listed holder, or where the record does not list this device holding;
    /// - no note, and the record lists this device `holdsMaster: true` already: its recovery
    ///   pair is stale (only the master re-attests it, and the write carries the entry to the
    ///   index the vault keeps), or its entry names an older index.
    ///
    /// A [`CustodyNote::Released`] note, or a device the record lists otherwise (unlisted,
    /// `offered`, `false`) with no note, owes nothing: answered [`Refreshed::Current`],
    /// without reading past the record or prompting.
    Repaired {
        /// The index the vault keeps: the log's current master.
        index: u32,
        /// The record write (`holdsMaster: true` with `index`), or why the record could not
        /// be read or written (a cancelled unlock, the store down): still owed, the note
        /// stays and the next refresh tries again. The key is kept either way.
        record: Result<u64, ClientError>,
    },
    /// A rotation on this computer had staged the current master key and was cut off before
    /// it promoted it: the vault keeps a master key now. An intent goes on the note before the
    /// promote, like a take's ([`CustodyNote::MarkOwed`]), and becomes a receipt only when this
    /// promote installed the key. Then the record marks this device holding it — by the master
    /// itself, re-attesting the recovery key, when the record's stored pair went stale with the
    /// rotation. A promote that another app made first leaves this device's holding as the
    /// record says. A removal whose release stands over the note wins, and the mark mirrors it
    /// (`holdsMaster: false`).
    Promoted {
        /// The index the vault keeps: the staged key's, or a newer one another app sharing
        /// the vault kept first.
        index: u32,
        /// The record write (`holdsMaster` as the vault's custody: `true` with `index`; `false`
        /// where the vault refused the holder fact and keeps the key with none). The key is
        /// kept either way; a failed write leaves the note, so the next refresh repairs it.
        record: Result<u64, ClientError>,
    },
    /// The current master key was waiting in this device's inbox: the vault keeps it now.
    /// A take whose record write was refused while the record's recovery pair waited on the
    /// new master is completed with it ([`complete_taken`]).
    Taken(Taken),
    /// None waited: the vault forgot the rotated-out key, and a `send-master` request (its id)
    /// asks a holder for the current one.
    Asked(String),
    /// The identity ended, so no master key is current and none is asked for: the vault forgot
    /// the key it kept.
    Ended,
    /// None waited, and the vault keeps no master key of the identity, cannot tell which one
    /// it keeps ([`Vault::master_index`] is `None`), or keeps a still rotated-out key at another
    /// index than the one read (installed by another app in between: [`Forgot::Kept`]).
    /// Nothing was forgotten and nothing asked. A device that never held it asks with
    /// [`super::requests::ask_for_master`]. With no key kept, the record can have been
    /// written: this device then keeps no copy ([`refresh_master`], step 6).
    Unknown,
}

/// A device whose vault may keep a rotated-out master key of `did`, its executor's identity, or a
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
///    is not checked against the log's commitment. The promote is an acquisition like a
///    take's store: an intent goes on the note before it ([`CustodyNote::MarkOwed`]). It
///    becomes a receipt only when this promote installed the key; a promote that another app
///    made first, or that finds nothing to promote, removes it. Then the mark is written,
///    fenced by the custody epoch and the note ([`hold_mark`]). Where this call installed the
///    key, the master itself writes it, proves the holder fact and re-attests the recovery
///    key. Where another app promoted first, it goes as the device, or — when the record's
///    recovery pair went stale with the rotation — as the kept master; the receipt is
///    cleared once the mark meets it. A promote that fails
///    otherwise leaves the open intent, which proves nothing: the next refresh judges it
///    (step 2).
/// 2. The vault keeps the current master: the mark this device owes, by its custody note
///    ([`repair_mark`]). A [`CustodyNote::MarkOwed`] note (an acquisition cut off after its
///    intent: before its store, before its mark lands, or before its ack) first takes a
///    master key that still waits in the inbox ([`Refreshed::Taken`]; the message is consumed
///    once the record write passes).
///    Else, when the note has landed ([`CustodyNote::landed`]: a receipt for the index the
///    vault keeps), it is marked now and cleared ([`Refreshed::Repaired`]), unless a removal of
///    the vault is pending, which leaves it ([`Refreshed::Current`]). When it has not
///    (open intents only, or a receipt for another index), it is cleared and counts as no
///    note, unless it holds an intent for the index the vault keeps. That intent waits while
///    a removal of the vault is pending; else it owes the mark where this device's own holder
///    fact says that it keeps none. Else it is cleared where the record does not list this
///    device holding, or after a listed entry was written again with its proof. A device without a note,
///    which the record lists
///    `holdsMaster: true` on this vault and whose own holder fact says so, is re-attested when
///    the pair is stale, or carried to the current index. A note that stands released, or no
///    note on a device not listed holding or without that fact, owes nothing:
///    [`Refreshed::Current`], no write, no unlock. A device that does not keep the current
///    master never reads the record here.
/// 3. The identity has ended: no master is current, so none is taken and none asked for (the
///    store takes no request). The vault forgets the key it keeps ([`Refreshed::Ended`]).
/// 4. The current master waits in the inbox: taken ([`take_master`], [`Refreshed::Taken`]);
///    a take whose record write was refused [`ClientError::RecoveryNeedsReattest`] is
///    completed by [`complete_taken`] with the master just taken.
/// 5. The vault's key is **known** to be rotated out ([`Vault::master_index`], authenticated,
///    names an index behind the log's current master): a `send-master` request asks a holder
///    for the current one, and then the vault forgets the old key ([`Refreshed::Asked`]), so
///    a post that fails leaves it for the next refresh.
/// 6. The identity is live, the vault keeps no key ([`Vault::keeps_master`]), none waited, and
///    the record lists this device `holdsMaster: true`: this device is listed `false`, with its
///    "keeps none" fact, and so are the other entries that name this vault
///    ([`Refreshed::Unknown`]). Not while a removal of the vault is pending
///    ([`vault_emptying`]); the device's custody note stops nothing.
///    A read or write that fails here is the answer's error, and the next refresh tries again.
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
            let key_id = own_key_id(executor).await?;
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
            // The intent before the promote, with the epoch read before it.
            let owed = CustodyNote::owed(staged, vault.custody_epoch(&scid)?, random);
            note_owed(vault, &scid, &key_id, &owed)?;
            let (mut index, installed) = match super::rotate::promote(vault, &scid, staged) {
                Ok(promoted) => promoted,
                // Nothing staged and nothing kept at or past it: nothing was acquired, so this
                // refresh's intent is taken out.
                Err(crate::VaultError::NotFound) => {
                    pop_own(vault, &scid, &key_id, owed.token())?;
                    return Err(crate::VaultError::NotFound.into());
                }
                // The promote may have landed, but nothing proves it: the open intent stays,
                // marks nothing, and the next refresh judges it ([`repair_mark`]).
                Err(e) => return Err(e.into()),
            };
            // A promote that another app made first is not this device's acquisition.
            settle(vault, &scid, &key_id, &owed, installed.is_some())?;
            let marked = if installed.is_some() {
                // This call installed the key: the master itself writes the mark, so the
                // holder fact is proven while it is in hand. The receipt is cleared there.
                mark_by_master(executor, vault, did, installed, clock, random).await
            } else {
                // The record's recovery pair may have gone stale with the rotation that made
                // this key current: the kept master signs the fenced mark that re-attests it.
                match mark_gated(
                    executor,
                    vault,
                    did,
                    &scid,
                    &key_id,
                    Gate::Custody,
                    false,
                    false,
                    clock,
                    random,
                )
                .await
                {
                    Ok(marked) => {
                        clear_own(vault, &scid, &key_id, owed.token(), &marked).map(|()| marked)
                    }
                    Err(e) => Err(e),
                }
            };
            let record = marked.map(|marked| {
                index = marked.kept.unwrap_or(index);
                marked.version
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
        if let Some(retaken) =
            retake_owed(executor, vault, did, &scid, current, clock, random).await
        {
            return Ok(retaken);
        }
        return Ok(repair_mark(executor, vault, did, &chain, current, clock, random).await);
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
            // The take stored the key though its record write was refused: the record's
            // recovery pair waited on the new master's attestation. The repair re-attests it
            // and lands the held mark, fenced by the custody epoch; the message is
            // acknowledged only then.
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
            // Forgets a kept `rotate` to a master the log lists by another event, too: this vault
            // staged a later key for that rotation, so no promote gets here first.
            master_log_of(executor, vault, did).await?;
            let id = executor
                .post_request(&ad4m_ldk::identity::DeviceRequestBody::SendMaster {}, None)
                .await?;
            match vault.forget_master_at(&scid, epoch)? {
                Forgot::Forgot => Ok(Refreshed::Asked(id)),
                // A key installed in between is the current one: the mark it owes is made.
                Forgot::Kept(kept) if kept == current => {
                    Ok(repair_mark(executor, vault, did, &chain, current, clock, random).await)
                }
                Forgot::Kept(_) => Ok(Refreshed::Unknown),
            }
        }
        // No key, or one whose index the vault cannot tell. With none, a record that still
        // lists this device holding is corrected: another holder's removal counts that entry.
        None => {
            sweep_own(executor, vault, did, &chain, random).await?;
            Ok(Refreshed::Unknown)
        }
        _ => Ok(Refreshed::Unknown),
    }
}

/// Takes this device off the list of holders when its vault lost the current master key: what
/// [`refresh_master`] does for a vault that keeps no key, and nothing else. For a read that must
/// not acquire a key or ask the person for anything, such as a device list. It reads no inbox, so
/// a master key that waits there stays for [`take_master`] or [`refresh_master`]. It takes,
/// promotes, stages, discards, forgets and unlocks nothing, and posts no request.
///
/// `true`: it wrote the record. This device is listed `holdsMaster: false`, with its "keeps
/// none" fact when the executor signs this caller one, and so are the other entries that name
/// this vault.
///
/// `false`: nothing to write. No master is current; or the vault keeps a key; or it has a staged
/// key, whose promote or discard is [`refresh_master`]'s; or this device's key is not valid at
/// the head; or the record does not say that this device keeps a key (`claims_master`; for a
/// `false` beside its positive fact, only a caller that gets facts writes); or the vault cannot
/// say that it keeps none; or a removal of the vault is open
/// ([`sweep_emptied`] checks the last three on the version its write builds on).
///
/// A read or write that fails is the error, and the next call tries again.
pub async fn unlist_lost_master<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    random: &dyn Random,
) -> Result<bool, ClientError> {
    let scid = scid_of(did)?;
    let chain = chain_of(executor, did).await?;
    if chain.state().current_master().is_none()
        || vault.staged_index(&scid)?.is_some()
        || vault.master_index(&scid)?.is_some()
    {
        return Ok(false);
    }
    sweep_own(executor, vault, did, &chain, random).await
}

/// [`sweep_emptied`] for the executor's own device, while its key is valid at the head of
/// `chain`, whose master is current. Answers whether it wrote.
async fn sweep_own<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &KelChain,
    random: &dyn Random,
) -> Result<bool, ClientError> {
    let head = chain.head().seq;
    let own = executor.status().await?.key_id;
    let Some(own) = own.filter(|own| chain.state().key_valid_at(own, head)) else {
        return Ok(false);
    };
    let scid = scid_of(did)?;
    let here = vault.vault_id(&scid)?;
    let written = sweep_emptied(executor, vault, did, &scid, here, Some(&own), random).await?;
    Ok(written.is_some())
}

/// The executor's device key id in the log of its identity.
async fn own_key_id<R: ExecutorRpc>(executor: &ViaExecutor<R>) -> Result<KeyId, ClientError> {
    executor
        .status()
        .await?
        .key_id
        .ok_or_else(|| ClientError::Protocol("the executor's device key is in no log".into()))
}

/// The vault keeps the log's current master `current` of `did` and this device's custody note
/// is a [`CustodyNote::MarkOwed`]: an acquisition was cut off after its intent — before its
/// store, between the store and its mark, or before its ack. A master key that still waits in
/// the inbox is taken again ([`take_master`]: a fresh intent, the store, the mark, the ack),
/// so the mark is made and the message consumed in one go ([`Refreshed::Taken`]). `None` when
/// none waits, or the take fails in a way a retry would not pass (a key that does not check):
/// [`repair_mark`] then marks from a landed note or clears a stale one. A take that fails in a
/// way a later try may pass ([`unanswered`], or a vault that could not be used this time),
/// while the note's acquisition has not landed, leaves the note for the next refresh
/// ([`Refreshed::Repaired`] with the error).
async fn retake_owed<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    current: u32,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Option<Refreshed> {
    // Errors here are left to the repair, which reads the same things and reports them.
    let key_id = own_key_id(executor).await.ok()?;
    let note = vault.custody_note(scid, &key_id).ok()??;
    if !matches!(note, CustodyNote::MarkOwed { .. }) {
        return None;
    }
    match take_master(executor, vault, random).await {
        Ok(Some(mut taken)) if taken.did == did => {
            complete_taken(executor, vault, &mut taken, clock, random).await;
            Some(Refreshed::Taken(taken))
        }
        Ok(_) => None,
        Err(e)
            if (unanswered(&e)
                || matches!(
                    e,
                    ClientError::Vault(
                        VaultError::Unavailable(_)
                            | VaultError::Cancelled
                            | VaultError::NoScreenLock
                            | VaultError::Expired
                    )
                ))
                && !note.landed(vault, scid).unwrap_or(false) =>
        {
            Some(Refreshed::Repaired {
                index: current,
                record: Err(e),
            })
        }
        Err(_) => None,
    }
}

/// The vault keeps the log's current master `current` of `did` (`chain`): the mark this device
/// owes made now ([`Refreshed::Repaired`]), else [`Refreshed::Current`]. What owes it is this
/// device's custody note, never the record alone:
///
/// - [`CustodyNote::Released`]: nothing, not even a record read — the copy was given up, and
///   a key in the shared vault since is another acquisition's to mark;
/// - [`CustodyNote::MarkOwed`] that has not landed, with no intent for `current`: cleared,
///   then as no note;
/// - one with such an intent: where the record carries this device's own holder fact that it
///   keeps none, the intent becomes a receipt ([`commit_own`]) and is marked as below; else it
///   proves nothing and is decided as no note (below). A record that cannot be read leaves it;
/// - a note that has landed, or holds such an intent, while a removal of the vault is pending
///   ([`vault_emptying`]): left as it is;
/// - a landed one: when the
///   record marks this device `holdsMaster:
///   true` with `current`, with the holder fact that proves it in this vault
///   ([`record::lacks_fact`]), and its
///   recovery pair is current, the mark is written
///   again as the device ([`hold_mark_as`], no unlock), then cleared; else marked from the vault's
///   custody while the note is still that one ([`Gate::Repair`]), then cleared. With no
///   record at all, that mark is its first version (a create whose write failed, or one that
///   `resume` finished). A note
///   that carries a recovery key ([`CustodyNote::recovery_key`]) the record lacks is
///   written as the master, which installs it, and adds this device's entry where another
///   device made the record without one. A record that does not list the device is otherwise
///   left as it is;
/// - no note: only a device the record lists `holdsMaster: true` on this vault already, whose
///   own holder fact says that it keeps `current` or an earlier master here ([`keeps_here`]),
///   and whose recovery pair is stale or whose entry names another index, is written again
///   (re-attesting, or carrying the index forward) — and only while the entry still says
///   `true` ([`Gate::Carry`]), so a removal's `false` that landed first is never overridden.
///   An intent that proves nothing is decided the same way, and writes such an entry even when
///   it shows the mark: it is cleared after that write carries the proof ([`Marked::met`]), or
///   where the entry is not `true` on this vault, never before.
///
/// A device the record does not list, or lists `offered` or `false`, or `true` without that
/// fact, with no note, owes nothing: no unlock and no prompt, whatever the recovery pair. Without a stale pair, and
/// with no recovery key to install, the writes go as the device, and as the master (one [`MasterUse::Record`] unlock) only when the
/// device's is refused [`ClientError::RecoveryNeedsReattest`]. A repair refused
/// ([`ClientError::CustodyNoteMoved`]: the note, the custody or the entry changed under its
/// write) decides again from what is there now; one refused every time is answered
/// [`Refreshed::Current`].
#[allow(clippy::too_many_arguments)]
async fn repair_mark<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &KelChain,
    current: u32,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Refreshed {
    let repair = || async {
        let scid = scid_of(did)?;
        let key_id = executor.status().await?.key_id.ok_or_else(|| {
            ClientError::Protocol("the executor's device key is in no log".into())
        })?;
        // Each pass decides on a vault that keeps `current`.
        if vault.master_index(&scid)? != Some(current) {
            return Ok(None);
        }
        let mut note = vault.custody_note(&scid, &key_id)?;
        // Clears a note that proves nothing, unless it changed. An operation still in flight
        // whose intent goes here puts its receipt on top when its store lands ([`commit_own`]).
        let clear =
            |stale: &CustodyNote| vault.swap_custody_note(&scid, &key_id, Some(stale), None);
        // This device's intent for `current` in a note that has not landed: an acquisition cut
        // off before its receipt, or one still in flight. The record read below judges it.
        let mut cut_off = None;
        if note
            .as_ref()
            .is_some_and(|note| note.standing() == Standing::Released)
        {
            return Ok(None);
        }
        // Open intents only, or a receipt for another index than the one the vault keeps: no
        // acquisition of this device proves the key the vault keeps (an intent cut off before
        // its store or promote, or after it without its receipt; a later key that another app
        // kept). Without an intent for `current` the note goes now.
        if let Some(stale) = note.clone() {
            if !stale.landed(vault, &scid)? {
                cut_off = stale.layers().into_iter().find(|layer| {
                    matches!(
                        layer,
                        CustodyNote::MarkOwed { index, acquired: false, .. } if *index == current
                    )
                });
                if cut_off.is_none() {
                    if !clear(&stale)? {
                        return Ok(None);
                    }
                    note = None;
                }
            }
        }
        // A removal of this vault is pending: no mark may say `true` now, and the receipt that
        // removal puts on this note ([`owe_restore`]) must stay while its write may still
        // replace the `true` the record lists. Read after the note, before the record.
        if note.is_some() && vault_emptying(vault, &scid, vault.custody_epoch(&scid)?)? {
            return Ok(None);
        }
        let opened = match record::read_as(
            executor,
            vault,
            did,
            &mut chain.clone(),
            &Reader::Executor,
            random,
        )
        .await
        {
            // No record key is wrapped for this device: the record does not list it.
            Err(ClientError::Record(RecordError::NoEntry(_))) => {
                if let (Some(_), Some(stale)) = (&cut_off, &note) {
                    clear(stale)?;
                }
                return Ok(None);
            }
            read => read?,
        };
        // An intent proves nothing, but this device's own word that it keeps none is untrue
        // where the vault keeps the key that the device set out to acquire: an unlisting that
        // was on its way while the key came (module docs, "A lost key"). The intent then owes
        // the mark, as a receipt. Else the note stays open: it goes only after a mark written
        // here, or where the record does not list this device holding.
        let mut open = None;
        if let Some(intent) = &cut_off {
            let keeps_none = opened
                .as_ref()
                .and_then(|o| o.record.devices.get(&key_id))
                .and_then(|entry| own_fact(chain, &key_id, entry))
                .is_some_and(|fact| !fact.holds_master);
            if keeps_none {
                commit_own(vault, &scid, &key_id, intent)?;
                note = vault.custody_note(&scid, &key_id)?;
            } else {
                open = note.take();
            }
        }
        // A `create` kept the recovery key for the first record it could not write: only the
        // master installs it, on a record that has none.
        let install = note
            .as_ref()
            .is_some_and(|note| note.recovery_key(chain).is_some())
            && opened
                .as_ref()
                .is_none_or(|o| o.recovery.is_none() && o.recovery_key.is_none());
        // Here a note is a landed receipt.
        let listed = opened
            .as_ref()
            .and_then(|o| Some((o, o.record.devices.get(&key_id)?)));
        let (gate, stale, spent) = match listed {
            // No record yet (a create whose first write failed, or one that `resume`
            // finished), or one another device made first that does not list this device and
            // lacks the key the create kept: the receipt owes it, and the mark's write makes it.
            None => match note {
                Some(owed) if opened.is_none() || install => (Gate::Repair(owed), false, false),
                _ => {
                    if let Some(open) = &open {
                        clear(open)?;
                    }
                    return Ok(None);
                }
            },
            Some((opened, entry)) => {
                let stale = opened.recovery.is_none() && opened.recovery_key.is_some();
                // A listed `true` counts here only when it names this vault: one that names
                // another vault says nothing about the key this vault keeps.
                let here = vault.vault_id(&scid)?;
                let holding = entry.holds_master == HoldsMaster::Yes && entry.vault == Some(here);
                let marked = holding && entry.master_index == Some(current);
                let spent = proof_spent(vault, chain, &key_id, entry, current)?;
                // A receipt whose mark the entry shows already, and proves.
                let shown = note.is_some()
                    && marked
                    && !stale
                    && !install
                    && !record::lacks_fact(executor, vault, chain, &key_id, entry, current).await?;
                match note {
                    // The entry proves the holding, so the device writes it again, with no
                    // unlock: the version must move before the receipt goes (module docs,
                    // "A lost key").
                    Some(_) if shown => {
                        let marked = hold_mark_as(
                            executor,
                            vault,
                            did,
                            &scid,
                            &key_id,
                            &Reader::Executor,
                            random,
                        )
                        .await?;
                        if let Some(token) = marked.met {
                            clear_own(vault, &scid, &key_id, token, &marked)?;
                        }
                        return Ok(Some(marked.version));
                    }
                    Some(owed) => (Gate::Repair(owed), stale, spent),
                    // Without a receipt, the entry's `true` and vault are any record writer's
                    // word: the device's own fact must say it too. Beside an open intent the
                    // mark is written even when the entry shows it: the version must move
                    // before the intent goes.
                    None if holding
                        && (stale || !marked || open.is_some())
                        && keeps_here(chain, &key_id, entry, &here, current) =>
                    {
                        (Gate::Carry(open), stale, spent)
                    }
                    None => {
                        if let (false, Some(open)) = (holding, &open) {
                            clear(open)?;
                        }
                        return Ok(None);
                    }
                }
            }
        };
        let marked = mark_gated(
            executor,
            vault,
            did,
            &scid,
            &key_id,
            gate,
            stale || install,
            spent,
            clock,
            random,
        )
        .await?;
        if let Some(token) = marked.met {
            clear_own(vault, &scid, &key_id, token, &marked)?;
        }
        Ok(Some(marked.version))
    };
    // A repair refused because the note, the custody or the entry changed under it decides
    // again from what is there now.
    let mut repaired = repair().await;
    for _ in 1..record::MAX_WRITES {
        if !matches!(repaired, Err(ClientError::CustodyNoteMoved)) {
            break;
        }
        repaired = repair().await;
    }
    match repaired {
        Ok(None) | Err(ClientError::CustodyNoteMoved) => Refreshed::Current,
        Ok(Some(version)) => Refreshed::Repaired {
            index: current,
            record: Ok(version),
        },
        Err(e) => Refreshed::Repaired {
            index: current,
            record: Err(e),
        },
    }
}

/// [`hold_mark_gated`] under `gate`: as the master the vault keeps when only it can write the
/// recovery pair (`by_master`: the pair is stale and the write re-attests it, or the record
/// has none and the write installs the one the note kept; one [`MasterUse::Record`] unlock),
/// else as the device, and as the master when the device's write is refused
/// [`ClientError::RecoveryNeedsReattest`] (the pair went stale since the read). A repair
/// ([`Gate::Repair`]) also proves the holder fact first, as the master it unlocks, when the
/// vault keeps no usable one of this device ([`unproven_epoch`], [`prove_unlocked`]): so it
/// always unlocks then, and a promote whose own mark failed before its proof is never left
/// naming the old key.
#[allow(clippy::too_many_arguments)]
async fn mark_gated<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    key_id: &KeyId,
    gate: Gate,
    by_master: bool,
    spent: bool,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Marked, ClientError> {
    // A repair holds the master again: where the vault keeps no usable fact of this device, it
    // proves one first, or the write would carry the entry's old fact and the cleared receipt
    // would owe nothing more.
    let proof_epoch = match gate {
        Gate::Repair(_) | Gate::Carry(_) if spent => Some(vault.custody_epoch(scid)?),
        Gate::Repair(_) | Gate::Carry(_) => unproven_epoch(vault, scid, key_id)?,
        Gate::Custody => None,
    };
    if !by_master && proof_epoch.is_none() {
        match hold_mark_gated(
            executor,
            vault,
            did,
            scid,
            key_id,
            &Reader::Executor,
            gate.clone(),
            None,
            RecoveryWrite::Keep,
            None,
            random,
        )
        .await
        {
            Err(ClientError::RecoveryNeedsReattest) => {}
            other => return other,
        }
    }
    let (_, chain) = master_log_of(executor, vault, did).await?;
    let recovery_key = match &gate {
        Gate::Repair(receipt) => receipt.recovery_key(&chain),
        _ => None,
    };
    let unlocked = vault.unlock(scid, MasterUse::Record, clock.now())?;
    let unproven = prove_unlocked(
        executor,
        vault,
        did,
        scid,
        key_id,
        &unlocked,
        proof_epoch,
        clock,
    )
    .await?;
    hold_mark_gated(
        executor,
        vault,
        did,
        scid,
        key_id,
        &Reader::Master {
            master: &unlocked,
            clock,
        },
        gate,
        None,
        recovery_key
            .as_ref()
            .map_or(RecoveryWrite::Keep, RecoveryWrite::IfMissing),
        unproven,
        random,
    )
    .await
}

/// Removes the master key of `did`, its executor's identity, from this device. Refused with
/// [`ClientError::OnlyCopy`] unless the record lists another device valid at the head as holding
/// the current master key ([`another_copy`]). A listing proves no live copy: a device counts
/// while the record keeps a qualifying positive holder fact of it (a rename keeps the old fact, a rotation ends it).
/// A device whose vault lost the key writes a fact that it keeps none at its next
/// [`refresh_master`]; a device that can no longer sign counts until it is revoked. The record
/// lists it as `holdsMaster: true` with the log's current master index, its own holder fact
/// says the same, and the log lets it keep the master key
/// ([`may_keep_master`]; the record's device kind grants nothing, any linked device can write
/// the record). The check runs on the
/// record version the write builds on, again after each stale version ([`record::write_if`]),
/// so of two holders removing it at once at most one does. From the custody service, the write
/// that marks this device `holdsMaster: false` also carries its holder fact that it keeps none,
/// so a later writer that lists it as a holder again gets it no master key.
///
/// The order: the custody epoch is read; a [`CustodyNote::Released`] layer with it goes on
/// top of this device's custody note; the epoch is read again, and when it moved (a store
/// came between) the release is removed and the steps start again ([`release`]); the same
/// release goes on the vault's own note ([`VAULT_NOTE`]), so no mark through another device
/// key on this vault writes `true` while this removal is pending (the releases there that read
/// an older epoch go); the record
/// marks this device `holdsMaster: false`, only while the release is still the top layer; every
/// master-key message waiting in this device's inbox is acknowledged
/// ([`ViaExecutor::waiting_masters`]); the
/// vault forgets the key ([`Vault::forget_master_at`] that epoch, so a key another app sharing
/// the vault installed in between, the same one included, is never removed); and, when it
/// forgot, the entry is marked again from the vault ([`hold_mark`]: `false`, the note standing
/// released). The release is durable before the `false` write: every holder mark reads the
/// note on the record version it builds on, so a repair decided before the release either
/// landed before the `false` (which overwrites it) or sees the release and writes nothing.
///
/// The removal first reserves ([`Vault::reserve_removal`]), which moves the custody epoch;
/// the forget is [`Vault::forget_master_at`] the epoch the release read after it, so a key
/// another app sharing the vault installed since, the same one included, is never removed.
/// A forget that finds such a key ([`Forgot::Kept`]) answers [`ClientError::CustodyMoved`]
/// with the retry list kept: the caller removes again.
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
/// - **A key stored after the release read the epoch:** new custody: the record is marked from
///   that key and the removal answers [`ClientError::CustodyMoved`]. A key stored between the
///   reservation and that read belongs to the epoch the forget takes, so it is removed.
///
/// # Notes and failures
///
/// A layer of this device's acquisition put on the note after the release stops the removal
/// with [`ClientError::CustodyNoteMoved`]. A refused or failed record write removes only this
/// removal's own release (its token), wherever it is, and leaves the key where it was: it never
/// puts back a note that another operation owns. A forget that finds a key installed since
/// ([`Forgot::Kept`]) released nothing: the release is removed, the entry is marked from
/// the vault and the note in place ([`hold_mark`]), and the other entries on this vault that
/// the write marked `false` are marked again from the vault ([`mark_cleared_again`]). The
/// vault's release is taken out right after the forget, and before this device's release on
/// every failure. Before the record write, each other entry it clears whose device signed that it
/// keeps a key here ([`keeps_here`]) gets a receipt on its device's custody note
/// ([`owe_restore`]), so marks that cannot be written again here are made by that device's own
/// [`refresh_master`]. A failed record write, inbox read, acknowledgement or forget released
/// nothing either, the key still in the vault: this device's release is removed too, the error
/// is the answer, and the entries the write marked `false` (a failed write may have landed) are
/// marked from the vault again ([`mark_kept_again`]; this device's only when it was listed
/// holding here and its own fact said so ([`keeps_here`]), and by the next
/// [`refresh_master`] when the proof it kept is older than the removal's "keeps none"), so the
/// caller calls again. When the removal finished with its release
/// in place, it retires the releases below that release ([`retire_below`]), so a repeat removal
/// (a retry after an uncertain answer, on a vault that is empty already) keeps one release in
/// the note, not one per removal. Answers the record version written.
///
/// The acknowledgement is there because a take whose record write failed leaves its message in
/// the inbox, and a later take would store the removed key again. It comes after the only-copy
/// check, which the write carries, and before the forget, so a stop in between leaves the key in
/// the vault. A key a holder sends after the removal is a new delivery. Only an adapter with the
/// enc key ([`crate::WithEncKey`], a phone's `ViaStore`) names a message's kind, so through a
/// plain executor connection the removal acknowledges nothing: no app takes a master key through
/// one.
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
    // The physical vault this removal empties: the copy every entry naming it relies on.
    let here = vault.vault_id(&scid)?;
    // Before the record is read: holder marks and proofs that began before this stop, and the
    // forget below holds only while this custody state lasts. The release below reads the
    // epoch the reservation moved to.
    vault.reserve_removal(&scid)?;
    let (epoch, released) = release(vault, &scid, &own, random)?;
    let token = released.token();
    // The same release on the vault's own note, before the write that marks every entry on
    // this vault `false`: a mark through another device key on this vault reads it, so it
    // writes no `true` while this removal is pending. Taken out after the forget. Releases there
    // that read an older epoch are past ([`vault_emptying`]) and go: one that a removal cut off
    // after its push left, under a device note that an acquisition cleared since, is in no
    // other note that a removal retires from.
    let pushed = swap_layers(vault, &scid, VAULT_NOTE, |layers| {
        layers.retain(
            |layer| !matches!(layer, CustodyNote::Released { epoch: read, .. } if *read < epoch),
        );
        layers.insert(0, released.clone());
        Some(())
    });
    if let Err(e) = pushed {
        pop_own(vault, &scid, &own, token)?;
        return Err(e);
    }
    // The other entries on this vault that the write marks `false`, read on the version it
    // builds on: a removal that releases nothing marks them again. Those whose own device
    // signed that it keeps the key here come with the token of the receipt owed on its note
    // ([`owe_restore`]).
    let cleared: RefCell<Vec<(KeyId, Option<NoteToken>)>> = RefCell::new(Vec::new());
    // Every other device the record lists: their notes on this vault, if any, are retired once
    // the forget landed ([`retire_forgotten`]).
    let others: RefCell<Vec<KeyId>> = RefCell::new(Vec::new());
    // Whether that version listed this device as a holder on this vault, with its own signed
    // word for it: a removal that releases nothing marks it again.
    let held_own = Cell::new(false);
    let removed = async {
        let (events, log_chain) = log_of(executor, did).await?;
        // Set when a store on this vault came after the release: the forget will keep that
        // key, so the other entries on this vault are left as they are.
        let moved = Cell::new(false);
        let check = |record: Option<&PrivateRecord>, chain: &KelChain| {
            // Only an attempt that passes leaves something to mark again. An earlier attempt
            // wrote nothing, so what it owed goes.
            held_own.set(false);
            for (key_id, owed) in cleared.take() {
                if let Some(owed) = owed {
                    pop_own(vault, &scid, &key_id, owed)?;
                }
            }
            // An acquisition of this device put its note over the release: it wins, and its
            // mark follows this write. Nothing is released.
            if vault.custody_note(&scid, &own)?.map(|note| note.token()) != Some(token) {
                return Err(ClientError::CustodyNoteMoved);
            }
            // The events may lag the chain the write read; a key `add`ed since is no copy yet.
            if !record.is_some_and(|r| another_copy(r, &events, chain, &own, &here)) {
                return Err(ClientError::OnlyCopy);
            }
            // Read after the version this write builds on: a store since then is followed by
            // its own mark, on a newer version, which this write never overwrites.
            if !moved.get() && vault.custody_epoch(&scid)? != epoch {
                moved.set(true);
                return Err(ClientError::CustodyNoteMoved);
            }
            *others.borrow_mut() = record
                .map(|r| r.devices.keys().filter(|id| *id != &own).cloned().collect())
                .unwrap_or_default();
            let kept = vault.master_index(&scid)?;
            // Any record writer can set an entry's fields: only the device's own signed word
            // that it kept a key in this vault earns it a receipt, this device included.
            let listed_here = |entry: &DeviceEntry| {
                entry.holds_master == HoldsMaster::Yes && entry.vault == Some(here)
            };
            let signed_here = |id: &str, entry: &DeviceEntry| {
                kept.is_some_and(|kept| keeps_here(chain, id, entry, &here, kept))
            };
            held_own.set(
                record
                    .and_then(|r| r.devices.get(&own))
                    .is_some_and(|entry| listed_here(entry) && signed_here(&own, entry)),
            );
            *cleared.borrow_mut() = match record {
                Some(r) if !moved.get() => r
                    .devices
                    .iter()
                    .filter(|(id, entry)| *id != &own && listed_here(entry))
                    .map(|(id, entry)| {
                        let owed = signed_here(id, entry).then(|| restore_token(random));
                        (id.clone(), owed)
                    })
                    .collect(),
                _ => Vec::new(),
            };
            // Owed before the write that clears them: a write whose answer is lost, marks that
            // fail after it and an app that stops all leave each device its own way back.
            if let Some(kept) = kept {
                for (key_id, owed) in cleared.borrow().iter() {
                    if let Some(owed) = owed {
                        owe_restore(vault, &scid, key_id, kept, epoch, *owed)?;
                    }
                }
            }
            Ok(())
        };
        let own_false = Change::HoldsMaster {
            key_id: own.clone(),
            holds: HoldsMaster::No,
        };
        // The device's own word goes with the mark: no writer can make it a holder again.
        let own_word = Change::HolderFact { kept: None };
        // Every entry on this vault named the copy the forget takes: all of them go `false`
        // in the same write as this device's, before the forget, so no removal on another
        // vault counts this one after it is gone.
        let emptied = [
            own_false.clone(),
            Change::VaultEmptied { vault: here },
            own_word.clone(),
        ];
        let version = match record::write_if(executor, vault, did, &emptied, &check, random).await {
            Err(ClientError::CustodyNoteMoved) if moved.get() => {
                record::write_if(executor, vault, did, &[own_false, own_word], &check, random)
                    .await?
            }
            written => written?,
        };
        Ok::<_, ClientError>((version, log_chain))
    }
    .await;
    let (_, log_chain) = match removed {
        Ok(removed) => removed,
        Err(e) => {
            // Nothing was released: this removal's releases are taken out, wherever they are
            // now. The vault's first, so a release there never outlives the device's.
            pop_own(vault, &scid, VAULT_NOTE, token)?;
            pop_own(vault, &scid, &own, token)?;
            // The write may have landed with its answer lost. Entries it did not mark `false`
            // are left as they are. The write's error is the answer.
            let _ = mark_kept_again(
                executor,
                vault,
                did,
                &scid,
                &own,
                held_own.get(),
                here,
                &cleared.take(),
                random,
            )
            .await;
            return Err(e);
        }
    };
    let forgot = async {
        // Before the forget: a stop or a failure here leaves the key in the vault, never a
        // removed key waiting to be taken again.
        for id in executor.waiting_masters().await? {
            executor.inbox_ack(&id).await?;
        }
        // Compare-and-delete on the custody epoch read before the only-copy check: a key
        // another app sharing the vault installed since (a duplicate delivery of the same
        // master taken, a promote) is never removed, whatever its index, since the check did
        // not see it. An unknown index (`None`) forgets nothing, and is no removal either: a
        // key may be kept.
        if vault.master_index(&scid)?.is_none() {
            // A removal whose forget landed and whose later step failed finds the vault
            // empty: its cleanup still runs, so the stage and the retry list do not outlive
            // the key.
            clear_after_removal(vault, &scid, &log_chain)?;
            return Err(ClientError::Protocol(
                "the vault cannot tell which master key it keeps, if any: none was forgotten"
                    .into(),
            ));
        }
        Ok::<_, ClientError>(vault.forget_master_at(&scid, epoch)?)
    }
    .await;
    // The forget is done (or failed, or there was none): the vault keeps no key at the epoch
    // the release read any more, or keeps it on purpose. The vault's release goes.
    pop_own(vault, &scid, VAULT_NOTE, token)?;
    let forgot = match forgot {
        Ok(forgot) => forgot,
        Err(e) => {
            // Nothing was forgotten: this removal released nothing. The error of the
            // acknowledgement or of the forget is the answer, whatever the marking below meets.
            pop_own(vault, &scid, &own, token)?;
            let _ = mark_kept_again(
                executor,
                vault,
                did,
                &scid,
                &own,
                held_own.get(),
                here,
                &cleared.take(),
                random,
            )
            .await;
            return Err(e);
        }
    };
    let version = match forgot {
        Forgot::Forgot => {
            // The key is gone: no removal's owed mark for another device may outlive it.
            retire_forgotten(vault, &scid, &others.take(), epoch)?;
            // A holder mark that read the custody before this forget (between the write
            // above and here) may have written `true` back: mark again from the vault and
            // the release (`false`), so the record matches the vault once the key is gone.
            let marked = hold_mark_as(executor, vault, did, &scid, &own, &Reader::Executor, random)
                .await?
                .version;
            // The same for the other entries on this vault: a mark of theirs whose store
            // came before the epoch read may have landed after the write above.
            sweep_emptied(executor, vault, did, &scid, here, None, random)
                .await?
                .unwrap_or(marked)
        }
        // A key installed after the epoch was read stays, so this removal released nothing:
        // the note goes back to what it replaced (an owed mark the installing take noted first
        // among them, which the next refresh then makes) — only while it is still this
        // removal's own. When another note replaced it (this device's acquisition since, or
        // another removal), that note's operation owns it; the record is then marked from the
        // vault and the note in place, so a key this device took since is not left marked
        // `false` with nothing owing its mark. The person removes again.
        Forgot::Kept(_) => {
            pop_own(vault, &scid, &own, token)?;
            let own_mark =
                hold_mark_as(executor, vault, did, &scid, &own, &Reader::Executor, random).await;
            // The write above marked the other entries on this vault `false`, and the vault
            // still keeps a key: they are marked again from it, whatever this device's mark met.
            let cleared = cleared.take();
            mark_cleared_again(executor, vault, did, &scid, here, &cleared, random).await?;
            own_mark?;
            return Err(ClientError::CustodyMoved);
        }
    };
    // The release stands now: this removal never takes it out again. The releases below it are
    // retired, so repeat removals do not grow the note.
    let retired = retire_below(vault, &scid, &own, token)?;
    // The vault's releases of those older removals (cut off before they took theirs out) go
    // with them.
    if !retired.is_empty() {
        swap_layers(vault, &scid, VAULT_NOTE, |layers| {
            let before = layers.len();
            layers.retain(|layer| !retired.contains(&layer.token()));
            (layers.len() != before).then_some(())
        })?;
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

/// After a removal released nothing: the vault still keeps its key, so the entries the
/// removal's write marked `false` are marked from it again. This device's own (when it was
/// listed holding here and its own fact said it keeps a key here, `held_own`) as an owed mark
/// with its receipt, so a refresh makes the mark
/// when this write fails; the others (`cleared`) by [`mark_cleared_again`], whatever this
/// device's mark met. A receipt one of the others has already ([`owe_restore`]) stays when its
/// mark cannot be written.
///
/// This device's mark is not written here when the record has a holder fact of it and the vault
/// keeps no usable proof ([`has_proven_fact`]: the removal's "keeps none" is newer): proving
/// again needs the master, so the receipt stays and the next refresh proves and marks.
#[allow(clippy::too_many_arguments)]
async fn mark_kept_again<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    own: &KeyId,
    held_own: bool,
    here: VaultId,
    cleared: &[(KeyId, Option<NoteToken>)],
    random: &dyn Random,
) -> Result<(), ClientError> {
    let Some(kept) = vault.master_index(scid)? else {
        return Ok(());
    };
    let own_mark = async {
        if !held_own {
            return Ok(());
        }
        let owed = CustodyNote::owed(kept, vault.custody_epoch(scid)?, random);
        note_owed(vault, scid, own, &owed)?;
        commit_own(vault, scid, own, &owed)?;
        // Raises the vault's marks to the record's facts.
        record::read(executor, vault, did).await?;
        if vault.record_seen(scid)?.holder_facts.contains_key(own)
            && !has_proven_fact(vault, scid, own)?
        {
            return Ok(());
        }
        let marked =
            hold_mark_as(executor, vault, did, scid, own, &Reader::Executor, random).await?;
        clear_own(vault, scid, own, owed.token(), &marked)
    }
    .await;
    mark_cleared_again(executor, vault, did, scid, here, cleared, random).await?;
    own_mark
}

/// Marks `false` every entry that still names vault `here` ([`Change::VaultEmptied`]) while the
/// vault keeps no key of `scid`. Checked on the version the write builds on: a key stored since
/// is followed by its own mark, which this write never overwrites. `None`: nothing written.
///
/// - `own: None`, after a removal forgot the key: written when an entry names `here`.
/// - `own: Some`, a [`refresh_master`] or an [`unlist_lost_master`] that found no key: written
///   while the record lists that device, the executor's own, `holdsMaster: true`. Its entry goes `false` whichever vault it
///   names (a wiped vault draws a new id), with its "keeps none" fact. A caller that is not the
///   custody service gets no fact ([`ViaExecutor::sign_holder_fact`]), so its write leaves the
///   device's older fact that it keeps a key beside the `false`. Written for that state too,
///   once the executor signs this caller a fact, and only then. Not while the
///   vault cannot say that it keeps none ([`Vault::keeps_master`]), or while a removal of the
///   vault is pending ([`vault_emptying`]). The device's custody note stops nothing (module
///   docs, "A lost key").
async fn sweep_emptied<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    here: VaultId,
    own: Option<&KeyId>,
    random: &dyn Random,
) -> Result<Option<u64>, ClientError> {
    let idle = Cell::new(false);
    // Whether a `false` beside the positive fact waits for a caller that gets facts, and whether
    // this one does. Asked only for that state.
    let (unretired, signs) = (Cell::new(false), Cell::new(false));
    let check = |record: Option<&PrivateRecord>, chain: &KelChain| {
        let holds = match own {
            None => {
                record.is_some_and(|r| r.devices.values().any(|e| e.vault == Some(here)))
                    && vault.master_index(scid)?.is_none()
            }
            Some(own) => {
                record
                    .and_then(|r| r.devices.get(own))
                    .is_some_and(|entry| {
                        // A `false` beside a positive fact: only a caller that gets facts.
                        let unsigned = entry.holds_master == HoldsMaster::No;
                        let claims = claims_master(chain, own, entry);
                        unretired.set(claims && unsigned && !signs.get());
                        claims && (!unsigned || signs.get())
                    })
                    && !vault.keeps_master(scid)?
                    && !vault_emptying(vault, scid, vault.custody_epoch(scid)?)?
            }
        };
        if !holds {
            idle.set(true);
            return Err(ClientError::CustodyNoteMoved);
        }
        Ok(())
    };
    let mut changes = vec![Change::VaultEmptied { vault: here }];
    if let Some(own) = own {
        changes.push(Change::HoldsMaster {
            key_id: own.clone(),
            holds: HoldsMaster::No,
        });
        changes.push(Change::HolderFact { kept: None });
    }
    loop {
        match record::write_if(executor, vault, did, &changes, &check, random).await {
            Ok(version) => return Ok(Some(version)),
            Err(ClientError::CustodyNoteMoved) if idle.get() => {}
            Err(e) => return Err(e),
        }
        // As in [`record::lacks_fact`]: the signature asked for tells whether this caller gets
        // facts, and is dropped. A caller that gets none would write at every refresh.
        if !unretired.take() || executor.sign_holder_fact(None, 1).await?.is_none() {
            return Ok(None);
        }
        signs.set(true);
    }
}

/// Puts a release on top of device `key_id`'s custody note for `scid`, bound to the custody
/// epoch read before it, and checks that the epoch did not move while it was written. A store
/// between the read and the release (an acquisition that completed and cleared its note) moves
/// the epoch: the release is taken out and written again from a fresh read, so the forget is
/// bound to a custody state that includes that store. Answers the epoch and the release.
fn release(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    random: &dyn Random,
) -> Result<(u64, CustodyNote), ClientError> {
    for _ in 0..NOTE_SWAPS {
        let epoch = vault.custody_epoch(scid)?;
        // Its own token: only this removal's layer is ever taken out.
        let released = CustodyNote::released(epoch, random);
        push_note(vault, scid, key_id, &released)?;
        let now = vault.custody_epoch(scid);
        if matches!(now, Ok(now) if now == epoch) {
            return Ok((epoch, released));
        }
        // Moved, or not read: the release is taken out either way.
        pop_own(vault, scid, key_id, released.token())?;
        now?;
    }
    Err(note_busy())
}

/// Retires the releases below the release of `token`'s removal, which stands for good (its
/// removal finished and never takes it out again). Each operation that can take that release
/// out either takes out the releases below it too or puts a receipt above them that supersedes
/// them: a receipt whose intent is below them removes every release above its intent with an
/// epoch not later than its own, and the epoch of a lower release is not later than the epoch
/// of a higher one ([`release`] reads the epoch again after its push); a receipt whose intent
/// sits between this release and an older one removes this release and supersedes the older
/// one, and its clear takes that one out; a clear removes every layer below its receipt. So no
/// flow can see a release below a release that stands. Intents and receipts stay: an open
/// intent can be a take still in flight, and only its own operation changes it. No change when
/// the release is not in the note. Answers the tokens of the releases retired.
fn retire_below(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    token: NoteToken,
) -> Result<Vec<NoteToken>, ClientError> {
    let retired = swap_layers(vault, scid, key_id, |layers| {
        let at = layers.iter().position(|layer| layer.token() == token)?;
        let mut retired = Vec::new();
        let mut i = 0;
        layers.retain(|layer| {
            i += 1;
            let keep = i <= at + 1 || !matches!(layer, CustodyNote::Released { .. });
            if !keep {
                retired.push(layer.token());
            }
            keep
        });
        Some(retired)
    })?;
    Ok(retired.unwrap_or_default())
}

/// The first bytes of the token of a receipt that a removal owes another device
/// ([`owe_restore`]): by them a finished removal tells these from the receipts of acquisitions
/// ([`retire_forgotten`]), whichever removal wrote them.
const RESTORE: [u8; 8] = *b"restore:";

/// A fresh token for [`owe_restore`].
fn restore_token(random: &dyn Random) -> NoteToken {
    let mut token = NoteToken::new(random);
    token.0[..RESTORE.len()].copy_from_slice(&RESTORE);
    token
}

/// Whether `layer` is a receipt that a removal owes the device ([`owe_restore`]).
fn is_restore(layer: &CustodyNote) -> bool {
    layer.token().0.starts_with(&RESTORE)
}

/// Puts, or moves to `kept`, the receipt of `token` on the custody note of device `key_id`:
/// another app on this vault, whose entry a removal's write marks `false`. While the vault
/// keeps master `kept`, that device's own [`refresh_master`] then marks it `true` again, as for
/// any mark it owes ([`repair_mark`]). `epoch` is the custody epoch the removal read.
///
/// The receipt goes under the open intents of the note, so an acquisition in flight puts its
/// own receipt above it, and above the receipt in effect, so the clear of an earlier mark does
/// not take it. It never goes over a release: that device gave its copy up.
fn owe_restore(
    vault: &dyn Vault,
    scid: &str,
    key_id: &str,
    kept: u32,
    epoch: u64,
    token: NoteToken,
) -> Result<(), ClientError> {
    let receipt = CustodyNote::MarkOwed {
        index: kept,
        epoch,
        token,
        acquired: true,
        recovery: None,
        restores: None,
    };
    swap_layers(vault, scid, key_id, |layers| {
        if let Some(at) = layers.iter().position(|layer| layer.token() == token) {
            layers[at] = receipt.clone();
            return Some(());
        }
        let at = layers
            .iter()
            .position(|layer| {
                !matches!(
                    layer,
                    CustodyNote::MarkOwed {
                        acquired: false,
                        ..
                    }
                )
            })
            .unwrap_or(layers.len());
        if matches!(layers.get(at), Some(CustodyNote::Released { .. })) {
            return None;
        }
        layers.insert(at, receipt.clone());
        Some(())
    })?;
    Ok(())
}

/// After a removal forgot the key at custody epoch `epoch`: takes from the notes of `key_ids`
/// what removals owed those devices ([`owe_restore`], known by [`is_restore`]) at `epoch` or
/// before, whether this removal or an earlier one that failed wrote it. The forget took the key
/// those marks are about; left standing, one would claim a key that another app keeps here
/// later. The receipts of acquisitions stay.
fn retire_forgotten(
    vault: &dyn Vault,
    scid: &str,
    key_ids: &[KeyId],
    epoch: u64,
) -> Result<(), ClientError> {
    for key_id in key_ids {
        swap_layers(vault, scid, key_id, |layers| {
            let before = layers.len();
            layers.retain(|layer| {
                !matches!(
                    layer,
                    CustodyNote::MarkOwed { epoch: read, .. }
                        if is_restore(layer) && *read <= epoch
                )
            });
            (layers.len() != before).then_some(())
        })?;
    }
    Ok(())
}

/// Whether a removal of this vault is pending for `scid` at custody epoch `epoch`: the vault's
/// own note ([`VAULT_NOTE`]) has a release that read `epoch`. A release that read an older
/// epoch is past: a store, a promote or a forget came after it, so its forget no longer takes
/// the key the vault keeps (or already took it).
fn vault_emptying(vault: &dyn Vault, scid: &str, epoch: u64) -> Result<bool, ClientError> {
    Ok(vault.custody_note(scid, VAULT_NOTE)?.is_some_and(|note| {
        note.layers().iter().any(
            |layer| matches!(layer, CustodyNote::Released { epoch: read, .. } if *read == epoch),
        )
    }))
}

/// After a removal released nothing ([`Forgot::Kept`], or a failure before its forget): marks
/// the entries
/// `cleared` (the other device keys on vault `here` that the removal's write marked `false`)
/// `holdsMaster: true` again with the index the vault keeps, as they were before a removal that
/// released nothing. One of `cleared` that is owed a receipt on its device's note
/// ([`owe_restore`]) comes with its token: the receipt is moved to the index the vault keeps
/// before the write, and taken out once this write marked the entry, even one that says `true`
/// already: any record writer can set that. A mark that is not written leaves the receipt to
/// that device's [`refresh_master`]. One with no token is only marked here. An entry is left as
/// it is when its device's own note stands released (it gave its copy up), the record no longer
/// lists it, or, with nothing owed, it lists it `true` already (its own mark, or the carry of
/// another mark on this vault, came first). Nothing is written while a removal of this vault is
/// pending ([`vault_emptying`]) or the vault keeps no key.
///
/// Fenced like [`hold_mark`]: the notes and the custody epoch are read again on the version the
/// write builds on, and the epoch after the write. When the epoch moved under the write, the
/// marks follow the vault again: a vault that keeps no key then is swept
/// ([`sweep_emptied`]). Answers the version written, `None` when nothing was written.
#[allow(clippy::too_many_arguments)]
async fn mark_cleared_again<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    scid: &str,
    here: VaultId,
    cleared: &[(KeyId, Option<NoteToken>)],
    random: &dyn Random,
) -> Result<Option<u64>, ClientError> {
    // Entries the record no longer lists, or lists `true` already with no receipt owed: never
    // written here. An owed entry is written even over a `true` (its receipt is met only so).
    let skipped: RefCell<Vec<KeyId>> = RefCell::new(Vec::new());
    let mut written = None;
    for _ in 0..record::MAX_WRITES {
        let fenced = vault.custody_epoch(scid)?;
        let Some(kept) = vault.master_index(scid)? else {
            return Ok(
                sweep_emptied(executor, vault, did, scid, here, None, random)
                    .await?
                    .or(written),
            );
        };
        if vault_emptying(vault, scid, fenced)? {
            return Ok(written);
        }
        let mut planned = Vec::new();
        for (key_id, owed) in cleared {
            if skipped.borrow().contains(key_id) {
                continue;
            }
            // Owed at the index the vault keeps now, before the write: one that fails, or never
            // runs, leaves the device's own refresh the mark.
            if let Some(owed) = owed {
                owe_restore(vault, scid, key_id, kept, fenced, *owed)?;
            }
            let note = vault.custody_note(scid, key_id)?;
            if note.as_ref().map(CustodyNote::standing) != Some(Standing::Released) {
                planned.push((key_id.clone(), *owed, note));
            }
        }
        if planned.is_empty() {
            return Ok(written);
        }
        let changes: Vec<Change> = planned
            .iter()
            .map(|(key_id, ..)| Change::Holds {
                key_id: key_id.clone(),
                index: kept,
                vault: here,
            })
            .collect();
        let still = |record: Option<&PrivateRecord>, _: &KelChain| {
            // A moved epoch: `kept` and the vault's note may no longer hold (a whole removal of
            // this vault came between). Decided again.
            if vault.custody_epoch(scid)? != fenced || vault_emptying(vault, scid, fenced)? {
                return Err(ClientError::CustodyNoteMoved);
            }
            // Every entry not to write goes in one pass: each retry is one of the few.
            let mut settled = false;
            for (key_id, owed, note) in &planned {
                if vault.custody_note(scid, key_id)? != *note {
                    return Err(ClientError::CustodyNoteMoved);
                }
                // A `true` is any record writer's word, so what is owed is met only by the
                // mark written here. An entry gone takes no mark, and its receipt stays.
                let listed = record.and_then(|r| r.devices.get(key_id));
                if listed
                    .is_none_or(|entry| owed.is_none() && entry.holds_master == HoldsMaster::Yes)
                {
                    skipped.borrow_mut().push(key_id.clone());
                    settled = true;
                }
            }
            match settled {
                true => Err(ClientError::CustodyNoteMoved),
                false => Ok(()),
            }
        };
        match record::write_if(executor, vault, did, &changes, &still, random).await {
            // A note, the vault's note or an entry changed: decide again.
            Err(ClientError::CustodyNoteMoved) => continue,
            Err(e) => return Err(e),
            Ok(version) if vault.custody_epoch(scid)? == fenced => {
                for (key_id, owed, _) in &planned {
                    if let Some(owed) = owed {
                        pop_own(vault, scid, key_id, *owed)?;
                    }
                }
                return Ok(Some(version));
            }
            // Custody moved under the write: follow what it moved to.
            Ok(version) => written = Some(version),
        }
    }
    Err(ClientError::RecordBusy)
}

/// Whether the device `key_id` itself signed that it keeps, in vault `here`, master `kept` or
/// an earlier one ([`signed_copy`]). An earlier one counts: a vault keeps one key and never
/// goes back, so what the device kept there is now `kept`.
fn keeps_here(
    chain: &KelChain,
    key_id: &str,
    entry: &DeviceEntry,
    here: &VaultId,
    kept: u32,
) -> bool {
    signed_copy(chain, key_id, entry).is_some_and(|(index, vault)| vault == *here && index <= kept)
}

/// Whether `record` lists a copy of the current master key of `chain` on a vault other than
/// `own_vault`, the vault of the device `own` that asks: an entry of a device other than `own`,
/// `holdsMaster: true` with `masterIndex` the index of the log's current
/// master (an entry without an index, or with an older one, proves no current copy), the same
/// said by the device's own holder fact ([`signed_copy`], which also needs its key valid at
/// the head), with a
/// vault id that the fact names too and that is not `own_vault` (an entry without one proves no
/// copy; any record writer can change the entry's field alone), and let keep it by
/// the log `events` ([`may_keep_master`]). Copies are vaults, not entries: two entries on one
/// vault are one copy, and an entry on `own_vault` is the copy the caller would forget.
pub(crate) fn another_copy(
    record: &PrivateRecord,
    events: &[Event],
    chain: &KelChain,
    own: &str,
    own_vault: &VaultId,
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
            // Exactly `current`: an earlier one proves no current copy. The entry's vault
            // counts only where the device itself signed the same id.
            && signed_copy(chain, id, entry).is_some_and(|(index, vault)| {
                index == current && vault != *own_vault && entry.vault == Some(vault)
            })
            && may_keep_master(events, id)
    })
}
