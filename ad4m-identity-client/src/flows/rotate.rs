//! `rotate`: rotate the master key. A `rotate` reveals master *n*+1 and is signed by it alone,
//! so it needs the 12 words, not master *n*: a stolen device that holds master *n* cannot
//! rotate, and the words rotate even when no device holds a master key any more.
//!
//! 1. The words derive master *n*+1 at `m/7133'/0'/(n+1)'`, its salt, and the commitment to
//!    master *n*+2 the new `next` holds. *n* is the current master's index, and the words must
//!    derive the current master ([`ClientError::NotTheseWords`] otherwise).
//!    Before a build is signed, the store's key index is asked for master *n*+1: when it lists
//!    that key for the identity, the log read ends before a rotation already made, and nothing
//!    is signed ([`ClientError::LogBehind`]). A store that withholds it from the index too is
//!    not caught here. A log under the head this vault used the master key at is refused
//!    unsigned too ([`ClientError::ServedLog`]), as is every later read the new master signs on.
//! 2. **Custody before publish**: the vault stages master *n*+1 ([`Vault::stage_master`]); a
//!    vault that refuses leaves nothing public. The vault keeps the `rotate`, then it is
//!    published through the executor (`request::publish_rotates`): no later use of the master
//!    key accepts a log without it. **A `409`** (another event landed on the head first) reads
//!    the log again and builds the rotation again on the new head, at most [`MAX_TRIES`] builds
//!    in all, then stops with [`ClientError::LogBusy`]. Each rebuild takes *n* from the new head (after
//!    a rotation by another app with the same words, the words derive the next master on), and
//!    unlinks only the listed keys still valid there. A rotation that landed while its answer
//!    was lost is found in the log by its hash and not published again. A kept `rotate` that did
//!    not land is never published again by a rotation, whose own build replaces it. **That build
//!    goes past the master the kept one names**: it rotates twice in one append, to *n*+2, since
//!    the store may have recorded the kept one as a fork by master *n*+1 and would freeze the
//!    identity once that key is current ([`ad4m_identity_core::rotate_past`]). This holds for a
//!    `409`, for a lost answer and for a later call; "*n*+1" in the steps below is then *n*+2.
//!    A vault that did not keep it, on another device with the same words, cannot know. Other uses of
//!    the master key publish it again where the log ends under its seq and the vault still holds
//!    the key it names. While its seq stays free they are refused, until the log holds it or a
//!    rotation to its master, or a rotation replaces it. When another event holds its seq, which
//!    may be a fork of the log it is in, only a plain `revoke` or `unlink` goes past it, and
//!    leaves it kept (`request::master_log_for`).
//! 3. The vault promotes the staged master *n*+1 in place of master *n*
//!    ([`Vault::promote_master`]); a promote another app sharing the vault made first (its
//!    `refresh_master` saw the publish land) counts as kept, as does a newer key another app
//!    kept first — the kept key never goes back a generation, and [`Rotated::kept`] names
//!    the index the vault actually keeps. A publish refused for good
//!    discards the key this flow staged (by its [`StageToken`]: a key another app sharing the
//!    vault staged since is left); one whose answer was lost, or a flow cut off before the
//!    promote, leaves it staged, and [`super::master::refresh_master`] promotes it when the
//!    log's current master index is *n*+1, leaves it while the log is behind it, and discards
//!    it once the log is past it. A publish that another flow of the vault signed first
//!    ([`ClientError::SignedMeanwhile`]) leaves it staged too: that flow may rotate to the
//!    same master. A promote that fails is reported in [`Rotated::kept`]: the
//!    rotation stands.
//! 4. The record's master-signed write comes first: it re-attests the recovery key with
//!    master *n*+1 — until it lands, the stored attestation is stale and every device write
//!    would be refused rather than seal the record without it — and lists this device.
//!    Who gets the new master is then decided on a log and a record read after that write, so a
//!    device that ended, or removed its master key, meanwhile is sent nothing.
//! 5. Master *n*+1 goes (except to keys the caller excludes, as a revoke-with-rotation's targets) to every other device that kept the master key: each device the record
//!    lists as holding it (`true` or `"offered"`), valid at the head, that the log after the
//!    rotation lets keep it ([`ad4m_identity_core::link::may_keep_master`]; the record's device
//!    kind grants nothing, any linked device can write the record), sealed to its `enc` key in its joined inbox ([`super::master`], with the retry list). The store
//!    drops every message master *n* wrote when the rotation lands, so no device takes the
//!    rotated-out key after it. Each device sent the key is marked `holdsMaster: "offered"`.

use ad4m_identity_core::build::Signer;
use ad4m_identity_core::link::may_keep_master;
use ad4m_identity_core::record::{held_master, DeviceEntry, HoldsMaster, PrivateRecord};
use ad4m_identity_core::rotate_past::rotate_past;
use ad4m_identity_core::words::{self, Seed, Words};
use ad4m_identity_core::{event_hash, x25519_multikey_of, Event, KelChain, KeyId, Multikey, Op};
use ad4m_ldk::identity::SignedHead;

use crate::executor::{ExecutorRpc, ViaExecutor};
use crate::flows::master::{self, unanswered, Sealer};
use crate::flows::revoke::check_keys;
use crate::record::{self, Change, Reader, RecoveryWrite};
use crate::request::{
    chain_of, fold_checked, mark_rotated, master_log_for, master_log_of, publish_rotates, scid_of,
    Ending, Publishing,
};
use crate::secret::Secret;
use crate::vault::{CustodyNote, KeySigner, MasterSigner, StageToken, Stored, Vault, VaultError};
use crate::{ClientError, Clock, Random};

/// Rotations built and published before [`ClientError::LogBusy`]: the first, and a rebuild on
/// the new head after each `409`.
pub const MAX_TRIES: usize = 3;

/// A rotation done.
#[derive(Debug)]
pub struct Rotated {
    pub head: SignedHead,
    /// The new master's index: *n*+1 (its key id is `m<n+1>`), or *n*+2 past a spent one.
    pub index: u32,
    /// The device keys the rotation unlinked (dropped): those asked for that were still valid
    /// at the head it was built on. Unlinked, not revoked: the links they made before the
    /// rotation stay valid (an explicit `revoke` distrusts a key: [`super::revoke`]).
    pub unlinked: Vec<KeyId>,
    /// Rotations built: more than 1 when another event landed first.
    pub tries: usize,
    /// Master *n*+1 put into each kept holder's inbox, by device key id: the message id, or why
    /// the push failed (one that failed before the put, or that may pass later, stays on the
    /// vault's retry list).
    pub pushes: Vec<(KeyId, Result<String, ClientError>)>,
    /// The record write: the one before the pushes (none go when it fails), or the marking
    /// write after them when a push went out. The rotation stands either way. Where the vault
    /// refused this device's holder fact and keeps *n*+1 with none, the write lists this
    /// device as holding none.
    pub record: Result<u64, ClientError>,
    /// The index of the master key the vault keeps after this rotation ([`Vault::promote_master`]
    /// or the vault rule of [`Vault::store_master`]): this rotation's *n*+1, or a later one
    /// another app sharing the vault kept first ([`Stored::AlreadyNewer`]). An error leaves
    /// *n*+1 staged and this device listed as not holding the master key: the rotation
    /// stands, and `master::refresh_master` promotes the staged key later.
    pub kept: Result<u32, ClientError>,
}

/// Master `index` of `seed`, as a signer.
pub(crate) fn master_of(seed: &Seed, index: u32) -> Result<KeySigner, ClientError> {
    let key = words::master_key(seed, index)?;
    let bytes = zeroize::Zeroizing::new(key.to_bytes());
    Ok(KeySigner::new(&bytes, index))
}

/// The index of `chain`'s current master, which `seed` must derive.
pub(crate) fn current_index(chain: &KelChain, seed: &Seed) -> Result<u32, ClientError> {
    let state = chain.state();
    let current = state
        .current_master()
        .ok_or_else(|| ClientError::Protocol("the identity has ended".into()))?;
    let index = u32::try_from(state.masters.len() - 1)
        .map_err(|_| ClientError::Protocol("the log lists too many masters".into()))?;
    if master_of(seed, index)?.key() != current.sign {
        return Err(ClientError::NotTheseWords(
            "they do not derive the current master key".into(),
        ));
    }
    Ok(index)
}

/// The words' recovery key, as the record names it.
pub(crate) fn recovery_key_of(seed: &Seed) -> Multikey {
    x25519_multikey_of(&words::recovery_secret(seed))
}

/// The vault stages master `index` of `seed` for `scid` with `owner`, before the rotation to it
/// is published ([`Vault::stage_master`]): the kept key stays as it is until
/// [`Vault::promote_master`].
pub(crate) fn stage(
    vault: &dyn Vault,
    scid: &str,
    seed: &Seed,
    index: u32,
    owner: &StageToken,
) -> Result<(), ClientError> {
    let key = words::master_key(seed, index)?;
    vault.stage_master(scid, index, Secret::new(key.to_bytes()), owner)?;
    Ok(())
}

/// The vault promotes staged master `index` of `scid` ([`Vault::promote_master`]). Every app on
/// the computer shares the vault, so another one's `refresh_master` may have promoted it
/// already (a `NotFound` while the vault keeps master `index` or a later one), or kept a later
/// rotation's key before this one's promotion ran ([`Stored::AlreadyNewer`]). Answers the
/// index the vault keeps and, when this call installed `index`, the custody epoch it moved
/// to: only then is the key this device's acquisition. `Err` when the vault keeps no master at
/// `index` or later.
pub(crate) fn promote(
    vault: &dyn Vault,
    scid: &str,
    index: u32,
) -> Result<(u32, Option<u64>), VaultError> {
    match vault.promote_master(scid, index) {
        Ok(Stored::Stored { epoch }) => Ok((index, Some(epoch))),
        Ok(Stored::AlreadyNewer { kept }) => Ok((kept, None)),
        Err(VaultError::NotFound) => match vault.master_index(scid)? {
            Some(kept) if kept >= index => Ok((kept, None)),
            _ => Err(VaultError::NotFound),
        },
        Err(e) => Err(e),
    }
}

/// The log of `did` read fresh, with the head the executor accepted, folded here.
async fn log_of<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
) -> Result<(Option<SignedHead>, KelChain), ClientError> {
    let log = executor.log(did, 0, true).await?;
    let events = log
        .events
        .iter()
        .map(Event::from_json)
        .collect::<Result<Vec<_>, _>>()
        .map_err(|e| ClientError::Protocol(format!("the log holds an unparsable event: {e}")))?;
    Ok((log.head, fold_checked(executor, &events).await?))
}

/// The `rotates` of one append are in `chain`, each at its seq with its hash.
fn landed(chain: &KelChain, rotates: &[Event]) -> bool {
    rotates
        .iter()
        .all(|e| event_hash(e).is_ok_and(|hash| chain.hash_at(e.seq) == Some(&hash)))
}

/// Whether a `rotate` to `master`, which `chain` does not list, was signed before: `vault` keeps
/// it until the log lists its master or another rotation replaces it. It may have been sent, by
/// this call or an earlier one, so its key is spent ([`rotate_past`]).
fn is_spent(vault: &dyn Vault, scid: &str, master: &Multikey) -> Result<bool, VaultError> {
    let kept = vault.pending_publish(scid)?;
    Ok(kept.is_some_and(|e| matches!(&e.op, Op::Rotate { master: to, .. } if to == master)))
}

/// A rotation in the log.
pub(crate) struct Published {
    pub head: SignedHead,
    pub signer: KeySigner,
    pub unlinked: Vec<KeyId>,
    pub tries: usize,
}

/// A caller's own condition on the log a rotation is built on, asked of each build before its
/// master is staged: a rotation that already landed is not asked about.
pub(crate) type Admit<'a> = &'a dyn Fn(&KelChain) -> Result<(), ClientError>;

/// Builds the rotation of `did` to the master after its current one, unlinking those of
/// `unlink` valid at the head (a key already revoked or unlinked is left out), and publishes it
/// (`request::publish_rotates`: kept in `vault` first, then the head mark, though the words
/// sign it); a `409`, or an answer that never came, reads the log and builds it again, at most
/// [`MAX_TRIES`] times. `revokes` are the keys the caller revokes after it, as far as `how`: the
/// rotation may replace a kept `revoke` of them that cannot land and does not end them further
/// (`request::master_log_for`). A build on a log `admit` refuses publishes nothing.
///
/// **Custody before publish**: each build stages its master *n*+1 in `vault` (for `scid`)
/// before the publish, so a vault that refuses leaves nothing public. On `Ok` the staged key is
/// left for the caller to promote. On an error the staged key is discarded only when every
/// publish was answered (refused): after one whose answer never came the outcome is unknown and
/// the answer may still land, so it stays staged, and `master::refresh_master` promotes it once
/// the log's current master is its index (or discards it once the log is past it). It stays
/// staged also on [`ClientError::SignedMeanwhile`]: the flow that signed first may rotate to the
/// same master with the same words, and needs it.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn publish_rotation<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    scid: &str,
    did: &str,
    seed: &Seed,
    unlink: &[KeyId],
    revokes: &[KeyId],
    how: Ending,
    admit: Admit<'_>,
    random: &dyn Random,
) -> Result<Published, ClientError> {
    let mut attempt = Attempt {
        owner: StageToken::new(random),
        staged: None,
        keep: false,
    };
    let published = publish_staged(
        executor,
        vault,
        scid,
        did,
        seed,
        unlink,
        revokes,
        how,
        admit,
        &mut attempt,
    )
    .await;
    if published.is_err() && !attempt.keep {
        if let Some(index) = attempt.staged {
            // Best effort, and only the key this flow staged: another app sharing the vault
            // may have staged its own since. A key left staged is discarded by a refresh once
            // the log is past its index.
            let _ = vault.discard_staged(scid, index, Some(&attempt.owner));
        }
    }
    published
}

/// What [`publish_staged`] left behind: the index it staged last, whether the staged key must
/// stay (a publish went unanswered and may still land, or another flow signed first), and the
/// token it stages with.
struct Attempt {
    owner: StageToken,
    staged: Option<u32>,
    keep: bool,
}

/// [`publish_rotation`]'s builds, staging each one's master before its publish.
#[allow(clippy::too_many_arguments)]
async fn publish_staged<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    scid: &str,
    did: &str,
    seed: &Seed,
    unlink: &[KeyId],
    revokes: &[KeyId],
    how: Ending,
    admit: Admit<'_>,
    attempt: &mut Attempt,
) -> Result<Published, ClientError> {
    let mut sent: Vec<(Vec<Event>, Vec<KeyId>, u32)> = Vec::new();
    let mut tries = 0;
    loop {
        let (head, chain) = log_of(executor, did).await?;
        if let Some((rotates, unlinked, index)) =
            sent.iter().find(|(rotates, ..)| landed(&chain, rotates))
        {
            // It landed and its answer was lost: the head read now is past it.
            let head = head.ok_or_else(|| {
                ClientError::Protocol("the executor accepted no head for the log".into())
            })?;
            mark_rotated(vault, &chain, rotates);
            if let Some(later) = attempt.staged.filter(|staged| staged != index) {
                // Best effort, as in `publish_rotation`: a later build staged a key no log names.
                let _ = vault.discard_staged(scid, later, Some(&attempt.owner));
            }
            // The master this rotation made, also when a later one has rotated past it: what
            // follows reports that.
            return Ok(Published {
                head,
                signer: master_of(seed, *index)?,
                unlinked: unlinked.clone(),
                tries,
            });
        }
        if tries == MAX_TRIES {
            return Err(ClientError::LogBusy);
        }
        tries += 1;
        let next_index = current_index(&chain, seed)? + 1;
        let next_key = master_of(seed, next_index)?.key();
        // A served prefix of the log would have this rotation signed at a position a rotation
        // already took: a second event by the same master there is a fork. The words need no
        // memory of the log, so the key index is asked: it lists every master a rotation named,
        // one index after the other, so master *n*+1 shows a log any number of rotations short.
        let listed = executor.key_owner(&next_key).await?;
        if listed.is_some_and(|owner| owner.did == did) {
            return Err(ClientError::LogBehind { index: next_index });
        }
        // A log short of an event that is no rotation, which the key index does not show.
        let next = Publishing::Rotation { revokes, how };
        let checked = master_log_for(executor, vault, did, next).await?;
        let chain = checked.chain;
        if current_index(&chain, seed)? + 1 != next_index {
            // Another rotation reached the log between the two reads.
            continue;
        }
        admit(&chain)?;
        let state = chain.state();
        let at = chain.head().seq;
        let unlinked: Vec<KeyId> = unlink
            .iter()
            .filter(|id| state.keys.contains_key(*id) && state.key_valid_at(id, at))
            .cloned()
            .collect();
        let spent = is_spent(vault, scid, &next_key)?;
        let rotates = rotate_past(&chain, seed, next_index, &unlinked, spent)?;
        let index = next_index + u32::from(spent);
        let signer = master_of(seed, index)?;
        // The new master is in the vault before anything names it publicly.
        stage(vault, scid, seed, index, &attempt.owner)?;
        attempt.staged = Some(index);
        let replaces = checked.replaces.as_ref();
        match publish_rotates(executor, vault, &chain, &rotates, replaces).await {
            Ok(head) => {
                return Ok(Published {
                    head,
                    signer,
                    unlinked,
                    tries,
                })
            }
            Err(ClientError::Rpc(e)) if e.code == 409 => {
                sent.push((rotates, unlinked, index));
            }
            Err(e @ ClientError::SignedMeanwhile { .. }) => {
                attempt.keep = true;
                return Err(e);
            }
            Err(e) if unanswered(&e) => {
                attempt.keep = true;
                sent.push((rotates, unlinked, index));
            }
            Err(e) => return Err(e),
        }
    }
}

/// The devices of `record` besides `own` that kept the master key: listed as holding it (`true`
/// or `"offered"`), saying so themselves in a holder fact their device key signed
/// ([`held_master`], which also needs the key valid at `chain`'s head), and let keep it by the
/// log `events` (`chain`'s events, [`may_keep_master`]). Any linked device can write the record,
/// so neither the record's device kind nor its `holdsMaster` grants anything on its own. A
/// fact that names a rotated-out master counts: that device was away at a rotation.
pub(crate) fn kept_holders(
    record: &PrivateRecord,
    events: &[Event],
    chain: &KelChain,
    own: Option<&str>,
    exclude: &[KeyId],
) -> Vec<KeyId> {
    record
        .devices
        .iter()
        .filter(|(id, entry)| {
            Some(id.as_str()) != own
                && !exclude.contains(*id)
                && matches!(entry.holds_master, HoldsMaster::Yes | HoldsMaster::Offered)
                && held_master(chain, id, entry).is_some()
                && may_keep_master(events, id)
        })
        .map(|(id, _)| id.clone())
        .collect()
}

/// This device after a rotation: the key id it has in the log, its whole entry when the
/// record should list it anew (a restore), else only its `holdsMaster` changes, and, when the
/// flow installed the new master in the vault, the custody epoch that install moved to.
pub(crate) struct ThisDevice {
    pub key_id: KeyId,
    pub entry: Option<DeviceEntry>,
    pub installed: Option<u64>,
}

/// Steps 4 and 5: the record's re-attestation first — `reader` (the new master, signing)
/// writes the record, attesting the recovery key again and marking `this`, before any key is
/// pushed: until that write lands the stored pair is stale, and every device write — a take's
/// among them — is refused [`ClientError::RecoveryNeedsReattest`] rather than seal the record
/// without it. Where the flow installed the new master (`this.installed`), `signer` proves
/// this device's holder fact before that write ([`master::prove_custody`]). The write marks
/// `this` as the vault's custody through the custody gate ([`master::mark_this`]): the index
/// the vault keeps, fenced by the custody epoch and this device's custody note, so a removal
/// that released the copy since leaves it `holdsMaster: false`; where the vault refused the
/// proof and keeps the key with none, it lists `this` as holding none. `owed` is the caller's
/// intent ([`CustodyNote::MarkOwed`], written before its store or promote): cleared once the
/// mark lands under it. Then master `signer` (now current) to every kept holder of the log and
/// record read after that write, then the pushes' marks. Answers the pushes and the last record
/// write; a read that fails sends nothing and is that answer.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn hand_over<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    signer: &KeySigner,
    reader: &Reader<'_>,
    this: ThisDevice,
    owed: Option<CustodyNote>,
    recovery_key: &Multikey,
    exclude: &[KeyId],
    clock: &dyn Clock,
    random: &dyn Random,
) -> (
    Vec<(KeyId, Result<String, ClientError>)>,
    Result<u64, ClientError>,
) {
    let scid = match scid_of(did) {
        Ok(scid) => scid,
        Err(e) => return (Vec::new(), Err(e)),
    };
    let index = signer.index();
    let ThisDevice {
        key_id: own,
        entry,
        installed,
    } = this;
    let mut unproven = None;
    let mut uncleared = None;
    if let Some(epoch) = installed {
        // While the master is in hand. Custody that moved on since keeps nothing, and the
        // mark below follows the vault.
        match master::prove_custody(executor, vault, &scid, &own, signer, epoch).await {
            Ok(true) => {}
            Ok(false) => unproven = Some(index),
            Err(e) => return (Vec::new(), Err(e)),
        }
    }
    // The master-signed write comes before the pushes: it re-attests the recovery key with
    // the new master — while the stored pair is stale, a device that took the key could not
    // write the record at all — and it lists `this` device.
    let written = match master::mark_this(
        executor,
        vault,
        did,
        &scid,
        &own,
        reader,
        entry.as_ref(),
        RecoveryWrite::Replace(recovery_key),
        unproven,
        random,
    )
    .await
    {
        // Met when written under the caller's own intent; a note written since is its
        // writer's. The mark landed but its note could not be cleared: the pushes go on, and
        // the answer names the failure.
        Ok(marked) => {
            if let Some(owed) = &owed {
                uncleared = master::clear_own(vault, &scid, &own, owed.token(), &marked).err();
            }
            Ok(marked.version)
        }
        Err(e) => Err(e),
    };
    if written.is_err() {
        return (Vec::new(), written);
    }
    // Who is sent the key is decided on a log and a record read after the write: a holder
    // ended or gone while it ran gets nothing and no mark.
    let (events, mut chain) = match master_log_of(executor, vault, did).await {
        Ok(log) => log,
        Err(e) => return (Vec::new(), Err(e)),
    };
    let holders = match record::read_as(executor, vault, did, &mut chain, reader, random).await {
        Ok(opened) => opened
            .map(|o| kept_holders(&o.record, &events, &chain, Some(&own), exclude))
            .unwrap_or_default(),
        Err(e) => return (Vec::new(), Err(e)),
    };
    let mut pushes = Vec::new();
    let mut marks = Vec::new();
    for key_id in holders {
        let sent = master::push(
            executor,
            vault,
            &events,
            &chain,
            did,
            Sealer::Words(signer),
            &key_id,
            clock,
            random,
        )
        .await;
        // Offered, unless the device took it and wrote so before the marking write lands:
        // that write builds on the newest version, and `Change::Offered` keeps a take of
        // `index` (or a later master) as it is. Any other failure: not held, which keeps
        // such a take too (another holder's push may have reached the device).
        marks.push(match &sent {
            // An unanswered push is on the retry list and may already be in the inbox. Of the
            // others, one that failed before the put stays on the list too (unless the vault
            // could not keep it): `retry_pushes` marks it offered once the store takes it.
            Ok(_) => Change::Offered {
                key_id: key_id.clone(),
                index,
            },
            Err(e) if unanswered(e) => Change::Offered {
                key_id: key_id.clone(),
                index,
            },
            Err(_) => Change::NotSent {
                key_id: key_id.clone(),
                index,
            },
        });
        pushes.push((key_id, sent));
    }
    let record = if marks.is_empty() {
        written
    } else {
        record::write_as(
            executor,
            vault,
            did,
            reader,
            &marks,
            Some(recovery_key),
            random,
        )
        .await
    };
    (pushes, uncleared.map_or(record, Err))
}

/// Rotates the master key of `did`, the executor's identity, with the 12 `words`, dropping the
/// device keys `unlink` in the same event: they are unlinked (sign nothing more; what they
/// linked before stays valid), not revoked. To distrust a lost or stolen key, revoke it
/// ([`super::revoke::revoke_and_rotate`]). This device keeps master *n*+1, and every other app
/// that kept the master key is sent it. Refused before anything is published when the words do
/// not derive the current master, when a key of `unlink` is not in the log, or when `unlink`
/// names this device's own key. A key already revoked or unlinked is left out of the event.
#[allow(clippy::too_many_arguments)]
pub async fn rotate<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    words: &Words,
    unlink: &[KeyId],
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Rotated, ClientError> {
    let how = Ending::Unlink;
    rotate_excluding(executor, vault, did, words, unlink, &[], how, clock, random).await
}

/// The vault keeps master `index` of `seed` for `scid` once the log made it current: promoted
/// from the stage, or, with nothing staged at `index` (another app's refresh promoted it
/// first, its rotation re-staged the slot, or an earlier call of this flow promoted it),
/// stored from the words, which make the same key, under the vault's never-go-back rule
/// ([`Vault::store_master`]; a later key another app kept meanwhile wins). The same key is
/// stored again so this call has a custody epoch to prove it under. Where the vault keeps no
/// master at `index` or later, it is stored only while the custody epoch is still `before`,
/// read before the publish: custody that moved and left none may be a removal, which a store
/// would undo ([`VaultError::NotFound`]). Answers the index the vault keeps (this one, or a
/// later one) and, when this call installed `index`, the custody epoch it moved to.
pub(crate) fn keep(
    vault: &dyn Vault,
    scid: &str,
    seed: &Seed,
    index: u32,
    before: Option<u64>,
) -> Result<(u32, Option<u64>), ClientError> {
    let stored = match vault.promote_master(scid, index) {
        Err(VaultError::NotFound) => {
            let keeps = vault.master_index(scid)?.is_some_and(|kept| kept >= index);
            if !keeps && before != Some(vault.custody_epoch(scid)?) {
                return Err(VaultError::NotFound.into());
            }
            let key = words::master_key(seed, index)?;
            vault.store_master(scid, index, Secret::new(key.to_bytes()))?
        }
        other => other?,
    };
    Ok(match stored {
        Stored::Stored { epoch } => (index, Some(epoch)),
        Stored::AlreadyNewer { kept } => (kept, None),
    })
}

/// [`rotate`] that never sends master *n*+1 to the devices `exclude` (key ids), whatever the
/// record says of them: the devices a `revoke` follows ([`super::revoke::revoke_and_rotate`],
/// restore's lock-out), which must not receive the key that replaces the one they may hold.
/// `exclude` is a list of keys of the log, not checked here. `how` is how far that `revoke` ends
/// them.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn rotate_excluding<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    words: &Words,
    unlink: &[KeyId],
    exclude: &[KeyId],
    how: Ending,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Rotated, ClientError> {
    let scid = scid_of(did)?;
    let seed = words::seed(words);
    let status = executor.status().await?;
    if status.did.as_deref() != Some(did) {
        return Err(ClientError::Protocol(format!(
            "the executor's device key is no device of {did}"
        )));
    }
    let own = status
        .key_id
        .ok_or_else(|| ClientError::Protocol("the executor's device key is in no log".into()))?;
    let chain = chain_of(executor, did).await?;
    check_keys(&chain, did, unlink)?;
    if unlink.contains(&own) {
        return Err(ClientError::Protocol(
            "a device does not drop its own key in a rotation it keeps".into(),
        ));
    }
    current_index(&chain, &seed)?;
    // The custody the promote below may fill: a removal during the publish moves it on.
    let before = vault.custody_epoch(&scid).ok();
    let published = publish_rotation(
        executor,
        vault,
        &scid,
        did,
        &seed,
        unlink,
        exclude,
        how,
        &|_| Ok(()),
        random,
    )
    .await?;
    let index = published.signer.index();
    // The rotation is public from here: what fails after it is reported, not returned.
    // The vault keeps the new master ([`keep`]); `kept` names the index it keeps. The
    // intent before the promote or store, with the epoch read before it: a crash right
    // after them leaves the note that says this device owes its mark, and a release of this
    // device's copy written after it wins over it ([`master::note_owed`]). A vault whose
    // epoch does not read, or that refuses the note, acquires nothing; the new master is
    // handed over all the same.
    let owed = vault
        .custody_epoch(&scid)
        .map_err(ClientError::from)
        .and_then(|epoch| {
            let note = CustodyNote::owed(index, epoch, random);
            master::note_owed(vault, &scid, &own, &note).map(|_| note)
        });
    // Settled right after: a receipt only for this rotation's own promote or store. A promote
    // that another app made first, or a newer key kept, takes the intent out, so nothing here
    // says this device holds a key it did not install. So does a failed acquisition, where the
    // vault does not keep the index ([`master::abandon`]).
    let (kept, installed, owed) = match owed {
        Ok(owed) => match keep(vault, &scid, &seed, index, before) {
            Ok((kept, installed)) => (
                master::settle(vault, &scid, &own, &owed, installed.is_some()).map(|()| kept),
                installed,
                Some(owed),
            ),
            Err(e) => (
                master::abandon(vault, &scid, &own, &owed).and(Err(e)),
                None,
                Some(owed),
            ),
        },
        Err(e) => (Err(e), None, None),
    };
    // The record's rewrite is the new master's: it re-attests the recovery key, which a
    // device-signed write cannot install, and marks this device through the custody gate.
    let secret = words::recovery_secret(&seed);
    let reader = Reader::Recovery {
        secret: &secret,
        master: &published.signer,
        clock,
    };
    let (pushes, record) = hand_over(
        executor,
        vault,
        did,
        &published.signer,
        &reader,
        ThisDevice {
            key_id: own,
            entry: None,
            installed,
        },
        owed,
        &recovery_key_of(&seed),
        exclude,
        clock,
        random,
    )
    .await;
    Ok(Rotated {
        head: published.head,
        index,
        unlinked: published.unlinked,
        tries: published.tries,
        pushes,
        record,
        kept,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::fold;
    use ad4m_identity_core::build::{add_claimed, cosign, incept_human};
    use ad4m_identity_core::link::{claim_view, make_claim, Offer, OfferKind};
    use ad4m_identity_core::record::{DeviceKind, HolderFact, VaultId};
    use ad4m_identity_core::{DeviceKey, KeyLife};
    use ed25519_dalek::SigningKey;

    fn key(seed: u8) -> SigningKey {
        SigningKey::from_bytes(&[seed; 32])
    }

    /// The log of an identity with `d1`, and `d2` added from an offer of `kind` by a claim that
    /// said `canKeepMaster`, as a store without the claim check would take it.
    fn log_with(kind: OfferKind) -> (Vec<Event>, KelChain) {
        let enc = |seed| ad4m_identity_core::encode_x25519_multikey(&[seed; 32]);
        let d1 = DeviceKey {
            id: "d1".into(),
            sign: Signer::key(&key(1)),
            enc: enc(1),
            life: KeyLife::Standing,
        };
        let next = ad4m_identity_core::commitment(&Signer::key(&key(8)), "salt");
        let mut incept = incept_human(&key(9), next, vec![d1]).unwrap();
        cosign(&mut incept, "d1", &key(1)).unwrap();
        let chain = fold(std::slice::from_ref(&incept)).unwrap();
        let offer = Offer {
            scid: chain.id().clone(),
            offer_id: bs58::encode([3u8; 16]).into_string(),
            kind,
            commit: ad4m_identity_core::link::offer_commit(&[4; 32]),
            expires: 0,
            device_key: None,
        };
        let claim = make_claim(
            &offer.scid,
            &offer.offer_id,
            [4; 32],
            &key(2),
            enc(2),
            true,
            None,
        )
        .unwrap();
        let add = add_claimed(&chain, &key(9), &offer, &claim_view(&claim, 0)).unwrap();
        let events = vec![incept, add];
        let chain = fold(&events).unwrap();
        (events, chain)
    }

    /// The record says `d2` keeps master #0, and `d2` signed that itself with the master's proof:
    /// everything a holder shows. A rotation hands the new master to a standing key and never to
    /// a sign-in key.
    #[test]
    fn a_rotation_sends_nothing_to_a_sign_in_key() {
        for (kind, sent) in [(OfferKind::Device, true), (OfferKind::SignIn, false)] {
            let (events, chain) = log_with(kind);
            let mut fact = HolderFact::unsigned(chain.id(), "d2", Some((0, VaultId([5; 16]))), 1);
            let bytes = fact.signing_bytes().unwrap();
            fact.sig = ad4m_hash_chain::encode_proof_value(&Signer::sign(&key(2), &bytes));
            fact.prove(&key(9)).unwrap();
            let entry = DeviceEntry {
                name: "d2".into(),
                kind: DeviceKind::DesktopApp,
                place: None,
                address: None,
                runs_executor: true,
                holds_master: HoldsMaster::Yes,
                master_index: Some(0),
                vault: Some(VaultId([5; 16])),
                operator: None,
                holder_fact: Some(fact),
            };
            let record = PrivateRecord {
                devices: [("d2".to_string(), entry)].into(),
                ..Default::default()
            };
            let holders = kept_holders(&record, &events, &chain, Some("d1"), &[]);
            assert_eq!(!holders.is_empty(), sent, "{kind:?}");
            // The push itself refuses the key too, whoever asks for it.
            let pushed = master::check_keeper(&events, &chain, "d2");
            assert_eq!(pushed.is_ok(), sent, "{kind:?}");
        }
    }
}
