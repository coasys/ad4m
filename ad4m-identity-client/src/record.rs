//! The private details record (spec section 17), opened, merged and written in this one place.
//!
//! The record is sealed to the `enc` key of every device key of the log, so this app reads it
//! as its executor's device: the executor reads the sealed record with its device key
//! (`identity.record`, which answers it with the store's receipt), its own entry's record key is
//! unwrapped with the enc key the log lists for that device key
//! ([`crate::KeyCalls::unwrap_record_key`], which [`crate::WithEncKey`] answers in the app),
//! and the record is decrypted here. A write
//! ([`write`]) reads the newest version, applies its [`Change`]s ([`merge`]), seals the result
//! as the next version to every reader of the log at its head, and writes it
//! (`identity.recordPut`), where the executor's device key signs the envelope. The answer
//! must prove the write ([`proven`]): it names the version written, and with its `sig` on the
//! envelope the store's receipt holds as a read checks it ([`verify_receipt`]), against the
//! log read again when the receipt's seq is past the one sealed to. Any other answer is
//! [`ClientError::WriteReceipt`] (the store may hold the write). When another
//! writer got there first (the store answers a stale version) or the log's readers changed
//! under the write, it reads and merges again. A write whose log does not hold what the vault
//! says the master key was used at or signed is refused before anything is sealed
//! ([`ClientError::ServedLog`], [`ClientError::ForkedLog`]; `request::check_used`).
//!
//! **No record to build on.** Before the first write, and over a distrusted writer's version
//! (below), [`write`] starts from an empty record that lists this device, with a generic entry
//! ([`generic_entry`]), and then applies its changes. A master-signed write does the same. A device
//! key that has no id in the log gets no entry. A write that carries the recovery key of a custody
//! receipt adds the same entry to a record that does not list this device
//! ([`crate::flows::master`]).
//!
//! **A distrusted writer.** The newest version no longer opens when a revoke of its writer
//! names a `since` at or before the store's receipt time (K17,
//! [`RecordError::Distrusted`]; any other refusal stays an error). [`read`] refuses it. [`write`]
//! still writes over it, or no later write would pass: the store keeps only the newest version
//! and this client keeps no content, so the next version starts as the first one does, with the
//! recovery key that counts. Nothing of the refused version is used. A restore's and a
//! rotation's writes do the same. When the refused version's recovery pair is also stale after a
//! rotation, its key is not attested either: only a master-signed write that brings the words'
//! recovery key passes, and every other one is refused [`ClientError::RecoveryNeedsReattest`].
//!
//! A read checks the store's receipt before it trusts any field ([`decrypt_record`]): the
//! store key the client trusts for signed heads signed over this identity, version and
//! envelope, so the envelope's writer is checked at the seq the store accepted it — a record
//! whose writer was revoked after writing still opens, unless the revoke's `since` is at or
//! before the receipt's time (K17) — and the recovery key's attestation against the log. The
//! recovery key that counts is [`recovery_of`]. A device write copies that recovery key and its
//! attestation unchanged: only a master-signed write installs, replaces or drops it. When the
//! stored pair's attestation is stale — by a rotated-out master — a device write is
//! refused [`ClientError::RecoveryNeedsReattest`] rather than seal the record without the
//! recovery key (the words could not open it any more; the store refuses such a write too); a
//! device holding the new master re-attests it with a master-signed write
//! ([`Reader::Master`]), as a rotation's rewrite does ([`Reader::Recovery`]).
//!
//! **The marks.** A store can serve back an older version with a receipt that still verifies,
//! and it picks the seq it signs; a writer can put a device's older holder fact back. So the
//! vault keeps each identity's [`Seen`] ([`Vault::record_seen`]): the highest version, receipt
//! seq, attestation `n` and holder fact `n` per device accepted. Every read refuses a record
//! older than them ([`Seen::check`], [`Seen::check_facts`]): a lower version is
//! [`ClientError::ServedRecordVersion`]; a [`RecordError::Backdated`],
//! [`RecordError::StaleAttestation`] or [`RecordError::StaleHolderFact`] record is
//! [`ClientError::Record`], like any record that does not hold, and a [`write`] does not go over
//! it, also when its writer is distrusted (a distrusted writer's facts are not read, so only the
//! envelope's marks count there). A write also refuses to seal a merged record that carries a
//! holder fact older than the mark ([`Seen::check_facts`]), so a stored record that omitted
//! the fact cannot put it back. The marks rise to a record's version, receipt seq,
//! attestation `n` ([`Seen::of`]) and holder facts ([`Seen::of_facts`]) when it opens, and to a
//! write's once its answer proves it.
//!
//! A restore reads the record before its device is in the log, and writes it before the record
//! has an entry for its device: as [`Reader::Recovery`], the words' recovery key opens the
//! record's `"recovery"` entry, and the current master key signs the envelope and the store
//! requests (the store lets the current master key read and write the record). A master-signed write is also what a rotation's record rewrite is, since it
//! re-attests the recovery key with the new master.

use ad4m_identity_core::guardian_shares::HeldShare;
use ad4m_identity_core::record::{
    attest_guardians_key, attest_recovery_key, decrypt_record, guardians_key_of, held_master,
    next_fact_n, open_record, own_fact, recovery_of, seal_record, seal_unsigned, verify_receipt,
    DeviceEntry, DeviceKind, HolderFact, HoldsMaster, PendingRevocation, PrivateRecord,
    RecordError, RecordReceipt, Recovery, SealedRecord, Seen, Specials, VaultId, GUARDIANS_ENTRY,
    RECOVERY_ENTRY,
};
use ad4m_identity_core::vrc::Vrc;
use ad4m_identity_core::{GuardianPolicy, KelChain, KeyId, Multikey, X25519Secret};
use ad4m_ldk::identity::SignedRequest;

use crate::executor::{ExecutorRpc, RecordStored, RpcError, ViaExecutor};
use crate::flows::master::Sealer;
use crate::request::{
    body_bytes, chain_of, check_used, check_used_for_seal, master_at_head, master_log_of,
    master_request, store_of, MasterPosition,
};
use crate::vault::{MasterSigner, Unlocked, Vault};
use crate::{ClientError, Clock, Random, RandomRng};

/// Who opens and writes the record.
pub enum Reader<'a> {
    /// The executor's device: its own entry, unwrapped in its wallet; its device key signs the
    /// envelope and the store requests.
    Executor,
    /// The device as the current master key's holder: reads as [`Reader::Executor`] (the device
    /// key signs the read), but `master` signs the envelope and the write request, each only
    /// while the unlock lasts. Only a master-signed write installs, replaces or drops the
    /// recovery key, so this write re-attests the stored record's recovery key when its
    /// attestation is stale — by a master a rotation rotated out — which is what a device write is
    /// refused for ([`ClientError::RecoveryNeedsReattest`]) until a holder signs again.
    Master {
        master: &'a Unlocked,
        clock: &'a dyn Clock,
    },
    /// A restore or a rotation's re-attestation: the words' recovery key opens the `"recovery"`
    /// entry (the executor's entry when the record has none), and `master` (the current master
    /// key) signs the envelope and the store requests. Only a master-signed write installs,
    /// replaces or drops the recovery key.
    Recovery {
        secret: &'a X25519Secret,
        master: &'a dyn MasterSigner,
        clock: &'a dyn Clock,
    },
    /// A guardian recovery's record step: the guardians key's secret, which the guardians'
    /// shares rebuilt, opens the `"guardians"` entry, and `master` (the new current master key)
    /// signs the envelope and the store requests. The record has no device fallback: a record
    /// with no such entry is [`RecordError::NoEntry`]. A write of this reader drops or replaces
    /// the guardians key only as [`GuardiansWrite`] says.
    Guardians {
        secret: &'a X25519Secret,
        master: &'a dyn MasterSigner,
        clock: &'a dyn Clock,
    },
}

impl<'a> Reader<'a> {
    /// The master key a master-signed reader signs with, and the clock it signs by; `None`
    /// for the executor's device.
    fn sealer(&self) -> Option<(Sealer<'a>, &'a dyn Clock)> {
        match *self {
            Reader::Executor => None,
            Reader::Master { master, clock } => Some((Sealer::Unlocked(master), clock)),
            Reader::Recovery { master, clock, .. } | Reader::Guardians { master, clock, .. } => {
                Some((Sealer::Words(master), clock))
            }
        }
    }
}

/// The member of the record's `safeguards` that holds the guardian policy.
pub const GUARDIANS_MEMBER: &str = "guardians";

/// The guardian policy `record` holds, if any.
pub fn guardians_of(record: &PrivateRecord) -> Option<GuardianPolicy> {
    record
        .safeguards
        .get(GUARDIANS_MEMBER)
        .and_then(|value| serde_json::from_value(value.clone()).ok())
}

/// Writes tried before [`ClientError::RecordBusy`].
pub(crate) const MAX_WRITES: usize = 4;

/// One change to the record. A write applies its changes to the newest version, so two
/// writers' changes to different entries both stay.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Change {
    /// A device the holder linked: its whole entry, replacing an older one. Only the device
    /// signs its holder fact, so the older entry's stays when the new one brings none, or one
    /// with a lower `n`.
    Device { key_id: KeyId, entry: DeviceEntry },
    /// A device listed with no word on its holding: a listed entry takes the new name, kind and
    /// other descriptive fields and keeps its `holdsMaster`, `masterIndex`, `vault` and holder
    /// fact; one not listed yet starts `holdsMaster: false`.
    Describe { key_id: KeyId, entry: DeviceEntry },
    /// A new name for a listed device.
    Rename { key_id: KeyId, name: String },
    /// Whether a listed device holds the master key. Clears the entry's `masterIndex` and
    /// `vault`: a device that keeps a master key says which, and where, with [`Change::Holds`].
    HoldsMaster { key_id: KeyId, holds: HoldsMaster },
    /// A listed device's vault `vault` keeps master `index`: `holdsMaster: true`,
    /// `masterIndex: index`, `vault`. Only the device itself (or the flow that put the key in
    /// its vault) writes it. Monotonic: an entry that already says `true` with a higher index on
    /// the same vault (another app of the device finished a later generation first) stands,
    /// since the vault never goes back one either.
    ///
    /// The vault keeps one key per identity, so every other entry that says `true` on the same
    /// vault with a lower index is carried to `index` too: no entry names a key that its vault
    /// replaced. They count as one copy all the same ([`crate::flows::master`]).
    Holds {
        key_id: KeyId,
        index: u32,
        vault: VaultId,
    },
    /// The vault `vault` forgot the identity's master key: every entry that names it is marked
    /// `holdsMaster: false`, without `masterIndex` and `vault`. Written by a removal through any
    /// device key on that vault, since all its entries named the one copy it forgot.
    VaultEmptied { vault: VaultId },
    /// Master `index` was put into a listed device's inbox: `holdsMaster: "offered"`, unless the
    /// entry already says the device holds `index` or a later master ([`Change::Holds`], written
    /// by the device when it took it), which stands. So a hand-over's write, built on whatever
    /// version is newest, never puts `"offered"` over a take that landed first.
    Offered { key_id: KeyId, index: u32 },
    /// Master `index` could not be put into a listed device's inbox: `holdsMaster: false`,
    /// unless the entry says the device holds `index` or a later master (another holder's push
    /// reached it), which stands. A removal's [`Change::HoldsMaster`] of `false` is
    /// unconditional and is not this.
    NotSent { key_id: KeyId, index: u32 },
    /// The executor's device says, about its own listed entry, that its vault keeps master
    /// `kept` (`None`: none).
    ///
    /// `None`: its device key signs the fact in the write, on the version the write builds on
    /// ([`crate::ViaExecutor::sign_holder_fact`]), with an `n` above the entry's fact, the
    /// vault's mark for this device and the fact the vault keeps. A caller that is not the
    /// custody service gets no fact, and the entry keeps what it had.
    ///
    /// `Some`: nothing is signed. The write puts in the proven fact the vault keeps
    /// ([`Vault::holder_fact`], made where a flow had the master in hand), unchanged. With
    /// none kept for that index, or the entry's own fact at the same or a higher `n` for the
    /// same index, the entry keeps what it had; with a newer own fact that says otherwise (a
    /// removal wrote it), the write is refused [`ClientError::HolderFactSuperseded`].
    HolderFact { kept: Option<u32> },
    /// A revocation no reachable master key could sign yet; one per key.
    PendingRevocation(PendingRevocation),
    /// The guardian policy the identity's `guard` commits to, kept so the owner can reveal it
    /// in a `recover`. It lives in the record's `safeguards` under [`GUARDIANS_MEMBER`]; the log
    /// holds only its hash.
    Guardians(GuardianPolicy),
    /// A relationship credential, as both ends signed it. One with the same `id` stands as it
    /// is: no writer changes a credential, and two devices that put the same one in leave one.
    Credential(Vrc),
    /// A share of another identity's guardians key that this identity keeps as a guardian: it
    /// replaces the held share for the same owner, else it is added.
    HeldShare(HeldShare),
}

/// The record as this app opened it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Opened {
    pub version: u64,
    pub record: PrivateRecord,
    /// The recovery key that counts ([`recovery_of`]): attested by the log's current master.
    /// A device write copies it unchanged into the next version.
    pub recovery: Option<Recovery>,
    /// The recovery key the stored envelope names, counting or not. `Some` while `recovery`
    /// is `None` means the stored pair's attestation is stale — by a master a rotation
    /// rotated out — so the record waits for the new master to re-attest it: a device write is
    /// refused [`ClientError::RecoveryNeedsReattest`], and a master-signed write attests this
    /// key again.
    pub recovery_key: Option<Multikey>,
    /// The guardians key that counts ([`guardians_key_of`]), as `recovery` for the recovery key.
    pub guardians: Option<Recovery>,
    /// The guardians key the stored envelope names, counting or not, as `recovery_key`.
    pub guardians_key: Option<Multikey>,
}

/// The store's newest record, as a [`Reader`] found it.
enum Newest {
    /// Nothing written yet.
    Missing,
    Opened(Opened),
    /// A revoke's `since` covers the write of its writer `writer` (K17), so nothing in it is
    /// used: only its version, which the next write follows, and the recovery key that counts,
    /// which that write must keep. `stale`: it names a recovery key that does not count.
    Distrusted {
        writer: KeyId,
        version: u64,
        recovery: Option<Recovery>,
        stale: bool,
        /// As `recovery` and `stale`, for the guardians key.
        guardians: Option<Recovery>,
        guardians_stale: bool,
    },
}

impl Newest {
    /// The record a read answers: a distrusted writer's is [`RecordError::Distrusted`].
    fn readable(self) -> Result<Option<Opened>, ClientError> {
        match self {
            Newest::Missing => Ok(None),
            Newest::Opened(opened) => Ok(Some(opened)),
            Newest::Distrusted { writer, .. } => Err(RecordError::Distrusted(writer).into()),
        }
    }
}

/// The entry of a device whose name and kind this client does not have: a surface can rename
/// it.
pub(crate) fn generic_entry(key_id: &str) -> DeviceEntry {
    DeviceEntry {
        name: key_id.to_string(),
        kind: DeviceKind::DesktopApp,
        place: None,
        address: None,
        runs_executor: true,
        holds_master: HoldsMaster::No,
        master_index: None,
        vault: None,
        operator: None,
        holder_fact: None,
    }
}

/// Applies `changes` to `record`, then keeps only what the log at `chain`'s head still holds:
/// the entries of device keys valid there, and the pending revocations of keys not yet
/// revoked. A rename or a `holdsMaster` of a device the record does not list changes nothing:
/// its entry comes with its link.
fn merge(record: &mut PrivateRecord, chain: &KelChain, changes: &[Change]) {
    for change in changes {
        match change {
            Change::Device { key_id, entry } => {
                let mut entry = entry.clone();
                // A vault id goes only with a holding.
                if entry.holds_master != HoldsMaster::Yes {
                    entry.vault = None;
                }
                if let Some(older) = record.devices.get(key_id) {
                    let replaced = own_fact(chain, key_id, older).is_some_and(|older| {
                        own_fact(chain, key_id, &entry).is_none_or(|new| new.n < older.n)
                    });
                    if entry.holder_fact.is_none() || replaced {
                        entry.holder_fact = older.holder_fact.clone();
                    }
                }
                record.devices.insert(key_id.clone(), entry);
            }
            Change::Describe { key_id, entry } => {
                let older = record.devices.get(key_id);
                let entry = DeviceEntry {
                    holds_master: older.map_or(HoldsMaster::No, |older| older.holds_master),
                    master_index: older.and_then(|older| older.master_index),
                    vault: older.and_then(|older| older.vault),
                    holder_fact: older.and_then(|older| older.holder_fact.clone()),
                    ..entry.clone()
                };
                record.devices.insert(key_id.clone(), entry);
            }
            Change::Rename { key_id, name } => {
                if let Some(entry) = record.devices.get_mut(key_id) {
                    entry.name = name.clone();
                }
            }
            Change::HoldsMaster { key_id, holds } => {
                if let Some(entry) = record.devices.get_mut(key_id) {
                    entry.holds_master = *holds;
                    entry.master_index = None;
                    entry.vault = None;
                }
            }
            Change::Holds {
                key_id,
                index,
                vault,
            } => {
                let Some(entry) = record.devices.get_mut(key_id) else {
                    continue;
                };
                let newer = entry.holds_master == HoldsMaster::Yes
                    && entry.vault == Some(*vault)
                    && entry.master_index.is_some_and(|held| held > *index);
                if newer {
                    continue;
                }
                entry.holds_master = HoldsMaster::Yes;
                entry.master_index = Some(*index);
                entry.vault = Some(*vault);
                for entry in record.devices.values_mut() {
                    if entry.holds_master == HoldsMaster::Yes
                        && entry.vault == Some(*vault)
                        && entry.master_index.is_none_or(|held| held < *index)
                    {
                        entry.master_index = Some(*index);
                    }
                }
            }
            Change::VaultEmptied { vault } => {
                for entry in record.devices.values_mut() {
                    if entry.vault == Some(*vault) {
                        entry.holds_master = HoldsMaster::No;
                        entry.master_index = None;
                        entry.vault = None;
                    }
                }
            }
            Change::Offered { key_id, index } | Change::NotSent { key_id, index } => {
                if let Some(entry) = record.devices.get_mut(key_id) {
                    let took_it = entry.holds_master == HoldsMaster::Yes
                        && entry.master_index.is_some_and(|held| held >= *index);
                    if !took_it {
                        entry.holds_master = match change {
                            Change::Offered { .. } => HoldsMaster::Offered,
                            _ => HoldsMaster::No,
                        };
                        entry.master_index = None;
                        entry.vault = None;
                    }
                }
            }
            // Put in by the write, on what this builds ([`sign_facts`]).
            Change::HolderFact { .. } => {}
            Change::Guardians(policy) => {
                if let Ok(value) = serde_json::to_value(policy) {
                    record
                        .safeguards
                        .insert(GUARDIANS_MEMBER.to_string(), value);
                }
            }
            Change::HeldShare(share) => {
                match record
                    .guardian_shares
                    .iter_mut()
                    .find(|held| held.for_did == share.for_did)
                {
                    Some(held) => *held = share.clone(),
                    None => record.guardian_shares.push(share.clone()),
                }
            }
            Change::PendingRevocation(pending) => {
                if !record
                    .pending_revocations
                    .iter()
                    .any(|p| p.key_id == pending.key_id)
                {
                    record.pending_revocations.push(pending.clone());
                }
            }
            Change::Credential(vrc) => {
                if !record.credentials.iter().any(|held| held.id == vrc.id) {
                    record.credentials.push(vrc.clone());
                }
            }
        }
    }
    let state = chain.state();
    let head = chain.head().seq;
    record
        .devices
        .retain(|id, _| state.keys.contains_key(id) && state.key_valid_at(id, head));
    // Not `key_valid_at`: a key that unlinked itself is not revoked, and still needs the revoke.
    record.pending_revocations.retain(|p| {
        state
            .record(&p.key_id)
            .is_some_and(|key| key.revoked.is_none())
    });
}

/// Puts into `record` the holder fact each [`Change::HolderFact`] asks for, about the
/// executor's own entry.
///
/// "Keeps none" is signed here, by the device key: `n` is one above the highest of the entry's
/// fact, the vault's mark for this device and the fact the vault keeps, so a removal's word is
/// always newer than the proven fact it ends. [`RecordError::HolderFactExhausted`], before the
/// executor is asked to sign, when no higher `n` exists.
///
/// "Keeps master *n*" is never signed here: the vault's proven fact goes in as it is, never
/// over a newer fact that says otherwise. Answers whether the entry then lacks the fact that
/// proves it ([`lacks_fact`]), and whether it lacks the signed copy for the kept index in this
/// vault ([`signed_copy`]): the first is `false` for a caller that cannot get a fact signed, the
/// second is not.
///
/// [`ClientError::NotListed`] when `record` does not list the device.
async fn sign_facts<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    chain: &KelChain,
    record: &mut PrivateRecord,
    changes: &[Change],
) -> Result<(bool, bool), ClientError> {
    let mut unbacked = false;
    let mut unsigned = false;
    for change in changes {
        let Change::HolderFact { kept } = change else {
            continue;
        };
        let key_id = executor.status().await?.key_id.ok_or_else(|| {
            ClientError::Protocol("the executor's device key is in no log".into())
        })?;
        let Some(entry) = record.devices.get_mut(&key_id) else {
            return Err(ClientError::NotListed(key_id));
        };
        let own = own_fact(chain, &key_id, entry).map(|fact| (fact.n, fact.master_index));
        let proven = vault
            .holder_fact(chain.id())?
            .filter(|fact| fact.key_id == key_id);
        match *kept {
            None => {
                let seen = vault.record_seen(chain.id())?;
                let highest = own
                    .map_or(0, |(n, _)| n)
                    .max(seen.holder_facts.get(&key_id).copied().unwrap_or(0))
                    .max(proven.map_or(0, |fact| fact.n));
                let n = next_fact_n(&key_id, highest)?;
                if let Some(signed) = executor.sign_holder_fact(None, n).await? {
                    // Only the signature is the executor's: the record gets the fact this
                    // client asked for.
                    entry.holder_fact = Some(HolderFact {
                        sig: signed.sig,
                        ..HolderFact::unsigned(chain.id(), &key_id, None, n)
                    });
                }
            }
            Some(index) => {
                if let Some(proven) = proven.filter(|fact| fact.master_index == Some(index)) {
                    match own {
                        Some((n, says)) if n >= proven.n => {
                            if says != Some(index) {
                                return Err(ClientError::HolderFactSuperseded);
                            }
                        }
                        _ => entry.holder_fact = Some(proven),
                    }
                }
                // The vault keeps one fact: another app on it can have replaced this one's
                // since the flow proved it.
                unbacked |= lacks_fact(executor, vault, chain, &key_id, entry, index).await?;
                unsigned |= signed_copy(chain, &key_id, entry)
                    != Some((index, vault.vault_id(chain.id())?));
            }
        }
    }
    Ok((unbacked, unsigned))
}

/// The master index and the vault that the device `key_id` itself signed it keeps: its own
/// holder fact, valid for that key at the head, with the master's proof ([`held_master`]) and
/// the vault that the same fact names. The entry's `holdsMaster`, `masterIndex` and `vault` are
/// any record writer's word; only this is the device's.
pub(crate) fn signed_copy(
    chain: &KelChain,
    key_id: &str,
    entry: &DeviceEntry,
) -> Option<(u32, VaultId)> {
    let index = held_master(chain, key_id, entry)?;
    Some((index, own_fact(chain, key_id, entry)?.vault?))
}

/// Whether `entry`, of device `key_id` of `chain`, lacks the holder fact that proves it keeps
/// master `index` in `vault` ([`signed_copy`]: a fact for the same master in another vault
/// proves nothing about this one) while the caller could have one. A caller that is not the
/// custody service gets no fact at all ([`ViaExecutor::sign_holder_fact`] answers `None`), so
/// nothing is lacking for it: the signature asked for here tells the two apart, and is dropped.
pub(crate) async fn lacks_fact<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    chain: &KelChain,
    key_id: &str,
    entry: &DeviceEntry,
    index: u32,
) -> Result<bool, ClientError> {
    let kept = (index, vault.vault_id(chain.id())?);
    if signed_copy(chain, key_id, entry) == Some(kept) {
        return Ok(false);
    }
    Ok(executor.sign_holder_fact(Some(kept), 1).await?.is_some())
}

/// The record of `did`, the executor's identity, opened through the executor's entry; `None`
/// before the first write. A newest version of a distrusted writer is
/// [`RecordError::Distrusted`].
pub async fn read<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
) -> Result<Option<Opened>, ClientError> {
    let mut chain = chain_of(executor, did).await?;
    read_at(executor, vault, did, &mut chain).await?.readable()
}

/// The executor's device key id, when its status says it speaks for `did`.
pub(crate) async fn device_key_id<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
) -> Result<KeyId, ClientError> {
    let status = executor.status().await?;
    if status.did.as_deref() != Some(did) {
        return Err(ClientError::Protocol(format!(
            "the executor's device key is no device of {did}"
        )));
    }
    status
        .key_id
        .ok_or_else(|| ClientError::Protocol("the executor's device key is in no log".into()))
}

/// [`read`] against the log `chain` of `did`, through the executor's entry. A receipt that
/// names a seq past `chain`'s head reads the log once more into `chain`: the record may be
/// newer than the log the caller read. The store's
/// receipt for the stored record is checked against the store key the client trusts for
/// signed heads (the one whose head the executor accepted, [`store_of`]), so the envelope's
/// writer is checked at the seq the store accepted it. A record older than the identity's marks
/// in `vault` is refused, and one that opens raises them.
async fn read_at<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &mut KelChain,
) -> Result<Newest, ClientError> {
    device_key_id(executor, did).await?;
    // Read before the fetch, so a write that lands meanwhile never counts against it.
    let mut seen = vault.record_seen(chain.id())?;
    let Some(stored) = executor.record().await? else {
        // No record is version 0. A store that answers "missing" after this client read a
        // version has rolled the record back: refused like any lower version.
        if seen.version > 0 {
            return Err(ClientError::ServedRecordVersion {
                served: 0,
                seen: seen.version,
            });
        }
        return Ok(Newest::Missing);
    };
    if stored.receipt.seq > chain.head().seq {
        *chain = chain_of(executor, did).await?;
    }
    let chain = &*chain;
    let sealed = &stored.record;
    let stores = trusted_stores(store_of(executor, did).await?);
    // Checked before this device's wrap is touched: what a distrusted writer sealed there need
    // not open.
    if let Some(distrusted) = distrusted_writer(sealed, &stored.receipt, chain, &stores, &seen)? {
        return Ok(distrusted);
    }
    let record = open_as_device(executor, did, sealed, &stored.receipt, chain, &mut seen).await?;
    opened_of(vault, chain, sealed, record, &seen).map(Newest::Opened)
}

/// [`Newest::Distrusted`] when the receipt of `sealed` verifies and a revoke's `since` covers
/// its writer's write.
fn distrusted_writer(
    sealed: &SealedRecord,
    receipt: &RecordReceipt,
    chain: &KelChain,
    stores: &[Multikey],
    seen: &Seen,
) -> Result<Option<Newest>, ClientError> {
    let Err(RecordError::Distrusted(writer)) = verify_receipt(sealed, receipt, chain, stores)
    else {
        return Ok(None);
    };
    // The marks hold for a version nothing is read from, too: the next write follows its
    // version and keeps its recovery key.
    seen.check(sealed, receipt, chain).map_err(refused)?;
    let recovery = recovery_of(sealed, chain);
    let guardians = guardians_key_of(sealed, chain);
    Ok(Some(Newest::Distrusted {
        writer,
        version: sealed.version,
        stale: sealed.recovery_key.is_some() && recovery.is_none(),
        recovery,
        guardians_stale: sealed.guardians_key.is_some() && guardians.is_none(),
        guardians,
    }))
}

/// `sealed` opened through the executor's device entry: its `wrapped[key_id]` unwrapped in
/// the executor's wallet, the receipt checked and a record older than `seen` refused before it
/// is trusted; `seen` rises when it opens.
async fn open_as_device<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    did: &str,
    sealed: &SealedRecord,
    receipt: &RecordReceipt,
    chain: &KelChain,
    seen: &mut Seen,
) -> Result<PrivateRecord, ClientError> {
    let key_id = device_key_id(executor, did).await?;
    let wrapped = sealed
        .wrapped
        .get(&key_id)
        .ok_or_else(|| RecordError::NoEntry(key_id.clone()))?;
    let key = executor.unwrap_record_key(wrapped).await?;
    let stores = trusted_stores(store_of(executor, did).await?);
    decrypt_record(sealed, receipt, chain, &stores, seen, key.expose()).map_err(refused)
}

/// `record`, opened from `sealed`, with the recovery key that counts at `chain`'s head; the
/// marks `seen`, which the open raised, are noted in `vault`.
fn opened_of(
    vault: &dyn Vault,
    chain: &KelChain,
    sealed: &SealedRecord,
    record: PrivateRecord,
    seen: &Seen,
) -> Result<Opened, ClientError> {
    vault.mark_record_seen(chain.id(), seen)?;
    Ok(Opened {
        version: sealed.version,
        record,
        recovery: recovery_of(sealed, chain),
        recovery_key: sealed.recovery_key.clone(),
        guardians: guardians_key_of(sealed, chain),
        guardians_key: sealed.guardians_key.clone(),
    })
}

/// A store request of the current master key `master` at `chain`'s head for `method` on the
/// record of `did`.
#[allow(clippy::too_many_arguments)]
async fn master_record_request<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &KelChain,
    sealer: Sealer<'_>,
    method: &str,
    body: &[u8],
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<SignedRequest, ClientError> {
    let store = store_of(executor, did).await?;
    // After the last await: an unlock may have expired while the executor answered.
    let master = sealer.signer(clock.now())?;
    let by = master_at_head(chain, master)?;
    let at = MasterPosition {
        did,
        store: &store,
        by: &by,
    };
    let path = format!("/v1/private/{}", chain.id());
    // Another flow may have used the master key at a later head since `chain` was read.
    check_used(vault, chain.id(), chain, None)?;
    master_request(&at, master, method, &path, body, random, clock.now())
}

/// The record of `did` as `reader` opens it, at `chain`'s head; `None` before the first write.
/// A record newer than `chain` reads the log once more into it.
/// As [`Reader::Recovery`] the read itself is a store request `master` signs
/// (`identity.record` with `request`), and the `"recovery"` entry opens it — a device the log
/// does not list yet reads the record all the same. A newest version of a distrusted writer is
/// [`RecordError::Distrusted`]. A `chain` that is not `did`'s log is refused: the marks are
/// kept by the log's identity.
pub async fn read_as<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &mut KelChain,
    reader: &Reader<'_>,
    random: &dyn Random,
) -> Result<Option<Opened>, ClientError> {
    if chain.state().did != did {
        return Err(ClientError::Protocol(format!(
            "the log passed is of {}, not {did}",
            chain.state().did
        )));
    }
    newest(executor, vault, did, chain, reader, random)
        .await?
        .readable()
}

/// [`read_as`], with a distrusted writer's version as what it is, for a write to follow.
async fn newest<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &mut KelChain,
    reader: &Reader<'_>,
    random: &dyn Random,
) -> Result<Newest, ClientError> {
    let (secret, only_entry) = match reader {
        Reader::Recovery { secret, .. } => (*secret, false),
        Reader::Guardians { secret, .. } => (*secret, true),
        _ => return read_at(executor, vault, did, chain).await,
    };
    let Some((sealer, clock)) = reader.sealer() else {
        return read_at(executor, vault, did, chain).await;
    };
    // The read is a store request the master key signs.
    let request = master_record_request(
        executor, vault, did, chain, sealer, "GET", b"", clock, random,
    )
    .await?;
    // Read before the fetch, as in `read_at`.
    let mut seen = vault.record_seen(chain.id())?;
    let Some(stored) = executor.record_with(&request).await? else {
        // No record is version 0, refused after a seen version as `read_at` refuses it.
        if seen.version > 0 {
            return Err(ClientError::ServedRecordVersion {
                served: 0,
                seen: seen.version,
            });
        }
        return Ok(Newest::Missing);
    };
    // As in `read_at`: the record may be newer than the log the caller read.
    if stored.receipt.seq > chain.head().seq {
        *chain = chain_of(executor, did).await?;
    }
    let sealed = &stored.record;
    let stores = trusted_stores(store_of(executor, did).await?);
    if let Some(distrusted) = distrusted_writer(sealed, &stored.receipt, chain, &stores, &seen)? {
        return Ok(distrusted);
    }
    let record = if only_entry {
        // The guardians' key opens only its own entry: no device wrap stands in for it.
        open_record(
            sealed,
            &stored.receipt,
            chain,
            &stores,
            &mut seen,
            GUARDIANS_ENTRY,
            secret,
        )
        .map_err(refused)?
    } else if sealed.wrapped.contains_key(RECOVERY_ENTRY) {
        open_record(
            sealed,
            &stored.receipt,
            chain,
            &stores,
            &mut seen,
            RECOVERY_ENTRY,
            secret,
        )
        .map_err(refused)?
    } else {
        // Written before the recovery key was set: only a device of the log opens it.
        match open_as_device(executor, did, sealed, &stored.receipt, chain, &mut seen).await {
            Ok(record) => record,
            // A record the marks refuse is refused as that, whoever reads it.
            Err(
                e @ (ClientError::ServedRecordVersion { .. }
                | ClientError::Record(
                    RecordError::Backdated { .. }
                    | RecordError::StaleAttestation { .. }
                    | RecordError::StaleHolderFact { .. },
                )),
            ) => return Err(e),
            Err(_) => return Err(RecordError::NoEntry(RECOVERY_ENTRY.into()).into()),
        }
    };
    opened_of(vault, chain, sealed, record, &seen).map(Newest::Opened)
}

/// The guardians key the stored record of `did` names, read as a store request that the master
/// key `master` signs: the key the rebuilt secret must match before it opens the record. The
/// record is not opened here, and the key is not trusted until the secret opens the entry
/// ([`Reader::Guardians`]). [`RecordError::NoEntry`] when the record has no guardians key.
pub(crate) async fn stored_guardians_key<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &KelChain,
    master: &dyn MasterSigner,
    clock: &dyn Clock,
    random: &dyn Random,
) -> Result<Multikey, ClientError> {
    let request = master_record_request(
        executor,
        vault,
        did,
        chain,
        Sealer::Words(master),
        "GET",
        b"",
        clock,
        random,
    )
    .await?;
    executor
        .record_with(&request)
        .await?
        .and_then(|stored| stored.record.guardians_key)
        .ok_or_else(|| RecordError::NoEntry(GUARDIANS_ENTRY.into()).into())
}

/// A refused record as the client's error: a version under the mark is a rolled back record.
fn refused(e: RecordError) -> ClientError {
    match e {
        RecordError::Rollback { version, min } => ClientError::ServedRecordVersion {
            served: version,
            seen: min,
        },
        e => e.into(),
    }
}

/// The store keys a receipt verifies against: the multikeys of the `did:key`s of the stores
/// whose heads the executor accepted.
fn trusted_stores(store: String) -> Vec<Multikey> {
    vec![store.strip_prefix("did:key:").unwrap_or(&store).to_string()]
}

/// The log of `did` as a write by `reader` reads it: a master-signed write's must hold the
/// events the master key was used at and signed ([`master_log_of`]).
async fn write_log<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    reader: &Reader<'_>,
) -> Result<KelChain, ClientError> {
    match reader {
        Reader::Executor => chain_of(executor, did).await,
        // The master key signs this write.
        _ => Ok(master_log_of(executor, vault, did).await?.1),
    }
}

/// The store refused the write because the record or the log moved under it: a stale version
/// (`409 {version}`, which the agent language passes as `invalid: version`), or readers that
/// are no longer the log's (`invalid: wrapped`).
fn moved(e: &RpcError) -> bool {
    e.code == 409
        || (e.code == 400
            && (e.message.starts_with("invalid: version")
                || e.message.starts_with("invalid: wrapped")))
}

/// Writes `changes` into the record of `did`, the executor's identity, as its next version;
/// answers the version written. A stale version or a changed log reads, merges and writes
/// again, at most [`MAX_WRITES`] times. Refused with [`ClientError::RecoveryNeedsReattest`]
/// while the stored record's recovery pair is stale: a device write would seal the record
/// without it, so the record waits for the new master to re-attest it.
pub async fn write<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    changes: &[Change],
    random: &dyn Random,
) -> Result<u64, ClientError> {
    write_as(
        executor,
        vault,
        did,
        &Reader::Executor,
        changes,
        None,
        random,
    )
    .await
}

/// [`write`] as `reader`; with `recovery_key` (the words' recovery key, as
/// `x25519_multikey_of`) a master-signed write ([`Reader::Recovery`], or [`Reader::Master`]
/// with the key the stored record names) installs that key, attested by `reader`'s master
/// ([`attest_recovery_key`]), in a record that has none or another one: only a master-signed
/// write installs or replaces it, so a rotation's rewrite re-attests it with the new master.
/// A device write copies the record's own recovery key and its attestation unchanged, or
/// carries none when it has none — and is refused [`ClientError::RecoveryNeedsReattest`]
/// while the stored pair is stale, since it would seal the record without the key.
pub async fn write_as<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    reader: &Reader<'_>,
    changes: &[Change],
    recovery_key: Option<&Multikey>,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    write_checked(
        executor,
        vault,
        did,
        reader,
        changes,
        recovery_key.map_or(RecoveryWrite::Keep, RecoveryWrite::Replace),
        &|_, _| Ok(()),
        random,
    )
    .await
    .map(|written| written.version)
}

/// A condition a write holds to: it sees the record the write builds on (`None` before the
/// first write, and over a distrusted writer's version) and the log at the head, and refuses
/// with the error the write answers.
pub type Precondition<'a> =
    &'a dyn Fn(Option<&PrivateRecord>, &KelChain) -> Result<(), ClientError>;

/// [`write`] only while `check` holds on the version it builds on. The check runs again on
/// each read after a stale version, and the store takes only the stored version plus one, so a
/// version written was built on a version that passed: a change that must not land over some
/// state (an `"offered"` over a device that took the master key) never does, however late it
/// comes. A device write, it is refused [`ClientError::RecoveryNeedsReattest`] while the
/// stored record's recovery pair is stale.
pub async fn write_if<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    changes: &[Change],
    check: Precondition<'_>,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    write_checked(
        executor,
        vault,
        did,
        &Reader::Executor,
        changes,
        RecoveryWrite::Keep,
        check,
        random,
    )
    .await
    .map(|written| written.version)
}

/// The guardians key a master-signed write of [`write_inner`] asks for.
#[derive(Clone, Copy)]
pub(crate) enum GuardiansWrite<'a> {
    /// The one the record names; a stale one is attested again.
    Keep,
    /// This one, over any other: the key a guardian setup just made.
    Replace(&'a Multikey),
    /// None: a recovery clears it, since its secret is known to the guardians.
    Drop,
}

/// The recovery key a master-signed write of [`write_checked`] asks for. Each attempt decides on
/// the version it builds on. A stale pair is attested again whichever it is.
#[derive(Clone, Copy)]
pub(crate) enum RecoveryWrite<'a> {
    /// The one the record names.
    Keep,
    /// This one, over any other: the words' key, from the flow that holds it.
    Replace(&'a Multikey),
    /// This one only where the record names none: the key a custody receipt kept, which a
    /// later write may have replaced. The write also lists this device where the record does
    /// not.
    IfMissing(&'a Multikey),
}

/// What [`write_checked`] wrote.
pub(crate) struct Written {
    pub version: u64,
    /// It claims a master kept ([`Change::HolderFact`]) with no fact that proves it
    /// ([`lacks_fact`]).
    pub unbacked: bool,
    /// It claims a master kept with no signed copy of it in this vault ([`signed_copy`]), also
    /// when the caller cannot get a fact signed.
    pub unsigned: bool,
    /// It carries a recovery pair that counts, so the words open it.
    pub recoverable: bool,
}

/// [`write_if`] as `reader`: a device write, or a master-signed one ([`Reader::Master`],
/// [`Reader::Recovery`]) that re-attests a stale recovery pair as it writes (with `wanted`). `check` runs on every version the write builds on, so a
/// condition it reads from outside the record (this device's custody note in the vault) is
/// checked after that version was read: a change made outside before the record moved on is
/// seen, and one made after it can only be followed by a newer version.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn write_checked<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    reader: &Reader<'_>,
    changes: &[Change],
    wanted: RecoveryWrite<'_>,
    check: Precondition<'_>,
    random: &dyn Random,
) -> Result<Written, ClientError> {
    write_inner(
        executor,
        vault,
        did,
        reader,
        changes,
        wanted,
        GuardiansWrite::Keep,
        check,
        random,
    )
    .await
}

/// [`write_checked`] with `guardians` for the record's guardians key: a master-signed write
/// installs, replaces or drops it, as it does the recovery key.
#[allow(clippy::too_many_arguments)]
pub(crate) async fn write_inner<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    reader: &Reader<'_>,
    changes: &[Change],
    wanted: RecoveryWrite<'_>,
    guardians: GuardiansWrite<'_>,
    check: Precondition<'_>,
    random: &dyn Random,
) -> Result<Written, ClientError> {
    for _ in 0..MAX_WRITES {
        let mut chain = write_log(executor, vault, did, reader).await?;
        let found = newest(executor, vault, did, &mut chain, reader, random).await?;
        let (version, base, carried, stored_key, carried_g, stored_g) = match found {
            Newest::Opened(opened) => (
                opened.version + 1,
                Some(opened.record),
                opened.recovery,
                opened.recovery_key,
                opened.guardians,
                opened.guardians_key,
            ),
            // Nothing of a refused version is used: no record to build on.
            Newest::Distrusted {
                version,
                recovery,
                stale,
                guardians: distrusted_g,
                guardians_stale,
                ..
            } => {
                // A stale pair's key is only the distrusted writer's word: it is never
                // attested, so only the caller's own (the words') may replace it.
                if stale
                    && (matches!(reader, Reader::Executor) || matches!(wanted, RecoveryWrite::Keep))
                {
                    return Err(ClientError::RecoveryNeedsReattest);
                }
                if guardians_stale
                    && (matches!(reader, Reader::Executor)
                        || matches!(guardians, GuardiansWrite::Keep))
                {
                    return Err(ClientError::GuardiansNeedReattest);
                }
                (version + 1, None, recovery, None, distrusted_g, None)
            }
            Newest::Missing => (1, None, None, None, None, None),
        };
        check(base.as_ref(), &chain)?;
        // With no record to build on, the next one starts with this device. A write of a
        // custody receipt's recovery key lists it too, where another device made the record.
        let lists_own = base.is_none() || matches!(wanted, RecoveryWrite::IfMissing(_));
        let mut record = base.unwrap_or_default();
        if lists_own {
            // A device key with no id in the log gets no entry: the record lists only device
            // keys the log names.
            if let Some(key_id) = executor.status().await?.key_id {
                record
                    .devices
                    .entry(key_id.clone())
                    .or_insert_with(|| generic_entry(&key_id));
            }
        }
        merge(&mut record, &chain, changes);
        let (unbacked, unsigned) =
            sign_facts(executor, vault, &chain, &mut record, changes).await?;
        // The marks may have risen since the read (another flow on this vault), and the stored
        // record may omit a fact: a write never seals a holder fact older than one seen.
        vault
            .record_seen(chain.id())?
            .check_facts(&record, &chain)
            .map_err(refused)?;
        // A `holdsMaster` (or a master held or offered) for a device the record does not list
        // would be a silent no-op that its caller reports as done: refuse it instead.
        if let Some(missing) = changes.iter().find_map(|change| match change {
            Change::HoldsMaster { key_id, .. }
            | Change::Holds { key_id, .. }
            | Change::Offered { key_id, .. }
            | Change::NotSent { key_id, .. }
                if !record.devices.contains_key(key_id) =>
            {
                Some(key_id.clone())
            }
            _ => None,
        }) {
            return Err(ClientError::NotListed(missing));
        }
        // Read before the put: a failure here writes nothing.
        let stores = trusted_stores(store_of(executor, did).await?);
        let put = match reader.sealer() {
            None => {
                // The stored record's recovery pair went stale with a rotation (its
                // attestation is not the current master's, so `carried` is `None`): a device
                // write would seal the record without the recovery key and the store would
                // take it, leaving the words unable to open the record. Refuse instead: the
                // record waits for the new master to re-attest the key.
                if stored_key.is_some() && carried.is_none() {
                    return Err(ClientError::RecoveryNeedsReattest);
                }
                // The guardians key waits the same way.
                if stored_g.is_some() && carried_g.is_none() {
                    return Err(ClientError::GuardiansNeedReattest);
                }
                // The executor's device key signs it (`identity.recordPut` with an empty
                // `sig`); a device write carries the still attested recovery key unchanged,
                // or none.
                let key_id = executor.status().await?.key_id.ok_or_else(|| {
                    ClientError::Protocol("the executor's device key is in no log".into())
                })?;
                let sealed = seal_unsigned(
                    &chain,
                    version,
                    &record,
                    Specials {
                        recovery: carried,
                        guardians: carried_g,
                    },
                    key_id,
                    &mut RandomRng(random),
                )?;
                // After the last await and right before the put: a log older than one this
                // vault used (a revoke another flow kept or published while this one waited)
                // still lists a since-revoked device, and the sealed record key would reach it.
                check_used_for_seal(vault, &chain)?;
                executor
                    .record_put(&sealed)
                    .await
                    .map(|stored| (stored, sealed))
            }
            Some((sealer, clock)) => {
                // The master signs the envelope itself, so the write may install the
                // recovery key: kept unchanged when it still counts, unless replaced; else
                // the replacement, the stale key the stored record names, or the key for a
                // record that names none, attested by `master` (a rotation re-attests it
                // with the new master).
                // Another flow may have used the master key at a later head while the record
                // was read: checked before the master signs, and again right before the put.
                check_used(vault, chain.id(), &chain, None)?;
                // After the reads: an unlock that expired during them signs nothing.
                let master = sealer.signer(clock.now())?;
                let attest = match (&carried, wanted) {
                    (Some(kept), RecoveryWrite::Replace(key)) if *key != kept.key => Some(key),
                    (Some(_), _) => None,
                    (None, RecoveryWrite::Replace(key)) => Some(key),
                    (None, RecoveryWrite::IfMissing(key)) => stored_key.as_ref().or(Some(key)),
                    (None, RecoveryWrite::Keep) => stored_key.as_ref(),
                };
                let recovery = match attest {
                    Some(key) => {
                        // One more than the highest counter this client has seen.
                        let seen = vault.record_seen(chain.id())?;
                        Some(attest_recovery_key(&chain, key.clone(), &seen, master)?)
                    }
                    None => carried,
                };
                // The guardians key goes the same way under its own attestation; a drop
                // leaves none.
                let attest_g = match (&carried_g, guardians) {
                    (_, GuardiansWrite::Drop) => None,
                    (Some(kept), GuardiansWrite::Replace(key)) if *key != kept.key => Some(key),
                    (Some(_), _) => None,
                    (None, GuardiansWrite::Replace(key)) => Some(key),
                    (None, GuardiansWrite::Keep) => stored_g.as_ref(),
                };
                let guardians_pair = match (guardians, attest_g) {
                    (GuardiansWrite::Drop, _) => None,
                    (_, Some(key)) => {
                        let seen = vault.record_seen(chain.id())?;
                        Some(attest_guardians_key(&chain, key.clone(), &seen, master)?)
                    }
                    (_, None) => carried_g,
                };
                let sealed = seal_record(
                    &chain,
                    version,
                    &record,
                    Specials {
                        recovery,
                        guardians: guardians_pair,
                    },
                    master,
                    &mut RandomRng(random),
                )?;
                let request = master_record_request(
                    executor,
                    vault,
                    did,
                    &chain,
                    sealer,
                    "PUT",
                    &body_bytes(&sealed)?,
                    clock,
                    random,
                )
                .await?;
                // The store lookup above awaited: checked again, with no await before the put.
                check_used(vault, chain.id(), &chain, None)?;
                executor
                    .record_put_with(&sealed, &request)
                    .await
                    .map(|stored| (stored, sealed))
            }
        };
        match put {
            Ok((stored, sealed)) => {
                let version = sealed.version;
                // Sealed only with a pair that counts ([`recovery_of`]), carried or attested.
                let recoverable = sealed.recovery_key.is_some();
                let facts = Seen::of_facts(&record, &chain);
                // The log may have grown between its read and the store's receipt.
                let chain = if stored.receipt.seq > chain.head().seq {
                    write_log(executor, vault, did, reader).await?
                } else {
                    chain
                };
                // A version this client wrote is one it read, for the marks: a store serving
                // back an older one, or backdating a receipt under this one's seq, trips on
                // them, and so does a writer that puts a holder fact older than this one's back.
                let mut written = proven(sealed, stored, &chain, &stores)?;
                written.raise(&facts);
                vault.mark_record_seen(chain.id(), &written)?;
                return Ok(Written {
                    version,
                    unbacked,
                    unsigned,
                    recoverable,
                });
            }
            Err(e) if moved(&e) => continue,
            Err(e) => return Err(e.into()),
        }
    }
    Err(ClientError::RecordBusy)
}

/// The marks of the write of `sealed` that the executor answered with `stored`, when the answer
/// proves it: it names `sealed`'s version, and its receipt holds, as a read checks it
/// ([`verify_receipt`]), for `sealed` signed with the answered `sig`, against the log `chain`
/// and the trusted `stores`. Else [`ClientError::WriteReceipt`].
fn proven(
    mut sealed: SealedRecord,
    stored: RecordStored,
    chain: &KelChain,
    stores: &[Multikey],
) -> Result<Seen, ClientError> {
    if stored.version != sealed.version {
        return Err(ClientError::WriteReceipt(RecordError::Receipt(format!(
            "the answer names version {}, the record written is version {}",
            stored.version, sealed.version
        ))));
    }
    sealed.sig = stored.sig;
    verify_receipt(&sealed, &stored.receipt, chain, stores).map_err(ClientError::WriteReceipt)?;
    Ok(Seen::of(&sealed, &stored.receipt))
}
