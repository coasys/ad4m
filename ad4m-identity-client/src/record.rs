//! The private details record (spec section 17), opened, merged and written in this one place.
//!
//! The record is sealed to the `enc` key of every device key of the log, so this app reads it
//! as its executor's device: the executor reads the sealed record with its device key
//! (`identity.record`, which answers it with the store's receipt), its own entry's record key is
//! unwrapped with the enc key the log lists for that device key (`identity.unwrapRecordKey`,
//! which [`crate::WithEncKey`] answers in the app), and the record is decrypted here. A write
//! ([`write`]) reads the newest version, applies its [`Change`]s ([`merge`]), seals the result
//! as the next version to every reader of the log at its head, and writes it
//! (`identity.recordPut`), where the executor's device key signs the envelope. When another
//! writer got there first (the store answers a stale version) or the log's readers changed
//! under the write, it reads and merges again.
//!
//! **A distrusted writer.** The newest version no longer opens when a revoke of its writer
//! names a `since` at or before the store's receipt time (K17,
//! [`RecordError::Distrusted`]; any other refusal stays an error). [`read`] refuses it. [`write`]
//! still writes over it, or no later write would pass: the store keeps only the newest version
//! and this client keeps no content, so the next version is built on an empty record that lists
//! this device alone, with a generic entry ([`generic_entry`]) and the recovery key that counts.
//! Nothing of the refused version is used.
//!
//! A read checks the store's receipt before it trusts any field ([`decrypt_record`]): the
//! store key the client trusts for signed heads signed over this identity, version and
//! envelope, so the envelope's writer is checked at the seq the store accepted it — a record
//! whose writer was revoked after writing still opens — and the recovery key's attestation
//! against the log. The recovery key that counts is [`recovery_of`]. A device write copies that
//! recovery key and its attestation unchanged: only a master-signed write installs, replaces or
//! drops it. A store can serve back an older version with a receipt that still verifies, so
//! this client keeps each identity's highest version read in the vault
//! ([`Vault::record_seen`]) and passes it to [`decrypt_record`], which refuses a lower one.

use ad4m_identity_core::record::{
    decrypt_record, recovery_of, seal_unsigned, verify_receipt, DeviceEntry, DeviceKind,
    HoldsMaster, PendingRevocation, PrivateRecord, RecordError, Recovery,
};
use ad4m_identity_core::{KelChain, KeyId, Multikey};

use crate::executor::{ExecutorRpc, RpcError, ViaExecutor};
use crate::request::{chain_of, store_of};
use crate::vault::Vault;
use crate::{ClientError, Random, RandomRng};

/// Writes tried before [`ClientError::RecordBusy`].
const MAX_WRITES: usize = 4;

/// One change to the record. A write applies its changes to the newest version, so two
/// writers' changes to different entries both stay.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Change {
    /// A device the holder linked: its whole entry, replacing an older one.
    Device { key_id: KeyId, entry: DeviceEntry },
    /// A new name for a listed device.
    Rename { key_id: KeyId, name: String },
    /// Whether a listed device holds the master key.
    HoldsMaster { key_id: KeyId, holds: HoldsMaster },
    /// A revocation no reachable master key could sign yet; one per key.
    PendingRevocation(PendingRevocation),
}

/// The record as this app opened it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Opened {
    pub version: u64,
    pub record: PrivateRecord,
    /// The recovery key that counts ([`recovery_of`]): attested by the log's current master.
    /// A device write copies it unchanged into the next version.
    pub recovery: Option<Recovery>,
}

/// The store's newest record, as [`read_at`] found it.
enum Newest {
    /// Nothing written yet.
    Missing,
    /// Opened through this device's entry (`key_id`).
    Opened { opened: Opened, key_id: KeyId },
    /// A revoke's `since` covers the write of its writer `writer` (K17), so nothing in it is
    /// used: only its version, which the next write follows, and the recovery key that counts,
    /// which that write must keep.
    Distrusted {
        writer: KeyId,
        version: u64,
        recovery: Option<Recovery>,
        key_id: KeyId,
    },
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
        operator: None,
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
                record.devices.insert(key_id.clone(), entry.clone());
            }
            Change::Rename { key_id, name } => {
                if let Some(entry) = record.devices.get_mut(key_id) {
                    entry.name = name.clone();
                }
            }
            Change::HoldsMaster { key_id, holds } => {
                if let Some(entry) = record.devices.get_mut(key_id) {
                    entry.holds_master = *holds;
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
        }
    }
    let state = chain.state();
    let head = chain.head().seq;
    record
        .devices
        .retain(|id, _| state.keys.contains_key(id) && state.key_valid_at(id, head));
    record
        .pending_revocations
        .retain(|p| state.key_valid_at(&p.key_id, head));
}

/// The record of `did`, the executor's identity, opened through the executor's entry; `None`
/// before the first write. A newest version of a distrusted writer is
/// [`RecordError::Distrusted`].
pub async fn read<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
) -> Result<Option<Opened>, ClientError> {
    let chain = chain_of(executor, did).await?;
    match read_at(executor, vault, did, &chain).await? {
        Newest::Missing => Ok(None),
        Newest::Opened { opened, .. } => Ok(Some(opened)),
        Newest::Distrusted { writer, .. } => Err(RecordError::Distrusted(writer).into()),
    }
}

/// [`read`] against the log `chain` of `did`, with the executor's device key id: the store's
/// receipt for the stored record is checked against the store key the client trusts for
/// signed heads (the one whose head the executor accepted, [`store_of`]), so the envelope's
/// writer is checked at the seq the store accepted it. A record served back under the
/// identity's high-water in `vault` is refused, and the opened version becomes that mark.
async fn read_at<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    chain: &KelChain,
) -> Result<Newest, ClientError> {
    let status = executor.status().await?;
    if status.did.as_deref() != Some(did) {
        return Err(ClientError::Protocol(format!(
            "the executor's device key is no device of {did}"
        )));
    }
    let key_id = status
        .key_id
        .ok_or_else(|| ClientError::Protocol("the executor's device key is in no log".into()))?;
    // Read before the fetch, so a write that lands meanwhile never counts against it.
    let seen = vault.record_seen(chain.id(), 0)?.unwrap_or(0);
    let Some(stored) = executor.record().await? else {
        // No record is version 0. A store that answers "missing" after this client read a
        // version has rolled the record back: refused like any lower version.
        if seen > 0 {
            return Err(ClientError::ServedRecordVersion { served: 0, seen });
        }
        return Ok(Newest::Missing);
    };
    let sealed = &stored.record;
    let stores = trusted_stores(store_of(executor, did).await?);
    // Checked before this device's wrap is touched: what a distrusted writer sealed there need
    // not open.
    if let Err(RecordError::Distrusted(writer)) =
        verify_receipt(sealed, &stored.receipt, chain, &stores)
    {
        // The high-water holds for a version nothing is read from, too.
        if sealed.version < seen {
            return Err(ClientError::ServedRecordVersion {
                served: sealed.version,
                seen,
            });
        }
        return Ok(Newest::Distrusted {
            writer,
            version: sealed.version,
            recovery: recovery_of(sealed, chain),
            key_id,
        });
    }
    let wrapped = sealed
        .wrapped
        .get(&key_id)
        .ok_or_else(|| RecordError::NoEntry(key_id.clone()))?;
    let key = executor.unwrap_record_key(wrapped).await?;
    let record = decrypt_record(sealed, &stored.receipt, chain, &stores, seen, key.expose())
        .map_err(|e| match e {
            RecordError::Rollback { version, min } => ClientError::ServedRecordVersion {
                served: version,
                seen: min,
            },
            e => e.into(),
        })?;
    vault.record_seen(chain.id(), sealed.version)?;
    let opened = Opened {
        version: sealed.version,
        record,
        recovery: recovery_of(sealed, chain),
    };
    Ok(Newest::Opened { opened, key_id })
}

/// The store keys a receipt verifies against: the multikeys of the `did:key`s of the stores
/// whose heads the executor accepted.
fn trusted_stores(store: String) -> Vec<Multikey> {
    vec![store.strip_prefix("did:key:").unwrap_or(&store).to_string()]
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
/// again, at most [`MAX_WRITES`] times.
pub async fn write<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    changes: &[Change],
    random: &dyn Random,
) -> Result<u64, ClientError> {
    write_if(executor, vault, did, changes, &|_, _| Ok(()), random).await
}

/// A condition a write holds to: it sees the version the write builds on (`None` before the
/// first write) and the log at the head, and refuses with the error the write answers.
pub type Precondition<'a> =
    &'a dyn Fn(Option<&PrivateRecord>, &KelChain) -> Result<(), ClientError>;

/// [`write`] only while `check` holds on the version it builds on. The check runs again on
/// each read after a stale version, and the store takes only the stored version plus one, so a
/// version written was built on a version that passed: a change that must not land over some
/// state (an `"offered"` over a device that took the master key) never does, however late it
/// comes.
pub async fn write_if<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    changes: &[Change],
    check: Precondition<'_>,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    write_from(executor, vault, did, changes, check, random).await
}

async fn write_from<R: ExecutorRpc>(
    executor: &ViaExecutor<R>,
    vault: &dyn Vault,
    did: &str,
    changes: &[Change],
    check: Precondition<'_>,
    random: &dyn Random,
) -> Result<u64, ClientError> {
    for _ in 0..MAX_WRITES {
        let chain = chain_of(executor, did).await?;
        // The record the next version builds on (`None` before the first write).
        let (version, base, recovery, key_id) = match read_at(executor, vault, did, &chain).await? {
            Newest::Opened { opened, key_id } => (
                opened.version + 1,
                Some(opened.record),
                opened.recovery,
                key_id,
            ),
            Newest::Distrusted {
                version,
                recovery,
                key_id,
                ..
            } => {
                let mut own = PrivateRecord::default();
                own.devices.insert(key_id.clone(), generic_entry(&key_id));
                (version + 1, Some(own), recovery, key_id)
            }
            Newest::Missing => {
                let key_id = executor.status().await?.key_id.ok_or_else(|| {
                    ClientError::Protocol("the executor's device key is in no log".into())
                })?;
                (1, None, None, key_id)
            }
        };
        check(base.as_ref(), &chain)?;
        let mut record = base.unwrap_or_default();
        merge(&mut record, &chain, changes);
        // A `holdsMaster` for a device the record does not list would be a silent no-op that
        // its caller reports as done: refuse it instead.
        if let Some(missing) = changes.iter().find_map(|change| match change {
            Change::HoldsMaster { key_id, .. } if !record.devices.contains_key(key_id) => {
                Some(key_id.clone())
            }
            _ => None,
        }) {
            return Err(ClientError::NotListed(missing));
        }
        // The executor's device key signs it (`identity.recordPut` with an empty `sig`).
        let sealed = seal_unsigned(
            &chain,
            version,
            &record,
            recovery,
            key_id,
            &mut RandomRng(random),
        )?;
        match executor.record_put(&sealed).await {
            Ok(version) => {
                // A version this client wrote is one it read, for the high-water: a store
                // serving back an older one trips on it too.
                vault.record_seen(chain.id(), version)?;
                return Ok(version);
            }
            Err(e) if moved(&e) => continue,
            Err(e) => return Err(e.into()),
        }
    }
    Err(ClientError::RecordBusy)
}
