//! The private details record: device names, kinds, addresses, which devices hold the master
//! key, and pending revocations, kept beside the log and never in it (spec section 17).
//!
//! A holder entry names its master key's index and the physical vault that keeps it
//! ([`VaultId`]). Copies are vaults: two device keys on one shared vault are one copy, so the
//! only-copy check counts distinct vault ids, and a `true` without a vault id proves no copy.
//!
//! A [`PrivateRecord`] is encrypted with XChaCha20-Poly1305 under a fresh 32-byte record key
//! for every version, whose hash the envelope names (`keyHash`), so every reader of one envelope
//! opens it with the same key; the record key is sealed with HPKE to the `enc` key of every valid device
//! key of the log without the bot mark, and to the recovery key the words derive, when the
//! record has one ([`seal_record`]). A writer reads the `enc` keys from the log, so it wraps to
//! every device even with no copy of the old record. A later version is not sealed to a device
//! key the log has revoked. It is still sealed to the recovery key when one counts.
//!
//! The writer signs the whole envelope ([`envelope_signing_bytes`], domain
//! `coasys:private-record`) with its device key, or with the current master key for a
//! master-signed write; the envelope names the signer's key id. The store ([`check_sealed`])
//! verifies that signature against the identity's log at its head before it keeps a write:
//! anyone can seal to the log's public keys, only the identity's keys can sign. The store keeps
//! only the [`SealedRecord`] and checks its shape, its signature and that it is wrapped to
//! exactly the log's readers.
//!
//! When it accepts a write the store signs a [`RecordReceipt`] with its head key (domain
//! `coasys:record-receipt`): `{scid, version, envelope, seq, kelHash, time, store}`, where
//! `envelope` is the hash of the signed envelope ([`envelope_hash`]), `seq` and `kelHash` the log's
//! head and `time` the store's clock when it accepted it.
//! It keeps the receipt beside the record and returns it with every read. A reader
//! ([`open_record`]) checks the receipt against the store keys it trusts for heads and that its
//! own log holds `kelHash` at `seq`, then the
//! envelope's signature against the log at the receipt's `seq`, not at its head: a record a
//! device wrote before its revocation, or the old master before a rotation, still opens for its
//! readers. A revoke with a `since` at or before the receipt's `time` takes that back: the record
//! does not open (spec rule K17). A new write still needs a writer valid at the head, so a revoked
//! key cannot backdate one: the store names the seq and refuses its write.
//!
//! A recovery key counts only with an attestation by the log's current master
//! ([`RecoveryAttestation`], domain `coasys:recovery-key`): only the master key's holder installs
//! or replaces it, a device writer copies it with its attestation ([`recovery_of`]), and the
//! store refuses a write whose recovery key the current master has not attested.
//!
//! The guardians key (key log format 2) is the recovery key's twin: the record is also sealed
//! to a key whose secret exists only as Shamir shares held by the guardians
//! ([`crate::guardian_shares`]), so a threshold of them can open the record after a social
//! recovery. It uses the same [`RecoveryAttestation`] under its own domain
//! (`coasys:guardians-key`) and counter ([`Seen::guardian_attestations`]), so an attestation of
//! one key never counts for the other, and every rule above holds for it ([`guardians_key_of`]).
//! A record without a guardians key has the same bytes as before.
//!
//! The store picks the `seq` it signs, and every version is a whole envelope it can serve back. So
//! a reader keeps one [`Seen`] per identity and passes it to [`open_record`] (or
//! [`decrypt_record`], for a record key unwrapped elsewhere): the highest version
//! and receipt `seq` it has accepted (from a read, or from the receipt of its own write), the
//! highest attestation counter `n` per master key, and the highest holder fact counter `n` per
//! device key. It refuses a lower version, a lower `n` of either kind, and a writer the log's
//! head no longer lets write under a receipt `seq` below the accepted one. A reader with no mark
//! yet has only the receipt's word. This module keeps no state.
//!
//! After a rotation the master's holder attests the recovery key again with the new master and
//! rewrites the record promptly: until then the stored record still opens, but its recovery
//! key no longer counts ([`recovery_of`]).
//!
//! Any device without the bot mark can write the whole record, so an entry's fields are what the
//! last writer said. Whether a device keeps the master key is also that device's own word, signed
//! with its device key and, as proof that it has the key, with the master it names
//! ([`HolderFact`], domain `coasys:holder-fact`): [`held_master`] reads it, so another writer
//! cannot make a device look like a holder, and nor can a device key without the master. The
//! fact names the vault of the copy, so another writer cannot move it to another vault either.
//! Each fact of a device takes a higher `n`, so a reader that saw a newer one refuses a writer
//! that puts an older one back.
//!
//! Pure functions: no I/O, no clock, and the caller's RNG for the record key and the nonce.

use std::collections::BTreeMap;

use ad4m_hash_chain::{canonical_json, decode_proof_value, Multikey};
use chacha20poly1305::aead::{Aead, KeyInit, Payload};
use chacha20poly1305::{XChaCha20Poly1305, XNonce};
#[cfg(feature = "build")]
use rand_core::{CryptoRng, RngCore};
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use serde_json::{json, Value};
use zeroize::Zeroizing;

#[cfg(feature = "build")]
use crate::domain::WipedJson;
use crate::domain::{signing_bytes, verify_signed};
use crate::keys::{is_usable_x25519_multikey, is_x25519_multikey, X25519Secret};
use crate::link::life_may_keep_master;
use crate::seal::{self, b64};
use crate::{Head, KelChain, KeyId, KeyState};

/// The `info` label of a wrapped record key: `"coasys:record" ‖ 0x00 ‖ scid`.
pub const RECORD_LABEL: &str = "coasys:record";
/// The signing domain of a record envelope.
pub const RECORD_DOMAIN: &str = "coasys:private-record";
/// The signing domain of a recovery key's attestation by the current master.
pub const RECOVERY_DOMAIN: &str = "coasys:recovery-key";
/// The signing domain of the store's receipt for a record write it accepted.
pub const RECEIPT_DOMAIN: &str = "coasys:record-receipt";
/// The signing domain of a device's own [`HolderFact`].
pub const HOLDER_FACT_DOMAIN: &str = "coasys:holder-fact";
/// The signing domain of a guardians key's attestation by the current master.
pub const GUARDIANS_KEY_DOMAIN: &str = "coasys:guardians-key";
/// The entry of `wrapped` for the recovery key.
pub const RECOVERY_ENTRY: &str = "recovery";
/// The entry of `wrapped` for the guardians key: the key whose secret the guardians hold in
/// shares ([`crate::guardian_shares`]), so a threshold of them can open the record after a
/// recovery.
pub const GUARDIANS_ENTRY: &str = "guardians";
/// Bytes of the record key.
pub const RECORD_KEY_LEN: usize = 32;
/// Bytes of the XChaCha20-Poly1305 nonce.
pub const NONCE_LEN: usize = 24;
/// Bytes of the XChaCha20-Poly1305 tag at the end of the ciphertext.
const AEAD_TAG_LEN: usize = 16;

/// What the store keeps: the record encrypted, and its key wrapped to each reader.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct SealedRecord {
    /// Rises by one with each write; the store refuses any other than the stored version plus
    /// one.
    pub version: u64,
    /// Key id (`"d3"`) or `"recovery"` → the record key sealed to that key.
    pub wrapped: BTreeMap<String, String>,
    /// The sha2-256 multihash of the record key, base58btc (`Qm…`): a reader refuses a wrap that
    /// holds another key, so a writer cannot give readers different plaintext under one envelope.
    pub key_hash: ad4m_hash_chain::Hash,
    /// The X25519 public key the words derive (`words::recovery_secret`); `None` for a record
    /// without one. It counts only with `recovery_attestation` by the current master
    /// ([`recovery_of`]).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub recovery_key: Option<Multikey>,
    /// The current master's attestation of `recovery_key`; present exactly when it is.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub recovery_attestation: Option<RecoveryAttestation>,
    /// The X25519 public key of the guardians key, made at guardian setup; `None` for a record
    /// without one. It counts only with `guardians_attestation` by the current master
    /// ([`guardians_key_of`]), as the recovery key does.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub guardians_key: Option<Multikey>,
    /// The current master's attestation of `guardians_key` (domain `coasys:guardians-key`);
    /// present exactly when it is.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub guardians_attestation: Option<RecoveryAttestation>,
    /// 24 bytes, base58btc.
    pub nonce: String,
    /// base64url of XChaCha20-Poly1305(recordKey, nonce, JCS(PrivateRecord), aad = [`record_aad`]).
    pub ciphertext: String,
    /// The writer's key id: a device key without the bot mark valid at the head when the store
    /// accepted the write (`"d3"`), or the master key current then (`"m0"`).
    pub signer: KeyId,
    /// That key over [`envelope_signing_bytes`], base58btc (`z…`).
    pub sig: String,
}

/// A master key's word that `recoveryKey` is the identity's recovery key: `sig` is master
/// `keyId` over `signing_bytes("coasys:recovery-key", {scid, recoveryKey, keyId, n})`. The
/// guardians key takes the same form with the domain `coasys:guardians-key` and the member
/// `guardiansKey` ([`SpecialKey`]): one shape for both, since the two differ only in which
/// entry they name, and the domain keeps one from passing as the other. Only the
/// holder of the master key (who holds the words the recovery key comes from) can install or
/// replace a recovery key; a device writer copies the attestation unchanged. It counts while
/// `keyId` is the log's current master: after a rotation the new master attests again, and
/// until it does a device writer drops the recovery key ([`recovery_of`]). Each new attestation
/// by one master takes a higher `n`, and a reader refuses one lower than it has seen ([`Seen`]).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct RecoveryAttestation {
    /// The master key's id (`"m0"`).
    pub key_id: KeyId,
    /// 1 for the master's first attestation, then one more for each new one.
    pub n: u64,
    /// base58btc (`z…`).
    pub sig: String,
}

/// What a reader has accepted of one identity's record. It keeps this between reads and passes it
/// to [`open_record`] or [`decrypt_record`], which refuse what is older and raise the marks when
/// a record opens; a writer raises them to [`Seen::of`] its write once the receipt for it holds.
/// The default has seen nothing.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Seen {
    /// The highest record version.
    pub version: u64,
    /// The highest receipt `seq`.
    pub seq: u64,
    /// Master key id → the highest attestation counter `n` of that master.
    pub attestations: BTreeMap<KeyId, u64>,
    /// Master key id → the highest counter `n` of that master's attestation of a guardians key.
    #[serde(default)]
    pub guardian_attestations: BTreeMap<KeyId, u64>,
    /// Device key id → the highest counter `n` of a verified [`HolderFact`] of that device.
    pub holder_facts: BTreeMap<KeyId, u64>,
}

impl Seen {
    /// The marks of the envelope `sealed` that the store accepted with `receipt`: its version,
    /// the receipt's `seq` and its attestation's `n`, with no holder fact ([`Seen::of_facts`]:
    /// those are encrypted). The caller has checked that `receipt` holds for `sealed`
    /// ([`verify_receipt`]): a read raises its marks to these once the record opens, a writer
    /// once the receipt for its write holds.
    pub fn of(sealed: &SealedRecord, receipt: &RecordReceipt) -> Self {
        Seen {
            version: sealed.version,
            seq: receipt.seq,
            attestations: sealed
                .recovery_attestation
                .iter()
                .map(|a| (a.key_id.clone(), a.n))
                .collect(),
            guardian_attestations: sealed
                .guardians_attestation
                .iter()
                .map(|a| (a.key_id.clone(), a.n))
                .collect(),
            holder_facts: BTreeMap::new(),
        }
    }

    /// The marks the holder facts of `record` carry: the `n` of each fact that the device it is
    /// about signed, with a key valid at `chain`'s head. Any other fact raises nothing.
    pub fn of_facts(record: &PrivateRecord, chain: &KelChain) -> Self {
        Seen {
            holder_facts: record
                .devices
                .iter()
                .filter_map(|(id, entry)| Some((id.clone(), own_fact(chain, id, entry)?.n)))
                .collect(),
            ..Seen::default()
        }
    }

    /// Raises every mark to `other`'s where that is higher. No mark falls.
    pub fn raise(&mut self, other: &Seen) {
        self.version = self.version.max(other.version);
        self.seq = self.seq.max(other.seq);
        for (marks, others) in [
            (&mut self.attestations, &other.attestations),
            (
                &mut self.guardian_attestations,
                &other.guardian_attestations,
            ),
            (&mut self.holder_facts, &other.holder_facts),
        ] {
            for (key, &n) in others {
                let mark = marks.entry(key.clone()).or_default();
                *mark = (*mark).max(n);
            }
        }
    }

    /// Refuses `sealed`, stored with `receipt`, when it is older than what these marks hold: a
    /// lower version is [`RecordError::Rollback`]; a writer that the log's head no longer lets
    /// write (revoked, unlinked, replaced, or a rotated master) under a receipt `seq` below the
    /// accepted one is [`RecordError::Backdated`]; an attestation with a lower `n` than the one
    /// seen of its master is [`RecordError::StaleAttestation`]. It checks nothing else:
    /// [`verify_receipt`] says whether the receipt holds, and [`Seen::check_facts`] checks the
    /// holder facts, which only the opened record shows.
    pub fn check(
        &self,
        sealed: &SealedRecord,
        receipt: &RecordReceipt,
        chain: &KelChain,
    ) -> Result<(), RecordError> {
        if sealed.version < self.version {
            return Err(RecordError::Rollback {
                version: sealed.version,
                min: self.version,
            });
        }
        if receipt.seq < self.seq && writer_at(&sealed.signer, chain, chain.head().seq).is_err() {
            return Err(RecordError::Backdated {
                signer: sealed.signer.clone(),
                seq: receipt.seq,
                min: self.seq,
            });
        }
        for (attestation, marks) in [
            (&sealed.recovery_attestation, &self.attestations),
            (&sealed.guardians_attestation, &self.guardian_attestations),
        ] {
            if let Some(a) = attestation {
                if let Some(&min) = marks.get(&a.key_id).filter(|&&min| a.n < min) {
                    return Err(RecordError::StaleAttestation { n: a.n, min });
                }
            }
        }
        Ok(())
    }

    /// Refuses `record`, opened under `chain`, when an entry carries a holder fact its device
    /// signed with a lower `n` than the one seen of that device
    /// ([`RecordError::StaleHolderFact`]). An entry with no fact, or with one its device did not
    /// sign, passes: it says nothing ([`held_master`]).
    pub fn check_facts(&self, record: &PrivateRecord, chain: &KelChain) -> Result<(), RecordError> {
        for (key_id, n) in Seen::of_facts(record, chain).holder_facts {
            if let Some(&min) = self.holder_facts.get(&key_id).filter(|&&min| n < min) {
                return Err(RecordError::StaleHolderFact { key_id, n, min });
            }
        }
        Ok(())
    }
}

/// The store's word that it accepted the envelope whose hash is `envelope` as `version` of the
/// record of `scid` when the log's head was the event `kelHash` at `seq` and its clock read
/// `time`: `sig` is the store's head key (`store`, its `did:key`) over
/// `signing_bytes("coasys:record-receipt", {scid, version, envelope, seq, kelHash, time, store})`.
/// A reader trusts the store key as it trusts it for signed heads, checks that its own log holds
/// `kelHash` at `seq`, and checks the writer against the log there ([`verify_receipt`]).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct RecordReceipt {
    pub scid: String,
    pub version: u64,
    /// [`envelope_hash`] of the record: a sha2-256 multihash, base58btc (`Qm…`).
    pub envelope: ad4m_hash_chain::Hash,
    /// The log's head seq when the store accepted the write.
    pub seq: u64,
    /// The hash of the log's event at `seq`: a sha2-256 multihash, base58btc (`Qm…`).
    pub kel_hash: ad4m_hash_chain::Hash,
    /// The store's clock when it accepted the write, unix seconds.
    pub time: u64,
    /// The store key's `did:key`.
    pub store: String,
    /// base58btc (`z…`).
    pub sig: String,
}

impl RecordReceipt {
    /// The receipt for `sealed` of identity `scid` at the log head `at` and the store time `time`
    /// by the store `store` (a `did:key`), not yet signed: `sig` is empty. The store signs
    /// [`RecordReceipt::signing_bytes`].
    pub fn unsigned(
        scid: &str,
        sealed: &SealedRecord,
        at: &Head,
        time: u64,
        store: &str,
    ) -> Result<Self, RecordError> {
        Ok(RecordReceipt {
            scid: scid.to_string(),
            version: sealed.version,
            envelope: envelope_hash(scid, sealed)?,
            seq: at.seq,
            kel_hash: at.hash.clone(),
            time,
            store: store.to_string(),
            sig: String::new(),
        })
    }

    fn statement(&self) -> Value {
        json!({
            "scid": self.scid,
            "version": self.version,
            "envelope": self.envelope,
            "seq": self.seq,
            "kelHash": self.kel_hash,
            "time": self.time,
            "store": self.store,
        })
    }

    /// The bytes the store key signs: `signing_bytes("coasys:record-receipt", {scid, version,
    /// envelope, seq, kelHash, time, store})`.
    pub fn signing_bytes(&self) -> Result<Vec<u8>, RecordError> {
        signing_bytes(RECEIPT_DOMAIN, &self.statement()).map_err(|e| malformed(e.to_string()))
    }
}

/// A recovery key, or a guardians key, with its attestation, as a writer passes it to
/// [`seal_record`].
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Recovery {
    pub key: Multikey,
    pub attestation: RecoveryAttestation,
}

/// Which of the two entries beside the device keys a master-attested key is: the recovery key
/// the words derive, or the guardians key whose secret the guardians hold in shares.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SpecialKey {
    Recovery,
    Guardians,
}

impl SpecialKey {
    /// The signing domain of the attestation.
    pub fn domain(self) -> &'static str {
        match self {
            SpecialKey::Recovery => RECOVERY_DOMAIN,
            SpecialKey::Guardians => GUARDIANS_KEY_DOMAIN,
        }
    }

    /// The member of the attested value, and of the envelope, that holds the key.
    fn member(self) -> &'static str {
        match self {
            SpecialKey::Recovery => "recoveryKey",
            SpecialKey::Guardians => "guardiansKey",
        }
    }

    /// The entry of `wrapped` for the key.
    pub fn entry(self) -> &'static str {
        match self {
            SpecialKey::Recovery => RECOVERY_ENTRY,
            SpecialKey::Guardians => GUARDIANS_ENTRY,
        }
    }
}

/// The master-attested keys a writer passes to [`seal_record`]: the recovery key and the
/// guardians key, each with its attestation, or none. A device writer passes both as
/// [`recovery_of`] and [`guardians_key_of`] answered for the record it read.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Specials {
    pub recovery: Option<Recovery>,
    pub guardians: Option<Recovery>,
}

impl From<Option<Recovery>> for Specials {
    fn from(recovery: Option<Recovery>) -> Self {
        Specials {
            recovery,
            guardians: None,
        }
    }
}

/// Who wrote a record whose signature verified ([`verify_envelope`]).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Writer {
    /// A device key without the bot mark, valid at the head.
    Device(KeyId),
    /// The log's current master key.
    Master(KeyId),
}

/// The record's plaintext. It holds no person setting: settings stay per executor.
#[derive(Clone, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct PrivateRecord {
    pub devices: BTreeMap<KeyId, DeviceEntry>,
    /// When the person last confirmed the 12 words.
    #[serde(default)]
    pub words_checked_at: Option<u64>,
    /// A revocation that no reachable master key could sign yet.
    #[serde(default)]
    pub pending_revocations: Vec<PendingRevocation>,
    /// Reserved; empty.
    #[serde(default)]
    pub safeguards: serde_json::Map<String, serde_json::Value>,
    /// The relationship credentials this person made, each as both ends signed it
    /// ([`crate::vrc::Vrc`]), no two with one `id`. A reader checks one against both logs
    /// ([`crate::vrc::check_vrc`]) before it counts it. Left out of the JSON while empty.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub credentials: Vec<crate::vrc::Vrc>,
    /// The shares of other identities' guardians keys that this identity holds as a guardian
    /// (spec: social recovery). Left out of the JSON while empty, so a record written before
    /// them parses.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub guardian_shares: Vec<crate::guardian_shares::HeldShare>,
}

/// One device of the record.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct DeviceEntry {
    /// "MacBook Pro": from the claim's hint, editable.
    pub name: String,
    pub kind: DeviceKind,
    /// For an executor: where it runs.
    #[serde(default)]
    pub place: Option<Place>,
    /// `wss://` or `https://` of an executor that has one.
    #[serde(default)]
    pub address: Option<String>,
    pub runs_executor: bool,
    pub holds_master: HoldsMaster,
    /// With `holdsMaster: true`: the index *n* of the master key the device holds, written by
    /// the device when its vault keeps that key. Absent (an older entry, or a `true` written
    /// without it) is unknown: no proof that the device holds the current master key.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub master_index: Option<u32>,
    /// With `holdsMaster: true`: the id of the physical vault that keeps the copy
    /// ([`VaultId`]), written by the device together with `masterIndex`. Several device keys
    /// can use one vault (two apps on one computer), so two entries can name one copy. The
    /// only-copy check counts distinct vault ids, never entries. Any record writer can write this
    /// field, so the check believes it only where the device's own fact names the same id
    /// ([`HolderFact::vault`]). A `true` without a vault id proves no copy, as a `true` without
    /// `masterIndex`. Absent with `false` and `"offered"`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub vault: Option<VaultId>,
    /// For an executor: who operates it, as a bare did:scid, when known. A record with anything
    /// else here is not sealed and does not open.
    #[serde(default)]
    pub operator: Option<String>,
    /// The device's own signed word on whether it keeps the master key; only [`held_master`]
    /// reads it. Absent until the device writes it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub holder_fact: Option<HolderFact>,
}

/// A device's own word on whether it keeps the master key of identity `scid`: `sig` is device
/// `keyId` over `signing_bytes("coasys:holder-fact", {scid, keyId, holdsMaster, masterIndex, vault,
/// n})`, and `masterSig` is master `masterIndex` over the same bytes. The device key alone does not
/// show that the device has that master (it keeps signing after the master is removed), so a fact
/// without a valid `masterSig` keeps no master ([`held_master`]). The device writes it into its
/// entry when what it keeps changes; other writers copy it. Each new fact of a device takes a
/// higher `n`, and a reader refuses one lower than it has seen ([`Seen::check_facts`]).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct HolderFact {
    pub scid: String,
    pub key_id: KeyId,
    pub holds_master: bool,
    /// With `holdsMaster: true`: the index *n* of the master key the device keeps.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub master_index: Option<u32>,
    /// With `holdsMaster: true`: the id of the vault that keeps the copy, so that no other
    /// writer can make one vault count as two.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub vault: Option<VaultId>,
    /// The counter of this device's facts: each new one takes a higher `n`.
    pub n: u64,
    /// The device key's signature, base58btc (`z…`).
    pub sig: String,
    /// With `holdsMaster: true`: the signature of master `masterIndex`, base58btc (`z…`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub master_sig: Option<String>,
}

impl HolderFact {
    /// The fact number `n` of device `key_id` of identity `scid`: it keeps the master of index
    /// `kept.0` in the vault `kept.1` (`None`: keeps none). Not yet signed: `sig` is empty and
    /// there is no `masterSig`. The device key signs [`HolderFact::signing_bytes`], and so does
    /// master `kept.0` ([`HolderFact::prove`]).
    pub fn unsigned(scid: &str, key_id: &str, kept: Option<(u32, VaultId)>, n: u64) -> Self {
        HolderFact {
            scid: scid.to_string(),
            key_id: key_id.to_string(),
            holds_master: kept.is_some(),
            master_index: kept.map(|(index, _)| index),
            vault: kept.map(|(_, vault)| vault),
            n,
            sig: String::new(),
            master_sig: None,
        }
    }

    /// Sets `masterSig`: `master`, the key at `masterIndex`, signs the fact.
    #[cfg(feature = "build")]
    pub fn prove(&mut self, master: &dyn crate::build::Signer) -> Result<(), RecordError> {
        let sig = master.sign(&self.signing_bytes()?);
        self.master_sig = Some(ad4m_hash_chain::encode_proof_value(&sig));
        Ok(())
    }

    /// The bytes the device key and the named master sign: `signing_bytes("coasys:holder-fact",
    /// {scid, keyId, holdsMaster, masterIndex, vault, n})`, `masterIndex` and `vault` left out
    /// when the device keeps none.
    pub fn signing_bytes(&self) -> Result<Vec<u8>, RecordError> {
        signing_bytes(HOLDER_FACT_DOMAIN, &self.statement()).map_err(|e| malformed(e.to_string()))
    }

    fn statement(&self) -> Value {
        let mut statement = json!({
            "scid": self.scid,
            "keyId": self.key_id,
            "holdsMaster": self.holds_master,
            "n": self.n,
        });
        if let Some(index) = self.master_index {
            statement["masterIndex"] = json!(index);
        }
        if let Some(vault) = self.vault {
            statement["vault"] = json!(vault);
        }
        statement
    }
}

/// The counter of the next holder fact of device `key_id`, one above `highest`, the highest `n`
/// the signer knows of it. [`RecordError::HolderFactExhausted`] when that passes
/// [`ad4m_hash_chain::MAX_SAFE_INTEGER`], the largest integer the signed bytes hold: a fact
/// above it has none, so no reader counts it ([`own_fact`]).
pub fn next_fact_n(key_id: &str, highest: u64) -> Result<u64, RecordError> {
    highest
        .checked_add(1)
        .filter(|&n| n <= ad4m_hash_chain::MAX_SAFE_INTEGER)
        .ok_or_else(|| RecordError::HolderFactExhausted {
            key_id: key_id.to_string(),
        })
}

/// The fact in the `entry` of device `key_id` that this device signed: it names this identity
/// and this key id, and its signature is that of the device key, valid at `chain`'s head and
/// of a kind that may keep a master key ([`life_may_keep_master`]: no bot's, no sign-in key's). A fact another key signed, or none, is no word of the device.
pub fn own_fact<'a>(
    chain: &KelChain,
    key_id: &str,
    entry: &'a DeviceEntry,
) -> Option<&'a HolderFact> {
    let fact = entry.holder_fact.as_ref()?;
    let state = chain.state();
    let head = chain.head().seq;
    let device = state.keys.get(key_id)?;
    if fact.scid != *chain.id()
        || fact.key_id != key_id
        || !life_may_keep_master(device.life())
        || !state.key_valid_at(key_id, head)
    {
        return None;
    }
    let sig = decode_proof_value(&fact.sig)?;
    verify_signed(HOLDER_FACT_DOMAIN, &fact.statement(), &device.sign, &sig).then_some(fact)
}

/// Whether the record still says that device `key_id` of `chain` keeps a master key: its
/// `entry` says `holdsMaster: true`, or says `false` beside the device's own fact
/// ([`own_fact`]) that it keeps one. A device whose vault keeps none corrects both.
pub fn claims_master(chain: &KelChain, key_id: &str, entry: &DeviceEntry) -> bool {
    match entry.holds_master {
        HoldsMaster::Yes => true,
        HoldsMaster::No => own_fact(chain, key_id, entry).is_some_and(|fact| fact.holds_master),
        HoldsMaster::Offered => false,
    }
}

/// The index of the master key that device `key_id` of `chain` keeps, by the fact in its
/// `entry`. `None` unless the device signed that fact ([`own_fact`]), it says
/// `holdsMaster: true` and names a master the log lists, and that master signed it too
/// (`masterSig`): the device had the key when the fact was made.
pub fn held_master(chain: &KelChain, key_id: &str, entry: &DeviceEntry) -> Option<u32> {
    let fact = own_fact(chain, key_id, entry)?;
    let index = fact.master_index.filter(|_| fact.holds_master)?;
    let master = chain.state().masters.get(usize::try_from(index).ok()?)?;
    let proof = decode_proof_value(fact.master_sig.as_deref()?)?;
    verify_signed(HOLDER_FACT_DOMAIN, &fact.statement(), &master.sign, &proof).then_some(index)
}

/// The id of one physical vault for one identity: 16 random bytes that the vault draws the
/// first time it is asked for that identity and keeps. Every device key that uses the vault
/// gets the same id for the same identity; two identities on one vault get two unrelated ids,
/// so the record of one identity never links it to another. Not secret. Wire: base58btc of
/// the 16 bytes, no multibase prefix.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct VaultId(pub [u8; 16]);

impl std::fmt::Display for VaultId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&bs58::encode(self.0).into_string())
    }
}

impl std::str::FromStr for VaultId {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let bytes = bs58::decode(s)
            .into_vec()
            .map_err(|e| format!("a vault id is base58btc: {e}"))?;
        let bytes: [u8; 16] = bytes
            .try_into()
            .map_err(|b: Vec<u8>| format!("a vault id is 16 bytes, not {}", b.len()))?;
        Ok(VaultId(bytes))
    }
}

impl Serialize for VaultId {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        s.serialize_str(&self.to_string())
    }
}

impl<'de> Deserialize<'de> for VaultId {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        String::deserialize(d)?
            .parse()
            .map_err(serde::de::Error::custom)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum DeviceKind {
    DesktopApp,
    PhoneApp,
    Browser,
    Server,
    CommunityHost,
    CoasysCloud,
    Bot,
}

/// Where an executor runs; the same words as [`DeviceKind`].
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum Place {
    Computer,
    Server,
    CommunityHost,
    CoasysCloud,
}

/// Whether a device holds the master key. Wire: `false`, `"offered"`, `true`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum HoldsMaster {
    No,
    /// A master key waits sealed in the device's inbox.
    Offered,
    Yes,
}

impl Serialize for HoldsMaster {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        match self {
            HoldsMaster::No => s.serialize_bool(false),
            HoldsMaster::Offered => s.serialize_str("offered"),
            HoldsMaster::Yes => s.serialize_bool(true),
        }
    }
}

impl<'de> Deserialize<'de> for HoldsMaster {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        #[derive(Deserialize)]
        #[serde(untagged)]
        enum Wire {
            Flag(bool),
            Word(String),
        }
        match Wire::deserialize(d)? {
            Wire::Flag(false) => Ok(HoldsMaster::No),
            Wire::Flag(true) => Ok(HoldsMaster::Yes),
            Wire::Word(w) if w == "offered" => Ok(HoldsMaster::Offered),
            Wire::Word(w) => Err(serde::de::Error::custom(format!(
                "holdsMaster is false, \"offered\" or true, not {w:?}"
            ))),
        }
    }
}

/// A revocation waiting for an app with the master key.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct PendingRevocation {
    pub key_id: KeyId,
    pub reason: RevocationReason,
    /// Unix seconds.
    pub at: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub enum RevocationReason {
    /// The person left a community host from an app without the master key.
    LeftHost,
    /// The account was deleted while no master key was reachable.
    AccountDeleted,
}

/// Why a record cannot be sealed, opened or stored.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum RecordError {
    #[error("malformed: {0}")]
    Malformed(String),
    #[error("the record does not open with this key")]
    Open,
    #[error("no wrapped record key for {0}")]
    NoEntry(String),
    #[error("the record is not wrapped to exactly the log's device keys: {0}")]
    Wrapped(String),
    #[error(
        "{0} is neither a device key without the bot mark nor the master key, valid at the seq that counts (the head for a write, the receipt's seq for a read)"
    )]
    Signer(String),
    /// The writer was valid at the receipt's seq, and a later revoke's `since` covers the
    /// receipt's time (spec rule K17).
    #[error("a revoke of {0} names a since at or before the time the store took its write")]
    Distrusted(KeyId),
    #[error("the store's receipt does not hold: {0}")]
    Receipt(String),
    #[error("the store's receipt names another event at seq {seq} than this log holds")]
    KelHash { seq: u64 },
    #[error("version {version} is older than version {min}, which was already read")]
    Rollback { version: u64, min: u64 },
    #[error(
        "{signer} no longer writes at the log's head, and the receipt's seq {seq} is below seq {min}, which was already accepted"
    )]
    Backdated { signer: KeyId, seq: u64, min: u64 },
    #[error("the recovery key's attestation {n} is older than attestation {min}, which was already seen")]
    StaleAttestation { n: u64, min: u64 },
    /// An entry carries a verified holder fact its device has since replaced.
    #[error("the holder fact {n} of {key_id} is older than fact {min}, which was already seen")]
    StaleHolderFact { key_id: KeyId, n: u64, min: u64 },
    /// A device's facts reached the highest counter ([`next_fact_n`]): none can follow.
    #[error(
        "the holder fact counter of {key_id} is at its highest value: no later fact can be signed"
    )]
    HolderFactExhausted { key_id: KeyId },
    #[error("the record's signature does not verify")]
    Signature,
    #[error("the recovery key is not attested by the current master: {0}")]
    Attestation(String),
    #[error(
        "the sealed record is {size} bytes with {readers} readers, above the {limit} a store takes: revoke devices that are no longer used",
        limit = crate::EVENT_MAX_BYTES
    )]
    TooLarge { size: usize, readers: usize },
}

impl RecordError {
    /// A short name for error bodies.
    pub fn name(&self) -> &'static str {
        match self {
            RecordError::Malformed(_) => "malformed",
            RecordError::Open => "open",
            RecordError::NoEntry(_) => "not-found",
            RecordError::Wrapped(_) => "wrapped",
            RecordError::Signer(_) | RecordError::Distrusted(_) => "signer",
            RecordError::Signature => "signature",
            RecordError::Attestation(_) => "attestation",
            RecordError::Receipt(_) => "receipt",
            RecordError::KelHash { .. } => "kel-hash",
            RecordError::Rollback { .. } => "rollback",
            RecordError::Backdated { .. } => "backdated",
            RecordError::StaleAttestation { .. } => "stale-attestation",
            RecordError::StaleHolderFact { .. } => "stale-holder-fact",
            RecordError::HolderFactExhausted { .. } => "holder-fact-exhausted",
            RecordError::TooLarge { .. } => "too-large",
        }
    }
}

fn malformed(what: impl Into<String>) -> RecordError {
    RecordError::Malformed(what.into())
}

/// Every [`DeviceEntry::operator`] is a bare did:scid: the record is long-lived and signed, so it
/// names an identity, never a DID URL that also says where to fetch it.
fn check_operators(record: &PrivateRecord) -> Result<(), RecordError> {
    match record.devices.iter().find(|(_, d)| {
        d.operator
            .as_deref()
            .is_some_and(|did| crate::scid_of(did).is_none())
    }) {
        Some((id, _)) => Err(malformed(format!(
            "the operator of {id} is not a bare did:scid"
        ))),
        None => Ok(()),
    }
}

/// The record ciphertext's AAD: `JCS({"scid": scid, "version": version, "recoveryKey":
/// recoveryKey or null, "keyHash": keyHash})`, so a ciphertext of one identity or version, or
/// under another recovery key or record key, does not pass as another. A version above 2^53 − 1
/// is malformed.
pub fn record_aad(
    scid: &str,
    version: u64,
    recovery_key: Option<&str>,
    key_hash: &str,
) -> Result<Vec<u8>, RecordError> {
    record_aad_with(scid, version, recovery_key, None, key_hash)
}

/// [`record_aad`] with the guardians key: `JCS({"scid", "version", "recoveryKey", "keyHash"})` and,
/// only when the record has a guardians key, `"guardiansKey"`, so a record with none has the AAD
/// it had before guardians keys.
pub fn record_aad_with(
    scid: &str,
    version: u64,
    recovery_key: Option<&str>,
    guardians_key: Option<&str>,
    key_hash: &str,
) -> Result<Vec<u8>, RecordError> {
    let mut value = json!({
        "scid": scid,
        "version": version,
        "recoveryKey": recovery_key,
        "keyHash": key_hash,
    });
    if let Some(key) = guardians_key {
        value["guardiansKey"] = Value::String(key.to_string());
    }
    canonical_json(&value)
        .map(String::into_bytes)
        .map_err(|_| malformed("version is not a safe integer"))
}

/// The value the writer signs for `sealed` of identity `scid`: every field of the envelope but
/// `sig`, an absent one as `null`.
fn envelope_value(scid: &str, sealed: &SealedRecord) -> Value {
    let mut value = json!({
        "scid": scid,
        "version": sealed.version,
        "wrapped": sealed.wrapped,
        "keyHash": sealed.key_hash,
        "recoveryKey": sealed.recovery_key,
        "recoveryAttestation": sealed.recovery_attestation.as_ref().map(|a| json!({
            "keyId": a.key_id,
            "n": a.n,
            "sig": a.sig,
        })),
        "nonce": sealed.nonce,
        "ciphertext": sealed.ciphertext,
        "signer": sealed.signer,
    });
    // Present only when set, so the envelope of a record with no guardians key signs as it did
    // before guardians keys.
    if let (Some(key), Some(a)) = (&sealed.guardians_key, &sealed.guardians_attestation) {
        value["guardiansKey"] = Value::String(key.clone());
        value["guardiansAttestation"] = json!({ "keyId": a.key_id, "n": a.n, "sig": a.sig });
    }
    value
}

/// The bytes the writer signs: `signing_bytes("coasys:private-record", {scid, version, wrapped,
/// keyHash, recoveryKey, recoveryAttestation, nonce, ciphertext, signer})`, an absent `recoveryKey` or
/// `recoveryAttestation` as `null`.
pub fn envelope_signing_bytes(scid: &str, sealed: &SealedRecord) -> Result<Vec<u8>, RecordError> {
    signing_bytes(RECORD_DOMAIN, &envelope_value(scid, sealed))
        .map_err(|e| malformed(e.to_string()))
}

/// The writer of `sealed` when its signature verifies against `chain` at its head: `signer`
/// must name a device key without the bot mark valid at the head, or the current master, and
/// `sig` must be that key over [`envelope_signing_bytes`]. A key revoked, removed or rotated out
/// before the head no longer counts, nor does a bot key. This is the check of a new write; a
/// reader of a stored record checks the writer at the receipt's seq ([`verify_receipt`]).
pub fn verify_envelope(sealed: &SealedRecord, chain: &KelChain) -> Result<Writer, RecordError> {
    verify_envelope_at(sealed, chain, chain.head().seq)
}

/// [`verify_envelope`] against the log at `seq`: the writer must have been valid there.
fn verify_envelope_at(
    sealed: &SealedRecord,
    chain: &KelChain,
    seq: u64,
) -> Result<Writer, RecordError> {
    check_envelope_shape(sealed)?;
    let (writer, key) = writer_at(&sealed.signer, chain, seq)?;
    let sig = decode_proof_value(&sealed.sig).ok_or(RecordError::Signature)?;
    if !verify_signed(
        RECORD_DOMAIN,
        &envelope_value(chain.id(), sealed),
        key,
        &sig,
    ) {
        return Err(RecordError::Signature);
    }
    Ok(writer)
}

fn check_envelope_shape(sealed: &SealedRecord) -> Result<(), RecordError> {
    if sealed.version > ad4m_hash_chain::MAX_SAFE_INTEGER {
        return Err(malformed("version is not a safe integer"));
    }
    if sealed.recovery_key.is_some() != sealed.recovery_attestation.is_some() {
        return Err(malformed(
            "recoveryAttestation is present exactly when recoveryKey is",
        ));
    }
    if sealed.guardians_key.is_some() != sealed.guardians_attestation.is_some() {
        return Err(malformed(
            "guardiansAttestation is present exactly when guardiansKey is",
        ));
    }
    Ok(())
}

/// The hash a [`RecordReceipt`] names: the sha2-256 multihash of `JCS({scid, version, wrapped,
/// keyHash, recoveryKey, recoveryAttestation, nonce, ciphertext, signer, sig})`, the signed envelope
/// with its signature.
pub fn envelope_hash(
    scid: &str,
    sealed: &SealedRecord,
) -> Result<ad4m_hash_chain::Hash, RecordError> {
    let mut value = envelope_value(scid, sealed);
    value["sig"] = Value::String(sealed.sig.clone());
    let text = canonical_json(&value).map_err(|e| malformed(e.to_string()))?;
    Ok(ad4m_hash_chain::hash_bytes(text.as_bytes()))
}

/// The writer of a stored `sealed` that the store's `receipt` vouches for: `receipt` names this
/// identity, this version and this envelope ([`envelope_hash`]), is signed by a store key of
/// `stores` (the multikeys the reader trusts for signed heads), and names a seq the reader's
/// log has reached with the event `kelHash` there ([`RecordError::KelHash`] otherwise); and the
/// envelope's `signer` was a device key without the bot mark or the
/// master key valid at that seq, and signed it. A key revoked or rotated out after the seq still
/// counts for this record; one revoked at or before it does not, nor one whose revoke names a
/// `since` at or before the receipt's `time` (spec rule K17, [`RecordError::Distrusted`]).
pub fn verify_receipt(
    sealed: &SealedRecord,
    receipt: &RecordReceipt,
    chain: &KelChain,
    stores: &[Multikey],
) -> Result<Writer, RecordError> {
    check_envelope_shape(sealed)?;
    let scid = chain.id();
    if receipt.scid != *scid {
        return Err(RecordError::Receipt(format!(
            "it names {}, not {scid}",
            receipt.scid
        )));
    }
    if receipt.version != sealed.version {
        return Err(RecordError::Receipt(format!(
            "it names version {}, the record is version {}",
            receipt.version, sealed.version
        )));
    }
    if receipt.envelope != envelope_hash(scid, sealed)? {
        return Err(RecordError::Receipt("it names another envelope".into()));
    }
    let key = receipt
        .store
        .strip_prefix("did:key:")
        .filter(|k| stores.iter().any(|t| t == k))
        .ok_or_else(|| RecordError::Receipt(format!("{} is not a trusted store", receipt.store)))?;
    let sig = decode_proof_value(&receipt.sig)
        .ok_or_else(|| RecordError::Receipt("sig is not base58btc".into()))?;
    if !verify_signed(RECEIPT_DOMAIN, &receipt.statement(), key, &sig) {
        return Err(RecordError::Receipt(
            "the store's signature does not verify".into(),
        ));
    }
    let Some(kel_hash) = chain.hash_at(receipt.seq) else {
        return Err(RecordError::Receipt(format!(
            "it names seq {}, past this log's head {}: read the log first",
            receipt.seq,
            chain.head().seq
        )));
    };
    if *kel_hash != receipt.kel_hash {
        return Err(RecordError::KelHash { seq: receipt.seq });
    }
    let writer = verify_envelope_at(sealed, chain, receipt.seq)?;
    // `since` is in ms and the receipt's time in whole seconds: a `since` within that second
    // counts. A master key has none (it ends by `rotate`).
    if let Writer::Device(id) = &writer {
        let since = chain.state().keys.get(id).and_then(|r| r.revoked_since);
        if since.is_some_and(|since| since / 1000 <= receipt.time) {
            return Err(RecordError::Distrusted(id.clone()));
        }
    }
    Ok(writer)
}

/// The writer `signer` names and its signing key, when the log at `seq` lets it write: the
/// master key in force at `seq`, or a device key without the bot or the sign-in mark valid at `seq`. At the
/// head that is the current master or a device key valid at the head.
fn writer_at<'a>(
    signer: &str,
    chain: &'a KelChain,
    seq: u64,
) -> Result<(Writer, &'a Multikey), RecordError> {
    let state = chain.state();
    if let Some(m) = state
        .masters
        .iter()
        .find(|m| m.id == signer && state.key_valid_at(&m.id, seq))
    {
        return Ok((Writer::Master(m.id.clone()), &m.sign));
    }
    match state.keys.get(signer) {
        Some(r) if state.speaks_for_person(&r.id) && state.key_valid_at(&r.id, seq) => {
            Ok((Writer::Device(r.id.clone()), &r.sign))
        }
        _ => Err(RecordError::Signer(signer.to_string())),
    }
}

fn attestation_value(kind: SpecialKey, scid: &str, key: &str, key_id: &str, n: u64) -> Value {
    json!({ "scid": scid, kind.member(): key, "keyId": key_id, "n": n })
}

/// The bytes a master signs to attest `key` as the recovery key of `scid` with the counter `n`:
/// `signing_bytes("coasys:recovery-key", {scid, recoveryKey, keyId, n})`.
pub fn attestation_signing_bytes(
    scid: &str,
    key: &str,
    key_id: &str,
    n: u64,
) -> Result<Vec<u8>, RecordError> {
    special_signing_bytes(SpecialKey::Recovery, scid, key, key_id, n)
}

/// [`attestation_signing_bytes`] for `kind`: the guardians key signs
/// `signing_bytes("coasys:guardians-key", {scid, guardiansKey, keyId, n})`.
pub fn special_signing_bytes(
    kind: SpecialKey,
    scid: &str,
    key: &str,
    key_id: &str,
    n: u64,
) -> Result<Vec<u8>, RecordError> {
    signing_bytes(
        kind.domain(),
        &attestation_value(kind, scid, key, key_id, n),
    )
    .map_err(|e| malformed(e.to_string()))
}

/// Checks that `attestation` is the log's current master over `key` for the identity of
/// `chain`. An attestation by a rotated-out master no longer counts.
pub fn verify_attestation(
    key: &str,
    attestation: &RecoveryAttestation,
    chain: &KelChain,
) -> Result<(), RecordError> {
    verify_special(SpecialKey::Recovery, key, attestation, chain)
}

/// [`verify_attestation`] for `kind`.
pub fn verify_special(
    kind: SpecialKey,
    key: &str,
    attestation: &RecoveryAttestation,
    chain: &KelChain,
) -> Result<(), RecordError> {
    let master = chain
        .state()
        .current_master()
        .filter(|m| m.id == attestation.key_id)
        .ok_or_else(|| {
            RecordError::Attestation(format!(
                "{} is not the current master key",
                attestation.key_id
            ))
        })?;
    attestation_by(kind, key, attestation, chain.id(), &master.sign)
}

fn attestation_by(
    kind: SpecialKey,
    key: &str,
    attestation: &RecoveryAttestation,
    scid: &str,
    master: &Multikey,
) -> Result<(), RecordError> {
    let sig = decode_proof_value(&attestation.sig)
        .ok_or_else(|| RecordError::Attestation("sig is not base58btc".into()))?;
    if verify_signed(
        kind.domain(),
        &attestation_value(kind, scid, key, &attestation.key_id, attestation.n),
        master,
        &sig,
    ) {
        Ok(())
    } else {
        Err(RecordError::Attestation(format!(
            "{} did not sign this {}",
            attestation.key_id,
            match kind {
                SpecialKey::Recovery => "recovery key",
                SpecialKey::Guardians => "guardians key",
            }
        )))
    }
}

/// The envelope's attestation, if any, checked against the master it names, which must have
/// been the master in force at `seq` (the seq the store receipted the write against), as the
/// envelope's writer must: an honest store took the write only with the then-current master's
/// attestation, so a reader trusting the receipt alone refuses what that store would have. A
/// record receipted before a rotation still opens after it; whether its recovery key still
/// counts is [`recovery_of`].
fn check_attested_by_master_at(
    sealed: &SealedRecord,
    chain: &KelChain,
    seq: u64,
) -> Result<(), RecordError> {
    for (kind, key, attestation) in [
        (
            SpecialKey::Recovery,
            &sealed.recovery_key,
            &sealed.recovery_attestation,
        ),
        (
            SpecialKey::Guardians,
            &sealed.guardians_key,
            &sealed.guardians_attestation,
        ),
    ] {
        let (Some(key), Some(attestation)) = (key, attestation) else {
            continue;
        };
        let state = chain.state();
        let master = state
            .masters
            .iter()
            .find(|m| m.id == attestation.key_id)
            .ok_or_else(|| {
                RecordError::Attestation(format!("{} is not a master key", attestation.key_id))
            })?;
        if !state.key_valid_at(&attestation.key_id, seq) {
            return Err(RecordError::Attestation(format!(
                "{} was not the master key at seq {seq}, when the store took this record",
                attestation.key_id
            )));
        }
        attestation_by(kind, key, attestation, chain.id(), &master.sign)?;
    }
    Ok(())
}

/// The recovery key of `sealed` that counts: present only with a valid attestation by the log's
/// current master. A reader trusts only this, and a device writer passes it unchanged to
/// [`seal_record`]; `None` after a rotation until the new master attests again.
pub fn recovery_of(sealed: &SealedRecord, chain: &KelChain) -> Option<Recovery> {
    let key = sealed.recovery_key.clone()?;
    let attestation = sealed.recovery_attestation.clone()?;
    verify_attestation(&key, &attestation, chain).ok()?;
    Some(Recovery { key, attestation })
}

/// The guardians key of `sealed` that counts: present only with a valid attestation by the
/// log's current master, as [`recovery_of`] says of the recovery key.
pub fn guardians_key_of(sealed: &SealedRecord, chain: &KelChain) -> Option<Recovery> {
    let key = sealed.guardians_key.clone()?;
    let attestation = sealed.guardians_attestation.clone()?;
    verify_special(SpecialKey::Guardians, &key, &attestation, chain).ok()?;
    Some(Recovery { key, attestation })
}

/// Both keys of `sealed` that count, as a device writer passes them on to [`seal_record`].
pub fn specials_of(sealed: &SealedRecord, chain: &KelChain) -> Specials {
    Specials {
        recovery: recovery_of(sealed, chain),
        guardians: guardians_key_of(sealed, chain),
    }
}

/// The current master `master` attests `key` as the recovery key of the identity of `chain`. A
/// master-signed write installs or replaces the recovery key with this. Its counter is one more
/// than the highest `seen` holds for this master, 1 for none: the writer passes the marks of the
/// record it has just opened.
#[cfg(feature = "build")]
pub fn attest_recovery_key(
    chain: &KelChain,
    key: Multikey,
    seen: &Seen,
    master: &dyn crate::build::Signer,
) -> Result<Recovery, RecordError> {
    attest_special(SpecialKey::Recovery, chain, key, seen, master)
}

/// The current master `master` attests `key` as the guardians key of the identity of `chain`:
/// [`attest_recovery_key`] for the guardians entry, with its own counter.
#[cfg(feature = "build")]
pub fn attest_guardians_key(
    chain: &KelChain,
    key: Multikey,
    seen: &Seen,
    master: &dyn crate::build::Signer,
) -> Result<Recovery, RecordError> {
    attest_special(SpecialKey::Guardians, chain, key, seen, master)
}

#[cfg(feature = "build")]
fn attest_special(
    kind: SpecialKey,
    chain: &KelChain,
    key: Multikey,
    seen: &Seen,
    master: &dyn crate::build::Signer,
) -> Result<Recovery, RecordError> {
    if !is_usable_x25519_multikey(&key) {
        return Err(malformed(format!(
            "{} is a usable X25519 multikey",
            kind.member()
        )));
    }
    let signer = master.key();
    let key_id = chain
        .state()
        .current_master()
        .filter(|m| m.sign == signer)
        .map(|m| m.id.clone())
        .ok_or_else(|| {
            RecordError::Attestation(format!("{signer} is not the current master key"))
        })?;
    let marks = match kind {
        SpecialKey::Recovery => &seen.attestations,
        SpecialKey::Guardians => &seen.guardian_attestations,
    };
    let n = marks.get(&key_id).map_or(1, |n| n.saturating_add(1));
    let bytes = special_signing_bytes(kind, chain.id(), &key, &key_id, n)?;
    let attestation = RecoveryAttestation {
        key_id,
        n,
        sig: ad4m_hash_chain::encode_proof_value(&master.sign(&bytes)),
    };
    Ok(Recovery { key, attestation })
}

/// The store's receipt for `sealed` of identity `scid`, accepted at the log head `at` when the
/// store's clock read `time` (unix seconds), signed by the store's head key `store`. The store
/// calls it only for a write that passed [`check_sealed`] at that head.
#[cfg(feature = "build")]
pub fn sign_receipt(
    scid: &str,
    sealed: &SealedRecord,
    at: &Head,
    time: u64,
    store: &dyn crate::build::Signer,
) -> Result<RecordReceipt, RecordError> {
    let did = format!("did:key:{}", store.key());
    let mut receipt = RecordReceipt::unsigned(scid, sealed, at, time, &did)?;
    let bytes = receipt.signing_bytes()?;
    receipt.sig = ad4m_hash_chain::encode_proof_value(&store.sign(&bytes));
    Ok(receipt)
}

/// The `info` of a wrapped record key: `"coasys:record" ‖ 0x00 ‖ scid`.
pub fn wrap_info(scid: &str) -> Vec<u8> {
    seal::info(RECORD_LABEL, scid)
}

/// The keys a record of `state` is wrapped to: every device key valid at `head_seq` without the
/// bot mark (a linked browser reads the record, to list the devices, and never writes it), by key id with its `enc`, and `"recovery"` with `recovery_key` when there is one.
/// A bot has no inbox and reads no record.
pub fn readers(
    state: &KeyState,
    head_seq: u64,
    recovery_key: Option<&Multikey>,
    guardians_key: Option<&Multikey>,
) -> BTreeMap<String, Multikey> {
    let mut out: BTreeMap<String, Multikey> = state
        .keys
        .values()
        .filter(|r| !r.bot && state.key_valid_at(&r.id, head_seq))
        .filter_map(|r| r.enc.clone().map(|enc| (r.id.clone(), enc)))
        .collect();
    if let Some(key) = recovery_key {
        out.insert(RECOVERY_ENTRY.to_string(), key.clone());
    }
    if let Some(key) = guardians_key {
        out.insert(GUARDIANS_ENTRY.to_string(), key.clone());
    }
    out
}

/// [`readers`] of a log a record may be written for: at least one reader, and no reader's key,
/// the recovery key among them, that is also the `enc` of another key the log ever held. A wrap
/// goes to a key, not to a key id, so a revoked, unlinked or bot key that holds the secret would
/// still open the next version. The log admits no `enc` twice (`DuplicateKey`), so two device
/// keys share one only in a log stored before that rule; the recovery key is no key of the log,
/// so this is its only check. Comparing the texts compares the keys: `decode_x25519_multikey`
/// takes one text per key.
fn writable_readers(
    state: &KeyState,
    head_seq: u64,
    recovery_key: Option<&Multikey>,
    guardians_key: Option<&Multikey>,
) -> Result<BTreeMap<String, Multikey>, RecordError> {
    let out = readers(state, head_seq, recovery_key, guardians_key);
    if out.is_empty() {
        return Err(RecordError::Wrapped(
            "the log has no reader: no standing device key and no recovery key".into(),
        ));
    }
    // Every enc the log holds, in one pass: the store runs this under its database lock.
    let mut holders: BTreeMap<&Multikey, Vec<&KeyId>> = BTreeMap::new();
    for key in state.keys.values() {
        if let Some(enc) = &key.enc {
            holders.entry(enc).or_default().push(&key.id);
        }
    }
    for (entry, enc) in &out {
        let other = holders
            .get(enc)
            .and_then(|ids| ids.iter().find(|id| **id != entry));
        if let Some(other) = other {
            return Err(RecordError::Wrapped(format!(
                "{entry} and {other} share one enc key"
            )));
        }
    }
    // One key cannot be two entries: the words' key and the guardians' key open different
    // groups of people.
    if let (Some(r), Some(g)) = (recovery_key, guardians_key) {
        if r == g {
            return Err(RecordError::Wrapped(
                "recovery and guardians share one enc key".into(),
            ));
        }
    }
    Ok(out)
}

/// Encrypts `record` as `version` under a fresh record key, wraps that key to every reader of
/// the log at its head ([`readers`]), and signs the envelope with `signer`: a device key without
/// the bot mark valid at the head, or the current master. `recovery` must carry the current
/// master's attestation: a device writer passes [`recovery_of`] of the record it read, a
/// master writer installs or replaces it with [`attest_recovery_key`].
#[cfg(feature = "build")]
pub fn seal_record<R: CryptoRng + RngCore>(
    chain: &KelChain,
    version: u64,
    record: &PrivateRecord,
    specials: impl Into<Specials>,
    signer: &dyn crate::build::Signer,
    rng: &mut R,
) -> Result<SealedRecord, RecordError> {
    let signer_key = signer.key();
    let signer_id = chain
        .state()
        .key_id_of(&signer_key)
        .cloned()
        .ok_or_else(|| RecordError::Signer(signer_key.to_string()))?;
    let mut sealed = seal_unsigned(chain, version, record, specials, signer_id, rng)?;
    sign_envelope(chain, &mut sealed, signer)?;
    Ok(sealed)
}

/// [`seal_record`] without the signature: the envelope names `signer` (a device key without
/// the bot mark valid at the head, or the current master) and leaves `sig` empty, for a writer
/// whose key signs elsewhere: an app whose device key is in its executor's wallet passes the
/// envelope to `identity.recordPut`, which signs it there ([`sign_envelope`]).
#[cfg(feature = "build")]
pub fn seal_unsigned<R: CryptoRng + RngCore>(
    chain: &KelChain,
    version: u64,
    record: &PrivateRecord,
    specials: impl Into<Specials>,
    signer: KeyId,
    rng: &mut R,
) -> Result<SealedRecord, RecordError> {
    use base64::Engine;
    let scid = chain.id();
    let Specials {
        recovery,
        guardians,
    } = specials.into();
    writer_at(&signer, chain, chain.head().seq)?;
    for (kind, special) in [
        (SpecialKey::Recovery, &recovery),
        (SpecialKey::Guardians, &guardians),
    ] {
        if let Some(r) = special {
            if !is_usable_x25519_multikey(&r.key) {
                return Err(malformed(format!(
                    "{} is a usable X25519 multikey",
                    kind.member()
                )));
            }
            verify_special(kind, &r.key, &r.attestation, chain)?;
        }
    }
    let (recovery_key, recovery_attestation) = match recovery {
        Some(r) => (Some(r.key), Some(r.attestation)),
        None => (None, None),
    };
    let (guardians_key, guardians_attestation) = match guardians {
        Some(r) => (Some(r.key), Some(r.attestation)),
        None => (None, None),
    };
    check_operators(record)?;
    let state = chain.state();
    // The record names the person's devices: the JSON copy and the text are wiped, and the text
    // is written once at its length, so no shorter copy of it is left in freed memory.
    let value = WipedJson::of(record).map_err(|e| malformed(e.to_string()))?;
    let text = Zeroizing::new(
        ad4m_hash_chain::canonical_json_exact(&value.0).map_err(|e| malformed(e.to_string()))?,
    );
    let mut key = Zeroizing::new([0u8; RECORD_KEY_LEN]);
    rng.fill_bytes(key.as_mut());
    let mut nonce = [0u8; NONCE_LEN];
    rng.fill_bytes(&mut nonce);
    let key_hash = ad4m_hash_chain::hash_bytes(key.as_ref());
    let aad = record_aad_with(
        scid,
        version,
        recovery_key.as_deref(),
        guardians_key.as_deref(),
        &key_hash,
    )?;
    let cipher = XChaCha20Poly1305::new(key.as_ref().into());
    let ciphertext = cipher
        .encrypt(
            XNonce::from_slice(&nonce),
            Payload {
                msg: text.as_bytes(),
                aad: &aad,
            },
        )
        .map_err(|_| malformed("the record does not encrypt"))?;
    let info = wrap_info(scid);
    let mut wrapped = BTreeMap::new();
    for (entry, enc) in writable_readers(
        state,
        chain.head().seq,
        recovery_key.as_ref(),
        guardians_key.as_ref(),
    )? {
        let sealed = seal::seal(&enc, &info, key.as_ref(), rng)
            .map_err(|_| malformed(format!("the enc key of {entry} is not X25519")))?;
        wrapped.insert(entry, sealed);
    }
    Ok(SealedRecord {
        version,
        wrapped,
        key_hash,
        recovery_key,
        recovery_attestation,
        guardians_key,
        guardians_attestation,
        nonce: bs58::encode(nonce).into_string(),
        ciphertext: b64().encode(ciphertext),
        signer,
        sig: String::new(),
    })
}

/// Signs the envelope of `sealed` with `signer`, the key `sealed.signer` names in `chain`.
#[cfg(feature = "build")]
pub fn sign_envelope(
    chain: &KelChain,
    sealed: &mut SealedRecord,
    signer: &dyn crate::build::Signer,
) -> Result<(), RecordError> {
    let (_, key) = writer_at(&sealed.signer, chain, chain.head().seq)?;
    if *key != signer.key() {
        return Err(RecordError::Signer(signer.key().to_string()));
    }
    let bytes = envelope_signing_bytes(chain.id(), sealed)?;
    sealed.sig = ad4m_hash_chain::encode_proof_value(&signer.sign(&bytes));
    // A store takes a body of EVENT_MAX_BYTES at most; the wraps grow with the readers, so
    // the owner learns here, with the numbers, that the record no longer fits.
    let size =
        canonical_json(&serde_json::to_value(&*sealed).map_err(|e| malformed(e.to_string()))?)
            .map_err(|e| malformed(e.to_string()))?
            .len();
    if size > crate::EVENT_MAX_BYTES {
        return Err(RecordError::TooLarge {
            size,
            readers: sealed.wrapped.len(),
        });
    }
    Ok(())
}

/// The checks every read of a stored `sealed` makes before its record key is used: the store's
/// `receipt` ([`verify_receipt`]: this identity, version and envelope, a store key of `stores`,
/// the writer valid at the receipt's seq), then the recovery attestation against the master in
/// force at the receipt's seq, then the reader's marks `seen` ([`Seen::check`]).
fn verify_stored(
    sealed: &SealedRecord,
    receipt: &RecordReceipt,
    chain: &KelChain,
    stores: &[Multikey],
    seen: &Seen,
) -> Result<(), RecordError> {
    verify_receipt(sealed, receipt, chain, stores)?;
    check_attested_by_master_at(sealed, chain, receipt.seq)?;
    seen.check(sealed, receipt, chain)
}

/// Opens `sealed` of the identity whose log is `chain` through its `wrapped[entry]` (a key id,
/// or `"recovery"`) with that reader's X25519 `secret`. The store's `receipt` and the envelope's
/// signature are checked first ([`verify_receipt`], against the store keys `stores` the reader
/// trusts for signed heads and the log at the receipt's seq): a record no key of the identity
/// signed, or no trusted store accepted, is refused before any of its fields is used, and so is
/// a recovery key no master of the log attested. A record written before a rotation or before
/// its writer's revocation still opens for the readers it was wrapped to (unless the revoke's
/// `since` covers it); whether its recovery key still counts is [`recovery_of`].
///
/// A store can serve back an older envelope whole, with its receipt, and it picks the `seq` it
/// signs. `seen` holds what the caller has accepted of this identity, and the caller keeps it:
/// a record older than it is refused ([`Seen::check`]), and `seen` rises to this record's
/// version, `seq` and `n` only when the record opens.
///
/// The record key `wrapped[entry]` holds must be the one `keyHash` names, so every reader of one
/// envelope reads one plaintext.
pub fn open_record(
    sealed: &SealedRecord,
    receipt: &RecordReceipt,
    chain: &KelChain,
    stores: &[Multikey],
    seen: &mut Seen,
    entry: &str,
    secret: &X25519Secret,
) -> Result<PrivateRecord, RecordError> {
    verify_stored(sealed, receipt, chain, stores, seen)?;
    let wrapped = sealed
        .wrapped
        .get(entry)
        .ok_or_else(|| RecordError::NoEntry(entry.to_string()))?;
    let key = unwrap_key(wrapped, chain.id(), secret)?;
    decrypt_verified(sealed, receipt, chain, seen, &key)
}

/// The record key that `wrapped` (one entry of a record's `wrapped`) seals for identity `scid`,
/// opened with that reader's X25519 `secret`.
pub fn unwrap_key(
    wrapped: &str,
    scid: &str,
    secret: &X25519Secret,
) -> Result<Zeroizing<[u8; RECORD_KEY_LEN]>, RecordError> {
    let key = seal::open(secret, &wrap_info(scid), wrapped).map_err(|_| RecordError::Open)?;
    let mut out = Zeroizing::new([0u8; RECORD_KEY_LEN]);
    if key.len() != RECORD_KEY_LEN {
        return Err(RecordError::Open);
    }
    out.copy_from_slice(&key);
    Ok(out)
}

/// Decrypts `sealed` of the identity whose log is `chain` with its record `key` (from
/// [`unwrap_key`], or a key the executor unwrapped for the caller). Like [`open_record`] it
/// checks the store's `receipt` (the writer at the receipt's seq, so a record whose writer was
/// revoked or rotated out after the write still opens), checks the recovery attestation against the
/// log, refuses a record older than `seen` ([`Seen::check`], [`Seen::check_facts`]), refuses a
/// key other than the one `keyHash` names, and raises `seen` only when the record opens.
pub fn decrypt_record(
    sealed: &SealedRecord,
    receipt: &RecordReceipt,
    chain: &KelChain,
    stores: &[Multikey],
    seen: &mut Seen,
    key: &[u8; RECORD_KEY_LEN],
) -> Result<PrivateRecord, RecordError> {
    verify_stored(sealed, receipt, chain, stores, seen)?;
    decrypt_verified(sealed, receipt, chain, seen, key)
}

/// Decrypts `sealed` of the identity of `chain`, which passed [`verify_stored`] with `receipt`,
/// refuses an older holder fact ([`Seen::check_facts`]), and raises `seen` to its marks once it
/// opened.
fn decrypt_verified(
    sealed: &SealedRecord,
    receipt: &RecordReceipt,
    chain: &KelChain,
    seen: &mut Seen,
    key: &[u8; RECORD_KEY_LEN],
) -> Result<PrivateRecord, RecordError> {
    use base64::Engine;
    if ad4m_hash_chain::hash_bytes(key) != sealed.key_hash {
        return Err(RecordError::Open);
    }
    let aad = record_aad_with(
        chain.id(),
        sealed.version,
        sealed.recovery_key.as_deref(),
        sealed.guardians_key.as_deref(),
        &sealed.key_hash,
    )?;
    let nonce = decode_nonce(&sealed.nonce)?;
    let ciphertext = b64()
        .decode(&sealed.ciphertext)
        .map_err(|_| malformed("ciphertext is base64url"))?;
    // The record names the person's devices: wiped when dropped, like the record key.
    let plain = Zeroizing::new(
        XChaCha20Poly1305::new(key.into())
            .decrypt(
                XNonce::from_slice(&nonce),
                Payload {
                    msg: &ciphertext,
                    aad: &aad,
                },
            )
            .map_err(|_| RecordError::Open)?,
    );
    let record = serde_json::from_slice(&plain).map_err(|e| malformed(e.to_string()))?;
    check_operators(&record)?;
    seen.check_facts(&record, chain)?;
    seen.raise(&Seen::of(sealed, receipt));
    seen.raise(&Seen::of_facts(&record, chain));
    Ok(record)
}

fn decode_nonce(text: &str) -> Result<[u8; NONCE_LEN], RecordError> {
    // 24 bytes take at most ceil(24 * 1.3657) = 33 base58 characters.
    if text.len() > 33 {
        return Err(malformed("nonce is 24 bytes of base58btc"));
    }
    bs58::decode(text)
        .into_vec()
        .ok()
        .and_then(|b| b.try_into().ok())
        .ok_or_else(|| malformed("nonce is 24 bytes of base58btc"))
}

/// The store's check of a record it is asked to keep for the log `chain`: well-formed, signed
/// by a writer the log lets write ([`verify_envelope`]), and wrapped to exactly [`readers`] of
/// the log at its head (a key that left the log, a bot key or a missing device is refused),
/// with `wrapped["recovery"]` exactly when `recoveryKey` is set, and a `recoveryKey` only with
/// the current master's attestation ([`verify_attestation`]). It refuses an envelope with no
/// reader and a log whose readers share an `enc` key with another key ([`writable_readers`]).
/// The ciphertext and every wrap must decode and have the length of a seal. The store cannot
/// open it, so this is all it can check of the wraps. Answers the writer.
pub fn check_sealed(sealed: &SealedRecord, chain: &KelChain) -> Result<Writer, RecordError> {
    if sealed.version > ad4m_hash_chain::MAX_SAFE_INTEGER {
        return Err(malformed("version is not a safe integer"));
    }
    if sealed
        .recovery_key
        .as_deref()
        .is_some_and(|k| !is_x25519_multikey(k))
    {
        return Err(malformed("recoveryKey is an X25519 multikey"));
    }
    if sealed
        .guardians_key
        .as_deref()
        .is_some_and(|k| !is_x25519_multikey(k))
    {
        return Err(malformed("guardiansKey is an X25519 multikey"));
    }
    decode_nonce(&sealed.nonce)?;
    ad4m_hash_chain::decode_hash(&sealed.key_hash)
        .map_err(|_| malformed("keyHash is a sha2-256 multihash"))?;
    // The reader decodes both with the same decoder, so the store does too and checks the
    // lengths a seal has: a ciphertext holds at least the AEAD tag and one byte, a wrap exactly
    // an encapsulated key, the record key and a tag.
    if seal::decoded_len(&sealed.ciphertext).is_none_or(|n| n <= AEAD_TAG_LEN) {
        return Err(malformed("ciphertext is base64url of more than 16 bytes"));
    }
    let wrap_len = seal::sealed_len(RECORD_KEY_LEN);
    if let Some((entry, _)) = sealed
        .wrapped
        .iter()
        .find(|(_, w)| seal::decoded_len(w) != Some(wrap_len))
    {
        return Err(malformed(format!(
            "wrapped[{entry}] is base64url of {wrap_len} bytes"
        )));
    }
    let writer = verify_envelope(sealed, chain)?;
    if let (Some(key), Some(attestation)) = (&sealed.recovery_key, &sealed.recovery_attestation) {
        if !is_usable_x25519_multikey(key) {
            return Err(malformed("recoveryKey is a usable X25519 multikey"));
        }
        verify_attestation(key, attestation, chain)?;
    }
    if let (Some(key), Some(attestation)) = (&sealed.guardians_key, &sealed.guardians_attestation) {
        if !is_usable_x25519_multikey(key) {
            return Err(malformed("guardiansKey is a usable X25519 multikey"));
        }
        verify_special(SpecialKey::Guardians, key, attestation, chain)?;
    }
    let want = writable_readers(
        chain.state(),
        chain.head().seq,
        sealed.recovery_key.as_ref(),
        sealed.guardians_key.as_ref(),
    )?;
    let have: Vec<&String> = sealed.wrapped.keys().collect();
    let want: Vec<&String> = want.keys().collect();
    if have != want {
        return Err(RecordError::Wrapped(format!(
            "wrapped to {have:?}, the log's readers are {want:?}"
        )));
    }
    Ok(writer)
}
