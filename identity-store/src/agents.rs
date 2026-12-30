//! Agent records: today's agent profile under a
//! `did:key` or a `did:scid`.
//!
//! A `did:key` record, when `MEMBRANE_AUD` is set, also needs a membrane (header
//! `X-Coasys-Membrane`; [`Store::check_membrane`]): without one any fresh key could write
//! unlimited records. A `did:scid` record needs no membrane: its signed request is its proof.
//!
//! The record signature is the `coasys:agent-record` domain over `{profile, version, anchor}`
//! (`anchor` is `null` for a `did:key` record), by the device key `signedBy` names. A
//! `did:key` record is signed by that key itself and needs no signed request. A `did:scid` record comes
//! with a signed request of that identity and carries its anchor: the seq of the identity's log
//! that the signer knew when it signed. It is accepted only when the anchor lies at or below the
//! log's head (`400 anchor` otherwise) and `signedBy` is a non-bot device key the log lists (never
//! a master: the master never signs for the person), valid
//! both at the anchor and at the log's head when the record arrives (`403 signer` otherwise).
//! The signer picks the anchor, so the head check is what stops a key revoked at seq N from
//! backdating a new record to an anchor below N: the store orders arrivals, so a record it
//! accepted before a revocation stays valid (readers check at the anchor), and a record that
//! arrives after the revocation is refused, whatever anchor it names. The key id comes from
//! the log, the person from the record's did, so the anchor carries neither.
//!
//! `version` is unix milliseconds, and the store takes a record only when its version is
//! above the stored one and at most [`MAX_VERSION_AHEAD_S`] ahead of the store's clock. Without
//! that ceiling one write at a huge version, by a key that was valid then (a stolen device key
//! before its revocation; for a `did:key`, any code the agent's key signs for), would freeze
//! the record for good, since every later write needs a higher version. With it the owner
//! can write `stored + 1` at the latest one second after the stored write: the stored version
//! was at most the ceiling of its own write, and the ceiling grows with the clock. Revoking
//! the stolen key then stops it writing, and the owner's next record replaces its last one.
//! The rule needs no revocation, so it covers a `did:key` record too.
//!
//! The store does not read `profile`: the record signature covers it whatever it holds. The
//! agent language puts a `did:key` agent's Agent there as that agent's signed AD4M expression,
//! which the executor verifies on every read.

use ad4m_hash_chain::{decode_ed25519_multikey, decode_proof_value};
use ad4m_identity_core::{
    scid_of, verify_header, verify_signed, Expected, KelChain, AGENT_RECORD_DOMAIN,
};
use ad4m_ldk::identity::AgentRecord;
use rusqlite::{params, OptionalExtension};
use serde_json::{json, Value};

use crate::db::{from_sql, to_sql};
use crate::error::ApiError;
use crate::request::{Incoming, SignedTx, Signer};
use crate::Store;

/// How far a record's `version` (unix milliseconds) may lie ahead of the store's clock.
pub const MAX_VERSION_AHEAD_S: u64 = 300;

/// The highest `version` the store takes at `now` (unix seconds): `now` plus
/// [`MAX_VERSION_AHEAD_S`], in milliseconds.
pub fn version_ceiling(now: u64) -> u64 {
    now.saturating_add(MAX_VERSION_AHEAD_S).saturating_mul(1000)
}

/// True when `record.sig` is `key`'s `coasys:agent-record` signature of
/// `record.signed_value()`.
fn record_signed_by(record: &AgentRecord, key: &str) -> bool {
    let Some(sig) = decode_proof_value(&record.sig) else {
        return false;
    };
    verify_signed(AGENT_RECORD_DOMAIN, &record.signed_value(), key, &sig)
}

fn signature_refused() -> ApiError {
    ApiError::forbidden("signer", "the record's signature does not verify")
}

/// The checks of a `did:key` record: the key is an Ed25519 key, signs for itself with no
/// anchor, and its signature verifies.
fn check_key_record(did: &str, key: &str, record: &AgentRecord) -> Result<(), ApiError> {
    if decode_ed25519_multikey(key).is_none() {
        return Err(ApiError::invalid(
            "malformed",
            "a did:key names an Ed25519 key",
        ));
    }
    if record.signed_by != did || record.anchor.is_some() {
        return Err(ApiError::forbidden(
            "signer",
            "a did:key record is signed by that key, with no anchor",
        ));
    }
    if !record_signed_by(record, key) {
        return Err(signature_refused());
    }
    Ok(())
}

/// The checks of a `did:scid` record against its identity's log `chain`: the anchor at or below
/// the head, `signedBy` a non-bot device key (never a master) valid at the anchor and, when
/// `at_head`, at the head, and the signature.
fn check_scid_record(
    chain: &KelChain,
    record: &AgentRecord,
    at_head: bool,
) -> Result<(), ApiError> {
    let anchor = record
        .anchor
        .ok_or_else(|| ApiError::invalid("malformed", "a did:scid record names its anchor"))?;
    let key = record
        .signed_by
        .strip_prefix("did:key:")
        .ok_or_else(|| ApiError::invalid("malformed", "signedBy is a did:key"))?;
    let head = chain.head().seq;
    if anchor > head {
        return Err(ApiError::invalid(
            "anchor",
            "the anchor lies past the log's head",
        ));
    }
    let state = chain.state();
    let valid_at = |id, seq| state.speaks_for_person(id) && state.key_valid_at(id, seq);
    // Device keys only, never a master: the master never signs for the person.
    let device_id = state.device_key_id_of(&key.to_string());
    let valid =
        device_id.is_some_and(|id| valid_at(id, anchor) && (!at_head || valid_at(id, head)));
    if !valid {
        return Err(ApiError::forbidden(
            "signer",
            "signedBy is not a device key that speaks for the person, valid at the anchor and at the head",
        ));
    }
    if !record_signed_by(record, key) {
        return Err(signature_refused());
    }
    Ok(())
}

/// Stores `record` (its JSON `text`) as the record of `did`.
fn write_agent(
    tx: &rusqlite::Connection,
    did: &str,
    record: &AgentRecord,
    text: &str,
    now: u64,
) -> Result<(), ApiError> {
    tx.execute(
        "INSERT INTO agents (did, record, version, stored_at) VALUES (?1, ?2, ?3, ?4)
         ON CONFLICT(did) DO UPDATE SET record = excluded.record, version = excluded.version,
                                        stored_at = excluded.stored_at",
        params![did, text, to_sql(record.version)?, to_sql(now)?],
    )?;
    Ok(())
}

impl Store {
    /// `GET /v1/agents/{did}`.
    pub fn agent(&self, did: &str) -> Result<Option<Value>, ApiError> {
        let conn = self.db.lock()?;
        let text: Option<String> = conn
            .query_row(
                "SELECT record FROM agents WHERE did = ?1",
                params![did],
                |r| r.get(0),
            )
            .optional()?;
        text.map(|t| serde_json::from_str(&t).map_err(|e| ApiError::internal(e.to_string())))
            .transpose()
    }

    /// The membrane of a `did:key` write, when [`crate::Settings::membrane_aud`] is set: a pass
    /// of this store's key for an identity it admitted and that `DENY_DIDS` does not list, and a
    /// request signature by the pass's key for this store, method, path and body. The pass's
    /// identity need not be the record's: a guest's record goes under its host's pass.
    fn check_membrane(
        &self,
        incoming: &Incoming<'_>,
        membrane: Option<&str>,
    ) -> Result<(), ApiError> {
        let Some(aud) = self.settings.membrane_aud.as_deref() else {
            return Ok(());
        };
        let header = membrane.ok_or_else(|| ApiError::membrane_required("missing"))?;
        let store_keys = [self.key.multikey()];
        let pass = verify_header(
            header,
            &Expected {
                aud,
                method: incoming.method,
                path: incoming.path,
                body: incoming.body,
                now: self.now(),
                store_keys: &store_keys,
            },
        )
        .map_err(|e| ApiError::membrane_required(e.name()))?;
        if self.settings.deny_dids.contains(&pass.did) {
            return Err(ApiError::membrane_required("denied"));
        }
        Ok(())
    }

    /// `PUT /v1/agents/{did}`; `membrane` is the `X-Coasys-Membrane` header. The signer checks, the version check and the write run in one
    /// immediate transaction, so an append that revokes the signer commits either before the
    /// check (and the record is refused) or after the write.
    pub fn put_agent(
        &self,
        did: &str,
        record: &AgentRecord,
        incoming: &Incoming<'_>,
        membrane: Option<&str>,
    ) -> Result<(), ApiError> {
        if record.did != did {
            return Err(ApiError::invalid(
                "malformed",
                "the record names another did",
            ));
        }
        let now = self.now();
        let ceiling = version_ceiling(now);
        if record.version > ceiling {
            return Err(ApiError::invalid(
                "version",
                format!("version is unix milliseconds, at most {ceiling} by the store's clock"),
            ));
        }
        let text = serde_json::to_string(record).map_err(|e| ApiError::internal(e.to_string()))?;
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        if let Some(key) = did.strip_prefix("did:key:") {
            self.check_membrane(incoming, membrane)?;
            check_key_record(did, key, record)?;
        } else if let Some(scid) = scid_of(did) {
            let verified = self.verify_request_in(&tx, incoming, Some(did), Signer::AnyKey)?;
            if verified.scid != scid {
                return Err(ApiError::forbidden(
                    "signer",
                    "the signed request is another identity's",
                ));
            }
            check_scid_record(&verified.chain, record, true)?;
        } else {
            return Err(ApiError::invalid(
                "malformed",
                "an agent record names a did:key or a did:scid",
            ));
        }

        let stored: Option<i64> = tx
            .query_row(
                "SELECT version FROM agents WHERE did = ?1",
                params![did],
                |r| r.get(0),
            )
            .optional()?;
        if let Some(stored) = stored.map(from_sql) {
            if record.version <= stored {
                return Err(ApiError::conflict_with(
                    "version",
                    json!({ "version": stored }),
                ));
            }
        }
        write_agent(&tx, did, record, &text, now)?;
        tx.commit()?;
        Ok(())
    }

    /// Writes `record` of `did` as the replay of an export (`transfer.rs`): the record is taken
    /// as the old store held it, so it keeps its own `version`. Everything that decides whether
    /// the record is genuine runs as in [`Store::put_agent`]: the did's form, the signature, the
    /// anchor, the signer a non-bot device key of the log (never a master) valid at the anchor.
    /// Three checks of a new write do not apply and are skipped. The signed request: nobody sends
    /// one, the operator does. The version ceiling and the rule that a version beats the stored
    /// one: both relate a write to the store's clock and to a record already there, and an
    /// import holds the last record per did at the version its writer gave it. The signer valid
    /// at the head: the store took the record before a later revocation of the signer, and a
    /// record the store accepted then stays valid (readers check the signer at the anchor).
    /// A did:scid record needs its identity's log in the store, so identities import first.
    pub(crate) fn import_agent(&self, record: &AgentRecord) -> Result<(), ApiError> {
        let now = self.now();
        let text = serde_json::to_string(record).map_err(|e| ApiError::internal(e.to_string()))?;
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        if let Some(key) = record.did.strip_prefix("did:key:") {
            check_key_record(&record.did, key, record)?;
        } else if let Some(scid) = scid_of(&record.did) {
            let chain = self
                .held_chain(&tx, scid)?
                .ok_or_else(|| ApiError::not_found(format!("no log {scid}")))?;
            check_scid_record(&chain, record, false)?;
        } else {
            return Err(ApiError::invalid(
                "malformed",
                "an agent record names a did:key or a did:scid",
            ));
        }
        write_agent(&tx, &record.did, record, &text, now)?;
        tx.commit()?;
        Ok(())
    }
}
