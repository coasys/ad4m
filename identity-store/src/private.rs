//! The private details record: one encrypted record per identity, read and written by any
//! device key of the identity without the bot mark, valid at the head, and by the current
//! master key (the restoring app). The store cannot open it; it checks that the envelope is
//! signed by a writer the log lets write (`record::verify_envelope`), that it is wrapped to
//! exactly the log's readers (`record::check_sealed`: every valid device key
//! without the bot mark, plus `"recovery"` exactly when `recoveryKey` is set, plus `"guardians"`
//! exactly when `guardiansKey` is set), that its
//! version is the stored one plus one, an absent record counting as version 0 so the first
//! write is version 1 (`409 {version}` otherwise; a jump would let one write take the version
//! to 2^53 − 1 and end every later write). A `PUT` of the envelope the store already holds (a
//! retry after a lost response) is answered `200` with the stored receipt. A `recoveryKey`
//! needs the current master's attestation (`400 attestation`), and a device-signed write
//! copies the stored, still attested recovery key with its attestation unchanged, or carries
//! none when there is none (`400 recovery-key`); only a master-signed write installs, replaces
//! or drops it. After a rotation the old master's attestation no longer counts: the store
//! refuses a write that carries it, and a device writer drops the key until the new master
//! attests again. The `guardiansKey` follows the same rules under its own attestation domain
//! and its own error (`400 guardians-key`).
//!
//! An accepted write gets the store's receipt (`record::RecordReceipt`, domain
//! `coasys:record-receipt`, by the head key): `{scid, version, envelope, seq, kelHash, time,
//! store}`, where `envelope` is the hash of the signed envelope, `seq` and `kelHash` the log's head
//! the write was checked against and `time` the store's clock then. The store keeps it beside the record and
//! answers it with the write and with every read (`{record, receipt}`), so a reader checks the
//! writer at `seq` (`record::open_record`) and a record stays readable after its writer is
//! revoked (with no `since` at or before `time`) or its master rotated.

use ad4m_identity_core::record::{
    check_sealed, envelope_hash, guardians_key_of, recovery_of, verify_receipt, RecordError,
    RecordReceipt, SealedRecord, Writer,
};
use rusqlite::{params, OptionalExtension};
use serde_json::{json, Value};

use crate::db::{from_sql, to_sql};
use crate::error::ApiError;
use crate::request::{Incoming, SignedTx, Signer};
use crate::{limits, Store};

impl Store {
    /// `GET /v1/private/{scid}`: the stored record with the store's receipt for it
    /// (`{record, receipt}`), or `None` (`404`).
    pub fn get_record(
        &self,
        scid: &str,
        incoming: &Incoming<'_>,
    ) -> Result<Option<Value>, ApiError> {
        let did = ad4m_identity_core::did_of(scid);
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        // The reader is checked and the record is selected in one transaction: a revoke that
        // commits after the check cannot let the reader take a version written after it.
        self.verify_request_in(&tx, incoming, Some(&did), Signer::AnyKey)?;
        let stored: Option<(String, String)> = tx
            .query_row(
                "SELECT sealed, receipt FROM records WHERE scid = ?1",
                params![scid],
                |r| Ok((r.get(0)?, r.get(1)?)),
            )
            .optional()?;
        tx.commit()?;
        stored
            .map(|(sealed, receipt)| {
                let parse = |t: &str| {
                    serde_json::from_str::<Value>(t)
                        .map_err(|e| ApiError::internal(format!("stored record: {e}")))
                };
                Ok(json!({ "record": parse(&sealed)?, "receipt": parse(&receipt)? }))
            })
            .transpose()
    }

    /// `PUT /v1/private/{scid}`: stores `record` when it passes the checks above, with the
    /// store's receipt for it at the head it was checked against. Answers `{version, receipt}`,
    /// also for the stored envelope sent again.
    pub fn put_record(
        &self,
        scid: &str,
        record: &SealedRecord,
        incoming: &Incoming<'_>,
    ) -> Result<Value, ApiError> {
        let did = ad4m_identity_core::did_of(scid);
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        // The clock is read once the write lock is held, so the bucket refills to the time of
        // this write.
        let now = self.now();
        // The request is checked against the log as this transaction sees it, so no revoke or
        // rotate commits between the check and the write.
        let verified = self.verify_request_in(&tx, incoming, Some(&did), Signer::AnyKey)?;
        self.checked();
        let chain = &verified.chain;
        let stored: Option<(i64, String, String)> = tx
            .query_row(
                "SELECT version, sealed, receipt FROM records WHERE scid = ?1",
                params![scid],
                |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?)),
            )
            .optional()?;
        // The envelope the store holds, sent again (its writer lost the response): the write was
        // accepted, so the answer is the same and costs no token.
        if let Some((_, _, text)) = &stored {
            let receipt: RecordReceipt = serde_json::from_str(text)
                .map_err(|e| ApiError::internal(format!("stored receipt: {e}")))?;
            if envelope_hash(scid, record).ok().as_ref() == Some(&receipt.envelope) {
                tx.commit()?;
                return Ok(json!({ "version": record.version, "receipt": receipt }));
            }
        }
        let writer =
            check_sealed(record, chain).map_err(|e| ApiError::invalid(e.name(), e.to_string()))?;
        // An absent record is version 0, so the first write is version 1: a first write at
        // 2^53 − 1 would leave no version for any later write.
        let version = stored.as_ref().map_or(0, |(v, _, _)| from_sql(*v));
        if record.version != version.saturating_add(1) {
            return Err(ApiError::conflict_with(
                "version",
                json!({ "version": version }),
            ));
        }
        // A device writer copies the recovery key and the guardians key the stored record holds
        // with the current master's attestation, attestation and all, or none when the stored
        // record names none;
        // only a master-signed write installs, replaces or drops it. So a device cannot put
        // back a recovery key the master replaced, even with the old attestation, nor drop one
        // that waits for a new master's attestation after a rotation: until then no device
        // write passes.
        if let Writer::Device(_) = writer {
            let before = match stored {
                Some((_, text, _)) => Some(
                    serde_json::from_str::<SealedRecord>(&text)
                        .map_err(|e| ApiError::internal(format!("stored record: {e}")))?,
                ),
                None => None,
            };
            let carried = (&record.recovery_key, &record.recovery_attestation);
            let same = match before.as_ref().and_then(|b| recovery_of(b, chain)) {
                Some(k) => carried == (&Some(k.key), &Some(k.attestation)),
                None => {
                    before.as_ref().is_none_or(|b| b.recovery_key.is_none())
                        && record.recovery_key.is_none()
                }
            };
            if !same {
                return Err(ApiError::invalid(
                    "recovery-key",
                    "a device write keeps the recovery key the current master attested; only the master changes it",
                ));
            }
            let carried = (&record.guardians_key, &record.guardians_attestation);
            let same = match before.as_ref().and_then(|b| guardians_key_of(b, chain)) {
                Some(k) => carried == (&Some(k.key), &Some(k.attestation)),
                None => {
                    before.as_ref().is_none_or(|b| b.guardians_key.is_none())
                        && record.guardians_key.is_none()
                }
            };
            if !same {
                return Err(ApiError::invalid(
                    "guardians-key",
                    "a device write keeps the guardians key the current master attested; only the master changes it",
                ));
            }
        }
        limits::take_identity_write(&tx, &self.settings, scid, &verified.key_id, now)?;
        // The head the write was checked against: the transaction holds the log there.
        let receipt = self
            .key
            .sign_receipt(scid, record, &chain.head(), now)
            .map_err(|e| ApiError::invalid(e.name(), e.to_string()))?;
        let text = serde_json::to_string(record).map_err(|e| ApiError::internal(e.to_string()))?;
        let receipt_text =
            serde_json::to_string(&receipt).map_err(|e| ApiError::internal(e.to_string()))?;
        write_record(&tx, scid, record, &text, &receipt_text, now)?;
        tx.commit()?;
        Ok(json!({ "version": record.version, "receipt": receipt }))
    }

    /// Writes `record` with its `receipt` as the replay of an export (`transfer.rs`): both are
    /// taken as the old store held them, at the record's own version, and the store signs no new
    /// receipt. What decides whether the record is genuine runs as readers run it
    /// (`record::verify_receipt`): the receipt names this identity, version and envelope, carries
    /// this store's signature (the head key must be the old store's), and names a seq and event
    /// hash of the log; the envelope's signer was a writer valid at that seq and signed it.
    /// The checks of a new write are skipped: the signed request (nobody sends one, the operator
    /// does), the version being the stored one plus one, the token of the identity's write
    /// bucket, and the check that the envelope is wrapped to exactly the readers of the log at
    /// its head (`record::check_sealed`) with the recovery key's attestation by the current
    /// master. The old store checked those against the head of its write; the log may have moved
    /// on since, and a record that was valid then is still the record the identity holds. A record
    /// whose writer the log distrusts now (`RecordError::Distrusted`: revoked with a `since` at or
    /// before the receipt) is kept as it is: the old store held it, and the client reads its
    /// version to replace it. Any other failure of the receipt or the writer's signature refuses.
    pub(crate) fn import_record(
        &self,
        scid: &str,
        record: &SealedRecord,
        receipt: &RecordReceipt,
    ) -> Result<(), ApiError> {
        let now = self.now();
        let text = serde_json::to_string(record).map_err(|e| ApiError::internal(e.to_string()))?;
        let receipt_text =
            serde_json::to_string(receipt).map_err(|e| ApiError::internal(e.to_string()))?;
        let mut conn = self.db.lock()?;
        let tx = SignedTx::begin(&mut conn)?;
        let chain = self
            .held_chain(&tx, scid)?
            .ok_or_else(|| ApiError::not_found(format!("no log {scid}")))?;
        // A writer revoked since, with a `since` that covers the receipt's time, is
        // `Distrusted`: the receipt and the writer's signature verified, and the store keeps
        // such a record for the client to replace (a write checks the same way).
        match verify_receipt(record, receipt, &chain, &[self.key.multikey()]) {
            Ok(_) | Err(RecordError::Distrusted(_)) => {}
            Err(e) => return Err(ApiError::invalid(e.name(), e.to_string())),
        }
        write_record(&tx, scid, record, &text, &receipt_text, now)?;
        tx.commit()?;
        Ok(())
    }
}

/// Stores `record` and its `receipt` (their JSON texts) as the record of `scid`.
fn write_record(
    tx: &rusqlite::Connection,
    scid: &str,
    record: &SealedRecord,
    text: &str,
    receipt_text: &str,
    now: u64,
) -> Result<(), ApiError> {
    tx.execute(
        "INSERT INTO records (scid, sealed, version, receipt, stored_at)
         VALUES (?1, ?2, ?3, ?4, ?5)
         ON CONFLICT(scid) DO UPDATE SET sealed = excluded.sealed, version = excluded.version,
                                         receipt = excluded.receipt,
                                         stored_at = excluded.stored_at",
        params![
            scid,
            text,
            to_sql(record.version)?,
            receipt_text,
            to_sql(now)?
        ],
    )?;
    Ok(())
}
