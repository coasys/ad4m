//! Durable hosting request identity, written before a proposal is dispatched.
use super::*;

impl Ad4mDb {
    /// A retry never dispatches a second proposal for an outstanding amount. The
    /// reserved hash is a local identity, also carried in the proposal's public note.
    pub fn reserve_payment_request(&self, did: &str, amount: &str) -> Ad4mDbResult<(String, bool)> {
        let amount = crate::billing::amount::normalize_payment_amount(amount)
            .ok_or_else(|| anyhow!("Invalid HoloFuel amount"))?;
        // Compare canonically without rewriting legacy amounts: their original
        // spelling can be part of a recoverable proposal's note.
        let pending = self.conn.prepare(
            "SELECT proposal_action_hash, amount_hot FROM payment_requests WHERE agent_did = ?1 AND status = 'pending' ORDER BY id"
        )?.query_map(params![did], |row| Ok((row.get::<_, String>(0)?, row.get::<_, String>(1)?)))?
            .collect::<Result<Vec<_>, _>>()?;
        for (hash, stored_amount) in pending {
            if crate::billing::amount::normalize_payment_amount(&stored_amount).as_deref()
                == Some(amount.as_str())
            {
                return Ok((hash, false));
            }
        }
        let intent = format!("hosting-intent:{}", Uuid::new_v4());
        self.create_payment_request(did, &amount, &intent)?;
        Ok((intent, true))
    }

    /// Records the cell (DNA hash and agent key) an intent is dispatched on. Only a
    /// complete history walk of that cell can disprove the intent.
    pub fn bind_payment_intent_cell(&self, intent: &str, cell: &str) -> Ad4mDbResult<()> {
        self.conn.execute(
            "INSERT OR REPLACE INTO payment_intent_cells (intent, cell) VALUES (?1, ?2)",
            params![intent, cell],
        )?;
        Ok(())
    }

    /// None for an intent without a recorded cell: it is unbound and never disproved.
    pub fn payment_intent_cell(&self, intent: &str) -> Ad4mDbResult<Option<String>> {
        Ok(self
            .conn
            .query_row(
                "SELECT cell FROM payment_intent_cells WHERE intent = ?1",
                params![intent],
                |row| row.get(0),
            )
            .optional()?)
    }

    /// Attach only to the same still-pending intent. A restore that removed or
    /// invalidated it must not resurrect a payer-visible proposal as a new request.
    pub fn attach_payment_proposal(&self, intent: &str, hash: &str) -> Ad4mDbResult<()> {
        let changed = self.conn.execute(
            "UPDATE payment_requests SET proposal_action_hash = ?2 WHERE proposal_action_hash = ?1 AND status = 'pending'",
            params![intent, hash],
        )?;
        if changed != 1 {
            return Err(anyhow!("Payment intent is no longer pending"));
        }
        self.conn.execute(
            "DELETE FROM payment_intent_cells WHERE intent = ?1",
            params![intent],
        )?;
        Ok(())
    }

    #[cfg(test)]
    pub(crate) fn fail_hosting_attachment(&self, fail: bool) {
        if fail {
            self.conn.execute_batch("CREATE TEMP TRIGGER fail_hosting_attach BEFORE UPDATE OF proposal_action_hash ON payment_requests BEGIN SELECT RAISE(FAIL, 'injected attach failure'); END").unwrap();
        } else {
            self.conn
                .execute_batch("DROP TRIGGER fail_hosting_attach")
                .unwrap();
        }
    }

    #[cfg(test)]
    pub(crate) fn clear_hosting_test_requests(&self) {
        self.conn
            .execute(
                "DELETE FROM payment_requests WHERE agent_did = ?1",
                ["did:key:hosting-payment-test"],
            )
            .unwrap();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn equivalent_amount_spellings_share_one_reservation() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let (key, fresh) = db
            .reserve_payment_request("did:key:canonical", "5.0")
            .unwrap();
        assert!(fresh);
        assert_eq!(
            db.reserve_payment_request("did:key:canonical", "005.000")
                .unwrap(),
            (key.clone(), false)
        );
        assert_eq!(
            db.get_payment_request_by_hash(&key)
                .unwrap()
                .unwrap()
                .amount_hot,
            "5"
        );
        assert_eq!(db.get_pending_payment_requests().unwrap().len(), 1);
        assert!(db
            .reserve_payment_request("did:key:canonical", "0.0000001")
            .is_err());
        db.create_payment_request("did:key:legacy", "05.0000000", "legacy-hash")
            .unwrap();
        assert_eq!(
            db.reserve_payment_request("did:key:legacy", "5").unwrap(),
            ("legacy-hash".into(), false)
        );
        assert_eq!(
            db.get_payment_request_by_hash("legacy-hash")
                .unwrap()
                .unwrap()
                .amount_hot,
            "05.0000000"
        );
    }

    #[test]
    fn reservation_is_durable_and_attachment_reuses_the_original_row() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("intent.sqlite");
        let db = Ad4mDb::new(path.to_str().unwrap()).unwrap();
        let (intent, fresh) = db.reserve_payment_request("did:key:intent", "2.5").unwrap();
        assert!(fresh);
        let id = db.get_payment_request_by_hash(&intent).unwrap().unwrap().id;
        drop(db);
        let db = Ad4mDb::new(path.to_str().unwrap()).unwrap();
        assert_eq!(
            db.reserve_payment_request("did:key:intent", "2.5").unwrap(),
            (intent.clone(), false)
        );
        db.attach_payment_proposal(&intent, "original-proposal")
            .unwrap();
        assert_eq!(
            db.get_payment_request_by_hash("original-proposal")
                .unwrap()
                .unwrap()
                .id,
            id
        );
        assert_eq!(
            db.reserve_payment_request("did:key:intent", "2.5").unwrap(),
            ("original-proposal".into(), false)
        );
        assert_eq!(db.get_pending_payment_requests().unwrap().len(), 1);
        db.complete_payment_request("original-proposal").unwrap();
        assert!(
            db.reserve_payment_request("did:key:intent", "2.5")
                .unwrap()
                .1
        );
    }

    #[test]
    fn removed_or_rejected_intents_cannot_be_resurrected() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let (intent, _) = db.reserve_payment_request("did:key:intent", "2").unwrap();
        db.reject_payment_request(&intent).unwrap();
        assert!(db.attach_payment_proposal(&intent, "hash").is_err());
        db.conn.execute("DELETE FROM payment_requests", []).unwrap();
        assert!(db.attach_payment_proposal(&intent, "hash").is_err());
        assert!(db.get_payment_request_by_hash("hash").unwrap().is_none());
    }
}
