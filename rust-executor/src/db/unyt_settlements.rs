//! The `unyt_settlements` table: the durable record of every HoloFuel (HF) payment this executor
//! settles (an Accept/Receipt signal, tracked or ad-hoc).
//!
//! A signal is one-shot, so its settlement is recorded as a `pending` row before any
//! conductor call can fail; the 30 s payment poll retries due rows. The row's `id` is the
//! canonical settlement id namespaced by the network it arrived on, which makes the table
//! the dedup guard too: a redelivered signal finds its row whatever the outcome was, and
//! [`Ad4mDb::settle_incoming_payment`] credits a user, marks the row `settled` and completes
//! a tracked `payment_requests` row in one transaction, as a no-op when the row is settled
//! already. A row that cannot pay anybody (`ignored`) keeps its place the same way.

use rusqlite::{params, Connection, OptionalExtension};
use serde::{Deserialize, Serialize};

use super::{Ad4mDb, Ad4mDbResult};

/// One `unyt_settlements` row. `status` is `pending`, `settled` or `ignored`.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct UnytSettlement {
    /// The canonical settlement id, namespaced by the network the payment arrived on.
    pub id: String,
    pub status: String,
    /// The Accept/Receipt JSON as the signal carried it; a poll-recorded row of a tracked
    /// request keeps the status answer that completed it.
    pub tx_json: String,
    /// The DNA hash of the cell the payment arrived from. A retry under another network never reinterprets
    /// the amount under that network's HF unit index: the row stays pending.
    pub network_id: String,
    pub attempts: i64,
    /// When the poll may retry a `pending` row; `None` = at once.
    pub next_attempt_at: Option<String>,
    pub created_at: String,
    pub updated_at: String,
}

pub(super) fn create_table(conn: &Connection) -> Ad4mDbResult<()> {
    conn.execute_batch(
        "CREATE TABLE IF NOT EXISTS unyt_settlements (
            id TEXT PRIMARY KEY,
            status TEXT NOT NULL DEFAULT 'pending',
            tx_json TEXT NOT NULL,
            network_id TEXT NOT NULL,
            attempts INTEGER NOT NULL DEFAULT 0,
            next_attempt_at TEXT,
            created_at TEXT NOT NULL DEFAULT (datetime('now')),
            updated_at TEXT NOT NULL DEFAULT (datetime('now'))
        );
        CREATE INDEX IF NOT EXISTS idx_unyt_settlements_due
         ON unyt_settlements(status, next_attempt_at);
        -- The poll's query: pending rows of one network in due order. Its due filter is
        -- on the same expression (a NULL next_attempt_at is due: created_at is never in
        -- the future), so it is a range on this index: neither a foreign backlog nor
        -- rows due later are scanned.
        CREATE INDEX IF NOT EXISTS idx_unyt_settlements_pending_due
         ON unyt_settlements(network_id, COALESCE(next_attempt_at, created_at))
         WHERE status = 'pending';",
    )?;
    Ok(())
}

/// The backoff of a pending settlement's next retry: 30 s doubling per attempt, capped at
/// an hour.
const RETRY_BACKOFF_BASE_SECS: u64 = 30;
const RETRY_BACKOFF_CAP_SECS: u64 = 3600;

fn retry_backoff_secs(attempts: i64) -> u64 {
    // 30 s * 2^7 already exceeds the cap; the clamp only stops the shift overflowing.
    let exponent = attempts.clamp(0, 7) as u32;
    (RETRY_BACKOFF_BASE_SECS * (1 << exponent)).min(RETRY_BACKOFF_CAP_SECS)
}

impl Ad4mDb {
    /// Records the settlement of a first-seen Accept/Receipt. `false` when the id is
    /// recorded already (pending, settled or ignored): the signal is a duplicate and its
    /// row keeps the outcome it has.
    pub fn record_unyt_settlement(
        &self,
        id: &str,
        network_id: &str,
        tx_json: &str,
    ) -> Ad4mDbResult<bool> {
        let rows = self.conn.execute(
            "INSERT OR IGNORE INTO unyt_settlements (id, network_id, tx_json) VALUES (?1, ?2, ?3)",
            params![id, network_id, tx_json],
        )?;
        Ok(rows > 0)
    }

    pub fn get_unyt_settlement(&self, id: &str) -> Ad4mDbResult<Option<UnytSettlement>> {
        let row = self
            .conn
            .query_row(
                "SELECT id, status, tx_json, network_id, attempts, next_attempt_at, created_at, updated_at
                 FROM unyt_settlements WHERE id = ?1",
                params![id],
                |row| {
                    Ok(UnytSettlement {
                        id: row.get(0)?,
                        status: row.get(1)?,
                        tx_json: row.get(2)?,
                        network_id: row.get(3)?,
                        attempts: row.get(4)?,
                        next_attempt_at: row.get(5)?,
                        created_at: row.get(6)?,
                        updated_at: row.get(7)?,
                    })
                },
            )
            .optional()?;
        Ok(row)
    }

    /// The pending settlements a poll may retry now: due ones, oldest `next_attempt_at`
    /// first, at most `limit`, of `network_id` only — filtered before the LIMIT so rows of
    /// another network cannot take its slots — a backlog cannot starve the rest of the poll.
    pub fn due_unyt_settlements(
        &self,
        network_id: &str,
        limit: i64,
    ) -> Ad4mDbResult<Vec<UnytSettlement>> {
        let mut stmt = self.conn.prepare(
            "SELECT id, status, tx_json, network_id, attempts, next_attempt_at, created_at, updated_at
             FROM unyt_settlements
             WHERE status = 'pending' AND network_id = ?1 AND COALESCE(next_attempt_at, created_at) <= datetime('now')
             ORDER BY COALESCE(next_attempt_at, created_at) ASC
             LIMIT ?2",
        )?;
        let rows = stmt
            .query_map(params![network_id, limit], |row| {
                Ok(UnytSettlement {
                    id: row.get(0)?,
                    status: row.get(1)?,
                    tx_json: row.get(2)?,
                    network_id: row.get(3)?,
                    attempts: row.get(4)?,
                    next_attempt_at: row.get(5)?,
                    created_at: row.get(6)?,
                    updated_at: row.get(7)?,
                })
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    /// Credits `email` with `amount`, marks the settlement `id` settled and completes the
    /// tracked payment request `request_hash` — all in one transaction, so no restart or
    /// redelivery can land between the credit and its marks. A settlement that is
    /// `settled` already adds no credit (`false`); a `settled` row may still complete its
    /// request, which the settle that won may not have known. The row must have been
    /// recorded ([`Ad4mDb::record_unyt_settlement`]); a missing row is an error, so the
    /// caller keeps the payment pending instead of crediting without a dedup guard.
    pub fn settle_incoming_payment(
        &self,
        id: &str,
        email: &str,
        amount: f64,
        request_hash: Option<&str>,
    ) -> Ad4mDbResult<bool> {
        Self::validate_credit_amount(amount)?;
        let tx = self.conn.unchecked_transaction()?;
        let status: Option<String> = tx
            .query_row(
                "SELECT status FROM unyt_settlements WHERE id = ?1",
                params![id],
                |row| row.get(0),
            )
            .optional()?;
        let status = status.ok_or_else(|| anyhow::anyhow!("No Unyt settlement {}", id))?;
        if !Self::settle_needs_credit_on(&tx, id, &status, request_hash)? {
            tx.commit()?;
            return Ok(false);
        }
        Self::add_user_credits_on(&tx, email, amount)?;
        tx.execute(
            "UPDATE unyt_settlements SET status = 'settled', updated_at = datetime('now') WHERE id = ?1",
            params![id],
        )?;
        if let Some(hash) = request_hash {
            Self::complete_payment_request_on(&tx, hash)?;
        }
        tx.commit()?;
        Ok(true)
    }

    /// [`Ad4mDb::settle_incoming_payment`] for a tracked request, whose payer is named by
    /// DID: the DID's user is resolved inside the settle transaction, so an import that
    /// moves a username to another DID cannot redirect the credit between the lookup and
    /// the write. `Some(username)` when this call credited it, `None` when the settlement
    /// was settled already; no user with that DID is an error and the payment stays pending.
    pub fn settle_incoming_payment_for_did(
        &self,
        id: &str,
        did: &str,
        amount: f64,
        request_hash: Option<&str>,
    ) -> Ad4mDbResult<Option<String>> {
        Self::validate_credit_amount(amount)?;
        let tx = self.conn.unchecked_transaction()?;
        let status: Option<String> = tx
            .query_row(
                "SELECT status FROM unyt_settlements WHERE id = ?1",
                params![id],
                |row| row.get(0),
            )
            .optional()?;
        let status = status.ok_or_else(|| anyhow::anyhow!("No Unyt settlement {}", id))?;
        if !Self::settle_needs_credit_on(&tx, id, &status, request_hash)? {
            tx.commit()?;
            return Ok(None);
        }
        let username: String = tx
            .query_row(
                "SELECT username FROM users WHERE did = ?1 AND did != '' ORDER BY username LIMIT 1",
                params![did],
                |row| row.get(0),
            )
            .optional()?
            .ok_or_else(|| anyhow::anyhow!("No user row for agent {}", did))?;
        Self::add_user_credits_on(&tx, &username, amount)?;
        tx.execute(
            "UPDATE unyt_settlements SET status = 'settled', updated_at = datetime('now') WHERE id = ?1",
            params![id],
        )?;
        if let Some(hash) = request_hash {
            Self::complete_payment_request_on(&tx, hash)?;
        }
        tx.commit()?;
        Ok(Some(username))
    }

    /// The compare-and-set step of a settle, run inside the settle transaction on the
    /// state read there (never on a state read before it, so a restore in between is
    /// seen): `true` when the caller must credit. A `settled` row adds no credit but may
    /// complete its request, which the settle that won may not have known. A row whose
    /// tracked request is `completed` in this same state was paid by the tracked path,
    /// so the row is closed without a second credit. Every no-credit write happens here,
    /// in the caller's transaction, and none is ever made by a separate follow-up write.
    fn settle_needs_credit_on(
        tx: &Connection,
        id: &str,
        status: &str,
        request_hash: Option<&str>,
    ) -> Ad4mDbResult<bool> {
        if status == "settled" {
            if let Some(hash) = request_hash {
                Self::complete_payment_request_on(tx, hash)?;
            }
            return Ok(false);
        }
        if let Some(hash) = request_hash {
            let request_status: Option<String> = tx
                .query_row(
                    "SELECT status FROM payment_requests WHERE proposal_action_hash = ?1",
                    params![hash],
                    |row| row.get(0),
                )
                .optional()?;
            if request_status.as_deref() == Some("completed") {
                tx.execute(
                    "UPDATE unyt_settlements SET status = 'settled', updated_at = datetime('now')
                     WHERE id = ?1 AND status = ?2",
                    params![id, status],
                )?;
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// Marks a settlement that can never pay a local user, so a redelivered signal does
    /// not reprocess it. An `ignored` row keeps its place as a dedup guard.
    pub fn ignore_unyt_settlement(&self, id: &str) -> Ad4mDbResult<()> {
        self.conn.execute(
            "UPDATE unyt_settlements SET status = 'ignored', updated_at = datetime('now')
             WHERE id = ?1 AND status = 'pending'",
            params![id],
        )?;
        Ok(())
    }

    /// Counts a failed processing attempt and backs off the next retry
    /// ([`retry_backoff_secs`]).
    pub fn note_unyt_settlement_attempt(&self, id: &str) -> Ad4mDbResult<()> {
        let tx = self.conn.unchecked_transaction()?;
        let attempts: Option<i64> = tx
            .query_row(
                "SELECT attempts FROM unyt_settlements WHERE id = ?1",
                params![id],
                |row| row.get(0),
            )
            .optional()?;
        let attempts = attempts.ok_or_else(|| anyhow::anyhow!("No Unyt settlement {}", id))?;
        tx.execute(
            "UPDATE unyt_settlements
             SET attempts = attempts + 1,
                 next_attempt_at = datetime('now', '+' || ?2 || ' seconds'),
                 updated_at = datetime('now')
             WHERE id = ?1",
            params![id, retry_backoff_secs(attempts)],
        )?;
        tx.commit()?;
        Ok(())
    }

    pub(super) fn export_unyt_settlements(&self) -> Ad4mDbResult<Vec<serde_json::Value>> {
        let rows = self
            .conn
            .prepare(
                "SELECT id, status, tx_json, network_id, attempts, next_attempt_at, created_at, updated_at
                 FROM unyt_settlements",
            )?
            .query_map([], |row| {
                Ok(serde_json::json!({
                    "id": row.get::<_, String>(0)?,
                    "status": row.get::<_, String>(1)?,
                    "tx_json": row.get::<_, String>(2)?,
                    "network_id": row.get::<_, String>(3)?,
                    "attempts": row.get::<_, i64>(4)?,
                    "next_attempt_at": row.get::<_, Option<String>>(5)?,
                    "created_at": row.get::<_, String>(6)?,
                    "updated_at": row.get::<_, String>(7)?,
                }))
            })?
            .collect::<Result<Vec<_>, _>>()?;
        Ok(rows)
    }

    /// Replaces the whole settlement ledger with a snapshot's rows. Runs inside the
    /// import's billing transaction ([`Ad4mDb::import_from_json`]), so the ledger and the
    /// users' balances always come from the same snapshot; the caller refuses a snapshot
    /// that carries no ledger at all. A row that cannot be stored as it was exported fails
    /// the restore instead of being skipped: a missing dedup row could credit a settled
    /// payment again.
    pub(super) fn replace_unyt_settlements(&self, rows: &serde_json::Value) -> Ad4mDbResult<()> {
        let rows: Vec<serde_json::Value> = serde_json::from_value(rows.clone())
            .map_err(|e| anyhow::anyhow!("Invalid unyt_settlements in import: {}", e))?;
        self.conn.execute("DELETE FROM unyt_settlements", [])?;
        for row in rows {
            let id = row["id"]
                .as_str()
                .ok_or_else(|| anyhow::anyhow!("unyt_settlement without an id in import"))?;
            let status = row["status"].as_str().ok_or_else(|| {
                anyhow::anyhow!("unyt_settlement {} without status in import", id)
            })?;
            if !matches!(status, "pending" | "settled" | "ignored") {
                return Err(anyhow::anyhow!(
                    "unyt_settlement {} has unknown status {:?} in import",
                    id,
                    status
                ));
            }
            // A row without its network or transaction could never be retried (the poll
            // selects by network and replays the transaction), so it fails the import.
            let tx_json = row["tx_json"]
                .as_str()
                .filter(|v| !v.is_empty())
                .ok_or_else(|| {
                    anyhow::anyhow!("unyt_settlement {} without tx_json in import", id)
                })?;
            // The poll parses tx_json as JSON and ignores a row that fails; reject it here,
            // before the commit, so the obligation is not silently dropped.
            serde_json::from_str::<serde_json::Value>(tx_json).map_err(|e| {
                anyhow::anyhow!(
                    "unyt_settlement {} has invalid tx_json in import: {}",
                    id,
                    e
                )
            })?;
            let network_id = row["network_id"]
                .as_str()
                .filter(|v| !v.is_empty())
                .ok_or_else(|| {
                    anyhow::anyhow!("unyt_settlement {} without network_id in import", id)
                })?;
            let attempts = row["attempts"].as_i64().ok_or_else(|| {
                anyhow::anyhow!("unyt_settlement {} without attempts in import", id)
            })?;
            let created_at = row["created_at"].as_str().ok_or_else(|| {
                anyhow::anyhow!("unyt_settlement {} without created_at in import", id)
            })?;
            let updated_at = row["updated_at"].as_str().ok_or_else(|| {
                anyhow::anyhow!("unyt_settlement {} without updated_at in import", id)
            })?;
            self.conn.execute(
                "INSERT INTO unyt_settlements
                 (id, status, tx_json, network_id, attempts, next_attempt_at, created_at, updated_at)
                 VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)",
                params![
                    id,
                    status,
                    tx_json,
                    network_id,
                    attempts,
                    row["next_attempt_at"].as_str(),
                    created_at,
                    updated_at
                ],
            )?;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn db() -> Ad4mDb {
        Ad4mDb::new(":memory:").unwrap()
    }

    fn user(db: &Ad4mDb, email: &str) {
        db.add_user(email, "did:key:unyt-settle-test", "hash")
            .unwrap();
        db.set_user_credits(email, 0.0).unwrap();
    }

    fn settlement(db: &Ad4mDb, id: &str) -> UnytSettlement {
        db.get_unyt_settlement(id).unwrap().expect(id)
    }

    /// A row recorded twice keeps the first outcome: the table is the dedup guard for a
    /// redelivered one-shot signal.
    #[test]
    fn a_recorded_settlement_is_returned_as_a_duplicate() {
        let db = db();
        assert!(db.record_unyt_settlement("net:tx-1", "net", "{}").unwrap());
        assert!(!db.record_unyt_settlement("net:tx-1", "net", "{}").unwrap());
        assert_eq!(settlement(&db, "net:tx-1").status, "pending");
        // And stays one after the outcome changed.
        db.ignore_unyt_settlement("net:tx-1").unwrap();
        assert!(!db.record_unyt_settlement("net:tx-1", "net", "{}").unwrap());
        assert_eq!(settlement(&db, "net:tx-1").status, "ignored");
    }

    /// The credit, the settled mark and the tracked request's completion land in one
    /// transaction, and a second settle of the same id adds no credit.
    #[test]
    fn settling_credits_once_and_completes_the_request_atomically() {
        let db = db();
        user(&db, "host@t");
        db.add_user("payer@t", "did:key:payer", "hash").unwrap();
        db.create_payment_request("did:key:payer", "12.5", "uhCkkproposal")
            .unwrap();
        db.record_unyt_settlement("net:uhCkkproposal", "net", "{}")
            .unwrap();

        assert!(db
            .settle_incoming_payment("net:uhCkkproposal", "host@t", 12.5, Some("uhCkkproposal"))
            .unwrap());
        assert_eq!(db.get_user_credits("host@t").unwrap(), 12.5);
        assert_eq!(settlement(&db, "net:uhCkkproposal").status, "settled");
        assert_eq!(
            db.get_payment_request_by_hash("uhCkkproposal")
                .unwrap()
                .unwrap()
                .status,
            "completed"
        );

        // A redelivery settles as a no-op: no second credit, no status change.
        assert!(!db
            .settle_incoming_payment("net:uhCkkproposal", "host@t", 12.5, Some("uhCkkproposal"))
            .unwrap());
        assert_eq!(db.get_user_credits("host@t").unwrap(), 12.5);
    }

    /// A settle that cannot credit (the user's row is gone) leaves the row pending, so the
    /// poll retries the payment instead of losing it.
    #[test]
    fn a_failed_settle_keeps_the_settlement_pending() {
        let db = db();
        db.record_unyt_settlement("net:tx-1", "net", "{}").unwrap();
        assert!(db
            .settle_incoming_payment("net:tx-1", "nobody@t", 1.0, None)
            .is_err());
        assert_eq!(settlement(&db, "net:tx-1").status, "pending");
    }

    /// Foreign-network rows are filtered in SQL before the LIMIT: ten older foreign due
    /// rows cannot take the slots of the one eligible row.
    #[test]
    fn foreign_network_rows_do_not_take_the_batch_slots() {
        let db = db();
        for n in 0..10 {
            let id = format!("other:old-{n}");
            db.record_unyt_settlement(&id, "other", "{}").unwrap();
            db.conn
                .execute(
                    "UPDATE unyt_settlements SET created_at = datetime('now', '-1 day') WHERE id = ?1",
                    params![id],
                )
                .unwrap();
        }
        db.record_unyt_settlement("net:mine", "net", "{}").unwrap();
        let due = db.due_unyt_settlements("net", 10).unwrap();
        assert_eq!(due.len(), 1);
        assert_eq!(due[0].id, "net:mine");
        assert_eq!(db.due_unyt_settlements("other", 10).unwrap().len(), 10);
    }

    /// A settlement without a recorded row is refused: crediting without the dedup row
    /// would break the exactly-once guarantee.
    #[test]
    fn a_settle_without_a_row_is_refused() {
        let db = db();
        user(&db, "host@t");
        assert!(db
            .settle_incoming_payment("net:never-recorded", "host@t", 1.0, None)
            .is_err());
        assert_eq!(db.get_user_credits("host@t").unwrap(), 0.0);
    }

    /// Only due pending rows are retried, oldest first, and a failed attempt backs off the
    /// next one exponentially.
    #[test]
    fn a_failed_attempt_backs_off_and_only_due_rows_are_retried() {
        let db = db();
        db.record_unyt_settlement("net:old", "net", "{}").unwrap();
        db.record_unyt_settlement("net:new", "net", "{}").unwrap();
        assert_eq!(
            db.due_unyt_settlements("net", 10)
                .unwrap()
                .iter()
                .map(|row| row.id.as_str())
                .collect::<Vec<_>>(),
            vec!["net:old", "net:new"],
        );

        db.note_unyt_settlement_attempt("net:old").unwrap();
        let row = settlement(&db, "net:old");
        assert_eq!(row.attempts, 1);
        assert!(row.next_attempt_at.is_some());
        // The backed-off row is no longer due; the untried one still is.
        assert_eq!(
            db.due_unyt_settlements("net", 10)
                .unwrap()
                .iter()
                .map(|r| r.id.as_str())
                .collect::<Vec<_>>(),
            vec!["net:new"],
        );
        // Until its backoff passes, a bounded poll takes at most `limit` due rows.
        db.note_unyt_settlement_attempt("net:new").unwrap();
        db.record_unyt_settlement("net:due", "net", "{}").unwrap();
        assert_eq!(db.due_unyt_settlements("net", 1).unwrap().len(), 1);

        // The backoff doubles per attempt and stops at the cap.
        for expected in [2, 3, 4, 5, 6, 7, 8] {
            db.note_unyt_settlement_attempt("net:old").unwrap();
            assert_eq!(settlement(&db, "net:old").attempts, expected);
        }
        assert_eq!(retry_backoff_secs(0), 30);
        assert_eq!(retry_backoff_secs(3), 240);
        assert_eq!(retry_backoff_secs(7), 3600);
        assert_eq!(retry_backoff_secs(100), 3600);
    }

    /// An export carries every settlement, and an import of it keeps the dedup guard: a
    /// settled row imported into a fresh database still blocks a second credit.
    #[test]
    fn export_and_import_keep_the_dedup_guard() {
        let db = db();
        user(&db, "host@t");
        db.record_unyt_settlement("net:tx-1", "net", r#"{"id":"tx-1"}"#)
            .unwrap();
        db.settle_incoming_payment("net:tx-1", "host@t", 5.0, None)
            .unwrap();

        let snapshot = db.export_all_to_json().unwrap();
        let moved = Ad4mDb::new(":memory:").unwrap();
        moved.import_from_json(snapshot, None).unwrap();
        assert_eq!(settlement(&moved, "net:tx-1").status, "settled");
        assert_eq!(moved.get_user_credits("host@t").unwrap(), 5.0);

        assert!(!moved
            .settle_incoming_payment("net:tx-1", "host@t", 5.0, None)
            .unwrap());
        assert_eq!(moved.get_user_credits("host@t").unwrap(), 5.0);
    }

    /// The poll's path over a pending row: what `retry_due_settlements` does per due row
    /// once the conductor answers.
    fn poll(db: &Ad4mDb, email: &str, amount: f64) {
        for row in db.due_unyt_settlements("net", 10).unwrap() {
            db.settle_incoming_payment(&row.id, email, amount, None)
                .unwrap();
        }
    }

    /// Restore direction 1: the target settled X (balance B+x); an older snapshot has X
    /// pending and balance B. The restore takes both from the snapshot, so the poll
    /// credits X exactly once: B+x, not B (lost credit behind the local settled row).
    #[test]
    fn restoring_an_older_snapshot_over_a_settled_row_recovers_the_credit_once() {
        const B: f64 = 10.0;
        const X: f64 = 2.5;
        let old = db();
        user(&old, "host@t");
        old.set_user_credits("host@t", B).unwrap();
        old.record_unyt_settlement("net:x", "net", "{}").unwrap();
        let snapshot = old.export_all_to_json().unwrap();

        let target = db();
        user(&target, "host@t");
        target.set_user_credits("host@t", B).unwrap();
        target.record_unyt_settlement("net:x", "net", "{}").unwrap();
        assert!(target
            .settle_incoming_payment("net:x", "host@t", X, None)
            .unwrap());
        assert_eq!(target.get_user_credits("host@t").unwrap(), B + X);

        target.import_from_json(snapshot, None).unwrap();
        assert_eq!(target.get_user_credits("host@t").unwrap(), B);
        assert_eq!(settlement(&target, "net:x").status, "pending");

        poll(&target, "host@t", X);
        assert_eq!(target.get_user_credits("host@t").unwrap(), B + X);
        poll(&target, "host@t", X);
        assert!(!target
            .settle_incoming_payment("net:x", "host@t", X, None)
            .unwrap());
        assert_eq!(target.get_user_credits("host@t").unwrap(), B + X);
    }

    /// Restore direction 2: the target has X pending (balance B); the snapshot has X
    /// settled and B+x. The restore takes the settled row with the balance, so a
    /// redelivery or a poll adds no second credit.
    #[test]
    fn restoring_a_settled_snapshot_over_a_pending_row_does_not_credit_twice() {
        const B: f64 = 10.0;
        const X: f64 = 2.5;
        let newer = db();
        user(&newer, "host@t");
        newer.set_user_credits("host@t", B).unwrap();
        newer.record_unyt_settlement("net:x", "net", "{}").unwrap();
        newer
            .settle_incoming_payment("net:x", "host@t", X, None)
            .unwrap();
        let snapshot = newer.export_all_to_json().unwrap();

        let target = db();
        user(&target, "host@t");
        target.set_user_credits("host@t", B).unwrap();
        target.record_unyt_settlement("net:x", "net", "{}").unwrap();

        target.import_from_json(snapshot, None).unwrap();
        assert_eq!(target.get_user_credits("host@t").unwrap(), B + X);
        assert_eq!(settlement(&target, "net:x").status, "settled");

        // Redelivery: the signal is recorded already and settles as a no-op.
        assert!(!target.record_unyt_settlement("net:x", "net", "{}").unwrap());
        assert!(!target
            .settle_incoming_payment("net:x", "host@t", X, None)
            .unwrap());
        poll(&target, "host@t", X);
        assert_eq!(target.get_user_credits("host@t").unwrap(), B + X);
    }

    /// A target-only settlement row does not survive a restore: the ledger is the
    /// snapshot's, and an invalid snapshot row rolls the balances back too.
    #[test]
    fn a_restore_replaces_the_ledger_and_fails_as_a_whole() {
        let target = db();
        user(&target, "host@t");
        target.set_user_credits("host@t", 7.0).unwrap();
        target
            .record_unyt_settlement("net:local", "net", "{}")
            .unwrap();

        let snapshot = serde_json::json!({
            "users": [{"username": "host@t", "did": "did:key:unyt-settle-test",
                       "password_hash": "x", "remaining_credits": 1.0}],
            "unyt_settlements": [{"id": "net:bad", "status": "bogus", "tx_json": "{}",
                                  "network_id": "net"}],
        });
        assert!(target.import_from_json(snapshot, None).is_err());
        assert_eq!(target.get_user_credits("host@t").unwrap(), 7.0);
        assert_eq!(settlement(&target, "net:local").status, "pending");

        let snapshot = serde_json::json!({
            "users": [{"username": "host@t", "did": "did:key:unyt-settle-test",
                       "password_hash": "x", "remaining_credits": 1.0}],
            "unyt_settlements": [],
        });
        target.import_from_json(snapshot, None).unwrap();
        assert_eq!(target.get_user_credits("host@t").unwrap(), 1.0);
        assert!(target.get_unyt_settlement("net:local").unwrap().is_none());
    }

    /// Every exported field is required: a settlement or request row that lacks one (or
    /// has an empty network or transaction) fails the import and rolls the billing state
    /// back. No field gets a default.
    #[test]
    fn a_row_missing_a_required_field_fails_the_import() {
        let target = db();
        user(&target, "host@t");
        target.set_user_credits("host@t", 7.0).unwrap();
        let row = serde_json::json!({"id": "net:x", "status": "pending", "tx_json": "{}",
            "network_id": "net", "attempts": 0, "next_attempt_at": null,
            "created_at": "2026-01-01 00:00:00", "updated_at": "2026-01-01 00:00:00"});
        let request = serde_json::json!({"agent_did": "did:key:unyt-settle-test",
            "amount_hot": "4", "proposal_action_hash": "uhCkkX", "status": "pending",
            "created_at": "2026-01-01 00:00:00", "completed_at": null});
        let mut bad = Vec::new();
        for field in [
            "id",
            "status",
            "tx_json",
            "network_id",
            "attempts",
            "created_at",
            "updated_at",
        ] {
            let mut r = row.clone();
            r.as_object_mut().unwrap().remove(field);
            bad.push((r, request.clone()));
        }
        for (field, empty) in [
            ("network_id", serde_json::json!("")),
            ("tx_json", serde_json::json!("")),
        ] {
            let mut r = row.clone();
            r[field] = empty;
            bad.push((r, request.clone()));
        }
        for field in [
            "agent_did",
            "amount_hot",
            "proposal_action_hash",
            "status",
            "created_at",
        ] {
            let mut q = request.clone();
            q.as_object_mut().unwrap().remove(field);
            bad.push((row.clone(), q));
        }
        // The complete rows import.
        let snapshot = serde_json::json!({
            "users": [{"username": "host@t", "did": "did:key:unyt-settle-test",
                       "password_hash": "x", "remaining_credits": 7.0}],
            "unyt_settlements": [row], "payment_requests": [request],
        });
        target.import_from_json(snapshot, None).unwrap();
        for (bad_row, bad_request) in bad {
            let snapshot = serde_json::json!({
                "users": [{"username": "host@t", "did": "did:key:unyt-settle-test",
                           "password_hash": "x", "remaining_credits": 1.0}],
                "unyt_settlements": [bad_row],
                "payment_requests": [bad_request],
            });
            assert!(target.import_from_json(snapshot, None).is_err());
            assert_eq!(target.get_user_credits("host@t").unwrap(), 7.0);
            assert_eq!(settlement(&target, "net:x").status, "pending");
        }
    }

    /// A row whose status is missing or is not a string is refused: importing it as
    /// `pending` under a balance that already contains its payment would let the poll
    /// credit that payment again.
    #[test]
    fn a_settlement_row_without_a_status_string_fails_the_import() {
        let target = db();
        user(&target, "host@t");
        target.set_user_credits("host@t", 7.0).unwrap();
        target
            .record_unyt_settlement("net:local", "net", "{}")
            .unwrap();
        for bad in [
            serde_json::json!({"id": "net:x", "tx_json": "{}", "network_id": "net"}),
            serde_json::json!({"id": "net:x", "status": null, "tx_json": "{}", "network_id": "net"}),
            serde_json::json!({"id": "net:x", "status": 1, "tx_json": "{}", "network_id": "net"}),
            serde_json::json!({"id": "net:x", "status": true, "tx_json": "{}", "network_id": "net"}),
        ] {
            let snapshot = serde_json::json!({
                "users": [{"username": "host@t", "did": "did:key:unyt-settle-test",
                           "password_hash": "x", "remaining_credits": 1.0}],
                "unyt_settlements": [bad],
            });
            assert!(
                target.import_from_json(snapshot, None).is_err(),
                "{bad} must fail"
            );
            assert_eq!(target.get_user_credits("host@t").unwrap(), 7.0);
            assert_eq!(settlement(&target, "net:local").status, "pending");
        }
    }

    /// An import that carries balances but no settlement ledger is refused, and nothing is
    /// written: an export from before the table existed would otherwise restore a balance
    /// that already contains a payment and delete the dedup row that keeps a redelivery
    /// from crediting it again. An explicit empty ledger still replaces the ledger.
    #[test]
    fn an_import_without_a_ledger_keeps_the_settlement_history() {
        const B: f64 = 10.0;
        const X: f64 = 2.5;
        let target = db();
        user(&target, "host@t");
        target.set_user_credits("host@t", B).unwrap();
        target.record_unyt_settlement("net:x", "net", "{}").unwrap();
        assert!(target
            .settle_incoming_payment("net:x", "host@t", X, None)
            .unwrap());
        assert_eq!(target.get_user_credits("host@t").unwrap(), B + X);

        // The older export: the balance that already contains the payment, no ledger.
        for no_ledger in [
            serde_json::json!({
                "users": [{"username": "host@t", "did": "did:key:unyt-settle-test",
                           "password_hash": "x", "remaining_credits": B + X}],
            }),
            serde_json::json!({
                "users": [{"username": "host@t", "did": "did:key:unyt-settle-test",
                           "password_hash": "x", "remaining_credits": B + X}],
                "unyt_settlements": null,
            }),
        ] {
            assert!(target.import_from_json(no_ledger, None).is_err());
            assert_eq!(target.get_user_credits("host@t").unwrap(), B + X);
            assert_eq!(settlement(&target, "net:x").status, "settled");
            // The dedup guard still holds: a redelivery pays nothing.
            assert!(!target.record_unyt_settlement("net:x", "net", "{}").unwrap());
            assert!(!target
                .settle_incoming_payment("net:x", "host@t", X, None)
                .unwrap());
            assert_eq!(target.get_user_credits("host@t").unwrap(), B + X);
        }
    }

    /// A non-numeric balance fails the import as a whole (rollback); null is a balance
    /// not set yet and imports as NULL.
    #[test]
    fn a_non_numeric_remaining_credits_fails_the_import() {
        let target = db();
        user(&target, "host@t");
        target.set_user_credits("host@t", 7.0).unwrap();
        target
            .record_unyt_settlement("net:local", "net", "{}")
            .unwrap();
        for bad in [
            serde_json::json!("12"),
            serde_json::json!(true),
            serde_json::json!({}),
        ] {
            let snapshot = serde_json::json!({
                "users": [{"username": "host@t", "did": "did:key:unyt-settle-test",
                           "password_hash": "x", "remaining_credits": bad}],
                "unyt_settlements": [],
            });
            assert!(
                target.import_from_json(snapshot, None).is_err(),
                "{bad} must fail"
            );
            assert_eq!(target.get_user_credits("host@t").unwrap(), 7.0);
            assert!(target.get_unyt_settlement("net:local").unwrap().is_some());
        }
        let snapshot = serde_json::json!({
            "users": [{"username": "host@t", "did": "did:key:unyt-settle-test",
                       "password_hash": "x", "remaining_credits": null}],
            "unyt_settlements": [],
        });
        target.import_from_json(snapshot, None).unwrap();
        assert!(target.get_unyt_settlement("net:local").unwrap().is_none());
    }

    /// A pending row whose request is completed in the state the settle transaction
    /// reads is closed without a credit; once a restore makes the request pending again,
    /// the same transaction credits it.
    #[test]
    fn the_settle_transaction_decides_on_the_request_state_it_reads() {
        let db = db();
        db.add_user("payer@t", "did:key:payer", "hash").unwrap();
        db.set_user_credits("payer@t", 0.0).unwrap();
        db.create_payment_request("did:key:payer", "4", "uhCkkC")
            .unwrap();
        db.complete_payment_request("uhCkkC").unwrap();
        db.record_unyt_settlement("net:uhCkkC", "net", "{}")
            .unwrap();
        assert_eq!(
            db.settle_incoming_payment("net:uhCkkC", "payer@t", 4.0, Some("uhCkkC"))
                .unwrap(),
            false
        );
        assert_eq!(db.get_user_credits("payer@t").unwrap(), 0.0);
        assert_eq!(settlement(&db, "net:uhCkkC").status, "settled");
    }

    /// A poll over the due rows through the one settle transaction the service uses: it
    /// decides on the state it reads itself whether to credit or only close the row.
    fn poll_tracked(db: &Ad4mDb, hash: &str, did: &str, amount: f64) {
        for row in db.due_unyt_settlements("net", 10).unwrap() {
            db.settle_incoming_payment_for_did(&row.id, did, amount, Some(hash))
                .unwrap();
        }
    }

    fn request_status(db: &Ad4mDb, hash: &str) -> String {
        db.get_payment_request_by_hash(hash)
            .unwrap()
            .unwrap()
            .status
    }

    /// A full rollback restores the tracked request with the balance and the ledger: the
    /// target completed R / settled S at B+x, the snapshot has R and S pending at B. The
    /// poll after the restore credits x exactly once and ends R completed, S settled.
    #[test]
    fn restoring_a_pending_tracked_request_over_a_completed_one_credits_once() {
        const B: f64 = 10.0;
        const X: f64 = 4.0;
        let setup = |db: &Ad4mDb| {
            db.add_user("payer@t", "did:key:payer", "hash").unwrap();
            db.set_user_credits("payer@t", B).unwrap();
            db.create_payment_request("did:key:payer", "4", "uhCkkR")
                .unwrap();
            db.record_unyt_settlement("net:uhCkkR", "net", "{}")
                .unwrap();
        };
        let old = db();
        setup(&old);
        let snapshot = old.export_all_to_json().unwrap();

        let target = db();
        setup(&target);
        poll_tracked(&target, "uhCkkR", "did:key:payer", X);
        assert_eq!(target.get_user_credits("payer@t").unwrap(), B + X);
        assert_eq!(request_status(&target, "uhCkkR"), "completed");
        assert_eq!(settlement(&target, "net:uhCkkR").status, "settled");

        target.import_from_json(snapshot, None).unwrap();
        assert_eq!(target.get_user_credits("payer@t").unwrap(), B);
        assert_eq!(request_status(&target, "uhCkkR"), "pending");
        assert_eq!(settlement(&target, "net:uhCkkR").status, "pending");

        poll_tracked(&target, "uhCkkR", "did:key:payer", X);
        poll_tracked(&target, "uhCkkR", "did:key:payer", X);
        assert_eq!(target.get_user_credits("payer@t").unwrap(), B + X);
        assert_eq!(request_status(&target, "uhCkkR"), "completed");
        assert_eq!(settlement(&target, "net:uhCkkR").status, "settled");
    }

    /// Lal P2 (#2075): a complete older snapshot taken before a user existed must not
    /// strip that user's dedup history while their balance stays. The import is refused
    /// before any write, names the user, and a redelivery still credits nothing twice.
    #[test]
    fn a_snapshot_without_a_target_user_with_history_is_refused_and_changes_nothing() {
        let old = db();
        user(&old, "host@t");
        old.set_user_credits("host@t", 3.0).unwrap();
        old.record_unyt_settlement("net:old", "net", "{}").unwrap();
        let snapshot = old.export_all_to_json().unwrap();

        let target = db();
        user(&target, "host@t");
        target.set_user_credits("host@t", 3.0).unwrap();
        target.add_user("payer@t", "did:key:payer", "hash").unwrap();
        target.set_user_credits("payer@t", 0.0).unwrap();
        target
            .create_payment_request("did:key:payer", "4", "uhCkkT")
            .unwrap();
        target
            .record_unyt_settlement("net:uhCkkT", "net", "{}")
            .unwrap();
        assert!(target
            .settle_incoming_payment_for_did("net:uhCkkT", "did:key:payer", 4.0, Some("uhCkkT"))
            .unwrap()
            .is_some());

        let mut no_users = snapshot.clone();
        no_users.as_object_mut().unwrap().remove("users");
        let mut empty_users = snapshot.clone();
        empty_users["users"] = serde_json::json!([]);
        for snap in [snapshot, no_users, empty_users] {
            let err = target.import_from_json(snap, None).unwrap_err().to_string();
            assert!(err.contains("payer@t"), "{err}");
            assert_eq!(target.get_user_credits("payer@t").unwrap(), 4.0);
            assert_eq!(target.get_user_credits("host@t").unwrap(), 3.0);
            assert_eq!(settlement(&target, "net:uhCkkT").status, "settled");
            assert!(target.get_unyt_settlement("net:old").unwrap().is_none());
            assert_eq!(request_status(&target, "uhCkkT"), "completed");
        }
        // The redelivery is still a no-op.
        assert!(!target
            .record_unyt_settlement("net:uhCkkT", "net", "{}")
            .unwrap());
        assert!(target
            .settle_incoming_payment_for_did("net:uhCkkT", "did:key:payer", 4.0, Some("uhCkkT"))
            .unwrap()
            .is_none());
        assert_eq!(target.get_user_credits("payer@t").unwrap(), 4.0);
    }

    /// Positive case: a snapshot that names every target user restores, including a
    /// zero-balance one; an omitted zero-balance user is refused (see below).
    #[test]
    fn a_snapshot_naming_every_target_user_restores() {
        let newer = db();
        user(&newer, "host@t");
        newer.add_user("payer@t", "did:key:payer", "hash").unwrap();
        newer.set_user_credits("payer@t", 4.0).unwrap();
        newer.add_user("idle@t", "did:key:idle", "hash").unwrap();
        newer.set_user_credits("idle@t", 0.0).unwrap();
        newer.record_unyt_settlement("net:a", "net", "{}").unwrap();
        let snapshot = newer.export_all_to_json().unwrap();

        let target = db();
        user(&target, "host@t");
        target.add_user("payer@t", "did:key:payer", "hash").unwrap();
        target.set_user_credits("payer@t", 9.0).unwrap();
        target.add_user("idle@t", "did:key:idle", "hash").unwrap();
        target.set_user_credits("idle@t", 0.0).unwrap();

        target.import_from_json(snapshot, None).unwrap();
        assert_eq!(target.get_user_credits("payer@t").unwrap(), 4.0);
        assert_eq!(settlement(&target, "net:a").status, "pending");
    }

    /// Target with host@t and a zero-balance idle@t (no tracked request). Snapshot from
    /// a db with host@t only.
    fn target_with_idle_user_and_snapshot() -> (Ad4mDb, serde_json::Value) {
        let old = db();
        user(&old, "host@t");
        old.record_unyt_settlement("net:old", "net", "{}").unwrap();
        let snapshot = old.export_all_to_json().unwrap();
        let target = db();
        user(&target, "host@t");
        target.add_user("idle@t", "did:key:idle", "hash").unwrap();
        target.set_user_credits("idle@t", 0.0).unwrap();
        (target, snapshot)
    }

    /// Lal P2 on ebc0d6997: a zero-balance user with no tracked request but a pending
    /// ad-hoc settlement (rows are not per user) is omitted: refused, nothing changed.
    #[test]
    fn an_omitted_zero_balance_user_with_a_pending_ad_hoc_settlement_is_refused() {
        let (target, snapshot) = target_with_idle_user_and_snapshot();
        target
            .record_unyt_settlement("net:adhoc", "net", "{}")
            .unwrap();
        let err = target
            .import_from_json(snapshot, None)
            .unwrap_err()
            .to_string();
        assert!(err.contains("idle@t"), "{err}");
        assert_eq!(settlement(&target, "net:adhoc").status, "pending");
        assert!(target.get_unyt_settlement("net:old").unwrap().is_none());
    }

    /// Same, with spent ad-hoc dedup history: credited, then spent down to zero.
    #[test]
    fn an_omitted_zero_balance_user_with_spent_ad_hoc_dedup_history_is_refused() {
        let (target, snapshot) = target_with_idle_user_and_snapshot();
        target
            .record_unyt_settlement("net:spent", "net", "{}")
            .unwrap();
        assert!(target
            .settle_incoming_payment_for_did("net:spent", "did:key:idle", 2.0, None)
            .unwrap()
            .is_some());
        target.set_user_credits("idle@t", 0.0).unwrap();
        let err = target
            .import_from_json(snapshot, None)
            .unwrap_err()
            .to_string();
        assert!(err.contains("idle@t"), "{err}");
        assert_eq!(settlement(&target, "net:spent").status, "settled");
        // The redelivery still credits nothing.
        assert!(target
            .settle_incoming_payment_for_did("net:spent", "did:key:idle", 2.0, None)
            .unwrap()
            .is_none());
        assert_eq!(target.get_user_credits("idle@t").unwrap(), 0.0);
    }

    /// A missing or empty `users` section is refused atomically when the target has users.
    #[test]
    fn missing_or_empty_users_are_refused_with_nothing_changed() {
        let (target, snapshot) = target_with_idle_user_and_snapshot();
        target.set_user_credits("host@t", 5.0).unwrap();
        target
            .record_unyt_settlement("net:keep", "net", "{}")
            .unwrap();
        let mut no_users = snapshot.clone();
        no_users.as_object_mut().unwrap().remove("users");
        let mut empty_users = snapshot;
        empty_users["users"] = serde_json::json!([]);
        for snap in [no_users, empty_users] {
            let err = target.import_from_json(snap, None).unwrap_err().to_string();
            assert!(err.contains("host@t") && err.contains("idle@t"), "{err}");
            assert_eq!(target.get_user_credits("host@t").unwrap(), 5.0);
            assert_eq!(settlement(&target, "net:keep").status, "pending");
            assert!(target.get_unyt_settlement("net:old").unwrap().is_none());
        }
    }

    /// A bad user row fails the restore and rolls back balances, settlements and requests.
    #[test]
    fn a_bad_user_row_rolls_back_the_whole_billing_restore() {
        let target = db();
        target.add_user("payer@t", "did:key:payer", "hash").unwrap();
        target.set_user_credits("payer@t", 7.0).unwrap();
        target
            .create_payment_request("did:key:payer", "4", "uhCkkR")
            .unwrap();
        target
            .record_unyt_settlement("net:uhCkkR", "net", "{}")
            .unwrap();
        target
            .settle_incoming_payment_for_did("net:uhCkkR", "did:key:payer", 4.0, Some("uhCkkR"))
            .unwrap();
        target
            .record_unyt_settlement("net:local", "net", "{}")
            .unwrap();

        for bad_user in [
            serde_json::json!({"did": "did:key:x", "remaining_credits": 1.0}),
            serde_json::json!("not a user"),
        ] {
            let snapshot = serde_json::json!({
                "users": [
                    {"username": "payer@t", "did": "did:key:payer", "password_hash": "x", "remaining_credits": 1.0},
                    bad_user,
                ],
                "unyt_settlements": [{"id": "net:uhCkkR", "status": "pending", "tx_json": "{}", "network_id": "net"}],
                "payment_requests": [{"agent_did": "did:key:payer", "amount_hot": "4",
                                      "proposal_action_hash": "uhCkkR", "status": "pending",
                                      "created_at": "2026-01-01 00:00:00"}],
            });
            assert!(target.import_from_json(snapshot, None).is_err());
            assert_eq!(target.get_user_credits("payer@t").unwrap(), 11.0);
            assert_eq!(settlement(&target, "net:uhCkkR").status, "settled");
            assert_eq!(settlement(&target, "net:local").status, "pending");
            assert_eq!(request_status(&target, "uhCkkR"), "completed");
        }
    }

    /// A pending row with non-empty but invalid tx_json fails the import and rolls back.
    #[test]
    fn an_import_with_invalid_tx_json_rolls_back() {
        let db = db();
        db.add_user("payer@t", "did:key:payer", "hash").unwrap();
        db.set_user_credits("payer@t", 7.0).unwrap();
        db.create_payment_request("did:key:payer", "4", "uhCkkZ")
            .unwrap();
        db.record_unyt_settlement("net:keep", "net", "{}").unwrap();

        let snapshot = serde_json::json!({
            "users": [{"username": "payer@t", "did": "did:key:payer", "password_hash": "x", "remaining_credits": 99.0}],
            "unyt_settlements": [{"id": "net:bad", "status": "pending", "tx_json": "{", "network_id": "net"}],
            "payment_requests": [],
        });
        assert!(db.import_from_json(snapshot, None).is_err());
        assert_eq!(db.get_user_credits("payer@t").unwrap(), 7.0);
        assert_eq!(settlement(&db, "net:keep").status, "pending");
        assert_eq!(request_status(&db, "uhCkkZ"), "pending");
    }

    /// A tracked payment credits the user that holds the payer's DID at settle time, in
    /// the settle transaction: a username moved to another DID gets nothing.
    #[test]
    fn a_tracked_payment_credits_the_did_not_a_stale_username() {
        let db = db();
        db.add_user("payer@t", "did:key:payer", "hash").unwrap();
        db.set_user_credits("payer@t", 0.0).unwrap();
        db.create_payment_request("did:key:payer", "4", "uhCkkp")
            .unwrap();
        db.record_unyt_settlement("net:uhCkkp", "net", "{}")
            .unwrap();

        // An import replaces payer@t with another agent; the payer now has a new name.
        db.import_from_json(
            serde_json::json!({ "users": [
                {"username": "payer@t", "did": "did:key:other", "password_hash": "x", "remaining_credits": 0.0},
                {"username": "renamed@t", "did": "did:key:payer", "password_hash": "x", "remaining_credits": 0.0},
            ], "unyt_settlements": [{"id": "net:uhCkkp", "status": "pending", "tx_json": "{}", "network_id": "net",
                "attempts": 0, "next_attempt_at": null,
                "created_at": "2026-01-01 00:00:00", "updated_at": "2026-01-01 00:00:00"}] }),
            None,
        )
        .unwrap();

        assert_eq!(
            db.settle_incoming_payment_for_did("net:uhCkkp", "did:key:payer", 4.0, Some("uhCkkp"))
                .unwrap()
                .as_deref(),
            Some("renamed@t")
        );
        assert_eq!(db.get_user_credits("renamed@t").unwrap(), 4.0);
        assert_eq!(db.get_user_credits("payer@t").unwrap(), 0.0);
        assert_eq!(
            db.settle_incoming_payment_for_did("net:uhCkkp", "did:key:payer", 4.0, Some("uhCkkp"))
                .unwrap(),
            None
        );
        assert_eq!(db.get_user_credits("renamed@t").unwrap(), 4.0);
        assert!(db
            .settle_incoming_payment_for_did("net:none", "did:key:nobody", 1.0, None)
            .is_err());
    }

    /// The due query seeks the pending index by network and needs no sort.
    #[test]
    fn the_due_query_uses_the_pending_network_index() {
        let db = db();
        let plan: Vec<String> = db
            .conn
            .prepare(
                "EXPLAIN QUERY PLAN SELECT id FROM unyt_settlements
                 WHERE status = 'pending' AND network_id = ?1 AND COALESCE(next_attempt_at, created_at) <= datetime('now')
                 ORDER BY COALESCE(next_attempt_at, created_at) ASC LIMIT ?2",
            )
            .unwrap()
            .query_map(params!["net", 10], |row| row.get::<_, String>(3))
            .unwrap()
            .collect::<Result<_, _>>()
            .unwrap();
        let plan = plan.join("\n");
        assert!(
            // A range on the due expression, not a scan of the network's future rows.
            plan.contains("idx_unyt_settlements_pending_due (network_id=? AND <expr><?)"),
            "{plan}"
        );
        assert!(!plan.contains("TEMP B-TREE"), "{plan}");
    }
}
