//! The `unyt_settlements` table: the durable record of every mHOT payment this executor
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
    /// The network seed at receive time. A retry under another network never reinterprets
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
         ON unyt_settlements(status, next_attempt_at);",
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
             WHERE status = 'pending' AND network_id = ?1 AND (next_attempt_at IS NULL OR next_attempt_at <= datetime('now'))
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
        if status == "settled" {
            // Someone settled this payment already: no second credit. The request may
            // still be pending when that settle did not know it.
            if let Some(hash) = request_hash {
                Self::complete_payment_request_on(&tx, hash)?;
            }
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

    /// Marks a settlement settled without crediting (the tracked request it names was
    /// completed by another path). A settled row stays as it is.
    pub fn mark_unyt_settlement_settled(&self, id: &str) -> Ad4mDbResult<()> {
        self.conn.execute(
            "UPDATE unyt_settlements SET status = 'settled', updated_at = datetime('now')
             WHERE id = ?1 AND status = 'pending'",
            params![id],
        )?;
        Ok(())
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

    pub(super) fn import_unyt_settlement(&self, row: &serde_json::Value) -> Ad4mDbResult<()> {
        self.conn.execute(
            "INSERT OR IGNORE INTO unyt_settlements
             (id, status, tx_json, network_id, attempts, next_attempt_at, created_at, updated_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)",
            params![
                row["id"].as_str(),
                row["status"].as_str().unwrap_or("pending"),
                row["tx_json"].as_str().unwrap_or(""),
                row["network_id"].as_str().unwrap_or(""),
                row["attempts"].as_i64().unwrap_or(0),
                row["next_attempt_at"].as_str(),
                row["created_at"].as_str().unwrap_or(""),
                row["updated_at"].as_str().unwrap_or("")
            ],
        )?;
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

        let exported = db.export_unyt_settlements().unwrap();
        let moved = Ad4mDb::new(":memory:").unwrap();
        for row in &exported {
            moved.import_unyt_settlement(row).unwrap();
        }
        assert_eq!(settlement(&moved, "net:tx-1").status, "settled");

        user(&moved, "host@t");
        assert!(!moved
            .settle_incoming_payment("net:tx-1", "host@t", 5.0, None)
            .unwrap());
        assert_eq!(moved.get_user_credits("host@t").unwrap(), 0.0);
    }
}
