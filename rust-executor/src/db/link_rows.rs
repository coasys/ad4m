//! A perspective's links as the `link` table's rows: the web executor's writes
//! (`target_key`, `own`, `anchor` — phase A3) and the read that restores a
//! store from them. Re-exported as `crate::db::LinkRow`/`crate::db::LinkRowKey`.

use rusqlite::{params, OptionalExtension};

use super::{begin_write, Ad4mDb, Ad4mDbResult};
use crate::types::{ExpressionProof, Link, LinkExpression, LinkStatus};

/// Which link row (phase A3): the link's identity as Oxigraph keys it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LinkRowKey {
    pub source: String,
    pub predicate: String,
    /// The target as the store normalises it (`sparql_store::canonical_target`).
    pub target_key: String,
    pub author: String,
    pub timestamp: String,
}

/// The receipt time a removed link's proof kept (`link_receipt`): the statement is the
/// proof's `key` and `signature`, first received at `received_at` (unix ms).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LinkReceipt {
    pub key: String,
    pub signature: String,
    pub received_at: u64,
}

/// A link row (phase A3): the link as the store kept it (its proof, the signed target bytes
/// and its status), keyed on `target_key`, whether the write that stored it signed it, and
/// the verdict the store last kept for it (`<stored>@<verifier version>`, `None` on a row
/// written before verdicts were persisted — a reload judges those again), and when the store
/// first received the link's proof (`received_at`, unix ms; `None` on a row written before
/// rows kept it — a reload restores that as "time unknown", never as the restart's clock).
#[derive(Clone, Debug)]
pub struct LinkRow {
    pub link: LinkExpression,
    pub target_key: String,
    pub own: bool,
    pub verdict: Option<String>,
    pub received_at: Option<u64>,
}

impl LinkRow {
    pub fn key(&self) -> LinkRowKey {
        LinkRowKey {
            source: self.link.data.source.clone(),
            predicate: self.link.data.predicate.clone().unwrap_or_default(),
            target_key: self.target_key.clone(),
            author: self.link.author.clone(),
            timestamp: self.link.timestamp.clone(),
        }
    }
}

/// Whether a link's row is `own` with a given proof; keyed as `link_key_idx` indexes rows.
const LINK_ROW_OWN_SQL: &str = "SELECT own FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3 AND author = ?4 AND timestamp = ?5
   AND COALESCE(target_key, target) = ?6 AND signature = ?7 AND key = ?8 AND own = 1 LIMIT 1";
/// Copy a link row's receipt time into `link_receipt` before the row is deleted; the row is
/// found as [`LINK_ROW_DELETE_SQL`] finds it. A receipt already kept stays (set once).
const LINK_RECEIPT_KEEP_SQL: &str = "INSERT OR IGNORE INTO link_receipt (perspective, key, signature, received_at)
   SELECT perspective, key, signature, received_at FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3
   AND author = ?4 AND timestamp = ?5 AND COALESCE(target_key, target) = ?6 AND received_at IS NOT NULL";
/// [`LINK_RECEIPT_KEEP_SQL`] for a row an addition displaces: only when its proof (`?7` key,
/// `?8` signature) differs from the addition's.
const LINK_RECEIPT_KEEP_DISPLACED_SQL: &str = "INSERT OR IGNORE INTO link_receipt (perspective, key, signature, received_at)
   SELECT perspective, key, signature, received_at FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3
   AND author = ?4 AND timestamp = ?5 AND COALESCE(target_key, target) = ?6 AND received_at IS NOT NULL
   AND (key IS NOT ?7 OR signature IS NOT ?8)";
/// [`LINK_RECEIPT_KEEP_SQL`] for every row of a perspective (an import replaces them all).
const LINK_RECEIPT_KEEP_ALL_SQL: &str = "INSERT OR IGNORE INTO link_receipt (perspective, key, signature, received_at)
   SELECT perspective, key, signature, received_at FROM link WHERE perspective = ?1 AND received_at IS NOT NULL";
/// Delete a link's row by its canonical identity; keyed as `link_key_idx` indexes rows.
const LINK_ROW_DELETE_SQL: &str = "DELETE FROM link WHERE perspective = ?1 AND source = ?2 AND predicate = ?3 AND author = ?4 AND timestamp = ?5
   AND COALESCE(target_key, target) = ?6";

impl Ad4mDb {
    /// One link write of the web executor as rows (phase A3): `removals` deleted, then
    /// `additions` written, each replacing the row of the same link. A row is keyed on the
    /// link's identity as Oxigraph keys it (author, source, predicate, timestamp and the
    /// normalised target, [`LinkRow::target_key`]), so a removal by another spelling of the
    /// same target finds it. `own` is never downgraded: a row stays `own` while its proof is
    /// the one that write signed. One transaction, so a write is one commit on OPFS.
    pub fn apply_link_rows(
        &self,
        perspective_uuid: &str,
        removals: &[LinkRowKey],
        additions: &[LinkRow],
    ) -> Ad4mDbResult<()> {
        let tx = begin_write(&self.conn)?;
        for key in removals {
            Self::keep_link_receipt(&tx, perspective_uuid, key)?;
            Self::delete_link_row(&tx, perspective_uuid, key)?;
        }
        for row in additions {
            let own = row.own || Self::stored_own(&tx, perspective_uuid, row)?;
            // A canonical row of another proof this addition displaces keeps its receipt,
            // as a removal's does: that proof may arrive again after a restart.
            Self::keep_displaced_receipt(&tx, perspective_uuid, row)?;
            Self::delete_link_row(&tx, perspective_uuid, &row.key())?;
            Self::insert_link_row(&tx, perspective_uuid, row, own)?;
        }
        tx.commit()?;
        Ok(())
    }

    /// Every row of a perspective replaced by `rows` (an import), in one transaction: a
    /// failure leaves the rows as they were. A link whose row was `own` with the same proof
    /// stays `own`.
    pub fn replace_link_rows(&self, perspective_uuid: &str, rows: &[LinkRow]) -> Ad4mDbResult<()> {
        let tx = begin_write(&self.conn)?;
        let mut owned = Vec::with_capacity(rows.len());
        for row in rows {
            owned.push(row.own || Self::stored_own(&tx, perspective_uuid, row)?);
        }
        tx.execute(LINK_RECEIPT_KEEP_ALL_SQL, params![perspective_uuid])?;
        tx.execute(
            "DELETE FROM link WHERE perspective = ?1",
            params![perspective_uuid],
        )?;
        for (row, own) in rows.iter().zip(owned) {
            Self::insert_link_row(&tx, perspective_uuid, row, own)?;
        }
        tx.commit()?;
        Ok(())
    }

    /// Whether the stored row of `row`'s link is `own` with the same proof.
    fn stored_own(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        row: &LinkRow,
    ) -> Ad4mDbResult<bool> {
        let key = row.key();
        let found: Option<bool> = tx
            .query_row(
                LINK_ROW_OWN_SQL,
                params![
                    perspective_uuid,
                    key.source,
                    key.predicate,
                    key.author,
                    key.timestamp,
                    key.target_key,
                    row.link.proof.signature,
                    row.link.proof.key,
                ],
                |r| r.get(0),
            )
            .optional()?;
        Ok(found.unwrap_or(false))
    }

    /// Keeps the receipt time of `key`'s row (if it has one) in `link_receipt` before the row
    /// is deleted: a receipt is set once and outlives the link.
    fn keep_link_receipt(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        key: &LinkRowKey,
    ) -> Ad4mDbResult<()> {
        tx.execute(
            LINK_RECEIPT_KEEP_SQL,
            params![
                perspective_uuid,
                key.source,
                key.predicate,
                key.author,
                key.timestamp,
                key.target_key,
            ],
        )?;
        Ok(())
    }

    /// Keeps the receipt time of the row `row` displaces (same link, another proof) in
    /// `link_receipt`, in the addition's transaction. The same proof stored again keeps its
    /// receipt on the row itself.
    fn keep_displaced_receipt(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        row: &LinkRow,
    ) -> Ad4mDbResult<()> {
        let key = row.key();
        tx.execute(
            LINK_RECEIPT_KEEP_DISPLACED_SQL,
            params![
                perspective_uuid,
                key.source,
                key.predicate,
                key.author,
                key.timestamp,
                key.target_key,
                row.link.proof.key,
                row.link.proof.signature,
            ],
        )?;
        Ok(())
    }

    /// The receipt times the perspective's removed (or displaced) links kept (`(proof key, signature,
    /// received_at)`); a live row's receipt is on the row itself.
    pub fn get_link_receipts(&self, perspective_uuid: &str) -> Ad4mDbResult<Vec<LinkReceipt>> {
        let mut stmt = self.conn.prepare(
            "SELECT key, signature, received_at FROM link_receipt WHERE perspective = ?1",
        )?;
        let rows = stmt.query_map(params![perspective_uuid], |row| {
            Ok(LinkReceipt {
                key: row.get(0)?,
                signature: row.get(1)?,
                received_at: row.get::<_, i64>(2)? as u64,
            })
        })?;
        Ok(rows.collect::<Result<Vec<_>, _>>()?)
    }

    fn delete_link_row(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        key: &LinkRowKey,
    ) -> Ad4mDbResult<()> {
        tx.execute(
            LINK_ROW_DELETE_SQL,
            params![
                perspective_uuid,
                key.source,
                key.predicate,
                key.author,
                key.timestamp,
                key.target_key,
            ],
        )?;
        Ok(())
    }

    fn insert_link_row(
        tx: &rusqlite::Transaction<'_>,
        perspective_uuid: &str,
        row: &LinkRow,
        own: bool,
    ) -> Ad4mDbResult<()> {
        let link = &row.link;
        let status = serde_json::to_string(link.status.as_ref().unwrap_or(&LinkStatus::Shared))?;
        tx.execute(
            "INSERT OR REPLACE INTO link (perspective, source, predicate, target, author, timestamp, signature, key, status, anchor, own, target_key, verdict, received_at)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13, ?14)",
            params![
                perspective_uuid,
                link.data.source,
                link.data.predicate.as_deref().unwrap_or(""),
                link.data.target,
                link.author,
                link.timestamp,
                link.proof.signature,
                link.proof.key,
                status,
                link.proof.anchor.map(|a| a as i64),
                own,
                row.target_key,
                row.verdict,
                row.received_at.map(|t| t as i64),
            ],
        )?;
        Ok(())
    }

    /// The link rows of a perspective as [`Self::apply_link_rows`] wrote them: each link with
    /// its status and anchor, its `target_key`, whether its write signed it, and the verdict
    /// the store kept for it (`None` on a row from before verdicts were persisted).
    pub fn get_link_rows(&self, perspective_uuid: &str) -> Ad4mDbResult<Vec<LinkRow>> {
        let mut stmt = self.conn.prepare(
            "SELECT source, predicate, target, author, timestamp, signature, key, status, anchor, own, COALESCE(target_key, target), verdict, received_at FROM link WHERE perspective = ?1 ORDER BY id",
        )?;
        let rows = stmt.query_map(params![perspective_uuid], |row| {
            let status: LinkStatus =
                serde_json::from_str(&row.get::<_, String>(7)?).map_err(|e| {
                    rusqlite::Error::FromSqlConversionFailure(
                        7,
                        rusqlite::types::Type::Text,
                        Box::new(e),
                    )
                })?;
            Ok(LinkRow {
                link: LinkExpression {
                    data: Link {
                        source: row.get(0)?,
                        predicate: Self::normalize_predicate(row.get(1)?),
                        target: row.get(2)?,
                    },
                    proof: ExpressionProof {
                        signature: row.get(5)?,
                        key: row.get(6)?,
                        anchor: row.get::<_, Option<i64>>(8)?.map(|a| a as u64),
                    },
                    author: row.get(3)?,
                    timestamp: row.get(4)?,
                    status: Some(status),
                },
                own: row.get(9)?,
                target_key: row.get(10)?,
                verdict: row.get(11)?,
                received_at: row.get::<_, Option<i64>>(12)?.map(|t| t as u64),
            })
        })?;
        Ok(rows.collect::<Result<Vec<_>, _>>()?)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::db::tests::construct_dummy_link_expression;

    /// A link row keeps the verdict it was written with — `<stored>@<verifier version>` —
    /// so the web executor's rebuild can tell a verdict this judge wrote from a missing or
    /// stale one and judge only those again.
    ///
    /// Turns red on: `insert_link_row` not writing `verdict` (reads back `None`) or
    /// `get_link_rows` not selecting it.
    #[test]
    fn a_link_row_reads_back_the_verdict_it_was_written_with() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let link = construct_dummy_link_expression(LinkStatus::Shared);
        let write = |verdict: Option<&str>| LinkRow {
            link: link.clone(),
            target_key: link.data.target.clone(),
            own: true,
            verdict: verdict.map(str::to_string),
            received_at: None,
        };
        db.apply_link_rows("p1", &[], &[write(Some("valid@1"))])
            .unwrap();
        assert_eq!(
            db.get_link_rows("p1").unwrap()[0].verdict.as_deref(),
            Some("valid@1")
        );
        // A row rewritten without a verdict keeps none (not the stale one).
        db.apply_link_rows("p1", &[], &[write(None)]).unwrap();
        assert_eq!(db.get_link_rows("p1").unwrap()[0].verdict, None);
    }

    /// A link row keeps when the store first received its proof, so the web executor's
    /// rebuild restores that time instead of the restart's; a row written without one reads
    /// back `None` (not a stale time).
    ///
    /// Turns red on: `insert_link_row` not writing `received_at` or `get_link_rows` not
    /// selecting it.
    #[test]
    fn a_link_row_reads_back_the_receipt_time_it_was_written_with() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let link = construct_dummy_link_expression(LinkStatus::Shared);
        let write = |received_at: Option<u64>| LinkRow {
            link: link.clone(),
            target_key: link.data.target.clone(),
            own: false,
            verdict: Some("valid@2".into()),
            received_at,
        };
        db.apply_link_rows("p1", &[], &[write(Some(1_234))])
            .unwrap();
        assert_eq!(db.get_link_rows("p1").unwrap()[0].received_at, Some(1_234));
        db.apply_link_rows("p1", &[], &[write(None)]).unwrap();
        assert_eq!(db.get_link_rows("p1").unwrap()[0].received_at, None);
    }

    /// A removed link's row takes its receipt time along into `link_receipt`, so a restart
    /// that later receives the same proof again judges it against the first receipt; an
    /// import keeps them too, and removing the perspective drops them.
    ///
    /// Turns red on: deleting a row (or replacing all rows) losing its `received_at`.
    #[test]
    fn a_removed_link_row_keeps_its_receipt_time() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let link = construct_dummy_link_expression(LinkStatus::Shared);
        let row = LinkRow {
            link: link.clone(),
            target_key: link.data.target.clone(),
            own: false,
            verdict: Some("valid@2".into()),
            received_at: Some(1_234),
        };
        db.apply_link_rows("p1", &[], std::slice::from_ref(&row))
            .unwrap();
        db.apply_link_rows("p1", &[row.key()], &[]).unwrap();
        assert!(db.get_link_rows("p1").unwrap().is_empty());
        let kept = LinkReceipt {
            key: link.proof.key.clone(),
            signature: link.proof.signature.clone(),
            received_at: 1_234,
        };
        assert_eq!(db.get_link_receipts("p1").unwrap(), vec![kept.clone()]);
        // Set once: the same proof stored and removed again keeps the first time.
        let later = LinkRow {
            received_at: Some(9_999),
            ..row.clone()
        };
        db.apply_link_rows("p1", &[], &[later]).unwrap();
        db.replace_link_rows("p1", &[]).unwrap();
        assert_eq!(db.get_link_receipts("p1").unwrap(), vec![kept]);
        assert!(db.get_link_receipts("p2").unwrap().is_empty());
        db.remove_perspective("p1").unwrap();
        assert!(db.get_link_receipts("p1").unwrap().is_empty());
    }

    /// Proof A is stored, proof B of the same link displaces its row; after a restart A
    /// arrives again and must be judged against its first receipt, so the displacing write
    /// keeps A's receipt in `link_receipt`. B's own receipt stays on its row.
    ///
    /// Turns red on: an addition replacing the canonical row dropping the displaced proof's
    /// `received_at`.
    #[test]
    fn a_displaced_proof_keeps_its_receipt_time() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let link = construct_dummy_link_expression(LinkStatus::Shared);
        let a = LinkRow {
            link: link.clone(),
            target_key: link.data.target.clone(),
            own: false,
            verdict: Some("valid@2".into()),
            received_at: Some(1_234),
        };
        let mut b_link = link.clone();
        b_link.proof.signature = format!("{}-b", link.proof.signature);
        let b = LinkRow {
            link: b_link.clone(),
            received_at: Some(5_678),
            ..a.clone()
        };
        db.apply_link_rows("p1", &[], std::slice::from_ref(&a))
            .unwrap();
        // The same proof written again is no displacement.
        db.apply_link_rows("p1", &[], std::slice::from_ref(&a))
            .unwrap();
        assert!(db.get_link_receipts("p1").unwrap().is_empty());
        db.apply_link_rows("p1", &[], std::slice::from_ref(&b))
            .unwrap();
        let kept_a = LinkReceipt {
            key: link.proof.key.clone(),
            signature: link.proof.signature.clone(),
            received_at: 1_234,
        };
        // "Restart": what a reload reads back.
        assert_eq!(db.get_link_receipts("p1").unwrap(), vec![kept_a.clone()]);
        let rows = db.get_link_rows("p1").unwrap();
        assert_eq!(rows.len(), 1);
        assert_eq!(rows[0].link.proof.signature, b_link.proof.signature);
        assert_eq!(rows[0].received_at, Some(5_678));
        // A arrives again (a later clock): its first receipt stays kept, set once.
        let a_again = LinkRow {
            received_at: Some(9_999),
            ..a.clone()
        };
        db.apply_link_rows("p1", &[], &[a_again]).unwrap();
        let receipts = db.get_link_receipts("p1").unwrap();
        assert!(receipts.contains(&kept_a), "{receipts:?}");
        assert!(!receipts
            .iter()
            .any(|r| r.signature == link.proof.signature && r.received_at != 1_234));
    }

    /// The canonical row lookups use the `link_key_idx` index, not a scan of the
    /// source/predicate group.
    #[test]
    fn link_row_lookups_use_the_canonical_key_index() {
        let db = Ad4mDb::new(":memory:").unwrap();
        for sql in [LINK_ROW_OWN_SQL, LINK_ROW_DELETE_SQL] {
            let mut stmt = db
                .conn
                .prepare(&format!("EXPLAIN QUERY PLAN {sql}"))
                .unwrap();
            let plan: Vec<String> = stmt
                .query_map(
                    rusqlite::params_from_iter(
                        ["p", "s", "pr", "a", "t", "k", "sig", "key"]
                            .iter()
                            .take(stmt.parameter_count()),
                    ),
                    |r| r.get::<_, String>(3),
                )
                .unwrap()
                .map(|r| r.unwrap())
                .collect();
            let plan = plan.join(" | ");
            assert!(
                plan.contains("USING INDEX link_key_idx") && plan.contains("<expr>=?"),
                "{sql}: {plan}"
            );
        }
    }
}
