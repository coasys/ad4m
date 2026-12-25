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

/// A link row (phase A3): the link as the store kept it (its proof, the signed target bytes
/// and its status), keyed on `target_key`, whether the write that stored it signed it, and
/// the verdict the store last kept for it (`<stored>@<verifier version>`, `None` on a row
/// written before verdicts were persisted — a reload judges those again).
#[derive(Clone, Debug)]
pub struct LinkRow {
    pub link: LinkExpression,
    pub target_key: String,
    pub own: bool,
    pub verdict: Option<String>,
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
            Self::delete_link_row(&tx, perspective_uuid, key)?;
        }
        for row in additions {
            let own = row.own || Self::stored_own(&tx, perspective_uuid, row)?;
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
            "INSERT OR REPLACE INTO link (perspective, source, predicate, target, author, timestamp, signature, key, status, anchor, own, target_key, verdict)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12, ?13)",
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
            ],
        )?;
        Ok(())
    }

    /// The link rows of a perspective as [`Self::apply_link_rows`] wrote them: each link with
    /// its status and anchor, its `target_key`, whether its write signed it, and the verdict
    /// the store kept for it (`None` on a row from before verdicts were persisted).
    pub fn get_link_rows(&self, perspective_uuid: &str) -> Ad4mDbResult<Vec<LinkRow>> {
        let mut stmt = self.conn.prepare(
            "SELECT source, predicate, target, author, timestamp, signature, key, status, anchor, own, COALESCE(target_key, target), verdict FROM link WHERE perspective = ?1 ORDER BY id",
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
