//! Ownership records for the private stores attached to a perspective.
//!
//! An overlay is not a perspective row. Its graph lives under the base
//! perspective's data directory and is opened by that perspective's instance.

use super::{Ad4mDb, Ad4mDbResult};
use rusqlite::{params, Connection};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PerspectiveOverlay {
    pub perspective_uuid: String,
    pub owner_did: String,
}

impl Ad4mDb {
    pub(super) fn create_perspective_overlays_table(conn: &Connection) -> Ad4mDbResult<()> {
        conn.execute(
            "CREATE TABLE IF NOT EXISTS perspective_overlay (
                perspective_uuid TEXT NOT NULL,
                owner_did TEXT NOT NULL,
                PRIMARY KEY (perspective_uuid, owner_did)
             )",
            [],
        )?;
        Ok(())
    }

    pub fn put_perspective_overlay(&self, overlay: &PerspectiveOverlay) -> Ad4mDbResult<()> {
        self.conn.execute(
            "INSERT OR IGNORE INTO perspective_overlay (perspective_uuid, owner_did)
             VALUES (?1, ?2)",
            params![overlay.perspective_uuid, overlay.owner_did],
        )?;
        Ok(())
    }

    /// Move an overlay's ownership record to `new_owner_did` without merging it
    /// into an existing record. The insert and old-record delete are atomic, so
    /// a collision leaves the old ownership record untouched.
    pub fn move_perspective_overlay(
        &self,
        perspective_uuid: &str,
        old_owner_did: &str,
        new_owner_did: &str,
    ) -> Ad4mDbResult<()> {
        if old_owner_did == new_owner_did {
            return Ok(());
        }
        let tx = self.conn.unchecked_transaction()?;
        tx.execute(
            "INSERT INTO perspective_overlay (perspective_uuid, owner_did)
             VALUES (?1, ?2)",
            params![perspective_uuid, new_owner_did],
        )?;
        tx.execute(
            "DELETE FROM perspective_overlay
             WHERE perspective_uuid = ?1 AND owner_did = ?2",
            params![perspective_uuid, old_owner_did],
        )?;
        tx.commit()?;
        Ok(())
    }

    pub fn get_perspective_overlays(
        &self,
        perspective_uuid: &str,
    ) -> Ad4mDbResult<Vec<PerspectiveOverlay>> {
        let mut statement = self.conn.prepare(
            "SELECT perspective_uuid, owner_did FROM perspective_overlay
             WHERE perspective_uuid = ?1 ORDER BY owner_did",
        )?;
        let records = statement.query_map([perspective_uuid], |row| {
            Ok(PerspectiveOverlay {
                perspective_uuid: row.get(0)?,
                owner_did: row.get(1)?,
            })
        })?;
        records.collect::<Result<Vec<_>, _>>().map_err(Into::into)
    }

    pub fn remove_perspective_overlay(
        &self,
        perspective_uuid: &str,
        owner_did: &str,
    ) -> Ad4mDbResult<()> {
        self.conn.execute(
            "DELETE FROM perspective_overlay
             WHERE perspective_uuid = ?1 AND owner_did = ?2",
            params![perspective_uuid, owner_did],
        )?;
        Ok(())
    }

    pub fn remove_perspective_overlays(&self, perspective_uuid: &str) -> Ad4mDbResult<()> {
        self.conn.execute(
            "DELETE FROM perspective_overlay WHERE perspective_uuid = ?1",
            [perspective_uuid],
        )?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn moving_an_overlay_record_is_atomic_on_a_collision() {
        let db = Ad4mDb::new(":memory:").unwrap();
        let old = PerspectiveOverlay {
            perspective_uuid: "base".into(),
            owner_did: "did:key:old".into(),
        };
        let new = PerspectiveOverlay {
            perspective_uuid: "base".into(),
            owner_did: "did:key:new".into(),
        };
        db.put_perspective_overlay(&old).unwrap();

        db.move_perspective_overlay("base", &old.owner_did, &new.owner_did)
            .unwrap();
        assert_eq!(
            db.get_perspective_overlays("base").unwrap(),
            vec![new.clone()]
        );

        db.put_perspective_overlay(&old).unwrap();
        let collision = db
            .move_perspective_overlay("base", &old.owner_did, &new.owner_did)
            .unwrap_err();
        assert!(collision.to_string().contains("UNIQUE"), "{collision}");
        assert_eq!(db.get_perspective_overlays("base").unwrap(), vec![new, old]);
    }

    #[test]
    fn overlay_records_round_trip_and_open_an_existing_database() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("ad4m.sqlite");
        let path = path.to_string_lossy();
        let x = PerspectiveOverlay {
            perspective_uuid: "base".into(),
            owner_did: "did:key:x".into(),
        };
        let y = PerspectiveOverlay {
            perspective_uuid: "base".into(),
            owner_did: "did:key:y".into(),
        };
        {
            let db = Ad4mDb::new(&path).unwrap();
            db.put_perspective_overlay(&y).unwrap();
            db.put_perspective_overlay(&x).unwrap();
            db.put_perspective_overlay(&x).unwrap();
            assert_eq!(
                db.get_perspective_overlays("base").unwrap(),
                vec![x.clone(), y.clone()]
            );
            db.remove_perspective_overlay("base", &y.owner_did).unwrap();
        }
        let reopened = Ad4mDb::new(&path).unwrap();
        assert_eq!(
            reopened.get_perspective_overlays("base").unwrap(),
            vec![x.clone()]
        );
        reopened.remove_perspective_overlays("base").unwrap();
        assert!(reopened
            .get_perspective_overlays("base")
            .unwrap()
            .is_empty());
    }
}
