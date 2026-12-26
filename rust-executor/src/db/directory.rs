//! The rows of the tenant directory: where each tenant is placed, at which epoch, and the
//! nodes that heartbeat. The meaning of the states and the rules of a placement are
//! `directory::`; this layer keeps the text and the one rule the database can hold: a tenant's
//! epoch never goes down.

use super::{Ad4mDb, Ad4mDbResult};
use rusqlite::{params, Connection, OptionalExtension};

/// One row of `directory_tenants`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DirectoryTenantRow {
    pub tenant: String,
    pub node: Option<String>,
    /// `unplaced`, `running`, `starting`, `moving`, `failed_over` or `held`.
    pub state: String,
    pub epoch: u64,
    pub data_version: u64,
    /// The node a move goes to, from its begin to its finish.
    pub moving_to: Option<String>,
    /// What the tenant needs of a node, from its `register`.
    pub need_memory_mb: u32,
}

/// One row of `directory_shards`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DirectoryShardRow {
    pub perspective: String,
    /// The member's home instance: the one calls without a perspective go to.
    pub home: String,
    /// The instance that holds the perspective.
    pub instance: String,
    /// `placed`, `moving` or `lost`.
    pub state: String,
    pub epoch: u64,
    /// The instance a move goes to, from its begin to its end.
    pub moving_to: Option<String>,
}

/// One row of `directory_nodes`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DirectoryNodeRow {
    pub node: String,
    pub control_url: String,
}

pub(crate) fn create_directory_tables(conn: &Connection) -> rusqlite::Result<()> {
    conn.execute_batch(
        "CREATE TABLE IF NOT EXISTS directory_tenants (
            tenant TEXT PRIMARY KEY,
            node TEXT,
            state TEXT NOT NULL CHECK (state IN ('unplaced','running','starting','moving','failed_over','held')),
            epoch INTEGER NOT NULL,
            data_version INTEGER NOT NULL,
            moving_to TEXT,
            need_memory_mb INTEGER NOT NULL
        );
        CREATE TABLE IF NOT EXISTS directory_nodes (
            node TEXT PRIMARY KEY,
            control_url TEXT NOT NULL
        );
        CREATE TABLE IF NOT EXISTS directory_shards (
            perspective TEXT PRIMARY KEY,
            home TEXT NOT NULL,
            instance TEXT NOT NULL,
            state TEXT NOT NULL CHECK (state IN ('placed','moving','lost')),
            epoch INTEGER NOT NULL,
            moving_to TEXT
        );",
    )
}

fn row_of(row: &rusqlite::Row<'_>) -> rusqlite::Result<DirectoryTenantRow> {
    Ok(DirectoryTenantRow {
        tenant: row.get(0)?,
        node: row.get(1)?,
        state: row.get(2)?,
        epoch: row.get::<_, i64>(3)? as u64,
        data_version: row.get::<_, i64>(4)? as u64,
        moving_to: row.get(5)?,
        need_memory_mb: row.get::<_, i64>(6)? as u32,
    })
}

const SHARD_COLUMNS: &str = "perspective, home, instance, state, epoch, moving_to";

fn shard_row_of(row: &rusqlite::Row<'_>) -> rusqlite::Result<DirectoryShardRow> {
    Ok(DirectoryShardRow {
        perspective: row.get(0)?,
        home: row.get(1)?,
        instance: row.get(2)?,
        state: row.get(3)?,
        epoch: row.get::<_, i64>(4)? as u64,
        moving_to: row.get(5)?,
    })
}

const TENANT_COLUMNS: &str = "tenant, node, state, epoch, data_version, moving_to, need_memory_mb";

impl Ad4mDb {
    pub fn directory_tenant(&self, tenant: &str) -> Ad4mDbResult<Option<DirectoryTenantRow>> {
        Ok(self
            .conn
            .query_row(
                &format!("SELECT {TENANT_COLUMNS} FROM directory_tenants WHERE tenant = ?1"),
                params![tenant],
                row_of,
            )
            .optional()?)
    }

    pub fn directory_tenants(&self) -> Ad4mDbResult<Vec<DirectoryTenantRow>> {
        let mut statement = self.conn.prepare(&format!(
            "SELECT {TENANT_COLUMNS} FROM directory_tenants ORDER BY tenant"
        ))?;
        let rows = statement.query_map([], row_of)?;
        Ok(rows.collect::<Result<Vec<_>, _>>()?)
    }

    /// Writes the row. A row whose epoch is below the stored one is refused (`false`): a
    /// placement that was overtaken does not overwrite the newer one.
    pub fn directory_put_tenant(&self, row: &DirectoryTenantRow) -> Ad4mDbResult<bool> {
        let changed = self.conn.execute(
            "INSERT INTO directory_tenants (tenant, node, state, epoch, data_version, moving_to, need_memory_mb)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7)
             ON CONFLICT(tenant) DO UPDATE SET
                node = excluded.node, state = excluded.state, epoch = excluded.epoch,
                data_version = excluded.data_version, moving_to = excluded.moving_to,
                need_memory_mb = excluded.need_memory_mb
             WHERE excluded.epoch >= directory_tenants.epoch",
            params![
                row.tenant,
                row.node,
                row.state,
                row.epoch as i64,
                row.data_version as i64,
                row.moving_to,
                row.need_memory_mb as i64
            ],
        )?;
        Ok(changed > 0)
    }

    /// Sets the state of the tenant only if it is still on `node` at `epoch` in one of the
    /// `from` states. `true` when it did.
    pub fn directory_set_state_if(
        &self,
        tenant: &str,
        node: &str,
        epoch: u64,
        from: &[&str],
        to: &str,
    ) -> Ad4mDbResult<bool> {
        let marks = vec!["?"; from.len()].join(",");
        let sql = format!(
            "UPDATE directory_tenants SET state = ?
             WHERE tenant = ? AND node = ? AND epoch = ? AND state IN ({marks}) AND state != ?"
        );
        let mut values: Vec<rusqlite::types::Value> = vec![
            to.to_string().into(),
            tenant.to_string().into(),
            node.to_string().into(),
            (epoch as i64).into(),
        ];
        values.extend(
            from.iter()
                .map(|s| rusqlite::types::Value::from(s.to_string())),
        );
        values.push(to.to_string().into());
        let changed = self
            .conn
            .execute(&sql, rusqlite::params_from_iter(values))?;
        Ok(changed > 0)
    }

    pub fn directory_put_node(&self, row: &DirectoryNodeRow) -> Ad4mDbResult<()> {
        self.conn.execute(
            "INSERT INTO directory_nodes (node, control_url) VALUES (?1, ?2)
             ON CONFLICT(node) DO UPDATE SET control_url = excluded.control_url
             WHERE directory_nodes.control_url != excluded.control_url",
            params![row.node, row.control_url],
        )?;
        Ok(())
    }

    pub fn directory_shard(&self, perspective: &str) -> Ad4mDbResult<Option<DirectoryShardRow>> {
        Ok(self
            .conn
            .query_row(
                &format!("SELECT {SHARD_COLUMNS} FROM directory_shards WHERE perspective = ?1"),
                params![perspective],
                shard_row_of,
            )
            .optional()?)
    }

    /// The shards of the member whose home is `home`.
    pub fn directory_shards_of(&self, home: &str) -> Ad4mDbResult<Vec<DirectoryShardRow>> {
        let mut statement = self.conn.prepare(&format!(
            "SELECT {SHARD_COLUMNS} FROM directory_shards WHERE home = ?1 ORDER BY perspective"
        ))?;
        let rows = statement.query_map(params![home], shard_row_of)?;
        Ok(rows.collect::<Result<Vec<_>, _>>()?)
    }

    /// The shards recorded on `instance` (any state), by perspective.
    pub fn directory_shards_on(&self, instance: &str) -> Ad4mDbResult<Vec<DirectoryShardRow>> {
        let mut statement = self.conn.prepare(&format!(
            "SELECT {SHARD_COLUMNS} FROM directory_shards WHERE instance = ?1 ORDER BY perspective"
        ))?;
        let rows = statement.query_map(params![instance], shard_row_of)?;
        Ok(rows.collect::<Result<Vec<_>, _>>()?)
    }

    /// A shard placed on `instance` at `epoch` turns `lost`, at the next epoch. `false` when it
    /// is not placed there at that epoch.
    pub fn directory_lose_shard(
        &self,
        perspective: &str,
        instance: &str,
        epoch: u64,
    ) -> Ad4mDbResult<bool> {
        let changed = self.conn.execute(
            "UPDATE directory_shards SET state = 'lost', epoch = epoch + 1
             WHERE perspective = ?1 AND state = 'placed' AND instance = ?2 AND epoch = ?3",
            params![perspective, instance, epoch as i64],
        )?;
        Ok(changed > 0)
    }

    /// Adds the row unless the perspective has one. `true` when it was added.
    pub fn directory_add_shard(&self, row: &DirectoryShardRow) -> Ad4mDbResult<bool> {
        let changed = self.conn.execute(
            "INSERT OR IGNORE INTO directory_shards (perspective, home, instance, state, epoch, moving_to)
             VALUES (?1, ?2, ?3, ?4, ?5, ?6)",
            params![
                row.perspective,
                row.home,
                row.instance,
                row.state,
                row.epoch as i64,
                row.moving_to
            ],
        )?;
        Ok(changed > 0)
    }

    /// A placed shard turns `moving` towards `to`, at the next epoch. `false` when the shard is
    /// not placed, or is on `to` already.
    pub fn directory_begin_shard_move(&self, perspective: &str, to: &str) -> Ad4mDbResult<bool> {
        let changed = self.conn.execute(
            "UPDATE directory_shards SET state = 'moving', moving_to = ?2, epoch = epoch + 1
             WHERE perspective = ?1 AND state = 'placed' AND instance != ?2",
            params![perspective, to],
        )?;
        Ok(changed > 0)
    }

    /// A shard that moves at `epoch` is placed on its target, at the next epoch.
    pub fn directory_finish_shard_move(&self, perspective: &str, epoch: u64) -> Ad4mDbResult<bool> {
        let changed = self.conn.execute(
            "UPDATE directory_shards SET state = 'placed', instance = moving_to, moving_to = NULL,
                epoch = epoch + 1
             WHERE perspective = ?1 AND state = 'moving' AND epoch = ?2",
            params![perspective, epoch as i64],
        )?;
        Ok(changed > 0)
    }

    /// A shard that moves at `epoch` is placed where it was, at the next epoch.
    pub fn directory_abandon_shard_move(
        &self,
        perspective: &str,
        epoch: u64,
    ) -> Ad4mDbResult<bool> {
        let changed = self.conn.execute(
            "UPDATE directory_shards SET state = 'placed', moving_to = NULL, epoch = epoch + 1
             WHERE perspective = ?1 AND state = 'moving' AND epoch = ?2",
            params![perspective, epoch as i64],
        )?;
        Ok(changed > 0)
    }

    pub fn directory_remove_shard(&self, perspective: &str) -> Ad4mDbResult<bool> {
        Ok(self.conn.execute(
            "DELETE FROM directory_shards WHERE perspective = ?1",
            params![perspective],
        )? > 0)
    }

    pub fn directory_nodes(&self) -> Ad4mDbResult<Vec<DirectoryNodeRow>> {
        let mut statement = self
            .conn
            .prepare("SELECT node, control_url FROM directory_nodes ORDER BY node")?;
        let rows = statement.query_map([], |row| {
            Ok(DirectoryNodeRow {
                node: row.get(0)?,
                control_url: row.get(1)?,
            })
        })?;
        Ok(rows.collect::<Result<Vec<_>, _>>()?)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn row(tenant: &str, epoch: u64, state: &str) -> DirectoryTenantRow {
        DirectoryTenantRow {
            tenant: tenant.into(),
            node: Some("a".into()),
            state: state.into(),
            epoch,
            data_version: 0,
            moving_to: None,
            need_memory_mb: 256,
        }
    }

    #[test]
    fn a_lower_epoch_does_not_overwrite_a_higher_one() {
        let db = Ad4mDb::new(":memory:").unwrap();
        assert!(db.directory_put_tenant(&row("acme", 2, "running")).unwrap());
        assert!(!db
            .directory_put_tenant(&row("acme", 1, "starting"))
            .unwrap());
        assert!(db
            .directory_put_tenant(&row("acme", 2, "starting"))
            .unwrap());
        assert_eq!(
            db.directory_tenant("acme").unwrap().unwrap().state,
            "starting"
        );
        assert!(db.directory_put_tenant(&row("acme", 3, "running")).unwrap());
        assert_eq!(db.directory_tenant("acme").unwrap().unwrap().epoch, 3);
        assert_eq!(db.directory_tenant("none").unwrap(), None);
    }

    #[test]
    fn a_state_change_needs_the_node_the_epoch_and_the_old_state() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.directory_put_tenant(&row("acme", 2, "running")).unwrap();
        let set = |node, epoch, from: &[&str], to| {
            db.directory_set_state_if("acme", node, epoch, from, to)
                .unwrap()
        };
        assert!(!set("b", 2, &["running"], "starting"), "another node");
        assert!(!set("a", 1, &["running"], "starting"), "another epoch");
        assert!(!set("a", 2, &["moving"], "starting"), "another state");
        assert!(set("a", 2, &["running", "starting"], "starting"));
        assert!(
            !set("a", 2, &["running", "starting"], "starting"),
            "no change"
        );
        assert_eq!(
            db.directory_tenant("acme").unwrap().unwrap().state,
            "starting"
        );
    }

    #[test]
    fn nodes_are_kept_with_their_control_address() {
        let db = Ad4mDb::new(":memory:").unwrap();
        db.directory_put_node(&DirectoryNodeRow {
            node: "n1".into(),
            control_url: "http://127.0.0.1:1".into(),
        })
        .unwrap();
        db.directory_put_node(&DirectoryNodeRow {
            node: "n1".into(),
            control_url: "http://127.0.0.1:2".into(),
        })
        .unwrap();
        let nodes = db.directory_nodes().unwrap();
        assert_eq!(nodes.len(), 1);
        assert_eq!(nodes[0].control_url, "http://127.0.0.1:2");
    }
}
