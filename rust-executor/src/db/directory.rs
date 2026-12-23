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
    /// `unplaced`, `running`, `suspended`, `moving` or `failed_over`.
    pub state: String,
    pub epoch: u64,
    pub data_version: u64,
    /// The node a move goes to, from its begin to its finish.
    pub moving_to: Option<String>,
    /// What the tenant needs of a node, from its last `activate`.
    pub need_memory_mb: u32,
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
            state TEXT NOT NULL CHECK (state IN ('unplaced','running','suspended','moving','failed_over')),
            epoch INTEGER NOT NULL,
            data_version INTEGER NOT NULL,
            moving_to TEXT,
            need_memory_mb INTEGER NOT NULL
        );
        CREATE TABLE IF NOT EXISTS directory_nodes (
            node TEXT PRIMARY KEY,
            control_url TEXT NOT NULL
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
            .directory_put_tenant(&row("acme", 1, "suspended"))
            .unwrap());
        assert!(db
            .directory_put_tenant(&row("acme", 2, "suspended"))
            .unwrap());
        assert_eq!(
            db.directory_tenant("acme").unwrap().unwrap().state,
            "suspended"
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
        assert!(!set("b", 2, &["running"], "suspended"), "another node");
        assert!(!set("a", 1, &["running"], "suspended"), "another epoch");
        assert!(!set("a", 2, &["moving"], "suspended"), "another state");
        assert!(set("a", 2, &["running", "suspended"], "suspended"));
        assert!(
            !set("a", 2, &["running", "suspended"], "suspended"),
            "no change"
        );
        assert_eq!(
            db.directory_tenant("acme").unwrap().unwrap().state,
            "suspended"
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
