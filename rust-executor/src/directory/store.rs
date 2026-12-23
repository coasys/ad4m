//! The directory's SQLite file: the tenants' placements and the nodes. The rows are
//! `db/directory.rs`; this is the typed view of them, behind one lock.

use super::{TenantNeed, TenantPlacement, TenantRecordView};
use crate::db::{Ad4mDb, DirectoryNodeRow, DirectoryTenantRow};
use std::sync::Mutex;

/// A tenant's placement as the directory keeps it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TenantRecord {
    pub tenant: String,
    pub node: Option<String>,
    pub state: TenantPlacement,
    pub epoch: u64,
    pub data_version: u64,
    /// The node a `Moving` tenant goes to.
    pub moving_to: Option<String>,
    pub need: TenantNeed,
}

impl TenantRecord {
    /// A tenant the directory has not seen.
    pub fn new(tenant: &str, need: TenantNeed) -> TenantRecord {
        TenantRecord {
            tenant: tenant.to_string(),
            node: None,
            state: TenantPlacement::Unplaced,
            epoch: 0,
            data_version: 0,
            moving_to: None,
            need,
        }
    }

    pub fn view(&self) -> TenantRecordView {
        TenantRecordView {
            tenant: self.tenant.clone(),
            node: self.node.clone(),
            state: self.state,
            epoch: self.epoch,
            data_version: self.data_version,
            proxy_url: None,
        }
    }

    fn row(&self) -> DirectoryTenantRow {
        DirectoryTenantRow {
            tenant: self.tenant.clone(),
            node: self.node.clone(),
            state: self.state.as_str().to_string(),
            epoch: self.epoch,
            data_version: self.data_version,
            moving_to: self.moving_to.clone(),
            need_memory_mb: self.need.memory_mb,
        }
    }

    fn from_row(row: DirectoryTenantRow) -> Result<TenantRecord, String> {
        Ok(TenantRecord {
            state: TenantPlacement::parse(&row.state)
                .ok_or_else(|| format!("tenant {}: unknown state {:?}", row.tenant, row.state))?,
            tenant: row.tenant,
            node: row.node,
            epoch: row.epoch,
            data_version: row.data_version,
            moving_to: row.moving_to,
            need: TenantNeed {
                memory_mb: row.need_memory_mb,
            },
        })
    }
}

pub struct DirectoryStore {
    db: Mutex<Ad4mDb>,
}

impl DirectoryStore {
    /// Opens (or creates) the file at `path`; `:memory:` keeps nothing.
    pub fn open(path: &str) -> Result<DirectoryStore, String> {
        let db = Ad4mDb::new(path).map_err(|e| format!("directory store {path}: {e}"))?;
        Ok(DirectoryStore { db: Mutex::new(db) })
    }

    fn db(&self) -> std::sync::MutexGuard<'_, Ad4mDb> {
        self.db.lock().unwrap_or_else(|e| e.into_inner())
    }

    pub fn tenant(&self, tenant: &str) -> Result<Option<TenantRecord>, String> {
        let row = self
            .db()
            .directory_tenant(tenant)
            .map_err(|e| e.to_string())?;
        row.map(TenantRecord::from_row).transpose()
    }

    pub fn tenants(&self) -> Result<Vec<TenantRecord>, String> {
        let rows = self.db().directory_tenants().map_err(|e| e.to_string())?;
        rows.into_iter().map(TenantRecord::from_row).collect()
    }

    /// Writes the record. An epoch below the stored one is an error.
    pub fn put(&self, record: &TenantRecord) -> Result<(), String> {
        let written = self
            .db()
            .directory_put_tenant(&record.row())
            .map_err(|e| e.to_string())?;
        if written {
            Ok(())
        } else {
            Err(format!(
                "tenant {}: epoch {} is below the stored one",
                record.tenant, record.epoch
            ))
        }
    }

    /// The state change a heartbeat reports, applied only if the tenant is still where the
    /// node saw it.
    pub fn set_state_if(
        &self,
        tenant: &str,
        node: &str,
        epoch: u64,
        from: &[TenantPlacement],
        to: TenantPlacement,
    ) -> Result<bool, String> {
        let from: Vec<&str> = from.iter().map(|p| p.as_str()).collect();
        self.db()
            .directory_set_state_if(tenant, node, epoch, &from, to.as_str())
            .map_err(|e| e.to_string())
    }

    pub fn put_node(&self, node: &str, control_url: &str) -> Result<(), String> {
        self.db()
            .directory_put_node(&DirectoryNodeRow {
                node: node.to_string(),
                control_url: control_url.to_string(),
            })
            .map_err(|e| e.to_string())
    }

    pub fn nodes(&self) -> Result<Vec<(String, String)>, String> {
        Ok(self
            .db()
            .directory_nodes()
            .map_err(|e| e.to_string())?
            .into_iter()
            .map(|n| (n.node, n.control_url))
            .collect())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_record_survives_a_reopen_and_an_old_epoch_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("directory.sqlite");
        let path = path.to_str().unwrap();
        let mut record = TenantRecord::new("acme", TenantNeed { memory_mb: 256 });
        record.node = Some("n1".into());
        record.state = TenantPlacement::Running;
        record.epoch = 4;
        {
            let store = DirectoryStore::open(path).unwrap();
            store.put(&record).unwrap();
            store.put_node("n1", "http://127.0.0.1:1").unwrap();
        }
        let store = DirectoryStore::open(path).unwrap();
        assert_eq!(store.tenant("acme").unwrap(), Some(record.clone()));
        assert_eq!(
            store.nodes().unwrap(),
            vec![("n1".into(), "http://127.0.0.1:1".into())]
        );
        record.epoch = 3;
        assert!(store.put(&record).is_err());
        assert_eq!(store.tenant("acme").unwrap().unwrap().epoch, 4);
    }
}
