//! The directory's SQLite file: the tenants' placements and the nodes. The rows are
//! `db/directory.rs`; this is the typed view of them, behind one lock.

use super::{ShardState, ShardView, TenantNeed, TenantPlacement, TenantRecordView};
use crate::db::{Ad4mDb, DirectoryNodeRow, DirectoryShardRow, DirectoryTenantRow};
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

    pub fn shard(&self, perspective: &str) -> Result<Option<ShardView>, String> {
        let row = self
            .db()
            .directory_shard(perspective)
            .map_err(|e| e.to_string())?;
        row.map(shard_view).transpose()
    }

    pub fn shards_of(&self, home: &str) -> Result<Vec<ShardView>, String> {
        let rows = self
            .db()
            .directory_shards_of(home)
            .map_err(|e| e.to_string())?;
        rows.into_iter().map(shard_view).collect()
    }

    /// Every shard recorded on `instance`, in any state.
    pub fn shards_on(&self, instance: &str) -> Result<Vec<ShardView>, String> {
        let rows = self
            .db()
            .directory_shards_on(instance)
            .map_err(|e| e.to_string())?;
        rows.into_iter().map(shard_view).collect()
    }

    /// `true` when the shard, placed on `instance` at `epoch`, was marked lost.
    pub fn lose_shard(
        &self,
        perspective: &str,
        instance: &str,
        epoch: u64,
    ) -> Result<bool, String> {
        self.db()
            .directory_lose_shard(perspective, instance, epoch)
            .map_err(|e| e.to_string())
    }

    /// `true` when the shard was added, `false` when the perspective has a shard already.
    pub fn add_shard(&self, perspective: &str, home: &str, instance: &str) -> Result<bool, String> {
        self.db()
            .directory_add_shard(&DirectoryShardRow {
                perspective: perspective.to_string(),
                home: home.to_string(),
                instance: instance.to_string(),
                state: "placed".to_string(),
                epoch: 1,
                moving_to: None,
            })
            .map_err(|e| e.to_string())
    }

    pub fn begin_shard_move(&self, perspective: &str, to: &str) -> Result<bool, String> {
        self.db()
            .directory_begin_shard_move(perspective, to)
            .map_err(|e| e.to_string())
    }

    pub fn finish_shard_move(&self, perspective: &str, epoch: u64) -> Result<bool, String> {
        self.db()
            .directory_finish_shard_move(perspective, epoch)
            .map_err(|e| e.to_string())
    }

    pub fn abandon_shard_move(&self, perspective: &str, epoch: u64) -> Result<bool, String> {
        self.db()
            .directory_abandon_shard_move(perspective, epoch)
            .map_err(|e| e.to_string())
    }

    pub fn remove_shard(&self, perspective: &str) -> Result<bool, String> {
        self.db()
            .directory_remove_shard(perspective)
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

fn shard_view(row: DirectoryShardRow) -> Result<ShardView, String> {
    let state = match row.state.as_str() {
        "placed" => ShardState::Placed,
        "moving" => ShardState::Moving,
        "lost" => ShardState::Lost,
        other => {
            return Err(format!(
                "shard {}: unknown state {other:?}",
                row.perspective
            ))
        }
    };
    Ok(ShardView {
        perspective: row.perspective,
        home: row.home,
        instance: row.instance,
        state,
        epoch: row.epoch,
        moving_to: row.moving_to,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_shard_moves_one_move_at_a_time_and_only_at_its_epoch() {
        let store = DirectoryStore::open(":memory:").unwrap();
        assert!(store.add_shard("p1", "acme", "acme").unwrap());
        assert!(!store.add_shard("p1", "acme", "other").unwrap(), "kept");
        let placed = store.shard("p1").unwrap().unwrap();
        assert_eq!((placed.instance.as_str(), placed.epoch), ("acme", 1));

        assert!(
            !store.begin_shard_move("p1", "acme").unwrap(),
            "already there"
        );
        assert!(store.begin_shard_move("p1", "b").unwrap());
        assert!(
            !store.begin_shard_move("p1", "c").unwrap(),
            "one move at a time"
        );
        let moving = store.shard("p1").unwrap().unwrap();
        assert_eq!(moving.state, ShardState::Moving);
        assert_eq!(
            moving.instance, "acme",
            "the source until the move finishes"
        );
        assert_eq!(moving.moving_to.as_deref(), Some("b"));

        assert!(!store.finish_shard_move("p1", moving.epoch - 1).unwrap());
        assert!(store.finish_shard_move("p1", moving.epoch).unwrap());
        let done = store.shard("p1").unwrap().unwrap();
        assert_eq!(
            (done.instance.as_str(), done.state),
            ("b", ShardState::Placed)
        );
        assert!(done.epoch > moving.epoch);
        assert_eq!(store.shards_of("acme").unwrap().len(), 1);

        assert!(store.begin_shard_move("p1", "acme").unwrap());
        let again = store.shard("p1").unwrap().unwrap();
        assert!(store.abandon_shard_move("p1", again.epoch).unwrap());
        let back = store.shard("p1").unwrap().unwrap();
        assert_eq!(
            (back.instance.as_str(), back.state),
            ("b", ShardState::Placed)
        );
        assert!(store.remove_shard("p1").unwrap());
        assert_eq!(store.shard("p1").unwrap(), None);
    }

    #[test]
    fn a_shard_is_lost_only_where_and_when_it_was_placed() {
        let store = DirectoryStore::open(":memory:").unwrap();
        assert!(store.add_shard("p1", "acme", "acme").unwrap());
        let placed = store.shard("p1").unwrap().unwrap();
        assert!(
            !store.lose_shard("p1", "b", placed.epoch).unwrap(),
            "another instance"
        );
        assert!(
            !store.lose_shard("p1", "acme", placed.epoch + 1).unwrap(),
            "another epoch"
        );
        assert_eq!(store.shards_on("acme").unwrap().len(), 1);
        assert!(store.shards_on("b").unwrap().is_empty());
        assert!(store.lose_shard("p1", "acme", placed.epoch).unwrap());
        let lost = store.shard("p1").unwrap().unwrap();
        assert_eq!(lost.state, ShardState::Lost);
        assert!(lost.epoch > placed.epoch);
        assert!(
            !store.begin_shard_move("p1", "b").unwrap(),
            "a lost shard does not move"
        );
        assert!(store.remove_shard("p1").unwrap());
    }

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
