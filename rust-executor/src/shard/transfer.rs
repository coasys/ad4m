//! The executor's side of a shard move: export one perspective, import it, release it.
//!
//! The export is the checkpoint the periodic folder snapshot takes
//! ([`crate::perspective_snapshot::checkpoint_stores`], RocksDB hard links, the writer is not
//! paused) of this perspective's store only, archived with the same tar.gz code
//! ([`crate::perspective_snapshot::create_snapshot`]), and the perspective's handle row. The
//! import unpacks it the way a restore does ([`crate::perspective_snapshot::restore_snapshot`])
//! and opens the perspective as `add_perspective` does. No second mechanism.
//!
//! What the handle row holds (name, state, owners) moves with the perspective. What the store
//! holds (links, shapes, the type index, the scope index, the receipts) is in the checkpoint. A
//! perspective with a neighbourhood is refused: its link language, its pending diffs and its
//! flow bookkeeping are rows and a running language that this move does not carry.

use super::gate;
use crate::perspectives::{self, get_perspective};
use crate::types::PerspectiveHandle;
use std::path::PathBuf;
use std::time::{Duration, Instant};

/// What an export carries.
#[derive(Debug)]
pub struct Exported {
    pub handle: PerspectiveHandle,
    /// The tar.gz of `perspectives/<uuid>/sparql_store`.
    pub archive: Vec<u8>,
    /// How long the gate waited for writes in flight, in milliseconds.
    pub drain_ms: u64,
    /// How long the checkpoint and the archive took, in milliseconds.
    pub checkpoint_ms: u64,
}

/// Whether `uuid` is safe as a folder name.
fn valid_uuid(uuid: &str) -> bool {
    !uuid.is_empty()
        && uuid.len() <= 64
        && uuid
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_')
}

/// Closes the gate of `uuid`, then checkpoints its store. On any failure the gate opens again.
pub async fn export(uuid: &str, drain_limit: Duration) -> Result<Exported, String> {
    if !valid_uuid(uuid) {
        return Err(format!("{uuid:?} is not a perspective uuid"));
    }
    let instance = get_perspective(uuid).ok_or_else(|| format!("Perspective {uuid} not found"))?;
    let handle = instance.persisted.snapshot();
    if handle.neighbourhood.is_some() || handle.shared_url.is_some() {
        return Err(format!(
            "perspective {uuid} is a neighbourhood: its link language does not move with a shard"
        ));
    }
    let data_path = perspectives::get_app_data_path()
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;

    let began = Instant::now();
    gate::close(uuid, drain_limit).await?;
    let drain_ms = began.elapsed().as_millis() as u64;
    let began = Instant::now();
    let store = instance.sparql_store.clone();
    let staging = PathBuf::from(data_path).join(format!(".shard-{}", uuid::Uuid::new_v4()));
    let id = uuid.to_string();
    let staged = staging.clone();
    let archive = tokio::task::spawn_blocking(move || {
        let result = (|| {
            let dir = crate::perspective_snapshot::checkpoint_stores(&[(id, store)], &staged)?;
            crate::perspective_snapshot::create_snapshot(&dir)
        })();
        let _ = std::fs::remove_dir_all(&staged);
        result
    })
    .await
    .map_err(|e| e.to_string())
    .and_then(|r| r.map_err(|e| e.to_string()));
    match archive {
        Ok(archive) => Ok(Exported {
            handle,
            archive,
            drain_ms,
            checkpoint_ms: began.elapsed().as_millis() as u64,
        }),
        Err(e) => {
            gate::reopen(uuid);
            Err(e)
        }
    }
}

/// Opens the exported perspective on this executor. Refused when a perspective or a folder of
/// that uuid is here already: an import never merges.
pub async fn import(
    handle: PerspectiveHandle,
    archive: Vec<u8>,
) -> Result<PerspectiveHandle, String> {
    let uuid = handle.uuid.clone();
    if !valid_uuid(&uuid) {
        return Err(format!("{uuid:?} is not a perspective uuid"));
    }
    if handle.neighbourhood.is_some() || handle.shared_url.is_some() {
        return Err(format!("perspective {uuid} is a neighbourhood"));
    }
    if get_perspective(&uuid).is_some() {
        return Err(format!("Perspective with uuid {uuid} already exists"));
    }
    let data_path = perspectives::get_app_data_path()
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    let folder = perspectives::perspective_dir(&uuid).expect("a data path is set");
    if folder.exists() {
        return Err(format!("{folder:?} exists: an import never merges"));
    }
    let unpack_to = PathBuf::from(data_path);
    let id = uuid.clone();
    tokio::task::spawn_blocking(move || {
        crate::perspective_snapshot::restore_snapshot(&unpack_to, &archive)?;
        // The archive holds the one perspective it was made of.
        let unpacked = unpack_to
            .join("perspectives")
            .join(&id)
            .join("sparql_store");
        if unpacked.is_dir() {
            Ok(())
        } else {
            Err(anyhow::anyhow!("the archive holds no store of {id}"))
        }
    })
    .await
    .map_err(|e| e.to_string())?
    .map_err(|e| e.to_string())?;
    perspectives::add_perspective(handle.clone(), None).await?;
    Ok(handle)
}

/// Removes the exported perspective from this executor and opens its gate again: the move has
/// finished and the other side holds it. The answer comes after the perspective's store is
/// closed (its background tasks have ended and nothing holds a clone of the store), so the
/// perspective can come back to this executor at once.
pub async fn release(uuid: &str) -> Result<(), String> {
    if !gate::is_closed(uuid) {
        return Err(format!(
            "the gate of {uuid} is open: release only follows an export"
        ));
    }
    let instance = perspectives::remove_perspective(uuid)
        .await
        .ok_or_else(|| format!("Perspective {uuid} not found"))?;
    let watch = instance.sparql_store.open_watch();
    drop(instance);
    let end = Instant::now() + CLOSE_LIMIT;
    while watch.is_open() {
        if Instant::now() >= end {
            return Err(format!(
                "the store of {uuid} is still open {CLOSE_LIMIT:?} after its removal"
            ));
        }
        tokio::time::sleep(Duration::from_millis(10)).await;
    }
    gate::reopen(uuid);
    Ok(())
}

/// How long `release` waits for the store of a removed perspective to close.
const CLOSE_LIMIT: Duration = Duration::from_secs(30);
