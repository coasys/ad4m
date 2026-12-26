//! The executor's side of a shard move: export one perspective, serve it in chunks, import it,
//! release it.
//!
//! The export is the checkpoint the periodic folder snapshot takes
//! ([`crate::perspective_snapshot::checkpoint_stores`], RocksDB hard links, the writer is not
//! paused) of this perspective's store only, archived with the same tar.gz code
//! ([`crate::perspective_snapshot::create_snapshot_file`]) into a staging file in the data
//! folder, plus the perspective's handle row. The archive never sits in memory and never travels
//! in one frame: the source serves the staging file in slices of at most [`MAX_CHUNK`]
//! ([`chunk`]), and the target pulls them itself ([`import`]), writes them to a staging file of
//! its own, checks the SHA-256 and unpacks it the way a restore does
//! ([`crate::perspective_snapshot::restore_snapshot_file`]). Then it opens the perspective as
//! `add_perspective` does. No second mechanism.
//!
//! What the handle row holds (name, state, owners) moves with the perspective. What the store
//! holds (links, shapes, the type index, the scope index, the receipts) is in the checkpoint. A
//! perspective with a neighbourhood is refused: its link language, its pending diffs and its
//! flow bookkeeping are rows and a running language that this move does not carry.
//!
//! A move copies the store in rounds ([`prepare`], [`stage`]: the base, with the gate open, then
//! catch-ups with the gate open: the files the previous checkpoint lacks; then [`export`] with
//! `delta`, [`import`]: the files the last checkpoint lacks, with the gate closed; see
//! [`super::delta`]), so the gate is closed for a small delta, not for the store.
//!
//! A staging file lives from the export (or the prepare) to the release of its perspective, or to
//! the abandon of the move ([`discard`]). Whatever a crash leaves is removed when the executor
//! starts ([`sweep_staging`]). An import of the target that outlives its caller's timeout is
//! stopped and removed by [`abandon`]; [`release`] can be repeated.

use super::gate;
use super::rpc::ShardRpc;
use crate::perspectives::{self, get_perspective};
use crate::types::PerspectiveHandle;
use base64::Engine;
use serde_json::json;
use sha2::{Digest, Sha256};
use std::collections::{BTreeMap, HashMap};
use std::io::{Read, Seek, SeekFrom, Write};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};
use tokio_util::sync::CancellationToken;

/// The most bytes one `shard.chunk` serves.
pub const MAX_CHUNK: u64 = 4 * 1024 * 1024;

/// The folder of staging files, inside the data folder.
const STAGING_DIR: &str = ".shard-stage";

/// How long the target waits for one chunk.
const CHUNK_LIMIT: Duration = Duration::from_secs(60);

/// What an export carries.
#[derive(Debug)]
pub struct Exported {
    pub handle: PerspectiveHandle,
    /// Names the staging file to [`chunk`].
    pub token: String,
    /// The size of the tar.gz of `perspectives/<uuid>/sparql_store`.
    pub bytes: u64,
    /// The SHA-256 of the archive, hex.
    pub sha256: String,
    /// With a delta archive: the name of every file of the store, so that the target removes
    /// the files of its base that the store does not have any more.
    pub keep: Option<Vec<String>>,
    /// How long the gate waited for writes in flight, in milliseconds.
    pub drain_ms: u64,
    /// How long the checkpoint and the archive took, in milliseconds.
    pub checkpoint_ms: u64,
}

struct Staged {
    uuid: String,
    path: PathBuf,
    bytes: u64,
}

/// The exports being served, by token.
static STAGED: Mutex<Option<HashMap<String, Staged>>> = Mutex::new(None);

fn with_staged<T>(f: impl FnOnce(&mut HashMap<String, Staged>) -> T) -> T {
    let mut guard = STAGED.lock().unwrap_or_else(|e| e.into_inner());
    f(guard.get_or_insert_with(HashMap::new))
}

/// Whether `uuid` is safe as a folder name.
fn valid_uuid(uuid: &str) -> bool {
    !uuid.is_empty()
        && uuid.len() <= 64
        && uuid
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_')
}

fn staging_dir(data_path: &str) -> PathBuf {
    PathBuf::from(data_path).join(STAGING_DIR)
}

/// Removes every staging file and folder of an earlier run: no move survives a restart, so
/// nothing in the staging folder is in use when the executor starts.
pub fn sweep_staging(data_path: &str) {
    let dir = staging_dir(data_path);
    if dir.exists() {
        if let Err(e) = std::fs::remove_dir_all(&dir) {
            log::warn!("could not remove the shard staging folder {dir:?}: {e}");
        }
    }
}

/// With `delta`, the archive holds only what the base of [`prepare`] does not, and
/// [`Exported::keep`] names every file the store has.
pub async fn export(uuid: &str, drain_limit: Duration, delta: bool) -> Result<Exported, String> {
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
    let base = if delta {
        Some(
            with_bases(|bases| bases.get(uuid).map(|b| b.files.clone()))
                .ok_or_else(|| format!("no base of {uuid} is staged: prepare it first"))?,
        )
    } else {
        None
    };

    let began = Instant::now();
    gate::close(uuid, drain_limit).await?;
    let drain_ms = began.elapsed().as_millis() as u64;
    let began = Instant::now();
    let store = instance.sparql_store.clone();
    let token = uuid::Uuid::new_v4().to_string();
    let dir = staging_dir(&data_path);
    let checkpoint = dir.join(format!("{token}.checkpoint"));
    let archive = dir.join(format!("{token}.tar.gz"));
    let id = uuid.to_string();
    let (checkpoint_dir, archive_file) = (checkpoint.clone(), archive.clone());
    let made = tokio::task::spawn_blocking(move || {
        let result = checkpoint_archive(&id, store, &checkpoint_dir, &archive_file, base.as_ref())
            .map(|a| (a.bytes, a.sha256, a.keep));
        let _ = std::fs::remove_dir_all(&checkpoint_dir);
        if result.is_err() {
            let _ = std::fs::remove_file(&archive_file);
        }
        result
    })
    .await
    .map_err(|e| e.to_string())
    .and_then(|r| r.map_err(|e| e.to_string()));
    match made {
        Ok((bytes, sha256, keep)) => {
            with_staged(|staged| {
                staged.insert(
                    token.clone(),
                    Staged {
                        uuid: uuid.to_string(),
                        path: archive,
                        bytes,
                    },
                )
            });
            Ok(Exported {
                handle,
                token,
                bytes,
                sha256,
                keep,
                drain_ms,
                checkpoint_ms: began.elapsed().as_millis() as u64,
            })
        }
        Err(e) => {
            gate::reopen(uuid);
            Err(e)
        }
    }
}

/// What [`prepare`] made.
#[derive(Debug)]
pub struct Prepared {
    pub token: String,
    pub bytes: u64,
    pub sha256: String,
    /// Of a catch-up: the name of every file of the store, as with a delta export. The archive
    /// holds only the files the previous base lacks.
    pub keep: Option<Vec<String>>,
}

/// A checkpoint archived: the whole store, or with a base only the files it lacks.
struct Archived {
    bytes: u64,
    sha256: String,
    /// The names and sizes of the files of the checkpoint's store.
    files: BTreeMap<String, u64>,
    /// With a base: the name of every file of the store.
    keep: Option<Vec<String>>,
}

/// Checkpoints `store` into `checkpoint_dir` and archives it into `archive`: the whole store, or
/// with `base` the files it lacks ([`super::delta::link_delta`]). Does not close the gate and
/// does not compact.
fn checkpoint_archive(
    id: &str,
    store: Arc<crate::perspectives::sparql_store::SparqlStore>,
    checkpoint_dir: &Path,
    archive: &Path,
    base: Option<&BTreeMap<String, u64>>,
) -> anyhow::Result<Archived> {
    std::fs::create_dir_all(checkpoint_dir)?;
    let stores =
        crate::perspective_snapshot::checkpoint_stores(&[(id.to_string(), store)], checkpoint_dir)?;
    let store_dir = stores.join(id).join("sparql_store");
    let files = super::delta::files_of(&store_dir)?;
    match base {
        None => {
            let (bytes, sha256) =
                crate::perspective_snapshot::create_snapshot_file(&stores, archive)?;
            Ok(Archived {
                bytes,
                sha256,
                files,
                keep: None,
            })
        }
        Some(base) => {
            let out = checkpoint_dir.join("delta");
            let keep = super::delta::link_delta(
                base,
                &store_dir,
                &out.join("perspectives").join(id).join("sparql_store"),
            )?;
            let archived = crate::perspective_snapshot::create_snapshot_file(
                &out.join("perspectives"),
                archive,
            );
            let _ = std::fs::remove_dir_all(&out);
            let (bytes, sha256) = archived?;
            Ok(Archived {
                bytes,
                sha256,
                files,
                keep: Some(keep),
            })
        }
    }
}

/// A checkpoint of the store that stays on the source until the move ends: the base the delta of
/// [`export`] is made against.
struct Base {
    /// The names and sizes of the files of the checkpoint's store.
    files: BTreeMap<String, u64>,
    /// The folder that holds the checkpoint (hard links, so it costs the space of what
    /// compaction removes from the store meanwhile).
    checkpoint: PathBuf,
}

static BASES: Mutex<Option<HashMap<String, Base>>> = Mutex::new(None);

fn with_bases<T>(f: impl FnOnce(&mut HashMap<String, Base>) -> T) -> T {
    let mut guard = BASES.lock().unwrap_or_else(|e| e.into_inner());
    f(guard.get_or_insert_with(HashMap::new))
}

/// A checkpoint of the store taken while writes go on (the gate is not closed): archives it into
/// a staging file the target pulls, and keeps it as the base of the next delta.
///
/// The first call (`catch_up` false) compacts the store and archives it whole. One base per
/// perspective: a second such call is refused until [`discard`] (the move ended or was
/// abandoned) removes it. With `catch_up` the call takes a new checkpoint without compacting,
/// archives only the files the base lacks, and makes the new checkpoint the base: the mover
/// repeats it until little is left to send, so that the delta of [`export`], with the gate
/// closed, is small even when RocksDB compacted while the base travelled.
pub async fn prepare(uuid: &str, catch_up: bool) -> Result<Prepared, String> {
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
    let previous = with_bases(|bases| bases.get(uuid).map(|b| b.files.clone()));
    let base = match (catch_up, previous) {
        (false, None) => None,
        (false, Some(_)) => {
            return Err(format!("a base of {uuid} is staged already: a move runs"));
        }
        (true, Some(files)) => Some(files),
        (true, None) => {
            return Err(format!("no base of {uuid} is staged: prepare it first"));
        }
    };
    let store = instance.sparql_store.clone();
    let token = uuid::Uuid::new_v4().to_string();
    let dir = staging_dir(&data_path);
    let checkpoint = dir.join(format!("{token}.checkpoint"));
    let archive = dir.join(format!("{token}.tar.gz"));
    let id = uuid.to_string();
    let (checkpoint_dir, archive_file) = (checkpoint.clone(), archive.clone());
    let made = tokio::task::spawn_blocking(move || {
        let result = (|| -> anyhow::Result<Archived> {
            if base.is_none() {
                // Flush and compact first, while writes go on. Then the base holds every write
                // in bottom-level tables, and not in the write-ahead log, which every delta
                // sends whole. RocksDB may still compact on its own after this (a small flush
                // that lands late adds a level-0 table, and the compaction it triggers rewrites
                // every table under a new name with the same content): the catch-ups of the
                // mover take that out of the gate-closed delta.
                store.optimize()?;
            }
            checkpoint_archive(&id, store, &checkpoint_dir, &archive_file, base.as_ref())
        })();
        if result.is_err() {
            let _ = std::fs::remove_dir_all(&checkpoint_dir);
            let _ = std::fs::remove_file(&archive_file);
        }
        result
    })
    .await
    .map_err(|e| e.to_string())
    .and_then(|r| r.map_err(|e| e.to_string()))?;
    let Archived {
        bytes,
        sha256,
        files,
        keep,
    } = made;
    let replaced = with_bases(|bases| {
        if bases.contains_key(uuid) != catch_up {
            // Another prepare of this perspective won the race (or the move was discarded).
            return Err(());
        }
        Ok(bases.insert(
            uuid.to_string(),
            Base {
                files,
                checkpoint: checkpoint.clone(),
            },
        ))
    });
    match replaced {
        Err(()) => {
            let _ = std::fs::remove_dir_all(&checkpoint);
            let _ = std::fs::remove_file(&archive);
            return Err(format!("a base of {uuid} is staged already: a move runs"));
        }
        Ok(Some(old)) => {
            let _ = std::fs::remove_dir_all(old.checkpoint);
        }
        Ok(None) => {}
    }
    with_staged(|staged| {
        staged.insert(
            token.clone(),
            Staged {
                uuid: uuid.to_string(),
                path: archive,
                bytes,
            },
        )
    });
    Ok(Prepared {
        token,
        bytes,
        sha256,
        keep,
    })
}

/// `len` bytes (at most [`MAX_CHUNK`], fewer at the end) of the staged archive `token` from
/// `offset`.
pub async fn chunk(token: &str, offset: u64, len: u64) -> Result<Vec<u8>, String> {
    if len > MAX_CHUNK {
        return Err(format!("a chunk is at most {MAX_CHUNK} bytes, not {len}"));
    }
    let (path, bytes) = with_staged(|staged| {
        staged
            .get(token)
            .map(|s| (s.path.clone(), s.bytes))
            .ok_or_else(|| format!("staged export {token} not found"))
    })?;
    if offset > bytes {
        return Err(format!("offset {offset} is past the end ({bytes} bytes)"));
    }
    let len = len.min(bytes - offset) as usize;
    tokio::task::spawn_blocking(move || {
        let mut file = std::fs::File::open(path).map_err(|e| e.to_string())?;
        file.seek(SeekFrom::Start(offset))
            .map_err(|e| e.to_string())?;
        let mut data = vec![0u8; len];
        file.read_exact(&mut data).map_err(|e| e.to_string())?;
        Ok(data)
    })
    .await
    .map_err(|e| e.to_string())?
}

/// Removes the staging files of `uuid`: the move is over or abandoned.
pub fn discard(uuid: &str) {
    let gone: Vec<PathBuf> = with_staged(|staged| {
        let tokens: Vec<String> = staged
            .iter()
            .filter(|(_, s)| s.uuid == uuid)
            .map(|(t, _)| t.clone())
            .collect();
        tokens
            .into_iter()
            .filter_map(|t| staged.remove(&t))
            .map(|s| s.path)
            .collect()
    });
    for path in gone {
        let _ = std::fs::remove_file(path);
    }
    if let Some(base) = with_bases(|bases| bases.remove(uuid)) {
        let _ = std::fs::remove_dir_all(base.checkpoint);
    }
}

/// Where to pull an archive from.
#[derive(Debug, Clone)]
pub struct Source {
    /// The source executor's socket (`ws://…/api/v1/ws?token=…`).
    pub url: String,
    pub token: String,
    pub bytes: u64,
    pub sha256: String,
}

/// Pulls the archive of `source` into the file `to`, in chunks, hashing as it goes. Returns when
/// every byte has come and the hash matches.
async fn pull(source: &Source, to: &Path, cancel: &CancellationToken) -> Result<(), String> {
    let mut socket = ShardRpc::open(&source.url).await?;
    let result = async {
        let mut file = std::io::BufWriter::new(
            std::fs::File::create(to).map_err(|e| format!("create {to:?}: {e}"))?,
        );
        let mut hasher = Sha256::new();
        let mut offset = 0u64;
        while offset < source.bytes {
            if cancel.is_cancelled() {
                return Err(ABANDONED.to_string());
            }
            let len = (source.bytes - offset).min(MAX_CHUNK);
            let reply = socket
                .call(
                    "shard.chunk",
                    json!({"token": source.token, "offset": offset, "len": len}),
                    CHUNK_LIMIT,
                )
                .await?;
            let data = base64::engine::general_purpose::STANDARD
                .decode(reply["data"].as_str().unwrap_or("").as_bytes())
                .map_err(|e| format!("a chunk is not base64: {e}"))?;
            if data.len() as u64 != len {
                return Err(format!(
                    "the chunk at {offset} has {} bytes, not {len}",
                    data.len()
                ));
            }
            hasher.update(&data);
            file.write_all(&data).map_err(|e| e.to_string())?;
            offset += len;
        }
        file.flush().map_err(|e| e.to_string())?;
        let got = hex::encode(hasher.finalize());
        if got != source.sha256 {
            return Err(format!(
                "the archive's hash is {got}, the source's was {}",
                source.sha256
            ));
        }
        Ok(())
    }
    .await;
    socket.close().await;
    result
}

/// Pulls the archive of `source` and opens the exported perspective on this executor. Refused
/// when a perspective or a folder of that uuid is here already: an import never merges. A
/// failure leaves no staging file and no folder of the perspective behind.
pub async fn import(
    handle: PerspectiveHandle,
    source: Source,
    keep: Option<Vec<String>>,
) -> Result<PerspectiveHandle, String> {
    import_with(handle, keep, |file, cancel| async move {
        pull(&source, &file, &cancel).await
    })
    .await
}

/// The message of an import that [`abandon`] ended.
const ABANDONED: &str = "the move was abandoned";

/// An import that runs here: [`abandon`] cancels it and waits for it to end.
struct ImportSlot {
    cancel: CancellationToken,
    running: Arc<tokio::sync::Mutex<()>>,
}

static IMPORTS: Mutex<Option<HashMap<String, Arc<ImportSlot>>>> = Mutex::new(None);

fn with_imports<T>(f: impl FnOnce(&mut HashMap<String, Arc<ImportSlot>>) -> T) -> T {
    let mut guard = IMPORTS.lock().unwrap_or_else(|e| e.into_inner());
    f(guard.get_or_insert_with(HashMap::new))
}

/// An import (or stage) of one perspective that runs: holds its slot until it ends, also when
/// its call is dropped halfway.
struct Registered {
    uuid: String,
    slot: Arc<ImportSlot>,
    _running: tokio::sync::OwnedMutexGuard<()>,
}

impl Drop for Registered {
    fn drop(&mut self) {
        with_imports(|imports| {
            if imports
                .get(&self.uuid)
                .is_some_and(|s| Arc::ptr_eq(s, &self.slot))
            {
                imports.remove(&self.uuid);
            }
        });
    }
}

/// Registers an import of `uuid`; one at a time.
fn register(uuid: &str) -> Result<Registered, String> {
    let slot = Arc::new(ImportSlot {
        cancel: CancellationToken::new(),
        running: Arc::new(tokio::sync::Mutex::new(())),
    });
    let running = slot
        .running
        .clone()
        .try_lock_owned()
        .map_err(|_| "an import of this perspective runs".to_string())?;
    let registered = with_imports(|imports| match imports.get(uuid) {
        Some(_) => false,
        None => {
            imports.insert(uuid.to_string(), slot.clone());
            true
        }
    });
    if !registered {
        return Err(format!("an import of {uuid} runs"));
    }
    Ok(Registered {
        uuid: uuid.to_string(),
        slot,
        _running: running,
    })
}

/// Where the base of a move waits on the target: `perspectives/<uuid>/sparql_store` inside.
fn base_dir(data_path: &str, uuid: &str) -> PathBuf {
    staging_dir(data_path).join(format!("base-{uuid}"))
}

/// Where the delta of a move is unpacked on the target.
fn delta_dir(data_path: &str, uuid: &str) -> PathBuf {
    staging_dir(data_path).join(format!("delta-{uuid}"))
}

/// [`import`] with the way the archive reaches the staging file left to `fetch`. The import is
/// registered under its perspective until it ends, so that [`abandon`] can stop it: the fetch
/// ends early when the token is cancelled, and nothing is unpacked after that. With `keep` the
/// archive is a delta over the base [`stage`] unpacked.
async fn import_with<F, Fut>(
    handle: PerspectiveHandle,
    keep: Option<Vec<String>>,
    fetch: F,
) -> Result<PerspectiveHandle, String>
where
    F: FnOnce(PathBuf, CancellationToken) -> Fut,
    Fut: std::future::Future<Output = Result<(), String>>,
{
    let data_path = perspectives::get_app_data_path()
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    check_importable(&handle)?;
    let registered = register(&handle.uuid)?;
    let dir = staging_dir(&data_path);
    std::fs::create_dir_all(&dir).map_err(|e| format!("create {dir:?}: {e}"))?;
    let file = dir.join(format!("in-{}.tar.gz", uuid::Uuid::new_v4()));
    // Also when the call is dropped (its socket closed) halfway.
    let _staged = RemoveOnDrop(file.clone());
    fetch(file.clone(), registered.slot.cancel.clone()).await?;
    if registered.slot.cancel.is_cancelled() {
        return Err(ABANDONED.to_string());
    }
    match keep {
        None => import_file(handle, &file).await,
        Some(keep) => import_delta(handle, &file, &keep).await,
    }
}

/// The first half of an import: pulls the base archive that [`prepare`] made on the source and
/// unpacks it into a staging folder, while the source still takes writes. The perspective is
/// not opened. [`import`] with a `keep` list completes it; [`abandon`] removes it.
pub async fn stage(uuid: &str, source: Source, keep: Option<Vec<String>>) -> Result<(), String> {
    stage_with(uuid, keep, |file, cancel| async move {
        pull(&source, &file, &cancel).await
    })
    .await
}

/// [`stage`] with the way the archive reaches the staging file left to `fetch`.
async fn stage_with<F, Fut>(uuid: &str, keep: Option<Vec<String>>, fetch: F) -> Result<(), String>
where
    F: FnOnce(PathBuf, CancellationToken) -> Fut,
    Fut: std::future::Future<Output = Result<(), String>>,
{
    if !valid_uuid(uuid) {
        return Err(format!("{uuid:?} is not a perspective uuid"));
    }
    let data_path = perspectives::get_app_data_path()
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    if get_perspective(uuid).is_some() {
        return Err(format!("Perspective with uuid {uuid} already exists"));
    }
    let folder = perspectives::perspective_dir(uuid)
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    if folder.exists() {
        return Err(format!("{folder:?} exists: an import never merges"));
    }
    let registered = register(uuid)?;
    let dir = staging_dir(&data_path);
    let base = base_dir(&data_path, uuid);
    if keep.is_none() {
        let _ = std::fs::remove_dir_all(&base);
    }
    std::fs::create_dir_all(&dir).map_err(|e| format!("create {dir:?}: {e}"))?;
    let file = dir.join(format!("in-{}.tar.gz", uuid::Uuid::new_v4()));
    let _staged = RemoveOnDrop(file.clone());
    fetch(file.clone(), registered.slot.cancel.clone()).await?;
    if registered.slot.cancel.is_cancelled() {
        return Err(ABANDONED.to_string());
    }
    let (unpack_to, archive, id) = (base.clone(), file.clone(), uuid.to_string());
    let delta = delta_dir(&data_path, uuid);
    let unpacked = tokio::task::spawn_blocking(move || {
        let store = unpack_to
            .join("perspectives")
            .join(&id)
            .join("sparql_store");
        match keep {
            // A catch-up: the archive holds what the staged base lacks.
            Some(keep) => lay_delta(&store, &delta, &archive, &id, &keep),
            None => {
                crate::perspective_snapshot::restore_snapshot_file(&unpack_to, &archive)?;
                if store.is_dir() {
                    Ok(())
                } else {
                    Err(anyhow::anyhow!("the archive holds no store of {id}"))
                }
            }
        }
    })
    .await
    .map_err(|e| e.to_string())
    .and_then(|r| r.map_err(|e| e.to_string()));
    if unpacked.is_err() {
        let _ = std::fs::remove_dir_all(&base);
    }
    unpacked
}

/// Unpacks the delta `archive` into `delta` and lays it over the staged base store `store`: the
/// files of `keep` are what the store consists of. The folder `delta` is removed after.
fn lay_delta(
    store: &Path,
    delta: &Path,
    archive: &Path,
    id: &str,
    keep: &[String],
) -> anyhow::Result<()> {
    if !store.is_dir() {
        anyhow::bail!(
            "no base of {id} is staged here: the stage did not run, or the executor restarted"
        );
    }
    let _ = std::fs::remove_dir_all(delta);
    let laid = (|| -> anyhow::Result<()> {
        crate::perspective_snapshot::restore_snapshot_file(delta, archive)?;
        super::delta::overlay(
            store,
            &delta.join("perspectives").join(id).join("sparql_store"),
            keep,
        )?;
        Ok(())
    })();
    let _ = std::fs::remove_dir_all(delta);
    laid
}

/// The second half of an import: unpacks the delta archive, lays it over the staged base (the
/// files of `keep` are what the store consists of), moves the folder to its place and opens the
/// perspective. A failure leaves no folder of the perspective behind.
async fn import_delta(
    handle: PerspectiveHandle,
    archive: &Path,
    keep: &[String],
) -> Result<PerspectiveHandle, String> {
    check_importable(&handle)?;
    let uuid = handle.uuid.clone();
    let data_path = perspectives::get_app_data_path()
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    let folder = perspectives::perspective_dir(&uuid)
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    let base = base_dir(&data_path, &uuid);
    let delta = delta_dir(&data_path, &uuid);
    let (base_one, delta_one) = (base.clone(), delta.clone());
    let (archive, keep, id, to) = (
        archive.to_path_buf(),
        keep.to_vec(),
        uuid.clone(),
        folder.clone(),
    );
    let placed = tokio::task::spawn_blocking(move || {
        (|| -> anyhow::Result<()> {
            let store = base_one.join("perspectives").join(&id);
            lay_delta(
                &store.join("sparql_store"),
                &delta_one,
                &archive,
                &id,
                &keep,
            )?;
            if let Some(parent) = to.parent() {
                std::fs::create_dir_all(parent)?;
            }
            std::fs::rename(&store, &to)?;
            Ok(())
        })()
    })
    .await
    .map_err(|e| e.to_string())
    .and_then(|r| r.map_err(|e| e.to_string()));
    let opened = match placed {
        Ok(()) => perspectives::add_perspective(handle.clone(), None).await,
        Err(e) => Err(e),
    };
    let _ = std::fs::remove_dir_all(&base);
    match opened {
        Ok(()) => Ok(handle),
        Err(e) => {
            let _ = std::fs::remove_dir_all(&folder);
            Err(e)
        }
    }
}

/// The move that imports `uuid` here was abandoned (the mover gave up on it, or its call timed
/// out while this import still ran): stops the import, waits until it has ended, and removes
/// what it or an earlier import left, the perspective, its files and the staged base. Nothing
/// here is left to land later, and it is the same when nothing runs or nothing is here.
pub async fn abandon(uuid: &str) -> Result<(), String> {
    if !valid_uuid(uuid) {
        return Err(format!("{uuid:?} is not a perspective uuid"));
    }
    if let Some(slot) = with_imports(|imports| imports.get(uuid).cloned()) {
        slot.cancel.cancel();
        // Held by the import until it returns or is dropped.
        let _ended = slot.running.lock().await;
    }
    remove_here(uuid).await?;
    if let Some(data_path) = perspectives::get_app_data_path() {
        let _ = std::fs::remove_dir_all(base_dir(&data_path, uuid));
        let _ = std::fs::remove_dir_all(delta_dir(&data_path, uuid));
    }
    Ok(())
}

/// Removes a file when it goes out of scope.
struct RemoveOnDrop(PathBuf);

impl Drop for RemoveOnDrop {
    fn drop(&mut self) {
        let _ = std::fs::remove_file(&self.0);
    }
}

fn check_importable(handle: &PerspectiveHandle) -> Result<(), String> {
    let uuid = &handle.uuid;
    if !valid_uuid(uuid) {
        return Err(format!("{uuid:?} is not a perspective uuid"));
    }
    if handle.neighbourhood.is_some() || handle.shared_url.is_some() {
        return Err(format!("perspective {uuid} is a neighbourhood"));
    }
    if get_perspective(uuid).is_some() {
        return Err(format!("Perspective with uuid {uuid} already exists"));
    }
    let folder = perspectives::perspective_dir(uuid)
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    if folder.exists() {
        return Err(format!("{folder:?} exists: an import never merges"));
    }
    Ok(())
}

/// Unpacks the archive file and opens the perspective. When the store does not open, the
/// unpacked folder goes again and the error is the answer.
pub async fn import_file(
    handle: PerspectiveHandle,
    archive: &Path,
) -> Result<PerspectiveHandle, String> {
    check_importable(&handle)?;
    let uuid = handle.uuid.clone();
    let data_path = perspectives::get_app_data_path()
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    let folder = perspectives::perspective_dir(&uuid)
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    let unpack_to = PathBuf::from(data_path);
    let (id, file) = (uuid.clone(), archive.to_path_buf());
    let unpacked = tokio::task::spawn_blocking(move || {
        crate::perspective_snapshot::restore_snapshot_file(&unpack_to, &file)?;
        // The archive holds the one perspective it was made of.
        if unpack_to
            .join("perspectives")
            .join(&id)
            .join("sparql_store")
            .is_dir()
        {
            Ok(())
        } else {
            Err(anyhow::anyhow!("the archive holds no store of {id}"))
        }
    })
    .await
    .map_err(|e| e.to_string())
    .and_then(|r| r.map_err(|e| e.to_string()));
    let opened = match unpacked {
        Ok(()) => perspectives::add_perspective(handle.clone(), None).await,
        Err(e) => Err(e),
    };
    match opened {
        Ok(()) => Ok(handle),
        Err(e) => {
            let _ = std::fs::remove_dir_all(&folder);
            Err(e)
        }
    }
}

/// Removes the exported perspective from this executor and opens its gate again: the move has
/// finished and the other side holds it. The answer comes after the perspective's store is
/// closed (its background tasks have ended and nothing holds a clone of the store), so the
/// perspective can come back to this executor at once. The staging file goes too.
pub async fn release(uuid: &str) -> Result<(), String> {
    remove_here(uuid).await?;
    gate::reopen(uuid);
    Ok(())
}

/// Removes the staging files and the perspective `uuid` from this executor, and waits until
/// its store is closed. Nothing here is not an error: the call can be repeated.
async fn remove_here(uuid: &str) -> Result<(), String> {
    discard(uuid);
    let Some(instance) = perspectives::remove_perspective(uuid).await else {
        return Ok(());
    };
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
    Ok(())
}

/// The move of `uuid` was abandoned: its gate opens again and its staging file goes.
pub fn reopen(uuid: &str) {
    discard(uuid);
    gate::reopen(uuid);
}

/// How long `release` waits for the store of a removed perspective to close.
const CLOSE_LIMIT: Duration = Duration::from_secs(30);

#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::interpretation_test_support::ensure_db_init;
    use crate::perspectives::{get_app_data_path, restore_app_data_path, set_app_data_path};
    use crate::types::PerspectiveState;

    /// The data path is global: one test at a time owns it.
    static DATA_PATH: tokio::sync::Mutex<()> = tokio::sync::Mutex::const_new(());

    /// A data path of its own, restored when dropped.
    struct Data {
        dir: tempfile::TempDir,
        previous: Option<String>,
    }

    impl Data {
        fn new() -> Data {
            crate::test_utils::setup_wallet();
            ensure_db_init();
            let dir = tempfile::tempdir().unwrap();
            let previous = get_app_data_path();
            set_app_data_path(dir.path().to_str().unwrap().to_string());
            Data { dir, previous }
        }
    }

    impl Drop for Data {
        fn drop(&mut self) {
            restore_app_data_path(self.previous.take());
        }
    }

    fn handle(uuid: &str) -> PerspectiveHandle {
        PerspectiveHandle {
            uuid: uuid.to_string(),
            name: Some(uuid.to_string()),
            neighbourhood: None,
            shared_url: None,
            state: PerspectiveState::Private,
            owners: None,
        }
    }

    fn stored(uuid: &str) -> bool {
        crate::db_backend::db_backend()
            .get_all_perspectives()
            .unwrap()
            .iter()
            .any(|h| h.uuid == uuid)
    }

    /// An archive whose store holds a file that is no store: it unpacks, and it does not open.
    fn archive_of_a_broken_store(uuid: &str, work: &Path) -> PathBuf {
        let store = work.join("perspectives").join(uuid).join("sparql_store");
        std::fs::create_dir_all(&store).unwrap();
        std::fs::write(store.join("CURRENT"), "not a rocksdb").unwrap();
        let archive = work.join("broken.tar.gz");
        crate::perspective_snapshot::create_snapshot_file(&work.join("perspectives"), &archive)
            .unwrap();
        archive
    }

    #[tokio::test]
    async fn a_store_that_does_not_open_is_an_error_and_leaves_nothing_behind() {
        let _owns = DATA_PATH.lock().await;
        let data = Data::new();
        let uuid = "unopenable-store";
        // A file where the perspective's folder belongs: its store cannot be created.
        std::fs::create_dir_all(data.dir.path().join("perspectives")).unwrap();
        std::fs::write(data.dir.path().join("perspectives").join(uuid), "x").unwrap();

        let err = perspectives::add_perspective(handle(uuid), None)
            .await
            .unwrap_err();
        assert!(err.contains("does not open"), "{err}");
        assert!(get_perspective(uuid).is_none());
        assert!(!stored(uuid), "the handle row went again");
    }

    #[tokio::test]
    async fn an_import_of_a_store_that_does_not_open_is_an_error_and_leaves_no_folder() {
        let _owns = DATA_PATH.lock().await;
        let data = Data::new();
        let uuid = "broken-import";
        let work = tempfile::tempdir().unwrap();
        let archive = archive_of_a_broken_store(uuid, work.path());

        let err = import_file(handle(uuid), &archive).await.unwrap_err();
        assert!(err.contains("does not open"), "{err}");
        assert!(get_perspective(uuid).is_none());
        assert!(!stored(uuid));
        assert!(
            !data.dir.path().join("perspectives").join(uuid).exists(),
            "the unpacked folder is removed, so the move can try again"
        );
    }

    #[tokio::test]
    async fn a_chunk_is_a_bounded_slice_of_the_staged_archive() {
        let _owns = DATA_PATH.lock().await;
        let data = Data::new();
        let file = data.dir.path().join("staged.tar.gz");
        let body: Vec<u8> = (0..MAX_CHUNK + 10).map(|i| (i % 251) as u8).collect();
        std::fs::write(&file, &body).unwrap();
        with_staged(|staged| {
            staged.insert(
                "tok".to_string(),
                Staged {
                    uuid: "chunked".to_string(),
                    path: file.clone(),
                    bytes: body.len() as u64,
                },
            )
        });

        assert_eq!(chunk("tok", 3, 5).await.unwrap(), body[3..8]);
        let tail = chunk("tok", MAX_CHUNK, MAX_CHUNK).await.unwrap();
        assert_eq!(tail, body[MAX_CHUNK as usize..], "the end is a short chunk");
        let whole = chunk("tok", 0, MAX_CHUNK + 1).await.unwrap_err();
        assert!(whole.contains("at most"), "{whole}");
        let past = chunk("tok", body.len() as u64 + 1, 1).await.unwrap_err();
        assert!(past.contains("past the end"), "{past}");
        let unknown = chunk("other", 0, 1).await.unwrap_err();
        assert!(unknown.contains("not found"), "{unknown}");

        discard("chunked");
        assert!(!file.exists(), "discard removes the staging file");
        assert!(chunk("tok", 0, 1).await.is_err());
    }

    #[tokio::test]
    async fn a_staging_folder_left_by_a_crash_is_removed_at_start() {
        let _owns = DATA_PATH.lock().await;
        let data = Data::new();
        let dir = staging_dir(data.dir.path().to_str().unwrap());
        std::fs::create_dir_all(dir.join("t.checkpoint")).unwrap();
        std::fs::write(dir.join("t.tar.gz"), "x").unwrap();
        sweep_staging(data.dir.path().to_str().unwrap());
        assert!(!dir.exists());
        // Nothing to remove is no error.
        sweep_staging(data.dir.path().to_str().unwrap());
    }

    #[tokio::test]
    async fn a_perspective_moves_through_a_staging_file_with_its_hash_and_its_links() {
        use crate::agent::signatures::TestSigner;
        use crate::types::{Link, LinkExpression, LinkStatus};
        let _owns = DATA_PATH.lock().await;
        let data = Data::new();
        crate::agent::AgentService::init_global_test_instance();
        let uuid = "through-a-file";
        perspectives::add_perspective(handle(uuid), None)
            .await
            .unwrap();
        let signer = TestSigner::generate();
        let instance = get_perspective(uuid).unwrap();
        for i in 0..40 {
            let signed = signer.sign(
                Link {
                    source: format!("ad4m://s/{i}"),
                    predicate: Some("ad4m://p".to_string()),
                    target: format!("ad4m://t/{i}"),
                }
                .normalize(),
            );
            instance
                .sparql_store
                .add_link(&LinkExpression {
                    author: signed.author,
                    timestamp: signed.timestamp,
                    data: signed.data,
                    proof: signed.proof,
                    status: Some(LinkStatus::Shared),
                })
                .unwrap();
        }
        drop(instance);

        let exported = export(uuid, Duration::from_secs(5), false).await.unwrap();
        assert!(gate::is_closed(uuid));
        // Served in slices of 1 KiB, as a target pulls it.
        let pulled = data.dir.path().join("pulled.tar.gz");
        let mut out = std::fs::File::create(&pulled).unwrap();
        let mut hasher = Sha256::new();
        let mut offset = 0;
        while offset < exported.bytes {
            let part = chunk(&exported.token, offset, 1024).await.unwrap();
            assert!(part.len() <= 1024 && !part.is_empty());
            hasher.update(&part);
            out.write_all(&part).unwrap();
            offset += part.len() as u64;
        }
        drop(out);
        assert_eq!(std::fs::metadata(&pulled).unwrap().len(), exported.bytes);
        assert_eq!(hex::encode(hasher.finalize()), exported.sha256);
        let staged_file = with_staged(|s| s.get(&exported.token).unwrap().path.clone());
        assert!(staged_file.exists());

        release(uuid).await.unwrap();
        assert!(
            !staged_file.exists(),
            "the release removes the staging file"
        );
        assert!(get_perspective(uuid).is_none());

        import_file(exported.handle, &pulled).await.unwrap();
        let back = get_perspective(uuid).unwrap();
        let links = back
            .sparql_store
            .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
            .unwrap();
        assert_eq!(links.len(), 40);
        drop(back);
        gate::reopen(uuid);
        let gone = perspectives::remove_perspective(uuid).await;
        assert!(gone.is_some());
    }

    /// Exports a new empty perspective and copies its archive to `copy`; the perspective is
    /// released afterwards, as after a finished move.
    async fn archive_of_a_released_perspective(uuid: &str, copy: &Path) -> PerspectiveHandle {
        crate::agent::AgentService::init_global_test_instance();
        perspectives::add_perspective(handle(uuid), None)
            .await
            .unwrap();
        let exported = export(uuid, Duration::from_secs(5), false).await.unwrap();
        let staged = with_staged(|s| s.get(&exported.token).unwrap().path.clone());
        std::fs::copy(staged, copy).unwrap();
        release(uuid).await.unwrap();
        exported.handle
    }

    /// The mover gave up on an import (its call timed out) while the archive was still on its
    /// way. The abandon stops the import, so the perspective does not land after it.
    #[tokio::test]
    async fn an_import_that_would_land_after_the_abandon_does_not() {
        let _owns = DATA_PATH.lock().await;
        let data = Data::new();
        let uuid = "late-import";
        let archive = data.dir.path().join("late.tar.gz");
        let moved = archive_of_a_released_perspective(uuid, &archive).await;

        let delay = Arc::new(tokio::sync::Notify::new());
        let wait = delay.clone();
        let importing = tokio::spawn(import_with(moved, None, move |file, _| async move {
            // The archive arrives when the test says so.
            wait.notified().await;
            std::fs::copy(archive, file)
                .map(|_| ())
                .map_err(|e| e.to_string())
        }));
        let slot = loop {
            if let Some(slot) = with_imports(|imports| imports.get(uuid).cloned()) {
                break slot;
            }
            tokio::time::sleep(Duration::from_millis(5)).await;
        };
        let abandoning = tokio::spawn(async move { abandon(uuid).await });
        while !slot.cancel.is_cancelled() {
            tokio::time::sleep(Duration::from_millis(5)).await;
        }
        delay.notify_one();

        let landed = importing.await.unwrap();
        assert_eq!(landed.unwrap_err(), ABANDONED);
        abandoning.await.unwrap().unwrap();
        assert!(
            get_perspective(uuid).is_none(),
            "it landed after the abandon"
        );
        assert!(!stored(uuid));
        assert!(!data.dir.path().join("perspectives").join(uuid).exists());
        assert!(with_imports(|imports| imports.is_empty()));
    }

    /// The two-phase move: the base is copied while writes go on; what is written and removed
    /// after it comes in the delta, and the target holds the source's latest state.
    #[tokio::test]
    async fn writes_and_removals_after_the_base_arrive_in_the_delta() {
        use crate::agent::signatures::TestSigner;
        use crate::types::{Link, LinkExpression, LinkStatus};
        let _owns = DATA_PATH.lock().await;
        let data = Data::new();
        crate::agent::AgentService::init_global_test_instance();
        let uuid = "two-phase";
        perspectives::add_perspective(handle(uuid), None)
            .await
            .unwrap();
        let signer = TestSigner::generate();
        let link = |i: usize| {
            let signed = signer.sign(
                Link {
                    source: format!("ad4m://s/{i}"),
                    predicate: Some("ad4m://p".to_string()),
                    target: format!("ad4m://t/{i}"),
                }
                .normalize(),
            );
            LinkExpression {
                author: signed.author,
                timestamp: signed.timestamp,
                data: signed.data,
                proof: signed.proof,
                status: Some(LinkStatus::Shared),
            }
        };
        let store = get_perspective(uuid).unwrap().sparql_store.clone();
        let all = |store: &crate::perspectives::sparql_store::SparqlStore| {
            let mut sources: Vec<String> = store
                .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
                .unwrap()
                .iter()
                .map(|l| l.data.source.clone())
                .collect();
            sources.sort();
            sources
        };
        let links: Vec<_> = (0..30).map(link).collect();
        for l in &links {
            store.add_link(l).unwrap();
        }

        // Phase one: the base, with the gate open.
        let base = prepare(uuid, false).await.unwrap();
        assert!(
            !gate::is_closed(uuid),
            "the base is taken with writes going on"
        );
        assert!(
            prepare(uuid, false).await.is_err(),
            "one base per perspective"
        );
        let base_archive = data.dir.path().join("base.tar.gz");
        let staged = with_staged(|s| s.get(&base.token).unwrap().path.clone());
        std::fs::copy(staged, &base_archive).unwrap();

        // Writes and a removal after the base.
        for i in 30..45 {
            store.add_link(&link(i)).unwrap();
        }
        assert!(store.remove_link(&links[3]).unwrap());
        let latest = all(&store);
        assert_eq!(latest.len(), 44);
        drop(store);

        // Phase two.
        let exported = export(uuid, Duration::from_secs(5), true).await.unwrap();
        let keep = exported
            .keep
            .clone()
            .expect("a delta names the store's files");
        assert!(!keep.is_empty());
        let delta_archive = data.dir.path().join("delta.tar.gz");
        let staged = with_staged(|s| s.get(&exported.token).unwrap().path.clone());
        std::fs::copy(staged, &delta_archive).unwrap();
        release(uuid).await.unwrap();
        assert!(
            !with_bases(|b| b.contains_key(uuid)),
            "the release drops the base"
        );

        // The target: stage the base, then complete the import with the delta.
        let target_base = base_archive.clone();
        stage_with(uuid, None, move |file, _| async move {
            std::fs::copy(target_base, file)
                .map(|_| ())
                .map_err(|e| e.to_string())
        })
        .await
        .unwrap();
        assert!(get_perspective(uuid).is_none(), "staging does not open it");
        import_with(exported.handle, Some(keep), move |file, _| async move {
            std::fs::copy(delta_archive, file)
                .map(|_| ())
                .map_err(|e| e.to_string())
        })
        .await
        .unwrap();
        let landed = get_perspective(uuid).unwrap();
        assert_eq!(all(&landed.sparql_store), latest);
        assert!(!base_dir(data.dir.path().to_str().unwrap(), uuid).exists());
        drop(landed);
        assert!(perspectives::remove_perspective(uuid).await.is_some());
    }

    /// RocksDB compacts while the base travels (forced here: `optimize` rewrites every table
    /// under a new name). The catch-up, with the gate open, carries the rewritten tables, and
    /// the delta of the export, with the gate closed, holds only what was written after the
    /// catch-up. The target ends with the source's links.
    #[tokio::test]
    async fn a_compaction_while_the_base_travels_is_caught_up_before_the_gate_closes() {
        use crate::agent::signatures::TestSigner;
        use crate::types::{Link, LinkExpression, LinkStatus};
        let _owns = DATA_PATH.lock().await;
        let data = Data::new();
        crate::agent::AgentService::init_global_test_instance();
        let uuid = "caught-up";
        perspectives::add_perspective(handle(uuid), None)
            .await
            .unwrap();
        let signer = TestSigner::generate();
        let link = |i: usize| {
            let signed = signer.sign(
                Link {
                    source: format!("ad4m://s/{i}"),
                    predicate: Some("ad4m://p".to_string()),
                    target: format!("ad4m://t/{i}"),
                }
                .normalize(),
            );
            LinkExpression {
                author: signed.author,
                timestamp: signed.timestamp,
                data: signed.data,
                proof: signed.proof,
                status: Some(LinkStatus::Shared),
            }
        };
        let store = get_perspective(uuid).unwrap().sparql_store.clone();
        let sources = |store: &crate::perspectives::sparql_store::SparqlStore| {
            let mut sources: Vec<String> = store
                .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
                .unwrap()
                .iter()
                .map(|l| l.data.source.clone())
                .collect();
            sources.sort();
            sources
        };
        for i in 0..4000 {
            store.add_link(&link(i)).unwrap();
        }
        let copy = |token: &str, name: &str| {
            let to = data.dir.path().join(name);
            let from = with_staged(|s| s.get(token).unwrap().path.clone());
            std::fs::copy(from, &to).unwrap();
            to
        };

        let base = prepare(uuid, false).await.unwrap();
        assert!(base.keep.is_none(), "the first checkpoint is whole");
        let base_archive = copy(&base.token, "base.tar.gz");

        // A write, then the compaction that rewrote the tables meanwhile.
        store.add_link(&link(4000)).unwrap();
        store.optimize().unwrap();
        let catch_up = prepare(uuid, true).await.unwrap();
        let keep = catch_up
            .keep
            .clone()
            .expect("a catch-up names the store's files");
        assert!(
            catch_up.bytes * 2 > base.bytes,
            "the compaction moved the tables to new names, so the catch-up holds them: {} of {}",
            catch_up.bytes,
            base.bytes
        );
        let catch_up_archive = copy(&catch_up.token, "catch-up.tar.gz");
        assert!(!gate::is_closed(uuid), "a catch-up leaves the gate open");

        // Writes after the catch-up, then the gate-closed delta.
        for i in 4001..4020 {
            store.add_link(&link(i)).unwrap();
        }
        let latest = sources(&store);
        assert_eq!(latest.len(), 4020);
        drop(store);
        let exported = export(uuid, Duration::from_secs(5), true).await.unwrap();
        assert!(
            exported.bytes * 4 < catch_up.bytes,
            "the gate-closed delta is what was written since the catch-up, not the store: {} against {}",
            exported.bytes,
            catch_up.bytes
        );
        let delta_archive = copy(&exported.token, "delta.tar.gz");
        let delta_keep = exported.keep.clone().unwrap();
        release(uuid).await.unwrap();

        // The target: the base, the catch-up over it, the delta over that.
        let from = |archive: PathBuf| {
            move |file: PathBuf, _| async move {
                std::fs::copy(archive, file)
                    .map(|_| ())
                    .map_err(|e| e.to_string())
            }
        };
        stage_with(uuid, None, from(base_archive)).await.unwrap();
        stage_with(uuid, Some(keep), from(catch_up_archive))
            .await
            .unwrap();
        import_with(exported.handle, Some(delta_keep), from(delta_archive))
            .await
            .unwrap();
        let landed = get_perspective(uuid).unwrap();
        assert_eq!(sources(&landed.sparql_store), latest);
        drop(landed);
        assert!(perspectives::remove_perspective(uuid).await.is_some());
    }

    /// An import that has landed is removed by the abandon, which can be repeated.
    #[tokio::test]
    async fn an_abandon_removes_a_landed_import_and_can_be_repeated() {
        let _owns = DATA_PATH.lock().await;
        let data = Data::new();
        let uuid = "landed-import";
        let archive = data.dir.path().join("landed.tar.gz");
        let moved = archive_of_a_released_perspective(uuid, &archive).await;
        import_file(moved, &archive).await.unwrap();
        assert!(get_perspective(uuid).is_some());

        abandon(uuid).await.unwrap();
        assert!(get_perspective(uuid).is_none());
        assert!(!stored(uuid));
        abandon(uuid).await.unwrap();
        assert!(abandon("../x").await.is_err());
    }

    /// The release can be sent again: an executor that restarted after the first one (or the
    /// first one's reply was lost) has nothing left, and that is not an error.
    #[tokio::test]
    async fn a_release_can_be_repeated() {
        let _owns = DATA_PATH.lock().await;
        let _data = Data::new();
        let uuid = "released-twice";
        crate::agent::AgentService::init_global_test_instance();
        perspectives::add_perspective(handle(uuid), None)
            .await
            .unwrap();
        export(uuid, Duration::from_secs(5), false).await.unwrap();
        release(uuid).await.unwrap();
        release(uuid).await.unwrap();
        assert!(get_perspective(uuid).is_none());
        assert!(!gate::is_closed(uuid));
    }
}
