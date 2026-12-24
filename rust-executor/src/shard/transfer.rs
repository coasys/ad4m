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
//! A staging file lives from the export to the release of its perspective, or to the abandon of
//! the move ([`discard`]). Whatever a crash leaves is removed when the executor starts
//! ([`sweep_staging`]).

use super::gate;
use super::rpc::ShardRpc;
use crate::perspectives::{self, get_perspective};
use crate::types::PerspectiveHandle;
use base64::Engine;
use serde_json::json;
use sha2::{Digest, Sha256};
use std::collections::HashMap;
use std::io::{Read, Seek, SeekFrom, Write};
use std::path::{Path, PathBuf};
use std::sync::Mutex;
use std::time::{Duration, Instant};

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

/// Closes the gate of `uuid`, then checkpoints its store into a staging file. On any failure the
/// gate opens again and nothing stays staged.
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
    let token = uuid::Uuid::new_v4().to_string();
    let dir = staging_dir(&data_path);
    let checkpoint = dir.join(format!("{token}.checkpoint"));
    let archive = dir.join(format!("{token}.tar.gz"));
    let id = uuid.to_string();
    let (checkpoint_dir, archive_file) = (checkpoint.clone(), archive.clone());
    let made = tokio::task::spawn_blocking(move || {
        let result = (|| {
            std::fs::create_dir_all(&checkpoint_dir)?;
            let stores =
                crate::perspective_snapshot::checkpoint_stores(&[(id, store)], &checkpoint_dir)?;
            crate::perspective_snapshot::create_snapshot_file(&stores, &archive_file)
        })();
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
        Ok((bytes, sha256)) => {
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
async fn pull(source: &Source, to: &Path) -> Result<(), String> {
    let mut socket = ShardRpc::open(&source.url).await?;
    let result = async {
        let mut file = std::io::BufWriter::new(
            std::fs::File::create(to).map_err(|e| format!("create {to:?}: {e}"))?,
        );
        let mut hasher = Sha256::new();
        let mut offset = 0u64;
        while offset < source.bytes {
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
) -> Result<PerspectiveHandle, String> {
    let data_path = perspectives::get_app_data_path()
        .ok_or_else(|| "this executor keeps its perspectives in memory".to_string())?;
    check_importable(&handle)?;
    let dir = staging_dir(&data_path);
    std::fs::create_dir_all(&dir).map_err(|e| format!("create {dir:?}: {e}"))?;
    let file = dir.join(format!("in-{}.tar.gz", uuid::Uuid::new_v4()));
    // Also when the call is dropped (its socket closed) halfway.
    let _staged = RemoveOnDrop(file.clone());
    pull(&source, &file).await?;
    import_file(handle, &file).await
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
    if !gate::is_closed(uuid) {
        return Err(format!(
            "the gate of {uuid} is open: release only follows an export"
        ));
    }
    discard(uuid);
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

        let exported = export(uuid, Duration::from_secs(5)).await.unwrap();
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
}
