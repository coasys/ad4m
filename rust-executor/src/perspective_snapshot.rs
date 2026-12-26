//! Directory-level snapshots of the OxiGraph/RocksDB perspective store.
//!
//! Periodically archives `{data}/perspectives/` as a tar.gz and uploads it
//! to the platform backend via HMAC-presigned URLs. On startup in shared
//! mode, downloads and extracts the latest snapshot so OxiGraph opens with
//! the restored data.
//!
//! The presign endpoint lives at `{platform_base}/internal/snapshots/presign`.
//! Platform base URL derives from `wallet_backend_url` config.

use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;
use flate2::read::GzDecoder;
use flate2::write::GzEncoder;
use flate2::Compression;
use std::path::{Path, PathBuf};
use tar::{Archive, Builder};

use crate::config::Ad4mConfig;
use crate::perspectives::sparql_store::SparqlStore;

// ── Path helpers ───────────────────────────────────────────────────────────────

/// Resolve the `perspectives/` directory under the executor data path.
pub fn perspectives_dir(config: &Ad4mConfig) -> Result<PathBuf, AnyError> {
    let data_path = config
        .app_data_path
        .as_ref()
        .ok_or_else(|| anyhow!("app_data_path not configured"))?;
    Ok(PathBuf::from(data_path).join("perspectives"))
}

/// The platform base URL a backend URL derives it from: the URL up to its first `/internal/`,
/// with no trailing `/`.
///
/// `wallet_backend_url` looks like `http://host:port/internal/wallet`; the base is
/// `http://host:port`. A URL with no `/internal/` is its own base.
pub fn base_of_backend_url(url: &str) -> String {
    let base = match url.find("/internal/") {
        Some(idx) => &url[..idx],
        None => url,
    };
    base.trim_end_matches('/').to_string()
}

/// Derive the platform Worker base URL from `wallet_backend_url`.
fn platform_base_url(config: &Ad4mConfig) -> Result<String, AnyError> {
    let url = config
        .wallet_backend_url
        .as_ref()
        .or(config.db_backend_url.as_ref())
        .ok_or_else(|| anyhow!("wallet_backend_url or db_backend_url required for snapshots"))?;
    Ok(base_of_backend_url(url))
}

fn internal_token(config: &Ad4mConfig) -> Result<String, AnyError> {
    // The Worker's bearer token, sent with the snapshot requests.
    config
        .internal_api_token
        .as_ref()
        .map(|token| token.expose().to_string())
        .ok_or_else(|| anyhow!("INTERNAL_API_TOKEN required for snapshots"))
}

/// Which snapshot of a DID the backend keeps. The executor's own backup is `Perspectives`
/// (the `perspectives/` directory). The tenant unit's whole-folder snapshot is `Folder`: a
/// second key, so the two never replace each other.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SnapshotKind {
    Perspectives,
    Folder,
}

// ── Tar/Gz operations ──────────────────────────────────────────────────────────

/// Create a tar.gz archive of the `perspectives/` directory.
///
/// Returns the compressed bytes. Each perspective UUID subdirectory
/// (containing `sparql_store/` RocksDB files) gets included recursively.
pub fn create_snapshot(perspectives_path: &Path) -> Result<Vec<u8>, AnyError> {
    if !perspectives_path.exists() {
        return Err(anyhow!(
            "Perspectives directory does not exist: {:?}",
            perspectives_path
        ));
    }

    let mut compressed = Vec::new();
    {
        let encoder = GzEncoder::new(&mut compressed, Compression::fast());
        let mut archive = Builder::new(encoder);

        // Append the entire perspectives directory, preserving the tree structure.
        // Use "perspectives" as the archive prefix so restore extracts cleanly.
        archive
            .append_dir_all("perspectives", perspectives_path)
            .map_err(|e| anyhow!("Failed to build snapshot archive: {}", e))?;

        let encoder = archive
            .into_inner()
            .map_err(|e| anyhow!("Failed to finalise archive: {}", e))?;
        encoder
            .finish()
            .map_err(|e| anyhow!("Failed to finish gzip: {}", e))?;
    }

    log::info!(
        "Created snapshot: {} bytes from {:?}",
        compressed.len(),
        perspectives_path,
    );
    Ok(compressed)
}

/// Extract a tar.gz snapshot into the data directory.
///
/// The archive contains a `perspectives/` top-level directory.
/// Extracts into `data_path` so `{data_path}/perspectives/{uuid}/sparql_store/`
/// gets restored.
pub fn restore_snapshot(data_path: &Path, snapshot: &[u8]) -> Result<(), AnyError> {
    let decoder = GzDecoder::new(snapshot);
    let mut archive = Archive::new(decoder);

    archive
        .unpack(data_path)
        .map_err(|e| anyhow!("Failed to extract snapshot: {}", e))?;

    log::info!("Restored snapshot to {:?}", data_path);
    Ok(())
}

/// A writer that counts and hashes what passes through it.
struct HashingWriter<W: std::io::Write> {
    inner: W,
    hasher: sha2::Sha256,
    bytes: u64,
}

impl<W: std::io::Write> std::io::Write for HashingWriter<W> {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        use sha2::Digest;
        let written = self.inner.write(buf)?;
        self.hasher.update(&buf[..written]);
        self.bytes += written as u64;
        Ok(written)
    }

    fn flush(&mut self) -> std::io::Result<()> {
        self.inner.flush()
    }
}

/// [`create_snapshot`], streamed into the file `out` instead of memory. Returns the size of the
/// file and its SHA-256 (hex).
pub fn create_snapshot_file(
    perspectives_path: &Path,
    out: &Path,
) -> Result<(u64, String), AnyError> {
    use sha2::Digest;
    if !perspectives_path.exists() {
        return Err(anyhow!(
            "Perspectives directory does not exist: {:?}",
            perspectives_path
        ));
    }
    let file = std::io::BufWriter::new(
        std::fs::File::create(out).map_err(|e| anyhow!("Failed to create {:?}: {}", out, e))?,
    );
    let writer = HashingWriter {
        inner: file,
        hasher: sha2::Sha256::new(),
        bytes: 0,
    };
    let mut archive = Builder::new(GzEncoder::new(writer, Compression::fast()));
    archive
        .append_dir_all("perspectives", perspectives_path)
        .map_err(|e| anyhow!("Failed to build snapshot archive: {}", e))?;
    let encoder = archive
        .into_inner()
        .map_err(|e| anyhow!("Failed to finalise archive: {}", e))?;
    let mut writer = encoder
        .finish()
        .map_err(|e| anyhow!("Failed to finish gzip: {}", e))?;
    std::io::Write::flush(&mut writer)?;
    Ok((writer.bytes, hex::encode(writer.hasher.finalize())))
}

/// [`restore_snapshot`], streamed from the file `archive` instead of memory.
pub fn restore_snapshot_file(data_path: &Path, archive: &Path) -> Result<(), AnyError> {
    let file = std::io::BufReader::new(
        std::fs::File::open(archive).map_err(|e| anyhow!("Failed to open {:?}: {}", archive, e))?,
    );
    Archive::new(GzDecoder::new(file))
        .unpack(data_path)
        .map_err(|e| anyhow!("Failed to extract snapshot: {}", e))
}

// ── HTTP operations ────────────────────────────────────────────────────────────

/// Presigned-URL response from the platform Worker.
#[derive(serde::Deserialize, Debug)]
struct PresignResponse {
    url: String,
    #[allow(dead_code)]
    token: String,
    #[allow(dead_code)]
    key: String,
}

/// Request a presigned URL from the platform Worker.
fn presign(config: &Ad4mConfig, operation: &str, did: &str) -> Result<PresignResponse, AnyError> {
    presign_at(
        &platform_base_url(config)?,
        &internal_token(config)?,
        operation,
        did,
        SnapshotKind::Perspectives,
    )
}

/// Request a presigned URL from the Worker at `base`. The request of a `Perspectives`
/// snapshot has no `kind` field, as before the folder snapshot existed.
fn presign_at(
    base: &str,
    token: &str,
    operation: &str,
    did: &str,
    kind: SnapshotKind,
) -> Result<PresignResponse, AnyError> {
    let url = format!("{}/internal/snapshots/presign", base);

    let client = reqwest::blocking::Client::builder()
        .timeout(std::time::Duration::from_secs(30))
        .build()
        .map_err(|e| anyhow!("HTTP client build: {}", e))?;

    let mut body = serde_json::json!({
        "operation": operation,
        "did": did,
    });
    if kind == SnapshotKind::Folder {
        body["kind"] = serde_json::json!("folder");
    }

    let resp = client
        .post(&url)
        .header("Authorization", format!("Bearer {}", token))
        .json(&body)
        .send()
        .map_err(|e| anyhow!("Presign request failed: {}", e))?;

    if !resp.status().is_success() {
        return Err(anyhow!("Presign returned {}", resp.status()));
    }

    resp.json::<PresignResponse>()
        .map_err(|e| anyhow!("Presign response parse: {}", e))
}

/// Upload `data` as the `kind` snapshot of `did` to the Worker at `base`.
pub fn upload_snapshot(
    base: &str,
    token: &str,
    kind: SnapshotKind,
    did: &str,
    data: Vec<u8>,
) -> Result<(), AnyError> {
    let presigned = presign_at(base, token, "put", did, kind)?;
    upload(&presigned.url, data)
}

/// Download the `kind` snapshot of `did` from the Worker at `base`; `None` when there is none.
pub fn download_snapshot(
    base: &str,
    token: &str,
    kind: SnapshotKind,
    did: &str,
) -> Result<Option<Vec<u8>>, AnyError> {
    let presigned = presign_at(base, token, "get", did, kind)?;
    let data = download(&presigned.url)?;
    Ok(if data.is_empty() { None } else { Some(data) })
}

/// Upload a snapshot via a presigned PUT URL.
fn upload(url: &str, data: Vec<u8>) -> Result<(), AnyError> {
    let client = reqwest::blocking::Client::builder()
        .timeout(std::time::Duration::from_secs(120))
        .build()
        .map_err(|e| anyhow!("HTTP client build: {}", e))?;

    let resp = client
        .put(url)
        .header("Content-Type", "application/gzip")
        .body(data)
        .send()
        .map_err(|e| anyhow!("Snapshot upload failed: {}", e))?;

    if !resp.status().is_success() {
        return Err(anyhow!("Snapshot upload returned {}", resp.status()));
    }

    Ok(())
}

/// Download a snapshot via a presigned GET URL.
fn download(url: &str) -> Result<Vec<u8>, AnyError> {
    let client = reqwest::blocking::Client::builder()
        .timeout(std::time::Duration::from_secs(120))
        .build()
        .map_err(|e| anyhow!("HTTP client build: {}", e))?;

    let resp = client
        .get(url)
        .send()
        .map_err(|e| anyhow!("Snapshot download failed: {}", e))?;

    if resp.status().as_u16() == 404 {
        log::info!("No remote snapshot found (first run)");
        return Ok(Vec::new());
    }

    if !resp.status().is_success() {
        return Err(anyhow!("Snapshot download returned {}", resp.status()));
    }

    let bytes = resp
        .bytes()
        .map_err(|e| anyhow!("Snapshot download body: {}", e))?;
    Ok(bytes.to_vec())
}

// ── Public API ─────────────────────────────────────────────────────────────────

/// Checkpoint each store into `staging/perspectives/{uuid}/sparql_store`, the
/// layout `create_snapshot` archives and `restore_snapshot` restores. Returns
/// the `staging/perspectives` directory.
pub fn checkpoint_stores(
    stores: &[(String, std::sync::Arc<SparqlStore>)],
    staging: &Path,
) -> Result<PathBuf, AnyError> {
    let persp_dir = staging.join("perspectives");
    std::fs::create_dir_all(&persp_dir)
        .map_err(|e| anyhow!("Failed to create {:?}: {}", persp_dir, e))?;
    for (uuid, store) in stores {
        let uuid_dir = persp_dir.join(uuid);
        std::fs::create_dir_all(&uuid_dir)
            .map_err(|e| anyhow!("Failed to create {:?}: {}", uuid_dir, e))?;
        store.backup(&uuid_dir.join("sparql_store"))?;
    }
    Ok(persp_dir)
}

/// The stored perspectives that have no open store in `stores`.
fn missing_stores(
    stored: &[crate::types::PerspectiveHandle],
    stores: &[(String, std::sync::Arc<SparqlStore>)],
) -> Vec<String> {
    stored
        .iter()
        .filter(|h| !stores.iter().any(|(uuid, _)| *uuid == h.uuid))
        .map(|h| h.uuid.clone())
        .collect()
}

/// Every open perspective store. Start-up opens each stored perspective in its own task, and an
/// archive taken before all are open would replace the last full snapshot with a partial one,
/// so this refuses until every stored perspective has its store.
fn open_stores() -> Result<Vec<(String, std::sync::Arc<SparqlStore>)>, AnyError> {
    let stores: Vec<_> = crate::perspectives::all_perspectives()
        .into_iter()
        .map(|p| (p.uuid.clone(), p.sparql_store.clone()))
        .collect();
    let stored = crate::db_backend::db_backend()
        .get_all_perspectives()
        .map_err(|e| anyhow!("Failed to list perspectives: {}", e))?;
    let loading = missing_stores(&stored, &stores);
    if !loading.is_empty() {
        return Err(anyhow!(
            "Skipping snapshot: {} perspective(s) still loading: {}",
            loading.len(),
            loading.join(", ")
        ));
    }
    Ok(stores)
}

/// Backup all perspective data to the platform backend.
///
/// 1. Checkpoint every open SPARQL store into a staging directory next to
///    `perspectives/` (same filesystem, so the checkpoints hard-link).
/// 2. Create tar.gz of the checkpoints, then remove the staging directory.
/// 3. Presign a PUT URL from the platform backend.
/// 4. Upload the archive.
pub fn backup_perspectives(config: &Ad4mConfig) -> Result<(), AnyError> {
    let did = crate::agent::did();
    let persp_dir = perspectives_dir(config)?;

    if !persp_dir.exists() {
        log::info!("No perspectives directory — skipping backup");
        return Ok(());
    }

    let stores = open_stores()?;
    // A unique name, so a shutdown backup and a periodic one cannot collide.
    let staging = persp_dir
        .parent()
        .unwrap_or(&persp_dir)
        .join(format!(".snapshot-{}", uuid::Uuid::new_v4()));
    let data = checkpoint_stores(&stores, &staging).and_then(|dir| create_snapshot(&dir));
    if let Err(e) = std::fs::remove_dir_all(&staging) {
        log::warn!("Failed to remove snapshot staging {:?}: {}", staging, e);
    }
    let data = data?;
    log::info!("Snapshot created: {} bytes", data.len());

    let presign_resp = presign(config, "put", &did)?;
    upload(&presign_resp.url, data)?;

    log::info!("Snapshot uploaded for DID {}", did);
    Ok(())
}

/// Whether `perspectives_path` holds at least one entry.
fn has_stores(perspectives_path: &Path) -> bool {
    std::fs::read_dir(perspectives_path)
        .map(|mut entries| entries.next().is_some())
        .unwrap_or(false)
}

/// Restore perspective data from the platform backend, if available.
///
/// Called before perspective initialisation in shared mode.
/// Downloads the tar.gz and extracts to the data directory.
/// Returns Ok(true) if data was restored, Ok(false) if no snapshot existed.
pub fn restore_perspectives(config: &Ad4mConfig) -> Result<bool, AnyError> {
    let data_path = config
        .app_data_path
        .as_ref()
        .ok_or_else(|| anyhow!("app_data_path not configured"))?;
    // A folder that already holds perspective stores is the newer state (a restored tenant
    // folder, or a restart on the same disk): unpacking an older archive over RocksDB files
    // would mix two states.
    if has_stores(&Path::new(data_path).join("perspectives")) {
        log::info!("perspectives/ is not empty — keeping it, not restoring a snapshot");
        return Ok(false);
    }
    // The boot-time restore runs before the AgentService exists, so a first start has no DID
    // yet: there is nothing to look up, and `agent::did()` would panic the start.
    let did = match crate::agent::did_for_context(&crate::agent::AgentContext::main_agent()) {
        Ok(did) => did,
        Err(e) => {
            log::info!("No agent yet ({e}) — no remote snapshot to restore");
            return Ok(false);
        }
    };

    let presign_resp = presign(config, "get", &did)?;
    let data = download(&presign_resp.url)?;

    if data.is_empty() {
        log::info!("No remote snapshot for DID {} — starting fresh", did);
        return Ok(false);
    }

    log::info!(
        "Downloaded {} byte snapshot for DID {} — restoring",
        data.len(),
        did
    );
    restore_snapshot(Path::new(data_path), &data)?;
    Ok(true)
}

/// Spawn a background task that periodically backs up perspectives to the platform backend.
///
/// Runs every `snapshot_interval_secs` (default 300 = 5 minutes).
/// Logs errors but does not propagate — backup failure must not crash the executor.
pub fn spawn_periodic_backup(config: Ad4mConfig) {
    let interval_secs = config.snapshot_interval_secs.unwrap_or(300);
    if interval_secs == 0 {
        log::info!("Periodic perspective snapshots disabled (interval = 0)");
        return;
    }

    log::info!(
        "Starting periodic perspective snapshot every {}s",
        interval_secs
    );

    tokio::task::spawn(async move {
        let mut interval = tokio::time::interval(std::time::Duration::from_secs(interval_secs));
        // Skip the first tick (fires immediately on creation)
        interval.tick().await;

        loop {
            interval.tick().await;
            let config_clone = config.clone();
            let result = tokio::task::spawn_blocking(move || {
                // A tenant unit's child leaves the upload to its node: the node knows whether
                // it still owns the tenant, the child does not.
                match crate::hosting::tenant_unit::live_snapshot_path() {
                    Some(out) => live_folder_snapshot(&config_clone, &out),
                    None => backup_perspectives(&config_clone),
                }
            })
            .await;

            match result {
                Ok(Ok(())) => log::debug!("Periodic snapshot completed"),
                Ok(Err(e)) => log::warn!("Periodic snapshot failed: {}", e),
                Err(e) => log::warn!("Periodic snapshot task panic: {}", e),
            }
        }
    });
}

// -- Whole-folder snapshot ------------------------------------------------------------
//
// The tenant unit moves a tenant as one folder (`hosting::tenant_unit`). The folder is
// archived cold: after the executor exited and released `executor.lock`, so no store or
// database changes under the copy. A live folder needs a RocksDB checkpoint and a SQLite
// backup per file, which `backup_perspectives` does for `perspectives/` only.

/// Files a restored tenant cannot start without. Checked by [`missing_for_restore`].
pub const REQUIRED_FOR_RESTORE: &[&str] = &[
    // Perspective handles, users, grants, settings, key-log cache.
    "ad4m_db.sqlite",
    // The main DID and its document; in hosted mode the key itself stays with the backend.
    "ad4m/agent.json",
    // Stamps the folder's universe; `run` refuses a folder of another universe.
    "mainnet_seed.seed",
];

/// A file the folder snapshot leaves out, and why.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Excluded {
    pub path: String,
    pub reason: &'static str,
}

/// What a folder snapshot holds and leaves out. Paths are relative, with `/` separators.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FolderFiles {
    pub included: Vec<String>,
    pub excluded: Vec<Excluded>,
}

/// Why the snapshot leaves out the file `rel` (relative path, `/` separators); `None` keeps it.
fn classify(rel: &str) -> Option<&'static str> {
    let name = rel.rsplit('/').next().unwrap_or(rel);
    if matches!(rel, "executor.lock" | "executor-port" | "mainnet_seed.lock") {
        return Some("process state of the running executor");
    }
    if rel.split('/').any(|part| part.starts_with(".snapshot-")) {
        return Some("snapshot staging");
    }
    if name.ends_with(".log") || name.contains(".log.") || rel.starts_with("logs/") {
        return Some("log");
    }
    if rel.starts_with("ad4m/h/") {
        return Some(
            "Holochain conductor data: not snapshotted, run the tenant with Holochain off",
        );
    }
    if let Some(under_languages) = rel.strip_prefix("ad4m/languages/") {
        // `ad4m/languages/<address>/settings.json` is the language's settings: the tenant's
        // own state. Everything else under it is a bundle the executor fetches again.
        let is_settings = under_languages.split('/').count() == 2 && name == "settings.json";
        return if is_settings {
            None
        } else {
            Some("language bundle: fetched again")
        };
    }
    if rel.starts_with("services/") {
        return Some("language bundle: fetched again");
    }
    None
}

fn collect_files(root: &Path, dir: &Path, out: &mut FolderFiles) -> Result<(), AnyError> {
    let mut entries: Vec<_> = std::fs::read_dir(dir)
        .map_err(|e| anyhow!("Failed to read {:?}: {}", dir, e))?
        .collect::<Result<_, _>>()
        .map_err(|e| anyhow!("Failed to read {:?}: {}", dir, e))?;
    entries.sort_by_key(|entry| entry.file_name());
    for entry in entries {
        let path = entry.path();
        let rel = path
            .strip_prefix(root)
            .map_err(|e| anyhow!("{:?} is outside {:?}: {}", path, root, e))?
            .to_string_lossy()
            .replace('\\', "/");
        let kind = entry
            .file_type()
            .map_err(|e| anyhow!("Failed to stat {:?}: {}", path, e))?;
        if kind.is_symlink() {
            out.excluded.push(Excluded {
                path: rel,
                reason: "symlink",
            });
        } else if kind.is_dir() {
            collect_files(root, &path, out)?;
        } else if let Some(reason) = classify(&rel) {
            out.excluded.push(Excluded { path: rel, reason });
        } else {
            out.included.push(rel);
        }
    }
    Ok(())
}

/// The files of the folder snapshot of `data_path`, and the files it leaves out.
pub fn folder_snapshot_files(data_path: &Path) -> Result<FolderFiles, AnyError> {
    let mut files = FolderFiles::default();
    collect_files(data_path, data_path, &mut files)?;
    Ok(files)
}

/// Archive the folder of a stopped executor as tar.gz: the files of [`folder_snapshot_files`].
pub fn create_folder_snapshot(data_path: &Path) -> Result<(Vec<u8>, FolderFiles), AnyError> {
    let files = folder_snapshot_files(data_path)?;
    let mut compressed = Vec::new();
    {
        let encoder = GzEncoder::new(&mut compressed, Compression::fast());
        let mut archive = Builder::new(encoder);
        archive.follow_symlinks(false);
        for rel in &files.included {
            archive
                .append_path_with_name(data_path.join(rel), rel)
                .map_err(|e| anyhow!("Failed to archive {}: {}", rel, e))?;
        }
        let encoder = archive
            .into_inner()
            .map_err(|e| anyhow!("Failed to finalise archive: {}", e))?;
        encoder
            .finish()
            .map_err(|e| anyhow!("Failed to finish gzip: {}", e))?;
    }
    log::info!(
        "Created folder snapshot: {} files, {} bytes from {:?}",
        files.included.len(),
        compressed.len(),
        data_path
    );
    Ok((compressed, files))
}

/// The files a tenant started from `data_path` needs and does not have: each of
/// [`REQUIRED_FOR_RESTORE`], and the store directory of each perspective the database lists.
pub fn missing_for_restore(data_path: &Path) -> Vec<String> {
    let mut missing: Vec<String> = REQUIRED_FOR_RESTORE
        .iter()
        .filter(|rel| !data_path.join(rel).is_file())
        .map(|rel| rel.to_string())
        .collect();
    let db_path = data_path.join("ad4m_db.sqlite");
    if db_path.is_file() {
        match stored_perspective_uuids(&db_path) {
            Ok(uuids) => {
                for uuid in uuids {
                    if !has_stores(&data_path.join("perspectives").join(&uuid)) {
                        missing.push(format!("perspectives/{uuid}/"));
                    }
                }
            }
            Err(e) => missing.push(format!("ad4m_db.sqlite (unreadable: {e})")),
        }
    }
    missing
}

/// The perspective handles in a database file, read without writing to it.
pub fn stored_perspective_uuids(db_path: &Path) -> Result<Vec<String>, AnyError> {
    let conn =
        rusqlite::Connection::open_with_flags(db_path, rusqlite::OpenFlags::SQLITE_OPEN_READ_ONLY)?;
    let mut stmt = conn.prepare("SELECT uuid FROM perspective_handle ORDER BY uuid")?;
    let uuids = stmt
        .query_map([], |row| row.get::<_, String>(0))?
        .collect::<Result<Vec<_>, _>>()?;
    Ok(uuids)
}

/// Unpack a folder snapshot into `data_path`, which must not exist or be empty. Returns the
/// files the unpacked tenant needs and lacks ([`missing_for_restore`]).
pub fn restore_folder_snapshot(data_path: &Path, snapshot: &[u8]) -> Result<Vec<String>, AnyError> {
    if has_stores(data_path) {
        return Err(anyhow!(
            "{:?} is not empty: a snapshot restores into an empty folder",
            data_path
        ));
    }
    std::fs::create_dir_all(data_path)
        .map_err(|e| anyhow!("Failed to create {:?}: {}", data_path, e))?;
    restore_snapshot(data_path, snapshot)?;
    Ok(missing_for_restore(data_path))
}

/// What a live folder snapshot holds, beside the archive: the node that uploads it reads this
/// to fill the snapshot's reference.
#[derive(Debug, Clone, Default, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct LiveSnapshotFiles {
    pub files: usize,
    pub excluded: Vec<(String, String)>,
}

/// The file beside a live snapshot `archive` that holds its [`LiveSnapshotFiles`].
pub fn live_files_path(archive: &Path) -> PathBuf {
    let mut name = archive.as_os_str().to_owned();
    name.push(".files.json");
    PathBuf::from(name)
}

/// Every file under `dir` as a path relative to `root` with `/` separators, whatever it is.
fn list_all_files(root: &Path, dir: &Path, out: &mut Vec<String>) -> Result<(), AnyError> {
    for entry in std::fs::read_dir(dir).map_err(|e| anyhow!("Failed to read {:?}: {}", dir, e))? {
        let path = entry?.path();
        if path.is_dir() {
            list_all_files(root, &path, out)?;
        } else {
            out.push(
                path.strip_prefix(root)?
                    .to_string_lossy()
                    .replace('\\', "/"),
            );
        }
    }
    Ok(())
}

/// Archives the folder of a *running* executor as the same tar.gz a cold folder snapshot is, and
/// writes it to `out` (a temporary file, then a rename: a reader sees a whole archive or the old
/// one). The stores a running executor changes are not copied from the folder: each perspective
/// store is checkpointed (RocksDB hard-links its files, so the cost is the new data) and the
/// SQLite database is copied with `VACUUM INTO`, a transaction of its own. The other files are
/// small and change rarely (key files, language settings); they are read as they are. Writes
/// the executor makes while this runs may or may not be in the snapshot, each store and the
/// database on their own: the snapshot is as consistent as a restart after a crash is.
pub fn write_live_folder_snapshot(
    data_path: &Path,
    stores: &[(String, std::sync::Arc<SparqlStore>)],
    out: &Path,
) -> Result<LiveSnapshotFiles, AnyError> {
    let staging = data_path.join(format!(".snapshot-{}", uuid::Uuid::new_v4()));
    let result = (|| -> Result<LiveSnapshotFiles, AnyError> {
        checkpoint_stores(stores, &staging)?;
        let db = data_path.join("ad4m_db.sqlite");
        let copy = staging.join("ad4m_db.sqlite");
        let conn = rusqlite::Connection::open_with_flags(
            &db,
            rusqlite::OpenFlags::SQLITE_OPEN_READ_WRITE,
        )?;
        conn.busy_timeout(std::time::Duration::from_secs(30))?;
        conn.execute("VACUUM INTO ?1", [copy.to_string_lossy().as_ref()])?;
        drop(conn);

        let live = folder_snapshot_files(data_path)?;
        // Every file of the staging folder goes in, the write-ahead logs of the checkpoints
        // too: a checkpoint of a store that is being written holds writes that only its log has.
        let mut staged = Vec::new();
        list_all_files(&staging, &staging, &mut staged)?;
        let changing = |rel: &str| {
            rel.starts_with("perspectives/")
                || rel == "ad4m_db.sqlite"
                || rel == "ad4m_db.sqlite-wal"
                || rel == "ad4m_db.sqlite-shm"
        };
        let mut tmp_name = out.as_os_str().to_owned();
        tmp_name.push(".tmp");
        let tmp = PathBuf::from(tmp_name);
        let file = std::fs::File::create(&tmp)
            .map_err(|e| anyhow!("Failed to create {:?}: {}", tmp, e))?;
        let encoder = GzEncoder::new(std::io::BufWriter::new(file), Compression::fast());
        let mut archive = Builder::new(encoder);
        archive.follow_symlinks(false);
        let mut files = 0usize;
        for rel in live.included.iter().filter(|rel| !changing(rel)) {
            archive
                .append_path_with_name(data_path.join(rel), rel)
                .map_err(|e| anyhow!("Failed to archive {}: {}", rel, e))?;
            files += 1;
        }
        for rel in &staged {
            archive
                .append_path_with_name(staging.join(rel), rel)
                .map_err(|e| anyhow!("Failed to archive {}: {}", rel, e))?;
            files += 1;
        }
        archive
            .into_inner()
            .and_then(|encoder| encoder.finish())
            .and_then(|mut writer| std::io::Write::flush(&mut writer))
            .map_err(|e| anyhow!("Failed to finish {:?}: {}", tmp, e))?;
        let listed = LiveSnapshotFiles {
            files,
            excluded: live
                .excluded
                .iter()
                .map(|e| (e.path.clone(), e.reason.to_string()))
                .collect(),
        };
        std::fs::write(live_files_path(out), serde_json::to_vec(&listed)?)?;
        std::fs::rename(&tmp, out)
            .map_err(|e| anyhow!("Failed to move {:?} to {:?}: {}", tmp, out, e))?;
        Ok(listed)
    })();
    if let Err(e) = std::fs::remove_dir_all(&staging) {
        if e.kind() != std::io::ErrorKind::NotFound {
            log::warn!("Failed to remove snapshot staging {:?}: {}", staging, e);
        }
    }
    result
}

/// [`write_live_folder_snapshot`] of this executor's folder and stores.
fn live_folder_snapshot(config: &Ad4mConfig, out: &Path) -> Result<(), AnyError> {
    let data_path = PathBuf::from(
        config
            .app_data_path
            .as_ref()
            .ok_or_else(|| anyhow!("app_data_path not configured"))?,
    );
    let stores = open_stores()?;
    let started = std::time::Instant::now();
    let listed = write_live_folder_snapshot(&data_path, &stores, out)?;
    log::info!(
        "Live folder snapshot: {} files in {:?}",
        listed.files,
        started.elapsed()
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use tempfile::TempDir;

    #[test]
    fn test_create_and_restore_snapshot() {
        // Set up a fake perspectives directory
        let src_dir = TempDir::new().unwrap();
        let persp_dir = src_dir.path().join("perspectives");
        let uuid_dir = persp_dir.join("test-uuid-1234").join("sparql_store");
        fs::create_dir_all(&uuid_dir).unwrap();
        fs::write(uuid_dir.join("data.db"), b"fake-rocksdb-data").unwrap();
        fs::write(uuid_dir.join("wal.log"), b"write-ahead-log").unwrap();

        // Create snapshot
        let data = create_snapshot(&persp_dir).unwrap();
        assert!(!data.is_empty());

        // Restore to a different directory
        let dst_dir = TempDir::new().unwrap();
        restore_snapshot(dst_dir.path(), &data).unwrap();

        // Verify files exist
        let restored = dst_dir
            .path()
            .join("perspectives/test-uuid-1234/sparql_store/data.db");
        assert!(restored.exists());
        assert_eq!(fs::read(&restored).unwrap(), b"fake-rocksdb-data");

        let restored_wal = dst_dir
            .path()
            .join("perspectives/test-uuid-1234/sparql_store/wal.log");
        assert!(restored_wal.exists());
        assert_eq!(fs::read(&restored_wal).unwrap(), b"write-ahead-log");
    }

    /// Checkpointed stores round-trip through the archive: each restored store
    /// opens with its links.
    #[test]
    fn checkpointed_stores_restore_with_their_links() {
        use crate::agent::signatures::TestSigner;
        use crate::types::{Link, LinkExpression, LinkStatus};
        use std::sync::Arc;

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

        let live = TempDir::new().unwrap();
        let mut stores = Vec::new();
        for (uuid, count) in [("uuid-a", 3), ("uuid-b", 5)] {
            let dir = live.path().join("perspectives").join(uuid);
            let store = Arc::new(SparqlStore::new(Some(dir.to_str().unwrap())).unwrap());
            for i in 0..count {
                store.add_link(&link(i)).unwrap();
            }
            stores.push((uuid.to_string(), store));
        }

        let staging = live.path().join(".snapshot-test");
        let persp_dir = checkpoint_stores(&stores, &staging).unwrap();
        let data = create_snapshot(&persp_dir).unwrap();

        let restored = TempDir::new().unwrap();
        restore_snapshot(restored.path(), &data).unwrap();
        for (uuid, count) in [("uuid-a", 3), ("uuid-b", 5)] {
            let dir = restored.path().join("perspectives").join(uuid);
            let store = SparqlStore::new(Some(dir.to_str().unwrap())).unwrap();
            assert_eq!(
                store
                    .get_all_links(&crate::perspectives::sparql_store::EvalStop::none(),)
                    .unwrap()
                    .len(),
                count,
                "{uuid}"
            );
        }
    }

    /// A live folder snapshot of a folder whose stores are being written holds every link the
    /// stores had, the database copy, the files beside them, and every file of each checkpoint
    /// (the write-ahead logs too).
    #[test]
    fn a_live_folder_snapshot_restores_with_its_links_and_its_database() {
        use crate::agent::signatures::TestSigner;
        use crate::types::{Link, LinkExpression, LinkStatus};
        use std::sync::Arc;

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

        let live = TempDir::new().unwrap();
        let conn = rusqlite::Connection::open(live.path().join("ad4m_db.sqlite")).unwrap();
        conn.execute_batch("CREATE TABLE t (n INTEGER); INSERT INTO t VALUES (7);")
            .unwrap();
        fs::write(live.path().join("last-seen-version"), b"0.1").unwrap();
        fs::write(live.path().join("executor.lock"), b"").unwrap();
        let dir = live.path().join("perspectives").join("uuid-a");
        let store = Arc::new(SparqlStore::new(Some(dir.to_str().unwrap())).unwrap());
        for i in 0..4 {
            store.add_link(&link(i)).unwrap();
        }
        let stores = vec![("uuid-a".to_string(), store)];

        let out = live.path().join("live.tar.gz");
        let listed = write_live_folder_snapshot(live.path(), &stores, &out).unwrap();
        assert!(listed.files >= 3, "{listed:?}");
        assert!(live_files_path(&out).is_file());
        assert!(
            !live.path().read_dir().unwrap().any(|e| e
                .unwrap()
                .file_name()
                .to_string_lossy()
                .starts_with(".snapshot-")),
            "the staging folder is gone"
        );

        let restored = TempDir::new().unwrap();
        restore_snapshot(restored.path(), &fs::read(&out).unwrap()).unwrap();
        assert!(restored.path().join("last-seen-version").is_file());
        assert!(!restored.path().join("executor.lock").exists());
        let copy = rusqlite::Connection::open(restored.path().join("ad4m_db.sqlite")).unwrap();
        let n: i64 = copy.query_row("SELECT n FROM t", [], |r| r.get(0)).unwrap();
        assert_eq!(n, 7);
        let dir = restored.path().join("perspectives").join("uuid-a");
        let store = SparqlStore::new(Some(dir.to_str().unwrap())).unwrap();
        assert_eq!(
            store
                .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
                .unwrap()
                .len(),
            4
        );
    }

    /// A stored perspective whose store is not open yet blocks the backup.
    #[test]
    fn a_stored_perspective_without_an_open_store_is_missing() {
        use crate::types::PerspectiveHandle;
        use std::sync::Arc;

        let handle = |uuid: &str| PerspectiveHandle {
            uuid: uuid.to_string(),
            ..Default::default()
        };
        let open = vec![(
            "uuid-a".to_string(),
            Arc::new(SparqlStore::new(None).unwrap()),
        )];

        assert!(missing_stores(&[handle("uuid-a")], &open).is_empty());
        assert_eq!(
            missing_stores(&[handle("uuid-a"), handle("uuid-b")], &open),
            vec!["uuid-b".to_string()]
        );
    }

    #[test]
    fn test_create_snapshot_missing_dir() {
        let tmp = TempDir::new().unwrap();
        let missing = tmp.path().join("nonexistent");
        let result = create_snapshot(&missing);
        assert!(result.is_err());
    }

    #[test]
    fn test_create_snapshot_empty_dir() {
        let tmp = TempDir::new().unwrap();
        let persp = tmp.path().join("perspectives");
        fs::create_dir_all(&persp).unwrap();
        // Empty directory should still produce a valid (small) archive
        let data = create_snapshot(&persp).unwrap();
        assert!(!data.is_empty());
    }

    #[test]
    fn test_platform_base_url_derivation() {
        let config = Ad4mConfig {
            wallet_backend_url: Some(
                "http://host.docker.internal:8787/internal/wallet".to_string(),
            ),
            ..Default::default()
        };

        let base = platform_base_url(&config).unwrap();
        assert_eq!(base, "http://host.docker.internal:8787");

        // A tenant prefix stays in the base: the hosting backend scopes by it.
        assert_eq!(
            base_of_backend_url("http://127.0.0.1:9/t/acme/internal/db"),
            "http://127.0.0.1:9/t/acme"
        );
    }

    #[test]
    fn test_platform_base_url_no_internal_path() {
        let config = Ad4mConfig {
            wallet_backend_url: Some("http://localhost:8787".to_string()),
            ..Default::default()
        };

        let base = platform_base_url(&config).unwrap();
        assert_eq!(base, "http://localhost:8787");
    }

    #[test]
    fn test_platform_base_url_missing() {
        let config = Ad4mConfig {
            wallet_backend_url: None,
            db_backend_url: None,
            ..Default::default()
        };

        let result = platform_base_url(&config);
        assert!(result.is_err());
    }
}

#[cfg(test)]
mod folder_snapshot_tests {
    use super::*;

    fn write(root: &Path, rel: &str, content: &str) {
        let path = root.join(rel);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, content).unwrap();
    }

    fn tenant_folder(root: &Path) {
        // What a tenant executor leaves in its folder.
        write(root, "ad4m/agent.json", "{}");
        write(root, "ad4m/agentProfile.json", "{}");
        write(root, "ad4m/users/a@b.c/profile.json", "{}");
        write(root, "ad4m/languages/QmLang/settings.json", "{}");
        write(root, "ad4m/languages/QmLang/bundle.js", "x");
        write(root, "ad4m/languages/QmLang/nested/more.js", "x");
        write(root, "ad4m/h/conductor/db", "x");
        write(root, "services/QmSvc/bundle.js", "x");
        write(root, "perspectives/u1/sparql_store/CURRENT", "x");
        write(root, "mainnet_seed.seed", "{}");
        write(root, "mainnet_seed.lock", "");
        write(root, "executor.lock", "");
        write(root, "executor-port", "1234");
        write(root, "ad4m.log", "log");
        write(root, "ad4m.log.1", "log");
        write(root, "last-seen-version", "1");
        write(root, "apps_data.json", "[]");
        write(root, "perspectives/.snapshot-1/x", "x");
    }

    fn make_db(root: &Path, uuids: &[&str]) {
        let conn = rusqlite::Connection::open(root.join("ad4m_db.sqlite")).unwrap();
        conn.execute(
            "CREATE TABLE perspective_handle (uuid TEXT PRIMARY KEY)",
            [],
        )
        .unwrap();
        for uuid in uuids {
            conn.execute("INSERT INTO perspective_handle (uuid) VALUES (?1)", [uuid])
                .unwrap();
        }
    }

    #[test]
    fn the_file_list_keeps_state_and_leaves_out_bundles_and_process_files() {
        let dir = tempfile::tempdir().unwrap();
        tenant_folder(dir.path());
        make_db(dir.path(), &["u1"]);
        let files = folder_snapshot_files(dir.path()).unwrap();
        let excluded: Vec<&str> = files.excluded.iter().map(|e| e.path.as_str()).collect();
        assert_eq!(
            files.included,
            vec![
                "ad4m/agent.json",
                "ad4m/agentProfile.json",
                "ad4m/languages/QmLang/settings.json",
                "ad4m/users/a@b.c/profile.json",
                "ad4m_db.sqlite",
                "apps_data.json",
                "last-seen-version",
                "mainnet_seed.seed",
                "perspectives/u1/sparql_store/CURRENT",
            ]
        );
        for left_out in [
            "ad4m.log",
            "ad4m.log.1",
            "ad4m/h/conductor/db",
            "ad4m/languages/QmLang/bundle.js",
            "ad4m/languages/QmLang/nested/more.js",
            "executor-port",
            "executor.lock",
            "mainnet_seed.lock",
            "perspectives/.snapshot-1/x",
            "services/QmSvc/bundle.js",
        ] {
            assert!(
                excluded.contains(&left_out),
                "{left_out} should be excluded: {excluded:?}"
            );
        }
        assert!(files.excluded.iter().all(|e| !e.reason.is_empty()));
    }

    #[cfg(unix)]
    #[test]
    fn a_symlink_is_left_out_not_followed() {
        let dir = tempfile::tempdir().unwrap();
        let outside = tempfile::tempdir().unwrap();
        write(outside.path(), "secret", "x");
        std::os::unix::fs::symlink(outside.path(), dir.path().join("link")).unwrap();
        write(dir.path(), "ad4m_db.sqlite", "");
        let files = folder_snapshot_files(dir.path()).unwrap();
        assert_eq!(files.included, vec!["ad4m_db.sqlite"]);
        assert_eq!(files.excluded.len(), 1);
        assert_eq!(files.excluded[0].reason, "symlink");
    }

    #[test]
    fn a_folder_snapshot_round_trips_and_a_complete_restore_misses_nothing() {
        let dir = tempfile::tempdir().unwrap();
        tenant_folder(dir.path());
        make_db(dir.path(), &["u1"]);
        let (bytes, files) = create_folder_snapshot(dir.path()).unwrap();
        let target = tempfile::tempdir().unwrap().keep().join("restored");
        let missing = restore_folder_snapshot(&target, &bytes).unwrap();
        assert!(missing.is_empty(), "missing: {missing:?}");
        assert_eq!(
            folder_snapshot_files(&target).unwrap().included,
            files.included
        );
        assert_eq!(
            std::fs::read_to_string(target.join("perspectives/u1/sparql_store/CURRENT")).unwrap(),
            "x"
        );
    }

    #[test]
    fn missing_for_restore_lists_each_file_a_tenant_needs_and_lacks() {
        let dir = tempfile::tempdir().unwrap();
        assert_eq!(
            missing_for_restore(dir.path()),
            vec!["ad4m_db.sqlite", "ad4m/agent.json", "mainnet_seed.seed"]
        );
        write(dir.path(), "ad4m/agent.json", "{}");
        write(dir.path(), "mainnet_seed.seed", "{}");
        make_db(dir.path(), &["u1", "u2"]);
        write(dir.path(), "perspectives/u1/sparql_store/CURRENT", "x");
        assert_eq!(missing_for_restore(dir.path()), vec!["perspectives/u2/"]);
    }

    #[test]
    fn a_folder_snapshot_does_not_restore_into_a_folder_with_files() {
        let dir = tempfile::tempdir().unwrap();
        tenant_folder(dir.path());
        make_db(dir.path(), &["u1"]);
        let (bytes, _) = create_folder_snapshot(dir.path()).unwrap();
        let target = tempfile::tempdir().unwrap();
        write(target.path(), "keep", "x");
        assert!(restore_folder_snapshot(target.path(), &bytes).is_err());
        assert_eq!(
            std::fs::read_to_string(target.path().join("keep")).unwrap(),
            "x"
        );
    }

    #[test]
    fn a_restored_perspectives_folder_stops_the_boot_restore() {
        let dir = tempfile::tempdir().unwrap();
        assert!(!has_stores(&dir.path().join("perspectives")));
        write(dir.path(), "perspectives/u1/sparql_store/CURRENT", "x");
        assert!(has_stores(&dir.path().join("perspectives")));
    }
}
