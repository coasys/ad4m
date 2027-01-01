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

/// Derive the platform Worker base URL from `wallet_backend_url`.
///
/// `wallet_backend_url` looks like `http://host:port/internal/wallet`.
/// Strips the path from `/internal/` onward to get `http://host:port`.
fn platform_base_url(config: &Ad4mConfig) -> Result<String, AnyError> {
    let url = config
        .wallet_backend_url
        .as_ref()
        .or(config.db_backend_url.as_ref())
        .ok_or_else(|| anyhow!("wallet_backend_url or db_backend_url required for snapshots"))?;

    if let Some(idx) = url.find("/internal/") {
        Ok(url[..idx].to_string())
    } else {
        Ok(url.clone())
    }
}

/// The DID a snapshot is stored under: the main agent's, which is the DID of the wallet's main
/// key (`AgentService::create_new_keys` takes it from there).
fn main_did(wallet: &dyn crate::wallet::WalletBackend) -> Option<String> {
    wallet
        .get_did_document(crate::wallet::KEY_NAME_MAIN)
        .map(|document| document.id)
}

fn presign_url(config: &Ad4mConfig) -> Result<String, AnyError> {
    let base = platform_base_url(config)?;
    Ok(format!("{}/internal/snapshots/presign", base))
}

fn internal_token(config: &Ad4mConfig) -> Result<String, AnyError> {
    // The Worker's bearer token, sent with the snapshot requests.
    config
        .internal_api_token
        .as_ref()
        .map(|token| token.expose().to_string())
        .ok_or_else(|| anyhow!("INTERNAL_API_TOKEN required for snapshots"))
}

// ── Tar/Gz operations ──────────────────────────────────────────────────────────

/// Where the agent files sit under the data folder, and in the archive.
const AGENT_DIR: &str = "ad4m";

/// The agent files the snapshot carries, in `AGENT_DIR`: the agent file (`AgentService`'s DID,
/// document, signing key id and profile) and its profile file, which is newer when it exists.
const AGENT_FILES: [&str; 2] = ["agent.json", "agentProfile.json"];

/// Create a tar.gz archive of the `perspectives/` directory and of the agent files in
/// `agent_dir` (`{data}/ad4m`): `agent.json` and `agentProfile.json`, those that exist.
///
/// Returns the compressed bytes. Each perspective UUID subdirectory
/// (containing `sparql_store/` RocksDB files) gets included recursively. A shared wallet
/// keeps its keys in the platform, so the agent file holds no secret: the DID, its document,
/// the signing key id and the profile, which the main key cannot give back.
pub fn create_snapshot(perspectives_path: &Path, agent_dir: &Path) -> Result<Vec<u8>, AnyError> {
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

        for name in AGENT_FILES {
            let file = agent_dir.join(name);
            if file.is_file() {
                archive
                    .append_path_with_name(&file, Path::new(AGENT_DIR).join(name))
                    .map_err(|e| anyhow!("Failed to add {:?} to the snapshot: {}", file, e))?;
            }
        }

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
/// The archive contains a `perspectives/` top-level directory and the agent files under
/// `ad4m/`. Extracts into `data_path` so `{data_path}/perspectives/{uuid}/sparql_store/`
/// gets restored. An agent file the folder already has stays: it is the agent's own, as new
/// as the snapshot or newer.
pub fn restore_snapshot(data_path: &Path, snapshot: &[u8]) -> Result<(), AnyError> {
    let decoder = GzDecoder::new(snapshot);
    let mut archive = Archive::new(decoder);

    let failed = |e: std::io::Error| anyhow!("Failed to extract snapshot: {}", e);
    for entry in archive.entries().map_err(failed)? {
        let mut entry = entry.map_err(failed)?;
        let path = entry.path().map_err(failed)?.into_owned();
        if path.starts_with(AGENT_DIR) && data_path.join(&path).exists() {
            log::info!("Keeping the agent file {:?} the folder already has", path);
            continue;
        }
        entry.unpack_in(data_path).map_err(failed)?;
    }

    log::info!("Restored snapshot to {:?}", data_path);
    Ok(())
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
    let url = presign_url(config)?;
    let token = internal_token(config)?;

    let client = reqwest::blocking::Client::builder()
        .timeout(std::time::Duration::from_secs(30))
        .build()
        .map_err(|e| anyhow!("HTTP client build: {}", e))?;

    let body = serde_json::json!({
        "operation": operation,
        "did": did,
    });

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

/// Backup all perspective data to the platform backend.
///
/// 1. Checkpoint every open SPARQL store into a staging directory next to
///    `perspectives/` (same filesystem, so the checkpoints hard-link).
/// 2. Create tar.gz of the checkpoints, then remove the staging directory.
/// 3. Presign a PUT URL from the platform backend.
/// 4. Upload the archive.
pub fn backup_perspectives(config: &Ad4mConfig) -> Result<(), AnyError> {
    let did = main_did(crate::wallet::wallet_backend().as_ref())
        .ok_or_else(|| anyhow!("No main key in the wallet — nothing to name the snapshot by"))?;
    let persp_dir = perspectives_dir(config)?;

    let agent_dir = persp_dir.parent().unwrap_or(&persp_dir).join(AGENT_DIR);
    if !persp_dir.exists() && !agent_dir.join("agent.json").exists() {
        log::info!("No perspectives directory and no agent file — skipping backup");
        return Ok(());
    }

    let stores: Vec<_> = crate::perspectives::all_perspectives()
        .into_iter()
        .map(|p| (p.uuid.clone(), p.sparql_store.clone()))
        .collect();
    // Start-up opens each stored perspective in its own task. An archive taken
    // before all are open would replace the last full snapshot with a partial
    // one, so refuse until every stored perspective has its store.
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
    // A unique name, so a shutdown backup and a periodic one cannot collide.
    let staging = persp_dir
        .parent()
        .unwrap_or(&persp_dir)
        .join(format!(".snapshot-{}", uuid::Uuid::new_v4()));
    let data =
        checkpoint_stores(&stores, &staging).and_then(|dir| create_snapshot(&dir, &agent_dir));
    if let Err(e) = std::fs::remove_dir_all(&staging) {
        log::warn!("Failed to remove snapshot staging {:?}: {}", staging, e);
    }
    let data = data?;
    log::info!("Snapshot created: {} bytes", data.len());

    upload_snapshot(config, &did, data)
}

/// Upload an archive as the latest snapshot of `did`: presign a PUT URL, then PUT it.
pub fn upload_snapshot(config: &Ad4mConfig, did: &str, data: Vec<u8>) -> Result<(), AnyError> {
    let presign_resp = presign(config, "put", did)?;
    upload(&presign_resp.url, data)?;

    log::info!("Snapshot uploaded for DID {}", did);
    Ok(())
}

/// Restore perspective data from the platform backend, if available.
///
/// Called before perspective initialisation in shared mode.
/// Downloads the tar.gz and extracts to the data directory.
/// Returns Ok(true) if data was restored, Ok(false) if no snapshot existed, or the wallet holds
/// no main key yet (a first run: nothing was ever uploaded under its DID).
///
/// The snapshot is found by the DID of the wallet's main key, not the agent service's: this
/// runs on an empty folder, before the agent service exists.
pub fn restore_perspectives(
    config: &Ad4mConfig,
    wallet: &dyn crate::wallet::WalletBackend,
) -> Result<bool, AnyError> {
    let data_path = config
        .app_data_path
        .as_ref()
        .ok_or_else(|| anyhow!("app_data_path not configured"))?;
    let Some(did) = main_did(wallet) else {
        log::info!("No main key in the wallet yet — starting fresh");
        return Ok(false);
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
            let result =
                tokio::task::spawn_blocking(move || backup_perspectives(&config_clone)).await;

            match result {
                Ok(Ok(())) => log::debug!("Periodic snapshot completed"),
                Ok(Err(e)) => log::warn!("Periodic snapshot failed: {}", e),
                Err(e) => log::warn!("Periodic snapshot task panic: {}", e),
            }
        }
    });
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
        let data = create_snapshot(&persp_dir, &src_dir.path().join("ad4m")).unwrap();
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
        let data = create_snapshot(&persp_dir, &live.path().join("ad4m")).unwrap();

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

    /// A snapshot carries the private stores: the restored perspective gives a Local link
    /// to its author, and to no one else.
    #[test]
    fn checkpointed_private_stores_restore_with_their_local_links_for_their_owner_only() {
        use crate::agent::signatures::TestSigner;
        use crate::perspectives::sparql_store::EvalStop;
        use crate::types::{Link, LinkExpression, LinkStatus};
        use std::sync::Arc;

        let signer = TestSigner::generate();
        let link = |i: usize, status: LinkStatus| {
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
                status: Some(status),
            }
        };

        let live = TempDir::new().unwrap();
        let dir = live.path().join("perspectives").join("uuid-a");
        let store = Arc::new(SparqlStore::new(Some(dir.to_str().unwrap())).unwrap());
        let shared = link(1, LinkStatus::Shared);
        let local = link(2, LinkStatus::Local);
        store.add_link(&shared).unwrap();
        store.view_for(&local.author).add_link(&local).unwrap();
        let author = shared.author.clone();

        let staging = live.path().join(".snapshot-test");
        let persp_dir = checkpoint_stores(&[("uuid-a".to_string(), store)], &staging).unwrap();
        let data = create_snapshot(&persp_dir).unwrap();

        let restored = TempDir::new().unwrap();
        restore_snapshot(restored.path(), &data).unwrap();
        let dir = restored.path().join("perspectives").join("uuid-a");
        let store = SparqlStore::new(Some(dir.to_str().unwrap())).unwrap();
        assert_eq!(
            store.get_all_links(&EvalStop::none()).unwrap().len(),
            1,
            "the shared store holds the Shared link only"
        );
        assert_eq!(
            store
                .view_for(&author)
                .get_all_links(&EvalStop::none())
                .unwrap()
                .len(),
            2,
            "the owner reads both"
        );
        assert_eq!(
            store
                .view_for("did:key:someone-else")
                .get_all_links(&EvalStop::none())
                .unwrap()
                .len(),
            1,
            "another agent reads the Shared link only"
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
        let result = create_snapshot(&missing, &tmp.path().join("ad4m"));
        assert!(result.is_err());
    }

    #[test]
    fn test_create_snapshot_empty_dir() {
        let tmp = TempDir::new().unwrap();
        let persp = tmp.path().join("perspectives");
        fs::create_dir_all(&persp).unwrap();
        // Empty directory should still produce a valid (small) archive
        let data = create_snapshot(&persp, &tmp.path().join("ad4m")).unwrap();
        assert!(!data.is_empty());
    }

    /// The agent files go into the archive and come back on an empty folder; a folder that
    /// already has an agent file keeps its own.
    #[test]
    fn the_agent_files_are_archived_and_restored_unless_the_folder_has_them() {
        let src = TempDir::new().unwrap();
        fs::create_dir_all(src.path().join("perspectives")).unwrap();
        fs::create_dir_all(src.path().join("ad4m")).unwrap();
        fs::write(src.path().join("ad4m/agent.json"), b"snapshot agent").unwrap();
        fs::write(
            src.path().join("ad4m/agentProfile.json"),
            b"snapshot profile",
        )
        .unwrap();
        fs::write(src.path().join("ad4m/agent.json.legacy"), b"not archived").unwrap();
        let data =
            create_snapshot(&src.path().join("perspectives"), &src.path().join("ad4m")).unwrap();

        let empty = TempDir::new().unwrap();
        restore_snapshot(empty.path(), &data).unwrap();
        assert_eq!(
            fs::read(empty.path().join("ad4m/agent.json")).unwrap(),
            b"snapshot agent"
        );
        assert_eq!(
            fs::read(empty.path().join("ad4m/agentProfile.json")).unwrap(),
            b"snapshot profile"
        );
        assert!(!empty.path().join("ad4m/agent.json.legacy").exists());

        let used = TempDir::new().unwrap();
        fs::create_dir_all(used.path().join("ad4m")).unwrap();
        fs::write(used.path().join("ad4m/agent.json"), b"own agent").unwrap();
        restore_snapshot(used.path(), &data).unwrap();
        assert_eq!(
            fs::read(used.path().join("ad4m/agent.json")).unwrap(),
            b"own agent"
        );
        assert_eq!(
            fs::read(used.path().join("ad4m/agentProfile.json")).unwrap(),
            b"snapshot profile"
        );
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

        let url = presign_url(&config).unwrap();
        assert_eq!(
            url,
            "http://host.docker.internal:8787/internal/snapshots/presign"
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
