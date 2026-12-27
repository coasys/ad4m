//! The tenant unit: one executor process per data folder, started, stopped and moved as a unit.
//!
//! [`start`] runs `ad4m-executor run` on a tenant's folder with port 0 and waits until the
//! executor reports its port and answers `/health`. [`stop`] closes the child's stdin (the
//! executor's `--watch-stdin` graceful stop), waits for it to exit and release `executor.lock`,
//! then archives the whole folder ([`crate::perspective_snapshot::create_folder_snapshot`]) and
//! uploads it to the hosting backend. [`restore`] downloads a snapshot into an empty folder and
//! starts the tenant on it.
//!
//! The unit is a library over a child process: nothing here changes how the executor itself
//! runs. The child gets the hosted-mode environment (`WALLET_BACKEND=shared`,
//! `DB_BACKEND=shared`, `INTERNAL_API_TOKEN`) against `hosting_backend_url`, plus
//! `AD4M_TENANT_UNIT=1`, which makes the executor flush its stores before it exits
//! ([`flush_stores_if_tenant_unit`]).
//!
//! The snapshot is keyed by the tenant name (the presign request's `did` field is only a key).

use crate::perspective_snapshot::{
    create_folder_snapshot, download_snapshot, restore_folder_snapshot, upload_snapshot,
    FolderFiles, SnapshotKind,
};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::path::{Path, PathBuf};
use std::process::Stdio;
use std::time::{Duration, Instant};
use tokio::process::{Child, Command};

/// The env var that turns on the unit's behaviour inside the executor child.
pub const TENANT_UNIT_ENV: &str = "AD4M_TENANT_UNIT";

/// The executor child's output, in its data folder (a log, so a snapshot leaves it out).
const CHILD_LOG: &str = "tenant-unit-child.log";

/// How long `start` waits for the executor to listen, and `stop` for it to exit.
const START_TIMEOUT: Duration = Duration::from_secs(180);
const STOP_TIMEOUT: Duration = Duration::from_secs(60);
const POLL: Duration = Duration::from_millis(50);

/// What a tenant unit runs with. No `Debug`: it holds credentials.
#[derive(Clone)]
pub struct TenantUnitConfig {
    pub tenant: String,
    /// The tenant's data folder.
    pub data_path: PathBuf,
    pub run_holochain: bool,
    /// The hosting backend's base for this tenant, e.g. `http://127.0.0.1:4000/t/acme`.
    pub hosting_backend_url: String,
    /// Seconds between the executor's own perspective backups; 0 turns them off.
    pub snapshot_interval_secs: u64,
    /// The `ad4m-executor` binary to run. (Added to the plan's proposal: the unit starts a
    /// child process, and the library cannot know which binary.)
    pub executor_bin: PathBuf,
    /// The bearer token for the hosting backend's `/internal/*` routes. (Added: the child
    /// and the snapshot upload both need it.) Must differ from `admin_credential`.
    pub internal_api_token: String,
    /// The tenant executor's admin credential. (Added: `run` refuses to start without one.)
    pub admin_credential: String,
}

/// A running tenant executor.
pub struct TenantHandle {
    pub api_port: u16,
    pub pid: u32,
    child: Child,
    config: TenantUnitConfig,
}

impl TenantHandle {
    pub fn data_path(&self) -> &Path {
        &self.config.data_path
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StopReason {
    Idle,
    Move,
    Shutdown,
}

/// A snapshot in the hosting backend.
#[derive(Debug, Clone, Serialize, Deserialize, PartialEq, Eq)]
pub struct SnapshotRef {
    pub tenant: String,
    /// The compressed size.
    pub bytes: u64,
    pub sha256: String,
    pub files: usize,
    /// Files the snapshot leaves out, with the reason.
    pub excluded: Vec<(String, String)>,
}

#[derive(Debug, thiserror::Error)]
pub enum TenantUnitError {
    #[error("the data folder {0:?} is in use by another executor (exit 79, executor.lock)")]
    FolderLocked(PathBuf),
    #[error("the executor exited with {0} before it was ready")]
    ExitedEarly(String),
    #[error("the executor was not ready after {0:?}")]
    StartTimeout(Duration),
    #[error("the executor did not exit after {0:?}")]
    StopTimeout(Duration),
    #[error("the executor still holds executor.lock after it exited")]
    LockStillHeld,
    #[error("no snapshot of tenant {0} in the hosting backend")]
    NoSnapshot(String),
    #[error("the downloaded snapshot does not match its reference: {0}")]
    SnapshotMismatch(String),
    #[error("the restored folder lacks files the tenant needs: {0:?}")]
    IncompleteRestore(Vec<String>),
    #[error("{0}")]
    Other(String),
}

impl From<std::io::Error> for TenantUnitError {
    fn from(e: std::io::Error) -> Self {
        TenantUnitError::Other(e.to_string())
    }
}

fn run_args(cfg: &TenantUnitConfig) -> Vec<String> {
    let mut args: Vec<String> = [
        "run",
        // The universe `init` stamped on the folder: `run` refuses a folder of another one.
        "--universe",
        "local",
        "--app-data-path",
        &cfg.data_path.to_string_lossy(),
        "--port",
        "0",
        "--run-dapp-server",
        "false",
        "--enable-multi-user",
        "true",
        "--watch-stdin",
        "true",
        "--run-holochain",
        if cfg.run_holochain { "true" } else { "false" },
    ]
    .iter()
    .map(|s| s.to_string())
    .collect();
    if cfg.run_holochain {
        // No network: a tenant under test links no outside Holochain peers.
        for (flag, value) in [
            ("--hc-use-bootstrap", "true"),
            ("--hc-bootstrap-url", "http://127.0.0.1:9"),
            ("--hc-relay-url", "http://127.0.0.1:9"),
            ("--hc-use-proxy", "false"),
        ] {
            args.push(flag.to_string());
            args.push(value.to_string());
        }
    }
    args
}

fn command(cfg: &TenantUnitConfig, args: &[String]) -> Command {
    let base = crate::perspective_snapshot::base_of_backend_url(&cfg.hosting_backend_url);
    let mut cmd = Command::new(&cfg.executor_bin);
    cmd.args(args)
        .env("AD4M_ADMIN_CREDENTIAL", &cfg.admin_credential)
        .env("INTERNAL_API_TOKEN", &cfg.internal_api_token)
        .env("WALLET_BACKEND", "shared")
        .env("WALLET_BACKEND_URL", format!("{base}/internal/wallet"))
        .env("DB_BACKEND", "shared")
        .env("DB_BACKEND_URL", format!("{base}/internal/db"))
        .env(
            "SNAPSHOT_INTERVAL_SECS",
            cfg.snapshot_interval_secs.to_string(),
        )
        .env(TENANT_UNIT_ENV, "1")
        .env("AD4M_EXIT_WITH_PARENT", "true")
        .env("RUST_LOG", "info")
        .kill_on_drop(true);
    cmd
}

async fn read_port(path: &Path) -> Option<u16> {
    tokio::fs::read_to_string(path)
        .await
        .ok()
        .and_then(|s| s.trim().parse().ok())
}

/// Whether the executor on `port` lists every perspective in `expected`. A call that fails
/// (the API is not serving yet) is "not yet".
async fn perspectives_open(port: u16, admin_credential: &str, expected: &[String]) -> bool {
    if expected.is_empty() {
        return true;
    }
    let Ok(client) = ad4m_client::Ad4mClient::connect(
        format!("http://127.0.0.1:{port}"),
        admin_credential.to_string(),
    )
    .await
    else {
        return false;
    };
    match client.perspectives.all().await {
        Ok(listed) => expected
            .iter()
            .all(|uuid| listed.iter().any(|p| &p.uuid == uuid)),
        Err(_) => false,
    }
}

/// Starts the tenant's executor on `cfg.data_path` and returns once it answers `/health`.
/// A folder another executor holds is [`TenantUnitError::FolderLocked`].
pub async fn start(cfg: TenantUnitConfig) -> Result<TenantHandle, TenantUnitError> {
    tokio::fs::create_dir_all(&cfg.data_path).await?;
    // Ask for the lock before `init` or the port file are touched: a refused second start
    // must leave the running executor's folder as it is.
    {
        let path = cfg.data_path.clone();
        let taken =
            tokio::task::spawn_blocking(move || crate::exit::DataFolderLock::take(&path).map(drop))
                .await
                .map_err(|e| TenantUnitError::Other(e.to_string()))?;
        if let Err(e) = taken {
            return Err(if e.downcast_ref::<crate::exit::StartRefused>().is_some() {
                TenantUnitError::FolderLocked(cfg.data_path.clone())
            } else {
                TenantUnitError::Other(e.to_string())
            });
        }
    }
    // `init` stamps the seed and the version marker; it keeps the state of an existing folder.
    let init = command(
        &cfg,
        &[
            "init".to_string(),
            "--data-path".to_string(),
            cfg.data_path.to_string_lossy().into_owned(),
            "--universe".to_string(),
            "local".to_string(),
        ],
    )
    .stdin(Stdio::null())
    .stdout(Stdio::null())
    .stderr(Stdio::piped())
    .output()
    .await?;
    if !init.status.success() {
        return Err(TenantUnitError::Other(format!(
            "init failed ({}): {}",
            init.status,
            String::from_utf8_lossy(&init.stderr)
        )));
    }

    // A stale port file of a killed executor would be read as the new one.
    let port_file = cfg.data_path.join("executor-port");
    match tokio::fs::remove_file(&port_file).await {
        Ok(()) => {}
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => return Err(e.into()),
    }

    // `/health` answers once the API listens, before the executor has opened the perspectives
    // its database lists: the tenant is ready when they all are open.
    let expected = {
        let db = cfg.data_path.join("ad4m_db.sqlite");
        tokio::task::spawn_blocking(move || {
            if db.is_file() {
                crate::perspective_snapshot::stored_perspective_uuids(&db).unwrap_or_default()
            } else {
                Vec::new()
            }
        })
        .await
        .map_err(|e| TenantUnitError::Other(e.to_string()))?
    };

    let log = std::fs::File::create(cfg.data_path.join(CHILD_LOG))?;
    let mut child = command(&cfg, &run_args(&cfg))
        .stdin(Stdio::piped())
        .stdout(Stdio::from(log.try_clone()?))
        .stderr(Stdio::from(log))
        .spawn()?;
    let pid = child.id().unwrap_or(0);

    let started = Instant::now();
    let http = reqwest::Client::new();
    loop {
        if let Some(status) = child.try_wait()? {
            return Err(if status.code() == Some(79) {
                TenantUnitError::FolderLocked(cfg.data_path.clone())
            } else {
                let log =
                    std::fs::read_to_string(cfg.data_path.join(CHILD_LOG)).unwrap_or_default();
                let tail: Vec<&str> = log.lines().rev().take(15).collect();
                let tail: Vec<&str> = tail.into_iter().rev().collect();
                TenantUnitError::ExitedEarly(format!("{status}; log tail:\n{}", tail.join("\n")))
            });
        }
        if let Some(port) = read_port(&port_file).await {
            let health = http
                .get(format!("http://127.0.0.1:{port}/health"))
                .timeout(Duration::from_secs(5))
                .send()
                .await;
            if health.map(|r| r.status().is_success()).unwrap_or(false)
                && perspectives_open(port, &cfg.admin_credential, &expected).await
            {
                return Ok(TenantHandle {
                    api_port: port,
                    pid,
                    child,
                    config: cfg,
                });
            }
        }
        if started.elapsed() > START_TIMEOUT {
            let _ = child.start_kill();
            return Err(TenantUnitError::StartTimeout(START_TIMEOUT));
        }
        tokio::time::sleep(POLL).await;
    }
}

/// Stops the executor gracefully, then archives its folder and uploads the snapshot.
/// `reason` is only logged: every reason takes the same path, so a moved tenant and an idle
/// one leave the same snapshot.
pub async fn stop(
    mut handle: TenantHandle,
    reason: StopReason,
) -> Result<SnapshotRef, TenantUnitError> {
    log::info!("tenant {}: stopping ({reason:?})", handle.config.tenant);
    // Closing the child's stdin is the executor's `--watch-stdin` graceful stop.
    drop(handle.child.stdin.take());
    match tokio::time::timeout(STOP_TIMEOUT, handle.child.wait()).await {
        Ok(status) => {
            status?;
        }
        Err(_) => {
            let _ = handle.child.start_kill();
            return Err(TenantUnitError::StopTimeout(STOP_TIMEOUT));
        }
    }
    let data_path = handle.config.data_path.clone();
    // The lock proves no process still writes to the folder.
    {
        let path = data_path.clone();
        let held =
            tokio::task::spawn_blocking(move || crate::exit::DataFolderLock::take(&path).is_err())
                .await
                .map_err(|e| TenantUnitError::Other(e.to_string()))?;
        if held {
            return Err(TenantUnitError::LockStillHeld);
        }
    }
    snapshot_stopped_folder(&handle.config).await
}

/// Archives the folder of a stopped executor and uploads it.
pub async fn snapshot_stopped_folder(
    cfg: &TenantUnitConfig,
) -> Result<SnapshotRef, TenantUnitError> {
    let data_path = cfg.data_path.clone();
    let (bytes, files) = tokio::task::spawn_blocking(move || create_folder_snapshot(&data_path))
        .await
        .map_err(|e| TenantUnitError::Other(e.to_string()))?
        .map_err(|e| TenantUnitError::Other(e.to_string()))?;
    let reference = reference_of(&cfg.tenant, &bytes, &files);
    let base = crate::perspective_snapshot::base_of_backend_url(&cfg.hosting_backend_url);
    let token = cfg.internal_api_token.clone();
    let tenant = cfg.tenant.clone();
    tokio::task::spawn_blocking(move || {
        upload_snapshot(&base, &token, SnapshotKind::Folder, &tenant, bytes)
    })
    .await
    .map_err(|e| TenantUnitError::Other(e.to_string()))?
    .map_err(|e| TenantUnitError::Other(e.to_string()))?;
    Ok(reference)
}

fn reference_of(tenant: &str, bytes: &[u8], files: &FolderFiles) -> SnapshotRef {
    SnapshotRef {
        tenant: tenant.to_string(),
        bytes: bytes.len() as u64,
        sha256: hex::encode(Sha256::digest(bytes)),
        files: files.included.len(),
        excluded: files
            .excluded
            .iter()
            .map(|e| (e.path.clone(), e.reason.to_string()))
            .collect(),
    }
}

/// Downloads the tenant's snapshot into `cfg.data_path` (an empty folder), checks it against
/// `snapshot`, and starts the tenant on it.
pub async fn restore(
    cfg: TenantUnitConfig,
    snapshot: SnapshotRef,
) -> Result<TenantHandle, TenantUnitError> {
    let base = crate::perspective_snapshot::base_of_backend_url(&cfg.hosting_backend_url);
    let token = cfg.internal_api_token.clone();
    let tenant = snapshot.tenant.clone();
    let bytes = tokio::task::spawn_blocking(move || {
        download_snapshot(&base, &token, SnapshotKind::Folder, &tenant)
    })
    .await
    .map_err(|e| TenantUnitError::Other(e.to_string()))?
    .map_err(|e| TenantUnitError::Other(e.to_string()))?
    .ok_or_else(|| TenantUnitError::NoSnapshot(snapshot.tenant.clone()))?;
    let sha = hex::encode(Sha256::digest(&bytes));
    if sha != snapshot.sha256 || bytes.len() as u64 != snapshot.bytes {
        return Err(TenantUnitError::SnapshotMismatch(format!(
            "expected {} bytes {}, got {} bytes {}",
            snapshot.bytes,
            snapshot.sha256,
            bytes.len(),
            sha
        )));
    }
    let path = cfg.data_path.clone();
    let missing = tokio::task::spawn_blocking(move || restore_folder_snapshot(&path, &bytes))
        .await
        .map_err(|e| TenantUnitError::Other(e.to_string()))?
        .map_err(|e| TenantUnitError::Other(e.to_string()))?;
    if !missing.is_empty() {
        return Err(TenantUnitError::IncompleteRestore(missing));
    }
    start(cfg).await
}

/// Ends the executor at once, with SIGKILL: no flush, no snapshot. What is left is what the
/// last snapshot and the disk hold.
pub async fn kill(mut handle: TenantHandle) -> Result<(), TenantUnitError> {
    handle.child.kill().await?;
    Ok(())
}

/// Flushes every perspective store to disk, when this executor is a tenant unit's child
/// (`AD4M_TENANT_UNIT=1`). Called from the executor's shutdown; does nothing otherwise.
pub(crate) fn flush_stores_if_tenant_unit() {
    if std::env::var(TENANT_UNIT_ENV).as_deref() != Ok("1") {
        return;
    }
    for perspective in crate::perspectives::all_perspectives() {
        if let Err(e) = perspective.sparql_store.flush() {
            log::warn!("tenant unit: flushing a perspective store failed: {e}");
        }
    }
}
