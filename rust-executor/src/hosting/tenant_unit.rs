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

/// The env var that names the file a tenant unit's child writes its live folder snapshot to,
/// every `SNAPSHOT_INTERVAL_SECS` ([`crate::perspective_snapshot::write_live_folder_snapshot`]).
/// The node uploads the file: the child does not know whether it still owns the tenant.
pub const LIVE_SNAPSHOT_ENV: &str = "AD4M_TENANT_LIVE_SNAPSHOT";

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
    /// A command that wraps the executor child, program first: `systemd-run --user --scope
    /// -p MemoryMax=...`, `prlimit --nofile=...`. Empty runs the child as it is. (Added for the
    /// node agent's limits: both programs exec the child, so [`TenantHandle::pid`] stays the
    /// executor's.) `init` runs unwrapped.
    pub launcher: Vec<String>,
    /// Where the child writes its live folder snapshot, every `snapshot_interval_secs`. `None`:
    /// the child backs up `perspectives/` to the backend itself, as an executor does in shared
    /// mode.
    pub live_snapshot: Option<PathBuf>,
    /// A file holding the passphrase the executor unlocks its agent with at startup
    /// (`AD4M_UNLOCK_PASSPHRASE_FILE`). The caller owns the file: it writes it with mode 0600
    /// before the start and removes it when the child stops.
    pub unlock_passphrase_file: Option<PathBuf>,
    /// The origin clients reach the tenant at (`--public-origin`), e.g.
    /// `https://acme.hosted.example`. A key login is accepted for the audience of this origin
    /// and no other; `None` leaves the executor with its own loopback origins.
    pub public_origin: Option<String>,
}

/// How long [`settle_agent`] waits for the agent to be unlocked.
const SETTLE_TIMEOUT: Duration = Duration::from_secs(30);

/// Where the time of a [`start`] went, in milliseconds.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct StartTimings {
    /// `init` of the folder (stamps the seed and version marker).
    pub init_ms: u64,
    /// From the spawn of the executor to the first answer of `/health`: process start, the
    /// database open, the other services, the API listening.
    pub listen_ms: u64,
    /// From that answer until every perspective the database lists is open.
    pub perspectives_ms: u64,
}

/// A running tenant executor.
pub struct TenantHandle {
    pub api_port: u16,
    pub pid: u32,
    pub timings: StartTimings,
    child: Child,
    config: TenantUnitConfig,
}

impl TenantHandle {
    pub fn data_path(&self) -> &Path {
        &self.config.data_path
    }

    /// The child's exit status when it has ended (reaping it), else `None`. Lets a supervisor
    /// notice a child that died without stopping it.
    pub fn try_exited(&mut self) -> std::io::Result<Option<std::process::ExitStatus>> {
        self.child.try_wait()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StopReason {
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
    if let Some(origin) = &cfg.public_origin {
        args.push("--public-origin".to_string());
        args.push(origin.clone());
    }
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
    command_with(cfg, args, &[])
}

/// [`command`] behind `launcher` (program first), when it is not empty.
fn command_with(cfg: &TenantUnitConfig, args: &[String], launcher: &[String]) -> Command {
    let base = crate::perspective_snapshot::base_of_backend_url(&cfg.hosting_backend_url);
    let mut cmd = match launcher.split_first() {
        Some((program, rest)) => {
            let mut cmd = Command::new(program);
            cmd.args(rest).arg(&cfg.executor_bin);
            cmd
        }
        None => Command::new(&cfg.executor_bin),
    };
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
        .envs(
            cfg.unlock_passphrase_file
                .iter()
                .map(|path| ("AD4M_UNLOCK_PASSPHRASE_FILE", path)),
        )
        .envs(
            cfg.live_snapshot
                .iter()
                .map(|path| (LIVE_SNAPSHOT_ENV, path)),
        )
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

/// Makes the agent of the executor on `port` ready: generates it with `passphrase` when the
/// instance has none yet (the first start), then waits until the executor has unlocked it (it
/// unlocks from `AD4M_UNLOCK_PASSPHRASE_FILE` on every later start). The passphrase travels to
/// the child through that file and to this call over the loopback socket, never through argv
/// or the environment.
pub async fn settle_agent(
    port: u16,
    admin_credential: &str,
    passphrase: &str,
) -> Result<(), TenantUnitError> {
    let client = ad4m_client::Ad4mClient::connect(
        format!("http://127.0.0.1:{port}"),
        admin_credential.to_string(),
    )
    .await
    .map_err(|e| TenantUnitError::Other(format!("agent: connect: {e}")))?;
    let status = client
        .agent
        .status()
        .await
        .map_err(|e| TenantUnitError::Other(format!("agent: status: {e}")))?;
    if !status.is_initialized {
        client
            .agent
            .generate(passphrase.to_string())
            .await
            .map_err(|e| TenantUnitError::Other(format!("agent: generate: {e}")))?;
    }
    let deadline = Instant::now() + SETTLE_TIMEOUT;
    loop {
        match client.agent.status().await {
            Ok(status) if status.is_unlocked => return Ok(()),
            Ok(_) | Err(_) if Instant::now() < deadline => tokio::time::sleep(POLL).await,
            Ok(_) => {
                return Err(TenantUnitError::Other(
                    "agent: still locked after the startup unlock".into(),
                ))
            }
            Err(e) => return Err(TenantUnitError::Other(format!("agent: status: {e}"))),
        }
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
    let init_started = Instant::now();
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

    let init_ms = init_started.elapsed().as_millis() as u64;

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
    let mut child = command_with(&cfg, &run_args(&cfg), &cfg.launcher)
        .stdin(Stdio::piped())
        .stdout(Stdio::from(log.try_clone()?))
        .stderr(Stdio::from(log))
        .spawn()?;
    let pid = child.id().unwrap_or(0);

    let started = Instant::now();
    let mut listening_after: Option<u64> = None;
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
            let listening = health.map(|r| r.status().is_success()).unwrap_or(false);
            if listening && listening_after.is_none() {
                listening_after = Some(started.elapsed().as_millis() as u64);
            }
            if listening && perspectives_open(port, &cfg.admin_credential, &expected).await {
                let total = started.elapsed().as_millis() as u64;
                let listen_ms = listening_after.unwrap_or(total);
                return Ok(TenantHandle {
                    api_port: port,
                    pid,
                    timings: StartTimings {
                        init_ms,
                        listen_ms,
                        perspectives_ms: total.saturating_sub(listen_ms),
                    },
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
/// `reason` is only logged: every reason takes the same path, so a moved tenant and one that
/// stops with its node leave the same snapshot.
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

/// Where the executor of this process writes its live snapshot: set for a tenant unit's child
/// that was given a path.
pub(crate) fn live_snapshot_path() -> Option<PathBuf> {
    if std::env::var(TENANT_UNIT_ENV).as_deref() != Ok("1") {
        return None;
    }
    std::env::var_os(LIVE_SNAPSHOT_ENV).map(PathBuf::from)
}

/// Uploads the live snapshot `archive` the tenant's executor wrote, as the tenant's folder
/// snapshot, and returns its reference. The caller owns the decision that this node may
/// overwrite the backend's snapshot.
pub async fn upload_live_snapshot(
    cfg: &TenantUnitConfig,
    archive: &Path,
) -> Result<SnapshotRef, TenantUnitError> {
    let path = archive.to_path_buf();
    let (bytes, listed) = tokio::task::spawn_blocking(move || {
        let bytes = std::fs::read(&path)?;
        let listed: crate::perspective_snapshot::LiveSnapshotFiles =
            std::fs::read(crate::perspective_snapshot::live_files_path(&path))
                .ok()
                .and_then(|b| serde_json::from_slice(&b).ok())
                .unwrap_or_default();
        Ok::<_, std::io::Error>((bytes, listed))
    })
    .await
    .map_err(|e| TenantUnitError::Other(e.to_string()))??;
    let reference = SnapshotRef {
        tenant: cfg.tenant.clone(),
        bytes: bytes.len() as u64,
        sha256: hex::encode(Sha256::digest(&bytes)),
        files: listed.files,
        excluded: listed.excluded,
    };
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
    restore_checked(cfg, Some(snapshot)).await
}

/// [`restore`] of the latest snapshot the backend holds for `cfg.tenant`, for a node that
/// holds no reference to it (a tenant moved here). Nothing to check the bytes against.
pub async fn restore_latest(cfg: TenantUnitConfig) -> Result<TenantHandle, TenantUnitError> {
    restore_checked(cfg, None).await
}

async fn restore_checked(
    cfg: TenantUnitConfig,
    snapshot: Option<SnapshotRef>,
) -> Result<TenantHandle, TenantUnitError> {
    let base = crate::perspective_snapshot::base_of_backend_url(&cfg.hosting_backend_url);
    let token = cfg.internal_api_token.clone();
    let tenant = cfg.tenant.clone();
    let bytes = tokio::task::spawn_blocking(move || {
        download_snapshot(&base, &token, SnapshotKind::Folder, &tenant)
    })
    .await
    .map_err(|e| TenantUnitError::Other(e.to_string()))?
    .map_err(|e| TenantUnitError::Other(e.to_string()))?
    .ok_or_else(|| TenantUnitError::NoSnapshot(cfg.tenant.clone()))?;
    if let Some(snapshot) = snapshot {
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
