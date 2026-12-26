//! The supervisor: one entry per tenant (an executor instance), and the transitions between
//! its phases.
//!
//! ```text
//!   stopped --ensure/resume--> running --drain--> drained
//!                                 |--dies--> restarting --(backoff)--> running
//!                                 |--oom-kill--> limited        (an explicit ensure starts it again)
//!                                 `--too many early deaths--> failed
//! ```
//!
//! An instance never suspends: it runs until it is drained, fenced or the node stops. `stopped`
//! is where a tenant is before its first start on this node, after the node itself restarted,
//! and after the fence stopped it; the reconcile loop starts it again when the node may serve it.
//!
//! A tenant's transitions run under its own lock, so a start, a drain and a restart never
//! overlap, and another tenant is never waited on. A monitor task per running tenant polls the
//! child ([`TenantHandle::try_exited`]); a death it finds is classified by what systemd
//! recorded of the tenant's scope (`oom-kill` is a limit, anything else a crash).

use super::fence::Fence;
use super::limits::{self, Capability, Enforcement};
use super::{
    valid_tenant_name, NodeConfig, NodeError, NodeReply, NodeRequest, NodeStatus, TenantStatus,
};
use crate::hosting::tenant_unit::{
    self, SnapshotRef, StartTimings, StopReason, TenantHandle, TenantUnitConfig, TenantUnitError,
};
use hmac::{Hmac, Mac};
use serde::{Deserialize, Serialize};
use sha2::Sha256;
use std::collections::BTreeMap;
use std::io::Write;
use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex as StdMutex, Weak};
use std::time::{Duration, Instant};
use tokio::sync::Mutex;
use tokio::task::JoinHandle;

/// How often a monitor looks at its child.
const MONITOR_POLL: Duration = Duration::from_millis(200);

/// A tenant's admin credential, derived from the node secret: HMAC-SHA256 keyed with the
/// secret over `ad4m-node-tenant-admin:<tenant>`, as hex. Only the node and a holder of the
/// secret can speak to a tenant executor as its operator.
pub fn tenant_admin_credential(node_secret: &str, tenant: &str) -> String {
    let mut mac = Hmac::<Sha256>::new_from_slice(node_secret.as_bytes())
        .expect("HMAC takes a key of any length");
    mac.update(b"ad4m-node-tenant-admin:");
    mac.update(tenant.as_bytes());
    hex::encode(mac.finalize().into_bytes())
}

/// The passphrase of an instance's main agent, derived from the node secret: HMAC-SHA256 keyed
/// with the secret over `ad4m-instance-unlock:<tenant>`, as hex. The node generates the agent
/// with it and hands it to the child through a file ([`Supervisor::write_unlock_file`]); no
/// member sees it, and whoever holds the node secret can derive it for every instance.
pub fn instance_unlock_passphrase(node_secret: &str, tenant: &str) -> String {
    let mut mac = Hmac::<Sha256>::new_from_slice(node_secret.as_bytes())
        .expect("HMAC takes a key of any length");
    mac.update(b"ad4m-instance-unlock:");
    mac.update(tenant.as_bytes());
    hex::encode(mac.finalize().into_bytes())
}

/// The bearer token one tenant executor sends the hosting backend as its `INTERNAL_API_TOKEN`,
/// in the format of the Coasys platform Worker: `<tenant>.<hex HMAC-SHA256 keyed with
/// EXECUTOR_TOKEN_KEY over `ad4m-instance-token:<tenant>`>`. The backend takes the instance from
/// the token, so a tenant reaches its own data only; whoever holds the key can mint the token
/// of every tenant. The tenant name is a valid instance name ([`valid_tenant_name`]).
pub fn tenant_instance_token(executor_token_key: &str, tenant: &str) -> String {
    crate::hosting_backend::instance_token::mint_instance_token(executor_token_key, tenant)
        .expect("a tenant name is a valid instance name")
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Phase {
    Stopped,
    Running,
    Restarting,
    Limited,
    Failed,
    Drained,
}

impl Phase {
    fn name(self) -> &'static str {
        match self {
            Phase::Stopped => "stopped",
            Phase::Running => "running",
            Phase::Restarting => "restarting",
            Phase::Limited => "limited",
            Phase::Failed => "failed",
            Phase::Drained => "drained",
        }
    }
}

/// What the node keeps of a tenant between runs.
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
struct Persisted {
    epoch: u64,
    /// The epoch the tenant was drained at: it starts here again only at a higher epoch.
    drained_at: Option<u64>,
    last_snapshot: Option<SnapshotRef>,
}

#[derive(Debug, Default, Serialize, Deserialize)]
struct StateFile {
    tenants: BTreeMap<String, Persisted>,
}

const STATE_FILE: &str = "node-state.json";

/// The folder of the data root the executors write their live snapshots to.
const LIVE_DIR: &str = ".live";

/// The node's runtime folder in the data root: the unlock files of running children, mode 0600
/// in a 0700 folder, each removed when its child stops.
pub const RUN_DIR: &str = ".run";

/// What a status reads without waiting for a transition.
struct View {
    phase: Phase,
    reason: Option<String>,
    api_port: Option<u16>,
    pid: Option<u32>,
    restarts: u32,
    /// Where the time of the last start went, and the whole start with a restore if any.
    last_start: Option<(StartTimings, u64)>,
}

struct Running {
    handle: TenantHandle,
    api_port: u16,
    unit: Option<String>,
    started: Instant,
}

struct Inner {
    running: Option<Running>,
    /// Set when the child died and should start again; cleared by a start or a stop.
    restart_wanted: bool,
    /// Why the tenant is `limited` or `failed`.
    stopped: Option<(Phase, String)>,
    /// Early deaths and failed starts in a row.
    failures: u32,
    monitor: Option<JoinHandle<()>>,
}

struct Tenant {
    name: String,
    admin_credential: String,
    inner: Mutex<Inner>,
    view: StdMutex<View>,
    persisted: StdMutex<Persisted>,
    /// Held while a snapshot of the tenant is uploaded, so a stop's snapshot is never
    /// overtaken by an older live one. Taken before `inner`.
    uploading: Mutex<()>,
    /// The time of the live snapshot file last uploaded.
    live_uploaded: StdMutex<Option<std::time::SystemTime>>,
}

pub struct Supervisor {
    cfg: NodeConfig,
    capability: Capability,
    tenants: StdMutex<BTreeMap<String, Arc<Tenant>>>,
    unit_seq: AtomicU64,
    /// The directory's lease, when the node runs in a directory; `None` serves any request.
    fence: Option<Arc<Fence>>,
    reconciler: StdMutex<Option<JoinHandle<()>>>,
    uploader: StdMutex<Option<JoinHandle<()>>>,
}

fn error_text(e: &TenantUnitError) -> String {
    e.to_string()
}

impl Supervisor {
    /// Reads the state file, probes what limits this machine enforces, and starts the reconcile
    /// loop, which starts every tenant of the state file that the node may serve.
    pub async fn new(cfg: NodeConfig) -> Result<Arc<Supervisor>, NodeError> {
        std::fs::create_dir_all(&cfg.data_root)
            .map_err(|e| NodeError::Other(format!("data root: {e}")))?;
        let state: StateFile = match std::fs::read(cfg.data_root.join(STATE_FILE)) {
            Ok(bytes) => serde_json::from_slice(&bytes)
                .map_err(|e| NodeError::Other(format!("{STATE_FILE}: {e}")))?,
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => StateFile::default(),
            Err(e) => return Err(NodeError::Other(format!("{STATE_FILE}: {e}"))),
        };
        let capability = if cfg.limits.is_empty() {
            Capability::none("no limits are configured")
        } else {
            Capability::probe().await
        };
        let fence = cfg.directory.as_ref().map(|d| d.fence.clone());
        let supervisor = Arc::new(Supervisor {
            fence,
            reconciler: StdMutex::new(None),
            uploader: StdMutex::new(None),
            cfg,
            capability,
            tenants: StdMutex::new(BTreeMap::new()),
            unit_seq: AtomicU64::new(0),
        });
        // A crashed node leaves unlock files of children it no longer has.
        let _ = std::fs::remove_dir_all(supervisor.cfg.data_root.join(RUN_DIR));
        for (name, persisted) in state.tenants {
            if valid_tenant_name(&name) {
                let tenant = supervisor.new_tenant(&name, persisted);
                supervisor
                    .tenants
                    .lock()
                    .unwrap()
                    .insert(name, Arc::new(tenant));
            }
        }
        if supervisor.cfg.snapshot_interval_secs > 0 {
            std::fs::create_dir_all(supervisor.cfg.data_root.join(LIVE_DIR))
                .map_err(|e| NodeError::Other(format!("live snapshot folder: {e}")))?;
            let weak = Arc::downgrade(&supervisor);
            *supervisor.uploader.lock().unwrap() =
                Some(tokio::spawn(async move { upload_loop(weak).await }));
        }
        let weak = Arc::downgrade(&supervisor);
        *supervisor.reconciler.lock().unwrap() =
            Some(tokio::spawn(async move { reconcile_loop(weak).await }));
        Ok(supervisor)
    }

    /// What the limits enforce on this machine.
    pub fn capability(&self) -> &Capability {
        &self.capability
    }

    /// The running instances: name, loopback API port and admin credential. The node agent
    /// talks to an executor with it as the operator.
    pub fn endpoints(&self) -> Vec<(String, u16, String)> {
        let tenants: Vec<Arc<Tenant>> = self.tenants.lock().unwrap().values().cloned().collect();
        tenants
            .into_iter()
            .filter_map(|t| {
                let view = t.view.lock().unwrap();
                match (view.phase, view.api_port) {
                    (Phase::Running, Some(port)) => {
                        Some((t.name.clone(), port, t.admin_credential.clone()))
                    }
                    _ => None,
                }
            })
            .collect()
    }

    fn new_tenant(&self, name: &str, persisted: Persisted) -> Tenant {
        let phase = if persisted.drained_at.is_some() {
            Phase::Drained
        } else {
            Phase::Stopped
        };
        Tenant {
            name: name.to_string(),
            admin_credential: self.admin_credential(name),
            inner: Mutex::new(Inner {
                running: None,
                restart_wanted: false,
                stopped: None,
                failures: 0,
                monitor: None,
            }),
            view: StdMutex::new(View {
                phase,
                reason: None,
                api_port: None,
                pid: None,
                restarts: 0,
                last_start: None,
            }),
            persisted: StdMutex::new(persisted),
            uploading: Mutex::new(()),
            live_uploaded: StdMutex::new(None),
        }
    }

    /// The tenant's admin credential, derived from the node's secret: the node alone can
    /// speak to a tenant executor as its operator.
    fn admin_credential(&self, tenant: &str) -> String {
        tenant_admin_credential(&self.cfg.tenant_secret, tenant)
    }

    fn data_path(&self, tenant: &str) -> PathBuf {
        self.cfg.data_root.join(tenant)
    }

    /// Where the executor of `tenant` writes its live snapshot, when the node takes them.
    fn live_path(&self, tenant: &str) -> PathBuf {
        self.cfg
            .data_root
            .join(LIVE_DIR)
            .join(format!("{tenant}.tar.gz"))
    }

    /// Removes the live snapshot of `tenant`: a later run must not upload an older one.
    fn forget_live(&self, tenant: &str) {
        let path = self.live_path(tenant);
        let _ = std::fs::remove_file(crate::perspective_snapshot::live_files_path(&path));
        let _ = std::fs::remove_file(path);
    }

    fn unlock_path(&self, tenant: &str) -> PathBuf {
        self.cfg
            .data_root
            .join(RUN_DIR)
            .join(format!("{tenant}.unlock"))
    }

    /// Writes the passphrase of the instance's agent for its child to read at start: mode 0600
    /// in a 0700 folder, never in argv or the environment, and never logged.
    fn write_unlock_file(&self, tenant: &str) -> std::io::Result<PathBuf> {
        use std::os::unix::fs::{DirBuilderExt, OpenOptionsExt};
        let path = self.unlock_path(tenant);
        std::fs::DirBuilder::new()
            .recursive(true)
            .mode(0o700)
            .create(self.cfg.data_root.join(RUN_DIR))?;
        let mut file = std::fs::OpenOptions::new()
            .write(true)
            .create(true)
            .truncate(true)
            .mode(0o600)
            .open(&path)?;
        file.write_all(instance_unlock_passphrase(&self.cfg.tenant_secret, tenant).as_bytes())?;
        Ok(path)
    }

    /// Removes the unlock file of `tenant`: its child stopped.
    fn forget_unlock(&self, tenant: &str) {
        let _ = std::fs::remove_file(self.unlock_path(tenant));
    }

    fn unit_config(&self, t: &Tenant, launcher: Vec<String>) -> TenantUnitConfig {
        TenantUnitConfig {
            tenant: t.name.clone(),
            data_path: self.data_path(&t.name),
            run_holochain: false,
            hosting_backend_url: self.cfg.hosting_backend_base.clone(),
            snapshot_interval_secs: self.cfg.snapshot_interval_secs,
            live_snapshot: (self.cfg.snapshot_interval_secs > 0).then(|| self.live_path(&t.name)),
            executor_bin: self.cfg.executor_bin.clone(),
            internal_api_token: tenant_instance_token(&self.cfg.executor_token_key, &t.name),
            admin_credential: t.admin_credential.clone(),
            unlock_passphrase_file: None,
            public_origin: self
                .cfg
                .base_domain
                .as_deref()
                .map(|base| super::tenant_public_origin(base, &t.name)),
            launcher,
        }
    }

    fn persist(&self) {
        let tenants = self.tenants.lock().unwrap();
        let state = StateFile {
            tenants: tenants
                .iter()
                .map(|(name, t)| (name.clone(), t.persisted.lock().unwrap().clone()))
                .collect(),
        };
        drop(tenants);
        let write = || -> std::io::Result<()> {
            let tmp = self.cfg.data_root.join(format!("{STATE_FILE}.tmp"));
            std::fs::write(&tmp, serde_json::to_vec_pretty(&state)?)?;
            std::fs::rename(tmp, self.cfg.data_root.join(STATE_FILE))
        };
        if let Err(e) = write() {
            log::error!("node: could not write {STATE_FILE}: {e}");
        }
    }

    /// The tenant of a request, after the epoch check. `create` lets an `Ensure` introduce a
    /// tenant.
    fn admit(&self, tenant: &str, epoch: u64, create: bool) -> Result<Arc<Tenant>, NodeError> {
        if !valid_tenant_name(tenant) {
            return Err(NodeError::BadTenantName(tenant.to_string()));
        }
        let t = {
            let mut tenants = self.tenants.lock().unwrap();
            match tenants.get(tenant) {
                Some(t) => t.clone(),
                None if create => {
                    let t = Arc::new(self.new_tenant(tenant, Persisted::default()));
                    tenants.insert(tenant.to_string(), t.clone());
                    t
                }
                None => return Err(NodeError::UnknownTenant(tenant.to_string())),
            }
        };
        {
            let mut persisted = t.persisted.lock().unwrap();
            if epoch < persisted.epoch {
                return Err(NodeError::StaleEpoch {
                    tenant: tenant.to_string(),
                    held: persisted.epoch,
                    got: epoch,
                });
            }
            persisted.epoch = epoch;
        }
        self.persist();
        Ok(t)
    }

    fn known(&self, tenant: &str) -> Result<Arc<Tenant>, NodeError> {
        if !valid_tenant_name(tenant) {
            return Err(NodeError::BadTenantName(tenant.to_string()));
        }
        self.tenants
            .lock()
            .unwrap()
            .get(tenant)
            .cloned()
            .ok_or_else(|| NodeError::UnknownTenant(tenant.to_string()))
    }

    pub async fn handle(self: &Arc<Self>, request: NodeRequest) -> Result<NodeReply, NodeError> {
        match request {
            NodeRequest::Status => Ok(NodeReply::Status(self.status())),
            NodeRequest::Ensure {
                tenant,
                epoch,
                from,
            } => {
                if let Some(fence) = &self.fence {
                    fence.grant(&tenant)?;
                }
                let t = self.admit(&tenant, epoch, true)?;
                // A higher epoch is a new placement: a tenant drained at a lower one may start.
                {
                    let mut inner = t.inner.lock().await;
                    let cleared = {
                        let mut persisted = t.persisted.lock().unwrap();
                        match persisted.drained_at {
                            Some(at) if epoch > at => {
                                persisted.drained_at = None;
                                true
                            }
                            _ => false,
                        }
                    };
                    if cleared {
                        inner.stopped = None;
                        self.set_view(&t, Phase::Stopped, None, None, None);
                        self.persist();
                    }
                    if inner.running.is_none() {
                        self.receive(&t, from)?;
                    }
                }
                let api_port = self.ensure(&t, true).await?;
                Ok(NodeReply::Ready { api_port })
            }
            NodeRequest::Drain { tenant, epoch } => {
                let t = self.admit(&tenant, epoch, false)?;
                let snapshot = self.stop_tenant(&t, StopReason::Move, true).await?;
                Ok(NodeReply::Drained(snapshot))
            }
            NodeRequest::Release { tenant, epoch } => {
                let t = self.admit(&tenant, epoch, false)?;
                self.release(&t).await?;
                Ok(NodeReply::Released)
            }
        }
    }

    /// What a tenant that is about to start here starts from. With `from`, the snapshot of the
    /// node it comes from: a folder held here is older and is set aside, never deleted. Without,
    /// a tenant with no folder here starts from the newest snapshot the backend holds: a
    /// reference kept from an earlier stay may be old.
    fn receive(&self, t: &Tenant, from: Option<SnapshotRef>) -> Result<(), NodeError> {
        let path = self.data_path(&t.name);
        if let Some(snapshot) = from {
            if path.exists() {
                let epoch = t.persisted.lock().unwrap().epoch;
                let mut aside = self
                    .cfg
                    .data_root
                    .join(format!("{}.replaced-{epoch}", t.name));
                if aside.exists() {
                    aside = self.cfg.data_root.join(format!(
                        "{}.replaced-{epoch}-{}",
                        t.name,
                        self.unit_seq.fetch_add(1, Ordering::Relaxed)
                    ));
                }
                std::fs::rename(&path, &aside).map_err(|e| {
                    NodeError::Other(format!("setting aside the folder of {}: {e}", t.name))
                })?;
            }
            t.persisted.lock().unwrap().last_snapshot = Some(snapshot);
            self.persist();
        } else if !path.join("ad4m_db.sqlite").is_file() {
            let cleared = t.persisted.lock().unwrap().last_snapshot.take().is_some();
            if cleared {
                self.persist();
            }
        }
        Ok(())
    }

    /// Removes the folder of a drained tenant: it answered on its new node.
    async fn release(&self, t: &Arc<Tenant>) -> Result<(), NodeError> {
        let _inner = t.inner.lock().await;
        if t.persisted.lock().unwrap().drained_at.is_none() {
            return Err(NodeError::Other(format!(
                "tenant {} is not drained on this node",
                t.name
            )));
        }
        let path = self.data_path(&t.name);
        tokio::task::spawn_blocking(move || std::fs::remove_dir_all(path))
            .await
            .map_err(|e| NodeError::Other(e.to_string()))?
            .or_else(|e| {
                if e.kind() == std::io::ErrorKind::NotFound {
                    Ok(())
                } else {
                    Err(e)
                }
            })
            .map_err(|e| NodeError::Other(format!("removing the folder of {}: {e}", t.name)))
    }

    /// A tenant executor that starts may hold perspectives that moved to another instance while
    /// it was down: asks the directory and drops them. One restored from a snapshot may lack
    /// shards the directory places on it: those are marked lost. The start does not fail when
    /// this does; the next start tries again.
    async fn reconcile_shards(&self, t: &Arc<Tenant>, api_port: u16, restored: bool) {
        let Some(link) = self.cfg.directory.as_ref() else {
            return;
        };
        let directory = crate::directory::client::DirectoryClient::new(&link.url, &link.token);
        match crate::shard::reconcile::reconcile(
            &directory,
            &t.name,
            api_port,
            &t.admin_credential,
            restored,
        )
        .await
        {
            Ok(done) => {
                if !done.dropped.is_empty() {
                    log::info!(
                        "node: tenant {} dropped {} perspective(s) the directory placed elsewhere: {:?}",
                        t.name,
                        done.dropped.len(),
                        done.dropped
                    );
                }
                if !done.lost.is_empty() {
                    log::warn!(
                        "node: tenant {} was restored without {} shard(s) the directory placed on it, now lost: {:?}",
                        t.name,
                        done.lost.len(),
                        done.lost
                    );
                }
            }
            Err(e) => log::warn!("node: tenant {}: shard reconcile failed: {e}", t.name),
        }
    }

    /// Whether the node may serve `tenant` now: always without a directory, else while the
    /// lease holds and the directory places the tenant here.
    pub fn admits(&self, tenant: &str) -> Result<(), NodeError> {
        match &self.fence {
            Some(fence) => fence.admits(tenant),
            None => Ok(()),
        }
    }

    /// The loopback port a client connection to `tenant` goes to. A tenant the node does not
    /// know, or that is drained, limited, failed or not running now (restarting, or not started
    /// yet) is refused: a connection never starts an executor.
    pub fn connection(&self, tenant: &str) -> Result<u16, NodeError> {
        if let Some(fence) = &self.fence {
            fence.admits(tenant)?;
        }
        let t = self.known(tenant)?;
        let view = t.view.lock().unwrap();
        match (view.phase, view.api_port) {
            (Phase::Running, Some(port)) => Ok(port),
            (Phase::Drained, _) => Err(NodeError::Drained(tenant.to_string())),
            (Phase::Limited, _) => Err(NodeError::Limited {
                tenant: tenant.to_string(),
                reason: view.reason.clone().unwrap_or_default(),
            }),
            (Phase::Failed, _) => Err(NodeError::Failed {
                tenant: tenant.to_string(),
                reason: view.reason.clone().unwrap_or_default(),
            }),
            _ => Err(NodeError::NotRunning(tenant.to_string())),
        }
    }

    fn set_view(
        &self,
        t: &Tenant,
        phase: Phase,
        reason: Option<String>,
        api_port: Option<u16>,
        pid: Option<u32>,
    ) {
        let mut view = t.view.lock().unwrap();
        view.phase = phase;
        view.reason = reason;
        view.api_port = api_port;
        view.pid = pid;
    }

    /// Starts the tenant if it is not running. `explicit` (a request, not a client connection)
    /// also starts a tenant that is `limited` or `failed`.
    async fn ensure(self: &Arc<Self>, t: &Arc<Tenant>, explicit: bool) -> Result<u16, NodeError> {
        let mut inner = t.inner.lock().await;
        if t.persisted.lock().unwrap().drained_at.is_some() {
            return Err(NodeError::Drained(t.name.clone()));
        }
        // A child that died since the monitor looked is not a running tenant.
        if let Some(running) = inner.running.as_mut() {
            match running.handle.try_exited() {
                Ok(Some(status)) => self.on_death(t, &mut inner, status).await,
                _ => return Ok(running.api_port),
            }
        }
        if let Some((phase, reason)) = inner.stopped.clone() {
            if !explicit {
                return Err(match phase {
                    Phase::Limited => NodeError::Limited {
                        tenant: t.name.clone(),
                        reason,
                    },
                    _ => NodeError::Failed {
                        tenant: t.name.clone(),
                        reason,
                    },
                });
            }
            inner.stopped = None;
            inner.failures = 0;
        }
        let port = self.start_locked(t, &mut inner).await?;
        self.spawn_monitor(t, &mut inner);
        Ok(port)
    }

    /// Starts the child on the tenant's folder (or restores it first), under the limits.
    async fn start_locked(
        self: &Arc<Self>,
        t: &Arc<Tenant>,
        inner: &mut Inner,
    ) -> Result<u16, NodeError> {
        let unit = format!(
            "ad4m-tenant-{}-{}-{}",
            t.name,
            std::process::id(),
            self.unit_seq.fetch_add(1, Ordering::Relaxed)
        );
        let launch = limits::launch(&self.cfg.limits, &self.capability, &unit);
        let mut cfg = self.unit_config(t, launch.launcher.clone());
        cfg.unlock_passphrase_file = Some(
            self.write_unlock_file(&t.name)
                .map_err(|e| NodeError::Other(format!("unlock file of {}: {e}", t.name)))?,
        );
        let data_path = cfg.data_path.clone();
        let has_state = data_path.join("ad4m_db.sqlite").is_file();
        let last_snapshot = t.persisted.lock().unwrap().last_snapshot.clone();
        log::info!(
            "node: starting tenant {} ({})",
            t.name,
            if has_state { "start" } else { "restore" }
        );
        let began = Instant::now();
        self.forget_live(&t.name);
        if let Some(dir) = cfg.live_snapshot.as_ref().and_then(|p| p.parent()) {
            let _ = std::fs::create_dir_all(dir);
        }
        let started = if has_state {
            tenant_unit::start(cfg).await
        } else if let Some(snapshot) = last_snapshot {
            tenant_unit::restore(cfg, snapshot).await
        } else {
            match tenant_unit::restore_latest(cfg.clone()).await {
                Err(TenantUnitError::NoSnapshot(_)) => tenant_unit::start(cfg).await,
                other => other,
            }
        };
        // The child is up; its agent must be unlocked before the instance counts as running.
        let started = match started {
            Ok(handle) => {
                let passphrase = instance_unlock_passphrase(&self.cfg.tenant_secret, &t.name);
                match tenant_unit::settle_agent(handle.api_port, &t.admin_credential, &passphrase)
                    .await
                {
                    Ok(()) => {
                        self.reconcile_shards(t, handle.api_port, !has_state).await;
                        Ok(handle)
                    }
                    Err(e) => {
                        if let Err(kill) = tenant_unit::kill(handle).await {
                            log::warn!("node: tenant {}: {kill}", t.name);
                        }
                        Err(e)
                    }
                }
            }
            Err(e) => Err(e),
        };
        match started {
            Ok(handle) => {
                let api_port = handle.api_port;
                let pid = handle.pid;
                t.view.lock().unwrap().last_start =
                    Some((handle.timings, began.elapsed().as_millis() as u64));
                inner.running = Some(Running {
                    handle,
                    api_port,
                    unit: launch.unit,
                    started: Instant::now(),
                });
                inner.restart_wanted = false;
                self.set_view(t, Phase::Running, None, Some(api_port), Some(pid));
                Ok(api_port)
            }
            Err(e) => {
                self.forget_unlock(&t.name);
                let reason = error_text(&e);
                inner.failures += 1;
                if inner.failures >= self.cfg.max_failures {
                    inner.restart_wanted = false;
                    inner.stopped = Some((Phase::Failed, reason.clone()));
                    self.set_view(t, Phase::Failed, Some(reason.clone()), None, None);
                    return Err(NodeError::Failed {
                        tenant: t.name.clone(),
                        reason,
                    });
                }
                let phase = if inner.restart_wanted {
                    Phase::Restarting
                } else {
                    Phase::Stopped
                };
                self.set_view(t, phase, Some(reason.clone()), None, None);
                Err(NodeError::Other(format!(
                    "tenant {} did not start: {reason}",
                    t.name
                )))
            }
        }
    }

    /// The child of a running tenant ended without a stop: a limit or a crash.
    async fn on_death(&self, t: &Arc<Tenant>, inner: &mut Inner, status: std::process::ExitStatus) {
        let Some(running) = inner.running.take() else {
            return;
        };
        self.forget_unlock(&t.name);
        let lived = running.started.elapsed();
        let unit_result = match &running.unit {
            Some(unit) => limits::take_unit_result(unit).await,
            None => None,
        };
        if unit_result.as_deref() == Some("oom-kill") {
            let reason = format!(
                "the executor passed its memory limit ({} MiB) and the kernel killed it",
                self.cfg.limits.memory_mb.unwrap_or(0)
            );
            log::warn!("node: tenant {}: {reason}", t.name);
            inner.restart_wanted = false;
            inner.stopped = Some((Phase::Limited, reason.clone()));
            self.set_view(t, Phase::Limited, Some(reason), None, None);
            return;
        }
        if self.cfg.backoff.is_stable(lived) {
            inner.failures = 0;
        }
        inner.failures += 1;
        let reason = format!("the executor ended with {status} after {lived:.1?}");
        log::warn!("node: tenant {}: {reason}", t.name);
        if inner.failures >= self.cfg.max_failures {
            inner.restart_wanted = false;
            inner.stopped = Some((Phase::Failed, reason.clone()));
            self.set_view(t, Phase::Failed, Some(reason), None, None);
            return;
        }
        inner.restart_wanted = true;
        let mut view = t.view.lock().unwrap();
        view.restarts += 1;
        view.phase = Phase::Restarting;
        view.reason = Some(reason);
        view.api_port = None;
        view.pid = None;
    }

    fn spawn_monitor(self: &Arc<Self>, t: &Arc<Tenant>, inner: &mut Inner) {
        if inner.monitor.is_some() {
            return;
        }
        let weak = Arc::downgrade(self);
        let t = t.clone();
        inner.monitor = Some(tokio::spawn(async move {
            monitor_loop(weak, t).await;
        }));
    }

    /// Stops the tenant, snapshots it and returns the reference. `drain` also refuses the
    /// tenant from now on; its folder stays until [`Self::release`].
    async fn stop_tenant(
        self: &Arc<Self>,
        t: &Arc<Tenant>,
        reason: StopReason,
        drain: bool,
    ) -> Result<SnapshotRef, NodeError> {
        let _uploading = t.uploading.lock().await;
        let mut inner = t.inner.lock().await;
        let drained = t.persisted.lock().unwrap().drained_at.is_some();
        if drained {
            // Draining twice answers with the snapshot the first one made.
            return match (drain, t.persisted.lock().unwrap().last_snapshot.clone()) {
                (true, Some(snapshot)) => Ok(snapshot),
                _ => Err(NodeError::Drained(t.name.clone())),
            };
        }
        inner.restart_wanted = false;
        let snapshot = match inner.running.take() {
            Some(running) => {
                let unit = running.unit.clone();
                let stopped = tenant_unit::stop(running.handle, reason).await;
                self.forget_unlock(&t.name);
                if let Some(unit) = unit {
                    limits::take_unit_result(&unit).await;
                }
                stopped.map_err(|e| {
                    self.set_view(t, Phase::Stopped, Some(error_text(&e)), None, None);
                    NodeError::Other(format!("stopping tenant {}: {e}", t.name))
                })?
            }
            None => {
                // Already stopped (not started yet, limited, failed): the folder is still the truth.
                let data_path = self.data_path(&t.name);
                if !data_path.join("ad4m_db.sqlite").is_file() {
                    let known = t.persisted.lock().unwrap().last_snapshot.clone();
                    match known {
                        Some(snapshot) => snapshot,
                        None => {
                            return Err(NodeError::Other(format!(
                                "tenant {} has no data on this node",
                                t.name
                            )))
                        }
                    }
                } else {
                    tenant_unit::snapshot_stopped_folder(&self.unit_config(t, Vec::new()))
                        .await
                        .map_err(|e| NodeError::Other(format!("snapshot of {}: {e}", t.name)))?
                }
            }
        };
        inner.stopped = None;
        inner.failures = 0;
        if let Some(monitor) = inner.monitor.take() {
            monitor.abort();
        }
        self.forget_live(&t.name);
        {
            let mut persisted = t.persisted.lock().unwrap();
            persisted.last_snapshot = Some(snapshot.clone());
            if drain {
                persisted.drained_at = Some(persisted.epoch);
            }
        }
        if drain {
            self.set_view(t, Phase::Drained, None, None, None);
        } else {
            self.set_view(t, Phase::Stopped, None, None, None);
        }
        self.persist();
        Ok(snapshot)
    }

    /// Starts every tenant that should run and does not: after a node restart, or when a lease
    /// that lapsed came back. The monitor starts it, with backoff. A tenant that is drained,
    /// limited, failed, restarting or running is left alone, as is one the fence does not admit.
    async fn resume_stopped(self: &Arc<Self>) {
        let tenants: Vec<Arc<Tenant>> = self.tenants.lock().unwrap().values().cloned().collect();
        for t in tenants {
            if t.view.lock().unwrap().phase != Phase::Stopped || self.admits(&t.name).is_err() {
                continue;
            }
            let mut inner = t.inner.lock().await;
            let drained = t.persisted.lock().unwrap().drained_at.is_some();
            if drained
                || inner.running.is_some()
                || inner.stopped.is_some()
                || t.view.lock().unwrap().phase != Phase::Stopped
            {
                continue;
            }
            inner.restart_wanted = true;
            self.set_view(&t, Phase::Restarting, None, None, None);
            self.spawn_monitor(&t, &mut inner);
        }
    }

    /// The node's numbers and every tenant's phase.
    pub fn status(&self) -> NodeStatus {
        let tenants: Vec<Arc<Tenant>> = self.tenants.lock().unwrap().values().cloned().collect();
        let mut running = 0u32;
        let mut stopped = 0u32;
        let mut rows = Vec::new();
        for t in tenants {
            let view = t.view.lock().unwrap();
            match view.phase {
                Phase::Running => running += 1,
                Phase::Drained => {}
                _ => stopped += 1,
            }
            rows.push(TenantStatus {
                tenant: t.name.clone(),
                epoch: t.persisted.lock().unwrap().epoch,
                phase: view.phase.name().to_string(),
                reason: view.reason.clone(),
                api_port: view.api_port,
                pid: view.pid,
                rss_kb: view.pid.and_then(limits::rss_kb),
                restarts: view.restarts,
                last_start: view.last_start.map(|(timings, _)| timings),
                last_start_ms: view.last_start.map(|(_, total)| total),
            });
        }
        let mut system = sysinfo::System::new();
        system.refresh_memory();
        let disks = sysinfo::Disks::new_with_refreshed_list();
        let root = std::fs::canonicalize(&self.cfg.data_root)
            .unwrap_or_else(|_| self.cfg.data_root.clone());
        let disk_free = disks
            .list()
            .iter()
            .filter(|d| root.starts_with(d.mount_point()))
            .max_by_key(|d| d.mount_point().as_os_str().len())
            .map(|d| d.available_space())
            .unwrap_or(0);
        NodeStatus {
            memory_free_mb: (system.available_memory() / (1024 * 1024)).min(u32::MAX as u64) as u32,
            running,
            stopped,
            disk_free_mb: disk_free / (1024 * 1024),
            limits: self.enforcement(),
            tenants: rows,
        }
    }

    /// Uploads the live snapshot of each running tenant that wrote a new one, while the node
    /// still owns the tenant: the upload is the tenant's snapshot for a failover. The upload
    /// holds `uploading`, not the tenant's lock, so clients are not kept waiting for it.
    async fn upload_live(self: &Arc<Self>) {
        let tenants: Vec<Arc<Tenant>> = self.tenants.lock().unwrap().values().cloned().collect();
        for t in tenants {
            let path = self.live_path(&t.name);
            let Ok(modified) = std::fs::metadata(&path).and_then(|m| m.modified()) else {
                continue;
            };
            if *t.live_uploaded.lock().unwrap() == Some(modified) {
                continue;
            }
            let _uploading = t.uploading.lock().await;
            {
                let Ok(inner) = t.inner.try_lock() else {
                    continue;
                };
                let drained = t.persisted.lock().unwrap().drained_at.is_some();
                let admitted = self
                    .fence
                    .as_ref()
                    .is_none_or(|f| f.admits(&t.name).is_ok());
                if inner.running.is_none() || drained || !admitted {
                    continue;
                }
            }
            let cfg = self.unit_config(&t, Vec::new());
            let began = Instant::now();
            match tenant_unit::upload_live_snapshot(&cfg, &path).await {
                Ok(snapshot) => {
                    log::info!(
                        "node: tenant {} live snapshot uploaded ({} bytes, {:?})",
                        t.name,
                        snapshot.bytes,
                        began.elapsed()
                    );
                    t.persisted.lock().unwrap().last_snapshot = Some(snapshot);
                    *t.live_uploaded.lock().unwrap() = Some(modified);
                    self.persist();
                }
                Err(e) => log::warn!("node: tenant {} live snapshot: {e}", t.name),
            }
        }
    }

    /// Stops what the fence does not admit, without a snapshot: another node may hold the
    /// tenant's newer data, and an upload from here would overwrite it. While the lease is over
    /// every running tenant stops and keeps its folder (the lease may come back with the tenant
    /// still this node's). A tenant the directory places elsewhere is dropped: marked drained
    /// at its epoch and its folder removed, as a `drain` does after its snapshot.
    async fn enforce_fence(self: &Arc<Self>) {
        let Some(fence) = &self.fence else {
            return;
        };
        let tenants: Vec<Arc<Tenant>> = self.tenants.lock().unwrap().values().cloned().collect();
        let lapsed = fence.lapsed();
        let held: Vec<&str> = tenants
            .iter()
            .filter(|t| t.persisted.lock().unwrap().drained_at.is_none())
            .map(|t| t.name.as_str())
            .collect();
        let dropped = fence.not_owned(held.into_iter());
        for t in tenants {
            let drop_it = dropped.contains(&t.name);
            if lapsed || drop_it {
                self.fence_tenant(&t, drop_it).await;
            }
        }
    }

    async fn fence_tenant(self: &Arc<Self>, t: &Arc<Tenant>, drop_data: bool) {
        let mut inner = t.inner.lock().await;
        inner.restart_wanted = false;
        if let Some(monitor) = inner.monitor.take() {
            monitor.abort();
        }
        if let Some(running) = inner.running.take() {
            let unit = running.unit.clone();
            if let Err(e) = tenant_unit::kill(running.handle).await {
                log::warn!("node: fencing tenant {}: {e}", t.name);
            }
            self.forget_unlock(&t.name);
            if let Some(unit) = unit {
                limits::take_unit_result(&unit).await;
            }
            log::warn!("node: tenant {} stopped by the fence", t.name);
            self.set_view(
                t,
                Phase::Stopped,
                Some("fenced: the node holds no lease for it".into()),
                None,
                None,
            );
        }
        if drop_data {
            let drained = {
                let mut persisted = t.persisted.lock().unwrap();
                if persisted.drained_at.is_none() {
                    persisted.drained_at = Some(persisted.epoch);
                    true
                } else {
                    false
                }
            };
            if drained {
                let path = self.data_path(&t.name);
                let _ = tokio::task::spawn_blocking(move || std::fs::remove_dir_all(path)).await;
                inner.stopped = None;
                self.set_view(t, Phase::Drained, None, None, None);
                self.persist();
                log::warn!(
                    "node: tenant {} dropped: the directory placed it elsewhere",
                    t.name
                );
            }
        }
    }

    /// What the configured limits enforce here, with the reason for each that is not enforced.
    pub fn enforcement(&self) -> Enforcement {
        limits::launch(&self.cfg.limits, &self.capability, "report").enforcement
    }

    /// Stops the reconcile loop and every running tenant, each with a snapshot.
    pub async fn shutdown(self: &Arc<Self>) {
        if let Some(reconciler) = self.reconciler.lock().unwrap().take() {
            reconciler.abort();
        }
        if let Some(uploader) = self.uploader.lock().unwrap().take() {
            uploader.abort();
        }
        let tenants: Vec<Arc<Tenant>> = self.tenants.lock().unwrap().values().cloned().collect();
        let stops = tenants.iter().map(|t| async move {
            if let Err(e) = self.stop_tenant(t, StopReason::Shutdown, false).await {
                log::warn!("node: stopping tenant {} at shutdown: {e}", t.name);
            }
        });
        futures::future::join_all(stops).await;
    }
}

/// How often the fence is looked at: a lease that lapsed stops its tenants within this.
const FENCE_POLL: Duration = Duration::from_millis(100);

/// How often the live snapshot files are looked at.
const UPLOAD_POLL: Duration = Duration::from_millis(500);

async fn upload_loop(weak: Weak<Supervisor>) {
    loop {
        let Some(supervisor) = weak.upgrade() else {
            return;
        };
        supervisor.upload_live().await;
        drop(supervisor);
        tokio::time::sleep(UPLOAD_POLL).await;
    }
}

async fn reconcile_loop(weak: Weak<Supervisor>) {
    loop {
        let Some(supervisor) = weak.upgrade() else {
            return;
        };
        supervisor.enforce_fence().await;
        supervisor.resume_stopped().await;
        drop(supervisor);
        tokio::time::sleep(FENCE_POLL).await;
    }
}

async fn monitor_loop(weak: Weak<Supervisor>, t: Arc<Tenant>) {
    loop {
        tokio::time::sleep(MONITOR_POLL).await;
        let Some(supervisor) = weak.upgrade() else {
            return;
        };
        let delay = {
            let mut inner = t.inner.lock().await;
            if let Some(running) = inner.running.as_mut() {
                match running.handle.try_exited() {
                    Ok(Some(status)) => supervisor.on_death(&t, &mut inner, status).await,
                    _ => continue,
                }
            }
            if !inner.restart_wanted {
                inner.monitor = None;
                return;
            }
            supervisor.cfg.backoff.delay(inner.failures)
        };
        tokio::time::sleep(delay).await;
        let mut inner = t.inner.lock().await;
        if inner.running.is_none() && inner.restart_wanted {
            // A failed start counts itself and leaves `restart_wanted` for the next round.
            let _ = supervisor.start_locked(&t, &mut inner).await;
        }
        if inner.running.is_none() && !inner.restart_wanted {
            inner.monitor = None;
            return;
        }
    }
}
