//! The supervisor: one entry per tenant, and the transitions between its phases.
//!
//! ```text
//!   suspended --ensure--> running --suspend/idle--> suspended
//!                            |  \--drain--> drained
//!                            |--dies--> restarting --(backoff)--> running
//!                            |--oom-kill--> limited        (an explicit ensure starts it again)
//!                            `--too many early deaths--> failed
//! ```
//!
//! A tenant's transitions run under its own lock, so a wake, a suspend and a restart never
//! overlap, and another tenant is never waited on. A monitor task per running tenant polls the
//! child ([`TenantHandle::try_exited`]); a death it finds is classified by what systemd
//! recorded of the tenant's scope (`oom-kill` is a limit, anything else a crash).

use super::fence::Fence;
use super::idle::{read_triggers, Activity, ConnectionGuard};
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

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Phase {
    Suspended,
    Running,
    Restarting,
    Limited,
    Failed,
    Drained,
}

impl Phase {
    fn name(self) -> &'static str {
        match self {
            Phase::Suspended => "suspended",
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
    activity: Arc<Activity>,
    inner: Mutex<Inner>,
    view: StdMutex<View>,
    persisted: StdMutex<Persisted>,
    /// A tenant with triggers is asked again no sooner than this.
    trigger_hold_until: StdMutex<Option<Instant>>,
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
    http: reqwest::Client,
    unit_seq: AtomicU64,
    sweeper: StdMutex<Option<JoinHandle<()>>>,
    /// The directory's lease, when the node runs in a directory; `None` serves any request.
    fence: Option<Arc<Fence>>,
    fencer: StdMutex<Option<JoinHandle<()>>>,
    uploader: StdMutex<Option<JoinHandle<()>>>,
}

fn error_text(e: &TenantUnitError) -> String {
    e.to_string()
}

impl Supervisor {
    /// Reads the state file, probes what limits this machine enforces, and starts the idle
    /// sweep. No tenant starts until it is asked for.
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
            fencer: StdMutex::new(None),
            uploader: StdMutex::new(None),
            cfg,
            capability,
            tenants: StdMutex::new(BTreeMap::new()),
            http: reqwest::Client::new(),
            unit_seq: AtomicU64::new(0),
            sweeper: StdMutex::new(None),
        });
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
        let weak = Arc::downgrade(&supervisor);
        let sweeper = tokio::spawn(async move { sweep_loop(weak).await });
        *supervisor.sweeper.lock().unwrap() = Some(sweeper);
        if supervisor.cfg.snapshot_interval_secs > 0 {
            std::fs::create_dir_all(supervisor.cfg.data_root.join(LIVE_DIR))
                .map_err(|e| NodeError::Other(format!("live snapshot folder: {e}")))?;
            let weak = Arc::downgrade(&supervisor);
            *supervisor.uploader.lock().unwrap() =
                Some(tokio::spawn(async move { upload_loop(weak).await }));
        }
        if supervisor.fence.is_some() {
            let weak = Arc::downgrade(&supervisor);
            *supervisor.fencer.lock().unwrap() =
                Some(tokio::spawn(async move { fence_loop(weak).await }));
        }
        Ok(supervisor)
    }

    /// What the limits enforce on this machine.
    pub fn capability(&self) -> &Capability {
        &self.capability
    }

    fn new_tenant(&self, name: &str, persisted: Persisted) -> Tenant {
        let phase = if persisted.drained_at.is_some() {
            Phase::Drained
        } else {
            Phase::Suspended
        };
        Tenant {
            name: name.to_string(),
            admin_credential: self.admin_credential(name),
            activity: Activity::new(),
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
            trigger_hold_until: StdMutex::new(None),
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

    fn unit_config(&self, t: &Tenant, launcher: Vec<String>) -> TenantUnitConfig {
        TenantUnitConfig {
            tenant: t.name.clone(),
            data_path: self.data_path(&t.name),
            run_holochain: false,
            hosting_backend_url: format!("{}/t/{}", self.cfg.hosting_backend_base, t.name),
            snapshot_interval_secs: self.cfg.snapshot_interval_secs,
            live_snapshot: (self.cfg.snapshot_interval_secs > 0).then(|| self.live_path(&t.name)),
            executor_bin: self.cfg.executor_bin.clone(),
            internal_api_token: self.cfg.internal_api_token.clone(),
            admin_credential: t.admin_credential.clone(),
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
                        self.set_view(&t, Phase::Suspended, None, None, None);
                        self.persist();
                    }
                    if inner.running.is_none() {
                        self.receive(&t, from)?;
                    }
                }
                let api_port = self.ensure(&t, true).await?;
                Ok(NodeReply::Ready { api_port })
            }
            NodeRequest::Suspend { tenant, epoch } => {
                let t = self.admit(&tenant, epoch, false)?;
                let snapshot = self.stop_tenant(&t, StopReason::Idle, None, false).await?;
                Ok(NodeReply::Suspended(snapshot.ok_or_else(|| {
                    NodeError::Other("the tenant was active again".into())
                })?))
            }
            NodeRequest::Drain { tenant, epoch } => {
                let t = self.admit(&tenant, epoch, false)?;
                let snapshot = self.stop_tenant(&t, StopReason::Move, None, true).await?;
                Ok(NodeReply::Drained(snapshot.ok_or_else(|| {
                    NodeError::Other("the tenant was active again".into())
                })?))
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

    /// Whether the node may serve `tenant` now: always without a directory, else while the
    /// lease holds and the directory places the tenant here.
    pub fn admits(&self, tenant: &str) -> Result<(), NodeError> {
        match &self.fence {
            Some(fence) => fence.admits(tenant),
            None => Ok(()),
        }
    }

    /// A client connection to `tenant`: wakes it if needed and returns its loopback port with a
    /// guard that counts the connection as activity until it drops. A tenant the node does not
    /// know, or that is drained, limited or failed, is refused.
    pub async fn connection(
        self: &Arc<Self>,
        tenant: &str,
    ) -> Result<(u16, ConnectionGuard), NodeError> {
        if let Some(fence) = &self.fence {
            fence.admits(tenant)?;
        }
        let t = self.known(tenant)?;
        // Before the wake: an idle check that runs meanwhile sees the connection.
        let guard = t.activity.open_connection();
        let port = self.ensure(&t, false).await?;
        Ok((port, guard))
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
        let cfg = self.unit_config(t, launch.launcher.clone());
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
                // A tenant just woken is not idle.
                t.activity.touch();
                self.set_view(t, Phase::Running, None, Some(api_port), Some(pid));
                Ok(api_port)
            }
            Err(e) => {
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
                    Phase::Suspended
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

    /// Stops the tenant, snapshots it and returns the reference. With `only_if_idle_for`, a
    /// tenant that was called since is left running and the answer is `None`. `drain` also
    /// refuses the tenant from now on; its folder stays until [`Self::release`].
    async fn stop_tenant(
        self: &Arc<Self>,
        t: &Arc<Tenant>,
        reason: StopReason,
        only_if_idle_for: Option<Duration>,
        drain: bool,
    ) -> Result<Option<SnapshotRef>, NodeError> {
        let _uploading = t.uploading.lock().await;
        let mut inner = t.inner.lock().await;
        let drained = t.persisted.lock().unwrap().drained_at.is_some();
        if drained {
            // Draining twice answers with the snapshot the first one made.
            return match (drain, t.persisted.lock().unwrap().last_snapshot.clone()) {
                (true, Some(snapshot)) => Ok(Some(snapshot)),
                _ => Err(NodeError::Drained(t.name.clone())),
            };
        }
        if let Some(min) = only_if_idle_for {
            if inner.running.is_none() || t.activity.idle_for() < min {
                return Ok(None);
            }
        }
        inner.restart_wanted = false;
        let snapshot = match inner.running.take() {
            Some(running) => {
                let unit = running.unit.clone();
                let stopped = tenant_unit::stop(running.handle, reason).await;
                if let Some(unit) = unit {
                    limits::take_unit_result(&unit).await;
                }
                stopped.map_err(|e| {
                    self.set_view(t, Phase::Suspended, Some(error_text(&e)), None, None);
                    NodeError::Other(format!("stopping tenant {}: {e}", t.name))
                })?
            }
            None => {
                // Already stopped (suspended, limited, failed): the folder is still the truth.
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
            self.set_view(t, Phase::Suspended, None, None, None);
        }
        self.persist();
        Ok(Some(snapshot))
    }

    /// One look at the tenants that are idle: suspends those the policy says to.
    async fn sweep(self: &Arc<Self>) {
        let Some(after) = self.cfg.idle.after() else {
            return;
        };
        let tenants: Vec<Arc<Tenant>> = self.tenants.lock().unwrap().values().cloned().collect();
        for t in tenants {
            let port = {
                let view = t.view.lock().unwrap();
                match (view.phase, view.api_port) {
                    (Phase::Running, Some(port)) => port,
                    _ => continue,
                }
            };
            if t.activity.idle_for() < after {
                continue;
            }
            if self.cfg.idle.checks_triggers() {
                if t.trigger_hold_until
                    .lock()
                    .unwrap()
                    .is_some_and(|until| Instant::now() < until)
                {
                    continue;
                }
                let triggers = read_triggers(&self.http, port, &t.admin_credential).await;
                let keep = match triggers {
                    Ok(triggers) => triggers.any(),
                    Err(e) => {
                        // A tenant that cannot say what it holds is not suspended.
                        log::warn!("node: tenant {}: triggers unreadable: {e}", t.name);
                        true
                    }
                };
                if keep {
                    *t.trigger_hold_until.lock().unwrap() = Some(Instant::now() + after);
                    continue;
                }
            }
            match self
                .stop_tenant(&t, StopReason::Idle, Some(after), false)
                .await
            {
                Ok(Some(_)) => log::info!("node: tenant {} suspended (idle)", t.name),
                Ok(None) => {}
                Err(e) => log::warn!("node: suspending tenant {}: {e}", t.name),
            }
        }
    }

    /// The node's numbers and every tenant's phase.
    pub fn status(&self) -> NodeStatus {
        let tenants: Vec<Arc<Tenant>> = self.tenants.lock().unwrap().values().cloned().collect();
        let mut running = 0u32;
        let mut suspended = 0u32;
        let mut rows = Vec::new();
        for t in tenants {
            let view = t.view.lock().unwrap();
            match view.phase {
                Phase::Running => running += 1,
                Phase::Drained => {}
                _ => suspended += 1,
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
                held_by_triggers: t
                    .trigger_hold_until
                    .lock()
                    .unwrap()
                    .is_some_and(|until| Instant::now() < until),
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
            suspended,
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
            if let Some(unit) = unit {
                limits::take_unit_result(&unit).await;
            }
            log::warn!("node: tenant {} stopped by the fence", t.name);
            self.set_view(
                t,
                Phase::Suspended,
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

    /// Stops the idle sweep and every running tenant, each with a snapshot.
    pub async fn shutdown(self: &Arc<Self>) {
        if let Some(sweeper) = self.sweeper.lock().unwrap().take() {
            sweeper.abort();
        }
        if let Some(fencer) = self.fencer.lock().unwrap().take() {
            fencer.abort();
        }
        if let Some(uploader) = self.uploader.lock().unwrap().take() {
            uploader.abort();
        }
        let tenants: Vec<Arc<Tenant>> = self.tenants.lock().unwrap().values().cloned().collect();
        let stops = tenants.iter().map(|t| async move {
            if let Err(e) = self.stop_tenant(t, StopReason::Shutdown, None, false).await {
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

async fn fence_loop(weak: Weak<Supervisor>) {
    loop {
        let Some(supervisor) = weak.upgrade() else {
            return;
        };
        supervisor.enforce_fence().await;
        drop(supervisor);
        tokio::time::sleep(FENCE_POLL).await;
    }
}

async fn sweep_loop(weak: Weak<Supervisor>) {
    loop {
        let Some(supervisor) = weak.upgrade() else {
            return;
        };
        let interval = supervisor.cfg.sweep_interval;
        supervisor.sweep().await;
        drop(supervisor);
        tokio::time::sleep(interval).await;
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
