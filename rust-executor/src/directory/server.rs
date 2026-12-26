//! The directory process: its socket, its placements and its failover.
//!
//! A tenant's placement changes only under that tenant's lock, one change at a time, so two
//! callers that activate one tenant get one placement. The lock is held while the node starts
//! the executor: a second caller waits and then finds the tenant running.
//!
//! A node's tenants move only after its lease ran out. By then the node's own lease is over
//! too (it counts from sending, the directory from receiving), so the node has stopped serving
//! them ([`crate::node::fence`]) and the new node is the only one that serves.

use super::lease::Leases;
use super::node_client::NodeClient;
use super::placer;
use super::store::{DirectoryStore, TenantRecord};
use super::{
    DirectoryReply, DirectoryRequest, TenantNeed, TenantPlacement as State, TenantRecordView,
};
use crate::node::{valid_tenant_name, NodeStatus};
use crate::svc_kit::{Caller, CallerProof};
use axum::extract::State as AxumState;
use axum::http::{header, HeaderMap, StatusCode};
use axum::routing::post;
use axum::{Json, Router};
use serde::Serialize;
use std::collections::HashMap;
use std::net::SocketAddr;
use std::sync::Arc;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};
use tokio::sync::Mutex as AsyncMutex;

/// Where the time of a failover went. Times are unix milliseconds. The lease expired at
/// `lease_expired`, the directory saw it at `detected`, had chosen the node and stored the
/// placement at `placed`, and the node's executor was ready at `ready`.
#[derive(Debug, Clone, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct FailoverEvent {
    pub tenant: String,
    pub from: String,
    pub to: String,
    pub epoch: u64,
    pub lease_expired: u64,
    pub detected: u64,
    pub placed: u64,
    pub ready: u64,
}

/// What a directory runs with. No `Debug`: it holds credentials.
#[derive(Clone)]
pub struct DirectoryConfig {
    pub db_path: String,
    pub listen: SocketAddr,
    /// How long a lease lasts from a heartbeat.
    pub lease: Duration,
    pub proof: CallerProof,
    /// The control token of the nodes, to call their `ensure`.
    pub node_control_token: String,
    /// How often leases are looked at.
    pub tick: Duration,
    /// How long a node may take to start a tenant.
    pub ensure_deadline_ms: u32,
    /// How long a move may take from its begin to its finish. A move that takes longer is
    /// abandoned and the tenant runs on its node again ([`super::mover`]).
    pub move_deadline: Duration,
    /// Called for every failover that placed a tenant.
    pub on_failover: Arc<dyn Fn(&FailoverEvent) + Send + Sync>,
}

pub struct Directory {
    pub(super) cfg: DirectoryConfig,
    pub(super) store: DirectoryStore,
    pub(super) leases: Leases,
    pub(super) nodes: NodeClient,
    locks: std::sync::Mutex<HashMap<String, Arc<AsyncMutex<()>>>>,
    /// When each move that is under way began, by tenant.
    pub(super) moves: std::sync::Mutex<HashMap<String, Instant>>,
}

/// A running directory.
pub struct DirectoryServer {
    pub directory: Arc<Directory>,
    pub addr: SocketAddr,
    tasks: Vec<tokio::task::JoinHandle<()>>,
}

impl DirectoryServer {
    pub async fn start(cfg: DirectoryConfig) -> Result<DirectoryServer, String> {
        let directory = Arc::new(Directory::open(cfg.clone())?);
        let listener = tokio::net::TcpListener::bind(cfg.listen)
            .await
            .map_err(|e| format!("directory socket: {e}"))?;
        let addr = listener.local_addr().map_err(|e| e.to_string())?;
        let router = Router::new()
            .route("/directory", post(directory_request))
            .with_state(directory.clone());
        let serve = tokio::spawn(async move {
            if let Err(e) = axum::serve(listener, router).await {
                log::error!("directory socket ended: {e}");
            }
        });
        let weak = Arc::downgrade(&directory);
        let tick = tokio::spawn(async move { tick_loop(weak).await });
        Ok(DirectoryServer {
            directory,
            addr,
            tasks: vec![serve, tick],
        })
    }

    pub fn stop(self) {
        for task in &self.tasks {
            task.abort();
        }
    }
}

fn now_unix_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0)
}

/// The unix time of `then`, an instant of this process.
fn unix_ms_of(then: Instant) -> u64 {
    let now = Instant::now();
    if then <= now {
        now_unix_ms().saturating_sub(now.duration_since(then).as_millis() as u64)
    } else {
        now_unix_ms() + then.duration_since(now).as_millis() as u64
    }
}

impl Directory {
    pub fn open(cfg: DirectoryConfig) -> Result<Directory, String> {
        let store = DirectoryStore::open(&cfg.db_path)?;
        let leases = Leases::new(cfg.lease);
        // The nodes the directory knew each get one lease time to heartbeat.
        for (node, url) in store.nodes()? {
            leases.assume(&node, &url);
        }
        // A move that was under way when the directory stopped gets one deadline from now.
        let moves = store
            .tenants()?
            .into_iter()
            .filter(|r| r.state == State::Moving)
            .map(|r| (r.tenant, Instant::now()))
            .collect();
        Ok(Directory {
            moves: std::sync::Mutex::new(moves),
            nodes: NodeClient::new(&cfg.node_control_token),
            locks: std::sync::Mutex::new(HashMap::new()),
            cfg,
            store,
            leases,
        })
    }

    pub(super) fn lock_of(&self, tenant: &str) -> Arc<AsyncMutex<()>> {
        self.locks
            .lock()
            .unwrap()
            .entry(tenant.to_string())
            .or_default()
            .clone()
    }

    pub(super) fn refused(text: impl Into<String>) -> DirectoryReply {
        DirectoryReply::Refused(text.into())
    }

    /// Answers `request`; a placement that names a node also names the node's proxy.
    pub async fn handle(self: &Arc<Self>, request: DirectoryRequest) -> DirectoryReply {
        match self.handle_request(request).await {
            DirectoryReply::Placement(view) => DirectoryReply::Placement(self.with_proxy(view)),
            DirectoryReply::Placed(view) => DirectoryReply::Placed(self.with_proxy(view)),
            DirectoryReply::Moved(mut report) => {
                report.placement = self.with_proxy(report.placement);
                DirectoryReply::Moved(report)
            }
            other => other,
        }
    }

    fn with_proxy(&self, mut view: TenantRecordView) -> TenantRecordView {
        view.proxy_url = view.node.as_deref().and_then(|n| self.leases.proxy_url(n));
        view
    }

    async fn handle_request(self: &Arc<Self>, request: DirectoryRequest) -> DirectoryReply {
        match request {
            DirectoryRequest::Resolve { tenant } => self.resolve(&tenant),
            DirectoryRequest::Register { tenant, need } => self.register(&tenant, need).await,
            DirectoryRequest::Activate { tenant } => self.activate(&tenant).await,
            DirectoryRequest::BeginMove { tenant, to } => self.begin_move(&tenant, to).await,
            DirectoryRequest::FinishMove {
                tenant,
                epoch,
                data_version,
            } => self.finish_move(&tenant, epoch, data_version).await,
            DirectoryRequest::MoveTenant { tenant, to } => self.move_tenant(&tenant, to).await,
            DirectoryRequest::Hold { tenant } => self.hold(&tenant).await,
            DirectoryRequest::Release { tenant } => self.release_hold(&tenant).await,
            DirectoryRequest::NodeHeartbeat {
                node,
                control_url,
                proxy_url,
                status,
            } => self.heartbeat(&node, &control_url, &proxy_url, &status),
            DirectoryRequest::NodeLeaving { node } => self.leaving(&node),
            shard => self.handle_shard(shard),
        }
    }

    fn resolve(&self, tenant: &str) -> DirectoryReply {
        if !valid_tenant_name(tenant) {
            return Self::refused(format!("{tenant:?} is not a tenant name"));
        }
        match self.store.tenant(tenant) {
            Err(e) => Self::refused(e),
            Ok(None) => DirectoryReply::NotFound,
            Ok(Some(rec)) => {
                let mut view = rec.view();
                let lost = rec
                    .node
                    .as_deref()
                    .is_some_and(|node| !self.leases.is_live(node));
                if lost && matches!(rec.state, State::Running | State::Starting | State::Moving) {
                    view.node = None;
                    view.state = State::FailedOver;
                }
                DirectoryReply::Placement(view)
            }
        }
    }

    /// Chooses a node, stores the placement at the next epoch and has the node run the
    /// tenant. The caller holds the tenant's lock. On failure the record goes back to
    /// `fallback` with no node (its epoch stays raised) and the text says why.
    pub(super) async fn place_and_ensure(
        &self,
        mut rec: TenantRecord,
        fallback: State,
    ) -> Result<(TenantRecord, u64, u64), String> {
        let candidates = self.leases.candidates(None);
        let node = placer::pick(&candidates, &rec.need).ok_or_else(|| {
            format!(
                "no node has {} MiB free for tenant {}",
                rec.need.memory_mb, rec.tenant
            )
        })?;
        let url = self
            .leases
            .control_url(&node)
            .ok_or_else(|| format!("node {node} has no control address"))?;
        self.leases.reserve(&node, rec.need.memory_mb);
        rec.epoch += 1;
        rec.node = Some(node.clone());
        rec.moving_to = None;
        rec.state = State::Starting;
        if let Err(e) = self.store.put(&rec) {
            self.leases.release(&node, rec.need.memory_mb);
            return Err(e);
        }
        let placed = now_unix_ms();
        match self
            .nodes
            .ensure(&url, &rec.tenant, rec.epoch, self.cfg.ensure_deadline_ms)
            .await
        {
            Ok(_) => {
                rec.state = State::Running;
                self.store.put(&rec)?;
                Ok((rec, placed, now_unix_ms()))
            }
            Err(e) => {
                self.leases.release(&node, rec.need.memory_mb);
                rec.node = None;
                rec.state = fallback;
                let _ = self.store.put(&rec);
                Err(format!("node {node} did not start {}: {e}", rec.tenant))
            }
        }
    }

    /// Creates the instance if the directory does not know it, then activates it. An instance
    /// the directory knows keeps the need it was registered with.
    async fn register(self: &Arc<Self>, tenant: &str, need: TenantNeed) -> DirectoryReply {
        if !valid_tenant_name(tenant) {
            return Self::refused(format!("{tenant:?} is not a tenant name"));
        }
        let lock = self.lock_of(tenant);
        let _held = lock.lock().await;
        let rec = match self.store.tenant(tenant) {
            Ok(Some(rec)) => rec,
            Ok(None) => TenantRecord::new(tenant, need),
            Err(e) => return Self::refused(e),
        };
        self.activate_locked(rec).await
    }

    /// Places the instance if it is not placed and has its node run it. Only an instance the
    /// directory knows: an unknown one is `NotFound` and nothing is placed.
    async fn activate(self: &Arc<Self>, tenant: &str) -> DirectoryReply {
        if !valid_tenant_name(tenant) {
            return Self::refused(format!("{tenant:?} is not a tenant name"));
        }
        let lock = self.lock_of(tenant);
        let _held = lock.lock().await;
        match self.store.tenant(tenant) {
            Ok(Some(rec)) => self.activate_locked(rec).await,
            Ok(None) => DirectoryReply::NotFound,
            Err(e) => Self::refused(e),
        }
    }

    /// [`Self::activate`] for a caller that holds the tenant's lock.
    pub(super) async fn activate_locked(self: &Arc<Self>, mut rec: TenantRecord) -> DirectoryReply {
        let tenant = rec.tenant.clone();
        let tenant = tenant.as_str();
        let node_live = rec
            .node
            .as_deref()
            .is_some_and(|node| self.leases.is_live(node));
        match rec.state {
            State::Moving => Self::refused(format!("tenant {tenant} is moving")),
            State::Running | State::Starting if node_live => {
                // Placed on a live node: have it run the tenant at the epoch it holds.
                let node = rec.node.clone().expect("a running tenant has a node");
                let url = self
                    .leases
                    .control_url(&node)
                    .expect("a live node has a lease");
                match self
                    .nodes
                    .ensure(&url, tenant, rec.epoch, self.cfg.ensure_deadline_ms)
                    .await
                {
                    Ok(_) => {
                        rec.state = State::Running;
                        match self.store.put(&rec) {
                            Ok(()) => DirectoryReply::Placed(rec.view()),
                            Err(e) => Self::refused(e),
                        }
                    }
                    Err(e) => Self::refused(format!("node {node} did not start {tenant}: {e}")),
                }
            }
            _ => {
                let fallback = if rec.state == State::FailedOver {
                    State::FailedOver
                } else {
                    State::Unplaced
                };
                match self.place_and_ensure(rec, fallback).await {
                    Ok((rec, _, _)) => DirectoryReply::Placed(rec.view()),
                    Err(e) => Self::refused(e),
                }
            }
        }
    }

    async fn begin_move(self: &Arc<Self>, tenant: &str, to: Option<String>) -> DirectoryReply {
        let lock = self.lock_of(tenant);
        let _held = lock.lock().await;
        self.begin_move_locked(tenant, to)
    }

    /// [`Self::begin_move`] for a caller that holds the tenant's lock.
    pub(super) fn begin_move_locked(&self, tenant: &str, to: Option<String>) -> DirectoryReply {
        let mut rec = match self.store.tenant(tenant) {
            Ok(Some(rec)) => rec,
            Ok(None) => return Self::refused(format!("tenant {tenant} is not placed")),
            Err(e) => return Self::refused(e),
        };
        let Some(from) = rec.node.clone() else {
            return Self::refused(format!("tenant {tenant} is not placed"));
        };
        if !matches!(rec.state, State::Running | State::Starting) || !self.leases.is_live(&from) {
            return Self::refused(format!(
                "tenant {tenant} is {} and cannot begin a move",
                rec.state.as_str()
            ));
        }
        let candidates = self.leases.candidates(Some(&from));
        let target = match to {
            Some(to) if to == from => return Self::refused("the tenant is on that node already"),
            Some(to) => {
                let only: Vec<_> = candidates.into_iter().filter(|c| c.node == to).collect();
                placer::pick(&only, &rec.need)
                    .ok_or_else(|| format!("node {to} has no lease or no room for {tenant}"))
            }
            None => placer::pick(&candidates, &rec.need)
                .ok_or_else(|| format!("no other node has room for {tenant}")),
        };
        let target = match target {
            Ok(target) => target,
            Err(e) => return Self::refused(e),
        };
        rec.epoch += 1;
        rec.state = State::Moving;
        rec.moving_to = Some(target.clone());
        if let Err(e) = self.store.put(&rec) {
            return Self::refused(e);
        }
        self.moves
            .lock()
            .unwrap()
            .insert(tenant.to_string(), Instant::now());
        let mut view = rec.view();
        view.node = Some(target);
        DirectoryReply::Placed(view)
    }

    async fn finish_move(
        self: &Arc<Self>,
        tenant: &str,
        epoch: u64,
        data_version: u64,
    ) -> DirectoryReply {
        let lock = self.lock_of(tenant);
        let _held = lock.lock().await;
        self.finish_move_locked(tenant, epoch, data_version)
    }

    /// [`Self::finish_move`] for a caller that holds the tenant's lock.
    pub(super) fn finish_move_locked(
        &self,
        tenant: &str,
        epoch: u64,
        data_version: u64,
    ) -> DirectoryReply {
        let mut rec = match self.store.tenant(tenant) {
            Ok(Some(rec)) => rec,
            Ok(None) => return Self::refused(format!("tenant {tenant} is not placed")),
            Err(e) => return Self::refused(e),
        };
        if rec.epoch != epoch {
            return Self::refused(format!(
                "stale epoch for tenant {tenant}: the directory holds {}, the request has {epoch}",
                rec.epoch
            ));
        }
        let Some(target) = rec.moving_to.clone().filter(|_| rec.state == State::Moving) else {
            return Self::refused(format!("tenant {tenant} is not moving"));
        };
        if data_version < rec.data_version {
            return Self::refused(format!(
                "data version {data_version} is below {}",
                rec.data_version
            ));
        }
        if !self.leases.is_live(&target) {
            return Self::refused(format!("node {target} holds no lease"));
        }
        rec.node = Some(target);
        rec.moving_to = None;
        rec.state = State::Running;
        rec.data_version = data_version;
        match self.store.put(&rec) {
            Ok(()) => {
                self.moves.lock().unwrap().remove(tenant);
                DirectoryReply::Placement(rec.view())
            }
            Err(e) => Self::refused(e),
        }
    }

    fn heartbeat(
        &self,
        node: &str,
        control_url: &str,
        proxy_url: &str,
        status: &NodeStatus,
    ) -> DirectoryReply {
        if !valid_tenant_name(node) {
            return Self::refused(format!("{node:?} is not a node name"));
        }
        let received = Instant::now();
        if let Err(e) = self.store.put_node(node, control_url) {
            return Self::refused(e);
        }
        self.leases
            .renew(node, control_url, proxy_url, status, received);
        for t in &status.tenants {
            if t.phase == "running" {
                if let Err(e) = self.store.set_state_if(
                    &t.tenant,
                    node,
                    t.epoch,
                    &[State::Starting],
                    State::Running,
                ) {
                    return Self::refused(e);
                }
            }
        }
        let owned = match self.store.tenants() {
            Ok(all) => all
                .into_iter()
                .filter(|r| r.node.as_deref() == Some(node) || r.moving_to.as_deref() == Some(node))
                .map(|r| r.tenant)
                .collect(),
            Err(e) => return Self::refused(e),
        };
        DirectoryReply::Lease {
            lease_ms: self.cfg.lease.as_millis() as u32,
            owned,
        }
    }

    fn leaving(self: &Arc<Self>, node: &str) -> DirectoryReply {
        let now = Instant::now();
        self.leases.remove(node);
        let this = self.clone();
        let node = node.to_string();
        tokio::spawn(async move { this.fail_over_node(&node, now, now).await });
        DirectoryReply::Ok
    }

    /// The lease of `node` ended at `expired` and the directory saw it at `detected`: every
    /// tenant on it loses it, and the ones that ran are placed again.
    async fn fail_over_node(self: &Arc<Self>, node: &str, expired: Instant, detected: Instant) {
        let Ok(all) = self.store.tenants() else {
            return;
        };
        let moves: Vec<_> = all
            .into_iter()
            .filter(|r| r.node.as_deref() == Some(node))
            .map(|r| {
                let this = self.clone();
                let node = node.to_string();
                tokio::spawn(async move {
                    this.fail_over_tenant(&r.tenant, &node, expired, detected)
                        .await
                })
            })
            .collect();
        for m in moves {
            let _ = m.await;
        }
    }

    async fn fail_over_tenant(
        self: &Arc<Self>,
        tenant: &str,
        node: &str,
        expired: Instant,
        detected: Instant,
    ) {
        let lock = self.lock_of(tenant);
        let _held = lock.lock().await;
        let Ok(Some(mut rec)) = self.store.tenant(tenant) else {
            return;
        };
        // Placed elsewhere since (an activate that found the lease over): nothing to do.
        if rec.node.as_deref() != Some(node) {
            return;
        }
        // A held instance runs nowhere and stays held; its release places it.
        if rec.state == State::Held {
            rec.node = None;
            if let Err(e) = self.store.put(&rec) {
                log::error!("directory: {tenant} lost its node while held: {e}");
            }
            return;
        }
        // Every instance on the node runs somewhere: none is suspended, so each is placed again.
        rec.epoch += 1;
        rec.node = None;
        rec.moving_to = None;
        rec.state = State::FailedOver;
        if let Err(e) = self.store.put(&rec) {
            log::error!("directory: failing over {tenant}: {e}");
            return;
        }
        self.replace(rec, node, expired, detected).await;
    }

    /// Places a tenant that lost its node. The caller holds the tenant's lock.
    pub(super) async fn replace(
        &self,
        rec: TenantRecord,
        from: &str,
        expired: Instant,
        detected: Instant,
    ) {
        let tenant = rec.tenant.clone();
        match self.place_and_ensure(rec, State::FailedOver).await {
            Ok((rec, placed, ready)) => (self.cfg.on_failover)(&FailoverEvent {
                tenant,
                from: from.to_string(),
                to: rec.node.clone().unwrap_or_default(),
                epoch: rec.epoch,
                lease_expired: unix_ms_of(expired),
                detected: unix_ms_of(detected),
                placed,
                ready,
            }),
            Err(e) => log::warn!("directory: {tenant} stays failed over: {e}"),
        }
    }

    /// Tenants that lost their node and found no room are tried again.
    async fn retry_failed_over(self: &Arc<Self>) {
        let Ok(all) = self.store.tenants() else {
            return;
        };
        for r in all.into_iter().filter(|r| r.state == State::FailedOver) {
            let lock = self.lock_of(&r.tenant);
            let Ok(_held) = lock.try_lock() else {
                continue;
            };
            let Ok(Some(rec)) = self.store.tenant(&r.tenant) else {
                continue;
            };
            if rec.state == State::FailedOver {
                let now = Instant::now();
                self.replace(rec, "", now, now).await;
            }
        }
    }
}

async fn tick_loop(weak: std::sync::Weak<Directory>) {
    let mut round = 0u32;
    loop {
        let Some(directory) = weak.upgrade() else {
            return;
        };
        let detected = Instant::now();
        for (node, expired) in directory.leases.take_expired() {
            let this = directory.clone();
            tokio::spawn(async move { this.fail_over_node(&node, expired, detected).await });
        }
        directory.abandon_overdue_moves().await;
        round += 1;
        if round % 10 == 0 {
            directory.retry_failed_over().await;
        }
        let tick = directory.cfg.tick;
        drop(directory);
        tokio::time::sleep(tick).await;
    }
}

/// Which of the directory's requests a caller may send.
fn allowed(caller: Caller, request: &DirectoryRequest) -> bool {
    let node_request = matches!(
        request,
        DirectoryRequest::NodeHeartbeat { .. } | DirectoryRequest::NodeLeaving { .. }
    );
    match caller {
        // A node also asks where a shard is, to drop a copy that moved away while it was down,
        // and which shards the directory places on an instance it restored, to mark the ones
        // the snapshot lacks as lost.
        Caller::Node => {
            node_request
                || matches!(
                    request,
                    DirectoryRequest::ResolveShard { .. }
                        | DirectoryRequest::ShardsOn { .. }
                        | DirectoryRequest::LoseShard { .. }
                )
        }
        Caller::Gateway => !node_request,
    }
}

fn error_body(kind: &str, message: &str) -> Json<serde_json::Value> {
    Json(serde_json::json!({ "kind": kind, "message": message }))
}

async fn directory_request(
    AxumState(directory): AxumState<Arc<Directory>>,
    headers: HeaderMap,
    Json(request): Json<DirectoryRequest>,
) -> Result<Json<DirectoryReply>, (StatusCode, Json<serde_json::Value>)> {
    let authorization = headers
        .get(header::AUTHORIZATION)
        .and_then(|v| v.to_str().ok());
    let Some(caller) = directory.cfg.proof.who(authorization) else {
        return Err((
            StatusCode::UNAUTHORIZED,
            error_body("unauthorized", "the token is wrong"),
        ));
    };
    if !allowed(caller, &request) {
        return Err((
            StatusCode::FORBIDDEN,
            error_body(
                "forbidden",
                &format!("a {caller:?} may not send this request"),
            ),
        ));
    }
    Ok(Json(directory.handle(request).await))
}

impl TenantRecordView {}
