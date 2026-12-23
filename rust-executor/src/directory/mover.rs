//! Moving a tenant from one node to another, driven by the directory.
//!
//! The directory already holds what a move needs: the tenant's lock, its epoch, the leases
//! with the control and proxy address of every node, and the client of the node agents. A
//! mover outside it would need the directory to hand all of that out, so the driver lives
//! here. The record is still changed by [`Directory::begin_move_locked`] and
//! [`Directory::finish_move_locked`], the steps an outside mover could also send.
//!
//! ```text
//!   1 mark      the record is `moving` at epoch E+1, to the target; gateways hold new calls
//!   2 drain     the source stops the executor, snapshots the folder and keeps the folder
//!   3 restore   the target downloads the snapshot and starts the executor at E+1
//!   4 probe     a call through the target's proxy answers
//!   5 cut over  the record is `running` on the target; gateways release their calls
//!   6 clean up  the source deletes its copy
//! ```
//!
//! Nothing is deleted before step 6, and step 6 follows only a call the target answered. A
//! move that fails or runs past `move_deadline` is abandoned ([`Directory::abandon_move`]):
//! the epoch rises again and the tenant is ensured on the source, which starts it from the
//! folder it kept; if the source cannot, the tenant is placed again from its last snapshot.
//! A source that comes back from a partition holds an older epoch and its fence stops the
//! tenant ([`crate::node::fence`]).

use super::server::Directory;
use super::{DirectoryReply, MoveReport, TenantPlacement as State};
use std::sync::Arc;
use std::time::{Duration, Instant};

/// How often the target's proxy is asked while it starts.
const PROBE_EVERY: Duration = Duration::from_millis(50);

impl Directory {
    /// Moves `tenant` to `to` (a node with room when `None`) and answers [`MoveReport`]. The
    /// tenant's lock is held for the whole move, so no other placement change interleaves.
    pub(super) async fn move_tenant(
        self: &Arc<Self>,
        tenant: &str,
        to: Option<String>,
    ) -> DirectoryReply {
        let lock = self.lock_of(tenant);
        let _held = lock.lock().await;
        let began = Instant::now();
        if let refused @ DirectoryReply::Refused(_) = self.begin_move_locked(tenant, to) {
            return refused;
        }
        let rec = match self.store.tenant(tenant) {
            Ok(Some(rec)) => rec,
            _ => return Self::refused(format!("tenant {tenant} vanished at the begin of a move")),
        };
        let (Some(source), Some(target)) = (rec.node.clone(), rec.moving_to.clone()) else {
            return Self::refused(format!("tenant {tenant} has no move under way"));
        };
        let steps = self.run_move(tenant, rec.epoch, rec.data_version, &source, &target, began);
        match tokio::time::timeout(self.cfg.move_deadline, steps).await {
            Ok(Ok(report)) => DirectoryReply::Moved(report),
            Ok(Err(e)) => {
                self.abandon_move(tenant, &source).await;
                Self::refused(format!("the move of {tenant} to {target} failed: {e}"))
            }
            Err(_) => {
                self.abandon_move(tenant, &source).await;
                Self::refused(format!(
                    "the move of {tenant} to {target} took longer than {:?}",
                    self.cfg.move_deadline
                ))
            }
        }
    }

    async fn run_move(
        &self,
        tenant: &str,
        epoch: u64,
        data_version: u64,
        source: &str,
        target: &str,
        began: Instant,
    ) -> Result<MoveReport, String> {
        let source_url = self
            .leases
            .control_url(source)
            .ok_or_else(|| format!("node {source} has no control address"))?;
        let target_url = self
            .leases
            .control_url(target)
            .ok_or_else(|| format!("node {target} has no control address"))?;
        let proxy = self
            .leases
            .proxy_url(target)
            .ok_or_else(|| format!("node {target} has no proxy address"))?;
        let deadline_ms = self.cfg.move_deadline.as_millis().min(u32::MAX as u128) as u32;

        let snapshot = self
            .nodes
            .drain(&source_url, tenant, epoch, deadline_ms)
            .await
            .map_err(|e| format!("node {source} did not drain: {e}"))?;
        let drained = Instant::now();

        self.nodes
            .ensure_from(
                &target_url,
                tenant,
                epoch,
                Some(snapshot.clone()),
                deadline_ms,
            )
            .await
            .map_err(|e| format!("node {target} did not restore: {e}"))?;
        let restored = Instant::now();

        probe(
            &proxy,
            tenant,
            self.cfg.move_deadline.saturating_sub(began.elapsed()),
        )
        .await?;
        let probed = Instant::now();

        let placement = match self.finish_move_locked(tenant, epoch, data_version + 1) {
            DirectoryReply::Placement(view) => view,
            DirectoryReply::Refused(e) => return Err(e),
            other => return Err(format!("the directory answered a finish with {other:?}")),
        };
        // The target answered and the record says so: the source's copy is no longer needed. A
        // source that cannot be reached keeps its copy; it is a leak, not a loss.
        if let Err(e) = self
            .nodes
            .release(&source_url, tenant, epoch, deadline_ms)
            .await
        {
            log::warn!("directory: node {source} kept the folder of {tenant} after the move: {e}");
        }
        let report = MoveReport {
            placement,
            from: source.to_string(),
            drain_ms: (drained - began).as_millis() as u64,
            restore_ms: (restored - drained).as_millis() as u64,
            probe_ms: (probed - restored).as_millis() as u64,
            total_ms: began.elapsed().as_millis() as u64,
            snapshot_bytes: snapshot.bytes,
        };
        log::info!("directory: moved {tenant} from {source} to {target}: {report:?}");
        Ok(report)
    }

    /// Gives a move up: the tenant runs on `source` again at a higher epoch. The caller holds
    /// the tenant's lock. When the source cannot run it (it is gone, or its folder is), the
    /// tenant is placed again from its last snapshot.
    pub(super) async fn abandon_move(&self, tenant: &str, source: &str) {
        self.moves.lock().unwrap().remove(tenant);
        let Ok(Some(mut rec)) = self.store.tenant(tenant) else {
            return;
        };
        if rec.state != State::Moving {
            return;
        }
        rec.epoch += 1;
        rec.moving_to = None;
        rec.node = Some(source.to_string());
        rec.state = State::Running;
        if let Err(e) = self.store.put(&rec) {
            log::error!("directory: abandoning the move of {tenant}: {e}");
            return;
        }
        let ensured = match self.leases.control_url(source) {
            Some(url) if self.leases.is_live(source) => self
                .nodes
                .ensure(&url, tenant, rec.epoch, self.cfg.ensure_deadline_ms)
                .await
                .map(|_| ())
                .map_err(|e| e.to_string()),
            _ => Err(format!("node {source} holds no lease")),
        };
        match ensured {
            Ok(()) => {
                log::warn!("directory: the move of {tenant} was abandoned, it runs on {source}")
            }
            Err(e) => {
                log::warn!("directory: the move of {tenant} was abandoned and {source} cannot run it ({e}): placing it again");
                rec.node = None;
                rec.state = State::FailedOver;
                if self.store.put(&rec).is_ok() {
                    let now = Instant::now();
                    self.replace(rec, source, now, now).await;
                }
            }
        }
    }

    /// Abandons the moves that began longer than `move_deadline` ago and that no driver is
    /// working on: a mover outside the directory that died after `BeginMove`.
    pub(super) async fn abandon_overdue_moves(self: &Arc<Self>) {
        let overdue: Vec<String> = self
            .moves
            .lock()
            .unwrap()
            .iter()
            .filter(|(_, began)| began.elapsed() > self.cfg.move_deadline)
            .map(|(tenant, _)| tenant.clone())
            .collect();
        for tenant in overdue {
            let lock = self.lock_of(&tenant);
            // A driver in the directory holds the lock and has its own deadline.
            let Ok(_held) = lock.try_lock() else {
                continue;
            };
            match self.store.tenant(&tenant) {
                Ok(Some(rec)) if rec.state == State::Moving => {
                    if let Some(source) = rec.node.clone() {
                        self.abandon_move(&tenant, &source).await;
                        continue;
                    }
                    self.moves.lock().unwrap().remove(&tenant);
                }
                Ok(_) => {
                    self.moves.lock().unwrap().remove(&tenant);
                }
                Err(_) => {}
            }
        }
    }
}

/// Asks the proxy of the target for the executor's `/health` until it answers, or `within`
/// is over: the first call the target serves.
async fn probe(proxy: &str, tenant: &str, within: Duration) -> Result<(), String> {
    let url = format!("{}/t/{tenant}/health", proxy.trim_end_matches('/'));
    let http = reqwest::Client::new();
    let until = Instant::now() + within;
    loop {
        let failure = match http.get(&url).timeout(Duration::from_secs(5)).send().await {
            Ok(response) if response.status().is_success() => return Ok(()),
            Ok(response) => format!("answered {}", response.status()),
            Err(e) => e.to_string(),
        };
        if Instant::now() >= until {
            return Err(format!(
                "the target's proxy did not answer {url}: {failure}"
            ));
        }
        tokio::time::sleep(PROBE_EVERY).await;
    }
}
