//! Which node serves a tenant, and what the gateway does while the answer is not there.
//!
//! The gateway asks the directory (`Resolve`, or `Activate` for a tenant no node holds) and keeps
//! the answer with its epoch until a node refuses it (421, 410) or cannot be reached. A call
//! that finds no node ready is **held**: the router asks again, with a [`Backoff`], until the
//! deadline. At the deadline the call ends with [`GatewayError::Overloaded`] naming what it was
//! waiting for. No call waits without bound.

use super::fanin::Metrics;
use super::GatewayError;
use crate::directory::client::DirectoryClient;
use crate::directory::{DirectoryReply, DirectoryRequest, TenantNeed, TenantPlacement};
use crate::svc_kit::{Backoff, CallError};
use std::collections::HashMap;
use std::future::Future;
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

/// What a held call waits for.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HoldReason {
    /// The tenant's executor starts: it was suspended, or no node held the tenant yet.
    Waking,
    /// The tenant moves from one node to another.
    Moving,
    /// The tenant's node lost its lease and the directory has not placed the tenant again.
    FailedOver,
}

impl HoldReason {
    pub fn as_str(self) -> &'static str {
        match self {
            HoldReason::Waking => "waking",
            HoldReason::Moving => "moving",
            HoldReason::FailedOver => "failed_over",
        }
    }
}

/// Where a tenant is, as the directory said at `epoch`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Route {
    pub node: String,
    /// The node's proxy, e.g. `http://127.0.0.1:4200`; a tenant's base is `<this>/t/<tenant>`.
    pub proxy_url: String,
    pub epoch: u64,
    /// The directory said the tenant is suspended: the node wakes it on the first byte.
    pub waking: bool,
}

/// What one try of a call came to.
pub enum Outcome<T> {
    Done(T),
    /// The node does not serve the tenant (any more) or cannot be reached: drop the route,
    /// ask the directory again.
    Retry(HoldReason),
}

pub struct NodeRouter {
    directory: DirectoryClient,
    need: TenantNeed,
    cache: Mutex<HashMap<String, Route>>,
    metrics: Arc<Metrics>,
}

const BACKOFF: Backoff = Backoff {
    first_ms: 50,
    max_ms: 500,
    stable_run_ms: 2000,
};

impl NodeRouter {
    pub fn new(directory: DirectoryClient, need: TenantNeed, metrics: Arc<Metrics>) -> NodeRouter {
        NodeRouter {
            directory,
            need,
            cache: Mutex::new(HashMap::new()),
            metrics,
        }
    }

    /// Forgets `stale`, unless the cache already holds a newer route for the tenant.
    pub fn invalidate(&self, tenant: &str, stale: &Route) {
        let mut cache = self.cache.lock().unwrap();
        if cache.get(tenant).is_some_and(|r| r.epoch <= stale.epoch) {
            cache.remove(tenant);
        }
    }

    /// Runs `attempt` on the tenant's node until it is `Done`, retrying on a fresh route after
    /// every [`Outcome::Retry`], until `deadline`.
    pub async fn run<T, F, Fut>(
        &self,
        tenant: &str,
        deadline: Instant,
        mut attempt: F,
    ) -> Result<T, GatewayError>
    where
        F: FnMut(Route) -> Fut,
        Fut: Future<Output = Outcome<T>>,
    {
        let mut last = HoldReason::Waking;
        let mut failures = 0u32;
        loop {
            let route = self.route(tenant, deadline, &mut last).await?;
            if route.waking {
                self.metrics.hold(HoldReason::Waking);
            }
            match tokio::time::timeout_at(deadline.into(), attempt(route.clone())).await {
                Ok(Outcome::Done(value)) => return Ok(value),
                Ok(Outcome::Retry(reason)) => {
                    last = reason;
                    self.metrics.hold(reason);
                    self.metrics
                        .retries
                        .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                    self.invalidate(tenant, &route);
                    failures += 1;
                    self.pause(failures, deadline, last).await?;
                }
                Err(_) => {
                    self.invalidate(tenant, &route);
                    return Err(self.overloaded(if route.waking {
                        HoldReason::Waking
                    } else {
                        last
                    }));
                }
            }
        }
    }

    fn overloaded(&self, reason: HoldReason) -> GatewayError {
        self.metrics
            .overloaded
            .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        GatewayError::Overloaded(reason)
    }

    /// Sleeps the backoff, or ends the call when that would pass the deadline.
    async fn pause(
        &self,
        failures: u32,
        deadline: Instant,
        reason: HoldReason,
    ) -> Result<(), GatewayError> {
        let pause = BACKOFF.delay(failures);
        if Instant::now() + pause >= deadline {
            return Err(self.overloaded(reason));
        }
        tokio::time::sleep(pause).await;
        Ok(())
    }

    /// The route of `tenant`: the cache's, or the directory's once it names a node that runs
    /// or can wake the tenant. `last` is what the call was held for, as of the last try.
    async fn route(
        &self,
        tenant: &str,
        deadline: Instant,
        last: &mut HoldReason,
    ) -> Result<Route, GatewayError> {
        use std::sync::atomic::Ordering::Relaxed;
        self.metrics.route_lookups.fetch_add(1, Relaxed);
        if let Some(route) = self.cache.lock().unwrap().get(tenant).cloned() {
            self.metrics.route_cache_hits.fetch_add(1, Relaxed);
            return Ok(route);
        }
        let mut failures = 0u32;
        loop {
            let left = deadline.saturating_duration_since(Instant::now());
            if left.is_zero() {
                return Err(self.overloaded(*last));
            }
            let (request, hold) = match self.resolve(tenant, left).await {
                Ok(None) => (None, HoldReason::Waking),
                Ok(Some(view)) => match view.state {
                    TenantPlacement::Running | TenantPlacement::Suspended
                        if view.node.is_some() && view.proxy_url.is_some() =>
                    {
                        return Ok(self.remember(tenant, view));
                    }
                    // The directory has the node but not yet its proxy (it restarted and waits
                    // for the node's heartbeat).
                    TenantPlacement::Running | TenantPlacement::Suspended => {
                        (None, HoldReason::Waking)
                    }
                    TenantPlacement::Moving => (None, HoldReason::Moving),
                    TenantPlacement::FailedOver => {
                        (Some(self.activate(tenant)), HoldReason::FailedOver)
                    }
                    TenantPlacement::Unplaced => (Some(self.activate(tenant)), HoldReason::Waking),
                },
                Err(e) => return Err(e),
            };
            *last = hold;
            self.metrics.hold(hold);
            if let Some(request) = request {
                let left = deadline.saturating_duration_since(Instant::now());
                match self.send(request, left).await {
                    Ok(DirectoryReply::Placed(view))
                        if view.node.is_some() && view.proxy_url.is_some() =>
                    {
                        return Ok(self.remember(tenant, view));
                    }
                    // A refusal ("no node has room", "is moving") may pass: nodes heartbeat,
                    // moves finish.
                    Ok(_) | Err(_) => {}
                }
            }
            failures += 1;
            self.pause(failures, deadline, hold).await?;
        }
    }

    fn remember(&self, tenant: &str, view: crate::directory::TenantRecordView) -> Route {
        let route = Route {
            node: view.node.unwrap_or_default(),
            proxy_url: view.proxy_url.unwrap_or_default(),
            epoch: view.epoch,
            waking: view.state == TenantPlacement::Suspended,
        };
        self.cache
            .lock()
            .unwrap()
            .insert(tenant.to_string(), route.clone());
        route
    }

    fn activate(&self, tenant: &str) -> DirectoryRequest {
        DirectoryRequest::Activate {
            tenant: tenant.to_string(),
            need: self.need,
        }
    }

    async fn send(
        &self,
        request: DirectoryRequest,
        left: Duration,
    ) -> Result<DirectoryReply, CallError> {
        let ms = left.as_millis().clamp(1, u128::from(u32::MAX)) as u32;
        self.directory.send(request, ms, None).await
    }

    /// `Resolve`, as the view. `Ok(None)`: the directory cannot be reached now, so the caller
    /// holds and asks again. A timeout ends the call as overloaded, and a refusal ends it.
    async fn resolve(
        &self,
        tenant: &str,
        left: Duration,
    ) -> Result<Option<crate::directory::TenantRecordView>, GatewayError> {
        let request = DirectoryRequest::Resolve {
            tenant: tenant.to_string(),
        };
        match self.send(request, left).await {
            Ok(DirectoryReply::Placement(view)) => Ok(Some(view)),
            Ok(DirectoryReply::Refused(why)) => Err(GatewayError::Refused(why)),
            Ok(other) => Err(GatewayError::Failed(format!(
                "the directory answered a resolve with {other:?}"
            ))),
            Err(CallError::Overloaded | CallError::Timeout) => {
                Err(self.overloaded(HoldReason::Waking))
            }
            // The directory is restarting or the network blinks: the call is held, not failed.
            Err(CallError::Unreachable | CallError::Failed(_)) => Ok(None),
            Err(e) => Err(GatewayError::Failed(format!("the directory: {e}"))),
        }
    }
}
