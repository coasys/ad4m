//! The directory's callers: the client of `POST /directory`, and the node's heartbeat loop.

use super::{DirectoryReply, DirectoryRequest};
use crate::node::fence::Fence;
use crate::node::supervisor::Supervisor;
use crate::svc_kit::{Backoff, Call, CallError, ServiceClient};
use std::sync::Arc;
use std::time::{Duration, Instant};

pub struct DirectoryClient {
    inner: ServiceClient,
}

impl DirectoryClient {
    pub fn new(url: &str, token: &str) -> DirectoryClient {
        DirectoryClient {
            inner: ServiceClient::new(url, token),
        }
    }

    /// Sends the request once. `key` makes a repeat of it the same request.
    pub async fn send(
        &self,
        request: DirectoryRequest,
        deadline_ms: u32,
        key: Option<&str>,
    ) -> Result<DirectoryReply, CallError> {
        let mut call = Call::new(request, deadline_ms);
        call.idempotency_key = key.map(str::to_string);
        self.inner.call("/directory", &call).await
    }

    /// As [`Self::send`], and again while the directory is unreachable or overloaded, as
    /// `backoff` says, until `deadline_ms` is over.
    pub async fn send_retrying(
        &self,
        request: DirectoryRequest,
        deadline_ms: u32,
        key: Option<&str>,
        backoff: &Backoff,
    ) -> Result<DirectoryReply, CallError> {
        let mut call = Call::new(request, deadline_ms);
        call.idempotency_key = key.map(str::to_string);
        self.inner.call_retrying("/directory", &call, backoff).await
    }
}

/// What a node holds to take part in a directory.
#[derive(Clone)]
pub struct DirectoryLink {
    pub url: String,
    /// The node token of the directory.
    pub token: String,
    pub node_id: String,
    /// How often the node renews its lease. A third of the lease time is a good value.
    pub renew_every: Duration,
    pub fence: Arc<Fence>,
}

/// The pauses between heartbeats that failed: the node asks again soon, never later than the
/// renewal interval, because every heartbeat that does not arrive brings the lease closer.
fn retry_backoff(renew_every: Duration) -> Backoff {
    Backoff {
        first_ms: 200,
        max_ms: renew_every.as_millis().clamp(200, u128::from(u32::MAX)) as u32,
        stable_run_ms: renew_every.as_millis().clamp(1, u128::from(u32::MAX)) as u32 * 3,
    }
}

/// Renews the node's lease until the task is aborted. Each reply goes to the fence; the lease
/// counts from the moment the heartbeat was sent.
pub async fn run_heartbeats(
    link: DirectoryLink,
    supervisor: Arc<Supervisor>,
    control_url: String,
    proxy_url: String,
) {
    let client = DirectoryClient::new(&link.url, &link.token);
    let backoff = retry_backoff(link.renew_every);
    let mut failures = 0u32;
    loop {
        let sent = Instant::now();
        let request = DirectoryRequest::NodeHeartbeat {
            node: link.node_id.clone(),
            control_url: control_url.clone(),
            proxy_url: proxy_url.clone(),
            status: supervisor.status(),
        };
        let deadline_ms = link.renew_every.as_millis().min(u128::from(u32::MAX)) as u32;
        let pause = match client.send(request, deadline_ms, None).await {
            Ok(DirectoryReply::Lease { lease_ms, owned }) => {
                link.fence
                    .renew(sent, Duration::from_millis(u64::from(lease_ms)), &owned);
                failures = 0;
                link.renew_every.saturating_sub(sent.elapsed())
            }
            Ok(other) => {
                failures += 1;
                log::warn!("node: the directory answered a heartbeat with {other:?}");
                backoff.delay(failures)
            }
            Err(e) => {
                failures += 1;
                log::warn!("node: heartbeat to the directory failed: {e}");
                backoff.delay(failures)
            }
        };
        tokio::time::sleep(pause).await;
    }
}
