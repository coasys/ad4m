//! The node agent: supervises the instance executors of one machine.
//!
//! A hosted executor is one persistent multi-user executor per instance (the code says
//! "tenant" for an instance; a person inside an instance is the executor's own tenant). The
//! node agent (`ad4m-executor node`) starts and stops those children through
//! [`crate::hosting::tenant_unit`], restarts a child that dies (and every instance that is not
//! running after a node restart or a lapsed lease), limits what each may use ([`limits`]) and
//! unlocks each one's agent itself ([`supervisor`]). An instance never suspends: a client
//! connection to one that is not running is refused, never a reason to start it.
//!
//! Two sockets, both on loopback by default:
//!
//! - the **control** socket takes [`NodeRequest`]s as `POST /node` (JSON, bearer
//!   `control_token`) and answers [`NodeReply`]: the placement layer's way in;
//! - the **proxy** socket takes a client's WebSocket or HTTP connection to
//!   `/t/<tenant>/<path>` and relays it to the tenant's executor on its loopback port.
//!
//! Every request carries an epoch. The agent keeps the highest epoch it saw per tenant and
//! refuses a request below it ([`NodeError::StaleEpoch`]), so a placement decision that was
//! overtaken cannot start, stop or move a tenant. The proxy asks for a tenant already known
//! to the node at the epoch the node holds.
//!
//! What the agent keeps between runs is `node-state.json` in the data root: per tenant its
//! epoch, whether it was drained, and the reference of its last snapshot. A tenant's data
//! folder is `<data_root>/<tenant>`.
//!
//! With `snapshot_interval_secs` above 0 each running executor writes a live snapshot of its
//! folder to `<data_root>/.live/<tenant>.tar.gz` every interval, and the agent uploads it as the
//! tenant's snapshot while the node still owns the tenant ([`supervisor`]). A failover restores
//! the newest of these; a move ([`crate::directory::mover`]) drains, which snapshots cold.

pub mod fence;
pub mod limits;
pub mod platform;
pub mod proxy;
pub mod reporter;
pub mod supervisor;

use crate::directory::client::DirectoryLink;
use crate::hosting::tenant_unit::SnapshotRef;
use crate::hosting::tenant_unit::StartTimings;
use crate::svc_kit::Backoff;
use axum::extract::State;
use axum::http::{header, HeaderMap, StatusCode};
use axum::routing::post;
use axum::{Json, Router};
use limits::{Enforcement, TenantLimits};
use serde::{Deserialize, Serialize};
use std::net::SocketAddr;
use std::path::PathBuf;
use std::sync::Arc;
use supervisor::Supervisor;

/// What the placement layer asks of a node.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(
    tag = "type",
    rename_all = "camelCase",
    rename_all_fields = "camelCase"
)]
pub enum NodeRequest {
    /// Start the tenant; answers when its executor is ready and its agent unlocked. With `from`, the tenant
    /// is received from another node: the node sets aside any folder it holds for the tenant,
    /// downloads that snapshot (checked against the reference) and starts the executor on it.
    Ensure {
        tenant: String,
        epoch: u64,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        from: Option<SnapshotRef>,
    },
    /// Stop the tenant, snapshot it and refuse it from now on: it moves away. The data stays on
    /// this node until a `Release`, so a move that fails can start the tenant here again.
    Drain {
        tenant: String,
        epoch: u64,
    },
    /// Remove the folder of a drained tenant: the tenant answered on its new node.
    Release {
        tenant: String,
        epoch: u64,
    },
    Status,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(
    tag = "type",
    rename_all = "camelCase",
    rename_all_fields = "camelCase"
)]
pub enum NodeReply {
    /// The tenant's executor listens on this loopback port.
    Ready {
        api_port: u16,
    },
    Drained(SnapshotRef),
    Released,
    Status(NodeStatus),
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct NodeStatus {
    pub memory_free_mb: u32,
    /// Tenants with a running executor.
    pub running: u32,
    /// Tenants whose executor is not running (not started yet, restarting, limited or failed)
    /// and whose data is here.
    pub stopped: u32,
    pub disk_free_mb: u64,
    /// What the limits enforce on this machine; a limit that is not enforced says why.
    pub limits: Enforcement,
    pub tenants: Vec<TenantStatus>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TenantStatus {
    pub tenant: String,
    pub epoch: u64,
    /// `running`, `stopped`, `restarting`, `limited`, `failed` or `drained`.
    pub phase: String,
    /// Why the tenant is `limited` or `failed`.
    pub reason: Option<String>,
    pub api_port: Option<u16>,
    pub pid: Option<u32>,
    pub rss_kb: Option<u64>,
    pub restarts: u32,
    /// Where the time of the last start went (see [`StartTimings`]).
    pub last_start: Option<StartTimings>,
    /// The whole last start, with the restore of a snapshot if there was one.
    pub last_start_ms: Option<u64>,
}

/// Why a request did not do what it asked.
#[derive(Debug, Clone, thiserror::Error, PartialEq, Eq)]
pub enum NodeError {
    #[error("stale epoch for tenant {tenant}: the node holds {held}, the request has {got}")]
    StaleEpoch { tenant: String, held: u64, got: u64 },
    #[error("{0:?} is not a tenant name: use 1 to 64 of a-z, 0-9, '-' and '_'")]
    BadTenantName(String),
    #[error("the node does not know tenant {0}")]
    UnknownTenant(String),
    #[error("tenant {0} was drained from this node")]
    Drained(String),
    #[error("tenant {tenant} was stopped over its limit: {reason}")]
    Limited { tenant: String, reason: String },
    #[error("tenant {tenant} failed to start: {reason}")]
    Failed { tenant: String, reason: String },
    /// Placed on this node but its executor is not running now (starting or restarting).
    #[error("tenant {0} is not running now")]
    NotRunning(String),
    /// The node holds no lease, or the directory places the tenant on another node.
    #[error("fenced: {0}")]
    Fenced(String),
    #[error("{0}")]
    Other(String),
}

impl NodeError {
    /// The name a client matches on, in the error body's `kind`.
    pub fn kind(&self) -> &'static str {
        match self {
            NodeError::StaleEpoch { .. } => "staleEpoch",
            NodeError::BadTenantName(_) => "badTenantName",
            NodeError::UnknownTenant(_) => "unknownTenant",
            NodeError::Drained(_) => "drained",
            NodeError::Limited { .. } => "limited",
            NodeError::Failed { .. } => "failed",
            NodeError::NotRunning(_) => "notRunning",
            NodeError::Fenced(_) => "fenced",
            NodeError::Other(_) => "other",
        }
    }

    fn body(&self) -> Json<serde_json::Value> {
        Json(serde_json::json!({ "kind": self.kind(), "message": self.to_string() }))
    }

    pub fn status(&self) -> StatusCode {
        match self {
            NodeError::StaleEpoch { .. } => StatusCode::CONFLICT,
            NodeError::BadTenantName(_) => StatusCode::BAD_REQUEST,
            NodeError::UnknownTenant(_) => StatusCode::NOT_FOUND,
            NodeError::Drained(_) => StatusCode::GONE,
            NodeError::Limited { .. } | NodeError::Failed { .. } => StatusCode::SERVICE_UNAVAILABLE,
            NodeError::Fenced(_) | NodeError::NotRunning(_) => StatusCode::MISDIRECTED_REQUEST,
            NodeError::Other(_) => StatusCode::INTERNAL_SERVER_ERROR,
        }
    }
}

/// A tenant name is a path segment, a folder name, a host label and the instance name in the
/// hosting backend's token: 1 to 63 characters of `a-z`, `0-9` and `-`.
pub fn valid_tenant_name(name: &str) -> bool {
    crate::hosting_backend::instance_token::valid_instance(name)
}

/// What a node runs with. No `Debug`: it holds credentials.
#[derive(Clone)]
pub struct NodeConfig {
    /// The `ad4m-executor` binary the tenants run.
    pub executor_bin: PathBuf,
    /// Holds `<tenant>/` data folders and `node-state.json`.
    pub data_root: PathBuf,
    /// The hosting backend, e.g. `http://127.0.0.1:4000`; every tenant gets this base.
    pub hosting_backend_base: String,
    /// `EXECUTOR_TOKEN_KEY`: derives each tenant's bearer token for the hosting backend
    /// ([`supervisor::tenant_instance_token`]). The operator sets the same key on the backend;
    /// whoever holds it can mint the token of every instance.
    pub executor_token_key: String,
    /// Derives each tenant's admin credential and the passphrase of its agent. Never leaves
    /// the node: whoever holds it can unlock every instance this node can run.
    pub tenant_secret: String,
    /// The bearer token of the control socket.
    pub control_token: String,
    pub control_listen: SocketAddr,
    pub proxy_listen: SocketAddr,
    pub limits: TenantLimits,
    /// The pauses before a dead child starts again; a child that lived `stable_run_ms` starts
    /// the next backoff from the beginning.
    pub backoff: Backoff,
    /// Starts in a row that end early or die before the tenant is `failed`.
    pub max_failures: u32,
    /// Seconds between the live snapshots of a running tenant; 0 takes none.
    pub snapshot_interval_secs: u64,
    /// The directory this node holds a lease from. `None`: no directory, no fence.
    pub directory: Option<DirectoryLink>,
    /// The platform this node reports the people of its instances to. `None`: no reports.
    pub platform: Option<platform::PlatformLink>,
    /// The domain the gateway serves instances under (`<instance>.<base_domain>`, the
    /// gateway's `--base-domain`). Each tenant executor gets `<scheme>://<instance>.<base_domain>`
    /// as its only public origin, so a key login for that audience is accepted. `None`: a
    /// tenant has no public origin.
    pub base_domain: Option<String>,
}

/// The origin a client reaches `tenant` at through the gateway: `https://<tenant>.<base_domain>`,
/// or `http://` when the base domain is `localhost` or under it (with or without a port), as the platform
/// builds the URL.
pub fn tenant_public_origin(base_domain: &str, tenant: &str) -> String {
    let host = base_domain.split(':').next().unwrap_or(base_domain);
    let host = host.to_ascii_lowercase();
    let scheme = if host == "localhost" || host.ends_with(".localhost") {
        "http"
    } else {
        "https"
    };
    format!("{scheme}://{tenant}.{}", base_domain.to_ascii_lowercase())
}

/// The `node` group of the config file. Secrets are not in it: `EXECUTOR_TOKEN_KEY`,
/// `AD4M_NODE_SECRET` and `AD4M_NODE_CONTROL_TOKEN` come from the environment.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
pub struct NodeConfigSection {
    pub data_root: Option<String>,
    pub executor_bin: Option<String>,
    pub hosting_backend_url: Option<String>,
    pub control_listen: Option<String>,
    pub proxy_listen: Option<String>,
    pub limits: Option<TenantLimits>,
    pub snapshot_interval_secs: Option<u64>,
    pub base_domain: Option<String>,
}

/// A running node agent.
pub struct NodeAgent {
    pub supervisor: Arc<Supervisor>,
    pub control_addr: SocketAddr,
    pub proxy_addr: SocketAddr,
    directory: Option<DirectoryLink>,
    tasks: Vec<tokio::task::JoinHandle<()>>,
}

impl NodeAgent {
    /// Starts the supervisor, the control socket and the proxy.
    pub async fn start(config: NodeConfig) -> Result<NodeAgent, NodeError> {
        let control_listen = config.control_listen;
        let proxy_listen = config.proxy_listen;
        let control_token = config.control_token.clone();
        let directory = config.directory.clone();
        let platform = config.platform.clone();
        let data_root = config.data_root.clone();
        let supervisor = Supervisor::new(config).await?;

        let control = tokio::net::TcpListener::bind(control_listen)
            .await
            .map_err(|e| NodeError::Other(format!("control socket: {e}")))?;
        let control_addr = control
            .local_addr()
            .map_err(|e| NodeError::Other(e.to_string()))?;
        let router = Router::new()
            .route("/node", post(control_request))
            .with_state(ControlState {
                supervisor: supervisor.clone(),
                token: Arc::new(control_token),
            });
        let control_task = tokio::spawn(async move {
            if let Err(e) = axum::serve(control, router).await {
                log::error!("node control socket ended: {e}");
            }
        });

        let (proxy_addr, proxy_task) = proxy::serve(proxy_listen, supervisor.clone()).await?;
        let mut tasks = vec![control_task, proxy_task];
        if let Some(link) = directory.clone() {
            let control_url = format!("http://127.0.0.1:{}", control_addr.port());
            let proxy_url = format!("http://127.0.0.1:{}", proxy_addr.port());
            tasks.push(tokio::spawn(crate::directory::client::run_heartbeats(
                link,
                supervisor.clone(),
                control_url,
                proxy_url,
            )));
        }
        if let Some(link) = platform {
            tasks.push(tokio::spawn(reporter::run(
                supervisor.clone(),
                link,
                data_root,
            )));
        }
        Ok(NodeAgent {
            supervisor,
            control_addr,
            proxy_addr,
            directory,
            tasks,
        })
    }

    /// Stops the sockets and every running tenant (with a snapshot each).
    pub async fn shutdown(self) {
        for task in &self.tasks {
            task.abort();
        }
        self.supervisor.shutdown().await;
        // Told last: the tenants are snapshotted by now, so the node that takes them over
        // restores the newest data.
        if let Some(link) = &self.directory {
            let client = crate::directory::client::DirectoryClient::new(&link.url, &link.token);
            let leaving = crate::directory::DirectoryRequest::NodeLeaving {
                node: link.node_id.clone(),
            };
            if let Err(e) = client.send(leaving, 2000).await {
                log::warn!("node: could not tell the directory it leaves: {e}");
            }
        }
    }
}

#[derive(Clone)]
struct ControlState {
    supervisor: Arc<Supervisor>,
    token: Arc<String>,
}

async fn control_request(
    State(state): State<ControlState>,
    headers: HeaderMap,
    Json(request): Json<NodeRequest>,
) -> Result<Json<NodeReply>, (StatusCode, Json<serde_json::Value>)> {
    let presented = headers
        .get(header::AUTHORIZATION)
        .and_then(|v| v.to_str().ok())
        .and_then(|v| v.strip_prefix("Bearer "));
    let ok = presented.is_some_and(|p| constant_time_eq(p.as_bytes(), state.token.as_bytes()));
    if !ok {
        return Err((
            StatusCode::UNAUTHORIZED,
            Json(
                serde_json::json!({ "kind": "unauthorized", "message": "the control token is wrong" }),
            ),
        ));
    }
    match state.supervisor.handle(request).await {
        Ok(reply) => Ok(Json(reply)),
        Err(e) => Err((e.status(), e.body())),
    }
}

fn constant_time_eq(a: &[u8], b: &[u8]) -> bool {
    a.len() == b.len() && a.iter().zip(b).fold(0u8, |acc, (x, y)| acc | (x ^ y)) == 0
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_request_is_the_json_a_placement_layer_sends() {
        let json = serde_json::to_string(&NodeRequest::Ensure {
            tenant: "acme".into(),
            epoch: 3,
            from: None,
        })
        .unwrap();
        assert_eq!(json, r#"{"type":"ensure","tenant":"acme","epoch":3}"#);
        assert_eq!(
            serde_json::from_str::<NodeRequest>(r#"{"type":"status"}"#).unwrap(),
            NodeRequest::Status
        );
        let reply = serde_json::to_string(&NodeReply::Ready { api_port: 4000 }).unwrap();
        assert_eq!(reply, r#"{"type":"ready","apiPort":4000}"#);
    }

    #[test]
    fn a_release_and_a_received_snapshot_are_on_the_wire() {
        let release = NodeRequest::Release {
            tenant: "acme".into(),
            epoch: 4,
        };
        let json = serde_json::to_string(&release).unwrap();
        assert_eq!(json, r#"{"type":"release","tenant":"acme","epoch":4}"#);
        assert_eq!(serde_json::from_str::<NodeRequest>(&json).unwrap(), release);
        assert_eq!(
            serde_json::to_string(&NodeReply::Released).unwrap(),
            r#"{"type":"released"}"#
        );
        let from = SnapshotRef {
            tenant: "acme".into(),
            bytes: 12,
            sha256: "ab".into(),
            files: 2,
            excluded: Vec::new(),
        };
        let ensure = NodeRequest::Ensure {
            tenant: "acme".into(),
            epoch: 4,
            from: Some(from),
        };
        let json = serde_json::to_string(&ensure).unwrap();
        assert!(json.contains(r#""from":{"tenant":"acme""#), "{json}");
        assert_eq!(serde_json::from_str::<NodeRequest>(&json).unwrap(), ensure);
    }

    #[test]
    fn a_tenant_public_origin_is_its_gateway_host() {
        assert_eq!(
            tenant_public_origin("Hosted.Example", "acme"),
            "https://acme.hosted.example"
        );
        assert_eq!(
            tenant_public_origin("localhost:4300", "acme"),
            "http://acme.localhost:4300"
        );
        assert_eq!(
            tenant_public_origin("localhost", "acme"),
            "http://acme.localhost"
        );
    }

    #[test]
    fn a_tenant_name_is_a_safe_path_segment() {
        assert!(valid_tenant_name("acme-1"));
        assert!(valid_tenant_name(&"x".repeat(63)));
        for bad in ["", "A", "a/b", "..", "a b", "a_b", &"x".repeat(64)] {
            assert!(!valid_tenant_name(bad), "{bad:?}");
        }
    }

    #[test]
    fn the_config_section_refuses_a_key_it_does_not_know() {
        let ok: NodeConfigSection =
            serde_json::from_str(r#"{"data_root":"/x","limits":{"memoryMb":512}}"#).unwrap();
        assert_eq!(ok.limits.unwrap().memory_mb, Some(512));
        assert!(serde_json::from_str::<NodeConfigSection>(r#"{"nope":1}"#).is_err());
    }
}
