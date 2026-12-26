//! The gateway: one front door for hosted executors, with the URLs of a self-hosted one.
//!
//! `ad4m-executor gateway` listens where clients connect. An instance is named by the host of
//! the request: `<instance>.<base_domain>`. A client uses `https://<instance>.<base_domain>/`
//! exactly as it would use the executor's own URL: the same paths, the same query, the same
//! `Authorization` header, the same WebSocket. The gateway finds the instance's node through the
//! directory ([`router`]) and relays through that node's proxy (`/t/<instance>/<path>`,
//! [`crate::node::proxy`]). It forwards everything and checks nothing: the executor's own
//! authentication applies. (The code still calls an instance a "tenant".)
//!
//! - **Routing.** Host-based, not a path prefix: a path prefix would change every URL the SDK
//!   builds from the executor's origin. The bare `base_domain` serves the gateway's own
//!   `GET /metrics`. A host under neither is 404.
//! - **Known instances only.** The directory answers only for an instance that was registered:
//!   an unknown name is `404 not_found`. The gateway never places or starts anything for it.
//! - **Hold.** A call that finds no node ready (the instance starts, moves, or failed over)
//!   waits at most `hold_deadline` ([`router::NodeRouter::run`]) and then ends
//!   `429 overloaded`.
//! - **Sessions.** A WebSocket is relayed frame by frame ([`session`]). When the instance moves
//!   or fails over, the gateway closes the client's socket with 1012 and the SDK reconnects and
//!   subscribes again, as it does after any lost connection.
//! - **Metrics.** `GET /metrics` ([`fanin`]).

pub mod fanin;
pub mod router;
pub mod session;
pub mod shard;

use crate::directory::client::DirectoryClient;
use crate::utils::constant_time_eq;
use axum::body::Body;
use axum::extract::{ConnectInfo, FromRequestParts, Request, State};
use axum::http::{header, HeaderMap, HeaderName, HeaderValue, Method, StatusCode};
use axum::response::{IntoResponse, Response};
use axum::Router;
use fanin::Metrics;
use router::{HoldReason, NodeRouter, Outcome, Route};
use serde::{Deserialize, Serialize};
use std::net::SocketAddr;
use std::sync::Arc;
use std::time::{Duration, Instant};

/// The biggest HTTP request body the gateway holds, so it can send it again to another node.
const MAX_BODY: usize = 8 * 1024 * 1024;

/// Why the gateway ended a call itself.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum GatewayError {
    /// The call waited the whole hold deadline for the instance's node.
    #[error("overloaded: the instance is {}, try again", .0.as_str())]
    Overloaded(HoldReason),
    /// The directory does not know the instance.
    #[error("not found: no such instance")]
    NotFound,
    /// The directory refuses the instance.
    #[error("refused: {0}")]
    Refused(String),
    /// The platform put the instance on hold (its account has no balance): its executor is
    /// stopped and no call reaches it until the directory releases it. Waiting does not help.
    #[error("held: the instance is on hold")]
    Held,
    /// The directory records the shard as lost: no instance holds it any more.
    #[error("gone: the perspective's data was lost when its instance was restored from an older snapshot")]
    Gone,
    #[error("failed: {0}")]
    Failed(String),
}

impl GatewayError {
    pub fn status(&self) -> StatusCode {
        match self {
            GatewayError::Overloaded(_) => StatusCode::TOO_MANY_REQUESTS,
            GatewayError::NotFound => StatusCode::NOT_FOUND,
            GatewayError::Refused(_) => StatusCode::FORBIDDEN,
            GatewayError::Held => StatusCode::LOCKED,
            GatewayError::Gone => StatusCode::GONE,
            GatewayError::Failed(_) => StatusCode::BAD_GATEWAY,
        }
    }

    pub fn kind(&self) -> &'static str {
        match self {
            GatewayError::Overloaded(_) => "overloaded",
            GatewayError::NotFound => "not_found",
            GatewayError::Refused(_) => "refused",
            GatewayError::Held => "held",
            GatewayError::Gone => "gone",
            GatewayError::Failed(_) => "failed",
        }
    }

    pub fn body(&self) -> serde_json::Value {
        let mut body = serde_json::json!({"kind": self.kind(), "message": self.to_string()});
        if let GatewayError::Overloaded(reason) = self {
            body["reason"] = reason.as_str().into();
        }
        body
    }
}

impl IntoResponse for GatewayError {
    fn into_response(self) -> Response {
        let mut response = (self.status(), axum::Json(self.body())).into_response();
        if matches!(self, GatewayError::Overloaded(_)) {
            response
                .headers_mut()
                .insert(header::RETRY_AFTER, HeaderValue::from_static("1"));
        }
        response
    }
}

fn refusal(status: StatusCode, kind: &str, message: &str) -> Response {
    (
        status,
        axum::Json(serde_json::json!({"kind": kind, "message": message})),
    )
        .into_response()
}

/// What the gateway runs with. No `Debug`: it holds credentials.
#[derive(Clone)]
pub struct GatewayConfig {
    pub listen: SocketAddr,
    pub directory_url: String,
    /// The gateway token of the directory (`AD4M_DIRECTORY_GATEWAY_TOKEN`).
    pub directory_token: String,
    /// The domain instances live under: `<instance>.<base_domain>`. Lower case, no port.
    pub base_domain: String,
    /// How long a call waits for a node that is not ready.
    pub hold_deadline: Duration,
    /// The bearer of `GET /metrics` (`AD4M_GATEWAY_METRICS_TOKEN`); `None`: no such route.
    pub metrics_token: Option<String>,
    /// Route each call to the instance that holds what it names ([`shard`]) instead of each
    /// connection to its instance. `None`: the per-instance gateway.
    pub shard: Option<shard::ShardConfig>,
}

/// The `gateway` group of the config file. Secrets are not in it: the directory's gateway token
/// and the metrics token come from the environment.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
pub struct GatewayConfigSection {
    pub listen: Option<String>,
    pub directory_url: Option<String>,
    pub base_domain: Option<String>,
    pub hold_ms: Option<u64>,
}

struct Shared {
    router: Arc<NodeRouter>,
    metrics: Arc<Metrics>,
    http: reqwest::Client,
    base_domain: String,
    hold_deadline: Duration,
    metrics_token: Option<String>,
    shard: Option<Arc<shard::Front>>,
}

/// A running gateway.
pub struct GatewayServer {
    pub addr: SocketAddr,
    pub metrics: Arc<Metrics>,
    /// What the shard-mode gateway did; `None` for the per-instance gateway.
    pub shard_stats: Option<Arc<shard::ShardStats>>,
    task: tokio::task::JoinHandle<()>,
}

impl GatewayServer {
    pub async fn start(cfg: GatewayConfig) -> Result<GatewayServer, String> {
        let metrics = Arc::new(Metrics::default());
        let router = Arc::new(NodeRouter::new(
            DirectoryClient::new(&cfg.directory_url, &cfg.directory_token),
            metrics.clone(),
        ));
        let shard = cfg.shard.as_ref().map(|shard_cfg| {
            Arc::new(shard::Front::new(
                shard_cfg,
                router.clone(),
                DirectoryClient::new(&cfg.directory_url, &cfg.directory_token),
                cfg.hold_deadline,
            ))
        });
        let shard_stats = shard.as_ref().map(|front| front.stats.clone());
        let shared = Arc::new(Shared {
            router,
            shard,
            metrics: metrics.clone(),
            // The node proxy reads one request head per connection: no pooled connection.
            http: reqwest::Client::builder()
                .pool_max_idle_per_host(0)
                .redirect(reqwest::redirect::Policy::none())
                .build()
                .map_err(|e| e.to_string())?,
            base_domain: cfg.base_domain.to_ascii_lowercase(),
            hold_deadline: cfg.hold_deadline,
            metrics_token: cfg.metrics_token,
        });
        let listener = tokio::net::TcpListener::bind(cfg.listen)
            .await
            .map_err(|e| format!("gateway socket: {e}"))?;
        let addr = listener.local_addr().map_err(|e| e.to_string())?;
        let app = Router::new()
            .fallback(handle)
            .with_state(shared)
            .into_make_service_with_connect_info::<SocketAddr>();
        let task = tokio::spawn(async move {
            if let Err(e) = axum::serve(listener, app).await {
                log::error!("gateway socket ended: {e}");
            }
        });
        Ok(GatewayServer {
            addr,
            metrics,
            shard_stats,
            task,
        })
    }

    pub fn stop(self) {
        self.task.abort();
    }
}

/// The request as the gateway forwards it.
#[derive(Clone)]
pub(crate) struct Forward {
    pub tenant: String,
    pub path_and_query: String,
    pub headers: HeaderMap,
}

/// Where a request is addressed, by its `Host` header.
#[derive(Debug, PartialEq, Eq)]
enum Target {
    /// The bare base domain: the gateway itself.
    Gateway,
    /// `<instance>.<base_domain>`.
    Instance(String),
    /// Any other host.
    Unknown,
}

fn target_of(headers: &HeaderMap, base_domain: &str) -> Target {
    let Some(host) = headers.get(header::HOST).and_then(|v| v.to_str().ok()) else {
        return Target::Unknown;
    };
    let host = host.rsplit_once(':').map_or(host, |(name, port)| {
        if port.bytes().all(|b| b.is_ascii_digit()) {
            name
        } else {
            host
        }
    });
    let host = host.to_ascii_lowercase();
    if host == base_domain {
        return Target::Gateway;
    }
    match host
        .strip_suffix(base_domain)
        .and_then(|rest| rest.strip_suffix('.'))
    {
        Some(name) if crate::node::valid_tenant_name(name) => Target::Instance(name.to_string()),
        _ => Target::Unknown,
    }
}

/// Headers that belong to one connection, not to the request the gateway forwards.
fn hop_by_hop(name: &HeaderName) -> bool {
    matches!(
        name.as_str(),
        "connection"
            | "keep-alive"
            | "proxy-authenticate"
            | "proxy-authorization"
            | "te"
            | "trailer"
            | "transfer-encoding"
            | "upgrade"
            | "host"
            | "content-length"
            | "x-forwarded-for"
    )
}

fn is_websocket(headers: &HeaderMap) -> bool {
    headers
        .get(header::UPGRADE)
        .and_then(|v| v.to_str().ok())
        .is_some_and(|v| v.eq_ignore_ascii_case("websocket"))
}

async fn handle(
    State(shared): State<Arc<Shared>>,
    ConnectInfo(peer): ConnectInfo<SocketAddr>,
    request: Request,
) -> Response {
    let (mut parts, body) = request.into_parts();
    let tenant = match target_of(&parts.headers, &shared.base_domain) {
        Target::Gateway => {
            if parts.uri.path() == "/metrics" && parts.method == Method::GET {
                return metrics(&shared, &parts.headers);
            }
            return GatewayError::NotFound.into_response();
        }
        Target::Unknown => return GatewayError::NotFound.into_response(),
        Target::Instance(name) => name,
    };
    let forward = Forward {
        tenant,
        path_and_query: parts
            .uri
            .path_and_query()
            .map_or("/".to_string(), |p| p.as_str().to_string()),
        headers: parts.headers.clone(),
    };

    if is_websocket(&parts.headers) {
        let ws =
            match axum::extract::ws::WebSocketUpgrade::from_request_parts(&mut parts, &()).await {
                Ok(ws) => ws,
                Err(e) => return e.into_response(),
            };
        if let Some(front) = &shared.shard {
            return shard::open(ws, front.clone(), forward.tenant, peer).await;
        }
        return session::open(
            ws,
            session::Dials {
                router: shared.router.clone(),
                metrics: shared.metrics.clone(),
                hold_deadline: shared.hold_deadline,
            },
            forward,
            peer,
        )
        .await;
    }
    shared
        .metrics
        .http_requests
        .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    let bytes = match axum::body::to_bytes(body, MAX_BODY).await {
        Ok(bytes) => bytes,
        Err(_) => {
            return refusal(
                StatusCode::PAYLOAD_TOO_LARGE,
                "too_large",
                "the request body is too big",
            )
        }
    };
    let deadline = Instant::now() + shared.hold_deadline;
    let method = parts.method.clone();
    let result = shared
        .router
        .run(&forward.tenant, deadline, |route| {
            let (shared, forward, method, bytes) =
                (shared.clone(), &forward, method.clone(), bytes.clone());
            async move { forward_once(&shared, &route, forward, &method, bytes, peer).await }
        })
        .await;
    match result {
        Ok(Ok(response)) => into_axum(response),
        Ok(Err(e)) => GatewayError::Failed(format!("the node: {e}")).into_response(),
        Err(e) => e.into_response(),
    }
}

/// One try of an HTTP request on `route`. A refusal of the node (421: it no longer holds the
/// instance by lease or does not run it; 410: it drained the instance) or a node that cannot
/// be reached is a retry.
async fn forward_once(
    shared: &Shared,
    route: &Route,
    forward: &Forward,
    method: &Method,
    body: axum::body::Bytes,
    peer: SocketAddr,
) -> Outcome<Result<reqwest::Response, reqwest::Error>> {
    let url = format!(
        "{}/t/{}{}",
        route.proxy_url, forward.tenant, forward.path_and_query
    );
    let method =
        reqwest::Method::from_bytes(method.as_str().as_bytes()).unwrap_or(reqwest::Method::GET);
    let mut request = shared.http.request(method, url).body(body);
    for (name, value) in &forward.headers {
        if hop_by_hop(name) {
            continue;
        }
        if let (Ok(n), Ok(v)) = (
            reqwest::header::HeaderName::from_bytes(name.as_str().as_bytes()),
            reqwest::header::HeaderValue::from_bytes(value.as_bytes()),
        ) {
            request = request.header(n, v);
        }
    }
    // The node's proxy reads one head per connection. The executor trusts a loopback peer's
    // forwarding header, so the client's own address is set, never taken from the client.
    request = request
        .header("connection", "close")
        .header("x-forwarded-for", peer.ip().to_string());
    match request.send().await {
        Ok(response) if matches!(response.status().as_u16(), 421 | 410) => {
            Outcome::Retry(HoldReason::Moving)
        }
        Ok(response) => Outcome::Done(Ok(response)),
        Err(e) if e.is_connect() => Outcome::Retry(HoldReason::FailedOver),
        Err(e) => Outcome::Done(Err(e)),
    }
}

fn into_axum(response: reqwest::Response) -> Response {
    let status =
        StatusCode::from_u16(response.status().as_u16()).unwrap_or(StatusCode::BAD_GATEWAY);
    let mut headers = HeaderMap::new();
    for (name, value) in response.headers() {
        if let (Ok(n), Ok(v)) = (
            HeaderName::from_bytes(name.as_str().as_bytes()),
            HeaderValue::from_bytes(value.as_bytes()),
        ) {
            if !hop_by_hop(&n) {
                headers.append(n, v);
            }
        }
    }
    let mut out = Response::new(Body::from_stream(response.bytes_stream()));
    *out.status_mut() = status;
    *out.headers_mut() = headers;
    out
}

/// `GET /metrics` on the bare base domain: the gateway's counters. The bearer is the gateway's
/// metrics token. An instance's own metrics are the executor's `/metrics` at its own host.
fn metrics(shared: &Shared, headers: &HeaderMap) -> Response {
    let Some(expected) = &shared.metrics_token else {
        return refusal(StatusCode::NOT_FOUND, "not_found", "no metrics here");
    };
    let presented = headers
        .get(header::AUTHORIZATION)
        .and_then(|v| v.to_str().ok())
        .and_then(|v| v.strip_prefix("Bearer "))
        .unwrap_or("");
    if !constant_time_eq(presented, expected) {
        return refusal(
            StatusCode::UNAUTHORIZED,
            "unauthorized",
            "the token is wrong",
        );
    }
    (
        [(header::CONTENT_TYPE, "text/plain; version=0.0.4")],
        shared.metrics.render(),
    )
        .into_response()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn host(h: &str) -> HeaderMap {
        let mut headers = HeaderMap::new();
        headers.insert(header::HOST, HeaderValue::from_str(h).unwrap());
        headers
    }

    #[test]
    fn the_host_names_the_instance() {
        let d = "hosted.test";
        assert_eq!(target_of(&host("hosted.test"), d), Target::Gateway);
        assert_eq!(target_of(&host("hosted.test:8443"), d), Target::Gateway);
        assert_eq!(
            target_of(&host("acme.hosted.test:8443"), d),
            Target::Instance("acme".into())
        );
        assert_eq!(
            target_of(&host("ACME.Hosted.Test"), d),
            Target::Instance("acme".into())
        );
        assert_eq!(target_of(&host("a.b.hosted.test"), d), Target::Unknown);
        assert_eq!(target_of(&host("evilhosted.test"), d), Target::Unknown);
        assert_eq!(target_of(&host("acme.other.test"), d), Target::Unknown);
        assert_eq!(target_of(&HeaderMap::new(), d), Target::Unknown);
    }
}
