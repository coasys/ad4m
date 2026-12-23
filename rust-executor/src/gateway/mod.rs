//! The gateway: one front door for hosted executors.
//!
//! `ad4m-executor gateway` listens where clients connect. A client presents a platform access
//! token ([`token`]); its `sub` is the tenant. The gateway checks the token **once** per
//! request or connection, finds the tenant's node through the directory ([`router`]), and
//! relays through that node's proxy (`/t/<tenant>/<path>`, [`crate::node::proxy`]). Everything
//! but the platform token goes on unchanged: the tenant executor's own authentication still
//! applies.
//!
//! - **Token channel.** `Authorization: Bearer <token>`, or the `access_token` query parameter
//!   (a browser cannot set a header on a WebSocket). The query parameter is named apart from
//!   the executor's own `token`, which goes on to the executor. The platform token is removed
//!   from what is forwarded; when it came in `Authorization`, that header is removed with it.
//!   A query parameter can end up in access logs of a proxy in front of the gateway: terminate
//!   TLS at the gateway or keep such logs off the parameter.
//! - **Hold.** A call that finds no node ready (the tenant wakes, moves, or failed over) waits
//!   at most `hold_deadline` ([`router::NodeRouter::run`]) and then ends `429 overloaded`.
//! - **Sessions.** A WebSocket is a [`session::GatewaySession`]: the gateway keeps the upstream
//!   socket and, when the tenant moves, opens a new one to the new node and replays the
//!   client's `events.watch` and live queries, so the client's socket stays open.
//! - **Metrics.** `GET /metrics` ([`fanin`]).

pub mod fanin;
pub mod router;
pub mod session;
pub mod token;

use crate::directory::client::DirectoryClient;
use crate::directory::TenantNeed;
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
use std::path::PathBuf;
use std::sync::atomic::AtomicU64;
use std::sync::Arc;
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};
use token::TokenVerifier;

/// The query parameter that carries the platform token when no header can.
pub const TOKEN_PARAM: &str = "access_token";
/// The biggest HTTP request body the gateway holds, so it can send it again to another node.
const MAX_BODY: usize = 8 * 1024 * 1024;

/// Why the gateway ended a call itself.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum GatewayError {
    /// The call waited the whole hold deadline for the tenant's node.
    #[error("overloaded: the tenant is {}, try again", .0.as_str())]
    Overloaded(HoldReason),
    /// The directory or the token refuses the tenant.
    #[error("refused: {0}")]
    Refused(String),
    #[error("failed: {0}")]
    Failed(String),
}

impl GatewayError {
    pub fn status(&self) -> StatusCode {
        match self {
            GatewayError::Overloaded(_) => StatusCode::TOO_MANY_REQUESTS,
            GatewayError::Refused(_) => StatusCode::FORBIDDEN,
            GatewayError::Failed(_) => StatusCode::BAD_GATEWAY,
        }
    }

    pub fn kind(&self) -> &'static str {
        match self {
            GatewayError::Overloaded(_) => "overloaded",
            GatewayError::Refused(_) => "refused",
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
    /// The JWKS file of the platform's token keys.
    pub jwks_path: PathBuf,
    pub issuer: String,
    pub audience: String,
    pub skew_secs: u64,
    /// How long a call waits for a node that is not ready.
    pub hold_deadline: Duration,
    /// What a tenant needs of the node that the gateway activates it on.
    pub tenant_memory_mb: u32,
    /// The bearer of `GET /metrics` (`AD4M_GATEWAY_METRICS_TOKEN`); `None`: no such route.
    pub metrics_token: Option<String>,
}

/// The `gateway` group of the config file. Secrets are not in it: the directory's gateway token
/// and the metrics token come from the environment.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case", deny_unknown_fields)]
pub struct GatewayConfigSection {
    pub listen: Option<String>,
    pub directory_url: Option<String>,
    pub jwks_path: Option<String>,
    pub issuer: Option<String>,
    pub audience: Option<String>,
    pub skew_secs: Option<u64>,
    pub hold_ms: Option<u64>,
    pub tenant_memory_mb: Option<u32>,
}

struct Shared {
    verifier: TokenVerifier,
    router: Arc<NodeRouter>,
    metrics: Arc<Metrics>,
    http: reqwest::Client,
    hold_deadline: Duration,
    metrics_token: Option<String>,
    next_conn: AtomicU64,
}

/// A running gateway.
pub struct GatewayServer {
    pub addr: SocketAddr,
    pub metrics: Arc<Metrics>,
    task: tokio::task::JoinHandle<()>,
}

impl GatewayServer {
    pub async fn start(cfg: GatewayConfig) -> Result<GatewayServer, String> {
        let verifier =
            TokenVerifier::from_file(&cfg.jwks_path, &cfg.issuer, &cfg.audience, cfg.skew_secs)?;
        let metrics = Arc::new(Metrics::default());
        let shared = Arc::new(Shared {
            verifier,
            router: Arc::new(NodeRouter::new(
                DirectoryClient::new(&cfg.directory_url, &cfg.directory_token),
                TenantNeed {
                    memory_mb: cfg.tenant_memory_mb,
                },
                metrics.clone(),
            )),
            metrics: metrics.clone(),
            // The node proxy reads one request head per connection: no pooled connection.
            http: reqwest::Client::builder()
                .pool_max_idle_per_host(0)
                .redirect(reqwest::redirect::Policy::none())
                .build()
                .map_err(|e| e.to_string())?,
            hold_deadline: cfg.hold_deadline,
            metrics_token: cfg.metrics_token,
            next_conn: AtomicU64::new(1),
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
            task,
        })
    }

    pub fn stop(self) {
        self.task.abort();
    }
}

fn now_unix() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0)
}

/// The request as the gateway forwards it: the platform token taken out.
#[derive(Clone)]
pub(crate) struct Forward {
    pub tenant: String,
    pub path_and_query: String,
    pub headers: HeaderMap,
}

/// Takes the platform token out of the request: the `Authorization` bearer, else the
/// `access_token` parameter, and returns what remains to forward.
fn split_token(uri: &axum::http::Uri, headers: &HeaderMap) -> Option<(String, Forward)> {
    let pairs: Vec<(String, String)> = uri
        .query()
        .map(|q| {
            url::form_urlencoded::parse(q.as_bytes())
                .into_owned()
                .collect()
        })
        .unwrap_or_default();
    let mut headers = headers.clone();
    let from_query = pairs
        .iter()
        .find(|(k, _)| k == TOKEN_PARAM)
        .map(|(_, v)| v.clone());
    let presented = match from_query {
        Some(token) => token,
        None => {
            let bearer = headers
                .get(header::AUTHORIZATION)?
                .to_str()
                .ok()?
                .strip_prefix("Bearer ")?
                .to_string();
            headers.remove(header::AUTHORIZATION);
            bearer
        }
    };
    let rest: Vec<_> = pairs.iter().filter(|(k, _)| k != TOKEN_PARAM).collect();
    let mut path_and_query = uri.path().to_string();
    if !rest.is_empty() {
        let mut query = url::form_urlencoded::Serializer::new(String::new());
        for (k, v) in rest {
            query.append_pair(k, v);
        }
        path_and_query.push('?');
        path_and_query.push_str(&query.finish());
    }
    Some((
        presented,
        Forward {
            tenant: String::new(),
            path_and_query,
            headers,
        },
    ))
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
    if parts.uri.path() == "/metrics" && parts.method == Method::GET {
        return metrics(&shared, &parts.uri, &parts.headers, peer).await;
    }
    let Some((presented, mut forward)) = split_token(&parts.uri, &parts.headers) else {
        shared
            .metrics
            .auth_refused
            .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        return refusal(
            StatusCode::UNAUTHORIZED,
            "unauthorized",
            "no platform token",
        );
    };
    let claims = match shared.verifier.verify(&presented, now_unix()) {
        Ok(claims) => claims,
        Err(e) => {
            shared
                .metrics
                .auth_refused
                .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            return refusal(StatusCode::UNAUTHORIZED, "unauthorized", &e.to_string());
        }
    };
    forward.tenant = claims.tenant;

    if is_websocket(&parts.headers) {
        let ws =
            match axum::extract::ws::WebSocketUpgrade::from_request_parts(&mut parts, &()).await {
                Ok(ws) => ws,
                Err(e) => return e.into_response(),
            };
        let conn = shared
            .next_conn
            .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        return session::open(
            ws,
            session::Dials {
                router: shared.router.clone(),
                metrics: shared.metrics.clone(),
                hold_deadline: shared.hold_deadline,
            },
            conn,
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
    let result =
        shared
            .router
            .run(&forward.tenant, deadline, |route| {
                let (shared, forward, method, bytes) =
                    (shared.clone(), &forward, method.clone(), bytes.clone());
                let headers = forward.headers.clone();
                let target = (forward.tenant.clone(), forward.path_and_query.clone());
                async move {
                    forward_once(&shared, &route, &target, &method, &headers, bytes, peer).await
                }
            })
            .await;
    match result {
        Ok(Ok(response)) => into_axum(response),
        Ok(Err(e)) => GatewayError::Failed(format!("the node: {e}")).into_response(),
        Err(e) => e.into_response(),
    }
}

/// One try of an HTTP request on `route`. A refusal of the node (421: it no longer holds the
/// tenant by lease; 410: it drained the tenant) or a node that cannot be reached is a retry.
async fn forward_once(
    shared: &Shared,
    route: &Route,
    (tenant, path_and_query): &(String, String),
    method: &Method,
    headers: &HeaderMap,
    body: axum::body::Bytes,
    peer: SocketAddr,
) -> Outcome<Result<reqwest::Response, reqwest::Error>> {
    let url = format!("{}/t/{tenant}{path_and_query}", route.proxy_url);
    let method =
        reqwest::Method::from_bytes(method.as_str().as_bytes()).unwrap_or(reqwest::Method::GET);
    let mut request = shared.http.request(method, url).body(body);
    for (name, value) in headers {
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

/// `GET /metrics`: the gateway's counters, and with `?tenant=<name>` the metrics of that
/// tenant's executor after them. The bearer is the gateway's metrics token; the executor's
/// `/metrics` is operator-only, so its operator credential goes in `X-Tenant-Authorization`.
async fn metrics(
    shared: &Shared,
    uri: &axum::http::Uri,
    headers: &HeaderMap,
    peer: SocketAddr,
) -> Response {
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
    let mut text = shared.metrics.render();
    let tenant = uri.query().and_then(|q| {
        url::form_urlencoded::parse(q.as_bytes())
            .find(|(k, _)| k == "tenant")
            .map(|(_, v)| v.into_owned())
    });
    if let Some(tenant) = tenant {
        let mut forwarded = HeaderMap::new();
        if let Some(auth) = headers.get("x-tenant-authorization") {
            forwarded.insert(header::AUTHORIZATION, auth.clone());
        }
        let target = (tenant.clone(), "/metrics".to_string());
        let deadline = Instant::now() + shared.hold_deadline;
        let fetched = shared
            .router
            .run(&tenant, deadline, |route| {
                let (target, forwarded) = (target.clone(), forwarded.clone());
                async move {
                    forward_once(
                        shared,
                        &route,
                        &target,
                        &Method::GET,
                        &forwarded,
                        Default::default(),
                        peer,
                    )
                    .await
                }
            })
            .await;
        let theirs = match fetched {
            Ok(Ok(response)) if response.status().is_success() => response.text().await.ok(),
            Ok(Ok(response)) => {
                return refusal(
                    StatusCode::BAD_GATEWAY,
                    "failed",
                    &format!("the tenant's metrics answered {}", response.status()),
                )
            }
            Ok(Err(e)) => return GatewayError::Failed(e.to_string()).into_response(),
            Err(e) => return e.into_response(),
        };
        if let Some(theirs) = theirs {
            text = fanin::merge(&text, &theirs);
        }
    }
    ([(header::CONTENT_TYPE, "text/plain; version=0.0.4")], text).into_response()
}
