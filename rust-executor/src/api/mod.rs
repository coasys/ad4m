//! API module — WebSocket RPC + minimal HTTP endpoints.
//!
//! All SDK operations go through the WebSocket at `/api/v1/ws`.
//! The only HTTP routes are health, info, `POST /api/v1/rpc` (`host.info` only) and the
//! binary audio feed.

pub mod auth;
pub mod errors;
pub mod event_interest;
pub mod events_ws;
pub mod guards;
pub mod http_rpc;
pub mod internal;
pub mod metrics;
pub mod openai_compat;
pub mod types;
pub mod ws_rpc;

#[cfg(test)]
mod tests;

// ── WS-native handler modules ──
pub mod agent_session_ws;
pub mod agent_ws;
pub mod ai_sessions_ws;
pub mod ai_ws;
pub mod config_ws;
pub mod data_ws;
pub mod expressions_ws;
pub mod host_ws;
pub mod hosting_ws;
pub mod identity_ws;
pub mod index_ws;
pub mod key_login_ws;
pub mod languages_ws;
pub mod neighbourhoods_ws;
pub mod perspective_instances_ws;
pub mod perspectives_ws;
pub mod runtime_ws;
pub mod sfu_ws;
pub mod users_ws;
pub mod ws_handler;

use crate::agent::capabilities::ListenerReach;
use crate::Ad4mConfig;
use auth::AppState;
use axum::{
    extract::DefaultBodyLimit,
    http::Method,
    response::Json,
    routing::{get, post},
    serve::{Listener, ListenerExt, TapIo},
    Extension, Router,
};
use axum_server::{accept::NoDelayAcceptor, tls_rustls::RustlsAcceptor};
use deno_core::error::AnyError;
use serde_json::json;
use std::net::SocketAddr;
use tower_http::catch_panic::CatchPanicLayer;
use tower_http::cors::{AllowOrigin, CorsLayer};

/// Build the API router.
pub fn api_router(state: AppState) -> Router {
    let cors = CorsLayer::new()
        .allow_origin(AllowOrigin::any())
        .allow_methods([
            Method::GET,
            Method::POST,
            Method::PUT,
            Method::PATCH,
            Method::DELETE,
            Method::OPTIONS,
        ])
        .allow_headers(tower_http::cors::Any)
        .expose_headers([
            "Cross-Origin-Embedder-Policy".parse().unwrap(),
            "Cross-Origin-Resource-Policy".parse().unwrap(),
            "Cross-Origin-Opener-Policy".parse().unwrap(),
            // Chrome Private Network Access — required for cross-port localhost requests
            "Access-Control-Allow-Private-Network".parse().unwrap(),
        ])
        .allow_private_network(true);

    // Chrome Private Network Access (PNA) requires this header for
    // preflight responses when a page fetches from a different local port.
    // Without it, Chrome blocks requests from localhost:3030 → localhost:12000.
    // We use axum middleware (runs after CORS layer) to ensure it appears on all responses.

    // Root info endpoint
    let root = Router::new()
        .route(
            "/",
            get(|| async {
                Json(json!({
                    "name": "AD4M Executor",
                    "version": *crate::globals::AD4M_VERSION,
                    "api": "/api/v1",
                    "transport": "websocket",
                    "ws": "/api/v1/ws"
                }))
            }),
        )
        .route("/health", get(|| async { Json(json!({"status": "ok"})) }))
        // Resource counters in the Prometheus text format, for the operator only
        .route("/metrics", get(metrics::metrics))
        // Internal platform → executor endpoint (INTERNAL_API_TOKEN auth)
        .route("/internal/shutdown", post(internal::internal_shutdown));

    // The WS handler map, shared with the MCP tools that wrap an RPC method.
    let handler_map = ws_handler::shared_handler_map();

    root.nest(
        "/api/v1",
        Router::new()
            // ── WebSocket RPC (primary client transport) ──
            .route("/ws", get(ws_rpc::ws_rpc))
            // ── The open methods over HTTP, for callers that cannot open a socket ──
            .route(
                "/rpc",
                post(http_rpc::http_rpc).layer(DefaultBodyLimit::max(http_rpc::MAX_BODY_BYTES)),
            )
            // ── HTTP-only: binary transcription feed (can't go through WS JSON) ──
            .route(
                "/ai/transcription/feed",
                post(ai_ws::feed_transcription_stream),
            ),
    )
    // ── OpenAI-compatible /v1 surface ──
    //
    // Mounted at both `/v1` (the canonical OpenAI path) and
    // `/api/v1/openai/v1` (for proxies that hard-code the `/api/v1`
    // prefix from the native AD4M surface).  Both share the same
    // handlers + AppState.
    .nest("/v1", openai_compat::router())
    .nest("/api/v1/openai/v1", openai_compat::router())
    // ── State + Middleware ──
    .with_state(state)
    .layer(Extension(handler_map))
    .layer(DefaultBodyLimit::max(10 * 1024 * 1024)) // 10MB default
    .layer(CatchPanicLayer::new())
    .layer(cors)
}

/// The API router for one listener, marked with who can connect to it.
///
/// Every listener the executor binds goes through here, so the auth extractors know whether
/// a caller without a token is on this machine. Without an admin credential that caller is
/// the operator on a loopback listener, and anonymous on any other (#1059). The reach comes
/// from the bound socket itself, so no call site can mark a listener with an address it did
/// not bind.
pub fn listener_router(
    state: AppState,
    listener: &tokio::net::TcpListener,
) -> std::io::Result<Router> {
    let addr = listener.local_addr()?;
    let reach = ListenerReach::of(&addr);
    if reach == ListenerReach::Network && state.admin_credential.is_none() {
        log::warn!(
            "API on {addr} is reachable from the network and no --admin-credential is set. \
             Callers there without a token can only request a capability, check whether \
             multi-user mode is on and sign up and log in when it is; they are not the operator. Set an admin credential to \
             administer this executor remotely."
        );
    }
    Ok(api_router(state).layer(Extension(reach)))
}

/// The API's cleartext listener: Nagle's algorithm is off on every connection it accepts
/// (`send_at_once`).
pub(crate) type ApiTcpListener = TapIo<tokio::net::TcpListener, fn(&mut tokio::net::TcpStream)>;

/// Turns Nagle's algorithm off on an accepted connection. The WebSocket writes small frames
/// back to back (an `events.watch` reply, then the next call's reply); with the algorithm on,
/// the second waits for the client's delayed ACK of the first, about 40 ms on Linux.
fn send_at_once(stream: &mut tokio::net::TcpStream) {
    if let Err(e) = stream.set_nodelay(true) {
        log::warn!("API: could not set TCP_NODELAY on a connection: {e}");
    }
}

/// The API's listeners, bound, each with the router marked from its own socket.
pub(crate) struct ApiListeners {
    /// Cleartext HTTP and WebSocket.
    pub http: (ApiTcpListener, Router),
    /// HTTPS and WSS, when TLS is configured and its port could be bound.
    pub https: Option<(std::net::TcpListener, Router)>,
}

/// Binds the API's listeners. With TLS the cleartext listener is on 127.0.0.1 and the TLS
/// one on 0.0.0.0; without, the cleartext listener is on 127.0.0.1 unless `localhost` is
/// false.
pub(crate) async fn bind_api_listeners(
    state: AppState,
    port: u16,
    localhost: bool,
    tls_port: Option<u16>,
) -> std::io::Result<ApiListeners> {
    let address: [u8; 4] = if localhost || tls_port.is_some() {
        [127, 0, 0, 1]
    } else {
        [0, 0, 0, 0]
    };
    let listener = tokio::net::TcpListener::bind(SocketAddr::from((address, port))).await?;
    let app = listener_router(state.clone(), &listener)?;

    let https = match tls_port {
        None => None,
        Some(tls_port) => {
            match tokio::net::TcpListener::bind(SocketAddr::from(([0, 0, 0, 0], tls_port))).await {
                Ok(tls_listener) => {
                    let tls_app = listener_router(state, &tls_listener)?;
                    // axum-server serves a std socket; `into_std` leaves it non-blocking.
                    Some((tls_listener.into_std()?, tls_app))
                }
                // As before, a TLS listener that cannot start does not stop the cleartext one.
                Err(e) => {
                    log::error!(
                        "API HTTPS listener on port {tls_port} could not start: {e}. The remote \
                         API is unavailable: the cleartext listener is on 127.0.0.1:{port} \
                         because TLS is configured. Free port {tls_port} and restart the \
                         executor to restore remote access."
                    );
                    None
                }
            }
        }
    };

    Ok(ApiListeners {
        http: (listener.tap_io(send_at_once), app),
        https,
    })
}

/// Start the API server (HTTP + WebSocket).
pub async fn start_server(config: Ad4mConfig) -> Result<(), AnyError> {
    // Set global SMTP config for email verification
    crate::config::set_smtp_config(config.smtp_config.clone())?;

    let port = config
        .port
        .ok_or_else(|| deno_core::anyhow::anyhow!("API port not configured"))?;
    let state = AppState {
        admin_credential: config.admin_credential.clone(),
    };

    // A bad certificate or key is not fatal: the API keeps serving on 127.0.0.1,
    // as when the HTTPS bind fails. The launcher embeds the executor and relies
    // on this. It starts with a broken TLS path so the user can fix it on the
    // Hosting page.
    let rustls_config = match &config.tls {
        Some(tls_config) => match axum_server::tls_rustls::RustlsConfig::from_pem_file(
            &tls_config.cert_file_path,
            &tls_config.key_file_path,
        )
        .await
        {
            Ok(rustls_config) => Some(rustls_config),
            Err(e) => {
                log::error!(
                    "API HTTPS listener on port {} not started: TLS config error for \
                     certificate {} and key {}: {e}. The remote API is unavailable: the \
                     cleartext listener is on 127.0.0.1:{port} because TLS is configured. Fix \
                     the TLS settings and restart the executor to restore remote access.",
                    tls_config.tls_port,
                    tls_config.cert_file_path,
                    tls_config.key_file_path,
                );
                None
            }
        },
        None => None,
    };

    let ApiListeners {
        http: (listener, app),
        https,
    } = bind_api_listeners(
        state,
        port,
        // With TLS configured, cleartext stays on loopback even when the certificate failed.
        config.localhost.unwrap_or(true) || config.tls.is_some(),
        // Only bind the TLS port when there is a certificate to serve on it.
        rustls_config
            .as_ref()
            .and(config.tls.as_ref().map(|tls| tls.tls_port)),
    )
    .await
    .map_err(|e| {
        // Exit 80: a supervisor picks another port and starts the executor again.
        crate::exit::StartRefused::new(
            crate::exit::ExitReason::BindFailed,
            format!("The API cannot listen on port {port}: {e}"),
        )
    })?;

    // `config.port` may be 0. The file records the port the listener actually
    // bound, which is what `ad4m-executor init --reset` reads before it wipes
    // the folder. No data directory: nothing to record (unit tests).
    let bound = listener
        .local_addr()
        .map_err(|e| deno_core::anyhow::anyhow!("the API listener has no local address: {e}"))?;
    if let Some(dir) = config
        .app_data_path
        .as_deref()
        .filter(|dir| !dir.is_empty())
    {
        let path = std::path::Path::new(dir).join("executor-port");
        std::fs::write(&path, bound.port().to_string()).map_err(|e| {
            deno_core::anyhow::anyhow!(
                "cannot record the bound API port in {}: {e}",
                path.display()
            )
        })?;
    }

    // The listeners are bound before these lines. Test harnesses (tests/js startExecutor) take
    // the cleartext "API server starting on" line as the server being ready, so it is logged
    // with and without TLS.
    if let (Some((tls_listener, tls_app)), Some(rustls_config)) = (https, rustls_config) {
        let tls_port = tls_listener.local_addr()?.port();
        log::info!(
            "Starting API server (HTTPS) on {}",
            tls_listener.local_addr()?
        );

        tokio::spawn(async move {
            // `NoDelayAcceptor` under TLS: Nagle's algorithm off, as `send_at_once` does
            // for the cleartext listener.
            axum_server::from_tcp(tls_listener)
                .acceptor(RustlsAcceptor::new(rustls_config).acceptor(NoDelayAcceptor::new()))
                .serve(tls_app.into_make_service_with_connect_info::<SocketAddr>())
                .await
                // Same reasoning as the MCP HTTPS listener: the cleartext API
                // below is bound to 127.0.0.1 because TLS is *configured*, not
                // because this task bound. If it fails, the API has no remote
                // surface, and "TLS server error" is not a sentence an operator
                // maps to that outage.
                .unwrap_or_else(|e| {
                    log::error!(
                        "API HTTPS listener on port {tls_port} stopped: {e}. The remote API is \
                         now unavailable: the cleartext listener is on 127.0.0.1:{port} because \
                         TLS is configured. Free port {tls_port} and restart the executor to \
                         restore remote access."
                    )
                });
        });
    }
    log::info!("API server starting on http://{bound}/api/v1");

    // The peer address reaches `ws_rpc`: `user.sessionChallenge` budgets by it.
    axum::serve(
        listener,
        app.into_make_service_with_connect_info::<SocketAddr>(),
    )
    .await?;

    Ok(())
}
