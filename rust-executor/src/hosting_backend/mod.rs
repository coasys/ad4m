//! A file-backed hosting backend, for tests and the hosted-executor spike only.
//!
//! It serves the contract that a hosted executor (`wallet_backend = "shared"`,
//! `db_backend = "shared"`) already calls, read from the client code:
//!
//! | Client | Routes | File |
//! |---|---|---|
//! | `SharedWallet` (`wallet.rs`) | `GET/POST /internal/wallet/keys/{name}`, `GET /internal/wallet/keys`, `GET /internal/wallet/keys/{name}/exists` | `wallet.rs` |
//! | `SharedDb` (`db_backend.rs`) | `GET/POST /internal/db/{did}/{table}`, `GET/DELETE /internal/db/{did}/{table}/{row}` | `kv.rs` |
//! | `perspective_snapshot.rs` | `POST /internal/snapshots/presign`, then `PUT/GET /snapshots/{key}?op&exp&sig` | `snapshots.rs` |
//!
//! The executor's three URLs derive from one base: `WALLET_BACKEND_URL` is
//! `<base>/internal/wallet`, `DB_BACKEND_URL` is `<base>/internal/db`, and the snapshot
//! presign URL is `<base>/internal/snapshots/presign`, where the executor cuts `<base>` off
//! `WALLET_BACKEND_URL` at the first `/internal/`.
//!
//! **One instance per token.** Each hosted executor sends its own bearer token in the format
//! of the Coasys platform Worker ([`instance_token`]): `<instance>.<hex HMAC-SHA256 of the
//! instance under EXECUTOR_TOKEN_KEY>`. The server takes the instance from the verified token,
//! never from the path, so a token for instance A reads and writes only A's keys, rows and
//! snapshots. Whoever holds `EXECUTOR_TOKEN_KEY` can mint the token of every instance.
//!
//! **Not for production.** It holds throwaway keys in plain files, listens on loopback only
//! ([`serve`] refuses another address), and keeps the latest snapshot of each key.

pub mod instance_token;
mod kv;
mod snapshots;
mod wallet;

use axum::extract::{DefaultBodyLimit, Request, State};
use axum::http::{header, StatusCode};
use axum::middleware::{self, Next};
use axum::response::{IntoResponse, Response};
use axum::routing::{get, post};
use axum::Router;
use std::net::SocketAddr;
use std::path::{Path, PathBuf};
use std::sync::Arc;

/// Largest snapshot body the server takes.
const MAX_SNAPSHOT_BYTES: usize = 1024 * 1024 * 1024;

/// What the server runs with.
#[derive(Clone)]
pub struct HostingBackendConfig {
    /// Where the files live: `tenants/<instance>/{keys,kv}` and `snapshots/<instance>`.
    pub root: PathBuf,
    /// `EXECUTOR_TOKEN_KEY`: the key the per-instance bearer tokens are derived from.
    pub executor_token_key: String,
}

/// A running server: its address and the task that serves.
pub struct HostingBackend {
    pub addr: SocketAddr,
    pub task: tokio::task::JoinHandle<()>,
}

pub(crate) struct AppState {
    pub(crate) root: PathBuf,
    token_key: String,
    /// Signs the snapshot URLs; new at each start, so a URL does not outlive the server.
    pub(crate) signing_secret: [u8; 32],
    /// Serialises the read-modify-write of the files.
    pub(crate) files: tokio::sync::Mutex<()>,
}

pub(crate) type Shared = Arc<AppState>;

/// The instance a verified request belongs to. The token middleware sets it.
#[derive(Clone)]
pub(crate) struct Instance(pub(crate) String);

/// Encodes a name to one file-name part: percent-encoding, and `%2E` for a leading dot.
pub(crate) fn file_part(name: &str) -> Result<String, Response> {
    if name.is_empty() || name.len() > 512 || name == "." || name == ".." {
        return Err((StatusCode::BAD_REQUEST, "bad name").into_response());
    }
    let encoded = urlencoding::encode(name).into_owned();
    Ok(match encoded.strip_prefix('.') {
        Some(rest) => format!("%2E{rest}"),
        None => encoded,
    })
}

/// Writes `bytes` to `path` through a temporary file, so a reader never sees half of it.
pub(crate) fn write_atomic(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    if let Some(parent) = path.parent() {
        std::fs::create_dir_all(parent)?;
    }
    let tmp = path.with_extension(format!("tmp-{}", uuid::Uuid::new_v4()));
    std::fs::write(&tmp, bytes)?;
    std::fs::rename(&tmp, path)
}

pub(crate) fn io_error(e: std::io::Error) -> Response {
    log::warn!("hosting backend: {e}");
    (StatusCode::INTERNAL_SERVER_ERROR, "storage error").into_response()
}

/// The `/internal/*` routes take only the bearer token, and the instance is the one it names.
async fn require_token(State(state): State<Shared>, mut request: Request, next: Next) -> Response {
    let instance = request
        .headers()
        .get(header::AUTHORIZATION)
        .and_then(|v| v.to_str().ok())
        .and_then(|v| v.strip_prefix("Bearer "))
        .and_then(|token| instance_token::verify_instance_token(&state.token_key, token));
    match instance {
        Some(instance) => {
            request.extensions_mut().insert(Instance(instance));
            next.run(request).await
        }
        None => (StatusCode::UNAUTHORIZED, "bad or missing bearer token").into_response(),
    }
}

fn routes(state: Shared) -> Router<Shared> {
    let internal = Router::new()
        .route("/internal/wallet/keys", get(wallet::list_keys))
        .route(
            "/internal/wallet/keys/{name}",
            get(wallet::get_key).post(wallet::generate_key),
        )
        .route(
            "/internal/wallet/keys/{name}/exists",
            get(wallet::key_exists),
        )
        .route(
            "/internal/db/{did}/{table}",
            get(kv::list_rows).post(kv::upsert_row),
        )
        .route(
            "/internal/db/{did}/{table}/{row}",
            get(kv::get_row).delete(kv::delete_row),
        )
        .route("/internal/snapshots/presign", post(snapshots::presign))
        .route_layer(middleware::from_fn_with_state(state, require_token));
    // The presigned URLs carry their own signature, not the bearer token.
    internal.route(
        "/snapshots/{key}",
        get(snapshots::download).put(snapshots::upload),
    )
}

/// The router: every route at the root; the instance comes from the bearer token.
pub(crate) fn router(state: Shared) -> Router {
    Router::new()
        .route("/health", get(|| async { "ok" }))
        .merge(routes(state.clone()))
        .layer(DefaultBodyLimit::max(MAX_SNAPSHOT_BYTES))
        .with_state(state)
}

/// Binds `listen` (loopback only) and serves in the background.
pub async fn serve(
    config: HostingBackendConfig,
    listen: SocketAddr,
) -> Result<HostingBackend, std::io::Error> {
    if !listen.ip().is_loopback() {
        return Err(std::io::Error::new(
            std::io::ErrorKind::InvalidInput,
            "the test hosting backend listens on loopback only",
        ));
    }
    if config.executor_token_key.is_empty() {
        return Err(std::io::Error::new(
            std::io::ErrorKind::InvalidInput,
            "an empty token key would let anyone mint a token",
        ));
    }
    std::fs::create_dir_all(&config.root)?;
    let mut signing_secret = [0u8; 32];
    rand::RngCore::fill_bytes(&mut rand::thread_rng(), &mut signing_secret);
    let state = Arc::new(AppState {
        root: config.root,
        token_key: config.executor_token_key,
        signing_secret,
        files: tokio::sync::Mutex::new(()),
    });
    let listener = tokio::net::TcpListener::bind(listen).await?;
    let addr = listener.local_addr()?;
    let app = router(state);
    let task = tokio::spawn(async move {
        if let Err(e) = axum::serve(listener, app).await {
            log::error!("hosting backend stopped: {e}");
        }
    });
    Ok(HostingBackend { addr, task })
}

#[cfg(test)]
mod tests;
