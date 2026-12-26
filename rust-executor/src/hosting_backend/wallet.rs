//! The wallet routes `SharedWallet` calls (`wallet.rs`): the keys of the instance the bearer
//! token names, in `tenants/<instance>/keys/<name>.json`.
//!
//! | Request | Reply |
//! |---|---|
//! | `GET /internal/wallet/keys` | `200 {"keys": ["main", ...]}` |
//! | `GET /internal/wallet/keys/{name}` | `200 {"secret": base64, "public": base64}`; `404` when missing |
//! | `POST /internal/wallet/keys/{name}` | makes an Ed25519 key; `201` when new, `200` when the name already had one, and then the key stays: a second call never replaces a key, because that would change the tenant's DID |
//! | `GET /internal/wallet/keys/{name}/exists` | `200 {"exists": bool}` |
//!
//! Base64 is the standard alphabet with padding. The secret is the 32-byte Ed25519 seed the
//! executor's `did_key` takes in `from_existing_key`, the public key is its 32 bytes.

use axum::extract::{Path, State};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::Extension;
use axum::Json;
use base64::Engine;
use serde_json::json;
use std::collections::HashMap;

use super::{file_part, io_error, write_atomic, Instance, Shared};

fn key_dir(state: &Shared, tenant: &str) -> std::path::PathBuf {
    state.root.join("tenants").join(tenant).join("keys")
}

fn key_file(state: &Shared, tenant: &str, name: &str) -> Result<std::path::PathBuf, Response> {
    Ok(key_dir(state, tenant).join(format!("{}.json", file_part(name)?)))
}

pub(super) async fn list_keys(
    State(state): State<Shared>,
    Extension(Instance(tenant)): Extension<Instance>,
) -> Result<Json<serde_json::Value>, Response> {
    let _files = state.files.lock().await;
    let mut names = Vec::new();
    if let Ok(entries) = std::fs::read_dir(key_dir(&state, &tenant)) {
        for entry in entries.flatten() {
            let file = entry.file_name().to_string_lossy().into_owned();
            if let Some(stem) = file.strip_suffix(".json") {
                if let Ok(name) = urlencoding::decode(stem) {
                    names.push(name.into_owned());
                }
            }
        }
    }
    names.sort();
    Ok(Json(json!({ "keys": names })))
}

pub(super) async fn get_key(
    State(state): State<Shared>,
    Extension(Instance(tenant)): Extension<Instance>,
    Path(params): Path<HashMap<String, String>>,
) -> Result<Response, Response> {
    let name = params.get("name").cloned().unwrap_or_default();
    let path = key_file(&state, &tenant, &name)?;
    let _files = state.files.lock().await;
    match std::fs::read(&path) {
        Ok(bytes) => Ok((
            StatusCode::OK,
            [(axum::http::header::CONTENT_TYPE, "application/json")],
            bytes,
        )
            .into_response()),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            Ok((StatusCode::NOT_FOUND, "no such key").into_response())
        }
        Err(e) => Err(io_error(e)),
    }
}

pub(super) async fn generate_key(
    State(state): State<Shared>,
    Extension(Instance(tenant)): Extension<Instance>,
    Path(params): Path<HashMap<String, String>>,
) -> Result<Response, Response> {
    let name = params.get("name").cloned().unwrap_or_default();
    let path = key_file(&state, &tenant, &name)?;
    let _files = state.files.lock().await;
    if path.exists() {
        return Ok((StatusCode::OK, Json(json!({ "created": false }))).into_response());
    }
    let key = crate::wallet::Key::from(did_key::generate::<did_key::Ed25519KeyPair>(None));
    let b64 = base64::engine::general_purpose::STANDARD;
    let body = json!({
        "secret": b64.encode(&key.secret),
        "public": b64.encode(&key.public),
    });
    write_atomic(&path, body.to_string().as_bytes()).map_err(io_error)?;
    Ok((StatusCode::CREATED, Json(json!({ "created": true }))).into_response())
}

pub(super) async fn key_exists(
    State(state): State<Shared>,
    Extension(Instance(tenant)): Extension<Instance>,
    Path(params): Path<HashMap<String, String>>,
) -> Result<Json<serde_json::Value>, Response> {
    let name = params.get("name").cloned().unwrap_or_default();
    let path = key_file(&state, &tenant, &name)?;
    let _files = state.files.lock().await;
    Ok(Json(json!({ "exists": path.exists() })))
}
