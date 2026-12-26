//! The snapshot routes `perspective_snapshot.rs` calls: a presign request with the bearer
//! token, then a PUT or GET on the signed URL, with no token.
//!
//! `POST /internal/snapshots/presign` with `{"operation": "put" | "get", "did": did,
//! "kind": "perspectives" | "folder"}` answers `200 {"url", "token", "key"}`. `kind` is
//! optional and defaults to `perspectives`: the executor's own backup of `perspectives/`
//! sends none. The tenant unit's full-folder snapshot sends `folder`, so the two never replace
//! each other. The reply's `token` is unused by the client (the URL carries the signature);
//! `key` is `<kind>-<did>`.
//!
//! `PUT|GET <base>/snapshots/{key}?inst=<instance>&op=put|get&exp=<unix secs>&sig=<hex>` where
//! `sig` is HMAC-SHA256 over `op\ninstance\nkey\nexp`, so the URL works for that instance only. A wrong signature, a wrong operation or an expired
//! URL is a `403`. `GET` of a key with no snapshot is `404` (the client reads that as "first
//! run"). The server keeps the latest snapshot of each key, in
//! `snapshots/<instance>/<key>.tar.gz`.

use axum::body::Bytes;
use axum::extract::{Path, Query, State};
use axum::http::{header, HeaderMap, StatusCode};
use axum::response::{IntoResponse, Response};
use axum::Extension;
use axum::Json;
use hmac::{Hmac, Mac};
use serde::Deserialize;
use serde_json::json;
use sha2::Sha256;
use std::collections::HashMap;

use super::instance_token::valid_instance;
use super::{file_part, io_error, write_atomic, Instance, Shared};

/// How long a presigned URL works.
const URL_LIFETIME_SECS: u64 = 15 * 60;

fn now_secs() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0)
}

fn mac(state: &Shared, op: &str, tenant: &str, key: &str, exp: u64) -> Hmac<Sha256> {
    let mut mac = Hmac::<Sha256>::new_from_slice(&state.signing_secret).expect("any key length");
    mac.update(format!("{op}\n{tenant}\n{key}\n{exp}").as_bytes());
    mac
}

#[derive(Deserialize)]
pub(super) struct PresignBody {
    operation: String,
    did: String,
    #[serde(default)]
    kind: Option<String>,
}

pub(super) async fn presign(
    State(state): State<Shared>,
    Extension(Instance(tenant)): Extension<Instance>,
    headers: HeaderMap,
    Json(body): Json<PresignBody>,
) -> Result<Json<serde_json::Value>, Response> {
    if body.operation != "put" && body.operation != "get" {
        return Err((StatusCode::BAD_REQUEST, "operation is put or get").into_response());
    }
    let kind = body.kind.unwrap_or_else(|| "perspectives".to_string());
    if kind != "perspectives" && kind != "folder" {
        return Err((StatusCode::BAD_REQUEST, "kind is perspectives or folder").into_response());
    }
    if body.did.is_empty() {
        return Err((StatusCode::BAD_REQUEST, "did is empty").into_response());
    }
    let key = format!("{kind}-{}", body.did);
    file_part(&key)?;
    let exp = now_secs() + URL_LIFETIME_SECS;
    let sig = hex::encode(
        mac(&state, &body.operation, &tenant, &key, exp)
            .finalize()
            .into_bytes(),
    );
    let host = headers
        .get(header::HOST)
        .and_then(|h| h.to_str().ok())
        .ok_or_else(|| (StatusCode::BAD_REQUEST, "no Host header").into_response())?;
    let url = format!(
        "http://{host}/snapshots/{}?inst={tenant}&op={}&exp={exp}&sig={sig}",
        urlencoding::encode(&key),
        body.operation
    );
    Ok(Json(json!({ "url": url, "token": "", "key": key })))
}

#[derive(Deserialize)]
pub(super) struct Signed {
    /// The instance the URL was made for; it is part of the signed text.
    inst: String,
    op: String,
    exp: u64,
    sig: String,
}

/// The file a verified URL addresses, or the `403`.
fn verify(
    state: &Shared,
    expected_op: &str,
    params: &HashMap<String, String>,
    signed: &Signed,
) -> Result<std::path::PathBuf, Response> {
    let tenant = signed.inst.as_str();
    let key = params.get("key").cloned().unwrap_or_default();
    let forbidden = || (StatusCode::FORBIDDEN, "bad or expired URL").into_response();
    if !valid_instance(tenant) || signed.op != expected_op || signed.exp < now_secs() {
        return Err(forbidden());
    }
    let sig = hex::decode(&signed.sig).map_err(|_| forbidden())?;
    mac(state, &signed.op, tenant, &key, signed.exp)
        .verify_slice(&sig)
        .map_err(|_| forbidden())?;
    Ok(state
        .root
        .join("snapshots")
        .join(tenant)
        .join(format!("{}.tar.gz", file_part(&key)?)))
}

pub(super) async fn upload(
    State(state): State<Shared>,
    Path(params): Path<HashMap<String, String>>,
    Query(signed): Query<Signed>,
    body: Bytes,
) -> Result<Json<serde_json::Value>, Response> {
    let path = verify(&state, "put", &params, &signed)?;
    let _files = state.files.lock().await;
    write_atomic(&path, &body).map_err(io_error)?;
    Ok(Json(json!({ "bytes": body.len() })))
}

pub(super) async fn download(
    State(state): State<Shared>,
    Path(params): Path<HashMap<String, String>>,
    Query(signed): Query<Signed>,
) -> Result<Response, Response> {
    let path = verify(&state, "get", &params, &signed)?;
    let _files = state.files.lock().await;
    match std::fs::read(&path) {
        Ok(bytes) => Ok((
            StatusCode::OK,
            [(header::CONTENT_TYPE, "application/gzip")],
            bytes,
        )
            .into_response()),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            Ok((StatusCode::NOT_FOUND, "no snapshot").into_response())
        }
        Err(e) => Err(io_error(e)),
    }
}
