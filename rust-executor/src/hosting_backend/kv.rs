//! The key-value routes `SharedDb` calls (`db_backend.rs`): rows addressed by namespace
//! (`did`; the executor uses `shared:platform`), table and row id, in
//! `tenants/<instance>/kv/<did>/<table>/<row>.json`, where `<instance>` is the one the bearer
//! token names.
//!
//! | Request | Reply |
//! |---|---|
//! | `GET /internal/db/{did}/{table}` | `200 {"rows": [{"rowId": id, "data": "<json text>"}, ...]}`, by row id; an unknown table is an empty list |
//! | `GET /internal/db/{did}/{table}/{row}` | `200 {"data": "<json text>"}`; `404` when missing |
//! | `POST /internal/db/{did}/{table}` body `{"rowId": id, "data": "<json text>"}` | stores or replaces the row; `200 {}` |
//! | `DELETE /internal/db/{did}/{table}/{row}` | `200 {}`, also when the row is not there |
//!
//! `data` is a string holding JSON text: the executor serialises the value itself, and the
//! backend keeps the string as it came. The client sends the path parts unescaped, so a row id
//! with a `/` cannot be addressed; the server accepts any other id.

use axum::extract::{Path, State};
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};
use axum::Extension;
use axum::Json;
use serde::Deserialize;
use serde_json::json;
use std::collections::HashMap;

use super::{file_part, io_error, write_atomic, Instance, Shared};

fn table_dir(
    state: &Shared,
    tenant: &str,
    params: &HashMap<String, String>,
) -> Result<std::path::PathBuf, Response> {
    let did = file_part(params.get("did").map(String::as_str).unwrap_or(""))?;
    let table = file_part(params.get("table").map(String::as_str).unwrap_or(""))?;
    Ok(state
        .root
        .join("tenants")
        .join(tenant)
        .join("kv")
        .join(did)
        .join(table))
}

fn row_file(
    state: &Shared,
    tenant: &str,
    params: &HashMap<String, String>,
) -> Result<std::path::PathBuf, Response> {
    let row = file_part(params.get("row").map(String::as_str).unwrap_or(""))?;
    Ok(table_dir(state, tenant, params)?.join(format!("{row}.json")))
}

pub(super) async fn list_rows(
    State(state): State<Shared>,
    Extension(Instance(tenant)): Extension<Instance>,
    Path(params): Path<HashMap<String, String>>,
) -> Result<Json<serde_json::Value>, Response> {
    let dir = table_dir(&state, &tenant, &params)?;
    let _files = state.files.lock().await;
    let mut rows: Vec<(String, String)> = Vec::new();
    if let Ok(entries) = std::fs::read_dir(&dir) {
        for entry in entries.flatten() {
            let file = entry.file_name().to_string_lossy().into_owned();
            let Some(stem) = file.strip_suffix(".json") else {
                continue;
            };
            let Ok(id) = urlencoding::decode(stem) else {
                continue;
            };
            let data = std::fs::read_to_string(entry.path()).map_err(io_error)?;
            rows.push((id.into_owned(), data));
        }
    }
    rows.sort();
    let rows: Vec<_> = rows
        .into_iter()
        .map(|(id, data)| json!({ "rowId": id, "data": data }))
        .collect();
    Ok(Json(json!({ "rows": rows })))
}

pub(super) async fn get_row(
    State(state): State<Shared>,
    Extension(Instance(tenant)): Extension<Instance>,
    Path(params): Path<HashMap<String, String>>,
) -> Result<Response, Response> {
    let path = row_file(&state, &tenant, &params)?;
    let _files = state.files.lock().await;
    match std::fs::read_to_string(&path) {
        Ok(data) => Ok(Json(json!({ "data": data })).into_response()),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            Ok((StatusCode::NOT_FOUND, "no such row").into_response())
        }
        Err(e) => Err(io_error(e)),
    }
}

#[derive(Deserialize)]
pub(super) struct UpsertBody {
    #[serde(rename = "rowId")]
    row_id: String,
    data: String,
}

pub(super) async fn upsert_row(
    State(state): State<Shared>,
    Extension(Instance(tenant)): Extension<Instance>,
    Path(params): Path<HashMap<String, String>>,
    Json(body): Json<UpsertBody>,
) -> Result<Json<serde_json::Value>, Response> {
    let mut params = params;
    params.insert("row".to_string(), body.row_id);
    let path = row_file(&state, &tenant, &params)?;
    let _files = state.files.lock().await;
    write_atomic(&path, body.data.as_bytes()).map_err(io_error)?;
    Ok(Json(json!({})))
}

pub(super) async fn delete_row(
    State(state): State<Shared>,
    Extension(Instance(tenant)): Extension<Instance>,
    Path(params): Path<HashMap<String, String>>,
) -> Result<Json<serde_json::Value>, Response> {
    let path = row_file(&state, &tenant, &params)?;
    let _files = state.files.lock().await;
    match std::fs::remove_file(&path) {
        Ok(()) => {}
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => return Err(io_error(e)),
    }
    Ok(Json(json!({})))
}
