//! `shard.*`: moving one perspective between executors (the operator's calls; see
//! [`crate::shard`]).
//!
//! - `shard.export { uuid }` closes the write gate of the perspective, waits for the writes in
//!   flight and answers its handle and the archive of its checkpointed store (base64).
//! - `shard.import { handle, archive }` opens that perspective here.
//! - `shard.release { uuid }` removes the exported perspective, once the other side holds it.
//! - `shard.reopen { uuid }` opens the gate again: the move was abandoned.

use super::guards::Guard;
use super::ws_handler::{HandlerMap, WsRpcError};
use crate::shard::{gate, transfer};
use crate::types::{PerspectiveHandle, RequestContext};
use base64::Engine;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::sync::Arc;
use std::time::Duration;
use ts_rs::TS;

/// How long the export waits for writes in flight before it gives up.
const DRAIN_LIMIT: Duration = Duration::from_secs(10);

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct ShardUuidParams {
    pub uuid: String,
}

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct ShardExport {
    pub handle: PerspectiveHandle,
    /// The tar.gz of the checkpointed store, base64.
    pub archive: String,
    pub archive_bytes: u32,
    pub drain_ms: u32,
    pub checkpoint_ms: u32,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct ShardImportParams {
    pub handle: PerspectiveHandle,
    /// The tar.gz of the checkpointed store, base64.
    pub archive: String,
}

fn parse<T: serde::de::DeserializeOwned>(params: Value) -> Result<T, WsRpcError> {
    serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {e}")))
}

fn refusal(message: String) -> WsRpcError {
    if message.contains("not found") {
        WsRpcError::not_found(message)
    } else {
        WsRpcError::conflict(message)
    }
}

async fn export(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardUuidParams = parse(params)?;
    let exported = transfer::export(&body.uuid, DRAIN_LIMIT)
        .await
        .map_err(refusal)?;
    Ok(serde_json::to_value(ShardExport {
        handle: exported.handle,
        archive_bytes: exported.archive.len() as u32,
        archive: base64::engine::general_purpose::STANDARD.encode(&exported.archive),
        drain_ms: exported.drain_ms as u32,
        checkpoint_ms: exported.checkpoint_ms as u32,
    })?)
}

async fn import(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardImportParams = parse(params)?;
    let archive = base64::engine::general_purpose::STANDARD
        .decode(body.archive.as_bytes())
        .map_err(|e| WsRpcError::bad_request(format!("the archive is not base64: {e}")))?;
    let handle = transfer::import(body.handle, archive)
        .await
        .map_err(refusal)?;
    Ok(serde_json::to_value(handle)?)
}

async fn release(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardUuidParams = parse(params)?;
    transfer::release(&body.uuid).await.map_err(refusal)?;
    Ok(Value::Bool(true))
}

async fn reopen(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardUuidParams = parse(params)?;
    gate::reopen(&body.uuid);
    Ok(Value::Bool(true))
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    map.method::<ShardUuidParams, ShardExport>("shard.export", export)
        .guard(Guard::Operator);
    map.method::<ShardImportParams, PerspectiveHandle>("shard.import", import)
        .guard(Guard::Operator);
    map.method::<ShardUuidParams, bool>("shard.release", release)
        .guard(Guard::Operator);
    map.method::<ShardUuidParams, bool>("shard.reopen", reopen)
        .guard(Guard::Operator);
}
