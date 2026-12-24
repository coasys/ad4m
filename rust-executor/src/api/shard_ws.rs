//! `shard.*`: moving one perspective between executors (the operator's calls; see
//! [`crate::shard`]).
//!
//! - `shard.export { uuid }` closes the write gate of the perspective, waits for the writes in
//!   flight, checkpoints its store into a staging file and answers its handle, a token, the
//!   size of the archive and its SHA-256.
//! - `shard.chunk { token, offset, len }` serves a slice (at most 4 MiB, base64) of that file.
//! - `shard.import { handle, source, token, bytes, sha256 }` pulls the archive from the source
//!   executor chunk by chunk, checks the hash and opens that perspective here.
//! - `shard.release { uuid }` removes the exported perspective, once the other side holds it.
//! - `shard.reopen { uuid }` opens the gate again and removes the staging file: the move was
//!   abandoned.

use super::guards::Guard;
use super::ws_handler::{HandlerMap, WsRpcError};
use crate::shard::transfer::{self, Source};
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
    /// Names the staged archive to `shard.chunk`.
    pub token: String,
    /// The size of the tar.gz of the checkpointed store.
    #[ts(type = "number")]
    pub bytes: u64,
    /// The SHA-256 of the archive, hex.
    pub sha256: String,
    pub drain_ms: u32,
    pub checkpoint_ms: u32,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct ShardChunkParams {
    pub token: String,
    #[ts(type = "number")]
    pub offset: u64,
    #[ts(type = "number")]
    pub len: u64,
}

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct ShardChunk {
    /// The bytes, base64.
    pub data: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct ShardImportParams {
    pub handle: PerspectiveHandle,
    /// The source executor's socket, with its credential (`ws://…/api/v1/ws?token=…`).
    pub source: String,
    pub token: String,
    #[ts(type = "number")]
    pub bytes: u64,
    pub sha256: String,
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
        token: exported.token,
        bytes: exported.bytes,
        sha256: exported.sha256,
        drain_ms: exported.drain_ms as u32,
        checkpoint_ms: exported.checkpoint_ms as u32,
    })?)
}

async fn chunk(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardChunkParams = parse(params)?;
    let data = transfer::chunk(&body.token, body.offset, body.len)
        .await
        .map_err(refusal)?;
    Ok(serde_json::to_value(ShardChunk {
        data: base64::engine::general_purpose::STANDARD.encode(data),
    })?)
}

async fn import(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardImportParams = parse(params)?;
    let handle = transfer::import(
        body.handle,
        Source {
            url: body.source,
            token: body.token,
            bytes: body.bytes,
            sha256: body.sha256,
        },
    )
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
    transfer::reopen(&body.uuid);
    Ok(Value::Bool(true))
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    map.method::<ShardUuidParams, ShardExport>("shard.export", export)
        .guard(Guard::Operator);
    map.method::<ShardChunkParams, ShardChunk>("shard.chunk", chunk)
        .guard(Guard::Operator);
    map.method::<ShardImportParams, PerspectiveHandle>("shard.import", import)
        .guard(Guard::Operator);
    map.method::<ShardUuidParams, bool>("shard.release", release)
        .guard(Guard::Operator);
    map.method::<ShardUuidParams, bool>("shard.reopen", reopen)
        .guard(Guard::Operator);
}
