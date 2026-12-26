//! `shard.*`: moving one perspective between executors (the operator's calls; see
//! [`crate::shard`]).
//!
//! - `shard.prepare { uuid, catchUp? }` checkpoints the store while writes go on and answers a
//!   token, the size and the SHA-256 of that base archive (served by `shard.chunk`); the
//!   checkpoint stays on the source until the move ends. With `catchUp` (after a base) it takes a
//!   new checkpoint without compacting, archives only the files the base lacks, names every file
//!   of the store (`keep`) and makes the new checkpoint the base.
//! - `shard.stage { uuid, source, token, bytes, sha256, keep? }` on the target pulls the base and
//!   unpacks it into a staging folder; the perspective is not opened. With `keep` the archive is
//!   a catch-up laid over the staged base.
//! - `shard.export { uuid, delta? }` closes the write gate of the perspective, waits for the writes in
//!   flight, checkpoints its store into a staging file and answers its handle, a token, the
//!   size of the archive and its SHA-256.
//! - `shard.chunk { token, offset, len }` serves a slice (at most 4 MiB, base64) of that file.
//!   With `delta` it archives only the files the base lacks, and names every file of the store
//!   (`keep`).
//! - `shard.import { handle, source, token, bytes, sha256, keep? }` pulls the archive from the
//!   source executor chunk by chunk, checks the hash and opens that perspective here. With
//!   `keep` the archive is a delta laid over the staged base.
//! - `shard.release { uuid }` removes the exported perspective, once the other side holds it.
//!   It can be repeated: a perspective that is gone is not an error.
//! - `shard.abandon { uuid }` on the target of a move that was given up: stops an import that
//!   still runs, waits for it, and removes what it left. Also repeatable.
//! - `shard.reopen { uuid }` opens the gate again and removes the staging file: the move was
//!   abandoned.
//! - `shard.stats` answers, for each perspective this executor holds, the size of its store and
//!   the writes it took since the executor started: the balancer's signal ([`crate::shard::stats`]).

use super::guards::Guard;
use super::ws_handler::{HandlerMap, NoParams, WsRpcError};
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

/// One perspective of an executor, as the balancer sees it.
#[derive(Serialize, Deserialize, TS, Debug, Clone, PartialEq, Eq)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct ShardStat {
    pub uuid: String,
    /// The size of the perspective's store folder on disk.
    #[ts(type = "number")]
    pub bytes: u64,
    /// The writes that named the perspective since the executor started.
    #[ts(type = "number")]
    pub writes: u64,
    /// `false` for a neighbourhood: it cannot move.
    pub movable: bool,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct ShardUuidParams {
    pub uuid: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct ShardPrepareParams {
    pub uuid: String,
    /// Not the first checkpoint: send only what the base lacks, and make this checkpoint the base.
    #[serde(default)]
    pub catch_up: bool,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct ShardExportParams {
    pub uuid: String,
    /// Send only what the base of `shard.prepare` does not hold.
    #[serde(default)]
    pub delta: bool,
}

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct ShardPrepared {
    /// Names the staged base archive to `shard.chunk`.
    pub token: String,
    #[ts(type = "number")]
    pub bytes: u64,
    pub sha256: String,
    /// Of a catch-up: the name of every file of the store.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub keep: Option<Vec<String>>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct ShardStageParams {
    pub uuid: String,
    /// The source executor's socket, with its credential (`ws://…/api/v1/ws?token=…`).
    pub source: String,
    pub token: String,
    #[ts(type = "number")]
    pub bytes: u64,
    pub sha256: String,
    /// Set when the archive is a catch-up over the base an earlier `shard.stage` unpacked: the
    /// name of every file of the store.
    #[serde(default)]
    pub keep: Option<Vec<String>>,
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
    /// With a delta: the name of every file of the store.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub keep: Option<Vec<String>>,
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
    /// Set when the archive is a delta over the base `shard.stage` unpacked: the name of every
    /// file of the store.
    #[serde(default)]
    pub keep: Option<Vec<String>>,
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
    let body: ShardExportParams = parse(params)?;
    let exported = transfer::export(&body.uuid, DRAIN_LIMIT, body.delta)
        .await
        .map_err(refusal)?;
    Ok(serde_json::to_value(ShardExport {
        handle: exported.handle,
        token: exported.token,
        bytes: exported.bytes,
        sha256: exported.sha256,
        keep: exported.keep,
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
        body.keep,
    )
    .await
    .map_err(refusal)?;
    Ok(serde_json::to_value(handle)?)
}

async fn prepare(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardPrepareParams = parse(params)?;
    let prepared = transfer::prepare(&body.uuid, body.catch_up)
        .await
        .map_err(refusal)?;
    Ok(serde_json::to_value(ShardPrepared {
        token: prepared.token,
        bytes: prepared.bytes,
        sha256: prepared.sha256,
        keep: prepared.keep,
    })?)
}

async fn stage(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardStageParams = parse(params)?;
    transfer::stage(
        &body.uuid,
        Source {
            url: body.source,
            token: body.token,
            bytes: body.bytes,
            sha256: body.sha256,
        },
        body.keep,
    )
    .await
    .map_err(refusal)?;
    Ok(Value::Bool(true))
}

async fn release(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardUuidParams = parse(params)?;
    transfer::release(&body.uuid).await.map_err(refusal)?;
    Ok(Value::Bool(true))
}

async fn abandon(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardUuidParams = parse(params)?;
    transfer::abandon(&body.uuid).await.map_err(refusal)?;
    Ok(Value::Bool(true))
}

async fn reopen(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ShardUuidParams = parse(params)?;
    transfer::reopen(&body.uuid);
    Ok(Value::Bool(true))
}

async fn stats(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    Ok(serde_json::to_value(crate::shard::stats::collect().await)?)
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    map.method::<NoParams, Vec<ShardStat>>("shard.stats", stats)
        .read()
        .guard(Guard::Operator);
    map.method::<ShardPrepareParams, ShardPrepared>("shard.prepare", prepare)
        .guard(Guard::Operator);
    map.method::<ShardStageParams, bool>("shard.stage", stage)
        .guard(Guard::Operator);
    map.method::<ShardExportParams, ShardExport>("shard.export", export)
        .guard(Guard::Operator);
    map.method::<ShardChunkParams, ShardChunk>("shard.chunk", chunk)
        .guard(Guard::Operator);
    map.method::<ShardImportParams, PerspectiveHandle>("shard.import", import)
        .guard(Guard::Operator);
    map.method::<ShardUuidParams, bool>("shard.release", release)
        .guard(Guard::Operator);
    map.method::<ShardUuidParams, bool>("shard.reopen", reopen)
        .guard(Guard::Operator);
    map.method::<ShardUuidParams, bool>("shard.abandon", abandon)
        .guard(Guard::Operator);
}
