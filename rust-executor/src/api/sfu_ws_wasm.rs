//! `sfu.*` on the web executor: `sfu.getConfig` only.
//!
//! `NeighbourhoodProxy.sfuConfig` reads it before the SDK builds a call
//! session (`Session.ts`): this node's honest answer is always `mode`
//! "mesh" — the tab hosts no SFU (str0m never reaches wasm32), so a stored
//! `designated`/`cascaded` policy would send the caller to an executor that
//! cannot serve it. The neighbourhood's own `maxMeshParticipants` is still
//! read from its config link (`config_store::stored_policy`), and
//! `iceServers` are the boot config's (`boot.iceServers`, the native
//! `sfu_ice_servers`): a relay's shared `secret` mints the caller's own
//! credential here, exactly as native's `SfuService::get_config` does.
//! Empty ICE servers mean what they mean on native: the SDK falls back to
//! public STUN.
//!
//! Every other `sfu.*` method stays in `unsupported_wasm.rs` (501): rooms,
//! joins, answers and cascade state have no meaning on a node that cannot
//! serve a call.

use serde::Deserialize;
use serde_json::Value;
use std::sync::Arc;
use ts_rs::TS;

use crate::agent::capabilities::NEIGHBOURHOOD_READ_CAPABILITY;
use crate::sfu::{config_store, SfuConfig};
use crate::types::RequestContext;

use super::guards::Guard;
use super::ws_handler::{HandlerMap, WsRpcError};

/// The caller's DID, as native `sfu_ws.rs::caller_did` resolves it: the DID a
/// minted TURN credential binds. Native's `member_did` then checks the
/// membership of every caller but the operator — and every context in the web
/// executor is the operator, so the DID alone is the gate.
fn caller_did(ctx: &RequestContext) -> Result<String, WsRpcError> {
    ctx.session
        .acts_as_did()
        .ok_or_else(|| WsRpcError::unauthorized("Caller DID not resolved"))
}

/// `sfu.getConfig` as `sfu_ws.rs::get_config` answers it, minus everything a
/// node without an SFU cannot report: no `sfuPeers`, no cascade fields, and
/// `mode` forced to "mesh" whatever the stored policy asks — that part of the
/// answer comes from the node, and this node can only join peer-to-peer.
async fn get_config(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let p: SfuNeighbourhoodParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let did = caller_did(&ctx)?;
    let now = crate::rt::time::SystemTime::now();
    let mut config = config_store::stored_policy(&p.neighbourhood_url)
        .await
        .map(|policy| policy.into_config())
        .unwrap_or_default();
    config.mode = "mesh".to_string();
    config.ice_servers = crate::config::get_global_config()
        .sfu_ice_servers
        .unwrap_or_default()
        .iter()
        .map(|server| server.for_member(&did, now))
        .collect();
    Ok(serde_json::to_value(config)?)
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    // The same method, contract and guard as native's.
    map.method::<SfuNeighbourhoodParams, SfuConfig>("sfu.getConfig", get_config)
        .read()
        .guard(Guard::Cap(NEIGHBOURHOOD_READ_CAPABILITY.clone()));
}

/// The params of `sfu.getConfig`, as native `sfu_ws.rs` declares the type
/// (the export lives there; this copy only has to name it the same for the
/// contract).
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
pub struct SfuNeighbourhoodParams {
    pub neighbourhood_url: String,
}
