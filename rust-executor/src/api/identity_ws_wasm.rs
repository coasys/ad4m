//! `identity.*` on wasm32: only `identity.status` is served — the device key
//! from the wallet and what the key-log cache knows — built by
//! [`crate::identity::status`] over the link path's `STARTED`. The rest of the
//! `identity.*` API (log writes, devices, inbox, custody, resolution) answers
//! 501 through `super::unsupported_wasm`.

use std::sync::Arc;

use serde_json::Value;

use super::guards::Guard;
use super::ws_handler::{HandlerMap, NoParams, WsRpcError};
use crate::agent::capabilities::AGENT_READ_CAPABILITY;
use crate::identity::types::IdentityStatus;
use crate::types::RequestContext;

/// `identity.status`: what the tab knows of the calling agent's identity —
/// its device keys and the binding, key record, accepted head, forks and
/// store position the link path's cache holds.
async fn status(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    Ok(serde_json::to_value(
        crate::identity::status(&ctx.acts_as()).await?,
    )?)
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    map.method::<NoParams, IdentityStatus>("identity.status", status)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
}

/// Native: an `identity.publish` / `identity.cosignIncept` frame that names a
/// member twice. Those methods answer 501 here, so there is never a refusal.
pub(crate) fn duplicate_member_refusal(_method: &str, _frame: &str) -> Option<WsRpcError> {
    None
}
