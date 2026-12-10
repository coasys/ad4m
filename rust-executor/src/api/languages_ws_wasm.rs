//! `language.*` on the web executor: `language.get`, the
//! install-by-address request, and `language.applyTemplate`, which templates
//! a source-only language and publishes it to the language language. The
//! other language methods stay unregistered — raw publish, removal and
//! settings writes have no web path in this slice, so they answer
//! method-not-found as before.

use serde::Deserialize;
use serde_json::Value;
use std::sync::Arc;
use ts_rs::TS;

use crate::agent::capabilities::*;
use crate::languages::LanguageController;
use crate::types::*;

use super::guards::Guard;
use super::ws_handler::{HandlerMap, ParamExt, WsRpcError};

/// `language.get`, as `languages_ws.rs::get_language` runs it on native:
/// install through `language_by_ref` when the address is not loaded yet —
/// the meta's proof and author verified there, the source's hash checked —
/// then the `LanguageHandle`.
async fn get_language(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let address = params.require_str("address")?;
    let controller = LanguageController::global_instance();

    if !controller.is_language_loaded(&address).await {
        controller.language_by_ref(&address).await.map_err(|e| {
            let msg = match &e {
                crate::languages::error::LanguageError::LoadError { message, .. } => {
                    message.clone()
                }
                other => other.to_string(),
            };
            WsRpcError::internal(msg)
        })?;
    }

    if controller.is_language_loaded(&address).await {
        let name = controller.get_language_name(&address).await;
        let settings = controller.get_settings_public(&address).await;
        let settings_str = if settings.is_null() {
            None
        } else {
            Some(serde_json::to_string(&settings).unwrap_or_default())
        };

        let (constructor_icon_json, icon_json, settings_icon_json) =
            controller.get_language_icons(&address).await;

        let constructor_icon =
            constructor_icon_json.and_then(|j| serde_json::from_str::<Icon>(&j).ok());
        let icon = icon_json.and_then(|j| serde_json::from_str::<Icon>(&j).ok());
        let settings_icon = settings_icon_json.and_then(|j| serde_json::from_str::<Icon>(&j).ok());

        return Ok(serde_json::to_value(LanguageHandle {
            address,
            name,
            settings: settings_str,
            constructor_icon,
            icon,
            settings_icon,
        })?);
    }

    Err(WsRpcError::not_found(format!(
        "Language not loaded: {}",
        address
    )))
}

/// `language.applyTemplate`, as `languages_ws.rs::apply_template` runs it on
/// native, without the DNA step (`language_host::install::
/// apply_template_and_publish`). The bundle is loaded before the answer, so
/// the caller's next `neighbourhood.publish` finds it registered.
async fn apply_template(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: super::types::ApplyTemplateRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let template_map: serde_json::Map<String, Value> = serde_json::from_str(&body.template_data)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid template_data JSON: {}", e)))?;
    let (address, name) = crate::language_host::install::apply_template_and_publish(
        &body.source_language_hash,
        template_map,
    )
    .await
    .map_err(WsRpcError::internal)?;
    Ok(serde_json::to_value(LanguageRef { address, name })?)
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    map.method::<super::types::ApplyTemplateRequest, LanguageRef>(
        "language.applyTemplate",
        apply_template,
    )
    .long()
    .guard(Guard::Cap(LANGUAGE_CREATE_CAPABILITY.clone()));
    // `.long()`, as on native: the call installs the language on demand —
    // fetch, hash check, evaluate — which the default client window does not
    // outlast.
    map.method::<LanguageAddressParams, LanguageHandle>("language.get", get_language)
        .read()
        .long()
        .guard(Guard::Cap(LANGUAGE_READ_CAPABILITY.clone()));
}

// ── Contracts ──
// The same param shape as `languages_ws.rs::LanguageAddressParams`; its
// TS side is generated from the native file, unchanged here.

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct LanguageAddressParams {
    pub address: String,
}
