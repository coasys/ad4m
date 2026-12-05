//! `runtime.*` on the web executor: `runtime.linkLanguageTemplates` only.
//!
//! The templates are the boot seed's `knownLinkLanguages`, each with the meta
//! the language language serves for it, the same answer as native's
//! `runtime_ws.rs::get_link_language_templates`. A client that shares a space
//! reads this list first (WE's SpaceStore: `knownLinkLanguageTemplates`).
//! Adding and removing templates, and the other `runtime.*` methods, stay
//! unregistered here and answer method-not-found.

use serde_json::Value;
use serde_json::Value as JsonValue;
use std::sync::Arc;

use crate::agent::capabilities::*;
use crate::languages::LanguageController;
use crate::types::{LanguageMeta, RequestContext};

use super::guards::Guard;
use super::ws_handler::{HandlerMap, NoParams, WsRpcError};

/// The seed's link language templates. Empty for a boot with no seed.
fn known_link_languages() -> Vec<String> {
    crate::web::boot::seed()
        .map(|seed| seed.known_link_languages)
        .unwrap_or_default()
}

/// A language language meta expression as a `LanguageMeta`, the way native's
/// `get_language_expression` builds it: the author from the envelope, the
/// address from the request, the data parsed when it is JSON text, and
/// `templated` false when the data does not say.
pub(crate) fn meta_from_expression(address: &str, expression: &JsonValue) -> LanguageMeta {
    let author = expression
        .get("author")
        .and_then(|v| v.as_str())
        .unwrap_or("")
        .to_string();
    let data = expression
        .get("data")
        .cloned()
        .unwrap_or(JsonValue::Object(serde_json::Map::new()));
    let data = match &data {
        JsonValue::String(text) => serde_json::from_str::<JsonValue>(text).unwrap_or(data),
        _ => data,
    };
    let mut meta: LanguageMeta = serde_json::from_value(data).unwrap_or_default();
    meta.author = author;
    meta.address = address.to_string();
    if meta.templated.is_none() {
        meta.templated = Some(false);
    }
    meta
}

/// Every known link language template with its meta. A template whose meta
/// cannot be read is left out with a warning, as on native (`language_metas`).
async fn get_link_language_templates(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let controller = LanguageController::global_instance();
    let addresses = known_link_languages();
    let reads = addresses
        .iter()
        .map(|address| controller.get_language_expression(address));
    let metas: Vec<LanguageMeta> = futures::future::join_all(reads)
        .await
        .into_iter()
        .zip(&addresses)
        .filter_map(|(read, address)| match read {
            Ok(Some(expression)) => Some(meta_from_expression(address, &expression)),
            Ok(None) => {
                log::warn!("No meta for language {address}: not in the language language");
                None
            }
            Err(e) => {
                log::warn!("No meta for language {address}: {e}");
                None
            }
        })
        .collect();
    Ok(serde_json::to_value(metas)?)
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    // The same method, contract and guard as native's.
    map.method::<NoParams, Vec<LanguageMeta>>(
        "runtime.linkLanguageTemplates",
        get_link_language_templates,
    )
    .read()
    .guard(Guard::Cap(
        RUNTIME_KNOWN_LINK_LANGUAGES_READ_CAPABILITY.clone(),
    ));
}
