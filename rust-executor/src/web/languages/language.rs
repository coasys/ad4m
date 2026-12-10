//! The calls `crate::languages` makes through the host channel: one helper per
//! flat export, decoding the host's JSON answer into the caller's type.
//!
//! The export names are `Capability::export_name()` — the fixed table the JS
//! side mirrors; the helpers never build a string of JavaScript.

use anyhow::Error as AnyError;
use base64::prelude::*;
use serde_json::{json, Value as JsonValue};

use super::{call, call_concurrent};
use crate::languages::byte_array::ByteArray;
use crate::languages::capability::{get_capabilities, Capability};
use crate::languages::error::LanguageError;
use crate::types::{
    LinkExpression, OnlineAgent, Perspective, PerspectiveDiff, PerspectiveExpression,
};

/// `LanguageController::get_expression` through the host: `None` when the
/// language does not advertise `expression-get` (native's `typeof` guard
/// answers `null`) or the host answers `null`.
pub async fn expression_get(
    address: &str,
    expression_url: &str,
) -> Result<Option<JsonValue>, LanguageError> {
    if !get_capabilities(address).contains(&Capability::ExpressionGet) {
        return Ok(None);
    }
    let result = call_concurrent(
        address,
        Capability::ExpressionGet.export_name(),
        vec![json!(expression_url)],
    )
    .await?;
    Ok((!result.is_null()).then_some(result))
}

/// `LanguageController::expression_create` through the host: the export's
/// answer is the expression address, so the URL is `address://expression`.
pub async fn expression_create(address: &str, content: JsonValue) -> Result<String, LanguageError> {
    if !get_capabilities(address).contains(&Capability::ExpressionCreate) {
        // Native's message for a read-only language (languages/mod.rs
        // `expression_create`), kept so callers see the same error.
        return Err(LanguageError::RuntimeError {
            address: address.to_string(),
            message: "Language does not implement expression writes (no expressionCreate / expressionAddressOf)".to_string(),
        });
    }
    let result = call(
        address,
        Capability::ExpressionCreate.export_name(),
        vec![content],
    )
    .await?;
    let expression: String =
        serde_json::from_value(result).map_err(|e| LanguageError::SerializationError {
            message: format!("expressionCreate returned a non-string result: {e}"),
        })?;
    Ok(format!("{address}://{expression}"))
}

// The `Language` calls, one per capability. The capability gate is the
// caller's (`Language::has`): a helper runs only for a language that
// advertised the export, and it decodes the host's answer where native
// decoded the evaluated script's.

/// `parse_revision` of `src/languages/language.rs`, for an already-decoded
/// value: a `ByteArray` map or a plain string.
fn parse_revision(result: JsonValue) -> Result<Option<String>, AnyError> {
    if let Ok(maybe_revision) = serde_json::from_value::<Option<ByteArray>>(result.clone()) {
        Ok(maybe_revision.map(|revision| {
            let vec: Vec<u8> = revision.into();
            BASE64_STANDARD.encode(vec)
        }))
    } else {
        Ok(serde_json::from_value::<Option<String>>(result)?)
    }
}

pub async fn commit(address: &str, diff: &PerspectiveDiff) -> Result<Option<String>, AnyError> {
    let result = call(
        address,
        Capability::PerspectiveCommit.export_name(),
        vec![serde_json::to_value(diff)?],
    )
    .await?;
    parse_revision(result)
}

pub async fn sync(address: &str) -> Result<(), AnyError> {
    call(address, Capability::PerspectiveSync.export_name(), vec![]).await?;
    Ok(())
}

pub async fn current_revision(address: &str) -> Result<Option<String>, AnyError> {
    let result = call(
        address,
        Capability::PerspectiveCurrentRevision.export_name(),
        vec![],
    )
    .await?;
    parse_revision(result)
}

pub async fn render(address: &str) -> Result<Option<Perspective>, AnyError> {
    let result = call(address, Capability::PerspectiveRender.export_name(), vec![]).await?;
    Ok(serde_json::from_value(result)?)
}

/// `Language::missing` on native: `perspectiveSyncMissing(links)` — of `links`,
/// the ones the remote lacks, or `None` when the language does not know.
pub async fn missing(
    address: &str,
    links: &[LinkExpression],
) -> Result<Option<Vec<LinkExpression>>, AnyError> {
    let result = call(
        address,
        Capability::PerspectiveMissing.export_name(),
        vec![serde_json::to_value(links)?],
    )
    .await?;
    Ok(serde_json::from_value(result)?)
}

pub async fn set_local_agents(address: &str, agents: Vec<String>) -> Result<(), AnyError> {
    call(
        address,
        Capability::PeersLocal.export_name(),
        vec![json!(agents)],
    )
    .await?;
    Ok(())
}

pub async fn others(address: &str) -> Result<Vec<String>, AnyError> {
    let result = call_concurrent(address, Capability::PeersRemote.export_name(), vec![]).await?;
    Ok(serde_json::from_value::<Option<Vec<String>>>(result)?.unwrap_or_default())
}

pub async fn set_online_status(
    address: &str,
    status: &PerspectiveExpression,
) -> Result<(), AnyError> {
    call(
        address,
        Capability::TelepresenceSetStatus.export_name(),
        vec![serde_json::to_value(status)?],
    )
    .await?;
    Ok(())
}

pub async fn get_online_agents(address: &str) -> Result<Vec<OnlineAgent>, AnyError> {
    let result = call_concurrent(
        address,
        Capability::TelepresenceGetAgents.export_name(),
        vec![],
    )
    .await?;
    Ok(serde_json::from_value::<Option<Vec<OnlineAgent>>>(result)?.unwrap_or_default())
}

pub async fn send_signal(
    address: &str,
    remote_agent_did: &str,
    payload: &PerspectiveExpression,
) -> Result<(), AnyError> {
    call_concurrent(
        address,
        Capability::TelepresenceSendSignal.export_name(),
        vec![json!(remote_agent_did), serde_json::to_value(payload)?],
    )
    .await?;
    Ok(())
}

pub async fn send_broadcast(
    address: &str,
    payload: &PerspectiveExpression,
) -> Result<(), AnyError> {
    call_concurrent(
        address,
        Capability::TelepresenceSendBroadcast.export_name(),
        vec![serde_json::to_value(payload)?],
    )
    .await?;
    Ok(())
}
