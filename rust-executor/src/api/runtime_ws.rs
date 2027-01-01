//! Runtime WS-native handlers.

use base64::Engine;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use std::sync::Arc;
use ts_rs::TS;

use crate::agent::capabilities::*;
use crate::agent::AgentService;
use crate::globals::{AD4M_COMMIT, AD4M_VERSION};
use crate::holochain_service::get_holochain_service;
use crate::languages::LanguageController;
use crate::runtime_service::notification_access::{
    caller_may_manage, granted_after_update, owner_may_read,
};
use crate::runtime_service::RuntimeService;
use crate::types::domain::{ComputeLogEntry, ImportResult};
use crate::types::{
    LanguageMeta, PerspectiveExpression, RequestContext, RuntimeInfo, SentMessage, RUNTIME_FEATURES,
};
use crate::types::{Notification, NotificationView};

use super::guards::Guard;
use super::perspectives_ws::get_perspective_or_404;
use super::types::{
    AddAgentInfosRequest, ExportRequest, FriendsListRequest, HostRate, ImportRequest,
    LinkLanguageTemplatesRequest, NotificationGrantRequest, NotificationInput,
    NotificationUpdateInput, OpenLinkRequest, SetHostRatesRequest, SetStatusRequest,
    SetUnytMembraneProofRequest, UnytVersionInfo, VerifySignatureRequest,
};
use super::ws_handler::{HandlerMap, NoParams, ParamExt, WsRpcError};

async fn get_runtime_info(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    // The universe descriptor does not need an agent: a fresh executor reports it too, so a
    // client can key its tokens and caches on the seed hash before `agent.generate`.
    // Read before the agent lock: the descriptor takes the runtime service's lock.
    let universe = crate::runtime_service::universe_info();
    let info = AgentService::with_global_instance(|agent_service| {
        Ok::<RuntimeInfo, WsRpcError>(RuntimeInfo {
            is_initialized: agent_service.is_initialized(),
            is_unlocked: agent_service.is_unlocked(),
            ad4m_executor_version: AD4M_VERSION.clone(),
            ad4m_executor_commit: AD4M_COMMIT.clone(),
            features: RUNTIME_FEATURES.iter().map(|f| f.to_string()).collect(),
            universe,
        })
    })?;
    Ok(serde_json::to_value(info)?)
}

/// Answers `true`, then starts the graceful stop with `reason` once the answer is on its way.
fn stop_after_answer(reason: crate::exit::ExitReason) -> Result<Value, WsRpcError> {
    tokio::spawn(async move {
        tokio::time::sleep(std::time::Duration::from_millis(500)).await;
        crate::exit::request_shutdown(reason);
    });
    Ok(Value::Bool(true))
}

/// `runtime.quit`: stop, exit 0.
async fn quit_runtime(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    stop_after_answer(crate::exit::ExitReason::Stopped)
}

/// `runtime.restart`: stop, exit 75; the supervisor starts the executor again.
async fn restart_runtime(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    stop_after_answer(crate::exit::ExitReason::RestartRequested)
}

/// `runtime.setLogFilter { filter, ttlSeconds? }`: log `filter` (`ws_rpc=debug,sfu=debug`)
/// over the startup filter for `ttlSeconds` (default 1800, at most 14400), then revert by
/// itself. An empty `filter` reverts at once.
async fn set_log_filter(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: SetLogFilterParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let ttl = body
        .ttl_seconds
        .map(|secs| std::time::Duration::from_secs(u64::from(secs)))
        .unwrap_or(crate::log_filter::DEFAULT_TTL);
    let status = crate::log_filter::state()
        .set_override(&body.filter, ttl)
        .map_err(WsRpcError::bad_request)?;
    Ok(serde_json::to_value(LogFilter::from(status))?)
}

/// `runtime.logFilter`: the filter in force, the startup filter and when an override reverts.
async fn log_filter(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let status = crate::log_filter::state().status();
    Ok(serde_json::to_value(LogFilter::from(status))?)
}

/// `runtime.logTail { lines }`: the newest lines of the log files (at most 2000).
async fn log_tail(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: LogTailParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let dir = crate::log_files::log_dir().ok_or_else(|| {
        WsRpcError::conflict(
            "no-log-file: this executor logs to stdout; start it with --log-dir to read its log",
        )
    })?;
    let lines = crate::log_files::tail(dir, body.lines as usize)
        .map_err(|e| WsRpcError::internal(format!("Cannot read the log file: {e}")))?;
    Ok(serde_json::to_value(LogTail { lines })?)
}

async fn set_status(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let _ = params;
    Err(WsRpcError::internal(
        "Runtime status update not implemented",
    ))
}

async fn open_link(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: OpenLinkRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    if !body.url.starts_with("http://") && !body.url.starts_with("https://") {
        return Err(WsRpcError::bad_request(
            "URL must start with http:// or https://",
        ));
    }

    // Block opening URLs pointing to localhost/private IPs to prevent SSRF
    let url_lower = body.url.to_lowercase();
    let host_part = url_lower
        .trim_start_matches("http://")
        .trim_start_matches("https://");
    let host = host_part.split('/').next().unwrap_or("");
    let host_no_port = host.split(':').next().unwrap_or("");
    if host_no_port == "localhost"
        || host_no_port == "127.0.0.1"
        || host_no_port == "0.0.0.0"
        || host_no_port == "::1"
        || host_no_port.starts_with("10.")
        || host_no_port.starts_with("192.168.")
        || host_no_port.starts_with("169.254.")
    {
        return Err(WsRpcError::bad_request(
            "Cannot open URLs pointing to localhost or private networks",
        ));
    }

    #[cfg(target_os = "macos")]
    std::process::Command::new("open")
        .arg(&body.url)
        .spawn()
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    #[cfg(target_os = "linux")]
    std::process::Command::new("xdg-open")
        .arg(&body.url)
        .spawn()
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    #[cfg(target_os = "windows")]
    std::process::Command::new("cmd")
        .args(["/C", "start", &body.url])
        .spawn()
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(true))
}

async fn export_data(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ExportRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    match body.export_type.as_str() {
        "db" => {
            let json_data = crate::db_backend::db_backend()
                .export_all_to_json()
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
            let json_string = serde_json::to_string_pretty(&json_data)
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
            std::fs::write(&body.file_path, json_string)
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
        }
        "perspective" => {
            let uuid = body.perspective_uuid.as_deref().ok_or_else(|| {
                WsRpcError::bad_request("perspective_uuid required for perspective export")
            })?;
            // The guard admits apps, which reach only the unowned and the main agent's
            // perspectives: the rule `Guard::Owns` applies (a "db" export names none).
            let perspective =
                super::perspectives_ws::get_perspective_with_access(uuid, &ctx).await?;
            // The export is the caller's backup of the perspective: their own `Local`
            // links go with it, and the links that wait for a check or failed one,
            // each with its verdict. The file does not name the caller: a restore names
            // them as the `owner` of the `Local` links.
            let links = perspective
                .for_caller(&ctx.acts_as())
                .with_unadmitted()
                .get_links(&crate::types::LinkQuery::default())
                .await
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
            let snapshot = crate::types::domain::Perspective { links };
            let json_string = serde_json::to_string_pretty(&snapshot)
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
            std::fs::write(&body.file_path, json_string)
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
        }
        other => {
            return Err(WsRpcError::bad_request(format!(
                "Unknown export type: {}",
                other
            )))
        }
    }

    Ok(Value::Bool(true))
}

async fn import_data(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: ImportRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    match body.import_type.as_str() {
        "db" => {
            let data = std::fs::read_to_string(&body.file_path)
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
            let json_data: serde_json::Value =
                serde_json::from_str(&data).map_err(|e| WsRpcError::bad_request(e.to_string()))?;
            let main_agent_did = AgentService::with_global_instance(|a| a.did.clone());
            let result = crate::db_backend::db_backend()
                .import_from_json(json_data, main_agent_did.as_deref())
                .map_err(|e| WsRpcError::internal(e.to_string()))?;
            Ok(serde_json::to_value(result).map_err(|e| WsRpcError::internal(e.to_string()))?)
        }
        "perspective" => {
            let uuid = body.perspective_uuid.as_deref().ok_or_else(|| {
                WsRpcError::bad_request("perspective_uuid required for perspective import")
            })?;
            // The guard admits only the operator, who may import into any
            // perspective on the executor — including a managed user's —
            // so `get_perspective_with_access` admits it unconditionally.
            let perspective =
                super::perspectives_ws::get_perspective_with_access(uuid, &ctx).await?;
            // The `local` links go to the private store of the owner the operator names: an
            // agent of this executor.
            if let Some(owner) = body.owner.as_deref() {
                if !crate::identity::is_local_agent(owner) {
                    return Err(WsRpcError::bad_request(format!(
                        "owner {owner} is not an agent of this executor"
                    )));
                }
            }
            let stats = perspective
                .import_links_file(std::path::Path::new(&body.file_path), body.owner.as_deref())
                .await
                .map_err(|e| {
                    // A file the store refuses is the caller's input: 400. A failure of
                    // the load itself (disk, worker, parser) is the executor's: 500.
                    if e.downcast_ref::<crate::perspectives::sparql_store::ImportRefused>()
                        .is_some()
                    {
                        WsRpcError::bad_request(e.to_string())
                    } else {
                        WsRpcError::internal(e.to_string())
                    }
                })?;
            Ok(serde_json::to_value(RuntimeImportPerspectiveResult {
                imported: stats.imported,
                covered: stats.covered,
                skipped: stats.skipped,
            })?)
        }
        other => Err(WsRpcError::bad_request(format!(
            "Unknown import type: {}. Use 'db' or 'perspective'.",
            other
        ))),
    }
}

async fn restart_holochain(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let config = crate::config::get_global_config();
    if !config.run_holochain.unwrap_or(true) {
        return Err(WsRpcError::bad_request(
            "Holochain is disabled on this executor (run_holochain=false)",
        ));
    }
    // Shuts the running conductor down, waits for its port, and starts it again
    // from the stored config. The same path the Unyt space override uses.
    crate::holochain_service::HolochainService::restart_service()
        .await
        .map_err(|e| WsRpcError::internal(format!("Holochain restart failed: {e}")))?;
    Ok(Value::Bool(true))
}

async fn verify_signature(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: VerifySignatureRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let result = crate::agent::signatures::verify_string_signed_by_did(
        &body.did,
        &body.data,
        &body.signed_data,
    )
    .map_err(|e| WsRpcError::internal(e.to_string()))?;
    Ok(Value::Bool(result))
}

// ── Friends & Messages ──
// The friend list and the outbox belong to the main agent; a user session has
// neither of its own here, so it may not read or change them.

async fn list_friends(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let friends = RuntimeService::with_global_instance(|runtime| {
        Ok::<Vec<String>, WsRpcError>(runtime.get_friends())
    })?;
    Ok(serde_json::to_value(friends)?)
}

async fn get_friend_status(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let _ = params.require_str("did")?;
    Err(WsRpcError::not_implemented("Friend status not implemented"))
}

async fn add_friends(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: FriendsListRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let friends = RuntimeService::with_global_instance(|runtime| {
        runtime.add_friend(body.dids);
        Ok::<Vec<String>, WsRpcError>(runtime.get_friends())
    })?;
    Ok(serde_json::to_value(friends)?)
}

async fn remove_friends(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: FriendsListRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let friends = RuntimeService::with_global_instance(|runtime| {
        runtime.remove_friend(body.dids);
        Ok::<Vec<String>, WsRpcError>(runtime.get_friends())
    })?;
    Ok(serde_json::to_value(friends)?)
}

/// Not implemented: nothing delivers an outbox message, and the outbox has no owner, so every
/// user could read every other user's messages through `runtime.outbox`. The params are still
/// checked against the contract.
async fn send_friend_message(
    params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let _: RuntimeSendFriendMessageParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    Err(WsRpcError::not_implemented(
        "Direct messages are not implemented: there is no delivery and no per-user outbox",
    ))
}

async fn get_inbox(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    Ok(serde_json::json!([]))
}

async fn get_outbox(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let outbox = RuntimeService::with_global_instance(|runtime| runtime.get_outbox());
    Ok(serde_json::to_value(outbox).unwrap_or_default())
}

// ── Notifications ──
//
// Grant, update and delivery rules: `runtime_service::notification_access`.

/// The caller's DID and the main agent's. A managed user's session acts as
/// the user; every other session acts as the main agent (the operator).
struct Dids {
    caller: String,
    main_agent: String,
}

fn notification_dids(ctx: &RequestContext) -> Result<Dids, WsRpcError> {
    let main_agent = AgentService::with_global_instance(|a| a.did.clone())
        .ok_or_else(|| WsRpcError::internal("Agent not initialized"))?;
    // A user session always carries its DID.
    let caller = ctx
        .user_did()
        .map_or_else(|| main_agent.clone(), str::to_string);
    Ok(Dids { caller, main_agent })
}

/// Refuses a perspective the caller may not query, or `owner_did` may not
/// read.
async fn check_notification_perspectives(
    perspective_ids: &[String],
    owner_did: &str,
    dids: &Dids,
    ctx: &RequestContext,
) -> Result<(), WsRpcError> {
    for uuid in perspective_ids {
        ctx.require(&perspective_query_capability(vec![uuid.clone()]))
            .map_err(WsRpcError::forbidden)?;

        let perspective = match get_perspective_or_404(uuid).await {
            Ok(perspective) => perspective,
            // A missing perspective holds no data, and delivery checks access
            // again when it fires. The operator still sees every id before
            // approving a main-agent notification.
            Err(e) if e.code == 404 && owner_did == dids.main_agent => continue,
            Err(e) => return Err(e),
        };
        let handle = perspective.persisted.snapshot();
        if !owner_may_read(owner_did, &dids.main_agent, &handle) {
            return Err(WsRpcError::forbidden(format!(
                "Access denied: the notification owner cannot read perspective {}",
                uuid
            )));
        }
    }
    Ok(())
}

/// The stored notification `id`, if the caller may update or delete it.
/// Another user's notification reads as not found.
fn notification_for_caller(id: &str, dids: &Dids) -> Result<Notification, WsRpcError> {
    crate::db_backend::db_backend()
        .get_notification(id.to_string())
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .filter(|notification| caller_may_manage(notification, &dids.caller, &dids.main_agent))
        .ok_or_else(|| WsRpcError::not_found(format!("Notification {} not found", id)))
}

async fn list_notifications(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let dids = notification_dids(&ctx)?;
    let notifications: Vec<NotificationView> = crate::db_backend::db_backend()
        .get_notifications_for_owner(&dids.caller)
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .iter()
        .map(Notification::view)
        .collect();

    Ok(serde_json::to_value(notifications)?)
}

async fn create_notification(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: NotificationInput = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let dids = notification_dids(&ctx)?;
    check_notification_perspectives(&body.perspective_ids, &dids.caller, &dids, &ctx).await?;

    let domain_input = crate::types::domain::NotificationInput {
        description: body.description,
        app_name: body.app_name,
        app_url: body.app_url,
        app_icon_path: body.app_icon_path.unwrap_or_default(),
        trigger: body.trigger,
        perspective_ids: body.perspective_ids,
        webhook_url: body.webhook_url,
        webhook_auth: body.webhook_auth,
    };

    let managed_user = dids.caller != dids.main_agent;
    let id = RuntimeService::request_install_notification(domain_input, dids.caller, managed_user)
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::String(id))
}

async fn update_notification(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let id = params.require_str("id")?;
    let body: NotificationUpdateInput = serde_json::from_value(params.clone())
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let dids = notification_dids(&ctx)?;
    let stored = notification_for_caller(&id, &dids)?;
    check_notification_perspectives(&body.perspective_ids, &stored.owner_did, &dids, &ctx).await?;
    let webhook_auth = stored
        .webhook_auth_after_update(&body.webhook_url, body.webhook_auth)
        .map_err(|refusal| WsRpcError::bad_request(refusal.to_string()))?;

    let notification = Notification {
        id: id.clone(),
        description: body.description,
        app_name: body.app_name,
        app_url: body.app_url,
        app_icon_path: body.app_icon_path.unwrap_or_default(),
        trigger: body.trigger,
        perspective_ids: body.perspective_ids,
        webhook_url: body.webhook_url,
        webhook_auth,
        granted: granted_after_update(&stored, &dids.caller, &dids.main_agent),
        owner_did: stored.owner_did,
    };

    crate::db_backend::db_backend()
        .update_notification(id, &notification)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(true))
}

async fn grant_notification(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let id = params.require_str("id")?;
    let body: NotificationGrantRequest = serde_json::from_value(params.clone())
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let mut updated = crate::db_backend::db_backend()
        .get_notification(id.clone())
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .ok_or_else(|| WsRpcError::not_found(format!("Notification {} not found", id)))?;
    updated.granted = body.granted;

    crate::db_backend::db_backend()
        .update_notification(id, &updated)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(true))
}

async fn delete_notification(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let id = params.require_str("id")?;
    notification_for_caller(&id, &notification_dids(&ctx)?)?;
    crate::db_backend::db_backend()
        .remove_notification(id)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(true))
}

// ── Link Language Templates ──

/// Every known link-language template with its meta, so a client choosing
/// one needs no `language.meta` call per template.
async fn get_link_language_templates(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let addresses =
        RuntimeService::with_global_instance(|runtime| runtime.get_know_link_languages());
    let metas = LanguageController::global_instance()
        .language_metas(&addresses)
        .await;
    Ok(serde_json::to_value(metas)?)
}

async fn add_link_language_templates(
    params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let body: LinkLanguageTemplatesRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let templates = RuntimeService::with_global_instance(|runtime| {
        runtime.add_know_link_language(body.addresses);
        Ok::<Vec<String>, WsRpcError>(runtime.get_know_link_languages())
    })?;
    Ok(serde_json::to_value(templates)?)
}

async fn remove_link_language_templates(
    params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let body: LinkLanguageTemplatesRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let templates = RuntimeService::with_global_instance(|runtime| {
        runtime.remove_know_link_language(body.addresses);
        Ok::<Vec<String>, WsRpcError>(runtime.get_know_link_languages())
    })?;
    Ok(serde_json::to_value(templates)?)
}

// ── Holochain ──

async fn get_hc_agent_infos(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let config = crate::config::get_global_config();
    if !config.run_holochain.unwrap_or(true) {
        return Err(WsRpcError::bad_request(
            "Holochain is disabled on this executor (run_holochain=false)",
        ));
    }

    let hc = get_holochain_service().await;
    let infos = hc
        .agent_infos()
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    Ok(serde_json::to_value(infos)?)
}

async fn add_hc_agent_infos(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let config = crate::config::get_global_config();
    if !config.run_holochain.unwrap_or(true) {
        return Err(WsRpcError::bad_request(
            "Holochain is disabled on this executor (run_holochain=false)",
        ));
    }

    let body: AddAgentInfosRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;

    let hc = get_holochain_service().await;
    hc.add_agent_infos(body.agent_infos)
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(true))
}

async fn get_network_metrics(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let config = crate::config::get_global_config();
    if !config.run_holochain.unwrap_or(true) {
        return Err(WsRpcError::bad_request(
            "Holochain is disabled on this executor (run_holochain=false)",
        ));
    }

    let hc = get_holochain_service().await;
    let metrics = hc
        .get_network_metrics()
        .await
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    Ok(Value::String(metrics))
}

async fn get_free_hosting_enabled(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let enabled = crate::db_backend::db_backend()
        .get_free_hosting_enabled()
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    Ok(Value::Bool(enabled))
}

async fn set_free_hosting_enabled(
    params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let enabled = params
        .get("enabled")
        .and_then(|v| v.as_bool())
        .ok_or_else(|| WsRpcError::bad_request("'enabled' boolean required"))?;

    crate::db_backend::db_backend()
        .set_free_hosting_enabled(enabled)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(enabled))
}

async fn get_tls_domain(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    Ok(Value::Null)
}

async fn get_compute_log(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let Some(agent_did) = compute_log_agent(params.opt_str("userDid"), &ctx)? else {
        // No agent named: an empty log.
        return Ok(serde_json::json!([]));
    };
    let since = params.opt_str("since");
    let limit = params.get("limit").and_then(|l| l.as_i64()).unwrap_or(100);

    let logs = crate::db_backend::db_backend()
        .get_compute_log(&agent_did, since.as_deref(), limit)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(serde_json::to_value(logs).unwrap_or_default())
}

/// Whose compute log a `runtime.computeLog` call reads, by agent DID. `requested` is the DID
/// of the user whose log to read. A user session reads only its own log, and an omitted
/// `userDid` means its own. The operator may read any user's log; an app on the main agent
/// is not the operator and names no user. `None`: the operator named no user.
fn compute_log_agent(
    requested: Option<String>,
    ctx: &RequestContext,
) -> Result<Option<String>, WsRpcError> {
    if ctx.user_did().is_none() && requested.is_some() && !ctx.is_operator() {
        return Err(WsRpcError::forbidden(
            "Only the operator may read a user's compute log",
        ));
    }
    match (ctx.user_did().map(str::to_string), requested) {
        (Some(own), Some(requested)) if requested != own => Err(WsRpcError::forbidden(
            "A user session may read only its own compute log",
        )),
        (Some(own), _) => Ok(Some(own)),
        (None, requested) => Ok(requested),
    }
}

async fn set_host_rates(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: SetHostRatesRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let rates = validate_host_rates(body.rates)?;

    crate::db_backend::db_backend()
        .set_host_rates(&rates)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;

    Ok(Value::Bool(true))
}

fn validate_host_rates(rates: Vec<HostRate>) -> Result<Vec<(String, f64)>, WsRpcError> {
    let mut seen = std::collections::HashSet::new();
    rates
        .into_iter()
        .enumerate()
        .map(|(i, r)| {
            if r.description.is_empty() || !r.price_in_hot.is_finite() || r.price_in_hot < 0.0 {
                return Err(WsRpcError::bad_request(format!(
                    "Rate {} needs a description and a non-negative priceInHOT",
                    i
                )));
            }
            // `description` is the table's primary key.
            if !seen.insert(r.description.clone()) {
                return Err(WsRpcError::bad_request(format!(
                    "Rate {} repeats description '{}'",
                    i, r.description
                )));
            }
            Ok((r.description, r.price_in_hot))
        })
        .collect()
}

async fn get_host_rates(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let rates: Vec<HostRate> = crate::db_backend::db_backend()
        .get_host_rates()
        .map_err(|e| WsRpcError::internal(e.to_string()))?
        .into_iter()
        .map(|(description, price_in_hot)| HostRate {
            description,
            price_in_hot,
        })
        .collect();

    Ok(serde_json::to_value(rates)?)
}

/// Stores the membrane proof for the Unyt alliance DNA, then installs the DNA
/// in the background: installation waits for Holochain and can outlast the call.
/// `runtime.unytVersionInfo` reports the outcome.
async fn set_unyt_membrane_proof(
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    // A second install path next to `runtime.unytJoin`: the same guard (A1).
    require_admin_credential(&ctx)?;
    let body: SetUnytMembraneProofRequest = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    if body.proof.is_empty() {
        return Err(WsRpcError::bad_request("'proof' must not be empty"));
    }
    // The install decodes it later and, if that fails, installs without a proof.
    if let Err(e) = base64::engine::general_purpose::STANDARD.decode(&body.proof) {
        return Err(WsRpcError::bad_request(format!(
            "'proof' is not valid base64: {}",
            e
        )));
    }

    crate::unyt_service::set_membrane_proof(&body.proof)
        .map_err(|e| WsRpcError::internal(e.to_string()))?;
    tokio::spawn(async {
        match crate::unyt_service::ensure_installed().await {
            Ok(()) => log::info!("Unyt alliance DNA installed after membrane proof was set"),
            Err(e) => log::error!("Failed to install Unyt alliance DNA: {}", e),
        }
    });

    Ok(Value::Bool(true))
}

async fn unyt_version_info(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let (installed, bundled) = crate::unyt_service::version_info();
    Ok(serde_json::to_value(UnytVersionInfo {
        installed,
        bundled,
        install_error: crate::unyt_service::install_error(),
    })?)
}

// ── Unyt wallet and join ──

fn unyt_err(e: impl std::fmt::Display) -> WsRpcError {
    let msg = e.to_string();
    if msg.contains("Holochain is not running") || msg.contains("Holochain service not available") {
        WsRpcError::conflict(msg)
    } else {
        WsRpcError::internal(msg)
    }
}

/// The executor's Unyt agent key (created in lair on first call). The hosting index asks the
/// joining service for a membrane proof for this key.
async fn unyt_agent_key(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let key = crate::unyt_service::get_or_create_agent_key()
        .await
        .map_err(unyt_err)?;
    Ok(Value::String(key))
}

/// Destructive Unyt-only reset; never resets the AD4M agent.
async fn unyt_reset(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    require_admin_credential(&ctx)?;
    let key = crate::unyt_service::reset().await.map_err(unyt_err)?;
    Ok(Value::String(key))
}

/// Takes the hosting index's provision (`request-membrane-proof` answer), authenticates it,
/// stores config and proof as one value, and installs or re-installs the alliance DNA with it.
async fn unyt_join(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    require_admin_credential(&ctx)?;
    let body: UnytJoinParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let result = crate::unyt_join::join(&body.provision, body.replace.unwrap_or(false))
        .await
        .map_err(|e| {
            let msg = e.to_string();
            if e.downcast_ref::<crate::unyt_join::ReplaceNeeded>()
                .is_some()
                || msg.contains("Holochain")
            {
                WsRpcError::conflict(msg)
            } else {
                WsRpcError::bad_request(format!("provision refused: {msg}"))
            }
        })?;
    Ok(serde_json::to_value(result)?)
}

/// Network seed, DNA hash, peers and own ledger of the Unyt alliance cell.
async fn unyt_status(_params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let settings = crate::db_backend::db_backend();
    let setting = |k: &str| settings.get_setting(k).ok().flatten();
    let provision = crate::unyt_join::stored_provision();
    let config = crate::unyt_service::joining_config();
    let cell = crate::unyt_service::live_alliance_cell().await;
    let dna_hash = cell
        .as_ref()
        .ok()
        .map(|c| c.dna_hash().to_string())
        .or_else(|| setting("unyt_dna_hash"));
    let (installed, bundled) = crate::unyt_service::version_info();

    let mut peers: Option<u32> = None;
    if let (Some(hash), Some(hc)) = (
        dna_hash.as_deref(),
        crate::holochain_service::interface::maybe_get_holochain_service().await,
    ) {
        if let Ok(dna) = holochain::prelude::DnaHash::try_from(hash) {
            let core = dna.get_raw_32();
            let b64url = base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(core);
            let b64 = base64::engine::general_purpose::STANDARD.encode(core);
            if let Ok(infos) = hc.agent_infos().await {
                let me = setting("unyt_agent_key");
                let me_core = me
                    .as_deref()
                    .and_then(|k| holochain::prelude::AgentPubKey::try_from(k).ok())
                    .map(|k| {
                        base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(k.get_raw_32())
                    });
                let count = infos
                    .iter()
                    .filter(|i| i.contains(&b64url) || i.contains(&b64))
                    .filter(|i| me_core.as_ref().is_none_or(|m| !i.contains(m.as_str())))
                    .count();
                peers = Some(count as u32);
            }
        }
    }
    let (ledger, ledger_error) = match cell {
        Ok(cell) => match crate::unyt_service::get_ledger_for_cell(cell).await {
            Ok(l) => (Some(l), None),
            Err(e) => (None, Some(e.to_string())),
        },
        // A saved hash without a readable cell is not a healthy wallet: report why.
        Err(e) if dna_hash.is_some() => (None, Some(e.to_string())),
        Err(_) => (None, None),
    };
    Ok(serde_json::to_value(UnytStatus {
        installed,
        bundled,
        install_error: crate::unyt_service::install_error(),
        agent_key: setting("unyt_agent_key"),
        network_seed: config.network_seed,
        expected_dna_hash: provision.as_ref().map(|p| p.dna_hash.clone()),
        dna_hash,
        joined: provision.is_some(),
        bootstrap_url: config.bootstrap_url,
        peers,
        ledger,
        ledger_error,
    })?)
}

async fn unyt_wallet_balance(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    crate::unyt_service::get_ledger().await.map_err(unyt_err)
}

async fn unyt_wallet_history(
    params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let body: RuntimeUnytWalletHistoryParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    crate::unyt_service::get_history(
        body.page.map(u64::from),
        body.per_page.map(u64::from).unwrap_or(50),
    )
    .await
    .map_err(unyt_err)
}

async fn unyt_hot_agent_pubkey(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let key = crate::unyt_service::whoami().await.map_err(unyt_err)?;
    Ok(Value::String(key))
}

/// The funds-moving and wallet-removing calls (A1): registered `.local_only()`, and here the
/// tokenless loopback operator (an executor without an admin credential, where any local
/// process or web page is the operator) is refused too. Only the admin credential may.
pub(crate) fn require_admin_credential(ctx: &RequestContext) -> Result<(), WsRpcError> {
    match ctx.session.operator_source() {
        Some(crate::agent::session::OperatorSource::Credential) => Ok(()),
        _ => Err(WsRpcError::forbidden(
            "this call moves funds or replaces the wallet: it needs the admin credential",
        )),
    }
}

async fn unyt_send_hot(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    require_admin_credential(&ctx)?;
    let body: RuntimeUnytSendHotParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    if body.recipient.is_empty() || body.amount.is_empty() {
        return Err(WsRpcError::bad_request(
            "'recipient' and 'amount' must not be empty",
        ));
    }
    if !crate::unyt_service::is_positive_decimal_amount(&body.amount) {
        return Err(WsRpcError::bad_request(
            "'amount' must be a positive decimal number, like 12 or 0.5",
        ));
    }
    if holochain::prelude::AgentPubKey::try_from(body.recipient.as_str()).is_err() {
        return Err(WsRpcError::bad_request(
            "'recipient' is not a Holochain agent key (uhCAk…)",
        ));
    }
    let hash = crate::hosting_payout::send_one(body.recipient, body.amount)
        .await
        .map_err(unyt_err)?;
    Ok(Value::String(hash))
}

/// The proposals other agents made to this executor's Unyt cell that wait for a commitment:
/// what a payer lists before `runtime.unytCommit`.
async fn unyt_incoming_proposals(
    _params: Value,
    _ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    let proposals = crate::unyt_service::incoming_proposals()
        .await
        .map_err(unyt_err)?;
    Ok(Value::Array(proposals))
}

/// Commits this executor's Unyt cell to an incoming proposal: the payer's step of a payment
/// (the host then accepts it and credits the user). It moves funds, so it needs the admin
/// credential like `runtime.unytSendHot`.
async fn unyt_commit(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    require_admin_credential(&ctx)?;
    let body: RuntimeUnytCommitParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    if body.proposal.is_empty() {
        return Err(WsRpcError::bad_request("'proposal' must not be empty"));
    }
    if holochain::prelude::ActionHash::try_from(body.proposal.as_str()).is_err() {
        return Err(WsRpcError::bad_request(
            "'proposal' is not an action hash (uhCkk…)",
        ));
    }
    let hash = crate::hosting_payout::commit_one(body.proposal)
        .await
        .map_err(|e| {
            if e.to_string().contains("waits for this wallet") {
                WsRpcError::not_found(e.to_string())
            } else {
                unyt_err(e)
            }
        })?;
    Ok(Value::String(hash))
}

/// Sets up a private test network as its progenitor: credit-limit rules, global definition
/// and the HF unit. Only the executor whose Unyt key is the DNA's `progenitor_pubkey` may do it.
async fn unyt_initialize_network(
    _params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    require_admin_credential(&ctx)?;
    crate::unyt_testnet::initialize_network()
        .await
        .map_err(unyt_err)
}

async fn unyt_reinstall_dna(_params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    require_admin_credential(&ctx)?;
    crate::unyt_service::reinstall().await.map_err(unyt_err)?;
    Ok(Value::Bool(true))
}

/// `unyt_pow` refusals onto wire codes: a malformed or over-limit challenge is
/// 400, an expired one is 400 with `code: "pow_expired"` in `error.data` — a
/// client maps exactly it to a fresh challenge — no run for the key is 404, a
/// second run 409, a worker failure 500.
fn pow_err(e: crate::unyt_pow::UnytPowError) -> WsRpcError {
    use crate::unyt_pow::UnytPowError::*;
    match e {
        BadRequest(m) => WsRpcError::bad_request(m),
        Expired(m) => {
            WsRpcError::bad_request(m).with_data(serde_json::json!({ "code": "pow_expired" }))
        }
        NotFound(m) => WsRpcError::not_found(m),
        Conflict(m) => WsRpcError::conflict(m),
        Internal(m) => WsRpcError::internal(m),
    }
}

/// The agent key a `powStatus`/`powCancel` call acts on: `agentKey` when given
/// (another key's run stays inspectable), else the executor's stored Unyt key.
fn pow_agent_key(agent_key: Option<String>) -> Result<Option<String>, WsRpcError> {
    match agent_key {
        Some(key) => Ok(Some(key)),
        None => crate::db_backend::db_backend()
            .get_setting("unyt_agent_key")
            .map_err(|e| WsRpcError::internal(format!("reading the unyt key setting: {e}"))),
    }
}

/// `runtime.unytPowStart`: check the index's challenge, then solve it for this
/// executor's Unyt agent key on `unyt_pow`'s worker threads. Only the operator
/// may spend the machine's CPU on it.
async fn unyt_pow_start(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    require_admin_credential(&ctx)?;
    let body: UnytPowStartParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    crate::unyt_pow::check_challenge(&body.challenge).map_err(pow_err)?;
    let agent_key = crate::unyt_service::get_or_create_agent_key()
        .await
        .map_err(unyt_err)?;
    // `start` can wait, bounded, for the run it replaces to drain its workers:
    // it runs on the blocking pool, not an async worker (like the other
    // blocking RPCs — see get_perspective_or_404). Its admission re-reads the
    // stored key under the registry lock directly before the run lands: a
    // start that waited out a wallet reset is refused instead of hashing for
    // a key the wallet no longer has. A reset landing after the admission is
    // caught by the reset's own `cancel`.
    let status = crate::rt::spawn_blocking(move || {
        crate::unyt_pow::solvers().start(&agent_key, body.challenge, |current| {
            crate::db_backend::db_backend()
                .get_setting("unyt_agent_key")
                .unwrap_or(None)
                .as_deref()
                == Some(current)
        })
    })
    .await
    .map_err(|e| WsRpcError::internal(format!("pow start task failed: {e}")))?
    .map_err(pow_err)?;
    Ok(serde_json::to_value(status)?)
}

/// `runtime.unytPowStatus`: the run the executor is or was solving, `null` when
/// none was started or the executor has no Unyt key.
async fn unyt_pow_status(params: Value, _ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    let body: UnytPowKeyParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    match pow_agent_key(body.agent_key)? {
        Some(key) => Ok(serde_json::to_value(
            crate::unyt_pow::solvers().status(&key),
        )?),
        None => Ok(Value::Null),
    }
}

/// `runtime.unytPowCancel`: stop the run the executor is solving at every
/// worker's next nonce.
async fn unyt_pow_cancel(params: Value, ctx: Arc<RequestContext>) -> Result<Value, WsRpcError> {
    require_admin_credential(&ctx)?;
    let body: UnytPowKeyParams = serde_json::from_value(params)
        .map_err(|e| WsRpcError::bad_request(format!("Invalid params: {}", e)))?;
    let Some(key) = pow_agent_key(body.agent_key)? else {
        return Err(WsRpcError::not_found("the executor has no unyt agent key"));
    };
    let status = crate::unyt_pow::solvers().cancel(&key).map_err(pow_err)?;
    Ok(serde_json::to_value(status)?)
}

pub fn register_ws_handlers(map: &mut HandlerMap) {
    // Every caller may read it, with or without capabilities.
    map.method::<NoParams, RuntimeInfo>("runtime.info", get_runtime_info)
        .read()
        .guard(Guard::Open);
    // A stop from elsewhere would leave the machine with no executor until someone is at it.
    map.method::<NoParams, bool>("runtime.quit", quit_runtime)
        .local_only()
        .guard(Guard::Executor(RUNTIME_QUIT_CAPABILITY.clone()));
    // Answers, then exits 75: the supervisor (the desktop app, systemd) starts it again.
    // Without a supervisor that is a stop, so it stays on this machine like `runtime.quit`.
    map.method::<NoParams, bool>("runtime.restart", restart_runtime)
        .local_only()
        .guard(Guard::Operator);
    map.method::<LogTailParams, LogTail>("runtime.logTail", log_tail)
        .read()
        .guard(Guard::Operator);
    map.method::<SetLogFilterParams, LogFilter>("runtime.setLogFilter", set_log_filter)
        .guard(Guard::Operator);
    map.method::<NoParams, LogFilter>("runtime.logFilter", log_filter)
        .read()
        .guard(Guard::Operator);
    // Always errors: status updates have no implementation yet. The contract
    // is the SDK's call.
    map.method::<SetStatusRequest, bool>("runtime.setStatus", set_status)
        .guard(Guard::Cap(RUNTIME_MY_STATUS_UPDATE_CAPABILITY.clone()));
    // Opens a browser on the executor's host.
    map.method::<OpenLinkRequest, bool>("runtime.openLink", open_link)
        .guard(Guard::Operator);
    // Read or write any path on the host and the whole executor database. A perspective export
    // also checks the perspective's owner in the handler. Neither is local only: an operator
    // from a key login moves the data folder from anywhere.
    map.method::<ExportRequest, bool>("runtime.exportData", export_data)
        .guard(Guard::Executor(AGENT_UPDATE_CAPABILITY.clone()));
    // An import writes rows as they are in the file: notifications with their `granted` flag
    // and `owner_did`, users with their password hashes — or, for `type: "perspective"`,
    // every link of a snapshot into any perspective on the executor. Only the operator
    // imports, as only the operator grants notifications. A perspective import adds links
    // new to the perspective in one commit, and refuses the whole file otherwise (see
    // `SparqlStore::import_links_file`). Nothing is sent to the link language.
    map.method::<ImportRequest, RuntimeImportResult>("runtime.importData", import_data)
        .long()
        .guard(Guard::Operator);
    map.method::<NoParams, bool>("runtime.restartHolochain", restart_holochain)
        .long()
        .guard(Guard::Operator);
    map.method::<VerifySignatureRequest, bool>("runtime.verifySignature", verify_signature)
        .read()
        .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // Always `null`, open to every caller.
    map.method::<NoParams, Option<String>>("runtime.tlsDomain", get_tls_domain)
        .read()
        .guard(Guard::Open);
    // A user reads only its own log, and only the operator names another user's; the handler
    // checks a named `userDid`.
    map.method::<RuntimeComputeLogParams, Vec<ComputeLogEntry>>(
        "runtime.computeLog",
        get_compute_log,
    )
    .read()
    .guard(Guard::Cap(AGENT_READ_CAPABILITY.clone()));
    // Friends & messages: the friend list and the outbox belong to the main agent.
    map.method::<NoParams, Vec<String>>("runtime.friends", list_friends)
        .read()
        .guard(Guard::Executor(RUNTIME_FRIENDS_READ_CAPABILITY.clone()));
    map.method::<FriendsListRequest, Vec<String>>("runtime.addFriends", add_friends)
        .guard(Guard::Executor(RUNTIME_FRIENDS_CREATE_CAPABILITY.clone()));
    map.method::<FriendsListRequest, Vec<String>>("runtime.removeFriends", remove_friends)
        .guard(Guard::Executor(RUNTIME_FRIENDS_DELETE_CAPABILITY.clone()));
    // Always errors: friend status has no implementation yet. Users get the 501 too.
    map.method::<RuntimeFriendStatusParams, Option<PerspectiveExpression>>(
        "runtime.friendStatus",
        get_friend_status,
    )
    .read()
    .guard(Guard::Cap(RUNTIME_FRIEND_STATUS_READ_CAPABILITY.clone()));
    map.method::<RuntimeSendFriendMessageParams, bool>(
        "runtime.sendFriendMessage",
        send_friend_message,
    )
    .guard(Guard::Executor(RUNTIME_MESSAGES_CREATE_CAPABILITY.clone()));
    // Always empty: the inbox has no implementation yet. Users get the empty list too.
    map.method::<NoParams, Vec<PerspectiveExpression>>("runtime.inbox", get_inbox)
        .read()
        .guard(Guard::Cap(RUNTIME_MESSAGES_READ_CAPABILITY.clone()));
    map.method::<NoParams, Vec<SentMessage>>("runtime.outbox", get_outbox)
        .read()
        .guard(Guard::Executor(RUNTIME_MESSAGES_READ_CAPABILITY.clone()));
    // Notifications: each caller's own (`notification_dids`); the handlers check the
    // perspectives a notification names and who may change a stored one.
    map.method::<NoParams, Vec<NotificationView>>("runtime.notifications", list_notifications)
        .read()
        .guard(Guard::Cap(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<NotificationInput, String>("runtime.createNotification", create_notification)
        .guard(Guard::Cap(AGENT_UPDATE_CAPABILITY.clone()));
    map.method::<RuntimeUpdateNotificationParams, bool>(
        "runtime.updateNotification",
        update_notification,
    )
    .guard(Guard::Cap(AGENT_UPDATE_CAPABILITY.clone()));
    // Approving a notification is the operator's: an app must not approve the notification
    // it created, and a managed user holds no admin credential.
    map.method::<RuntimeGrantNotificationParams, bool>(
        "runtime.grantNotification",
        grant_notification,
    )
    .guard(Guard::Operator);
    map.method::<RuntimeNotificationIdParams, bool>(
        "runtime.deleteNotification",
        delete_notification,
    )
    .guard(Guard::Cap(AGENT_UPDATE_CAPABILITY.clone()));
    // Link language templates, with their metas. The executor's list, which users read too.
    map.method::<NoParams, Vec<LanguageMeta>>(
        "runtime.linkLanguageTemplates",
        get_link_language_templates,
    )
    .read()
    .guard(Guard::Cap(
        RUNTIME_KNOWN_LINK_LANGUAGES_READ_CAPABILITY.clone(),
    ));
    // The executor's templates, offered to every user.
    map.method::<LinkLanguageTemplatesRequest, Vec<String>>(
        "runtime.addLinkLanguageTemplates",
        add_link_language_templates,
    )
    .guard(Guard::Executor(
        RUNTIME_KNOWN_LINK_LANGUAGES_CREATE_CAPABILITY.clone(),
    ));
    map.method::<LinkLanguageTemplatesRequest, Vec<String>>(
        "runtime.removeLinkLanguageTemplates",
        remove_link_language_templates,
    )
    .guard(Guard::Executor(
        RUNTIME_KNOWN_LINK_LANGUAGES_DELETE_CAPABILITY.clone(),
    ));
    // Holochain. The conductor's peer records and metrics, which users read too.
    map.method::<NoParams, Vec<String>>("runtime.hcAgentInfos", get_hc_agent_infos)
        .read()
        .guard(Guard::Cap(RUNTIME_HC_AGENT_INFO_READ_CAPABILITY.clone()));
    // Injects peer records into the executor's Holochain conductor.
    map.method::<AddAgentInfosRequest, bool>("runtime.addHcAgentInfos", add_hc_agent_infos)
        .guard(Guard::Executor(
            RUNTIME_HC_AGENT_INFO_CREATE_CAPABILITY.clone(),
        ));
    map.method::<NoParams, String>("runtime.networkMetrics", get_network_metrics)
        .read()
        .guard(Guard::Cap(RUNTIME_HC_AGENT_INFO_READ_CAPABILITY.clone()));
    // Hosting flags. Every caller may read it, with or without capabilities.
    map.method::<NoParams, bool>("runtime.freeHostingEnabled", get_free_hosting_enabled)
        .read()
        .guard(Guard::Open);
    map.method::<RuntimeSetFreeHostingEnabledParams, bool>(
        "runtime.setFreeHostingEnabled",
        set_free_hosting_enabled,
    )
    // A billing decision for the whole executor: the operator, or a grant on the main agent
    // that holds every capability (#1328). An app with a narrower grant gets 403.
    .guard(Guard::Executor(ALL_CAPABILITY.clone()));
    // The executor's rates and Unyt version, which users read too.
    map.method::<NoParams, Vec<HostRate>>("runtime.hostRates", get_host_rates)
        .read()
        .guard(Guard::Cap(RUNTIME_HOSTING_READ_CAPABILITY.clone()));
    map.method::<SetHostRatesRequest, bool>("runtime.setHostRates", set_host_rates)
        .guard(Guard::Operator);
    map.method::<SetUnytMembraneProofRequest, bool>(
        "runtime.setUnytMembraneProof",
        set_unyt_membrane_proof,
    )
    .local_only()
    .guard(Guard::Operator);
    map.method::<NoParams, UnytVersionInfo>("runtime.unytVersionInfo", unyt_version_info)
        .read()
        .guard(Guard::Cap(RUNTIME_HOSTING_READ_CAPABILITY.clone()));
    map.method::<NoParams, String>("runtime.unytAgentKey", unyt_agent_key)
        .guard(Guard::Operator);
    // A1: moving funds and removing the wallet cell stay on this machine, and need the admin
    // credential (the handlers refuse the tokenless operator).
    map.method::<UnytJoinParams, crate::unyt_join::UnytJoinResult>("runtime.unytJoin", unyt_join)
        .long()
        .local_only()
        .guard(Guard::Operator);
    map.method::<NoParams, String>("runtime.unytReset", unyt_reset)
        .long()
        .local_only()
        .guard(Guard::Operator);
    map.method::<NoParams, UnytStatus>("runtime.unytStatus", unyt_status)
        .read()
        .long()
        .guard(Guard::Operator);
    map.method::<RuntimeUnytSendHotParams, String>("runtime.unytSendHot", unyt_send_hot)
        .long()
        .local_only()
        .guard(Guard::Operator);
    map.method::<NoParams, Vec<Value>>("runtime.unytIncomingProposals", unyt_incoming_proposals)
        .read()
        .long()
        .guard(Guard::Operator);
    map.method::<RuntimeUnytCommitParams, String>("runtime.unytCommit", unyt_commit)
        .long()
        .local_only()
        .guard(Guard::Operator);
    map.method::<NoParams, Value>("runtime.unytWalletBalance", unyt_wallet_balance)
        .read()
        .long()
        .guard(Guard::Operator);
    map.method::<RuntimeUnytWalletHistoryParams, Value>(
        "runtime.unytWalletHistory",
        unyt_wallet_history,
    )
    .read()
    .long()
    .guard(Guard::Operator);
    map.method::<NoParams, String>("runtime.unytHotAgentPubkey", unyt_hot_agent_pubkey)
        .read()
        .long()
        .guard(Guard::Operator);
    map.method::<NoParams, Value>("runtime.unytInitializeNetwork", unyt_initialize_network)
        .long()
        .local_only()
        .guard(Guard::Operator);
    map.method::<NoParams, bool>("runtime.unytReinstallDna", unyt_reinstall_dna)
        .long()
        .local_only()
        .guard(Guard::Operator);
    // The index's proof of work: A1 too — it spends the machine's CPU and acts
    // for the wallet's key, so it stays on this machine behind the admin
    // credential like `runtime.unytJoin`.
    map.method::<UnytPowStartParams, crate::unyt_pow::UnytPowStatus>(
        "runtime.unytPowStart",
        unyt_pow_start,
    )
    .long()
    .local_only()
    .guard(Guard::Operator);
    map.method::<UnytPowKeyParams, Option<crate::unyt_pow::UnytPowStatus>>(
        "runtime.unytPowStatus",
        unyt_pow_status,
    )
    .read()
    .guard(Guard::Operator);
    map.method::<UnytPowKeyParams, crate::unyt_pow::UnytPowStatus>(
        "runtime.unytPowCancel",
        unyt_pow_cancel,
    )
    .local_only()
    .guard(Guard::Operator);
}

// ── Contracts ──

/// `runtime.unytJoin` params: the hosting index's `request-membrane-proof` answer as it came.
#[derive(Serialize, Deserialize, TS)]
#[serde(deny_unknown_fields)]
#[ts(export)]
pub struct UnytJoinParams {
    #[ts(type = "Record<string, unknown>")]
    pub provision: Value,
    /// Remove an installed alliance cell for another or an unknown DNA (its local source chain
    /// is lost) and install the new one. Without it such a join is refused with 409.
    #[serde(default)]
    #[ts(optional)]
    pub replace: Option<bool>,
}

/// `runtime.unytStatus` result.
#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct UnytStatus {
    pub installed: Option<String>,
    pub bundled: String,
    pub install_error: Option<String>,
    pub agent_key: Option<String>,
    pub network_seed: String,
    /// DNA hash of the installed alliance cell.
    pub dna_hash: Option<String>,
    /// DNA hash the stored provision's proof is for; equals `dna_hash` once installed.
    pub expected_dna_hash: Option<String>,
    /// A provision from the hosting index is stored.
    pub joined: bool,
    pub bootstrap_url: String,
    /// Other agents of the alliance DNA this node knows of.
    pub peers: Option<u32>,
    #[ts(type = "unknown")]
    pub ledger: Option<Value>,
    pub ledger_error: Option<String>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct RuntimeUnytWalletHistoryParams {
    #[ts(optional)]
    pub page: Option<u32>,
    #[ts(optional)]
    pub per_page: Option<u32>,
}

/// `runtime.unytCommit` params.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct RuntimeUnytCommitParams {
    /// The action hash of the incoming proposal, as `runtime.unytIncomingProposals` lists it.
    pub proposal: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct RuntimeUnytSendHotParams {
    pub recipient: String,
    pub amount: String,
}

/// `runtime.unytPowStart` params: the challenge the index's `pow-challenge`
/// endpoint answered, verbatim.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct UnytPowStartParams {
    pub challenge: crate::unyt_pow::UnytPowChallenge,
}

/// `runtime.unytPowStatus` and `runtime.unytPowCancel` params: the run of the
/// key `agentKey`, or of the executor's stored Unyt key when it is absent.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct UnytPowKeyParams {
    #[serde(default)]
    #[ts(optional)]
    pub agent_key: Option<String>,
}

/// `runtime.logTail` params.
#[derive(Deserialize, TS)]
#[serde(deny_unknown_fields)]
#[ts(export)]
pub struct LogTailParams {
    /// How many of the newest lines; at most 2000 are returned.
    pub lines: u32,
}

/// `runtime.setLogFilter` params.
#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct SetLogFilterParams {
    /// Directives like `ws_rpc=debug,sfu=debug`: a name matches whole module path segments
    /// anywhere in a log target. Targets it does not name keep the startup filter. Empty:
    /// back to the startup filter now.
    pub filter: String,
    /// How long the filter holds before the startup filter is back; default 1800, at most
    /// 14400.
    #[ts(optional)]
    pub ttl_seconds: Option<u32>,
}

/// `runtime.logFilter` and `runtime.setLogFilter` result.
#[derive(serde::Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct LogFilter {
    /// The filter the executor started with (`RUST_LOG`).
    pub startup_filter: String,
    /// The override in force over the startup filter, or `null`.
    pub override_filter: Option<String>,
    /// When the override reverts (RFC 3339, UTC), or `null`.
    pub reverts_at: Option<String>,
}

impl From<crate::log_filter::FilterStatus> for LogFilter {
    fn from(status: crate::log_filter::FilterStatus) -> Self {
        LogFilter {
            startup_filter: status.startup,
            override_filter: status.current,
            reverts_at: status.reverts_at.map(|t| t.to_rfc3339()),
        }
    }
}

/// `runtime.logTail` result: the newest lines of the log files, oldest first.
#[derive(serde::Serialize, Deserialize, TS)]
#[ts(export)]
pub struct LogTail {
    pub lines: Vec<String>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct RuntimeComputeLogParams {
    /// Defaults to the caller's own DID.
    #[ts(optional)]
    pub user_did: Option<String>,
    /// ISO 8601; only entries after this timestamp.
    #[ts(optional)]
    pub since: Option<String>,
    /// Defaults to 100.
    #[ts(optional, type = "number")]
    pub limit: Option<i64>,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct RuntimeFriendStatusParams {
    pub did: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct RuntimeSendFriendMessageParams {
    pub did: String,
    /// The perspective to sign as this agent.
    #[ts(as = "super::neighbourhoods_ws::NeighbourhoodSignedPerspective")]
    pub message: crate::types::PerspectiveInput,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct RuntimeUpdateNotificationParams {
    pub id: String,
    #[serde(flatten)]
    #[ts(flatten)]
    pub notification: NotificationUpdateInput,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct RuntimeGrantNotificationParams {
    pub id: String,
    pub granted: bool,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct RuntimeNotificationIdParams {
    pub id: String,
}

#[derive(Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct RuntimeSetFreeHostingEnabledParams {
    pub enabled: bool,
}

/// `type: "db"` yields import stats; `type: "perspective"` the counts the
/// store's bulk load reports.
#[derive(Deserialize, TS)]
#[serde(untagged)]
#[ts(export)]
pub enum RuntimeImportResult {
    Db(Box<ImportResult>),
    Perspective(RuntimeImportPerspectiveResult),
}

#[derive(Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct RuntimeImportPerspectiveResult {
    /// Links the load wrote — the file's links that were new to the
    /// perspective. The whole file commits in one transaction, or not at
    /// all: a link the store already holds, a reifier repeated in the
    /// file, or a valid tombstone ending a stored or in-file link
    /// refuses the import.
    pub imported: usize,
    /// Links a tombstone the store already held ends: not written.
    pub covered: usize,
    /// Links refused: in the store's own metadata vocabulary.
    pub skipped: usize,
}
