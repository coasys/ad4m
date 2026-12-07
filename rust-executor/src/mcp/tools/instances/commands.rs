//! `execute_commands` — run raw SDNA actions against an instance.
//!
//! The escape hatch below the typed `instance_*` tools: a JSON array of
//! `{action, source, predicate, target}` commands (the same shape SDNA
//! constructors / setters are written in) applied to one instance, with
//! `this` / `value` substitution. Kept on the static surface because it is
//! the only way over MCP to run an action the class declares but no
//! `instance_*` tool models (custom actions, local-only links, …).
//!
//! It calls `PerspectiveInstance::execute_commands` directly, after the check of the
//! perspective RPC methods that write (`get_logged_writable_perspective`): for a bot, its
//! grant, and an activity entry this tool settles with the write's answer.

use super::{error_json, pretty, Ad4mMcpHandler};
use crate::api::ws_handler::WsRpcError;
use crate::perspectives::perspective_instance::{Command, Parameter};
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use serde_json::json;

/// Parameters for executing commands on a subject
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct ExecuteCommandsParams {
    /// Perspective UUID
    pub perspective_id: String,
    /// Commands to execute as JSON string (array of Command objects)
    pub commands: String,
    /// Expression address (subject instance)
    pub expression_address: String,
    /// Optional parameters as JSON string
    pub parameters: Option<String>,
    /// Why you make this change. Required when you are a bot: the executor refuses a bot's
    /// write without one (`reason-required`) and keeps it in the activity log your owner reads.
    // Declares the argument in the schema; `call_tool` reads it from the raw arguments.
    pub reason: Option<String>,
}

impl Ad4mMcpHandler {
    /// Execute commands (actions) on a subject instance
    #[tool(
        description = "Execute commands (actions) on a subject instance. Commands are JSON arrays of {source, predicate, target, action} objects."
    )]
    pub async fn execute_commands(&self, params: Parameters<ExecuteCommandsParams>) -> String {
        let p = &params.0;

        let commands = match serde_json::from_str::<Vec<Command>>(&p.commands) {
            Ok(commands) => commands,
            Err(e) => return error_json(format!("Error parsing commands JSON: {e}")),
        };
        let parameters = match &p.parameters {
            Some(parameters) => match serde_json::from_str::<Vec<Parameter>>(parameters) {
                Ok(parameters) => parameters,
                Err(e) => return error_json(format!("Error parsing parameters JSON: {e}")),
            },
            None => Vec::new(),
        };

        let (mut perspective, agent_context, bot_write) = match self
            .get_logged_writable_perspective(&p.perspective_id, "execute_commands")
            .await
        {
            Ok(v) => v,
            Err(e) => return e,
        };
        let executed = perspective
            .execute_commands(
                commands,
                p.expression_address.clone(),
                parameters,
                None,
                &agent_context,
            )
            .await;
        if let Some(entry) = bot_write {
            let failed = executed
                .as_ref()
                .err()
                .map(|e| WsRpcError::internal(e.to_string()));
            entry.finish(failed.as_ref().map_or(Ok(()), Err));
        }
        match executed {
            Ok(()) => pretty(&json!({
                "executed": true,
                "perspective_id": p.perspective_id,
                "expression_address": p.expression_address
            })),
            Err(e) => error_json(format!("Error executing commands: {e}")),
        }
    }
}
