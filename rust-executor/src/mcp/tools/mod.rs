//! MCP Tools for AD4M — Agent-Centric Distributed Application Meta-ontology
//!
//! AD4M provides a subjective graph database where data is stored as **links**
//! (RDF-like triples: source → predicate → target) in **perspectives**
//! (personal knowledge graphs). **Subject classes** (models) define typed
//! schemas using SHACL, giving structure to the raw link graph. **Neighbourhoods**
//! enable shared perspectives synced via Holochain for real-time P2P collaboration.
//!
//! This module exposes AD4M's functionality via MCP (Model Context Protocol),
//! enabling AI agents to work with typed models instead of raw links.
//!
//! ## Module Structure
//!
//! Tools are organized by domain:
//! - `perspectives` — perspective & link operations
//! - `instances` — the static, class-agnostic surface for typed data:
//!   `describe_perspective`, the `instance_*` family (class name as a
//!   parameter), the raw `add_child` / `get_children` tree ops and
//!   `execute_commands`
//! - `flows` — flow state machine tools
//! - `auth` — authentication & JWT tools
//! - `profiles` — agent profile management
//! - `subscriptions` — waker query generation
//! - `neighbourhoods` / `languages` — P2P sharing and language metadata
//! - `dynamic` — auto-generated per-class SHACL tools (listed over MCP and in
//!   the in-process harness only while the context's `dynamic_class_tools` is
//!   on; `call_tool_by_name` dispatches a per-class name either way)

pub mod auth;
pub mod docs;
pub mod dynamic;
pub mod flows;
pub mod harness_bridge;
pub mod instances;
pub mod languages;
pub mod neighbourhoods;
pub mod perspectives;
pub mod profiles;
pub mod provider_impl;
pub(crate) mod side_effects;
pub mod subscriptions;

use super::caller::Opened;
use super::server::McpContext;
use crate::agent::capabilities::{
    perspective_query_capability, perspective_update_capability, Capability, ListenerReach,
};
use crate::agent::session::{AuthError, Session};
use crate::agent::AgentContext;
use crate::api::guards::Guard;
use crate::api::ws_handler::{admit_guarded, shared_handler_map, WsRpcError};
use crate::bots::log::Pending;
use crate::perspectives::get_perspective;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use rmcp::{
    handler::server::{router::tool::ToolRouter, tool::ToolCallContext},
    model::{
        CallToolRequestParams, CallToolResult, Content, Implementation, ListToolsResult,
        PaginatedRequestParams, ProtocolVersion, ServerCapabilities, ServerInfo, ToolsCapability,
    },
    service::RequestContext,
    ErrorData, RoleServer, ServerHandler,
};

use serde_json::{json, Value};
use std::sync::Arc;

// HTTP request parts injected by rmcp's streamable-HTTP transport into each request's extensions.
use axum::http::request::Parts as HttpRequestParts;

/// What a refused caller is told: how to authenticate.
const AUTHENTICATE_HINT: &str = "Use request_capability + generate_jwt, login_email, or signup + \
     verify_email_code to authenticate.";

/// The refusal for a caller without a working session: anonymous (`None`), or a token that
/// opens none or stopped working (`Some`). Every refusal starts "Authentication required".
pub(crate) fn authentication_required(why: Option<&AuthError>) -> String {
    match why {
        None => format!("Authentication required. {AUTHENTICATE_HINT}"),
        Some(e) => format!("Authentication required: {e}. {AUTHENTICATE_HINT}"),
    }
}

/// What one HTTP request contributes to authentication: its `Authorization` credential and
/// the reach of the listener it arrived on. Calls that do not come over HTTP (the
/// interpretation harness, tests) contribute nothing.
#[derive(Default)]
pub(crate) struct RequestAuth {
    pub header: Option<String>,
    pub reach: Option<ListenerReach>,
}

impl RequestAuth {
    pub(crate) fn of(context: &RequestContext<RoleServer>) -> Self {
        let parts = context.extensions.get::<HttpRequestParts>();
        RequestAuth {
            header: parts.and_then(bearer_credential),
            reach: parts.map(crate::api::auth::listener_reach),
        }
    }
}

/// The credential carried by this request's `Authorization` header, if any.
///
/// A `Bearer <value>` header yields `<value>`; any other scheme yields the whole header
/// verbatim, because an admin credential may be sent raw. Returns `None` when the header
/// is absent — which callers must distinguish from an empty or unusable one.
fn bearer_credential(parts: &HttpRequestParts) -> Option<String> {
    parts
        .headers
        .get(axum::http::header::AUTHORIZATION)
        .and_then(|h| h.to_str().ok())
        .map(|h| {
            let mut parts = h.splitn(2, char::is_whitespace);
            let scheme = parts.next().unwrap_or_default();
            let value = parts.next().unwrap_or_default().trim_start();

            if scheme.eq_ignore_ascii_case("bearer") && !value.is_empty() {
                value.to_string()
            } else {
                h.to_string()
            }
        })
}

// ============================================================================
// MCP Handler
// ============================================================================

/// AD4M MCP Handler - exposes Subject operations as MCP tools
#[derive(Clone)]
pub struct Ad4mMcpHandler {
    pub(crate) context: McpContext,
    tool_router: ToolRouter<Self>,
}

/// What an MCP client sees in the `initialize` response. Kept short — it
/// points at `get_documentation`, which carries the real text.
pub(crate) const SERVER_INSTRUCTIONS: &str =
    "AD4M executor: an agent-centric P2P knowledge graph. \
If you are new to AD4M, call get_documentation(topic=\"overview\") first — it explains the \
tool surface (describe_perspective + the generic instance_* tools, which take a class_name \
parameter), the workflow and the rules for writing data that humans and other agents can \
use; topic=\"usage\" is the working guide (reading and writing instances, the child tree, \
common traps), topic=\"flux\" is app-specific and only for spaces the Flux app created, \
topic=\"models\" teaches authoring your own subject classes with add_model, and \
topic=\"architecture\" goes deeper into the data model. Typical flow: authenticate (or \
nothing, if the executor was started with the admin credential for you) -> list_perspectives \
or neighbourhood_join_from_url -> describe_perspective -> instance_query / instance_transcript \
to read, instance_create to write.";

/// Tool names that can be called without authentication.
/// These are the auth bootstrapping tools for multi-user mode, plus the
/// documentation (which is what tells a cold agent how to authenticate).
///
/// Being listed here only means `call_tool` does not refuse an anonymous caller or a
/// token that does not work. `request_capability` still withholds the auto-permit (and
/// the mint code) from any session that `agent.permitCapability`'s guard refuses — see
/// `handle_capability_request` in auth.rs (issue #851, sub-problem 3).
pub(crate) const AUTH_TOOLS: &[&str] = &[
    "get_documentation",
    "login_email",
    "signup",
    "verify_email_code",
    "request_login_verification",
    "request_capability",
    "generate_jwt",
    "auth_status",
];

impl ServerHandler for Ad4mMcpHandler {
    fn get_info(&self) -> ServerInfo {
        ServerInfo {
            protocol_version: ProtocolVersion::V_2024_11_05,
            capabilities: ServerCapabilities {
                tools: Some(ToolsCapability {
                    list_changed: Some(true),
                }),
                ..Default::default()
            },
            server_info: Implementation {
                name: "ad4m-executor".to_string(),
                title: Some("AD4M Executor MCP".to_string()),
                version: env!("CARGO_PKG_VERSION").to_string(),
                description: Some("AD4M Subject/Model operations via MCP".to_string()),
                icons: None,
                website_url: Some("https://ad4m.dev".to_string()),
            },
            instructions: Some(SERVER_INSTRUCTIONS.to_string()),
            ..Default::default()
        }
    }

    async fn list_tools(
        &self,
        _request: Option<PaginatedRequestParams>,
        context: RequestContext<RoleServer>,
    ) -> Result<ListToolsResult, ErrorData> {
        Ok(ListToolsResult {
            tools: self.listed_tools(RequestAuth::of(&context)).await,
            meta: None,
            next_cursor: None,
        })
    }

    async fn call_tool(
        &self,
        request: CallToolRequestParams,
        context: RequestContext<RoleServer>,
    ) -> Result<CallToolResult, ErrorData> {
        let tool_name = request.name.to_string();
        match self
            .admit_tool_call(&tool_name, RequestAuth::of(&context))
            .await
        {
            // A bot's write gives its reason as the tool's `reason` argument: the RPC calls the
            // tool makes carry it (`request_context`). The link writes the tool makes count for
            // its caller's agent (`GET /metrics`), as they do for an RPC call
            // (`metrics::as_caller` in `HandlerMap::dispatch`).
            Ok(this) => {
                let reason = request
                    .arguments
                    .as_ref()
                    .and_then(|arguments| arguments.get("reason"))
                    .and_then(Value::as_str)
                    .map(crate::bots::cut_reason);
                let did = this.session().await.ok().and_then(|s| s.acts_as_did());
                crate::bots::MCP_REASON
                    .scope(
                        reason,
                        crate::metrics::as_caller(
                            did.as_deref(),
                            this.dispatch_tool(request, context),
                        ),
                    )
                    .await
            }
            Err(refusal) => Ok(refusal),
        }
    }
}

impl Ad4mMcpHandler {
    /// `list_tools`, split out because tests cannot build an rmcp `RequestContext`.
    ///
    /// The dynamic tools name the classes of the perspectives this request's caller may
    /// read, so the request's header token opens (and the MCP session remembers) a session
    /// first, as in `call_tool`: a client that lists before its first call sees what its
    /// credential may read. A proxied request without a token is anonymous, not the operator.
    pub(crate) async fn listed_tools(&self, auth: RequestAuth) -> Vec<rmcp::model::Tool> {
        let this = self.for_request(&auth);
        // A refused or anonymous caller still lists the static tools; the class tools
        // check the session again.
        let _ = this.caller(auth).await;
        this.exposed_tools().await
    }

    /// `call_tool` before the tool runs, split out because tests cannot build an rmcp
    /// `RequestContext`: the handler the tool `tool_name` runs on, or the refusal.
    ///
    /// Every call resolves its caller, so a header token opens (and the MCP session
    /// remembers) a session before any tool runs, auth tools included: `auth_status`
    /// then reports the session the other tools use. The auth tools run whatever the
    /// outcome; every other tool needs a working, authenticated session.
    ///
    /// The tool runs on a handler whose reach is this request's (`for_request`), so what
    /// the tool resolves again without the request (`session()`, the login tools' call
    /// without a token, `sign_in`) reads a proxied request as a network one too.
    pub(crate) async fn admit_tool_call(
        &self,
        tool_name: &str,
        auth: RequestAuth,
    ) -> Result<Self, CallToolResult> {
        let this = self.for_request(&auth);
        let caller = this.caller(auth).await;
        if !AUTH_TOOLS.contains(&tool_name) {
            let refusal = match authenticated(caller) {
                Err(refusal) => Some(refusal),
                // A bot calls only the tools that make the bot check (`BOT_MCP_TOOLS`).
                // A managed agent the registry cannot classify (not loaded) calls nothing:
                // `classify`.
                Ok(session) => match session.managed_did().map(crate::bots::classify) {
                    Some(Err(e)) => Some(e.message),
                    Some(Ok(Some(_))) if !crate::bots::BOT_MCP_TOOLS.contains(&tool_name) => {
                        Some(format!(
                            "{}: a bot may not call the tool {tool_name}",
                            crate::bots::BOT_GRANT
                        ))
                    }
                    _ => None,
                },
            };
            if let Some(refusal) = refusal {
                return Err(CallToolResult::error(vec![Content::text(
                    json!({ "error": refusal }).to_string(),
                )]));
            }
        }
        Ok(this)
    }
}

/// `opened` if it is a working session that is not anonymous, else the refusal.
fn authenticated(opened: Opened) -> Result<Arc<Session>, String> {
    match opened {
        Ok(session) if session.is_authenticated() => Ok(session),
        Ok(_) => Err(authentication_required(None)),
        Err(e) => Err(authentication_required(Some(&e))),
    }
}

/// The RPC request context of `session`, as the RPC socket builds it. MCP has no RPC
/// connection, so it opens no live query (a subscribe answers 400, as over REST).
pub(crate) fn request_context(session: Arc<Session>) -> crate::types::RequestContext {
    crate::types::RequestContext {
        cancel_token: None,
        session,
        connection_id: None,
        // The `reason` argument of the tool call this runs in, if any.
        reason: crate::bots::MCP_REASON
            .try_with(Clone::clone)
            .ok()
            .flatten(),
        peer: None,
        query_slots: None,
    }
}

/// Call the RPC method `method` with `params` as `session`, through the shared handler map.
pub(crate) async fn call_method_as(
    session: Arc<Session>,
    method: &str,
    params: Value,
) -> Result<Value, WsRpcError> {
    shared_handler_map()
        .dispatch(method, params, Arc::new(request_context(session)))
        .await
}

/// A tool's answer when its RPC method refuses or fails: the method's message and status
/// code, `{"error": .., "status": 401 | 403 | 404 | ..}`. A perspective that is missing and
/// one that is not the caller's both answer 404 "Perspective not found" from the guard (D6),
/// so a refusal does not reveal that a perspective exists.
pub(crate) fn method_error(e: WsRpcError) -> String {
    json!({ "error": e.message, "status": e.code }).to_string()
}

/// Decode an RPC method's result into the type its contract names.
pub(crate) fn decode<T: serde::de::DeserializeOwned>(value: Value) -> Result<T, String> {
    serde_json::from_value(value).map_err(|e| json!({ "error": e.to_string() }).to_string())
}

/// A failure worded `"{label}: {message}"`, for [`Ad4mMcpHandler::call`].
pub(crate) fn labelled(label: &'static str) -> impl FnOnce(WsRpcError) -> String {
    move |e| format!("{label}: {}", e.message)
}

/// A failure worded `{"error": "{label}: {message}"}`, for [`Ad4mMcpHandler::call`].
pub(crate) fn labelled_json(label: &'static str) -> impl FnOnce(WsRpcError) -> String {
    move |e| json!({ "error": format!("{label}: {}", e.message) }).to_string()
}

impl Ad4mMcpHandler {
    pub fn new(context: McpContext) -> Self {
        Self {
            context,
            tool_router: Self::tool_router(),
        }
    }

    /// This handler for one HTTP request: the same MCP session (its caller is shared), with
    /// the request's reach in place of the listener's. A request with a forwarding header
    /// reads as `Network` (#1059), so nothing a tool resolves without the request in hand
    /// treats a proxied caller without a token as the operator.
    pub(crate) fn for_request(&self, request: &RequestAuth) -> Self {
        let mut this = self.clone();
        if let Some(reach) = request.reach {
            this.context.reach = reach;
        }
        this
    }

    /// The caller of one call: the MCP session's [`Session`], opened from the request's
    /// header token or a login tool's token and checked again now. See
    /// [`crate::mcp::caller::Caller::resolve`].
    pub(crate) async fn caller(&self, request: RequestAuth) -> Opened {
        self.context
            .caller
            .resolve(
                request.header.as_deref(),
                &self.context.admin_credential,
                request.reach.unwrap_or(self.context.reach),
            )
            .await
    }

    /// The caller of a tool call, which must hold a working session that is not anonymous.
    /// `call_tool` resolved it with the request's header already, so this reads what the
    /// MCP session remembers, checked again. The in-process harness reaches tools without
    /// `call_tool`, so the check here is what refuses its dead or anonymous callers.
    pub(crate) async fn session(&self) -> Result<Arc<Session>, String> {
        authenticated(self.caller(RequestAuth::default()).await)
    }

    /// Call the RPC method `method` with `params` as this tool call's caller, through the
    /// handler map: the method's guard decides who may call it, exactly as on the RPC socket
    /// (#851). A caller without a working, authenticated session gets 401.
    pub(crate) async fn call_method(
        &self,
        method: &str,
        params: Value,
    ) -> Result<Value, WsRpcError> {
        let session = self.session().await.map_err(WsRpcError::unauthorized)?;
        call_method_as(session, method, params).await
    }

    /// The steps of [`Self::call_method`] before the handler (404, 400, the guard), for a tool
    /// that must stop a refused caller before work of its own that precedes the call.
    pub(crate) async fn admit_method(
        &self,
        method: &str,
        params: &Value,
    ) -> Result<(), WsRpcError> {
        let session = self.session().await.map_err(WsRpcError::unauthorized)?;
        shared_handler_map()
            .admit(method, params, &request_context(session))
            .await
    }

    /// [`Self::call_method`], with the result decoded into the type the method's contract
    /// names: the one path a tool takes to its RPC method. A refusal (401, 403, 404: no
    /// session, no capability, missing or not the caller's) answers as [`method_error`]; any
    /// other failure as `failed` words it, which keeps each tool's own text ([`labelled`], or
    /// [`method_error`] for a tool without one). A result outside the contract answers as
    /// [`decode`].
    pub(crate) async fn call<T: serde::de::DeserializeOwned>(
        &self,
        method: &str,
        params: Value,
        failed: impl FnOnce(WsRpcError) -> String,
    ) -> Result<T, String> {
        match self.call_method(method, params).await {
            Ok(value) => decode(value),
            Err(e) if matches!(e.code, 401 | 403 | 404) => Err(method_error(e)),
            Err(e) => Err(failed(e)),
        }
    }

    /// The names of the static tools: every tool the router registers.
    pub(crate) fn static_tool_names() -> Vec<String> {
        Self::tool_router()
            .list_all()
            .into_iter()
            .map(|t| t.name.to_string())
            .collect()
    }

    /// Build the tool router manually, registering all tools from domain modules.
    fn tool_router() -> ToolRouter<Self> {
        ToolRouter::<Self>::new()
            // perspectives.rs
            .with_route((Self::list_perspectives_tool_attr(), Self::list_perspectives))
            .with_route((Self::add_perspective_tool_attr(), Self::add_perspective))
            .with_route((Self::add_link_tool_attr(), Self::add_link))
            .with_route((Self::query_links_tool_attr(), Self::query_links))
            .with_route((Self::add_model_tool_attr(), Self::add_model))
            // instances/
            .with_route((
                Self::describe_perspective_tool_attr(),
                Self::describe_perspective,
            ))
            .with_route((Self::instance_create_tool_attr(), Self::instance_create))
            .with_route((Self::instance_query_tool_attr(), Self::instance_query))
            .with_route((Self::instance_get_tool_attr(), Self::instance_get))
            .with_route((Self::instance_update_tool_attr(), Self::instance_update))
            // instances/template_tools.rs: described by the bundle that runs them
            .with_route((
                instances::template_tools::from_bundle(Self::template_read_tool_attr()),
                Self::template_read,
            ))
            .with_route((
                instances::template_tools::from_bundle(Self::template_update_tool_attr()),
                Self::template_update,
            ))
            .with_route((
                Self::instance_add_to_collection_tool_attr(),
                Self::instance_add_to_collection,
            ))
            .with_route((
                Self::instance_remove_from_collection_tool_attr(),
                Self::instance_remove_from_collection,
            ))
            .with_route((Self::instance_remove_tool_attr(), Self::instance_remove))
            .with_route((
                Self::instance_transcript_tool_attr(),
                Self::instance_transcript,
            ))
            .with_route((Self::add_child_tool_attr(), Self::add_child))
            .with_route((Self::get_children_tool_attr(), Self::get_children))
            .with_route((Self::execute_commands_tool_attr(), Self::execute_commands))
            // docs.rs
            .with_route((Self::get_documentation_tool_attr(), Self::get_documentation))
            // flows.rs
            .with_route((Self::add_flow_tool_attr(), Self::add_flow))
            .with_route((Self::get_flows_tool_attr(), Self::get_flows))
            .with_route((Self::flow_state_tool_attr(), Self::flow_state))
            .with_route((Self::flow_actions_tool_attr(), Self::flow_actions))
            .with_route((
                Self::flow_proposal_accept_tool_attr(),
                Self::flow_proposal_accept,
            ))
            .with_route((
                Self::flow_proposal_reject_tool_attr(),
                Self::flow_proposal_reject,
            ))
            .with_route((
                Self::flow_valid_outputs_tool_attr(),
                Self::flow_valid_outputs,
            ))
            // auth.rs
            .with_route((Self::login_email_tool_attr(), Self::login_email))
            .with_route((
                Self::request_capability_tool_attr(),
                Self::request_capability,
            ))
            .with_route((Self::generate_jwt_tool_attr(), Self::generate_jwt))
            .with_route((Self::signup_tool_attr(), Self::signup))
            .with_route((
                Self::request_login_verification_tool_attr(),
                Self::request_login_verification,
            ))
            .with_route((Self::verify_email_code_tool_attr(), Self::verify_email_code))
            .with_route((Self::auth_status_tool_attr(), Self::auth_status))
            // profiles.rs
            .with_route((Self::get_my_did_tool_attr(), Self::get_my_did))
            .with_route((Self::get_agent_profile_tool_attr(), Self::get_agent_profile))
            .with_route((Self::set_agent_profile_tool_attr(), Self::set_agent_profile))
            .with_route((
                Self::set_agent_profile_picture_tool_attr(),
                Self::set_agent_profile_picture,
            ))
            .with_route((
                Self::get_agent_public_perspective_tool_attr(),
                Self::get_agent_public_perspective,
            ))
            .with_route((
                Self::set_agent_public_perspective_tool_attr(),
                Self::set_agent_public_perspective,
            ))
            // subscriptions.rs
            .with_route((
                Self::generate_waker_query_tool_attr(),
                Self::generate_waker_query,
            ))
            .with_route((
                Self::get_mention_waker_config_tool_attr(),
                Self::get_mention_waker_config,
            ))
            // languages.rs
            .with_route((Self::language_meta_tool_attr(), Self::language_meta))
            // neighbourhoods.rs
            .with_route((
                Self::list_link_language_templates_tool_attr(),
                Self::list_link_language_templates,
            ))
            .with_route((
                Self::neighbourhood_publish_from_perspective_tool_attr(),
                Self::neighbourhood_publish_from_perspective,
            ))
            .with_route((
                Self::neighbourhood_join_from_url_tool_attr(),
                Self::neighbourhood_join_from_url,
            ))
    }

    /// Dispatch a tool call to either the static router or dynamic SHACL tools
    async fn dispatch_tool(
        &self,
        request: CallToolRequestParams,
        context: RequestContext<RoleServer>,
    ) -> Result<CallToolResult, ErrorData> {
        let tool_name = request.name.to_string();

        if self.tool_router.has_route(&tool_name) {
            let tcc = ToolCallContext::new(self, request, context);
            let result = self.tool_router.call(tcc).await?;
            Ok(result)
        } else {
            self.dispatch_non_router_tool(&tool_name, request.arguments)
                .await
        }
    }

    /// The tool list this handler advertises: every static `#[tool]` on the
    /// router, plus the dynamic per-class SHACL tools **only when**
    /// `dynamic_class_tools` is enabled. With the flag off (the default) the
    /// list is constant regardless of which social DNA is loaded — that is
    /// what lets plugin manifests and agent configs declare the AD4M tools
    /// statically. The generic `instance_*` tools cover per-class operations
    /// in that mode.
    ///
    /// This is also exactly what the in-process harness sees:
    /// `harness_bridge::list_tool_schemas` returns this list. An AI session
    /// passes the operator's `dynamicClassTools`; an interpretation pass sets
    /// the flag on because its `propose_*` flow reads through per-class tools.
    pub(crate) async fn exposed_tools(&self) -> Vec<rmcp::model::Tool> {
        let mut tools = self.tool_router.list_all();
        if self.context.dynamic_class_tools {
            tools.extend(self.generate_dynamic_tools().await);
        }
        tools
    }

    /// Handle a call to a tool that is not on the static router. That is
    /// either a dynamic per-class SHACL tool (when exposed) or an unknown
    /// name. When dynamic tools are hidden, calling one by name is refused
    /// with a pointer to the static equivalent — hidden tools must not be
    /// silently callable, or the "stable surface" guarantee would only hold
    /// for `tools/list` and not for `tools/call`.
    pub(crate) async fn dispatch_non_router_tool(
        &self,
        tool_name: &str,
        arguments: Option<serde_json::Map<String, serde_json::Value>>,
    ) -> Result<CallToolResult, ErrorData> {
        if self.context.dynamic_class_tools {
            return self.handle_dynamic_tool(tool_name, arguments).await;
        }
        Ok(CallToolResult::error(vec![Content::text(
            json!({
                "error": format!(
                    "Unknown tool: {}. Dynamic per-class tools are not exposed on this MCP \
                     server (config `dynamicClassTools` is false). Use the generic instance \
                     tools instead: describe_perspective, instance_create, instance_query, \
                     instance_get, instance_update, instance_add_to_collection, \
                     instance_remove_from_collection, instance_remove — pass the class \
                     name as `class_name`; instance_transcript to read a node's children \
                     that carry text; add_child / get_children for the \
                     containment tree. To re-enable per-class tools start the \
                     executor with `--dynamic-class-tools true`.",
                    tool_name
                ),
            })
            .to_string(),
        )]))
    }

    // ========================================================================
    // Shared Helpers
    // ========================================================================

    /// The agent the caller acts as: a user as that user, the operator and apps as the
    /// main agent ([`Session::acts_as`]).
    pub(crate) async fn get_agent_context(&self) -> Result<AgentContext, String> {
        Ok(self.session().await?.acts_as())
    }

    /// Open the MCP session's session from a login tool's token and return a success JSON
    /// response.
    pub(crate) async fn store_token_and_respond(
        &self,
        token: String,
        email: Option<&str>,
        message: &str,
    ) -> String {
        self.context
            .caller
            .sign_in(&token, &self.context.admin_credential, self.context.reach)
            .await;

        let mut resp = json!({
            "success": true,
            "token": token,
            "message": message,
        });
        if let Some(e) = email {
            resp["user_email"] = json!(e);
        }
        resp.to_string()
    }

    /// Whether the caller may read perspective `uuid`: the check of the RPC methods that
    /// read one. The dynamic tool list offers the classes of these perspectives only; asking
    /// is no call, so nothing goes to a bot's activity log.
    pub(crate) async fn may_read_perspective(&self, uuid: &str) -> bool {
        self.admitted_perspective(uuid, perspective_query_capability, "mcp", false)
            .await
            .is_ok()
    }

    /// Perspective `uuid` and the caller's session, if the caller passes what the handler map
    /// checks for `Guard::perspective(capability)` ([`admit_guarded`]): a bot's grant, then the
    /// guard of the RPC methods that read (`perspective_query_capability`) or change
    /// (`perspective_update_capability`) a perspective. The operator reaches every perspective,
    /// a user only its own, an app the unowned ones and the main agent's; every caller but the
    /// operator needs the capability. A refusal answers as [`method_error`] (404 for a
    /// perspective that is missing or not the caller's); a caller without a working,
    /// authenticated session gets 401 (the in-process harness does not go through `call_tool`).
    /// `tool` and `record` are [`admit_guarded`]'s: what a bot's activity log names the call,
    /// and whether it is one.
    async fn admitted_perspective(
        &self,
        uuid: &str,
        capability: fn(Vec<String>) -> Capability,
        tool: &str,
        record: bool,
    ) -> Result<(PerspectiveInstance, Arc<Session>, Option<Pending>), String> {
        let session = self
            .session()
            .await
            .map_err(|e| method_error(WsRpcError::unauthorized(e)))?;
        let pending = admit_guarded(
            &Guard::perspective(capability),
            false,
            tool,
            &json!({ "uuid": uuid }),
            &request_context(session.clone()),
            record,
        )
        .await
        .map_err(method_error)?;
        // Removed between the guard and here: missing, as the guard would answer.
        let perspective = get_perspective(uuid).ok_or_else(|| {
            method_error(WsRpcError::not_found(format!(
                "Perspective {uuid} not found"
            )))
        })?;
        Ok((perspective, session, pending))
    }

    /// Perspective `perspective_id`, if the caller may read it: the guard of the perspective
    /// RPC methods that read, `Guard::perspective(perspective_query_capability)`.
    pub(crate) async fn get_readable_perspective(
        &self,
        perspective_id: &str,
    ) -> Result<PerspectiveInstance, String> {
        let (perspective, _, _) = self
            .admitted_perspective(perspective_id, perspective_query_capability, "mcp", true)
            .await?;
        Ok(perspective)
    }

    /// [`Self::get_readable_perspective`], and the gate its query runs under: the one every
    /// RPC query call gets (`sparql_store::query_gate`) — the configured deadline, and one
    /// `GET /metrics` query counted for the call however many evaluations run under it.
    /// An MCP session has no RPC connection, so no `request.cancel` and no query slots.
    pub(crate) async fn gated_readable_perspective(
        &self,
        perspective_id: &str,
    ) -> Result<
        (
            PerspectiveInstance,
            crate::perspectives::sparql_store::EvalGate,
        ),
        String,
    > {
        let (perspective, session, _) = self
            .admitted_perspective(perspective_id, perspective_query_capability, "mcp", true)
            .await?;
        let gate =
            crate::perspectives::sparql_store::query_gate(&request_context(session), &perspective)
                .await;
        Ok((perspective, gate))
    }

    /// Perspective `perspective_id` and the agent the caller writes as, if the caller may
    /// change it: the check of the perspective RPC methods that write,
    /// `Guard::perspective(perspective_update_capability)`. For a tool that settles no activity
    /// entry, so a bot is refused: no bot write goes unlogged. A tool a bot may write with uses
    /// [`Self::get_logged_writable_perspective`].
    pub(crate) async fn get_writable_perspective(
        &self,
        perspective_id: &str,
    ) -> Result<(PerspectiveInstance, AgentContext), String> {
        let (perspective, agent_context, bot_write) = self
            .get_logged_writable_perspective(perspective_id, "mcp")
            .await?;
        if let Some(entry) = bot_write {
            let refusal = WsRpcError::forbidden(format!(
                "{}: a bot does not write with this tool",
                crate::bots::BOT_GRANT
            ));
            entry.finish(Err(&refusal));
            return Err(method_error(refusal));
        }
        Ok((perspective, agent_context))
    }

    /// [`Self::get_writable_perspective`] for a tool that writes for a bot too. A bot's call
    /// is checked against its grant, its key and the tool call's `reason`, and its activity
    /// entry, named `tool`, is already written: the tool settles it with what the write
    /// answered (`None` for any other caller).
    pub(crate) async fn get_logged_writable_perspective(
        &self,
        perspective_id: &str,
        tool: &str,
    ) -> Result<(PerspectiveInstance, AgentContext, Option<Pending>), String> {
        let (perspective, session, pending) = self
            .admitted_perspective(perspective_id, perspective_update_capability, tool, true)
            .await?;
        Ok((perspective, session.acts_as(), pending))
    }

    /// Extract a required string argument from the args map (used by dynamic tools)
    pub(crate) fn require_arg<'a>(
        args: &'a serde_json::Map<String, serde_json::Value>,
        key: &str,
    ) -> Result<&'a str, String> {
        args.get(key)
            .and_then(|v| v.as_str())
            .ok_or_else(|| format!("Missing required parameter: {}", key))
    }

    /// Resolve a literal value from a link target URI.
    /// Delegates to rust-client's `Literal` implementation for proper URL decoding.
    pub(crate) fn resolve_literal_value(target: &str) -> String {
        crate::perspectives::instances::resolve_literal_value(target)
    }

    /// Encode a string value as a `literal:string:` URL.
    /// Uses rust-client's `Literal` for proper URL encoding.
    pub(crate) fn encode_literal(value: &str) -> String {
        crate::perspectives::instances::encode_literal(value)
    }

    /// Wrap a bare string as a literal URI; pass an already-URI value through.
    ///
    /// The canonical literal spelling is single-colon (`literal:string:…`), so
    /// a `contains("://")` check does NOT recognise it and re-wraps it into
    /// `literal:string:literal%3Astring%3A…` — a node nothing else in the
    /// graph points at. That double-wrap made `subscribe_to_children` watch a
    /// parent that never gets children (found live 2026-09-15). Delegates to
    /// [`instances::link_target`], the one place that owns the URI-or-bare
    /// decision (including legacy `literal://` normalisation).
    pub(crate) fn wrap_bare_as_literal(value: &str) -> String {
        instances::link_target(value)
    }

    /// The shape node URI of the registered class `class_name`.
    pub(crate) fn class_shape_uri(
        perspective: &crate::perspectives::perspective_instance::PerspectiveInstance,
        class_name: &str,
    ) -> Option<String> {
        perspective
            .shapes(Some(vec![class_name.to_string()]))
            .ok()?
            .into_iter()
            .find_map(|summary| summary.shape.node_shape_uri)
    }

    /// Resolve a property name to its predicate URI using SHACL shape links.
    /// Delegates to the shared shacl::resolve_property_predicate helper.
    pub(crate) async fn resolve_property_predicate(
        &self,
        perspective: &PerspectiveInstance,
        class_name: &str,
        property_name: &str,
    ) -> Result<String, String> {
        super::shacl::resolve_property_predicate(perspective, class_name, property_name).await
    }

    /// Resolve a property value through the appropriate storage path, respecting
    /// the SHACL `resolveLanguage` setting for the property.
    ///
    /// If the value already has a URI scheme (e.g. `literal:...`, `did:...`),
    /// it is returned as-is. Otherwise, the value is parsed as JSON to recover
    /// its native type (boolean, number, etc.) and resolved through the
    /// perspective's `resolve_property_value` method.
    ///
    /// Handles case-insensitive property name matching: dynamic tool names are
    /// lowercased but SHACL stores original case. We resolve to the original
    /// case before calling into the perspective.
    pub(crate) async fn create_property_expression(
        perspective: &PerspectiveInstance,
        class_name: &str,
        property_name: &str,
        value: &str,
        agent_context: &crate::agent::AgentContext,
    ) -> String {
        crate::perspectives::instances::property_target(
            perspective,
            class_name,
            property_name,
            value,
            agent_context,
        )
        .await
    }
}

/// What the tool tests that call as one kind of caller share.
#[cfg(test)]
pub(crate) mod test_support {
    use super::*;
    use crate::agent::session::Principal;

    /// A handler whose MCP session holds `session`, on a network listener of an executor with
    /// an admin credential.
    pub(crate) fn handler_as(session: Session) -> Ad4mMcpHandler {
        Ad4mMcpHandler::new(
            McpContext::new(Some("test-admin".into()), ListenerReach::Network, false)
                .with_session(Arc::new(session)),
        )
    }

    /// The operator's session.
    pub(crate) fn operator() -> Session {
        Session::for_test(Principal::Operator)
    }

    /// A grant on the main agent, limited to `caps`.
    pub(crate) fn app(caps: Vec<Capability>) -> Session {
        Session::for_test(Principal::Agent(AgentContext::main_agent())).with_caps(caps)
    }

    /// A grant on the managed agent `did`, limited to `caps`.
    pub(crate) fn user(did: &str, caps: Vec<Capability>) -> Session {
        Session::for_test(Principal::Agent(AgentContext::managed(did.to_string())))
            .with_caps(caps)
            .with_did(did)
    }

    /// The wallet, the main agent and the database the tools need.
    pub(crate) fn setup() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        crate::test_utils::ensure_test_db();
    }

    /// A new perspective owned by `owners` (`None`: unowned). Returns its uuid.
    pub(crate) async fn perspective(owners: Option<Vec<String>>) -> String {
        let handle = crate::types::PerspectiveHandle {
            uuid: uuid::Uuid::new_v4().to_string(),
            owners,
            ..Default::default()
        };
        let uuid = handle.uuid.clone();
        crate::perspectives::add_perspective(handle, None)
            .await
            .expect("a test perspective");
        uuid
    }

    /// Starts the runtime service on an empty bootstrap seed, which the link language template
    /// reads need, and stops it when dropped. Without it they panic holding its lock.
    pub(crate) struct RuntimeService;

    impl RuntimeService {
        pub(crate) fn start() -> Self {
            use crate::runtime_service::RuntimeService as Service;
            let dir = tempfile::tempdir().expect("a temp dir");
            let seed = dir.path().join("seed.json");
            let empty = json!({
                "trustedAgents": [], "knownLinkLanguages": [], "directMessageLanguage": "",
                "agentLanguage": "", "perspectiveLanguage": "", "neighbourhoodLanguage": "",
                "languageLanguageBundle": "",
            });
            std::fs::write(&seed, empty.to_string()).expect("a seed file");
            Service::init_global_instance(seed.to_string_lossy().into_owned());
            RuntimeService
        }
    }

    impl Drop for RuntimeService {
        fn drop(&mut self) {
            let instance = crate::runtime_service::RuntimeService::global_instance();
            *instance.lock().unwrap_or_else(|p| p.into_inner()) = None;
        }
    }

    /// The `status` of a tool's answer to a refused or failed RPC method ([`method_error`]),
    /// `None` for any other answer.
    pub(crate) fn status(answer: &str) -> Option<u64> {
        serde_json::from_str::<Value>(answer)
            .ok()?
            .get("status")?
            .as_u64()
    }

    /// A subject class `attack://{class}` with a `body` text and an `items` collection.
    pub(crate) fn class_shape(class: &str) -> String {
        json!({
            "target_class": format!("attack://{class}"),
            "constructor_actions": [{
                "action": "addLink", "source": "this",
                "predicate": "rdf://type", "target": format!("attack://{class}"),
            }],
            "properties": [
                {
                    "path": "attack://body", "name": "body", "datatype": "xsd:string",
                    "min_count": 1, "max_count": 1, "writable": true,
                    "setter": [{
                        "action": "setSingleTarget", "source": "this",
                        "predicate": "attack://body", "target": "value",
                    }],
                },
                {
                    "path": "ad4m://has_child", "name": "items", "collection": true,
                    "writable": true,
                    "adder": [{
                        "action": "addLink", "source": "this",
                        "predicate": "ad4m://has_child", "target": "value",
                    }],
                    "remover": [{
                        "action": "removeLink", "source": "this",
                        "predicate": "ad4m://has_child", "target": "value",
                    }],
                },
            ],
        })
        .to_string()
    }

    /// Gives the perspective `uuid` the class `class`, one instance `item://{name}` of it
    /// whose body is `secret`, and a plain link to `secret` — written by the operator.
    pub(crate) async fn seed(uuid: &str, class: &str, name: &str, secret: &str) {
        let operator = handler_as(self::operator());
        let base = format!("item://{name}");
        for (tool, arguments) in [
            (
                "add_model",
                json!({"perspective_id": uuid, "class_name": class, "shacl_json": class_shape(class)}),
            ),
            (
                "instance_create",
                json!({
                    "perspective_id": uuid, "class_name": class, "base_uri": base,
                    "properties": {"body": secret},
                }),
            ),
            (
                "add_link",
                json!({
                    "perspective_id": uuid, "source": base,
                    "predicate": "attack://holds", "target": format!("literal:string:{secret}"),
                }),
            ),
        ] {
            operator
                .call_tool_by_name(tool, arguments)
                .await
                .unwrap_or_else(|e| panic!("seeding with {tool}: {e}"));
        }
    }

    /// Every link of the perspective `uuid` as (source, predicate, target), sorted.
    pub(crate) async fn links_of(uuid: &str) -> Vec<(String, String, String)> {
        let mut links: Vec<_> = crate::perspectives::get_perspective(uuid)
            .expect("the perspective")
            .get_links(&crate::types::LinkQuery::default())
            .await
            .expect("its links")
            .into_iter()
            .map(|link| {
                (
                    link.data.source,
                    link.data.predicate.unwrap_or_default(),
                    link.data.target,
                )
            })
            .collect();
        links.sort();
        links
    }

    /// Two perspectives of `did`'s; the returned ids unregister on `clean_up`.
    pub(crate) async fn two_perspectives_of(did: &str) -> (String, String, Vec<String>) {
        let a = perspective(Some(vec![did.to_string()])).await;
        let b = perspective(Some(vec![did.to_string()])).await;
        (a.clone(), b.clone(), vec![a, b])
    }

    pub(crate) async fn clean_up(perspectives: Vec<String>) {
        for uuid in perspectives {
            crate::perspectives::unregister_perspective(&uuid);
        }
    }
}

#[cfg(test)]
mod agent_context_tests {
    use super::*;
    use crate::agent::capabilities::PERSPECTIVE_CREATE_CAPABILITY;
    use crate::test_utils::{
        ensure_test_db, expired_user_token, setup_agent, setup_wallet, MultiUserMode,
    };

    fn handler(session_token: &str) -> Ad4mMcpHandler {
        Ad4mMcpHandler::new(
            McpContext::new(Some("test-admin".into()), ListenerReach::Network, false)
                .with_token(session_token),
        )
    }

    // MCP tools used to act as the main agent once a session token stopped decoding.
    #[tokio::test]
    async fn an_expired_session_token_acts_as_nobody() {
        setup_wallet();
        setup_agent();
        let _multi_user = MultiUserMode::on();
        let token = expired_user_token("expired@example.org");
        let err = handler(&token).get_agent_context().await.unwrap_err();
        assert!(err.contains("Unauthorized"), "{err}");
    }

    #[tokio::test]
    async fn the_session_admin_credential_acts_as_the_main_agent() {
        setup_wallet();
        setup_agent();
        let _multi_user = MultiUserMode::on();
        let context = handler("test-admin").get_agent_context().await.unwrap();
        assert!(context.is_main_agent());
    }

    // Profile tools answered with the main agent's DID once a session token stopped decoding.
    #[tokio::test]
    async fn a_profile_tool_with_an_expired_token_does_not_answer_as_the_main_agent() {
        setup_wallet();
        setup_agent();
        let _multi_user = MultiUserMode::on();
        let token = expired_user_token("expired.profile@example.org");
        let answer = handler(&token)
            .get_my_did(rmcp::handler::server::wrapper::Parameters(
                super::profiles::GetAgentProfileParams {},
            ))
            .await;
        assert_ne!(answer, crate::agent::did());
        assert!(answer.contains("Unauthorized"), "{answer}");
    }

    #[tokio::test]
    async fn a_user_session_token_acts_as_its_user() {
        setup_wallet();
        setup_agent();
        let _multi_user = MultiUserMode::on();
        let email = "mcp.user@example.org";
        let user_did = crate::test_utils::create_test_user(email);
        let token = crate::user_management::generate_user_jwt(email, "test").unwrap();
        let handler = handler(&token);
        let context = handler.get_agent_context().await.unwrap();
        assert_eq!(context, AgentContext::managed(user_did.clone()));
        // A user never acts as the main agent: its own DID, not the main agent's.
        let did = handler.get_my_did(profile_params()).await;
        assert_eq!(did, user_did);
        assert_ne!(did, crate::agent::did());
    }

    fn profile_params(
    ) -> rmcp::handler::server::wrapper::Parameters<super::profiles::GetAgentProfileParams> {
        rmcp::handler::server::wrapper::Parameters(super::profiles::GetAgentProfileParams {})
    }

    fn app_token(capabilities: Vec<Capability>) -> String {
        setup_wallet();
        setup_agent();
        crate::test_utils::granted_token(crate::agent::capabilities::AuthInfo {
            app_name: "mcp session test".to_string(),
            capabilities: Some(capabilities),
            ..Default::default()
        })
    }

    // #851 2: the admin credential authenticates as the operator, as on RPC.
    #[tokio::test]
    async fn the_admin_credential_is_the_operator_with_every_capability() {
        setup_wallet();
        setup_agent();
        let session = handler("test-admin").session().await.unwrap();
        assert!(session.is_operator());
        assert!(session.may(&crate::agent::capabilities::ALL_CAPABILITY));
        assert_eq!(
            handler("test-admin").get_my_did(profile_params()).await,
            crate::agent::did()
        );
    }

    #[tokio::test]
    async fn an_app_token_is_limited_to_its_capabilities_and_acts_as_the_main_agent() {
        let token = app_token(vec![PERSPECTIVE_CREATE_CAPABILITY.clone()]);
        let handler = handler(&token);
        let session = handler.session().await.unwrap();
        assert!(session.may(&PERSPECTIVE_CREATE_CAPABILITY));
        assert!(!session.may(&crate::agent::capabilities::LANGUAGE_READ_CAPABILITY));
        assert!(handler.get_agent_context().await.unwrap().is_main_agent());
        assert!(!gets_mint_code(&handler).await);
    }

    /// Whether `request_capability` hands `handler`'s caller the inline mint code.
    async fn gets_mint_code(handler: &Ad4mMcpHandler) -> bool {
        let answer = handler
            .request_capability_as(
                RequestAuth::default(),
                super::auth::RequestCapabilityParams {
                    app_name: "mcp session test".into(),
                    app_desc: "d".into(),
                    app_domain: None,
                    app_url: None,
                    agent: None,
                },
            )
            .await;
        serde_json::from_str::<Value>(&answer).expect(&answer)["code"].is_string()
    }

    #[tokio::test]
    async fn a_token_revoked_mid_session_is_refused_by_every_tool() {
        let token = app_token(vec![crate::agent::capabilities::ALL_CAPABILITY.clone()]);
        let handler = handler(&token);
        assert!(handler.session().await.is_ok());
        let grants = crate::agent::grants::Grants::global();
        grants.revoke(&grants.find(&token)).unwrap();

        let err = handler.session().await.unwrap_err();
        assert!(err.starts_with("Authentication required"), "{err}");
        let did = handler.get_my_did(profile_params()).await;
        assert!(did.contains("Unauthorized access"), "{did}");
        let listed = handler
            .list_perspectives(rmcp::handler::server::wrapper::Parameters(
                super::perspectives::ListPerspectivesParams {},
            ))
            .await;
        assert!(listed.contains("Authentication required"), "{listed}");
    }

    // A user who logs out everywhere (every grant of their agent revoked) loses the MCP
    // session.
    #[tokio::test]
    async fn a_user_session_ends_when_the_users_grants_are_revoked() {
        setup_wallet();
        setup_agent();
        let email = "mcp.cutoff@example.org";
        let did = crate::test_utils::create_test_user(email);
        let token = crate::user_management::generate_user_jwt(email, "test").unwrap();
        let handler = handler(&token);
        assert!(handler.session().await.is_ok());

        crate::agent::grants::Grants::global()
            .revoke_agent(&AgentContext::managed(did))
            .unwrap();
        let err = handler.get_agent_context().await.unwrap_err();
        assert!(err.contains("Unauthorized access"), "{err}");
    }

    #[tokio::test]
    async fn without_a_credential_no_token_is_the_operator_only_on_loopback() {
        setup_wallet();
        setup_agent();
        ensure_test_db();
        let local = Ad4mMcpHandler::new(McpContext::new(None, ListenerReach::Loopback, false));
        assert!(local.session().await.unwrap().is_operator());
        assert!(gets_mint_code(&local).await);

        // #1059: an MCP_HOST bind beyond loopback makes no-token callers anonymous.
        let remote = Ad4mMcpHandler::new(McpContext::new(None, ListenerReach::Network, false));
        let err = remote.session().await.unwrap_err();
        assert!(err.starts_with("Authentication required."), "{err}");
        assert!(!gets_mint_code(&remote).await);
    }

    // A proxied request reads as a network one, as on the API: no operator through a proxy.
    #[tokio::test]
    async fn a_forwarded_request_without_a_token_is_anonymous() {
        ensure_test_db();
        let handler = Ad4mMcpHandler::new(McpContext::new(None, ListenerReach::Loopback, false));
        let request = axum::http::Request::builder()
            .header("x-forwarded-for", "203.0.113.9")
            .extension(ListenerReach::Loopback)
            .body(())
            .unwrap();
        let (parts, _) = request.into_parts();
        let auth = RequestAuth {
            header: bearer_credential(&parts),
            reach: Some(crate::api::auth::listener_reach(&parts)),
        };
        assert!(!handler.caller(auth).await.unwrap().is_authenticated());
    }

    /// `call_tool`'s own reach selection: one tokenless `tools/call` with `X-Forwarded-For`
    /// on a loopback listener without a credential. An auth tool is admitted (it runs
    /// whatever the outcome), but on a handler with the request's reach, so what it resolves
    /// again without the request is anonymous, not the operator; any other tool is refused.
    #[tokio::test]
    async fn a_forwarded_tool_call_without_a_token_runs_as_anonymous() {
        ensure_test_db();
        let handler = Ad4mMcpHandler::new(McpContext::new(None, ListenerReach::Loopback, false));
        let forwarded = || {
            let (parts, _) = axum::http::Request::builder()
                .header("x-forwarded-for", "203.0.113.9")
                .extension(ListenerReach::Loopback)
                .body(())
                .unwrap()
                .into_parts();
            RequestAuth {
                header: bearer_credential(&parts),
                reach: Some(crate::api::auth::listener_reach(&parts)),
            }
        };

        let Ok(this) = handler.admit_tool_call("auth_status", forwarded()).await else {
            panic!("an auth tool is admitted without a session");
        };
        let err = this.session().await.unwrap_err();
        assert!(err.starts_with("Authentication required."), "{err}");
        assert!(!this.tokenless_session().unwrap().is_authenticated());

        let Err(refusal) = handler.admit_tool_call("get_my_did", forwarded()).await else {
            panic!("a proxied caller without a token reached get_my_did");
        };
        assert_eq!(refusal.is_error, Some(true));
    }

    /// A bot's session calls only the tools that run an RPC method its grant checks, and a
    /// tool call's `reason` argument becomes the reason of the methods it runs.
    #[tokio::test]
    async fn a_bot_calls_only_the_tools_its_grant_checks_and_gives_its_reason() {
        let _state = crate::bots::exclusive().await;
        setup_wallet();
        setup_agent();
        let email = "mcp.bot@bots.ad4m";
        let did = crate::test_utils::create_test_user(email);
        let token = crate::user_management::generate_user_jwt(email, "test").unwrap();
        let handler = handler(&token);
        // A person's session calls any tool.
        assert!(handler
            .admit_tool_call("list_perspectives", RequestAuth::default())
            .await
            .is_ok());

        crate::bots::remember(crate::db::BotRow {
            did: did.clone(),
            username: email.to_string(),
            name: "helper".to_string(),
            owner: "scid1".to_string(),
            offer_id: "offer1".to_string(),
            created_at: 1,
            grant: crate::db::BotGrantRow {
                spaces: vec![],
                can: vec!["read".to_string()],
                expires: None,
                state: "active".to_string(),
                version: 1,
                updated_at: 1,
            },
        });
        let Err(refusal) = handler
            .admit_tool_call("list_perspectives", RequestAuth::default())
            .await
        else {
            panic!("a bot reached list_perspectives");
        };
        let text = serde_json::to_string(&refusal.content).unwrap();
        assert!(
            text.contains("bot-grant: a bot may not call the tool list_perspectives"),
            "{text}"
        );
        for tool in crate::bots::BOT_MCP_TOOLS {
            assert!(
                handler
                    .admit_tool_call(tool, RequestAuth::default())
                    .await
                    .is_ok(),
                "{tool}"
            );
        }
        // Every tool a bot may call is a tool.
        for tool in crate::bots::BOT_MCP_TOOLS {
            assert!(handler.tool_router.has_route(tool), "{tool} is no tool");
        }

        let session = handler.session().await.unwrap();
        let reason = crate::bots::MCP_REASON
            .scope(Some("sort the inbox".to_string()), async {
                request_context(session.clone()).reason
            })
            .await;
        assert_eq!(reason.as_deref(), Some("sort the inbox"));
        assert_eq!(request_context(session).reason, None);
    }

    /// A schema-driven client learns of the `reason` a bot must give from the input schema: the
    /// bot tools that write or join declare it, as an argument no caller is required to send.
    #[test]
    fn the_bot_tools_that_write_or_join_declare_reason() {
        const WRITE_OR_JOIN: &[&str] = &[
            "add_link",
            "execute_commands",
            "neighbourhood_join_from_url",
        ];
        let handler = Ad4mMcpHandler::new(McpContext::new(None, ListenerReach::Loopback, false));
        let tools = handler.tool_router.list_all();
        for name in crate::bots::BOT_MCP_TOOLS {
            let tool = tools
                .iter()
                .find(|t| t.name == *name)
                .unwrap_or_else(|| panic!("{name} is no tool"));
            let schema = serde_json::to_value(&tool.input_schema).unwrap();
            let reason = &schema["properties"]["reason"];
            assert_eq!(
                !reason.is_null(),
                WRITE_OR_JOIN.contains(name),
                "{name}: {schema}"
            );
            if reason.is_null() {
                continue;
            }
            assert!(
                reason["description"]
                    .as_str()
                    .is_some_and(|d| d.contains(crate::bots::REASON_REQUIRED)),
                "{name}: {reason}"
            );
            let required = schema["required"].as_array().expect("required arguments");
            assert!(!required.contains(&json!("reason")), "{name}: {schema}");
        }
    }

    #[test]
    fn the_bearer_scheme_is_stripped_and_a_raw_credential_kept() {
        let parts = |value: &str| {
            let request = axum::http::Request::builder()
                .header("authorization", value)
                .body(())
                .unwrap();
            request.into_parts().0
        };
        assert_eq!(
            bearer_credential(&parts("Bearer abc")).as_deref(),
            Some("abc")
        );
        assert_eq!(
            bearer_credential(&parts("bearer abc")).as_deref(),
            Some("abc")
        );
        assert_eq!(bearer_credential(&parts("abc")).as_deref(), Some("abc"));
        let none = axum::http::Request::builder()
            .body(())
            .unwrap()
            .into_parts()
            .0;
        assert_eq!(bearer_credential(&none), None);
    }
}
