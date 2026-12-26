//! WebSocket RPC handler infrastructure.
//!
//! Provides the types and registration mechanism for WS-native handlers.
//! Each domain module (agent, perspectives, runtime, etc.) registers its
//! handlers via `register_ws_handlers(&mut HandlerMap)` — no central route map.

use serde::de::DeserializeOwned;
use serde_json::Value;
use std::collections::{HashMap, HashSet};
use std::future::Future;
use std::pin::Pin;
use std::sync::Arc;

use super::guards::Guard;
use crate::types::RequestContext;

// ── Error type ──────────────────────────────────────────────────────────────

/// Error returned by WS RPC handlers.
/// Maps directly to the `{ "error": { "code": N, "message": "...", "data"?: ... } }` wire format.
#[derive(Debug)]
pub struct WsRpcError {
    pub code: u16,
    pub message: String,
    /// Structured detail a client can read (`error.data` on the wire), e.g. the validation
    /// errors of a refused instance write. Absent from the reply when `None`.
    pub data: Option<Value>,
}

impl WsRpcError {
    pub fn bad_request(msg: impl Into<String>) -> Self {
        Self {
            code: 400,
            message: msg.into(),
            data: None,
        }
    }
    pub fn unauthorized(msg: impl Into<String>) -> Self {
        Self {
            code: 401,
            message: msg.into(),
            data: None,
        }
    }
    pub fn forbidden(msg: impl Into<String>) -> Self {
        Self {
            code: 403,
            message: msg.into(),
            data: None,
        }
    }
    pub fn not_found(msg: impl Into<String>) -> Self {
        Self {
            code: 404,
            message: msg.into(),
            data: None,
        }
    }
    /// 409: the call does not fit the executor's state (`no-config-file`, `no-log-file`, an
    /// `agent.generate` on an agent that is already initialised).
    pub fn conflict(msg: impl Into<String>) -> Self {
        Self {
            code: 409,
            message: msg.into(),
            data: None,
        }
    }
    pub fn too_many_requests(msg: impl Into<String>) -> Self {
        Self {
            code: 429,
            message: msg.into(),
            data: None,
        }
    }

    /// 503: the executor is stopping and takes no call that changes state.
    pub fn unavailable(msg: impl Into<String>) -> Self {
        Self {
            code: 503,
            message: msg.into(),
            data: None,
        }
    }

    pub fn internal(msg: impl Into<String>) -> Self {
        Self {
            code: 500,
            message: msg.into(),
            data: None,
        }
    }
    pub fn not_implemented(msg: impl Into<String>) -> Self {
        Self {
            code: 501,
            message: msg.into(),
            data: None,
        }
    }
}

impl WsRpcError {
    /// The same error, carrying `data` for the client.
    pub fn with_data(mut self, data: Value) -> Self {
        self.data = Some(data);
        self
    }

    /// The reply's `error` member: `{ code, message }`, plus `data` when there is some.
    pub fn to_wire(&self) -> Value {
        let mut wire = serde_json::json!({ "code": self.code, "message": self.message });
        if let Some(data) = &self.data {
            wire["data"] = data.clone();
        }
        wire
    }
}

impl std::fmt::Display for WsRpcError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "WsRpcError({}): {}", self.code, self.message)
    }
}

impl std::error::Error for WsRpcError {}

impl From<serde_json::Error> for WsRpcError {
    fn from(e: serde_json::Error) -> Self {
        Self::bad_request(format!("JSON error: {}", e))
    }
}

// ── Handler type ────────────────────────────────────────────────────────────

/// A boxed async handler function.
///
/// Takes `(params: Value, ctx: Arc<RequestContext>)` and returns `Result<Value, WsRpcError>`.
pub type WsHandler = Box<
    dyn Fn(
            Value,
            Arc<RequestContext>,
        ) -> Pin<Box<dyn Future<Output = Result<Value, WsRpcError>> + Send>>
        + Send
        + Sync,
>;

/// An async handler body: `(params, ctx) -> Result<Value, WsRpcError>`.
pub trait WsFn: Send + Sync + 'static {
    fn call(
        &self,
        params: Value,
        ctx: Arc<RequestContext>,
    ) -> Pin<Box<dyn Future<Output = Result<Value, WsRpcError>> + Send>>;
}

impl<F, Fut> WsFn for F
where
    F: Fn(Value, Arc<RequestContext>) -> Fut + Send + Sync + 'static,
    Fut: Future<Output = Result<Value, WsRpcError>> + Send + 'static,
{
    fn call(
        &self,
        params: Value,
        ctx: Arc<RequestContext>,
    ) -> Pin<Box<dyn Future<Output = Result<Value, WsRpcError>> + Send>> {
        Box::pin(self(params, ctx))
    }
}

// ── Method contract ─────────────────────────────────────────────────────────

/// The params type of a method that takes none. Accepts any params (`{}`,
/// `null` or absent) and is `Record<string, never>` in TypeScript.
pub struct NoParams;

impl<'de> serde::Deserialize<'de> for NoParams {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        serde::de::IgnoredAny::deserialize(d).map(|_| NoParams)
    }
}

impl ts_rs::TS for NoParams {
    type WithoutGenerics = Self;
    type OptionInnerType = Self;
    fn name(_: &ts_rs::Config) -> String {
        "Record<string, never>".into()
    }
    fn inline(cfg: &ts_rs::Config) -> String {
        Self::name(cfg)
    }
}

/// A TypeScript type of a method contract: its expression and the exported
/// types it reaches.
pub struct TsType {
    /// The type expression, e.g. `Array<LinkExpression>` or `Agent | null`.
    pub name: String,
    /// `(ts name, path under the export dir)` of every exported type it
    /// reaches, directly or through fields and generic arguments.
    pub deps: Vec<(String, std::path::PathBuf)>,
    /// Writes those types to the export dir.
    pub export: fn(&ts_rs::Config) -> Result<(), ts_rs::ExportError>,
    /// Those types whose file under `dir` differs from what ts-rs renders.
    pub stale: fn(&ts_rs::Config, &std::path::Path) -> Vec<String>,
}

impl TsType {
    pub(crate) fn of<T: ts_rs::TS + 'static + ?Sized>() -> Self {
        let cfg = ts_rs::Config::from_env();
        let mut deps: Vec<(String, std::path::PathBuf)> = Reached::of::<T>(&cfg)
            .0
            .into_iter()
            .map(|t| (t.name, t.path))
            .collect();
        deps.sort();
        Self {
            name: T::name(&cfg),
            deps,
            export: |cfg| {
                for t in Reached::of::<T>(cfg).0 {
                    (t.export)(cfg)?;
                }
                Ok(())
            },
            stale: |cfg, dir| {
                Reached::of::<T>(cfg)
                    .0
                    .into_iter()
                    .filter(|t| {
                        let have = std::fs::read_to_string(dir.join(&t.path)).ok();
                        (t.render)(cfg).ok() != have
                    })
                    .map(|t| t.path.display().to_string())
                    .collect()
            },
        }
    }
}

/// An exported type reached from a contract type.
struct ReachedType {
    name: String,
    path: std::path::PathBuf,
    export: fn(&ts_rs::Config) -> Result<(), ts_rs::ExportError>,
    render: fn(&ts_rs::Config) -> Result<String, ts_rs::ExportError>,
}

/// Every exported type reachable from `T`, through fields and generic
/// arguments (`Option<Agent>` reaches `Agent`).
struct Reached<'a>(
    Vec<ReachedType>,
    std::collections::HashSet<std::any::TypeId>,
    &'a ts_rs::Config,
);

impl<'a> Reached<'a> {
    fn of<T: ts_rs::TS + 'static + ?Sized>(cfg: &'a ts_rs::Config) -> Self {
        let mut r = Reached(Vec::new(), std::collections::HashSet::new(), cfg);
        ts_rs::TypeVisitor::visit::<T>(&mut r);
        r
    }
}

impl ts_rs::TypeVisitor for Reached<'_> {
    fn visit<T: ts_rs::TS + 'static + ?Sized>(&mut self) {
        if !self.1.insert(std::any::TypeId::of::<T>()) {
            return;
        }
        if let Some(path) = T::output_path() {
            self.0.push(ReachedType {
                name: T::ident(self.2),
                path,
                export: |cfg| T::export(cfg),
                render: |cfg| T::export_to_string(cfg),
            });
        }
        T::visit_dependencies(self);
        T::visit_generics(self);
    }
}

/// What the SDK needs to know about a method: its name, the TypeScript
/// types of its params and result, and how the client should call it.
pub struct MethodSpec {
    pub name: String,
    pub params: TsType,
    pub result: TsType,
    /// An idempotent read: the client may resend it once after a reconnect.
    pub read: bool,
    /// Can run for minutes (LLM work, Holochain, publishing): the client's
    /// default timeout is its long one.
    pub long: bool,
    /// Opens something on the executor that lives past the call (a live query): the
    /// connection caps how many run at once and cancels them when it closes, and the
    /// client cancels one that timed out (`request.cancel`), as it does one it aborted.
    pub opens: bool,
}

type Check = fn(&Value) -> Result<(), String>;

fn check<T: DeserializeOwned>(v: &Value) -> Result<(), String> {
    T::deserialize(v).map(|_| ()).map_err(|e| e.to_string())
}

struct Entry {
    handler: WsHandler,
    params: Check,
    #[cfg_attr(not(debug_assertions), allow(dead_code))]
    result: Check,
    guard: Option<Guard>,
    /// [`MethodFlags::read`]: a `Held` tenant's session may call it.
    read: bool,
    /// [`MethodFlags::or_null`]: answer `null` where the method would answer 404.
    or_null: bool,
    /// [`MethodFlags::local_only`]: only the operator on this machine may call it.
    local_only: bool,
    /// [`MethodFlags::opens`].
    opens: bool,
}

/// Returned by [`HandlerMap::method`] to mark a method `read`, `long` or `opens` and to set its
/// guard.
pub struct MethodFlags<'a> {
    spec: &'a mut MethodSpec,
    /// `None` for a method the socket reader handles itself ([`HandlerMap::inline`]).
    entry: Option<&'a mut Entry>,
}

impl MethodFlags<'_> {
    pub fn read(mut self) -> Self {
        self.spec.read = true;
        if let Some(entry) = self.entry.as_mut() {
            entry.read = true;
        }
        self
    }
    pub fn long(self) -> Self {
        self.spec.long = true;
        self
    }
    /// The method opens something that outlives the call: a live query, which belongs to
    /// the connection that opened it ([`MethodSpec::opens`]).
    pub fn opens(self) -> Self {
        let name = &self.spec.name;
        let entry = self
            .entry
            .unwrap_or_else(|| panic!("'{name}' is not dispatched through the map: no opens"));
        entry.opens = true;
        self.spec.opens = true;
        MethodFlags {
            spec: self.spec,
            entry: Some(entry),
        }
    }
    /// The method answers `null` where it would answer 404: a resource that is missing or not
    /// the caller's (the guard's answer, D6), or one that went away before the handler read
    /// it. For reads whose SDK result is optional (`perspective.get`, `perspective.snapshot`).
    pub fn or_null(self) -> Self {
        let name = &self.spec.name;
        let entry = self
            .entry
            .unwrap_or_else(|| panic!("'{name}' is not dispatched through the map: no or_null"));
        entry.or_null = true;
        MethodFlags {
            spec: self.spec,
            entry: Some(entry),
        }
    }

    /// Only the operator on this machine may call the method: the admin credential, or no token
    /// on an executor without one, on a loopback listener
    /// ([`Session::is_operator_on_this_machine`]). The dispatcher checks it after the guard;
    /// every other caller, a grant with every capability and the admin credential on a
    /// network listener included, gets 403 [`super::guards::LOCAL_ONLY`]. For calls that
    /// replace, open or use the executor's own keys, files or process. The custody service,
    /// on a loopback listener by construction, reaches such a method only when it is one of
    /// `identity::custody::CUSTODY_METHODS`.
    ///
    /// [`Session::is_operator_on_this_machine`]: crate::agent::session::Session::is_operator_on_this_machine
    pub fn local_only(self) -> Self {
        let name = &self.spec.name;
        let entry = self
            .entry
            .unwrap_or_else(|| panic!("'{name}' is not dispatched through the map: no local_only"));
        entry.local_only = true;
        MethodFlags {
            spec: self.spec,
            entry: Some(entry),
        }
    }

    /// Who may call the method. The dispatcher runs the guard after the params deserialize
    /// and before the handler.
    pub fn guard(self, guard: Guard) -> Self {
        let name = &self.spec.name;
        let entry = self
            .entry
            .unwrap_or_else(|| panic!("'{name}' is not dispatched through the map: no guard"));
        if entry.guard.is_some() {
            panic!("'{name}' has two guards");
        }
        entry.guard = Some(guard);
        MethodFlags {
            spec: self.spec,
            entry: Some(entry),
        }
    }
}

fn push_spec<'a, P, R>(specs: &'a mut Vec<MethodSpec>, name: &str) -> &'a mut MethodSpec
where
    P: ts_rs::TS + 'static,
    R: ts_rs::TS + 'static,
{
    specs.push(MethodSpec {
        name: name.to_string(),
        params: TsType::of::<P>(),
        result: TsType::of::<R>(),
        read: false,
        long: false,
        opens: false,
    });
    specs.last_mut().expect("just pushed")
}

// ── Handler map ─────────────────────────────────────────────────────────────

/// Registry of message-type → handler mappings.
///
/// Built at startup by calling each module's `register_ws_handlers()`.
/// Used by the WS dispatcher to route incoming RPC messages.
pub struct HandlerMap {
    handlers: HashMap<String, Entry>,
    specs: Vec<MethodSpec>,
}

impl Default for HandlerMap {
    fn default() -> Self {
        Self::new()
    }
}

impl HandlerMap {
    pub fn new() -> Self {
        Self {
            handlers: HashMap::new(),
            specs: Vec::new(),
        }
    }

    /// Register `handler` for `name` with its contract: dispatch rejects
    /// params that do not deserialize into `P` (400), and debug builds log a
    /// result that does not deserialize into `R`. The contract is exported
    /// to the SDK (`core/src/generated/api/RpcMethods.ts`).
    pub fn method<P, R>(&mut self, name: &str, handler: impl WsFn) -> MethodFlags<'_>
    where
        P: DeserializeOwned + ts_rs::TS + 'static,
        R: DeserializeOwned + ts_rs::TS + 'static,
    {
        if self.handlers.contains_key(name) {
            panic!("Duplicate WS handler registration for '{}'", name);
        }
        let entry = self.handlers.entry(name.to_string()).or_insert(Entry {
            handler: Box::new(move |params, ctx| handler.call(params, ctx)),
            params: check::<P>,
            result: check::<R>,
            guard: None,
            read: false,
            or_null: false,
            local_only: false,
            opens: false,
        });
        MethodFlags {
            spec: push_spec::<P, R>(&mut self.specs, name),
            entry: Some(entry),
        }
    }

    /// Record the contract of a method the socket reader handles itself
    /// (`events.watch`, `events.unwatch`), so the SDK gets its types. It is
    /// not dispatched through the map.
    pub fn inline<P, R>(&mut self, name: &str) -> MethodFlags<'_>
    where
        P: ts_rs::TS + 'static,
        R: ts_rs::TS + 'static,
    {
        MethodFlags {
            spec: push_spec::<P, R>(&mut self.specs, name),
            entry: None,
        }
    }

    /// Every dispatched method's guard (`None`: the method has none, which
    /// [`HandlerMap::require_guards`] refuses), sorted by name.
    pub fn guards(&self) -> Vec<(&str, Option<&Guard>)> {
        let mut guards: Vec<(&str, Option<&Guard>)> = self
            .handlers
            .iter()
            .map(|(name, entry)| (name.as_str(), entry.guard.as_ref()))
            .collect();
        guards.sort_by_key(|(name, _)| *name);
        guards
    }

    /// The methods flagged [`MethodFlags::or_null`], sorted by name.
    pub fn or_null_methods(&self) -> Vec<&str> {
        let mut names: Vec<&str> = self
            .handlers
            .iter()
            .filter(|(_, entry)| entry.or_null)
            .map(|(name, _)| name.as_str())
            .collect();
        names.sort();
        names
    }

    /// The methods flagged [`MethodFlags::local_only`], sorted by name.
    pub fn local_only_methods(&self) -> Vec<&str> {
        let mut names: Vec<&str> = self
            .handlers
            .iter()
            .filter(|(_, entry)| entry.local_only)
            .map(|(name, _)| name.as_str())
            .collect();
        names.sort();
        names
    }

    /// Whether `name` is a dispatched method flagged [`MethodFlags::opens`].
    pub fn opens(&self, name: &str) -> bool {
        self.handlers.get(name).is_some_and(|entry| entry.opens)
    }

    /// Every method contract, sorted by name.
    pub fn specs(&self) -> Vec<&MethodSpec> {
        let mut specs: Vec<&MethodSpec> = self.specs.iter().collect();
        specs.sort_by(|a, b| a.name.cmp(&b.name));
        specs
    }

    /// Dispatch an RPC message: find the method (404), check the params against its
    /// contract (400), run its guard (403, or 404 for a resource that is missing or not the
    /// caller's), then run the handler. A method flagged `.or_null()` answers `null` for 404.
    pub async fn dispatch(
        &self,
        msg_type: &str,
        params: Value,
        ctx: Arc<RequestContext>,
    ) -> Result<Value, WsRpcError> {
        let entry = self.entry(msg_type)?;
        // A call that changes state is counted while it runs, and refused once the graceful stop
        // has begun: the stop waits for the counted ones before it flushes the stores.
        let _write = if entry.read {
            None
        } else {
            Some(crate::exit::begin_write().ok_or_else(|| {
                WsRpcError::unavailable("the executor is stopping and takes no writes")
            })?)
        };
        // A write that names a perspective whose shard is moving is refused, with the writes of
        // other perspectives untouched. The gate counts the write while it runs, so the export
        // waits for it ([`crate::shard::gate`]).
        let _shard_write = if entry.read {
            None
        } else {
            match perspective_named(entry, &params) {
                Some(uuid) => Some(
                    crate::shard::gate::admit_write(&uuid)
                        .ok_or_else(|| WsRpcError::unavailable(crate::shard::gate::MOVING))?,
                ),
                None => None,
            }
        };
        let answer = match Self::admit_entry(entry, msg_type, &params, &ctx).await {
            // The link writes the handler makes count for the caller's agent (`GET /metrics`).
            // An interaction command in it runs a language interaction, so a handler that
            // can run one (`perspective.mutate`) requires `expression:update` of the session
            // itself before writing, as `expression.interact` does.
            Ok(()) => {
                let did = ctx.session.acts_as_did();
                crate::metrics::as_caller(did.as_deref(), (entry.handler)(params, ctx)).await
            }
            Err(e) => Err(e),
        };
        let result = match answer {
            Err(e) if e.code == 404 && entry.or_null => return Ok(Value::Null),
            answer => answer?,
        };
        #[cfg(debug_assertions)]
        if let Err(e) = (entry.result)(&result) {
            log::error!("{} returned a result outside its contract: {}", msg_type, e);
        }
        Ok(result)
    }

    /// The dispatcher's steps before the handler, without running it: whether `ctx` may call
    /// `msg_type` with `params`. The guard's answer as it is: a 404 stays a 404 for a method
    /// flagged `.or_null()`, which `dispatch` turns into `null`.
    pub async fn admit(
        &self,
        msg_type: &str,
        params: &Value,
        ctx: &RequestContext,
    ) -> Result<(), WsRpcError> {
        Self::admit_entry(self.entry(msg_type)?, msg_type, params, ctx).await
    }

    fn entry(&self, msg_type: &str) -> Result<&Entry, WsRpcError> {
        self.handlers
            .get(msg_type)
            .ok_or_else(|| WsRpcError::not_found(format!("Unknown type: {}", msg_type)))
    }

    async fn admit_entry(
        entry: &Entry,
        msg_type: &str,
        params: &Value,
        ctx: &RequestContext,
    ) -> Result<(), WsRpcError> {
        (entry.params)(params).map_err(|e| {
            WsRpcError::bad_request(format!("Invalid params for {}: {}", msg_type, e))
        })?;
        match &entry.guard {
            // The custody service is no operator and holds no capability: its allowlist stands
            // in for the guard, and it is on this machine by construction (`Session::open`
            // refuses the custody credential off loopback). The handlers of the channel's own
            // calls check `identity::custody::admit` as well.
            Some(_) if ctx.session.principal == crate::agent::session::Principal::Custody => {
                crate::identity::custody::admit_call(msg_type, &ctx.session)
            }
            Some(guard) => {
                guard.admit(msg_type, params, ctx).await?;
                if entry.local_only && !ctx.session.is_operator_on_this_machine() {
                    return Err(WsRpcError::forbidden(super::guards::LOCAL_ONLY));
                }
                // A `Held` tenant's session is limited to reads, exports, its usage and
                // leaving (AR-05 R64). The one place a session is admitted. It reads the
                // tenant table, so it comes after every refusal that needs no database.
                if let Some(did) = ctx.session.managed_did() {
                    crate::hosting::tenants::admit_call(did, msg_type, entry.read)?;
                }
                Ok(())
            }
            // `require_guards` stops a map with such a method at start-up; a map built
            // without it still refuses the call.
            None => Err(WsRpcError::internal(format!(
                "{msg_type} has no guard, so no caller may call it"
            ))),
        }
    }

    /// Number of registered handlers (useful for logging at startup).
    pub fn len(&self) -> usize {
        self.handlers.len()
    }

    /// Whether no handler is registered.
    pub fn is_empty(&self) -> bool {
        self.handlers.is_empty()
    }

    /// The perspective a call names by the guard of its method: the id a [`Guard::Owns`] on a
    /// perspective reads from `params`. `None` for a method that names none, or one the guard
    /// would refuse for a missing id.
    pub fn perspective_of(&self, msg_type: &str, params: &Value) -> Option<String> {
        perspective_named(self.handlers.get(msg_type)?, params)
    }

    /// The names of the methods that only read: a call of one may be sent again whenever its
    /// reply is lost.
    pub fn read_methods(&self) -> Vec<&str> {
        let mut names: Vec<&str> = self
            .handlers
            .iter()
            .filter(|(_, entry)| entry.read)
            .map(|(name, _)| name.as_str())
            .collect();
        names.sort();
        names
    }

    /// The methods whose guard names a perspective, with the param that holds its uuid.
    pub fn perspective_methods(&self) -> Vec<(&str, super::guards::IdParam)> {
        let mut methods: Vec<_> = self
            .handlers
            .iter()
            .filter_map(|(name, entry)| match &entry.guard {
                Some(Guard::Owns {
                    id,
                    owner: super::guards::Owner::Perspective,
                    ..
                }) => Some((name.as_str(), *id)),
                _ => None,
            })
            .collect();
        methods.sort_by_key(|(name, _)| *name);
        methods
    }

    /// Panics, naming them, if any dispatched method has no guard. The API thread builds the
    /// map before it serves a request, so a method without a guard ends that thread at start
    /// and the executor binary exits (`exit_when_api_fails`).
    pub fn require_guards(self) -> Self {
        let unguarded: Vec<&str> = self
            .guards()
            .into_iter()
            .filter_map(|(name, guard)| guard.is_none().then_some(name))
            .collect();
        if !unguarded.is_empty() {
            panic!(
                "WS RPC methods without a guard: {}. Every method declares who may call it \
                 (`.guard(..)`, see api/guards.rs).",
                unguarded.join(", ")
            );
        }
        self
    }
}

/// The perspective `entry`'s guard reads from `params`, when the guard is an owner check on a
/// perspective.
fn perspective_named(entry: &Entry, params: &Value) -> Option<String> {
    match &entry.guard {
        Some(Guard::Owns {
            id,
            owner: super::guards::Owner::Perspective,
            ..
        }) => id.read(params),
        _ => None,
    }
}

// ── Build the handler map ───────────────────────────────────────────────────

/// Build the complete handler map by calling each module's registration function.
///
/// This is the ONLY place that lists modules — each module owns its own handlers.
pub fn build_handler_map() -> HandlerMap {
    let mut map = HandlerMap::new();
    super::agent_ws::register_ws_handlers(&mut map);
    super::perspectives_ws::register_ws_handlers(&mut map);
    super::perspective_instances_ws::register_ws_handlers(&mut map);
    super::agent_session_ws::register_ws_handlers(&mut map);
    super::ai_sessions_ws::register_ws_handlers(&mut map);
    super::runtime_ws::register_ws_handlers(&mut map);
    super::config_ws::register_ws_handlers(&mut map);
    super::languages_ws::register_ws_handlers(&mut map);
    super::expressions_ws::register_ws_handlers(&mut map);
    super::ai_ws::register_ws_handlers(&mut map);
    super::neighbourhoods_ws::register_ws_handlers(&mut map);
    super::users_ws::register_ws_handlers(&mut map);
    super::hosting_ws::register_ws_handlers(&mut map);
    super::host_ws::register_ws_handlers(&mut map);
    super::data_ws::register_ws_handlers(&mut map);
    super::sfu_ws::register_ws_handlers(&mut map);
    super::identity_ws::register_ws_handlers(&mut map);
    super::key_login_ws::register_ws_handlers(&mut map);
    super::shard_ws::register_ws_handlers(&mut map);
    // Event type → the perspectives wanted (`null`: all); replaces the socket's interest.
    map.inline::<super::event_interest::WatchParams, bool>(super::event_interest::WATCH);
    map.inline::<NoParams, bool>(super::event_interest::UNWATCH);
    log::info!("WS RPC: registered {} handlers", map.len());
    map.require_guards()
}

/// The handler map, built once per process. The RPC sockets and the MCP tools that wrap an RPC
/// method dispatch through this one map, so both run the same guards.
pub fn shared_handler_map() -> Arc<HandlerMap> {
    static MAP: std::sync::LazyLock<Arc<HandlerMap>> =
        std::sync::LazyLock::new(|| Arc::new(build_handler_map()));
    MAP.clone()
}

// ── Param extraction helpers ────────────────────────────────────────────────

/// Helper trait for extracting typed values from JSON params.
pub trait ParamExt {
    /// Get a required string parameter.
    fn require_str(&self, key: &str) -> Result<String, WsRpcError>;
    /// Get an optional string parameter.
    fn opt_str(&self, key: &str) -> Option<String>;
    /// Get a required nested object/value parameter.
    fn require(&self, key: &str) -> Result<Value, WsRpcError>;
    /// Get an optional array of strings as a set: `None` when absent or
    /// `null`, 400 when present but not an array of strings.
    fn opt_str_set(&self, key: &str) -> Result<Option<HashSet<String>>, WsRpcError>;
}

impl ParamExt for Value {
    fn require_str(&self, key: &str) -> Result<String, WsRpcError> {
        self.get(key)
            .and_then(|v| v.as_str())
            .map(|s| s.to_string())
            .ok_or_else(|| {
                WsRpcError::bad_request(format!("Missing required parameter: '{}'", key))
            })
    }

    fn opt_str(&self, key: &str) -> Option<String> {
        self.get(key)
            .and_then(|v| v.as_str())
            .map(|s| s.to_string())
    }

    fn require(&self, key: &str) -> Result<Value, WsRpcError> {
        self.get(key).cloned().ok_or_else(|| {
            WsRpcError::bad_request(format!("Missing required parameter: '{}'", key))
        })
    }

    fn opt_str_set(&self, key: &str) -> Result<Option<HashSet<String>>, WsRpcError> {
        let invalid = || WsRpcError::bad_request(format!("`{}` must be an array of strings", key));
        match self.get(key) {
            None | Some(Value::Null) => Ok(None),
            Some(Value::Array(items)) => items
                .iter()
                .map(|v| v.as_str().map(str::to_string).ok_or_else(invalid))
                .collect::<Result<_, _>>()
                .map(Some),
            Some(_) => Err(invalid()),
        }
    }
}
