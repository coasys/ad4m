//! `crate::api` on wasm32: api/mod.rs without the HTTP server. The ring-2 handler modules
//! are real; the other handler modules register nothing, so their methods answer 404
//! (method not found) in the web executor.
//!
//! Not here: `auth` and `ws_rpc` (the axum socket; its connection loop is `rpc_session`, which
//! the Worker feeds from `postMessage`), `internal` and `openai_compat` (HTTP only).

pub mod errors;
pub mod event_interest;
pub mod events_ws;
pub mod guards;
pub mod rpc_session;
pub mod types;

// ── WS-native handler modules ──
pub mod agent_ws;
pub mod perspective_instances_ws;
pub mod perspectives_ws;
pub mod ws_handler;

// `language.*` gets the install-by-address read (`language.get`) and
// `language.applyTemplate`; the native file's other methods have no web path.
#[path = "languages_ws_wasm.rs"]
pub mod languages_ws;
// `neighbourhood.*` is the native file: join, publish and the telepresence
// handlers all run on the channel-backed languages.
pub mod neighbourhoods_ws;
// `runtime.*` gets only `runtime.linkLanguageTemplates`: the seed's templates
// with their metas, what a client reads before it shares a space.
#[path = "runtime_ws_wasm.rs"]
pub mod runtime_ws;
// `expression.*` is the native file: every method the SDK calls is the
// channel-backed `LanguageController`, which the web host serves.
pub mod expressions_ws;
// `sfu.*` gets only `sfu.getConfig`: the mesh-mode call config with this
// node's ICE servers — rooms and call signalling have no web path.
#[path = "sfu_ws_wasm.rs"]
pub mod sfu_ws;

/// The methods the SDK may send that the web executor does not serve, each
/// registered to answer a clear 501 instead of 404.
#[path = "unsupported_wasm.rs"]
pub mod unsupported_wasm;

// `ai.*` is the native file: the ai_service's model servers are reachable by fetch.
// Its `local*` methods are native-only (registered 501 by `unsupported_wasm`), and the
// binary transcription feed is `web::ai` (there is no axum server here).
pub mod ai_ws;

/// Handler modules outside ring 2: each registers no method on wasm32.
macro_rules! no_handlers {
    ($($module:ident),* $(,)?) => {
        $(
            pub mod $module {
                pub fn register_ws_handlers(_map: &mut super::ws_handler::HandlerMap) {}
            }
        )*
    };
}

no_handlers!(
    agent_session_ws,
    ai_sessions_ws,
    config_ws,
    data_ws,
    host_ws,
    hosting_ws,
    key_login_ws,
    users_ws,
);

/// `identity.*` is outside ring 2: no method is registered, so the frame check that
/// `rpc_session` runs before dispatch has nothing to refuse.
pub mod identity_ws {
    pub fn register_ws_handlers(_map: &mut super::ws_handler::HandlerMap) {}

    /// Native: an `identity.publish` / `identity.cosignIncept` frame that names a member
    /// twice. Those methods answer 404 here, so there is never a refusal.
    pub(crate) fn duplicate_member_refusal(
        _method: &str,
        _frame: &str,
    ) -> Option<super::ws_handler::WsRpcError> {
        None
    }
}
