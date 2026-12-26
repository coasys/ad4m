//! The wasm32 stand-ins for the `identity` submodules the web executor does not run
//! (declared by path in `identity/mod.rs`, which keeps the link path real: `resolver`,
//! `cache`, `backend`). What the tab does not run: the `identity.*` API (`service` —
//! `service()` in `identity/mod.rs` is always the native "not started" answer), the device
//! inbox (`inbox`), the custody channel (`custody`) and rekeys (`rekey`), key login and
//! `src` resolution.
//!
//! `service::identity_of_agent` keeps the native "absent" answer (`None`): a person's profile
//! and the key sessions' watcher are part of the API the web executor does not serve.

/// The service of native `identity::service`: there is none in the web executor.
pub mod service {
    use crate::agent::AgentContext;
    use crate::api::ws_handler::WsRpcError;
    use serde_json::Value;

    /// Never built on wasm32 (`super::service` is always an error).
    pub struct IdentityService {
        _none: (),
    }

    impl IdentityService {
        pub async fn publish_person_profile(
            &self,
            _agent: &AgentContext,
            _profile: &Value,
        ) -> Result<Option<String>, WsRpcError> {
            Err(WsRpcError::not_implemented(
                crate::web::stubs::NotAvailable("the identity service").to_string(),
            ))
        }
    }

    /// No agent speaks for a `did:scid` through the `identity.*` API, which the web executor
    /// does not serve: the native "absent" answer. (The link path resolves identities for real
    /// — `resolver`, `cache` compile here.)
    pub async fn identity_of_agent(_agent_did: &str) -> Option<String> {
        None
    }
}

/// The device inbox of native `identity::inbox`: there is none in the web executor.
pub mod inbox {
    /// Nothing to wake.
    pub fn wake() {}
}

/// The custody channel of native `identity::custody`: there is none in the web executor.
pub mod custody {
    use crate::agent::session::Session;
    use crate::api::ws_handler::WsRpcError;

    /// Refuses every call: the web executor has no custody channel.
    pub fn admit_call(method: &str, _session: &Session) -> Result<(), WsRpcError> {
        Err(WsRpcError::forbidden(format!(
            "{}: the custody credential may not call {method}",
            crate::web::stubs::NotAvailable("the custody channel")
        )))
    }
}

/// The rekey mover of native `identity::rekey`: there is none in the web executor.
pub mod rekey {
    /// Nothing to move: the web executor never rekeys.
    pub fn finish_moves_at_start() {}
}
