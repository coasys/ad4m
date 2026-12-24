//! `crate::runtime_service` on wasm32: no bootstrap seed file and no language-runtime ops in
//! the web executor.
//!
//! Real: `notification_access` (the native file by path).
//! Stubbed: `RuntimeService` without a seed. Trusted agents are the agent itself plus the
//! ones stored in the database (native adds the seed's); there is no direct message language.

// The native file's helpers that only the native runtime_service calls stay
// compiled but uncalled here.
#[allow(dead_code)]
#[path = "../../runtime_service/notification_access.rs"]
pub(crate) mod notification_access;
#[path = "../../runtime_service/seed.rs"]
mod seed;

pub use seed::IdentityStoreSeed;

use crate::agent::{did_for_context, AgentContext};

/// The web executor has no seed and no data folder to name: staging, the universe of a
/// seed without the field.
pub fn built_for() -> ad4m_ldk::universe::Universe {
    ad4m_ldk::universe::Universe::default()
}

/// Web builds have no local seed selection; report their existing universe default.
pub fn selected_universe() -> ad4m_ldk::universe::Universe {
    built_for()
}

/// The web executor has no seed and no service URLs to report: only its universe default.
pub fn universe_info() -> crate::types::UniverseDescriptor {
    crate::types::UniverseDescriptor {
        name: built_for().to_string(),
        ..Default::default()
    }
}

pub struct RuntimeService;

static RUNTIME: RuntimeService = RuntimeService;

impl RuntimeService {
    /// Always there on wasm32 (native panics before `init_global_instance`).
    pub fn with_global_instance<F, R>(func: F) -> R
    where
        F: FnOnce(&RuntimeService) -> R,
    {
        func(&RUNTIME)
    }

    /// Empty: no direct message language in the web executor.
    pub fn get_direct_message_language(&self) -> String {
        String::new()
    }

    /// As the native one: not a method on the instance, so it is called without its lock, and
    /// the main agent is left out while there is none.
    pub fn trusted_agents() -> Vec<String> {
        let mut trusted_agents = crate::db_backend::db_backend()
            .get_all_trusted_agents()
            .unwrap_or_default();
        trusted_agents.extend(did_for_context(&AgentContext::main_agent()).ok());
        trusted_agents.sort();
        trusted_agents.dedup();
        trusted_agents
    }

    pub fn add_trusted_agent(&self, new_agents: Vec<String>) {
        if let Err(e) = crate::db_backend::db_backend().add_trusted_agents(new_agents) {
            log::warn!("add_trusted_agent: {e}");
        }
    }

    pub fn remove_trusted_agent(&self, agents_to_remove: Vec<String>) {
        if let Err(e) = crate::db_backend::db_backend().remove_trusted_agents(agents_to_remove) {
            log::warn!("remove_trusted_agent: {e}");
        }
    }
}
