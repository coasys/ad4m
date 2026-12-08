//! `Language` on wasm32: an address and the capability set its host reported
//! (`register_language`). `has()` answers for what the language advertised; a
//! call for an advertised capability goes through the host channel
//! (`crate::language_host`), and a capability it did not advertise gets the
//! native absent answer (nothing to commit, sync, render, no peers, no
//! telepresence). A perspective with a link language the host does not serve
//! then works as a private one.

use super::capability::{get_capabilities, Capability};
use crate::types::{
    LinkExpression, OnlineAgent, Perspective, PerspectiveDiff, PerspectiveExpression,
};
use anyhow::Error as AnyError;
use std::collections::HashSet;
use std::sync::Arc;

#[derive(Clone)]
pub struct Language {
    address: String,
    capabilities: Arc<HashSet<Capability>>,
}

impl Language {
    /// The capabilities the host registered the address with; an address
    /// nobody registered gets the empty set, as before.
    pub fn new(address: String) -> Self {
        Self {
            capabilities: get_capabilities(&address),
            address,
        }
    }

    pub fn address(&self) -> &str {
        &self.address
    }

    /// Whether the language's host-reported capability set contains `cap`.
    pub fn has(&self, cap: Capability) -> bool {
        self.capabilities.contains(&cap)
    }

    pub async fn commit(&mut self, diff: PerspectiveDiff) -> Result<Option<String>, AnyError> {
        if !self.has(Capability::PerspectiveCommit) {
            return Ok(None);
        }
        crate::language_host::language::commit(&self.address, &diff).await
    }

    pub async fn sync(&mut self) -> Result<(), AnyError> {
        if !self.has(Capability::PerspectiveSync) {
            return Ok(());
        }
        crate::language_host::language::sync(&self.address).await
    }

    pub async fn current_revision(&mut self) -> Result<Option<String>, AnyError> {
        if !self.has(Capability::PerspectiveCurrentRevision) {
            return Ok(None);
        }
        crate::language_host::language::current_revision(&self.address).await
    }

    pub async fn render(&mut self) -> Result<Option<Perspective>, AnyError> {
        if !self.has(Capability::PerspectiveRender) {
            return Ok(None);
        }
        crate::language_host::language::render(&self.address).await
    }

    pub async fn set_local_agents(&mut self, agents: Vec<String>) -> Result<(), AnyError> {
        if !self.has(Capability::PeersLocal) {
            return Ok(());
        }
        crate::language_host::language::set_local_agents(&self.address, agents).await
    }

    /// `None`: without `Capability::PerspectiveMissing` no remote is known.
    pub async fn missing(
        &mut self,
        links: &[LinkExpression],
    ) -> Result<Option<Vec<LinkExpression>>, AnyError> {
        if !self.has(Capability::PerspectiveMissing) {
            return Ok(None);
        }
        crate::language_host::language::missing(&self.address, links).await
    }

    pub async fn others(&mut self) -> Result<Vec<String>, AnyError> {
        if !self.has(Capability::PeersRemote) {
            return Ok(Vec::new());
        }
        crate::language_host::language::others(&self.address).await
    }

    /// Native's answer (`src/languages/language.rs`): a language has a
    /// telepresence adapter iff it advertises any telepresence-* capability.
    pub async fn has_telepresence_adapter(&mut self) -> Result<bool, AnyError> {
        Ok(self.has(Capability::TelepresenceSetStatus)
            || self.has(Capability::TelepresenceGetAgents)
            || self.has(Capability::TelepresenceSendSignal)
            || self.has(Capability::TelepresenceSendBroadcast))
    }

    pub async fn set_online_status(
        &mut self,
        status: PerspectiveExpression,
    ) -> Result<(), AnyError> {
        if !self.has(Capability::TelepresenceSetStatus) {
            return Ok(());
        }
        crate::language_host::language::set_online_status(&self.address, &status).await
    }

    pub async fn get_online_agents(&mut self) -> Result<Vec<OnlineAgent>, AnyError> {
        if !self.has(Capability::TelepresenceGetAgents) {
            return Ok(Vec::new());
        }
        crate::language_host::language::get_online_agents(&self.address).await
    }

    pub async fn send_signal(
        &mut self,
        remote_agent_did: String,
        payload: PerspectiveExpression,
    ) -> Result<(), AnyError> {
        if !self.has(Capability::TelepresenceSendSignal) {
            return Ok(());
        }
        crate::language_host::language::send_signal(&self.address, &remote_agent_did, &payload)
            .await
    }

    pub async fn send_broadcast(&mut self, payload: PerspectiveExpression) -> Result<(), AnyError> {
        if !self.has(Capability::TelepresenceSendBroadcast) {
            return Ok(());
        }
        crate::language_host::language::send_broadcast(&self.address, &payload).await
    }
}
