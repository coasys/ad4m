//! `crate::ai_service::harness` on wasm32: no tool-calling loop in the web executor (its
//! callers — interpretation, agent sessions, AI sessions — are stubbed or unregistered).
//! Declared by `#[path]` inside `ai_service/mod.rs` so the real `ai_service` compiles.
//!
//! Only `CreditGate` is named by ring 2 (`api::perspectives_ws` implements it for the
//! interpretation auto-processor's calls, which the interpretation stub refuses anyway).

/// Same trait as native `harness::CreditGate`; nothing calls it on wasm32.
#[async_trait::async_trait]
pub trait CreditGate: Send + Sync {
    async fn check(&self) -> anyhow::Result<()>;
}
