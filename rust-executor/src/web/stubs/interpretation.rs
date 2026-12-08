//! `crate::perspectives::interpretation` on wasm32: no LLM interpretation in the web
//! executor.
//!
//! Real: `types` (the native `interpretation/types.rs` by path), and three pure helpers that
//! ring 2 uses outside interpretation, copied from native (`class_local_name` and
//! `require_shared_property` from `graph/mod.rs`, `decode_literal_string` from
//! `graph/read.rs`); keep them the same.
//! Stubbed: every interpretation run, transcript read and overlay call is an error
//! ([`NotAvailable`](crate::web::stubs::NotAvailable)).

#[path = "../../perspectives/interpretation/types.rs"]
mod types;
pub use types::*;

use crate::agent::AgentContext;
use crate::perspectives::model_query::types::{ModelShape, Scope};
use crate::perspectives::perspective_instance::PerspectiveInstance;
use std::sync::Arc;

const WHAT: &str = "AI interpretation";

fn unavailable() -> anyhow::Error {
    crate::web::stubs::not_available(WHAT)
}

/// Copy of native `graph::class_local_name`.
pub(crate) fn class_local_name(target_class: &str) -> &str {
    target_class
        .rsplit(|c| c == '/' || c == ':' || c == '#')
        .find(|seg| !seg.is_empty())
        .unwrap_or(target_class)
}

/// Copy of native `graph::require_shared_property`.
pub(crate) fn require_shared_property(
    class: &str,
    property: &crate::perspectives::model_query::types::ShapeProperty,
) -> anyhow::Result<()> {
    if property.local {
        anyhow::bail!(
            "interpretation refuses class `{class}`: its property `{}` is Local, \
             and interpretation reads and writes shared links only",
            property.name
        );
    }
    Ok(())
}

/// Copy of native `graph::read::decode_literal_string`.
pub(crate) fn decode_literal_string(uri: &str) -> Option<String> {
    use ad4m_literal::{Literal, LiteralValue};
    match Literal::from_url(uri.to_string()).ok()?.get().ok()? {
        LiteralValue::String(s) => Some(s),
        _ => None,
    }
}

#[derive(Debug, Clone, Default)]
pub enum DedupStrategy {
    #[default]
    NormalizedString,
    Semantic {
        model: String,
        threshold: f32,
    },
}

pub struct InterpretationRunCursor {
    pub processor: String,
    pub sources: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InterpretationDebug {
    pub prompt: String,
    pub response: String,
}

#[derive(Debug, Clone)]
pub struct InterpretationOutcome {
    pub bases: Vec<String>,
    pub debug: Option<InterpretationDebug>,
    pub flow_proposals: Vec<String>,
}

pub async fn gather_transcript_sparql(
    _perspective: &PerspectiveInstance,
    _sparql: &str,
) -> anyhow::Result<Vec<TranscriptTurn>> {
    Err(unavailable())
}

pub async fn existing_instance_context(
    _perspective: &PerspectiveInstance,
    _shapes: &[ModelShape],
    _scope: Option<&Scope>,
) -> anyhow::Result<ExistingInstances> {
    Err(unavailable())
}

#[allow(clippy::too_many_arguments)]
pub async fn run_interpretation_observed(
    _perspective: &mut PerspectiveInstance,
    _shapes: &[ModelShape],
    _transcript: &[TranscriptTurn],
    _base_prefix: &str,
    _context: &AgentContext,
    _scope: Option<&Scope>,
    _emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    _mint_scopes: &[Scope],
) -> anyhow::Result<Vec<String>> {
    Err(unavailable())
}

#[allow(clippy::too_many_arguments)]
pub(crate) async fn run_interpretation_with_strategy_and_model_linked(
    _perspective: &mut PerspectiveInstance,
    _shapes: &[ModelShape],
    _transcript: &[TranscriptTurn],
    _base_prefix: &str,
    _context: &AgentContext,
    _dedup_strategy: &DedupStrategy,
    _model_override: Option<&str>,
    _scope: Option<&Scope>,
    _cursor: Option<&InterpretationRunCursor>,
    _emit_debug_events: bool,
    _emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    _flow_filter: Option<&[String]>,
    _mint_scopes: &[Scope],
) -> anyhow::Result<InterpretationOutcome> {
    Err(unavailable())
}

#[allow(clippy::too_many_arguments)]
pub async fn run_interpretation_with_harness_and_model(
    _perspective: &mut PerspectiveInstance,
    _shapes: &[ModelShape],
    _transcript: &[TranscriptTurn],
    _base_prefix: &str,
    _context: &AgentContext,
    _model_override: Option<&str>,
    _scope: Option<&Scope>,
    _cursor: Option<&InterpretationRunCursor>,
    _max_tool_calls: u32,
    _caller: Option<Arc<crate::agent::session::Session>>,
    _emit_ctx: Option<&crate::perspectives::auto_processor::events::InterpretationEmitContext>,
    _dedup_on_drain: bool,
    _credit_gate: Option<Arc<dyn crate::ai_service::harness::CreditGate>>,
    _flow_filter: Option<&[String]>,
    _mint_scopes: &[Scope],
) -> anyhow::Result<InterpretationOutcome> {
    Err(unavailable())
}

/// Copy of native `overlay::mint_scope_parents` (a pure check of the request); keep them the
/// same.
pub(crate) fn mint_scope_parents(scopes: &[Scope]) -> anyhow::Result<Vec<(String, String)>> {
    let mut parents = scopes
        .iter()
        .enumerate()
        .map(|(index, scope)| match scope {
            Scope::Raw { id, predicate } => Ok((id.clone(), predicate.clone())),
            Scope::Model { .. } => Err(anyhow::anyhow!(
                "mintScopes[{index}] must be a `Raw` scope (id + predicate); \
                 `Model` scopes carry no linking predicate"
            )),
            Scope::Traverse { .. } => Err(anyhow::anyhow!(
                "mintScopes[{index}] must be a `Raw` scope (id + predicate); \
                 `Traverse` scopes describe a read and name no single parent"
            )),
            Scope::Contained(_) => Err(anyhow::anyhow!(
                "mintScopes[{index}] must be a `Raw` scope (id + predicate); \
                 a containment scope `{{ id }}` names no predicate to write"
            )),
        })
        .collect::<anyhow::Result<Vec<_>>>()?;
    let mut seen = std::collections::HashSet::new();
    parents.retain(|parent| seen.insert(parent.clone()));
    Ok(parents)
}

pub mod overlay {
    use super::unavailable;
    use crate::agent::AgentContext;
    use crate::perspectives::hardwired_class::HardwiredClass;
    use crate::perspectives::model_query::types::Scope;
    use crate::perspectives::perspective_instance::PerspectiveInstance;

    // The hard-wired classes, as native `overlay/classes.rs` declares them (same SDNA files),
    // so the hard-wired class list is the same in the web executor.
    const INTERP_RUN_SDNA: &str =
        include_str!("../../perspectives/hardwired_sdna/interpretation_run.json");
    const INTERP_OVERLAY_SDNA: &str =
        include_str!("../../perspectives/hardwired_sdna/interpretation_overlay.json");

    /// The hard-wired `InterpretationOverlay` class.
    pub(crate) const INTERPRETATION_OVERLAY: HardwiredClass =
        HardwiredClass::new(INTERP_OVERLAY_SDNA);

    /// The hard-wired `InterpretationRun` class.
    pub(crate) const INTERPRETATION_RUN: HardwiredClass = HardwiredClass {
        sdna: INTERP_RUN_SDNA,
        newest_path: Some("ad4m://interp/debug_response"),
        removed_path: None,
    };

    /// Same shape as native `overlay::OverlayView` (the RPC contract names it).
    #[derive(Debug, Clone, serde::Serialize, serde::Deserialize, ts_rs::TS)]
    pub(crate) struct OverlayView {
        pub base: String,
        pub kind: String,
        pub run: Option<String>,
        pub inferred: Vec<(String, serde_json::Value)>,
    }

    pub(crate) async fn list_overlays(
        _perspective: &PerspectiveInstance,
        _scope: Option<&Scope>,
    ) -> anyhow::Result<Vec<OverlayView>> {
        Err(unavailable())
    }

    pub(crate) async fn accept_interpretation(
        _perspective: &mut PerspectiveInstance,
        _base: &str,
        _property: Option<&str>,
        _context: &AgentContext,
    ) -> anyhow::Result<()> {
        Err(unavailable())
    }

    pub(crate) async fn reject_interpretation(
        _perspective: &mut PerspectiveInstance,
        _base: &str,
        _property: Option<&str>,
        _context: &AgentContext,
    ) -> anyhow::Result<()> {
        Err(unavailable())
    }
}
