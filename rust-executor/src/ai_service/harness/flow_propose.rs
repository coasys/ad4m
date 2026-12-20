//! Flow-transition propose tool for the interpretation-pass harness.
//!
//! Companion to [`super::propose`] — per-flow surface instead of per-class,
//! same decorator pattern and `HintBuffer` drain. Scope and rationale in
//! [`FlowTransitionProposeProvider`] and [`propose_transition_tool_schema`].

use super::provider::{HintBuffer, ToolSchema};
use crate::perspectives::flow_context::FlowContext;
use crate::perspectives::interpretation::LlmFlowProposal;
use serde_json::{json, Value};
use std::sync::Arc;

// ── buffer ────────────────────────────────────────────────────────────────

/// Per-pass accumulator for [`LlmFlowProposal`]s emitted by
/// `_propose_transition` tool calls. The engine drains it at pass end and
/// threads the hints into
/// [`crate::perspectives::flow_evaluator::run_engine_proposal_pass`].
pub type FlowProposalBuffer = HintBuffer<LlmFlowProposal>;

// ── tool naming ───────────────────────────────────────────────────────────

/// Tool-name suffix reserved for the flow-propose surface. Kept `pub`
/// so [`super`]'s decorator (slice 10.7b) can dispatch on it symmetrically
/// with `propose::strip_class_suffix`.
pub const PROPOSE_TRANSITION_SUFFIX: &str = "_propose_transition";

/// `{FlowName}_propose_transition` — the LLM sees the flow's declared
/// `name` verbatim (same as SHACL classes: no case-mangling).
pub fn propose_transition_tool_name(flow_name: &str) -> String {
    format!("{flow_name}{PROPOSE_TRANSITION_SUFFIX}")
}

/// Inverse of [`propose_transition_tool_name`]. Returns `Some(flow_name)`
/// when `tool_name` ends with [`PROPOSE_TRANSITION_SUFFIX`] and the prefix
/// is non-empty; `None` otherwise. Slice 10.7b's dispatcher uses this to
/// route tool calls back to a specific [`FlowContext`].
pub fn strip_flow_suffix(tool_name: &str) -> Option<&str> {
    tool_name
        .strip_suffix(PROPOSE_TRANSITION_SUFFIX)
        .filter(|prefix| !prefix.is_empty())
}

// ── schema ────────────────────────────────────────────────────────────────

/// Build the `_propose_transition` [`ToolSchema`] for one active flow.
///
/// `group` is every live [`FlowContext`] sharing one flow name (non-empty,
/// as produced by `tools()`).
///
/// Non-obvious choices: `instance` uses `enum` (not `const`) so every live
/// instance of the flow stays visible on the tool surface. The tool is
/// emitted even for terminal states (no enum on `toState`) to keep the
/// prompt cache stable across passes.
pub fn propose_transition_tool_schema(group: &[&FlowContext]) -> ToolSchema {
    let first = group
        .first()
        .expect("propose_transition_tool_schema: empty group");
    let mut description = if group.len() == 1 {
        format!(
            "Propose advancing flow '{flow}' (instance {inst}, currently in state '{state}') \
             to a reachable next state.",
            flow = first.flow_name,
            inst = first.instance_uri,
            state = first.current_state,
        )
    } else {
        let listing = group
            .iter()
            .map(|c| format!("{} (currently '{}')", c.instance_uri, c.current_state))
            .collect::<Vec<_>>()
            .join("; ");
        format!(
            "Propose advancing flow '{flow}' to a reachable next state for one of its live \
             instances: {listing}.",
            flow = first.flow_name,
        )
    };
    description.push_str(
        " Only propose when the transcript provides evidence for the state's `requires` \
         clause; the deterministic post-processor will discard hints that don't match a \
         satisfied transition. Provide a short natural-language `reason` if useful — it lands \
         as the proposal's on-graph rationale.",
    );
    if let Some(hint) = first.flow_interpretation_hint.as_deref() {
        if !hint.trim().is_empty() {
            description.push_str("\n\nFlow-level frame: ");
            description.push_str(hint.trim());
        }
    }

    let instance_uris: Vec<String> = group.iter().map(|c| c.instance_uri.clone()).collect();

    // Union across the group, first-seen order.
    let mut next_state_names: Vec<String> = Vec::new();
    for ctx in group {
        for s in &ctx.reachable_next_states {
            if !next_state_names.contains(&s.name) {
                next_state_names.push(s.name.clone());
            }
        }
    }

    let mut to_state_schema = json!({
        "type": "string",
        "description":
            "Name of the target state to propose. Must be one of the reachable next states of \
             the addressed instance."
    });
    if !next_state_names.is_empty() {
        to_state_schema["enum"] = json!(next_state_names);
    }

    ToolSchema {
        name: propose_transition_tool_name(&first.flow_name),
        description,
        parameters: json!({
            "type": "object",
            "properties": {
                "instance": {
                    "type": "string",
                    "enum": instance_uris,
                    "description":
                        "Instance URI this proposal is about. Must equal a URI shown in the \
                         `## Active flows` prompt block."
                },
                "toState": to_state_schema,
                "reason": {
                    "type": "string",
                    "description":
                        "Optional short natural-language rationale. Written to the proposal's \
                         `rationale` field on the graph."
                }
            },
            "required": ["instance", "toState"],
            "additionalProperties": false
        }),
        side_effect: crate::ai_service::harness::provider::SideEffect::Write,
    }
}

// ── decorator ─────────────────────────────────────────────────────────────

use super::provider::ToolProvider;
use anyhow::{anyhow, Result};
use async_trait::async_trait;

/// [`ToolProvider`] decorator that adds one `{FlowName}_propose_transition`
/// tool per active [`FlowContext`] on top of an inner provider. Symmetric
/// to [`super::propose::ProposeWritesProvider`].
///
/// Contexts are fixed at construction (new mid-pass instances skip until
/// the next pass). Multiple contexts sharing a `flow_name` share one tool;
/// the LLM picks the right instance via the required `instance` field.
pub struct FlowTransitionProposeProvider<P: ToolProvider + ?Sized> {
    inner: Arc<P>,
    contexts: Vec<FlowContext>,
    buffer: FlowProposalBuffer,
    /// Flow proposals refused at the call (missing `toState`, unknown instance).
    /// A pass whose proposals were all refused did not write what it tried to.
    rejected: Arc<std::sync::atomic::AtomicUsize>,
}

impl<P: ToolProvider + ?Sized> FlowTransitionProposeProvider<P> {
    /// How many `{Flow}_propose_transition` calls were refused.
    pub fn rejected(&self) -> Arc<std::sync::atomic::AtomicUsize> {
        self.rejected.clone()
    }

    pub fn new(inner: Arc<P>, contexts: Vec<FlowContext>, buffer: FlowProposalBuffer) -> Self {
        Self {
            inner,
            contexts,
            buffer,
            rejected: Arc::default(),
        }
    }
}

#[async_trait]
impl<P> ToolProvider for FlowTransitionProposeProvider<P>
where
    P: ToolProvider + ?Sized + Send + Sync,
{
    async fn tools(&self) -> Vec<ToolSchema> {
        let mut out = self.inner.tools().await;
        // One tool per distinct flow name (OpenAI rejects duplicate
        // function names), covering EVERY live instance of that
        // flow: the schema's `instance` enum lists all of them, so a
        // schema-obedient model can attribute any instance, not just the
        // first one seen. Groups preserve first-seen flow order.
        let mut order: Vec<&str> = Vec::new();
        let mut groups: std::collections::HashMap<&str, Vec<&FlowContext>> =
            std::collections::HashMap::new();
        for ctx in &self.contexts {
            let entry = groups.entry(ctx.flow_name.as_str()).or_default();
            if entry.is_empty() {
                order.push(ctx.flow_name.as_str());
            }
            entry.push(ctx);
        }
        for flow_name in order {
            out.push(propose_transition_tool_schema(&groups[flow_name]));
        }
        out
    }

    async fn call(&self, name: &str, args: Value) -> Result<String> {
        if let Some(flow_name) = strip_flow_suffix(name) {
            let result = self.handle_propose_transition(flow_name, args);
            if result.is_err() {
                self.rejected
                    .fetch_add(1, std::sync::atomic::Ordering::SeqCst);
            }
            return result;
        }
        self.inner.call(name, args).await
    }
}

impl<P: ToolProvider + ?Sized> FlowTransitionProposeProvider<P> {
    fn handle_propose_transition(&self, flow_name: &str, args: Value) -> Result<String> {
        // Collect FlowContexts for this flow name up front — used both to
        // reject unknown flows and to disambiguate by instance URI when
        // multiple live instances of the same flow are in the pass.
        let matching: Vec<&FlowContext> = self
            .contexts
            .iter()
            .filter(|c| c.flow_name == flow_name)
            .collect();
        if matching.is_empty() {
            return Err(anyhow!(
                "{flow_name}_propose_transition: no active flow named `{flow_name}` in this \
                 pass. This tool should not have been advertised — treat this as a signal \
                 to stop calling it and answer with the extraction JSON."
            ));
        }

        // One parser per wire shape: `LlmFlowProposal`'s serde derive is the
        // same parser the strategy path uses for `flow_proposals` entries.
        // Unknown extra fields are ignored — the schema's
        // `additionalProperties: false` is a hint to the LLM, not a gate.
        let hint: LlmFlowProposal = serde_json::from_value(args).map_err(|e| {
            anyhow!(
                "{flow_name}_propose_transition: invalid arguments ({e}). Required: \
                 `instance` (string), `toState` (string); optional: `reason` (string)."
            )
        })?;

        // Defence-in-depth: `instance` matches one of the active FlowContexts.
        // Schema `const` enforced this on obedient LLMs; chat models that
        // ignore JSON Schema constraints can still send a mismatched URI.
        // A hint that names an instance we're not tracking would never
        // match a SatisfiedTransition in `run_engine_proposal_pass`, so we
        // reject early with an actionable error the LLM can recover from.
        let ctx = matching
            .iter()
            .find(|c| c.instance_uri == hint.instance)
            .ok_or_else(|| {
                let valid = matching
                    .iter()
                    .map(|c| c.instance_uri.as_str())
                    .collect::<Vec<_>>()
                    .join(", ");
                anyhow!(
                    "{flow_name}_propose_transition: `instance` `{}` is not an active \
                     `{flow_name}` FlowInstance in this pass. Valid instance URIs: {valid}. \
                     Copy the URI verbatim from the `## Active flows` prompt block.",
                    hint.instance
                )
            })?;

        // Defence-in-depth: `toState` is one of the reachable next states.
        // The schema's enum advertised the same set (empty for a terminal
        // state), but chat models may ignore JSON Schema constraints.
        let valid_targets: Vec<&str> = ctx
            .reachable_next_states
            .iter()
            .map(|s| s.name.as_str())
            .collect();
        if !valid_targets.iter().any(|s| *s == hint.to_state) {
            return Err(anyhow!(
                "{flow_name}_propose_transition: `toState` `{}` is not a reachable next \
                 state from `{}`. Valid targets: {}.",
                hint.to_state,
                ctx.current_state,
                if valid_targets.is_empty() {
                    "none — the instance is in a terminal state; do not propose \
                     transitions for it in this pass"
                        .to_string()
                } else {
                    valid_targets.join(", ")
                }
            ));
        }

        // Buffered hint is a plain data record; the deterministic
        // post-processor (`run_engine_proposal_pass`) decides whether it
        // actually turns into a FlowTransitionProposal on the graph.
        let ack_uri = hint.instance.clone();
        let ack_to_state = hint.to_state.clone();
        self.buffer.push(hint);

        Ok(format!(
            "proposed transition: {ack_uri} → `{ack_to_state}` (buffered; the deterministic \
             post-processor validates against the state's `requires` clause before writing \
             a proposal)"
        ))
    }
}

// ── tests ─────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::flow_context::{ContentionStatus, NextStateSummary};

    fn ctx_delivery_scoped() -> FlowContext {
        FlowContext {
            flow_name: "Delivery".to_string(),
            instance_uri: "ad4m://flow/instance/abc".to_string(),
            subject: "literal:string:task-42".to_string(),
            current_state: "Identified".to_string(),
            flow_interpretation_hint: Some(
                "Team task board — advance items as evidence accrues.".to_string(),
            ),
            reachable_next_states: vec![
                NextStateSummary {
                    name: "Scoped".to_string(),
                    interpretation_hint: Some("Owner + acceptance criteria named.".to_string()),
                    requires_human_readable: String::new(),
                    semantic_check: None,
                    consensus_rule: None,
                },
                NextStateSummary {
                    name: "InProgress".to_string(),
                    interpretation_hint: None,
                    requires_human_readable: String::new(),
                    semantic_check: None,
                    consensus_rule: None,
                },
            ],
            consensus_rule: None,
            contested: ContentionStatus::NotContested,
        }
    }

    fn ctx_terminal_state() -> FlowContext {
        FlowContext {
            flow_name: "Delivery".to_string(),
            instance_uri: "ad4m://flow/instance/done".to_string(),
            subject: "literal:string:task-done".to_string(),
            current_state: "Done".to_string(),
            flow_interpretation_hint: None,
            reachable_next_states: vec![],
            consensus_rule: None,
            contested: ContentionStatus::NotContested,
        }
    }

    // ── name helpers ─────────────────────────────────────────────────────

    #[test]
    fn tool_name_composes_flow_plus_suffix() {
        assert_eq!(
            propose_transition_tool_name("Delivery"),
            "Delivery_propose_transition"
        );
    }

    #[test]
    fn strip_flow_suffix_recovers_flow_name() {
        assert_eq!(
            strip_flow_suffix("Delivery_propose_transition"),
            Some("Delivery")
        );
        assert_eq!(
            strip_flow_suffix("Deliberation_propose_transition"),
            Some("Deliberation")
        );
    }

    #[test]
    fn strip_flow_suffix_rejects_non_matches() {
        assert_eq!(strip_flow_suffix("Delivery_create"), None);
        assert_eq!(strip_flow_suffix("_propose_transition"), None);
        assert_eq!(strip_flow_suffix(""), None);
    }

    // ── schema shape ─────────────────────────────────────────────────────

    #[test]
    fn schema_shape_from_delivery_scoped() {
        let schema = propose_transition_tool_schema(&[&ctx_delivery_scoped()]);
        // name
        assert_eq!(schema.name, "Delivery_propose_transition");
        // instance enum covers every live instance
        assert_eq!(
            schema.parameters["properties"]["instance"]["enum"],
            json!(["ad4m://flow/instance/abc"])
        );
        // toState enum lists reachable states
        let enum_values = schema.parameters["properties"]["toState"]["enum"]
            .as_array()
            .expect("toState enum present when states exist")
            .clone();
        assert_eq!(enum_values, vec![json!("Scoped"), json!("InProgress")]);
        // required array
        let required = schema.parameters["required"]
            .as_array()
            .expect("required[] present")
            .clone();
        assert_eq!(required, vec![json!("instance"), json!("toState")]);
        // no extra properties
        assert_eq!(schema.parameters["additionalProperties"], json!(false));
        // interpretationHint inlined in description
        assert!(
            schema.description.contains("Team task board"),
            "expected flow interpretationHint in description; got: {}",
            schema.description
        );
    }

    /// Two live instances of one flow share one tool whose `instance` enum
    /// names BOTH — a schema-obedient model can attribute either (a `const`
    /// pinned to the first would hide the second from the tool surface).
    #[test]
    fn schema_enumerates_every_live_instance_of_a_flow() {
        let a = ctx_delivery_scoped();
        let mut b = ctx_delivery_scoped();
        b.instance_uri = "ad4m://flow/instance/def".into();
        b.current_state = "Scoped".into();
        let schema = propose_transition_tool_schema(&[&a, &b]);
        assert_eq!(
            schema.parameters["properties"]["instance"]["enum"],
            json!(["ad4m://flow/instance/abc", "ad4m://flow/instance/def"])
        );
        assert!(
            schema.description.contains("ad4m://flow/instance/def"),
            "description must list every instance with its state: {}",
            schema.description
        );
    }

    #[test]
    fn schema_omits_enum_when_no_reachable_states() {
        // Terminal state (Done) has no outbound transitions — the tool
        // should still exist (surface stability) but not constrain toState.
        let schema = propose_transition_tool_schema(&[&ctx_terminal_state()]);
        assert_eq!(schema.name, "Delivery_propose_transition");
        assert!(
            schema.parameters["properties"]["toState"]
                .get("enum")
                .is_none(),
            "no enum expected for terminal state"
        );
    }

    #[test]
    fn schema_description_omits_hint_section_when_hint_is_blank_or_absent() {
        let mut ctx = ctx_delivery_scoped();
        ctx.flow_interpretation_hint = Some("   ".to_string());
        let schema = propose_transition_tool_schema(&[&ctx]);
        assert!(!schema.description.contains("Flow-level frame:"));

        ctx.flow_interpretation_hint = None;
        let schema = propose_transition_tool_schema(&[&ctx]);
        assert!(!schema.description.contains("Flow-level frame:"));
    }

    // ── decorator tests (slice 10.7b) ─────────────────────────────────

    /// Inner provider that surfaces one static read tool and echoes any
    /// call name — lets the decorator tests verify delegation without
    /// pulling in a real perspective / MCP.
    struct EchoInner;

    #[async_trait]
    impl ToolProvider for EchoInner {
        async fn tools(&self) -> Vec<ToolSchema> {
            vec![ToolSchema::zero_arg("noop", "inner read tool")]
        }
        async fn call(&self, name: &str, _args: Value) -> Result<String> {
            Ok(format!("inner:{name}"))
        }
    }

    fn make_provider(
        contexts: Vec<FlowContext>,
    ) -> (
        Arc<FlowTransitionProposeProvider<EchoInner>>,
        FlowProposalBuffer,
    ) {
        let buffer = FlowProposalBuffer::new();
        let p = Arc::new(FlowTransitionProposeProvider::new(
            Arc::new(EchoInner),
            contexts,
            buffer.clone(),
        ));
        (p, buffer)
    }

    #[tokio::test]
    async fn tools_surface_shape() {
        // Two Delivery contexts + one Deliberation: same-name contexts collapse
        // to one tool entry (instance enum lists both), distinct names each
        // get their own entry. Inner tool is always preserved.
        let mut deliberation = ctx_delivery_scoped();
        deliberation.flow_name = "Deliberation".into();
        deliberation.instance_uri = "ad4m://flow/instance/xyz".into();
        let (p, _buf) = make_provider(vec![
            ctx_delivery_scoped(),
            ctx_terminal_state(),
            deliberation,
        ]);
        let tools = p.tools().await;
        let names: Vec<&str> = tools.iter().map(|t| t.name.as_str()).collect();
        // inner tool preserved
        assert!(names.contains(&"noop"), "inner tool preserved");
        // same-name Delivery contexts collapse to one entry covering both instances
        let delivery: Vec<&ToolSchema> = tools
            .iter()
            .filter(|t| t.name == "Delivery_propose_transition")
            .collect();
        assert_eq!(
            delivery.len(),
            1,
            "duplicate flow-name contexts collapse to one tool"
        );
        assert_eq!(
            delivery[0].parameters["properties"]["instance"]["enum"],
            json!(["ad4m://flow/instance/abc", "ad4m://flow/instance/done"])
        );
        // distinct flow names each get their own tool
        assert!(names.contains(&"Deliberation_propose_transition"));
    }

    #[tokio::test]
    async fn a_refused_flow_proposal_is_counted_and_a_read_is_not() {
        let (p, buf) = make_provider(vec![ctx_delivery_scoped()]);
        p.call("noop", json!({})).await.expect("a read delegates");
        assert_eq!(p.rejected().load(std::sync::atomic::Ordering::SeqCst), 0);
        let err = p
            .call(
                "Delivery_propose_transition",
                json!({"instance": "ad4m://flow/instance/abc"}),
            )
            .await
            .expect_err("missing toState is refused");
        assert!(err.to_string().contains("toState"), "{err}");
        assert_eq!(p.rejected().load(std::sync::atomic::Ordering::SeqCst), 1);
        assert_eq!(buf.len(), 0, "a refusal is not buffered");
        p.call(
            "Delivery_propose_transition",
            json!({
                "instance": "ad4m://flow/instance/abc",
                "toState": "Scoped"
            }),
        )
        .await
        .expect("a valid proposal is accepted");
        assert_eq!(
            p.rejected().load(std::sync::atomic::Ordering::SeqCst),
            1,
            "an accepted proposal is not a refusal"
        );
    }

    #[tokio::test]
    async fn call_unknown_tool_delegates_to_inner() {
        let (p, buf) = make_provider(vec![ctx_delivery_scoped()]);
        let out = p.call("noop", json!({})).await.expect("delegated call");
        assert_eq!(out, "inner:noop");
        assert_eq!(buf.len(), 0, "delegation must not touch the buffer");
    }

    #[tokio::test]
    async fn call_propose_transition_buffers_hint_and_returns_ack() {
        let (p, buf) = make_provider(vec![ctx_delivery_scoped()]);
        let out = p
            .call(
                "Delivery_propose_transition",
                json!({
                    "instance": "ad4m://flow/instance/abc",
                    "toState": "Scoped",
                    "reason": "owner and acceptance criteria named in message m17"
                }),
            )
            .await
            .expect("buffered call");
        assert!(out.contains("proposed transition"));
        assert!(out.contains("Scoped"));

        let drained = buf.drain();
        assert_eq!(drained.len(), 1);
        assert_eq!(drained[0].instance, "ad4m://flow/instance/abc");
        assert_eq!(drained[0].to_state, "Scoped");
        assert_eq!(
            drained[0].reason.as_deref(),
            Some("owner and acceptance criteria named in message m17")
        );
    }

    #[tokio::test]
    async fn call_omitted_reason_buffers_hint_with_none_rationale() {
        let (p, buf) = make_provider(vec![ctx_delivery_scoped()]);
        p.call(
            "Delivery_propose_transition",
            json!({
                "instance": "ad4m://flow/instance/abc",
                "toState": "Scoped"
            }),
        )
        .await
        .expect("buffered call");
        let drained = buf.drain();
        assert_eq!(drained.len(), 1);
        assert_eq!(drained[0].reason, None);
    }

    #[tokio::test]
    async fn error_cases_are_actionable() {
        struct Case {
            name: &'static str,
            contexts_fn: fn() -> Vec<FlowContext>,
            tool: &'static str,
            args: Value,
            needles: &'static [&'static str],
        }
        let cases = [
            Case {
                name: "unknown flow",
                contexts_fn: || vec![ctx_delivery_scoped()],
                tool: "Ghost_propose_transition",
                args: json!({"instance": "x", "toState": "Y"}),
                needles: &["no active flow named `Ghost`"],
            },
            Case {
                name: "mismatched instance",
                contexts_fn: || vec![ctx_delivery_scoped()],
                tool: "Delivery_propose_transition",
                args: json!({"instance": "ad4m://flow/instance/OTHER", "toState": "Scoped"}),
                needles: &["ad4m://flow/instance/OTHER", "ad4m://flow/instance/abc"],
            },
            Case {
                name: "unreachable to_state",
                contexts_fn: || vec![ctx_delivery_scoped()],
                tool: "Delivery_propose_transition",
                args: json!({"instance": "ad4m://flow/instance/abc", "toState": "Done"}),
                needles: &["`Done`", "Scoped", "InProgress"],
            },
            Case {
                name: "terminal instance",
                contexts_fn: || vec![ctx_terminal_state()],
                tool: "Delivery_propose_transition",
                args: json!({"instance": "ad4m://flow/instance/done", "toState": "Anything"}),
                needles: &["terminal state", "`Done`"],
            },
            Case {
                name: "missing required field",
                contexts_fn: || vec![ctx_delivery_scoped()],
                tool: "Delivery_propose_transition",
                args: json!({"instance": "ad4m://flow/instance/abc"}),
                needles: &["missing field `toState`"],
            },
            Case {
                name: "non-object args",
                contexts_fn: || vec![ctx_delivery_scoped()],
                tool: "Delivery_propose_transition",
                args: json!("nope"),
                needles: &["invalid arguments"],
            },
        ];
        for case in &cases {
            let (p, buf) = make_provider((case.contexts_fn)());
            let err = p
                .call(case.tool, case.args.clone())
                .await
                .expect_err(case.name);
            let msg = err.to_string();
            for needle in case.needles {
                assert!(
                    msg.contains(needle),
                    "{}: expected `{needle}` in `{msg}`",
                    case.name
                );
            }
            assert_eq!(buf.len(), 0, "{}: buffer must stay empty", case.name);
        }
    }

    #[tokio::test]
    async fn call_disambiguates_multi_instance_by_uri() {
        let mut second = ctx_delivery_scoped();
        second.instance_uri = "ad4m://flow/instance/second".into();
        second.current_state = "Scoped".into();
        second.reachable_next_states = vec![NextStateSummary {
            name: "InProgress".into(),
            interpretation_hint: None,
            requires_human_readable: String::new(),
            semantic_check: None,
            consensus_rule: None,
        }];
        let (p, buf) = make_provider(vec![ctx_delivery_scoped(), second]);

        // Route to the SECOND instance — reachable_next_states differs
        // (only `InProgress`) so routing correctness is observable via
        // which target-state error surfaces.
        p.call(
            "Delivery_propose_transition",
            json!({
                "instance": "ad4m://flow/instance/second",
                "toState": "InProgress"
            }),
        )
        .await
        .expect("routed to second instance");
        let drained = buf.drain();
        assert_eq!(drained.len(), 1);
        assert_eq!(drained[0].instance, "ad4m://flow/instance/second");

        // And confirm the FIRST instance still refuses `InProgress` when
        // called with its own URI — it accepts `Scoped` OR `InProgress`
        // per fixture, so pick something clearly out of range.
        let err = p
            .call(
                "Delivery_propose_transition",
                json!({
                    "instance": "ad4m://flow/instance/abc",
                    "toState": "Done"
                }),
            )
            .await
            .expect_err("first instance target validation still fires");
        assert!(err.to_string().contains("`Done`"));
    }
}
