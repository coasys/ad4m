//! The moves an agent may make now (`perspective.flowActions`).
//!
//! Nothing here writes. An entry without a refusal is a move
//! `propose_flow_transition` takes on the same data; an entry with one says why
//! it would not. A move that is not listed at all is refused as `not-reachable`.

use serde::{Deserialize, Serialize};
use ts_rs::TS;

use super::propose::check_edge;
use super::receipt::is_terminal_state;
use super::refusal::FlowRefusal;
use super::{derive_states, DerivedFlow};
use crate::agent::AgentContext;
use crate::perspectives::flow_context::{
    load_all_flow_instances, load_flow_instances, load_shacl_flows,
};
use crate::perspectives::flow_evaluator::{recompute_evidence_hash, EvidenceSeal};
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::sparql_store::EvalStop;

/// One transition out of the state a flow instance stands in.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
#[ts(export)]
pub struct FlowAction {
    /// The flow instance to move: `instanceUri` of `proposeFlowTransition`.
    pub instance: String,
    /// The flow's URI.
    pub flow: String,
    /// The expression the instance runs about.
    pub subject: String,
    /// The transition's name, for a button label.
    pub action: String,
    pub from_state: String,
    /// `toState` of `proposeFlowTransition`.
    pub to_state: String,
    /// The run ends in `to_state`, so the proposal may name outputs.
    pub terminal: bool,
    /// Why the executor would refuse this move now. `null`: it would take it.
    pub refusal: Option<FlowRefusal>,
}

/// Every transition out of the current state of every flow instance about
/// `base`, or of every instance when `base` is `None`, judged for `context`'s
/// agent. An instance whose definition is gone or whose state cannot be derived
/// has no entry: no move on it is offered.
pub async fn flow_actions(
    perspective: &PerspectiveInstance,
    base: Option<&str>,
    context: &AgentContext,
) -> anyhow::Result<Vec<FlowAction>> {
    let records = match base {
        Some(base) => load_flow_instances(perspective, &[base.to_string()]).await?,
        None => load_all_flow_instances(perspective).await?,
    };
    if records.is_empty() {
        return Ok(Vec::new());
    }
    let flows = load_shacl_flows(&EvalStop::none(), perspective).await?;
    let did = crate::agent::did_for_context(context)?;
    let mut actions = Vec::new();
    for DerivedFlow { record, contested } in derive_states(perspective, &records, &flows).await {
        let Some(flow) = flows.get(&record.flow_uri) else {
            continue;
        };
        for transition in &flow.transitions {
            if transition.from_state != record.current_state {
                continue;
            }
            let to = &transition.to_state;
            let refusal = match check_edge(
                flow,
                &record.instance_uri,
                &record.current_state,
                contested.as_ref(),
                to,
            ) {
                Err(refusal) => Some(refusal),
                Ok(_) => match recompute_evidence_hash(perspective, flow, &record, to, &did).await?
                {
                    EvidenceSeal::Unmet => Some(FlowRefusal::GuardUnmet { to: to.clone() }),
                    EvidenceSeal::Sealed(_) | EvidenceSeal::NoGuard => None,
                },
            };
            actions.push(FlowAction {
                instance: record.instance_uri.clone(),
                flow: record.flow_uri.clone(),
                subject: record.subject.clone(),
                action: transition.action_name.clone(),
                from_state: record.current_state.clone(),
                to_state: to.clone(),
                terminal: is_terminal_state(flow, to),
                refusal,
            });
        }
    }
    actions.sort_by(|a, b| a.instance.cmp(&b.instance));
    Ok(actions)
}
