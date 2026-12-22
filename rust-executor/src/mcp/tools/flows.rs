//! Flow (state machine) tools
//!
//! Tools for managing flows — finite state machines that track expression state transitions.
//! `add_flow`, `get_flows`, `flow_proposal_accept`, `flow_proposal_reject` and
//! `flow_valid_outputs` call the RPC method that does their job through the handler map, so
//! its guard applies. `flow_state` and `flow_actions` have no RPC method: they read the
//! perspective through [`Ad4mMcpHandler::get_readable_perspective`].

use super::instances::pretty;
use super::{labelled, method_error, Ad4mMcpHandler};
use crate::agent::AgentContext;
use crate::api::ws_handler::WsRpcError;
use crate::perspectives::flow_context::{
    load_flow_instances, load_shacl_flows, FlowInstanceRecord,
};
use crate::perspectives::get_perspective;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::shacl_parser::{parse_flow_to_links, SHACLFlow};
use crate::perspectives::sparql_store::EvalStop;
use crate::types::{DecoratedLinkExpression, Link};
use ad4m_literal::Literal;
use rmcp::{handler::server::wrapper::Parameters, tool};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};

/// A failure worded `"{label} ({kind}): {message}"` when the executor refused a flow move
/// (409, `data.kind`), and `"{label}: {message}"` for any other failure.
fn refusal_labelled(label: &'static str) -> impl FnOnce(WsRpcError) -> String {
    move |e| {
        let kind = e
            .data
            .as_ref()
            .filter(|_| e.code == 409)
            .and_then(|data| data.get("kind"))
            .and_then(Value::as_str);
        match kind {
            Some(kind) => format!("{label} ({kind}): {}", e.message),
            None => labelled(label)(e),
        }
    }
}

// ============================================================================
// Parameter Types
// ============================================================================

/// Parameters for adding a flow definition
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct AddFlowParams {
    /// Perspective UUID
    pub perspective_id: String,
    /// Flow name
    pub flow_name: String,
    /// SHACL flow definition as JSON string
    pub shacl_json: String,
}

/// Parameters for listing flows
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct GetFlowsParams {
    /// Perspective UUID
    pub perspective_id: String,
}

/// Parameters for flow operations on an expression
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct FlowExprParams {
    /// Perspective UUID
    pub perspective_id: String,
    /// Flow name
    pub flow_name: String,
    /// Expression address
    pub expression_address: String,
}

/// Parameters for accepting or rejecting a FlowTransitionProposal
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct FlowProposalParams {
    /// Perspective UUID
    pub perspective_id: String,
    /// URI of the FlowTransitionProposal (e.g. "ad4m://flow/proposal/<id>")
    pub proposal_uri: String,
}

/// Parameters for listing a flow's valid outputs
#[derive(Debug, Serialize, Deserialize, JsonSchema)]
pub struct FlowValidOutputsParams {
    /// Perspective UUID
    pub perspective_id: String,
    /// Flow name or canonical flow URI
    pub flow_name: String,
    /// Optional terminal state filter — only outputs of runs that settled
    /// into this state
    pub state: Option<String>,
}

/// The links of the flow `flow_json` named `flow_name`, with the index links
/// `getFlow` and `sdnaFlows` read: `ad4m://self ad4m://has_flow <name>` and
/// `<name> ad4m://flow_uri <flow>`.
pub(crate) fn flow_registration_links(
    flow_json: &str,
    flow_name: &str,
) -> anyhow::Result<Vec<Link>> {
    let mut links = parse_flow_to_links(flow_json, flow_name)?;
    let flow_uri = links
        .first()
        .map(|link| link.source.clone())
        .ok_or_else(|| anyhow::anyhow!("flow '{flow_name}' gives no links"))?;
    let name = Literal::from_string(flow_name.to_string()).to_url()?;
    links.push(Link {
        source: "ad4m://self".to_string(),
        predicate: Some("ad4m://has_flow".to_string()),
        target: name.clone(),
    });
    links.push(Link {
        source: name,
        predicate: Some("ad4m://flow_uri".to_string()),
        target: flow_uri,
    });
    Ok(links)
}

// ============================================================================
// Tool Implementations
// ============================================================================

impl Ad4mMcpHandler {
    /// Add a flow (state machine definition) to a perspective
    #[tool(
        description = "Register a flow (finite state machine) in a perspective. Flows define states and transitions for expressions."
    )]
    pub async fn add_flow(&self, params: Parameters<AddFlowParams>) -> String {
        let p = &params.0;

        // The method's guard answers before the caller's own arguments are read: a
        // perspective the caller may not write is refused, not parsed against.
        if let Err(e) = self
            .admit_method(
                "perspective.addLinks",
                &json!({ "uuid": p.perspective_id, "links": [], "status": "shared" }),
            )
            .await
        {
            return method_error(e);
        }

        let links = match flow_registration_links(&p.shacl_json, &p.flow_name) {
            Ok(links) => links,
            Err(e) => return format!("Error adding flow: {e:#}"),
        };
        let params = json!({
            "uuid": p.perspective_id,
            "links": links,
            "status": "shared",
        });
        let added = self
            .call::<Value>(
                "perspective.addLinks",
                params,
                labelled("Error adding flow"),
            )
            .await;
        match added {
            Ok(_) => pretty(&json!({
                "success": true,
                "perspective_id": p.perspective_id,
                "flow_name": p.flow_name,
            })),
            Err(e) => e,
        }
    }

    /// List all flows defined in a perspective
    #[tool(description = "Get all flow (state machine) definitions registered in a perspective.")]
    pub async fn get_flows(&self, params: Parameters<GetFlowsParams>) -> String {
        let p = &params.0;

        let params = json!({
            "uuid": p.perspective_id,
            "source": "ad4m://self",
            "predicate": "ad4m://has_flow",
        });
        let links = self
            .call::<Vec<DecoratedLinkExpression>>(
                "perspective.queryLinks",
                params,
                labelled("Error querying flows"),
            )
            .await;
        match links {
            Ok(links) => {
                let flow_names: Vec<String> = links.into_iter().map(|l| l.data.target).collect();
                pretty(&json!({
                    "flows": flow_names,
                    "count": flow_names.len(),
                }))
            }
            Err(e) => e,
        }
    }

    /// Get the current state of an expression in a flow
    ///
    /// Reads the live `FlowInstance` row for the expression. The previous
    /// implementation walked `ad4m://stateCheck` raw links, but `stateCheck`
    /// was retired from `FlowState` when the model-level guard replaced it
    /// (design §4.1) — nothing emits that predicate any more, so this tool
    /// could only ever answer "not in any state" regardless of the actual
    /// flow state. The state is the calling agent's recorded derivation
    /// (`FlowReplicaState`, #1424), or a fresh fold where it has none.
    #[tool(
        description = "Get the current state of an expression within a flow (state machine). Returns the flow instance URI and its current state name."
    )]
    pub async fn flow_state(&self, params: Parameters<FlowExprParams>) -> String {
        let p = &params.0;

        let perspective = match self.get_readable_perspective(&p.perspective_id).await {
            Ok(perspective) => perspective,
            Err(e) => return e,
        };

        let (flow_uri, _) = match Self::resolve_flow(&perspective, &p.flow_name).await {
            Ok(resolved) => resolved,
            Err(e) => return format!("Error querying flow state: {:#}", e),
        };

        let context = match self.reading_agent().await {
            Ok(context) => context,
            Err(e) => return e,
        };
        match Self::flow_instance_for(&perspective, &context, &p.expression_address, &flow_uri)
            .await
        {
            Err(e) => format!("Error querying flow state: {:#}", e),
            Ok(None) => format!(
                "Expression {} is not in any state of flow {}",
                p.expression_address, p.flow_name
            ),
            Ok(Some(instance)) => serde_json::to_string_pretty(&json!({
                "expression": p.expression_address,
                "flow": flow_uri,
                "state": instance.current_state,
                "instance": instance.instance_uri,
                "started_at": instance.created_at,
            }))
            .unwrap_or_else(|e| format!("Error: {}", e)),
        }
    }

    /// Resolve a caller-supplied flow reference to the canonical flow URI.
    ///
    /// `FlowInstance.flowUri` and the `load_shacl_flows` catalogue are both
    /// keyed by `SHACLFlow::flow_uri()` (`{namespace}{name}Flow`), but the MCP
    /// parameter is historically called `flow_name` and agents pass the bare
    /// human-readable name. Accept either: exact URI hit first, then a name
    /// match against the catalogue. When neither matches (definition removed
    /// but instances remain) the reference is passed through unchanged so the
    /// caller still gets a "not in any state" answer instead of an error.
    ///
    /// A bare name matching *several* flows is rejected rather than resolved.
    /// The name isn't the identity precisely because social-DNA modules from
    /// different communities may share one (PR #929 R5) — picking a winner
    /// would read some other community's flow, and since the catalogue is a
    /// `HashMap` the winner wouldn't even be stable between calls. The error
    /// lists the candidates so the caller can retry with a canonical URI.
    async fn resolve_flow(
        perspective: &PerspectiveInstance,
        flow_ref: &str,
    ) -> anyhow::Result<(String, Option<SHACLFlow>)> {
        let mut flows = load_shacl_flows(&EvalStop::none(), perspective).await?;
        if let Some(flow) = flows.remove(flow_ref) {
            return Ok((flow_ref.to_string(), Some(flow)));
        }
        let mut by_name: Vec<String> = flows
            .iter()
            .filter(|(_, flow)| flow.name == flow_ref)
            .map(|(uri, _)| uri.clone())
            .collect();
        by_name.sort();
        match by_name.len() {
            0 => Ok((flow_ref.to_string(), None)),
            1 => {
                let uri = by_name.remove(0);
                let flow = flows.remove(&uri);
                Ok((uri, flow))
            }
            _ => Err(anyhow::anyhow!(
                "flow name `{flow_ref}` is ambiguous on this perspective — \
                 it matches {}. Pass one of those canonical URIs instead.",
                by_name.join(", ")
            )),
        }
    }

    /// The transitions an instance in `current_state` may actually take.
    ///
    /// Pure so the filtering contract — the thing the old implementation got
    /// wrong by returning every transition in the flow — is testable without
    /// a live perspective. Matches `reachable_next_states`' predicate
    /// (`from_state == current_state`, state *names*, not URIs); this one
    /// projects the transition rather than the target state because callers
    /// need the action name to invoke it.
    fn available_transitions(flow: &SHACLFlow, current_state: &str) -> Vec<serde_json::Value> {
        flow.transitions
            .iter()
            .filter(|t| t.from_state == current_state)
            .map(|t| {
                json!({
                    "action": t.action_name,
                    "from_state": t.from_state,
                    "to_state": t.to_state,
                })
            })
            .collect()
    }

    /// The agent a read tool answers for: the agent the caller's session acts
    /// as (the operator acts as the main agent).
    async fn reading_agent(&self) -> Result<AgentContext, String> {
        self.session()
            .await
            .map(|session| session.acts_as())
            .map_err(|e| json!({ "error": e }).to_string())
    }

    /// Find the live `FlowInstance` binding `expression` to `flow_uri`, if any.
    ///
    /// Shared by [`Self::flow_state`] and [`Self::flow_actions`] so both read
    /// state from exactly one place. Scoped to the single expression URI, so
    /// the loader pushes the filter down to `model_query` instead of sweeping
    /// every instance on the perspective (Model C scope discipline).
    ///
    /// **Cache-first**: when `context`'s agent has a recorded state for the
    /// instance (`FlowReplicaState`, #1424) it is returned directly — no fold,
    /// no flow catalogue load. The table is the executor's own, so no peer or
    /// co-owner can write it: it is exactly what this agent's pass last
    /// derived. Without one the full derive path runs, which is the only path
    /// on a never-derived instance.
    ///
    /// Freshness note: the sync-triggered pass (`trigger.rs`) re-derives on
    /// every incoming flow link, so residual staleness is bounded by the
    /// debounce window plus the role-change gap documented there.
    async fn flow_instance_for(
        perspective: &PerspectiveInstance,
        context: &AgentContext,
        expression: &str,
        flow_uri: &str,
    ) -> anyhow::Result<Option<FlowInstanceRecord>> {
        let instances = load_flow_instances(perspective, &[expression.to_string()]).await?;
        let Some(record) = instances
            .into_iter()
            .find(|record| record.flow_uri == flow_uri)
        else {
            return Ok(None);
        };
        let agent_did = crate::agent::did_for_context(context)?;
        if let Some(cached) =
            crate::perspectives::flow_instance::replica_state::FlowReplicaState::current_state(
                &perspective.uuid,
                &agent_did,
                &record.instance_uri,
            )?
        {
            return Ok(Some(FlowInstanceRecord {
                current_state: cached,
                ..record
            }));
        }
        let flows = load_shacl_flows(&EvalStop::none(), perspective).await?;
        let derived = crate::perspectives::flow_instance::derive_states(
            perspective,
            std::slice::from_ref(&record),
            &flows,
        )
        .await;
        Ok(Some(
            derived
                .into_iter()
                .next()
                .map(|df| df.record)
                .unwrap_or(record),
        ))
    }

    /// Get available actions for an expression in a flow
    ///
    /// "Available" means *leaving the state the expression is actually in*.
    /// The previous implementation queried `ad4m://flow_transition` links and
    /// returned every transition target in the flow, unfiltered — so the
    /// answer was identical for an instance in the first state and one in the
    /// last, and identical for an expression with no flow instance at all.
    /// It also read a predicate the SHACL flow serializer never emits
    /// (transitions hang off `ad4m://hasTransition` with `ad4m://fromState` /
    /// `ad4m://toState` children), so in practice the list was always empty.
    #[tool(
        description = "Get the available transition actions for an expression in its current flow state. Returns only transitions whose fromState matches the expression's current state."
    )]
    pub async fn flow_actions(&self, params: Parameters<FlowExprParams>) -> String {
        let p = &params.0;

        let perspective = match self.get_readable_perspective(&p.perspective_id).await {
            Ok(perspective) => perspective,
            Err(e) => return e,
        };

        // Same reference resolution as `flow_state`, and it hands back the
        // parsed definition, so the transition list costs no second read of
        // the flow catalogue.
        let (flow_uri, flow) = match Self::resolve_flow(&perspective, &p.flow_name).await {
            Ok(resolved) => resolved,
            Err(e) => return format!("Error querying flow actions: {:#}", e),
        };

        let context = match self.reading_agent().await {
            Ok(context) => context,
            Err(e) => return e,
        };
        let instance =
            match Self::flow_instance_for(&perspective, &context, &p.expression_address, &flow_uri)
                .await
            {
                Err(e) => return format!("Error querying flow actions: {:#}", e),
                Ok(None) => {
                    return format!(
                        "Expression {} is not in any state of flow {}",
                        p.expression_address, p.flow_name
                    )
                }
                Ok(Some(instance)) => instance,
            };

        // An instance can outlive its definition (flow removed from the
        // perspective's SDNA while instances remain). Report that as "no
        // actions from the current state" rather than an error — the same
        // silent-degradation policy the loaders use.
        let Some(flow) = flow else {
            return serde_json::to_string_pretty(&json!({
                "expression": p.expression_address,
                "flow": flow_uri,
                "current_state": instance.current_state,
                "available_actions": Vec::<serde_json::Value>::new(),
                "note": "flow definition not found on this perspective",
            }))
            .unwrap_or_else(|e| format!("Error: {}", e));
        };

        let actions = Self::available_transitions(&flow, &instance.current_state);

        serde_json::to_string_pretty(&json!({
            "expression": p.expression_address,
            "flow": flow_uri,
            "instance": instance.instance_uri,
            "current_state": instance.current_state,
            "available_actions": actions,
        }))
        .unwrap_or_else(|e| format!("Error: {}", e))
    }

    #[tool(
        description = "Accept a live FlowTransitionProposal on behalf of this agent: adds your DID to the proposal's acceptors (idempotent per DID) and immediately runs the flow consensus pass. When the flow's consensusRule threshold (a fixed `n` of distinct voters, or a `ratio` of the rule's role holders) is met, the transition fires and the fired outcomes are returned; otherwise 'fired' is empty and the proposal stays live for further acceptances. Errors on unknown proposal URIs, on proposals that are not engine-visible, on proposals that leave a state the flow is no longer standing in, and when the cited evidence does not recompute on this replica. A refusal reads 'Error accepting proposal (<kind>): <reason>', where <kind> is the refusal's kind, such as stale-proposal or not-engine-visible."
    )]
    pub async fn flow_proposal_accept(&self, params: Parameters<FlowProposalParams>) -> String {
        let p = &params.0;

        let params = json!({ "uuid": p.perspective_id, "proposalUri": p.proposal_uri });
        let fired = self
            .call::<Value>(
                "perspective.acceptFlowProposal",
                params,
                refusal_labelled("Error accepting proposal"),
            )
            .await;
        match fired {
            Ok(fired) => pretty(&json!({
                "success": true,
                "proposal_uri": p.proposal_uri,
                "fired": fired,
            })),
            Err(e) => e,
        }
    }

    #[tool(
        description = "Withdraw this agent's own contribution to a FlowTransitionProposal: retracts only the links this DID signed — your vote, or your whole proposal if you opened it — by writing one signed ad4m://retracted tombstone per link, which removes it on every replica. It never touches another agent's links, and it does not 'cancel' the proposal for anyone else. Because flow state is recomputed from the links present now, withdrawing a vote that had helped an edge settle moves the flow back to where it stood before that vote. Returns retracted_links: how many of your links were retracted — one for a withdrawn vote, more when you retract a proposal you opened. Errors on unknown proposal URIs and when this DID signed nothing on the proposal (kind not-your-proposal). A refusal reads 'Error rejecting proposal (<kind>): <reason>'."
    )]
    pub async fn flow_proposal_reject(&self, params: Parameters<FlowProposalParams>) -> String {
        let p = &params.0;

        let params = json!({ "uuid": p.perspective_id, "proposalUri": p.proposal_uri });
        let rejected = self
            .call::<Value>(
                "perspective.rejectFlowProposal",
                params,
                refusal_labelled("Error rejecting proposal"),
            )
            .await;
        match rejected {
            Ok(result) => pretty(&json!({
                "success": true,
                "proposal_uri": p.proposal_uri,
                "retracted_links": result["retractedLinks"],
            })),
            Err(e) => e,
        }
    }

    #[tool(
        description = "List the instances that are, as they stand, valid outputs of a flow: instances named by a cryptographically verified receipt of a completed run (optionally filtered to runs that settled into a given terminal state), whose live content still matches what the run's quorum committed to. A forged or unverifiable receipt contributes nothing; an instance edited since the run completed is not listed. The same predicate is available in instance queries as where: { producedByFlow: { flow, state? } }. Errors when the flow is not on the perspective — 'no such flow here' and 'no valid outputs' are different answers."
    )]
    pub async fn flow_valid_outputs(&self, params: Parameters<FlowValidOutputsParams>) -> String {
        let p = &params.0;

        // The method takes the canonical flow URI. Resolving the name reads the perspective,
        // so the method's guard runs first.
        let params =
            |flow: &str| json!({ "uuid": p.perspective_id, "flow": flow, "state": p.state });
        if let Err(e) = self
            .admit_method("perspective.flowValidOutputs", &params(&p.flow_name))
            .await
        {
            return method_error(e);
        }
        // Removed after the guard: missing, as the guard would answer.
        let Some(perspective) = get_perspective(&p.perspective_id) else {
            return method_error(WsRpcError::not_found(format!(
                "Perspective {} not found",
                p.perspective_id
            )));
        };
        let (flow_uri, _) = match Self::resolve_flow(&perspective, &p.flow_name).await {
            Ok(resolved) => resolved,
            Err(e) => return format!("Error listing valid outputs: {:#}", e),
        };

        let outputs = self
            .call::<Value>(
                "perspective.flowValidOutputs",
                params(&flow_uri),
                labelled("Error listing valid outputs"),
            )
            .await;
        match outputs {
            Ok(outputs) => pretty(&json!({
                "flow": flow_uri,
                "state": p.state,
                "valid_outputs": outputs,
            })),
            Err(e) => e,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_refusal_names_its_kind_and_a_failure_does_not() {
        let refused = WsRpcError {
            code: 409,
            message: "stale".into(),
            data: Some(json!({ "kind": "stale-proposal" })),
        };
        assert_eq!(
            refusal_labelled("Error accepting proposal")(refused),
            "Error accepting proposal (stale-proposal): stale"
        );
        let failed = WsRpcError::internal("store broke".to_string());
        assert_eq!(
            refusal_labelled("Error accepting proposal")(failed),
            "Error accepting proposal: store broke"
        );
    }

    use crate::perspectives::flow_classes::mint_flow_instance;
    use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
    use crate::types::LinkStatus;

    /// Two states, one transition — so "every transition in the flow"
    /// and "transitions leaving the current state" give different answers
    /// for at least one state. That difference is exactly what the old
    /// unfiltered implementation erased.
    fn delivery_flow_json() -> String {
        delivery_flow_json_in("delivery://")
    }

    /// Same flow shape under a caller-chosen namespace, so a test can seed
    /// two flows that share the name `Delivery` but not their identity.
    fn delivery_flow_json_in(namespace: &str) -> String {
        serde_json::json!({
            "name": "Delivery",
            "namespace": namespace,
            "start_action": [],
            "states": [
                { "name": "identified", "value": 0.0 },
                { "name": "scoped", "value": 0.5 },
            ],
            "transitions": [
                {
                    "action_name": "Scope",
                    "from_state": "identified",
                    "to_state": "scoped",
                    "actions": []
                }
            ],
            "inputTypes": ["ad4m://Task"],
            "outputTypes": [],
        })
        .to_string()
    }

    fn delivery_flow() -> SHACLFlow {
        serde_json::from_str(&delivery_flow_json()).expect("SHACLFlow deserializes from its JSON")
    }

    /// `add_flow` writes the flow's definition and the name index `getFlow`
    /// and `get_flows` read, and the flow then resolves by name.
    #[tokio::test(flavor = "multi_thread")]
    async fn add_flow_links_hold_the_definition_and_the_name_index() {
        let (mut perspective, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
        let links = flow_registration_links(&delivery_flow_json(), "Delivery").unwrap();
        let name = Literal::from_string("Delivery".into()).to_url().unwrap();
        let has = |source: &str, predicate: &str, target: &str| {
            links.iter().any(|l| {
                l.source == source
                    && l.predicate.as_deref() == Some(predicate)
                    && l.target == target
            })
        };
        assert!(has("ad4m://self", "ad4m://has_flow", &name));
        assert!(has(&name, "ad4m://flow_uri", "delivery://DeliveryFlow"));
        assert!(
            !links
                .iter()
                .any(|l| l.predicate.as_deref() == Some("ad4m://shape")),
            "a flow is not registered as a class"
        );

        perspective
            .add_links(links, LinkStatus::Shared, None, &ctx)
            .await
            .unwrap();
        let (uri, flow) = Ad4mMcpHandler::resolve_flow(&perspective, "Delivery")
            .await
            .unwrap();
        assert_eq!(uri, "delivery://DeliveryFlow");
        assert!(flow.is_some());
        assert!(flow_registration_links("{", "Delivery").is_err());
    }

    #[test]
    fn available_transitions_only_leave_the_current_state() {
        let flow = delivery_flow();

        let from_identified = Ad4mMcpHandler::available_transitions(&flow, "identified");
        assert_eq!(
            from_identified.len(),
            1,
            "identified has exactly one outgoing transition, got {from_identified:?}"
        );
        assert_eq!(from_identified[0]["action"], "Scope");
        assert_eq!(from_identified[0]["to_state"], "scoped");

        // The regression lock: `scoped` is terminal in this fixture, so an
        // instance sitting there has nothing available. The pre-fix code
        // returned the whole transition list here — identical output for
        // every state of every instance.
        assert!(
            Ad4mMcpHandler::available_transitions(&flow, "scoped").is_empty(),
            "terminal state must offer no actions"
        );
        assert!(
            Ad4mMcpHandler::available_transitions(&flow, "no-such-state").is_empty(),
            "unknown state must offer no actions"
        );
    }

    /// A bare name that two namespaces both claim must be rejected, not
    /// silently resolved to whichever one the catalogue's `HashMap` happens to
    /// yield first — reading a different community's flow is the failure the
    /// URI-keyed identity (PR #929 R5) exists to prevent.
    #[tokio::test(flavor = "multi_thread")]
    async fn ambiguous_bare_flow_name_is_rejected_with_its_candidates() {
        let (mut perspective, _shapes, ctx) = setup_perspective_no_llm(&[]).await;

        for namespace in ["delivery://", "othercommunity://"] {
            for link in parse_flow_to_links(&delivery_flow_json_in(namespace), "Delivery")
                .expect("parse_flow_to_links")
            {
                perspective
                    .add_link(link, LinkStatus::Local, None, &ctx)
                    .await
                    .expect("add_link(flow definition)");
            }
        }

        let err = Ad4mMcpHandler::resolve_flow(&perspective, "Delivery")
            .await
            .expect_err("two flows named Delivery ⇒ the bare name must not resolve");
        let msg = format!("{err:#}");
        assert!(
            msg.contains("delivery://DeliveryFlow")
                && msg.contains("othercommunity://DeliveryFlow"),
            "the error must name both candidates so the caller can retry with a URI, got: {msg}"
        );

        // Each canonical URI still resolves unambiguously.
        for uri in ["delivery://DeliveryFlow", "othercommunity://DeliveryFlow"] {
            let (resolved, flow) = Ad4mMcpHandler::resolve_flow(&perspective, uri)
                .await
                .unwrap_or_else(|e| panic!("resolve_flow({uri}) must succeed: {e:#}"));
            assert_eq!(resolved, uri);
            assert!(flow.is_some(), "{uri} must carry its parsed definition");
        }
    }

    #[tokio::test(flavor = "multi_thread")]
    async fn resolve_flow_and_instance_lookup_against_a_live_perspective() {
        let (mut perspective, _shapes, ctx) = setup_perspective_no_llm(&[]).await;

        for link in
            parse_flow_to_links(&delivery_flow_json(), "Delivery").expect("parse_flow_to_links")
        {
            perspective
                .add_link(link, LinkStatus::Local, None, &ctx)
                .await
                .expect("add_link(flow definition)");
        }

        let base_uri = "ad4m://task/onboarding";
        let inst_uri = mint_flow_instance(
            &mut perspective,
            "delivery://DeliveryFlow",
            base_uri,
            "identified",
            "mcp-inst-1",
            None,
            &ctx,
        )
        .await
        .expect("mint_flow_instance");

        // Bare name — what agents actually pass to `flow_name` — resolves to
        // the canonical URI the FlowInstance rows are keyed by.
        let (uri, flow) = Ad4mMcpHandler::resolve_flow(&perspective, "Delivery")
            .await
            .expect("resolve_flow(name)");
        assert_eq!(uri, "delivery://DeliveryFlow");
        assert!(
            flow.is_some(),
            "name lookup must carry the parsed definition"
        );

        // Canonical URI resolves to itself.
        let (uri, flow) = Ad4mMcpHandler::resolve_flow(&perspective, "delivery://DeliveryFlow")
            .await
            .expect("resolve_flow(uri)");
        assert_eq!(uri, "delivery://DeliveryFlow");
        assert!(flow.is_some());

        // Unknown reference passes through undecorated, so the callers can
        // answer "not in any state" instead of erroring.
        let (uri, flow) = Ad4mMcpHandler::resolve_flow(&perspective, "Nonexistent")
            .await
            .expect("resolve_flow(unknown)");
        assert_eq!(uri, "Nonexistent");
        assert!(flow.is_none());

        // Instance lookup is keyed on (expression, flow URI).
        let found = Ad4mMcpHandler::flow_instance_for(
            &perspective,
            &ctx,
            base_uri,
            "delivery://DeliveryFlow",
        )
        .await
        .expect("flow_instance_for");
        let found = found.expect("the minted instance must be found");
        assert_eq!(found.instance_uri, inst_uri);
        assert_eq!(found.current_state, "identified");
        assert_eq!(found.subject, base_uri);

        assert!(
            Ad4mMcpHandler::flow_instance_for(&perspective, &ctx, base_uri, "other://OtherFlow")
                .await
                .expect("flow_instance_for(other flow)")
                .is_none(),
            "an instance of a different flow must not match"
        );
        assert!(
            Ad4mMcpHandler::flow_instance_for(
                &perspective,
                &ctx,
                "ad4m://task/unrelated",
                "delivery://DeliveryFlow"
            )
            .await
            .expect("flow_instance_for(other subject)")
            .is_none(),
            "an unrelated expression must not match"
        );
    }

    /// `flow_instance_for` must return the recorded state without running
    /// the fold. Observable: record "scoped" with no proposals in the graph —
    /// the fold would return "identified" (genesis); only a cache-first path
    /// produces "scoped".
    #[tokio::test(flavor = "multi_thread")]
    async fn flow_instance_for_recorded_state_hit_skips_derive() {
        use crate::perspectives::flow_instance::replica_state::FlowReplicaState;

        let (mut perspective, _shapes, ctx) = setup_perspective_no_llm(&[]).await;

        for link in
            parse_flow_to_links(&delivery_flow_json(), "Delivery").expect("parse_flow_to_links")
        {
            perspective
                .add_link(link, LinkStatus::Local, None, &ctx)
                .await
                .expect("add_link(flow definition)");
        }

        let base_uri = "ad4m://task/cache-mcp-test";
        let inst_uri = mint_flow_instance(
            &mut perspective,
            "delivery://DeliveryFlow",
            base_uri,
            "identified",
            "cache-mcp-inst-1",
            None,
            &ctx,
        )
        .await
        .expect("mint_flow_instance");

        // The definition links queued a sweep that records the fold's
        // "identified"; let it finish so it cannot overwrite the record below.
        perspective.settle_flow_passes().await;

        // Record "scoped" WITHOUT any proposals.
        // Without cache-first, derive would return "identified" (no quorum).
        let did = crate::agent::did_for_context(&ctx).expect("did");
        FlowReplicaState::set_current_state(
            &perspective.uuid,
            &did,
            &inst_uri,
            "scoped",
            &perspective.is_teardown,
        )
        .expect("set_current_state");

        let record = Ad4mMcpHandler::flow_instance_for(
            &perspective,
            &ctx,
            base_uri,
            "delivery://DeliveryFlow",
        )
        .await
        .expect("flow_instance_for")
        .expect("instance must be found");
        assert_eq!(
            record.current_state, "scoped",
            "recorded 'scoped' must win over fold-derived 'identified' (no proposals in graph)"
        );
    }
}
