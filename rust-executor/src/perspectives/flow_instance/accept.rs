//! The member's vote: this replica co-signing someone's proposal.
//!
//! One rule shapes this file: **a replica may only ever refuse its own
//! action.** So this is where a proposal's evidence seal is re-checked —
//! before we sign, on our own graph — rather than at fire time on whichever
//! replica happened to run the sweep. If the cited content changed since the
//! mint, we decline to co-sign and write nothing; we never delete somebody
//! else's proposal because our copy of the graph is behind.
//!
//! The fold consequently re-runs no guards at all. Every atom it counts
//! carries a seal that each of its voters verified before signing, and
//! history is never re-checked against the live graph — otherwise editing a
//! task cited by a finished transition would unwind the flow that consumed
//! it.
//!
//! A proposal into a **terminal** state is checked for one more thing before
//! we sign: its outputs commitment (#1104). The proposer names the run's
//! outputs as `(class, id)` pairs and signs `outputs_hash` over their content
//! next to the seal. We load each named output through its class on our own
//! graph ([`load_outputs`]), refuse one that is not an instance of that
//! class, and recompute the hash over what we read
//! ([`check_outputs_commitment`]). An output edited since the proposal no
//! longer hashes the same, so we decline, exactly as for a stale seal. A
//! receipt for the run is later bound to that hash, so this is the check
//! that makes a receipt's outputs something the quorum agreed to.
//!
//! At `{n: 1}` the proposer's own mint is the only vote, and the seal was
//! computed by that replica at mint time. A dishonest solo proposer could
//! always have written real evidence and proposed honestly, so the rule
//! already grants them the move; the check that matters is the reviewer's,
//! and it is the one that runs here.

use super::atom::{
    check_outputs_commitment, signed_by, OutputRef, OutputsRefusal, TransitionAtom,
    ACCEPTED_BY_PREDICATE, FLOW_INSTANCE_PREDICATE,
};
use super::pass::{
    catch_up_before_own_vote, run_flow_consensus_pass, run_flow_pass_for_co_owners, FireOutcome,
};
use super::receipt::is_terminal_state;
use super::refusal::{FlowError, FlowRefusal};
use super::FlowInstance;
use crate::agent::AgentContext;
use crate::perspectives::flow_context::{
    load_all_flow_instances, load_shacl_flows, FlowInstanceRecord,
};
use crate::perspectives::flow_evaluator::{
    recompute_evidence_hash, run_query, EvidenceItem, RequiresQueryable,
};
use crate::perspectives::model_query::ModelQueryInput;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::sparql_store::EvalStop;
use crate::types::{DecoratedLinkExpression, Link, LinkQuery, LinkStatus};
use std::collections::HashMap;

/// Vote for a proposal as the acting DID, then sweep its instance.
///
/// Refuses — writing nothing — when the proposal is not an identity-checked
/// atom, when it leaves a state the flow is not standing in, when its
/// evidence seal does not recompute on this replica, or, into a terminal
/// state, when its outputs commitment fails [`check_outputs_commitment`]
/// (each failure names its own `OutputsRefusal`). Returns whatever
/// settled as a result, which may be nothing: a vote that does not yet reach
/// quorum is a landed vote, not a failure.
///
/// Holds the perspective's `flow_pass_lock` throughout, so no background
/// pass records this vote's settle before this call's own pass reports it.
pub async fn accept_flow_proposal(
    perspective: &mut PerspectiveInstance,
    proposal_uri: &str,
    context: &AgentContext,
) -> Result<Vec<FireOutcome>, FlowError> {
    let lock = perspective.flow_pass_lock.clone();
    let _passes = lock.lock().await;
    accept_flow_proposal_locked(perspective, proposal_uri, context).await
}

/// [`accept_flow_proposal`] for a caller that already holds `flow_pass_lock`.
pub(crate) async fn accept_flow_proposal_locked(
    perspective: &mut PerspectiveInstance,
    proposal_uri: &str,
    context: &AgentContext,
) -> Result<Vec<FireOutcome>, FlowError> {
    let links = proposal_links(perspective, proposal_uri).await?;
    let Some(instance_uri) = links.iter().find_map(|l| {
        (l.data.predicate.as_deref() == Some(FLOW_INSTANCE_PREDICATE))
            .then(|| l.data.target.clone())
    }) else {
        return Err(FlowRefusal::NotEngineVisible {
            proposal: proposal_uri.to_string(),
            reason: None,
        }
        .into());
    };
    // The visibility gate IS the atom check, so what a client may vote on and
    // what the fold may count are one rule. A proposal that fails it is left
    // in place: a mid-sync proposer link may still arrive and complete it.
    let atom =
        TransitionAtom::from_links(&instance_uri, proposal_uri, &links).map_err(|reason| {
            FlowRefusal::NotEngineVisible {
                proposal: proposal_uri.to_string(),
                reason: Some(reason.to_string()),
            }
        })?;

    let flows = load_shacl_flows(&EvalStop::none(), perspective).await?;
    let instances = load_all_flow_instances(perspective).await?;
    let record = instances
        .iter()
        .find(|r| r.instance_uri == instance_uri)
        .ok_or_else(|| FlowRefusal::NoInstance {
            instance: instance_uri.clone(),
        })?;
    let flow = flows
        .get(&record.flow_uri)
        .ok_or_else(|| anyhow::anyhow!("flow `{}` is not in the catalogue", record.flow_uri))?;
    let instance = FlowInstance::from_record(record, flow);

    let derived = instance.derive_state(perspective).await?;
    if atom.from_state != derived.state {
        return Err(FlowRefusal::StaleProposal {
            proposal: proposal_uri.to_string(),
            leaves: atom.from_state.clone(),
            instance: instance_uri.clone(),
            current: derived.state.clone(),
        }
        .into());
    }

    // The one guard re-run in this engine, and it gates only our own
    // signature. `recompute_evidence_hash` substitutes the PROPOSER's DID
    // because `$did`-templated guards resolved against them at mint time.
    let record_now = FlowInstanceRecord {
        current_state: derived.state.clone(),
        ..record.clone()
    };
    let recomputed = recompute_evidence_hash(
        perspective,
        flow,
        &record_now,
        &atom.to_state,
        &atom.proposer,
    )
    .await?;
    // EvidenceSeal::hash() returns None for Unmet (guard not satisfied / state
    // gone). Sealed(h) and NoGuard both produce a well-defined hash, so they
    // can be compared against the proposal's stored seal.
    if recomputed.hash().as_deref() != Some(atom.evidence_hash.as_str()) {
        return Err(FlowRefusal::EvidenceUnreproducible {
            proposal: proposal_uri.to_string(),
        }
        .into());
    }

    // Into a terminal state the vote also agrees to the run's outputs.
    let terminal = is_terminal_state(flow, &atom.to_state);
    let loaded = if terminal {
        load_outputs(&*perspective, &atom.outputs).await?
    } else {
        HashMap::new()
    };
    check_outputs_commitment(&atom, terminal, |r| loaded.get(r).cloned()).map_err(|refusal| {
        let proposal = proposal_uri.to_string();
        match refusal {
            OutputsRefusal::Uncommitted => FlowRefusal::OutputsUncommitted { proposal },
            OutputsRefusal::OutputNotInstance { output } => FlowRefusal::OutputNotInstance {
                output,
                proposal: Some(proposal),
            },
            OutputsRefusal::HashMismatch {
                committed,
                recomputed,
            } => FlowRefusal::OutputsMismatch {
                proposal,
                committed,
                recomputed,
            },
        }
    })?;

    let did = crate::agent::did_for_context(context)
        .map_err(|e| anyhow::anyhow!("accept_flow_proposal: no acting DID: {e:#}"))?;
    // Authorship-bound through `signed_by`, exactly as the fold counts votes:
    // a link that merely CLAIMS this DID as its author counts for nothing
    // there, so it must not suppress the genuine vote here either. Comparing
    // `l.author` alone would let a peer publish an unverifiable `acceptedBy`
    // in our name and lock us out of every `{n: 2}` edge.
    let already = links.iter().any(|l| {
        l.data.predicate.as_deref() == Some(ACCEPTED_BY_PREDICATE)
            && l.data.target == did
            && signed_by(l, &did)
    });
    if already {
        log::debug!("accept_flow_proposal: {proposal_uri} already accepted by {did}");
    } else {
        // So the pass below reports what this vote settles, even when it is
        // this agent's first contact with the instance.
        catch_up_before_own_vote(perspective, context, &instance_uri).await;
        perspective
            .add_link(
                Link {
                    source: proposal_uri.to_string(),
                    predicate: Some(ACCEPTED_BY_PREDICATE.to_string()),
                    target: did.clone(),
                },
                LinkStatus::Shared,
                None,
                context,
            )
            .await
            .map_err(|e| anyhow::anyhow!("accept_flow_proposal: add_link failed: {e:#}"))?;
    }
    let only = std::slice::from_ref(&instance_uri);
    let outcomes = run_flow_consensus_pass(perspective, None, context, None, Some(only)).await;
    run_flow_pass_for_co_owners(perspective, context, None, Some(only)).await;
    Ok(outcomes)
}

/// Reject a proposal: retract the links on it that this replica signed.
///
/// Invariant: a replica only ever refuses its own action. So we retract only
/// the links this DID actually signed — another agent's links are theirs to
/// retract, and a link that merely *claims* our authorship without a valid
/// signature is not our action either, so it is left alone.
///
/// A proposal's links are monotonic (#1176): each one ends by a signed
/// `ad4m://retracted` tombstone naming its signature
/// ([`crate::perspectives::monotonic`]), never by a removal. The tombstones
/// take the links out of this store at once and out of every peer's when
/// they sync; readers see the links gone, as after a removal. Our earlier
/// tombstones on the proposal are not counted again.
///
/// There is deliberately no "already fired, refuse" guard. A fired mark is
/// this replica's own index (`replica_state`), not authority, and this engine
/// reads no mark to decide anything. Retracting a vote that helped
/// settle an edge therefore does move the flow back — that is the semantics
/// stated in this module's parent doc, not a hole in this function: state is
/// a function of the links present now.
pub async fn reject_flow_proposal(
    perspective: &mut PerspectiveInstance,
    proposal_uri: &str,
    context: &AgentContext,
) -> Result<usize, FlowError> {
    use crate::perspectives::monotonic::{is_retractable, retraction_for};
    use crate::types::LinkExpression;

    let links = proposal_links(perspective, proposal_uri).await?;

    let did = crate::agent::did_for_context(context)
        .map_err(|e| anyhow::anyhow!("reject_flow_proposal: no acting DID: {e:#}"))?;

    // Shared links end by tombstone; our Local ones (a `resolved_as` mark
    // written before the marks moved to `replica_state`) are this replica's
    // own and are removed as before.
    let (shared, local): (Vec<_>, Vec<_>) = links
        .into_iter()
        .filter(|l| signed_by(l, &did))
        .partition(|l| l.status != Some(LinkStatus::Local));
    let tombstones = shared
        .into_iter()
        .filter(|l| is_retractable(l.data.predicate.as_deref()))
        .map(|l| retraction_for(&LinkExpression::from(l)))
        .collect::<Result<Vec<_>, _>>()
        .map_err(|e| anyhow::anyhow!("reject_flow_proposal: {e:#}"))?;
    let local: Vec<LinkExpression> = local.into_iter().map(LinkExpression::from).collect();

    if tombstones.is_empty() && local.is_empty() {
        return Err(FlowRefusal::NotYourProposal {
            proposal: proposal_uri.to_string(),
            agent: did,
        }
        .into());
    }

    // Callers report this rather than a bare "deleted": retracting one vote
    // and retracting a whole proposal are different events, and the count is
    // the only thing that distinguishes them at the wire.
    let retracted = tombstones.len() + local.len();
    if !tombstones.is_empty() {
        perspective
            .add_links(tombstones, LinkStatus::Shared, None, context)
            .await
            .map_err(|e| {
                anyhow::anyhow!("reject_flow_proposal: writing retractions failed: {e:#}")
            })?;
    }
    perspective
        .remove_links(local, None)
        .await
        .map_err(|e| anyhow::anyhow!("reject_flow_proposal: remove_links failed: {e:#}"))?;
    Ok(retracted)
}

/// What this replica's `model_query` returns for each named output, keyed by
/// ref. A ref that is not an instance of its class is absent. The content half
/// of [`check_outputs_commitment`], shared by the co-sign here and the
/// proposer's own vote in [`super::propose`].
///
/// Each output is read with `where: { id }` through its class and no other
/// options, the same hydration a `requires` guard reads evidence with
/// (`flow_evaluator::run_query`), so an output the engine names out of a
/// guard hashes the same here as it did there. A class this replica has no
/// shape for is a query error, not an absence: the caller refuses either
/// way, and the error says why.
pub(crate) async fn load_outputs<Q: RequiresQueryable + ?Sized>(
    perspective: &Q,
    refs: &[OutputRef],
) -> anyhow::Result<HashMap<OutputRef, EvidenceItem>> {
    let mut loaded = HashMap::new();
    for output in refs {
        let query = ModelQueryInput::having("id", &output.id);
        let matched = run_query(perspective, &output.class_name, &query)
            .await
            .map_err(|e| {
                anyhow::anyhow!(
                    "loading output {} as `{}` failed: {e:#}",
                    output.id,
                    output.class_name
                )
            })?;
        if let Some(item) = matched.into_iter().find(|i| i.id == output.id) {
            loaded.insert(output.clone(), item);
        }
    }
    Ok(loaded)
}

/// Every source-link of a proposal. `Err` when the URI carries none —
/// a typo'd or already-deleted URI must not succeed silently.
async fn proposal_links(
    perspective: &PerspectiveInstance,
    proposal_uri: &str,
) -> Result<Vec<DecoratedLinkExpression>, FlowError> {
    let links = perspective
        .get_links(&LinkQuery {
            source: Some(proposal_uri.to_string()),
            ..Default::default()
        })
        .await
        .map_err(|e| anyhow::anyhow!("proposal lookup on {proposal_uri} failed: {e:#}"))?;
    if links.is_empty() {
        return Err(FlowRefusal::NoProposal {
            proposal: proposal_uri.to_string(),
        }
        .into());
    }
    Ok(links)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Mutex;

    /// A store that answers every `model_query` with the same instances,
    /// whatever the query says, and records what it was asked.
    struct Answers {
        instances: serde_json::Value,
        asked: Mutex<Vec<(String, serde_json::Value)>>,
    }

    #[async_trait::async_trait]
    impl RequiresQueryable for Answers {
        async fn model_query(
            &self,
            class_name: &str,
            query: &ModelQueryInput,
        ) -> anyhow::Result<String> {
            self.asked.lock().unwrap().push((
                class_name.to_string(),
                serde_json::to_value(query).expect("query serializes"),
            ));
            Ok(serde_json::json!({ "instances": self.instances, "totalCount": 1 }).to_string())
        }
    }

    /// `load_outputs` asks for each output by id, through its class, and
    /// keeps only an instance whose id is the one named. A store that
    /// answers with some other instance (a `where` it did not apply, a
    /// shape that cannot express the filter) must not make that instance's
    /// content count as the named output's.
    ///
    /// Red if `load_outputs` keeps the first instance returned instead of
    /// the one with the named id, or asks anything but `where: { id }`
    /// through the output's class.
    #[tokio::test]
    async fn load_outputs_keeps_only_the_named_instance() {
        let named = OutputRef {
            class_name: "ns://Task".to_string(),
            id: "ad4m://task/1".to_string(),
        };
        let other = Answers {
            instances: serde_json::json!([{ "id": "ad4m://task/other", "title": "not it" }]),
            asked: Mutex::new(Vec::new()),
        };
        let loaded = load_outputs(&other, std::slice::from_ref(&named))
            .await
            .expect("load");
        assert!(
            loaded.is_empty(),
            "another instance's content is not the named output's: {loaded:?}"
        );
        assert_eq!(
            other.asked.lock().unwrap().as_slice(),
            &[(
                "ns://Task".to_string(),
                serde_json::json!({ "where": { "id": "ad4m://task/1" } })
            )]
        );

        let itself = Answers {
            instances: serde_json::json!([{ "id": "ad4m://task/1", "title": "it" }]),
            asked: Mutex::new(Vec::new()),
        };
        let loaded = load_outputs(&itself, std::slice::from_ref(&named))
            .await
            .expect("load");
        assert_eq!(
            loaded.get(&named).map(|i| i.content.as_str()),
            Some(r#"{"id":"ad4m://task/1","title":"it"}"#),
            "control: the named instance is loaded with its content"
        );
    }
}
