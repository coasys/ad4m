//! Perspective-side reading for the Model C flow-aware extraction path.
//!
//! Two independent I/O layers plus a composer:
//! - [`load_flow_instances`] — hydrated [`FlowInstanceRecord`] rows via
//!   [`PerspectiveInstance::model_query`].
//! - [`load_shacl_flows`] — parsed [`SHACLFlow`] catalogue keyed by
//!   name via targeted `get_links` queries.
//! - [`gather_active_flow_contexts`] — composes the two + hands to
//!   [`build_flow_contexts`], the entry point the extraction pass calls
//!   after `apply_with_overlay`.
//!
//! Silent-fallback discipline: any I/O failure inside
//! [`gather_active_flow_contexts`] downgrades to an empty result with a
//! warning log — extraction MUST NOT break because one perspective
//! couldn't enumerate flows.

use super::render::summarize_flow_instance;
use super::types::{ContentionStatus, FlowContext, FlowInstanceRecord, ResolvedFlow};
use crate::agent::AgentContext;
use crate::perspectives::flow_classes::FLOW_INSTANCE_CLASS;
use crate::perspectives::flow_instance::replica_state::FlowReplicaState;
use crate::perspectives::model_query::types::Scope;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::shacl_parser::{parse_flow_from_links, SHACLFlow};
use crate::perspectives::sparql_store::EvalStop;
use crate::types::{Link, LinkQuery};
use std::collections::{HashMap, HashSet};

/// Parse one hydrated `FlowInstance` JSON object (as returned by
/// [`PerspectiveInstance::model_query`]) into a [`FlowInstanceRecord`].
///
/// Returns `None` when any of `id` / `flow` / `subject` is missing — an
/// untyped or half-written FlowInstance is silently skipped rather than
/// failing the whole extraction pass. The typical cause is a mid-mint
/// crash between constructor and setter writes; the half-record shows up
/// in the next model_query result and we don't want that to poison every
/// future extraction until it's hand-cleaned.
///
/// The row carries no state: the state is derived, and what this replica
/// last derived lives outside the graph (#1424, `FlowReplicaState`). So the
/// record comes back with an empty `current_state` — "not read yet" — and a
/// caller that needs the state derives it or reads the table. A
/// `currentState` key on the hydrated row is ignored: it can only come from
/// a shape registered before #1424, hydrating a dead `Local` link.
pub fn parse_flow_instance_from_hydrated(v: &serde_json::Value) -> Option<FlowInstanceRecord> {
    let instance_uri = v.get("id").and_then(|x| x.as_str())?.to_string();
    // Property key `flowUri` on the TS @Model (SHACL predicate
    // `ad4m://flow/flow_uri`) — the value is the flow's canonical URI,
    // not the bare name (James PR #929 R5).
    let flow_uri = v.get("flowUri").and_then(|x| x.as_str())?.to_string();
    let subject = v.get("subject").and_then(|x| x.as_str())?.to_string();
    let current_state = String::new();
    // Ad4mModel synthesises `createdAt` from the earliest link timestamp
    // on hydration (`rust-executor/src/perspectives/model_query/hydration.rs`).
    // When present it's an RFC3339 string; we keep it opaque here.
    let created_at = v
        .get("createdAt")
        .and_then(|x| x.as_str())
        .map(str::to_string);
    Some(FlowInstanceRecord {
        flow_uri,
        instance_uri,
        subject,
        current_state,
        created_at,
    })
}

/// Load live `FlowInstance`s on the perspective whose `subject`
/// matches any URI in `subjects`. Empty `subjects` returns `Ok(vec![])`
/// without touching the store — the extraction pass has no batch bases
/// to scope against, so surfacing every FlowInstance would be
/// unbounded and violate Model C scope discipline (James PR #929 J#1).
///
/// The filter is pushed down to `model_query`: one URI as
/// `where.subject == uri`, several as an array `where.subject`, which
/// `model_query` reads as "any of" (#1257). The result is still checked
/// against `subjects` here.
///
/// Silently returns `Ok(vec![])` when the `FlowInstance` class hasn't
/// been registered yet on this perspective — a freshly-created
/// perspective simply has no live flows, and treating that as a
/// perspective-wide error would poison the extraction pass on every
/// call before the first flow is ever spawned.
pub async fn load_flow_instances(
    perspective: &PerspectiveInstance,
    subjects: &[String],
) -> anyhow::Result<Vec<FlowInstanceRecord>> {
    if subjects.is_empty() {
        return Ok(vec![]);
    }
    // An array `where` value is "any of" in `model_query`.
    let query = if subjects.len() == 1 {
        serde_json::json!({ "where": { "subject": subjects[0].clone() } })
    } else {
        serde_json::json!({ "where": { "subject": subjects } })
    };
    let records = query_flow_instances(perspective, &query).await?;
    Ok(records
        .into_iter()
        .filter(|r| subjects.contains(&r.subject))
        .collect())
}

/// Load every live `FlowInstance` on the perspective, unfiltered. Used by
/// component tests that need all instances without a subject filter.
#[allow(dead_code)]
pub async fn load_all_flow_instances(
    perspective: &PerspectiveInstance,
) -> anyhow::Result<Vec<FlowInstanceRecord>> {
    query_flow_instances(perspective, &serde_json::json!({})).await
}

/// Returns `Ok(vec![])` when the `FlowInstance` class is not registered
/// yet: a perspective on which no flow has ever been spawned has no live
/// flows, and that must not fail the extraction pass.
async fn query_flow_instances(
    perspective: &PerspectiveInstance,
    query: &serde_json::Value,
) -> anyhow::Result<Vec<FlowInstanceRecord>> {
    let json = match perspective
        .model_query(FLOW_INSTANCE_CLASS, &query.to_string())
        .await
    {
        Ok(j) => j,
        Err(e) => {
            // Absent-class case: no FlowInstances have ever been minted
            // on this perspective, so the SHACL shape isn't registered
            // yet. That's a valid steady state — return empty rather
            // than failing the extraction pass. Matches both the
            // model_query/shape.rs message ("No SHACL shape stored for
            // class 'FlowInstance'…") and legacy "shape not found"
            // variants.
            let msg = format!("{e:#}");
            let lower = msg.to_lowercase();
            if lower.contains("no shacl shape stored") || lower.contains("shape not found") {
                return Ok(vec![]);
            }
            return Err(anyhow::anyhow!(
                "load_flow_instances: model_query failed: {msg}"
            ));
        }
    };
    let parsed: serde_json::Value = serde_json::from_str(&json)
        .map_err(|e| anyhow::anyhow!("load_flow_instances: response not JSON: {e:#}"))?;
    Ok(parsed
        .get("instances")
        .and_then(|v| v.as_array())
        .into_iter()
        .flatten()
        .filter_map(parse_flow_instance_from_hydrated)
        .collect())
}

/// Pair each active [`FlowInstanceRecord`] with its parsed
/// [`SHACLFlow`] definition and produce [`FlowContext`]s for prompt
/// insertion.
///
/// URI-keyed join (James PR #929 R5). Records whose `flow_uri` is absent
/// from `flows_by_uri` are silently skipped — a stale FlowInstance
/// (its flow was unregistered, or the local perspective doesn't yet
/// have the flow's shape imported from the neighbourhood) shouldn't
/// fail the whole extraction pass. Order is preserved from `records`.
pub fn build_flow_contexts(
    records: &[ResolvedFlow],
    flows_by_uri: &HashMap<String, SHACLFlow>,
) -> Vec<FlowContext> {
    records
        .iter()
        .filter_map(|rf| {
            let flow = flows_by_uri.get(&rf.record.flow_uri)?;
            Some(summarize_flow_instance(
                flow,
                rf.record.instance_uri.clone(),
                rf.record.subject.clone(),
                rf.record.current_state.clone(),
                rf.contention.clone(),
            ))
        })
        .collect()
}

/// Drop every flow not named by the selection. `None` = no filtering
/// (direct interpretation runs default to all flows); `Some(uris)` keeps
/// only the listed canonical flow URIs — the per-processor targeting Nico
/// specified 2026-09-04: flow features run only on flows the operator
/// selected, exactly like the interpretation-class selection.
pub fn retain_selected_flows(
    flows_by_uri: &mut HashMap<String, SHACLFlow>,
    flow_filter: Option<&[String]>,
) {
    if let Some(selected) = flow_filter {
        // A selection entry matching nothing in the catalogue is otherwise a
        // silent no-op, and the canonical form (`{namespace}{name}Flow`)
        // makes near-misses cheap (`DeliveryFlow` vs `delivery://DeliveryFlow`).
        // One warn per pass listing all unmatched entries — not one per
        // entry — so a misconfigured processor is distinguishable from a
        // correctly configured one without flooding the log every tick.
        let unmatched: Vec<&String> = selected
            .iter()
            .filter(|entry| !flows_by_uri.contains_key(*entry))
            .collect();
        if !unmatched.is_empty() {
            log::warn!(
                "retain_selected_flows: selection entries {unmatched:?} match no flow in the \
                 catalogue — check the canonical form `{{namespace}}{{name}}Flow`"
            );
        }
        flows_by_uri.retain(|uri, _| selected.iter().any(|s| s == uri));
    }
}

/// Compose the two loaders + [`build_flow_contexts`] into one call that
/// the extraction pass (`run.rs`) can use directly.
///
/// Returns the (possibly empty) list of [`FlowContext`]s. Any I/O
/// failure is logged and downgraded to an empty result — the extraction
/// pass MUST NOT break because one perspective couldn't enumerate flows;
/// the fallback is "extract without flow-aware prompting", which is
/// exactly the pre-slice-10.2 behaviour.
///
/// `subjects` is the set of record URIs the extraction pass may touch:
/// the records its prompt shows as `existing` plus the dedup scope's
/// anchor (`interpretation::run::flow_subjects_for_pass`, #1257). A
/// FlowInstance whose `subject` matches one of these governs a record
/// the model might update and is included in the prompt.
///
/// Empty `subjects` returns an empty result rather than the whole
/// perspective's FlowInstance set — the pre-fix behaviour (loading
/// every FlowInstance on the perspective when scope was `None`) was
/// unbounded and violated Model C prompt discipline (James PR #929 J#1).
/// Callers that legitimately want every active flow (e.g. component
/// tests) can query [`load_flow_instances`] directly with the full
/// subject set.
///
/// `context` is the agent the pass runs as: the cache-first read below is of
/// *that agent's* recorded state.
pub async fn gather_active_flow_contexts(
    perspective: &PerspectiveInstance,
    context: &AgentContext,
    subjects: &[String],
    flow_filter: Option<&[String]>,
) -> Vec<FlowContext> {
    let mut flows_by_uri = match load_shacl_flows(&EvalStop::none(), perspective).await {
        Ok(m) => m,
        Err(e) => {
            log::warn!("gather_active_flow_contexts: load_shacl_flows failed, using empty: {e:#}");
            return Vec::new();
        }
    };
    retain_selected_flows(&mut flows_by_uri, flow_filter);
    if flows_by_uri.is_empty() {
        log::debug!(
            "🧠 flow context: no flow selected, 0 active flow(s) for {} subject(s)",
            subjects.len()
        );
        return Vec::new();
    }
    let records = match load_flow_instances(perspective, subjects).await {
        Ok(r) => r,
        Err(e) => {
            log::warn!(
                "gather_active_flow_contexts: load_flow_instances failed, using empty: {e:#}"
            );
            return Vec::new();
        }
    };
    // Cache-first: trust this agent's recorded state when present — it lives
    // in the executor's own table (#1424), so no peer or co-owner can write
    // it, and it is exactly what this agent's pass last derived. Instances
    // with no recorded state (never derived here) fall through to
    // `derive_states`.
    //
    // The cache stores only the state name — the fold's contention verdict
    // was NOT computed on this path, so cache-sourced flows carry
    // `ContentionStatus::Unknown`, never `NotContested`: "not computed" and
    // "verified clean" must stay distinguishable at the consumer (the
    // permissive conflation was the #998-review finding). Staleness of the
    // *state* is bounded by the sync-triggered re-derive (`trigger.rs`, every
    // incoming flow link), but contention does not expire on its own — a
    // cached flow keeps `Unknown` until something re-folds it.
    let instances: Vec<String> = records.iter().map(|r| r.instance_uri.clone()).collect();
    let mut cached = crate::agent::did_for_context(context)
        .and_then(|did| FlowReplicaState::states(&perspective.uuid, &did, Some(&instances)))
        .unwrap_or_else(|e| {
            log::warn!(
                "gather_active_flow_contexts: reading recorded states failed, deriving every instance: {e:#}"
            );
            HashMap::new()
        });
    let mut resolved: Vec<ResolvedFlow> = Vec::with_capacity(records.len());
    let mut uncached: Vec<FlowInstanceRecord> = Vec::new();
    for record in records {
        match cached.remove(&record.instance_uri) {
            Some(state) => resolved.push(ResolvedFlow {
                record: FlowInstanceRecord {
                    current_state: state,
                    ..record
                },
                contention: ContentionStatus::Unknown,
            }),
            None => uncached.push(record),
        }
    }
    if !uncached.is_empty() {
        let derived = crate::perspectives::flow_instance::derive_states(
            perspective,
            &uncached,
            &flows_by_uri,
        )
        .await;
        resolved.extend(derived.into_iter().map(|df| ResolvedFlow {
            record: df.record,
            contention: ContentionStatus::from_fresh_derivation(df.contested),
        }));
    }
    let contexts = build_flow_contexts(&resolved, &flows_by_uri);
    log::debug!(
        "🧠 flow context: {} active flow(s) for {} subject(s)",
        contexts.len(),
        subjects.len()
    );
    contexts
}

/// Derive the flow-filter subject key from an extraction pass `Scope`:
/// the dedup scope's anchor URI, one of the subjects
/// `interpretation::run::flow_subjects_for_pass` loads flows for.
pub fn scope_subject(scope: &Scope) -> &str {
    match scope {
        Scope::Model { id, .. } => id.as_str(),
        Scope::Raw { id, .. } => id.as_str(),
        // A traversal can name several anchors where this wants one subject.
        // The first is the useful answer for the single-anchor spelling, which
        // is what any caller reaching here would have written; a traversal with
        // no anchors has no subject at all.
        Scope::Traverse { ids, .. } => ids.first().map(|id| id.as_str()).unwrap_or(""),
        Scope::Contained(c) => c.id.as_str(),
    }
}

/// Discover every `SHACLFlow` definition present in a flat bag of links
/// and return them keyed by [`SHACLFlow::name`].
///
/// Flow discovery is anchored on `?flow_uri http://www.w3.org/1999/02/22-rdf-syntax-ns#type ad4m://Flow`. For
/// each such source, the loader gathers:
///
/// - all links whose `source == flow_uri` (the flow-level metadata), and
/// - all links whose `source` matches a `hasState` or `hasTransition`
///   child target of that flow (the per-state / per-transition rows).
///
/// The gathered slice is then handed to
/// [`parse_flow_from_links`]. Flows whose parse fails are skipped with a
/// warning rather than failing the whole load — a single malformed flow
/// definition on the perspective shouldn't blind the extraction pass to
/// every other flow.
///
/// This is the pure, in-memory half; [`load_shacl_flows`] is the
/// [`PerspectiveInstance`] wrapper that fetches the link set with
/// targeted queries and delegates here.
pub fn parse_flows_from_bag(links: &[Link]) -> HashMap<String, SHACLFlow> {
    let mut flows = HashMap::new();

    let flow_uris: Vec<String> = links
        .iter()
        .filter(|l| {
            l.predicate.as_deref() == Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type")
                && l.target == "ad4m://Flow"
        })
        .map(|l| l.source.clone())
        .filter(|s| !s.is_empty())
        .collect();

    for flow_uri in flow_uris {
        let child_uris: HashSet<String> = links
            .iter()
            .filter(|l| {
                l.source == flow_uri
                    && matches!(
                        l.predicate.as_deref(),
                        Some("ad4m://hasState") | Some("ad4m://hasTransition")
                    )
            })
            .map(|l| l.target.clone())
            .collect();

        let related: Vec<Link> = links
            .iter()
            .filter(|l| l.source == flow_uri || child_uris.contains(&l.source))
            .cloned()
            .collect();

        match parse_flow_from_links(&related, &flow_uri) {
            Ok(flow) => {
                // URI-keyed (James PR #929 R5) — matches the join key on
                // `build_flow_contexts` which reads `FlowInstanceRecord.flow_uri`.
                flows.insert(flow.flow_uri(), flow);
            }
            Err(e) => {
                log::warn!("parse_flows_from_bag: skipping flow {flow_uri} (parse failed): {e:#}");
            }
        }
    }

    flows
}

/// Load every `SHACLFlow` definition off a live perspective and return
/// them keyed by name — the flow-side companion to
/// [`load_flow_instances`].
///
/// Uses targeted [`PerspectiveInstance::get_links`] calls (rather than a
/// full-perspective scan) to keep the hot-path cost proportional to
/// `F * (S+T)`, where `F` is the flow count and `S+T` is the average
/// state + transition count per flow. On a perspective with millions of
/// links this is what keeps the auto-processor's per-batch flow load
/// bounded.
///
/// Query plan:
///
/// 1. `(predicate = http://www.w3.org/1999/02/22-rdf-syntax-ns#type, target = ad4m://Flow)` — enumerate every
///    live `flow_uri` on the perspective.
/// 2. Per `flow_uri`: `(source = flow_uri)` — pull the flow-level
///    metadata + `hasState`/`hasTransition` edges.
/// 3. Per state/transition child URI: `(source = child_uri)` — pull the
///    per-state / per-transition rows.
///
/// Then delegates to [`parse_flows_from_bag`] for the actual
/// [`SHACLFlow`] reconstruction, so the parse-side behaviour is
/// exercised by the module's fixture-driven tests without needing a
/// live perspective.
///
/// Errors from the outer type-index query propagate; per-flow child
/// query failures are logged and skipped so one broken flow can't blind
/// the extraction pass to every other flow on the perspective.
///
/// The reads run under `stop` (`get_links_stopped`): a caller whose eval
/// is already over — a cancelled or timed-out model query reading through
/// `flow_valid_outputs_reading` — ends here with the stop's error instead
/// of a partial catalogue built from failed reads. Callers with no eval
/// bound pass [`EvalStop::none`].
pub async fn load_shacl_flows(
    stop: &EvalStop,
    perspective: &PerspectiveInstance,
) -> anyhow::Result<HashMap<String, SHACLFlow>> {
    let type_query = LinkQuery {
        source: None,
        predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string()),
        target: Some("ad4m://Flow".to_string()),
        from_date: None,
        until_date: None,
        limit: None,
        include_unverified: None,
    };
    let mut type_links = perspective
        .get_links_stopped(stop, &type_query)
        .await
        .map_err(|e| anyhow::anyhow!("load_shacl_flows: get_links(type) failed: {e:#}"))?;
    // Only a link that counts defines a flow — the same `proof.valid` cut
    // model queries make. A `cantCheck`, `flagged` or `invalid` link must
    // not enumerate a flow, name its children, or enter the bag.
    type_links.retain(|link| link.proof.valid == Some(true));

    let mut bag: Vec<Link> = Vec::with_capacity(type_links.len());
    for tl in &type_links {
        bag.push(tl.data.clone());
    }

    for tl in type_links {
        // A fired stop makes every remaining read fail fast anyway; end
        // with the stop's error rather than skipping to a partial
        // catalogue one warn at a time.
        if let Some(err) = stop.stopped_err("flow catalogue scan") {
            return Err(err);
        }
        let flow_uri = tl.data.source;
        if flow_uri.is_empty() {
            continue;
        }
        let flow_query = LinkQuery {
            source: Some(flow_uri.clone()),
            predicate: None,
            target: None,
            from_date: None,
            until_date: None,
            limit: None,
            include_unverified: None,
        };
        let mut flow_links = match perspective.get_links_stopped(stop, &flow_query).await {
            Ok(l) => l,
            Err(e) => {
                log::warn!(
                    "load_shacl_flows: get_links(source={flow_uri}) failed, skipping: {e:#}"
                );
                continue;
            }
        };
        flow_links.retain(|link| link.proof.valid == Some(true));
        let child_uris: Vec<String> = flow_links
            .iter()
            .filter(|d| {
                matches!(
                    d.data.predicate.as_deref(),
                    Some("ad4m://hasState") | Some("ad4m://hasTransition")
                )
            })
            .map(|d| d.data.target.clone())
            .collect();
        bag.extend(flow_links.into_iter().map(|d| d.data));

        for child in child_uris {
            let child_query = LinkQuery {
                source: Some(child),
                predicate: None,
                target: None,
                from_date: None,
                until_date: None,
                limit: None,
                include_unverified: None,
            };
            match perspective.get_links_stopped(stop, &child_query).await {
                Ok(child_links) => bag.extend(
                    child_links
                        .into_iter()
                        .filter(|link| link.proof.valid == Some(true))
                        .map(|d| d.data),
                ),
                Err(e) => log::warn!(
                    "load_shacl_flows: get_links(child of {flow_uri}) failed, skipping child: {e:#}"
                ),
            }
        }
    }

    Ok(parse_flows_from_bag(&bag))
}

// ============================================================================
// Tests — pure hydrated-JSON parsing + fixture-driven bag parsing. The
// live-perspective composition lives in the sibling `e2e_tests` module.
// ============================================================================
#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::shacl_parser::parse_flow_to_links;

    // ------------- retain_selected_flows -------------

    fn catalogue(uris: &[(&str, &str)]) -> HashMap<String, SHACLFlow> {
        uris.iter()
            .map(|(name, namespace)| {
                let flow: SHACLFlow = serde_json::from_value(
                    serde_json::json!({ "name": name, "namespace": namespace }),
                )
                .expect("minimal SHACLFlow deserializes");
                (flow.flow_uri(), flow)
            })
            .collect()
    }

    #[test]
    fn retain_selected_flows_none_keeps_all() {
        let mut flows = catalogue(&[("Delivery", "delivery://"), ("Deliberation", "coasys://")]);
        retain_selected_flows(&mut flows, None);
        assert_eq!(flows.len(), 2, "no filter = direct runs see every flow");
    }

    #[test]
    fn retain_selected_flows_keeps_only_listed() {
        let mut flows = catalogue(&[("Delivery", "delivery://"), ("Deliberation", "coasys://")]);
        let selection = vec!["delivery://DeliveryFlow".to_string()];
        retain_selected_flows(&mut flows, Some(&selection));
        assert_eq!(flows.len(), 1);
        assert!(flows.contains_key("delivery://DeliveryFlow"));
    }

    #[test]
    fn retain_selected_flows_unmatched_entry_keeps_nothing_extra() {
        // The near-miss shape the warn is about: a bare name instead of the
        // canonical `{namespace}{name}Flow`. It must not match, and must not
        // disturb the entries that do.
        let mut flows = catalogue(&[("Delivery", "delivery://"), ("Deliberation", "coasys://")]);
        let selection = vec![
            "DeliveryFlow".to_string(),
            "coasys://DeliberationFlow".to_string(),
        ];
        retain_selected_flows(&mut flows, Some(&selection));
        assert_eq!(flows.len(), 1);
        assert!(flows.contains_key("coasys://DeliberationFlow"));
    }

    #[test]
    fn retain_selected_flows_empty_selection_drops_all() {
        // `Some(&[])` is a deliberate "no flow features" selection, distinct
        // from `None` — the pre-flow-config migration default.
        let mut flows = catalogue(&[("Delivery", "delivery://")]);
        retain_selected_flows(&mut flows, Some(&[]));
        assert!(flows.is_empty());
    }

    // ------------- parse_flow_instance_from_hydrated -------------

    #[test]
    fn parse_flow_instance_happy_path() {
        let v = serde_json::json!({
            "id": "ad4m://flow/instance/inst-1",
            "baseExpression": "ad4m://flow/instance/inst-1",
            "flowUri": "coasys://DeliveryFlow",
            "subject": "ad4m://task/foo",
            "currentState": "scoped",
            // `createdAt` is Ad4mModel's synthesised earliest-link
            // timestamp — the value the record now sources from.
            "createdAt": "2026-08-26T09:00:00Z",
            "author": "did:key:z6Mk…",
            "timestamp": "2026-08-26T09:00:00.001Z"
        });
        let r = parse_flow_instance_from_hydrated(&v).expect("required scalars present");
        assert_eq!(r.instance_uri, "ad4m://flow/instance/inst-1");
        assert_eq!(r.flow_uri, "coasys://DeliveryFlow");
        assert_eq!(r.subject, "ad4m://task/foo");
        assert_eq!(
            r.current_state, "",
            "a hydrated `currentState` is a pre-#1424 shape surfacing a dead link: ignored"
        );
        assert_eq!(r.created_at.as_deref(), Some("2026-08-26T09:00:00Z"));
    }

    #[test]
    fn parse_flow_instance_extra_fields_ignored() {
        // The Ad4mModel hydration path emits synthetic fields (createdAt,
        // updatedAt, author, timestamp) alongside the class properties. The
        // parser must ignore anything it doesn't need — accepting a superset
        // of keys is how the reader stays forward-compatible with new
        // properties (see the reserved-field fix in `e6362e5ca`).
        let v = serde_json::json!({
            "id": "ad4m://flow/instance/inst-x",
            "flowUri": "coasys://DeliberationFlow",
            "subject": "ad4m://proposal/bar",
            "currentState": "perspectives",
            "createdAt": "2026-08-26T10:00:00Z",
            "updatedAt": "2026-08-26T10:00:00.001Z",
            "author": "did:key:zzzz",
            "some_future_property_the_llm_added": "hello",
        });
        let r = parse_flow_instance_from_hydrated(&v).expect("required scalars present");
        assert_eq!(r.flow_uri, "coasys://DeliberationFlow");
        assert_eq!(r.current_state, "");
        assert_eq!(r.created_at.as_deref(), Some("2026-08-26T10:00:00Z"));
    }

    #[test]
    fn parse_flow_instance_missing_required_returns_none() {
        // Missing `flowUri` → mid-mint crash between constructor and setter
        // writes. Skip the record rather than pollute Vec<FlowContext>
        // with a half-typed instance.
        let v = serde_json::json!({
            "id": "ad4m://flow/instance/half",
            "subject": "ad4m://task/foo",
            "currentState": "identified",
        });
        assert!(parse_flow_instance_from_hydrated(&v).is_none());
    }

    /// The row carries no state (#1424): the record must still load — with
    /// an empty state meaning "not read yet" — or no replica would see it.
    #[test]
    fn parse_flow_instance_missing_current_state_is_not_yet_derived() {
        let v = serde_json::json!({
            "id": "ad4m://flow/instance/synced",
            "flowUri": "coasys://DeliveryFlow",
            "subject": "ad4m://task/foo",
        });
        let r = parse_flow_instance_from_hydrated(&v).expect("a synced row still loads");
        assert_eq!(r.instance_uri, "ad4m://flow/instance/synced");
        assert_eq!(
            r.current_state, "",
            "no state on the row reads as empty, not as an error"
        );
    }

    #[test]
    fn parse_flow_instance_missing_created_at_still_parses() {
        // `createdAt` (synthesised on hydration) is optional in the
        // record — the extraction pass renders "start time unknown"
        // rather than skipping when a hydration path elides it.
        let v = serde_json::json!({
            "id": "ad4m://flow/instance/no-ts",
            "flowUri": "coasys://DeliveryFlow",
            "subject": "ad4m://task/foo",
            "currentState": "identified",
        });
        let r = parse_flow_instance_from_hydrated(&v).expect("required scalars present");
        assert!(r.created_at.is_none());
    }

    #[test]
    fn parse_flow_instance_non_string_required_returns_none() {
        // A scalar that's on-graph as a non-string (e.g. flow URI mistakenly
        // stored as a number) is treated the same as missing — one half-typed
        // record must not block extraction of the well-typed rest.
        let v = serde_json::json!({
            "id": "ad4m://flow/instance/bad",
            "flowUri": 42, // wrong type
            "subject": "ad4m://task/foo",
            "currentState": "identified",
        });
        assert!(parse_flow_instance_from_hydrated(&v).is_none());
    }

    // ------------- build_flow_contexts -------------

    /// Test-helper record builder — `flow` is now the flow's URI
    /// (`SHACLFlow.flow_uri()`), not the bare name (James PR #929 R5).
    fn record(flow: &str, uri: &str, subject: &str, state: &str) -> FlowInstanceRecord {
        FlowInstanceRecord {
            flow_uri: flow.to_string(),
            instance_uri: uri.to_string(),
            subject: subject.to_string(),
            current_state: state.to_string(),
            created_at: Some("2026-08-26T09:00:00Z".to_string()),
        }
    }

    /// Wrap a `FlowInstanceRecord` as a fresh-fold, uncontested `ResolvedFlow`.
    fn uncontested(r: FlowInstanceRecord) -> ResolvedFlow {
        ResolvedFlow {
            record: r,
            contention: ContentionStatus::NotContested,
        }
    }

    // Minimal fixture flow so build_flow_contexts has something to pair
    // records against without pulling the whole render-side fixture
    // set. Local to this module because it exercises the loader-side
    // joining, not the rendering surface.
    fn delivery_flow() -> SHACLFlow {
        use crate::perspectives::shacl_parser::{
            AD4MAction, ConsensusRule, FlowState, FlowTransition,
        };
        let state_named = |name: &str| FlowState {
            name: name.to_string(),
            value: 0.0,
            interpretation_hint: None,
            requires: None,
            semantic_check: None,
            consensus_rule: None,
            consensus_rule_malformed: false,
        };
        let transition = |from: &str, to: &str| FlowTransition {
            action_name: format!("{from}->{to}"),
            from_state: from.to_string(),
            to_state: to.to_string(),
            actions: Vec::<AD4MAction>::new(),
        };
        SHACLFlow {
            name: "Delivery".to_string(),
            namespace: "ad4m://".to_string(),
            states: vec![
                state_named("identified"),
                state_named("scoped"),
                state_named("in_progress"),
                state_named("review"),
                state_named("done"),
            ],
            transitions: vec![
                transition("identified", "scoped"),
                transition("scoped", "in_progress"),
                transition("in_progress", "review"),
                transition("in_progress", "identified"),
                transition("review", "done"),
                transition("review", "in_progress"),
            ],
            interpretation_hint: Some(
                "A team-scale unit of work moving from identification to done.".to_string(),
            ),
            input_types: vec!["ad4m://Task".to_string()],
            output_types: vec![],
            creation_hint: None,
            context: None,
            consensus_rule: Some(ConsensusRule {
                n: Some(1),
                ratio: None,
                from_role: None,
            }),
            consensus_rule_malformed: false,
        }
    }

    #[test]
    fn build_flow_contexts_pairs_records_with_flows() {
        let flow = delivery_flow();
        let flow_uri = flow.flow_uri();
        let mut catalogue = HashMap::new();
        catalogue.insert(flow_uri.clone(), flow);
        let records = vec![uncontested(record(
            &flow_uri,
            "ad4m://flow/instance/inst-1",
            "ad4m://task/foo",
            "in_progress",
        ))];
        let ctxs = build_flow_contexts(&records, &catalogue);
        assert_eq!(ctxs.len(), 1);
        assert_eq!(ctxs[0].flow_name, "Delivery");
        assert_eq!(ctxs[0].current_state, "in_progress");
        // Wiring through summarize_flow_instance — reachable states from
        // `in_progress` on the delivery flow are `review` + `identified`.
        let names: Vec<&str> = ctxs[0]
            .reachable_next_states
            .iter()
            .map(|s| s.name.as_str())
            .collect();
        assert_eq!(names, vec!["review", "identified"]);
    }

    #[test]
    fn build_flow_contexts_skips_records_with_unknown_flow() {
        // A stale FlowInstance whose flow was unregistered must not fail
        // extraction — silently skip and keep processing the rest.
        let delivery_uri = delivery_flow().flow_uri();
        let records = vec![
            uncontested(record(
                "coasys://GhostFlow",
                "ad4m://flow/instance/g",
                "ad4m://x",
                "s0",
            )),
            uncontested(record(
                &delivery_uri,
                "ad4m://flow/instance/d",
                "ad4m://task/y",
                "identified",
            )),
        ];

        // Empty catalogue → all skipped, empty result (not error).
        let empty: HashMap<String, SHACLFlow> = HashMap::new();
        assert!(build_flow_contexts(&records, &empty).is_empty());

        // Only Delivery known → Ghost skipped, Delivery kept.
        let mut catalogue_with_delivery: HashMap<String, SHACLFlow> = HashMap::new();
        catalogue_with_delivery.insert(delivery_uri.clone(), delivery_flow());
        let ctxs = build_flow_contexts(&records, &catalogue_with_delivery);
        assert_eq!(ctxs.len(), 1);
        assert_eq!(ctxs[0].flow_name, "Delivery");
    }

    #[test]
    fn build_flow_contexts_preserves_record_order() {
        // Order matters — the prompt-builder inserts flows in the order
        // the caller supplies. A HashMap-based iteration would be
        // non-deterministic; we iterate `records`.
        let delivery_uri = delivery_flow().flow_uri();
        let mut catalogue = HashMap::new();
        catalogue.insert(delivery_uri.clone(), delivery_flow());
        let records = vec![
            uncontested(record(
                &delivery_uri,
                "ad4m://flow/instance/a",
                "ad4m://x",
                "identified",
            )),
            uncontested(record(
                &delivery_uri,
                "ad4m://flow/instance/b",
                "ad4m://y",
                "scoped",
            )),
            uncontested(record(
                &delivery_uri,
                "ad4m://flow/instance/c",
                "ad4m://z",
                "review",
            )),
        ];
        let ctxs = build_flow_contexts(&records, &catalogue);
        let uris: Vec<&str> = ctxs.iter().map(|c| c.instance_uri.as_str()).collect();
        assert_eq!(
            uris,
            vec![
                "ad4m://flow/instance/a",
                "ad4m://flow/instance/b",
                "ad4m://flow/instance/c",
            ]
        );
    }

    // ------------- contested surface (issue #998) -------------

    /// Build a minimal `Contention` for test fixtures.
    fn fixture_contention(
        from_state: &str,
    ) -> crate::perspectives::flow_instance::fold::Contention {
        use crate::perspectives::flow_instance::fold::{Contention, SettledEdge};
        let edge = |to: &str| SettledEdge {
            from_state: from_state.to_string(),
            to_state: to.to_string(),
            settled_at: "2026-09-16T00:00:00Z".to_string(),
            atom_uris: vec![],
            voters: vec!["did:key:z1".to_string()],
        };
        Contention {
            from_state: from_state.to_string(),
            candidates: vec![edge("done"), edge("rejected")],
        }
    }

    /// A fold that returned `contested` MUST carry that contention into the
    /// resulting `FlowContext`.  This test fails (type error) on the
    /// pre-fix code where `derive_states` returned
    /// `Vec<FlowInstanceRecord>` with no `contested` field and
    /// `FlowContext` had no `contested` field either.
    #[test]
    fn build_flow_contexts_contested_derivation_surfaces_to_llm_context() {
        let flow = delivery_flow();
        let flow_uri = flow.flow_uri();
        let mut catalogue = HashMap::new();
        catalogue.insert(flow_uri.clone(), flow);
        let contention = fixture_contention("in_progress");
        let records = vec![ResolvedFlow {
            record: record(
                &flow_uri,
                "ad4m://flow/instance/c1",
                "ad4m://task/stuck",
                "in_progress",
            ),
            contention: ContentionStatus::from_fresh_derivation(Some(contention)),
        }];
        let ctxs = build_flow_contexts(&records, &catalogue);
        assert_eq!(ctxs.len(), 1);
        assert!(
            matches!(ctxs[0].contested, ContentionStatus::Contested(_)),
            "a contested derivation must surface to the LLM context (issue #998)"
        );
    }

    /// A fresh, uncontested fold must yield `NotContested` — no false
    /// positives — and stay distinguishable from the cache path's `Unknown`
    /// (the three-state point: "not computed" must never masquerade as
    /// "verified clean").
    #[test]
    fn build_flow_contexts_uncontested_derivation_has_no_contention() {
        let flow = delivery_flow();
        let flow_uri = flow.flow_uri();
        let mut catalogue = HashMap::new();
        catalogue.insert(flow_uri.clone(), flow);
        let records = vec![uncontested(record(
            &flow_uri,
            "ad4m://flow/instance/ok",
            "ad4m://task/fine",
            "in_progress",
        ))];
        let ctxs = build_flow_contexts(&records, &catalogue);
        assert_eq!(ctxs.len(), 1);
        assert!(
            ctxs[0].contested.verified_uncontested(),
            "a fresh uncontested derivation must be NotContested, not Unknown"
        );
    }

    /// The cache path never computes contention, so what it feeds forward
    /// must be `Unknown` — indistinguishability from `NotContested` was the
    /// #998-review finding (uncached contention rendering as "uncontested",
    /// the permissive direction).
    #[test]
    fn build_flow_contexts_cache_sourced_flow_is_unknown_not_clean() {
        let flow = delivery_flow();
        let flow_uri = flow.flow_uri();
        let mut catalogue = HashMap::new();
        catalogue.insert(flow_uri.clone(), flow);
        let records = vec![ResolvedFlow {
            record: record(
                &flow_uri,
                "ad4m://flow/instance/cached",
                "ad4m://task/cached",
                "in_progress",
            ),
            contention: ContentionStatus::Unknown,
        }];
        let ctxs = build_flow_contexts(&records, &catalogue);
        assert_eq!(ctxs.len(), 1);
        assert!(
            matches!(ctxs[0].contested, ContentionStatus::Unknown),
            "cache-sourced contention must stay Unknown at the consumer"
        );
        assert!(
            !ctxs[0].contested.verified_uncontested(),
            "Unknown must never answer 'verified clean'"
        );
    }

    // ------------- parse_flows_from_bag -------------

    fn mk_link(source: &str, predicate: &str, target: &str) -> Link {
        Link {
            source: source.to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        }
    }

    fn ready_done_flow_links(name: &str, namespace: &str) -> Vec<Link> {
        let flow_json = format!(
            r#"{{
                "name": "{name}",
                "namespace": "{namespace}",
                "start_action": [],
                "states": [
                    {{"name": "ready", "value": 0.0, "state_check": {{"predicate": "{namespace}state", "target": "{namespace}ready"}}}},
                    {{"name": "done",  "value": 1.0, "state_check": {{"predicate": "{namespace}state", "target": "{namespace}done"}}}}
                ],
                "transitions": [
                    {{"action_name": "Complete", "from_state": "ready", "to_state": "done", "actions": []}}
                ]
            }}"#
        );
        parse_flow_to_links(&flow_json, name).expect("writer builds flow links")
    }

    #[test]
    fn parse_flows_from_bag_empty_returns_empty() {
        let flows = parse_flows_from_bag(&[]);
        assert!(flows.is_empty());
    }

    #[test]
    fn parse_flows_from_bag_no_flow_type_links_returns_empty() {
        // Bag with random unrelated links but no `http://www.w3.org/1999/02/22-rdf-syntax-ns#type → ad4m://Flow`.
        let bag = vec![
            mk_link(
                "ad4m://task/foo",
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                "ad4m://Task",
            ),
            mk_link(
                "ad4m://task/foo",
                "ad4m://title",
                "literal:string:Ship%20it",
            ),
        ];
        let flows = parse_flows_from_bag(&bag);
        assert!(flows.is_empty());
    }

    #[test]
    fn parse_flows_from_bag_discovers_single_flow_via_writer_output() {
        let bag = ready_done_flow_links("TODO", "todo://");
        let flows = parse_flows_from_bag(&bag);
        assert_eq!(flows.len(), 1, "expected exactly one flow");
        let flow = flows.get("todo://TODOFlow").expect("flow keyed by URI");
        assert_eq!(flow.namespace, "todo://");
        assert_eq!(flow.states.len(), 2);
        assert_eq!(flow.transitions.len(), 1);
        assert_eq!(flow.transitions[0].action_name, "Complete");
        assert_eq!(flow.transitions[0].from_state, "ready");
        assert_eq!(flow.transitions[0].to_state, "done");
    }

    #[test]
    fn parse_flows_from_bag_discovers_multiple_flows_side_by_side() {
        let mut bag = ready_done_flow_links("TODO", "todo://");
        bag.extend(ready_done_flow_links("Approval", "gov://"));
        let flows = parse_flows_from_bag(&bag);
        assert_eq!(flows.len(), 2);
        assert!(flows.contains_key("todo://TODOFlow"));
        assert!(flows.contains_key("gov://ApprovalFlow"));
        // Namespaces stay isolated — cross-contamination would mean the
        // reader crossed hasState/hasTransition child gathering between
        // sibling flows.
        assert_eq!(flows["todo://TODOFlow"].namespace, "todo://");
        assert_eq!(flows["gov://ApprovalFlow"].namespace, "gov://");
        assert_eq!(flows["todo://TODOFlow"].states.len(), 2);
        assert_eq!(flows["gov://ApprovalFlow"].states.len(), 2);
    }

    #[test]
    fn parse_flows_from_bag_ignores_unrelated_noise_links() {
        // Real flow + unrelated task/proposal noise. The noise MUST NOT
        // widen the flow's link set, and MUST NOT stop the flow from
        // being discovered.
        let mut bag = ready_done_flow_links("TODO", "todo://");
        bag.extend(vec![
            mk_link(
                "ad4m://task/foo",
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                "ad4m://Task",
            ),
            mk_link(
                "ad4m://task/foo",
                "ad4m://title",
                "literal:string:Something",
            ),
            mk_link(
                "ad4m://proposal/bar",
                "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
                "ad4m://Proposal",
            ),
        ]);
        let flows = parse_flows_from_bag(&bag);
        assert_eq!(flows.len(), 1);
        assert!(flows.contains_key("todo://TODOFlow"));
    }

    #[test]
    fn parse_flows_from_bag_skips_flow_uri_without_flow_suffix() {
        // Manufactured type-index row whose source doesn't end in
        // "Flow" — parse_flow_from_links returns Err, loader must skip
        // it rather than propagate.
        let mut bag = ready_done_flow_links("TODO", "todo://");
        bag.push(mk_link(
            "malformed://Broken",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "ad4m://Flow",
        ));
        let flows = parse_flows_from_bag(&bag);
        assert_eq!(flows.len(), 1, "well-formed flow still discovered");
        assert!(flows.contains_key("todo://TODOFlow"));
    }

    #[test]
    fn parse_flows_from_bag_ignores_type_link_with_empty_source() {
        // A `http://www.w3.org/1999/02/22-rdf-syntax-ns#type → ad4m://Flow` link with an empty source has no
        // flow URI to hang gathering off — must not be enumerated.
        let mut bag = ready_done_flow_links("TODO", "todo://");
        bag.push(mk_link(
            "",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "ad4m://Flow",
        ));
        let flows = parse_flows_from_bag(&bag);
        assert_eq!(flows.len(), 1);
        assert!(flows.contains_key("todo://TODOFlow"));
    }

    #[test]
    fn parse_flows_from_bag_child_uri_collision_across_flows_stays_isolated() {
        // Two flows that both happen to reference a state named
        // "shared" — but the state URIs are namespaced by flow name, so
        // gathering must not cross the boundary.
        let mut bag = ready_done_flow_links("Alpha", "ex://");
        bag.extend(ready_done_flow_links("Beta", "ex://"));
        let flows = parse_flows_from_bag(&bag);
        assert_eq!(flows.len(), 2);
        // Each flow's state count must remain 2 — a leak would push
        // one flow's states into the other.
        for uri in ["ex://AlphaFlow", "ex://BetaFlow"] {
            let f = flows.get(uri).expect("flow present");
            assert_eq!(f.states.len(), 2, "flow {uri} states leaked from sibling");
        }
    }

    #[test]
    fn parse_flows_from_bag_key_is_flow_uri_not_name() {
        // The HashMap MUST key on `SHACLFlow.flow_uri()` — matches
        // `FlowInstanceRecord.flow_uri` discriminator that
        // `build_flow_contexts` joins on (James PR #929 R5). Bare-name
        // keying was collision-prone across social-DNA modules from
        // different communities.
        let bag = ready_done_flow_links("TODO", "todo://");
        let flows = parse_flows_from_bag(&bag);
        assert!(
            !flows.contains_key("TODO"),
            "keyed on flow_uri, not bare name"
        );
        assert!(
            flows.contains_key("todo://TODOFlow"),
            "must key on flow.flow_uri()"
        );
    }

    // ------------- scope_subject -------------

    #[test]
    fn scope_subject_extracts_id_from_both_variants() {
        // Both Scope variants carry the pass anchor URI in `id`. The
        // extraction pass filters FlowInstances by subject == this URI,
        // so a mismatch here would silently drop every scope-scoped
        // active flow.
        let m = Scope::Model {
            model: "Task".to_string(),
            id: "ad4m://task/some-task".to_string(),
            field: None,
        };
        assert_eq!(scope_subject(&m), "ad4m://task/some-task");

        let r = Scope::Raw {
            id: "literal://string:channel-x".to_string(),
            predicate: "ad4m://hasChild".to_string(),
        };
        assert_eq!(scope_subject(&r), "literal://string:channel-x");
    }
}
