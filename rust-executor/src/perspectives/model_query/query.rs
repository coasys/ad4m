//! Top-level query orchestrator.
//!
//! [`execute_model_query`] is the single public entry point that external code
//! (e.g. `perspective_instance.rs`) calls.  Shape resolution is performed by
//! the caller; this function takes an already-resolved [`ModelShape`] plus a
//! [`ShapeResolver`] that recursive include resolution uses to look up
//! target-class shapes (themselves cached).

use super::containment::{contains_patterns, has_child_only, ContainmentEdge};
use super::cursor::{refuse_unsupported_cursor, KeysetCursor};
use super::eval_transform::eval_transform;
use super::filtering::{matches_where, sort_instances};
use super::getters::evaluate_getters;
use super::hydration::{
    filter_properties, group_results_by_source, hydrate_instances, ALWAYS_KEPT,
};
use super::index_path;
use super::link_author::refuse_unanswerable_link_author;
use super::links::{attach_links, resolve_link_keys};
use super::projection::resolve_projections;
use super::relations::{resolve_includes_recursive, resolve_reverse_relations};
use super::sparql_builder::{
    all_where_pushable, build_count_sparql, build_instance_sparql, created_at_query, ids_query,
    instance_predicate_filter, level_limits, link_status_filter, local_status_filter,
    per_anchor_limit, proof_valid_filter, LinkGuard, ANCHOR_VAR,
};
use super::types::{
    InstanceQueryPlan, ModelQueryInput, ModelQueryResult, ModelShape, OrderDirection, Scope,
    ScopeDirection, ShapeResolver, SortKey, SparqlPagination, WhereCondition,
};
use super::utils::{validate_iri, values_or_str_filter, MAX_INCLUDE_DEPTH};
use crate::perspectives::sparql_store::TYPE_DIRT_RETRIES;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use anyhow::Error;
use serde_json::Value;
use std::collections::{BTreeMap, HashMap, HashSet};

/// The anchors, predicate and direction a `levels` walk starts from.
///
/// `None` for any scope that is not a traversal over a predicate — the walk is meaningless without
/// a relation to follow, and the caller falls back to asking once. (A containment traversal with
/// `levels` is refused before this is asked.)
fn walk_roots(query: &ModelQueryInput) -> Option<(Vec<String>, String, ScopeDirection)> {
    match &query.parent {
        Some(Scope::Traverse {
            ids,
            predicate: Some(predicate),
            direction,
            ..
        }) => Some((ids.clone(), predicate.clone(), *direction)),
        _ => None,
    }
}

/// Everything each of `starts` reaches over `edges` in one or more steps,
/// following only links `guard` admits, as `(start, reached)` pairs without
/// duplicates, nearest first: every pair one hop out, then two, up to
/// `max_depth` hops when that is set.
///
/// An edge is a predicate, and for a containment edge the class its holder
/// must be (see [`super::containment`]): a traversal over one predicate is one
/// edge with no holder check. A property path (`<p>+`) is a reachability test
/// over triples and has no link per hop whose status or verdict it could
/// read, nor a holder to check, so the walk is done here (#1120): one guarded
/// query per depth for the whole frontier, a `UNION` of the edges, until no
/// new node turns up. `Out` follows `start -> node`, `In` follows
/// `node -> start`. As with `+`, a start on a cycle reaches itself.
pub(super) fn guarded_reach(
    stop: &EvalStop,
    store: &SparqlStore,
    starts: &[String],
    edges: &[ContainmentEdge],
    direction: ScopeDirection,
    guard: LinkGuard,
    max_depth: Option<usize>,
) -> Result<Vec<(String, String)>, Error> {
    // `?s` is always the frontier end of the step, `?o` the node it reaches.
    let step = match direction {
        ScopeDirection::Out => contains_patterns(edges, "?s", "?o", guard),
        ScopeDirection::In => contains_patterns(edges, "?o", "?s", guard),
    };
    let mut pairs: Vec<(String, String)> = Vec::new();
    let mut reached: HashMap<String, HashSet<String>> = HashMap::new();
    // Frontier node -> the starts it was reached from at this depth.
    let mut frontier: BTreeMap<String, Vec<String>> = BTreeMap::new();
    for start in starts {
        frontier
            .entry(start.clone())
            .or_default()
            .push(start.clone());
    }
    let mut depth = 0;
    while !frontier.is_empty() && max_depth.is_none_or(|max| depth < max) {
        let nodes: Vec<String> = frontier.keys().cloned().collect();
        let sparql = format!(
            "SELECT DISTINCT ?s ?o WHERE {{\n{step}\n    {} }}",
            values_or_str_filter("s", &nodes)
        );
        let rows: Vec<Value> = serde_json::from_str(&store.query(stop, &sparql)?)?;
        let mut steps: Vec<(String, String)> = rows
            .iter()
            .filter_map(|row| {
                Some((
                    row["s"].as_str()?.to_string(),
                    row["o"].as_str()?.to_string(),
                ))
            })
            .collect();
        steps.sort();
        let mut next: BTreeMap<String, Vec<String>> = BTreeMap::new();
        for (s, o) in steps {
            for start in frontier.get(&s).into_iter().flatten() {
                if reached.entry(start.clone()).or_default().insert(o.clone()) {
                    pairs.push((start.clone(), o.clone()));
                    next.entry(o.clone()).or_default().push(start.clone());
                }
            }
        }
        frontier = next;
        depth += 1;
    }
    Ok(pairs)
}

/// `query` with its walk made (see [`ModelQueryInput::walked`]), or `None`
/// when its scope needs none: a transitive traversal over containment, one
/// bounded by `maxDepth`, or one under a guard that restricts links. A
/// traversal over one predicate with an open guard and no bound is left to
/// the `+` path.
pub(super) fn with_walk(
    stop: &EvalStop,
    store: &SparqlStore,
    query: &ModelQueryInput,
) -> Result<Option<ModelQueryInput>, Error> {
    let Some(Scope::Traverse {
        ids,
        predicate,
        transitive: true,
        direction,
        max_depth,
        ..
    }) = &query.parent
    else {
        return Ok(None);
    };
    if query.walked.is_some() {
        return Ok(None);
    }
    let guard = LinkGuard::of(query);
    let edges: Vec<ContainmentEdge> = match predicate {
        None => query
            .containment
            .clone()
            .unwrap_or_else(has_child_only)
            .to_vec(),
        Some(_) if guard.is_open() && max_depth.is_none() => return Ok(None),
        Some(predicate) => match validate_iri(predicate) {
            Ok(safe) => vec![ContainmentEdge {
                predicate: safe.to_string(),
                holder: None,
            }],
            // The builder answers an invalid predicate with nothing.
            Err(_) => return Ok(None),
        },
    };
    let anchors: Vec<String> = ids
        .iter()
        .filter(|id| validate_iri(id).is_ok())
        .cloned()
        .collect();
    let pairs = guarded_reach(stop, store, &anchors, &edges, *direction, guard, *max_depth)?;
    Ok(Some(ModelQueryInput {
        walked: Some(pairs),
        ..query.clone()
    }))
}

/// The position of each node in a containment walk's order (nearest first),
/// when the query asked for no order: a containment walk's rows keep it, so
/// the waker's ancestors come back nearest first. `None` otherwise.
pub(super) fn walk_order(query: &ModelQueryInput) -> Option<HashMap<String, usize>> {
    if query.order.is_some() {
        return None;
    }
    let Some(Scope::Traverse {
        predicate: None,
        transitive: true,
        ..
    }) = &query.parent
    else {
        return None;
    };
    let mut positions = HashMap::new();
    for (_, node) in query.walked.iter().flatten() {
        let next = positions.len();
        positions.entry(node.clone()).or_insert(next);
    }
    Some(positions)
}

/// Whether the store can sort by `query`'s whole `order`, so that a window or a
/// per-anchor limit cut in the store keeps the rows the caller asked for.
///
/// A single order key is pushable to SPARQL when it is:
///   - a reifier-timestamp synonym (`timestamp`/`createdAt`/`updatedAt`),
///   - a scalar property on the entry shape,
///   - a `$`-prefixed projection count key whose `from` relation exists, or
///   - a dotted relation-property path (`relName.propName`) where the
///     relation exists in the shape's include_relations and the named
///     property exists as a scalar on the target shape.
///
/// Anything else (or more than one key) falls back to the post-hydration
/// Rust sort. No `order` is pushable: the store sorts by timestamp.
pub(super) fn order_fully_pushable(
    query_input: &ModelQueryInput,
    shape: &ModelShape,
    resolver: &dyn ShapeResolver,
) -> bool {
    match &query_input.order {
        None => true,
        Some(order) => {
            order.len() == 1 && {
                let name = &order[0].0;
                if name == "timestamp"
                    || name == "createdAt"
                    || name == "updatedAt"
                    || shape
                        .properties
                        .iter()
                        .any(|p| p.name == *name && !p.is_collection && !p.predicate.is_empty())
                {
                    true
                } else if name.starts_with('$') {
                    query_input
                        .projections
                        .as_ref()
                        .and_then(|projs| projs.get(name.as_str()))
                        .map(|proj| {
                            proj.count
                                && shape
                                    .properties
                                    .iter()
                                    .any(|p| p.name == proj.from && !p.predicate.is_empty())
                        })
                        .unwrap_or(false)
                } else if let Some(dot_pos) = name.find('.') {
                    let rel_name = &name[..dot_pos];
                    let prop_name = &name[dot_pos + 1..];
                    shape
                        .include_relations
                        .iter()
                        .find(|r| r.name == rel_name && !r.predicate.is_empty())
                        .and_then(|rel| resolver.get_shape(rel.target()).ok())
                        .map(|target_shape| {
                            target_shape.properties.iter().any(|p| {
                                p.name == prop_name && !p.is_collection && !p.predicate.is_empty()
                            })
                        })
                        .unwrap_or(false)
                } else {
                    false
                }
            }
        }
    }
}

/// Keep the first `n` rows of each anchor, discarding the rest.
///
/// SPARQL cannot say this: it has no window functions and its sub-SELECTs are uncorrelated, so
/// "five replies under each of these twenty comments" has no expression in the query language.
/// Applied between the phases, the cost stays proportional to rows of one string rather than to
/// records — the widest branch is over-fetched as ids and never hydrated.
///
/// The rows arrive in the order the `ORDER BY` put them, so keeping the first N of each anchor
/// keeps the *right* N.
fn slice_per_anchor(rows: &mut Vec<Value>, n: usize) {
    let before = rows.len();
    let mut kept: HashMap<String, usize> = HashMap::new();
    rows.retain(|row| {
        // A row with no anchor cannot be attributed to one, so it is kept rather than dropped:
        // losing rows silently is worse than a slice that is occasionally too generous.
        let Some(anchor) = row[ANCHOR_VAR].as_str() else {
            return true;
        };
        let seen = kept.entry(anchor.to_string()).or_insert(0);
        if *seen < n {
            *seen += 1;
            true
        } else {
            false
        }
    });
    log::debug!(
        "Per-anchor limit {}: kept {} of {} ids across {} anchors",
        n,
        rows.len(),
        before,
        kept.len()
    );
}

/// Walk a relation level by level, keeping `levels[depth]` results per anchor at each depth.
///
/// This is the whole reason the walk belongs in the executor. A caller can drive it — ask for one
/// level, use the ids as the next level's anchors — but each step is then a network round trip, and
/// a client that draws as each answer lands shows the tree assembling itself a level at a time.
/// Here the steps are sequential SPARQL against a store in the same process, with no serialisation
/// between them, and the records are hydrated once for the union of every level. Three levels cost
/// one request and one hydration instead of three of each.
///
/// Returns the ids in breadth-first order, which is also the order the caller's rows come back in.
/// A node already seen is not walked again, so a cycle terminates rather than looping.
#[allow(clippy::too_many_arguments)]
async fn walk_levels(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    query_input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
    pagination: &SparqlPagination,
    roots: Vec<String>,
    predicate: &str,
    direction: ScopeDirection,
    levels: &[usize],
) -> Result<Vec<String>, Error> {
    let mut ordered: Vec<String> = Vec::new();
    // Seeded with the roots so that a cycle back to an anchor neither returns
    // the anchor as its own descendant nor walks it a second time.
    let mut seen: HashSet<String> = roots.iter().cloned().collect();
    let mut frontier = roots;

    for (depth, limit) in levels.iter().enumerate() {
        if frontier.is_empty() {
            break;
        }
        // One level, expressed as an ordinary scoped query over every anchor on it. The builder
        // then needs no notion of a walk at all — it keeps emitting one level, and this drives it.
        let mut level_input = query_input.clone();
        level_input.parent = Some(Scope::Traverse {
            ids: frontier.clone(),
            predicate: Some(predicate.to_string()),
            transitive: false,
            direction,
            limit_per_anchor: Some(*limit),
            levels: None,
            max_depth: None,
        });
        // Paging belongs to the caller's whole result, not to a level of the walk.
        level_input.limit = None;
        level_input.offset = None;

        let plan = build_instance_sparql(shape, &level_input, Some(pagination), Some(resolver));
        let InstanceQueryPlan::TwoPhase {
            pagination_subquery,
            ..
        } = plan
        else {
            log::warn!(
                "walk_levels: expected a two-phase plan at depth {depth}, stopping the walk"
            );
            break;
        };

        let json = store.query_async(stop, &pagination_subquery).await?;
        let rows: Vec<Value> = serde_json::from_str(&json)?;

        // Slicing and de-duplication are one pass, not two, because a node that is not going to be
        // reported must not spend one of its anchor's places on the way to being dropped. Sliced
        // first, an anchor whose top-ranked child was already reached — through a cycle, through
        // another anchor, or simply because two parents share a reply, which needs no cycle at all
        // — came away with nothing, and the reply it still had to give was never reported by
        // anybody. So the check runs first and the quota counts only what survives it.
        //
        // The node itself is reported once, under whichever anchor the ordering reaches first; the
        // others spend their places on replies of their own. The result is a flat union, and
        // filling it with duplicates would return fewer distinct records than the caller asked for.
        let mut kept: HashMap<String, usize> = HashMap::new();
        let mut next = Vec::new();
        for row in &rows {
            let Some(id) = row["source"].as_str() else {
                continue;
            };
            // A node reachable by two routes is one node. Walking it twice would duplicate its
            // subtree and, in a cycle, never finish.
            if seen.contains(id) {
                continue;
            }
            // A row with no anchor cannot be attributed to one, so it is kept rather than dropped:
            // losing rows silently is worse than a slice that is occasionally too generous. (Same
            // reading as `slice_per_anchor`, which the non-walking path still uses.)
            if let Some(anchor) = row[ANCHOR_VAR].as_str() {
                let used = kept.entry(anchor.to_string()).or_insert(0);
                if *used >= *limit {
                    continue;
                }
                *used += 1;
            }
            seen.insert(id.to_string());
            ordered.push(id.to_string());
            next.push(id.to_string());
        }
        log::debug!(
            "Walk depth {depth}: kept {} of {} rows across {} anchors at a breadth of {limit}",
            next.len(),
            rows.len(),
            kept.len()
        );
        frontier = next;
    }

    Ok(ordered)
}

/// The total a page tells by itself, or `None` when only a COUNT can say.
///
/// A page shorter than `limit` means the scope ran out inside it: with no offset the page is the
/// whole set, and after an offset the set is `offset + rows` — as long as the page is not empty,
/// because an empty page after an offset only says the set ends somewhere before the offset. A
/// full page says nothing about what follows it. `limit: 0` (count-only) and no limit never take
/// this path.
fn total_from_short_page(
    offset: Option<usize>,
    limit: Option<usize>,
    rows: usize,
) -> Option<usize> {
    let limit = limit.filter(|&l| l > 0)?;
    if rows >= limit {
        return None;
    }
    match offset.unwrap_or(0) {
        0 => Some(rows),
        _ if rows == 0 => None,
        offset => Some(offset + rows),
    }
}

/// Execute a model query against the Oxigraph store.
///
/// This is the main public entry point.  It delegates to
/// [`execute_model_query_inner`] with an initial recursion depth of 0.
///
/// # Arguments
///
/// * `store` — The Oxigraph SPARQL store to query against.
/// * `shape` — The resolved model shape for this class (from the cache).
/// * `query_input` — The deserialized query object from the TS client.
/// * `resolver` — Used to resolve target-class shapes for recursive
///   `include` resolution.  Typically a cache-backed resolver living on
///   the `PerspectiveInstance`.
pub async fn execute_model_query(
    store: &SparqlStore,
    shape: &ModelShape,
    query_input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
) -> Result<ModelQueryResult, Error> {
    execute_model_query_inner(&EvalStop::none(), store, shape, query_input, resolver, 0).await
}

/// [`execute_model_query`] under `stop` — every SPARQL evaluation the query
/// makes (page, hydration, walk, include) checks its token and ends when the
/// gate fires, reporting why.
pub async fn execute_model_query_stopped(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    query_input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
) -> Result<ModelQueryResult, Error> {
    // `query_timing` (see `SparqlStore::query`): the input is formatted only when it is logged.
    let started =
        log::log_enabled!(target: "query_timing", log::Level::Debug).then(std::time::Instant::now);
    let result = execute_model_query_inner(stop, store, shape, query_input, resolver, 0).await;
    if let Some(started) = started {
        // The input is not logged: its `where` values and ids stay out of the call diagnostics.
        // `rpc.slow` has the query's shape.
        crate::call_diag::emit(
            log::Level::Debug,
            "query_timing",
            "model.query",
            &[
                ("ms", started.elapsed().as_millis().to_string()),
                ("class", shape.target_class.to_string()),
            ],
        );
    }
    result
}

/// Refuse a scope that combines options with no single meaning.
///
/// The scope's documentation promises these combinations are mutually
/// exclusive; honouring only one of them silently would be a wrong answer
/// that looks like a right one, so they are refused up front — the same
/// treatment a transitive projection gives a reifier filter.
fn refuse_unanswerable_scope(query_input: &ModelQueryInput) -> Result<(), Error> {
    if let Some(Scope::Traverse {
        transitive,
        limit_per_anchor,
        levels: Some(_),
        ..
    }) = &query_input.parent
    {
        if *transitive {
            return Err(Error::msg(
                "Traverse scope: `levels` and `transitive` are mutually exclusive — a bounded \
                 walk names its depths, a transitive path reaches everything. Use one.",
            ));
        }
        if limit_per_anchor.is_some() {
            return Err(Error::msg(
                "Traverse scope: `levels` and `limitPerAnchor` are mutually exclusive — the walk \
                 applies its own per-anchor limit at every depth, so a separate one has no place \
                 to act. Put the first level's breadth in `levels[0]`.",
            ));
        }
    }

    if let Some(Scope::Traverse {
        predicate,
        transitive,
        limit_per_anchor,
        levels,
        max_depth,
        ..
    }) = &query_input.parent
    {
        if max_depth.is_some() && !*transitive {
            return Err(Error::msg(
                "Traverse scope: `maxDepth` bounds a transitive walk. Set `transitive: true`, or \
                 leave it out for one step.",
            ));
        }
        // A containment walk is made in the executor over every edge, with no
        // per-level breadth yet (design note, open in v1).
        if predicate.is_none() && levels.is_some() {
            return Err(Error::msg(
                "Traverse scope: `levels` needs a `predicate`. A containment walk (no predicate) \
                 takes `transitive` and `maxDepth`.",
            ));
        }
        if predicate.is_none() && *transitive && limit_per_anchor.is_some() {
            return Err(Error::msg(
                "Traverse scope: `limitPerAnchor` is not supported on a transitive containment \
                 walk. Bound it with `maxDepth`, or page the result with `limit`.",
            ));
        }
    }
    Ok(())
}

/// The id phase of [`execute_model_query_inner`] on its own: every record in
/// scope that passes `where`, as the rows of the two-phase plan's first query
/// with no window — `?source` and the binding the order sorts on: `?_sort_num` /
/// `?_sort_str` for the value of `property`, or `?_first_ts`, the creation time, with
/// none (see [`created_at_query`]). Nothing is hydrated. A union over several classes
/// pages on these and hydrates only its page.
///
/// `None` when the store cannot answer the read on its own: a `where` that is
/// matched after hydration, or a scope that slices per anchor (whose rows are
/// one per anchor). Those need the full pipeline.
pub(super) async fn select_ids(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    query_input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
    property: Option<&str>,
) -> Result<Option<Vec<Value>>, Error> {
    // The plan embeds the class's index row or its structural test as
    // `has_type_rule` reads the dirt; a rebuild marked between the plan and
    // the reads would hand them a partial set of the changed class's rows.
    // As `indexed_class_iris_of` does for its row reads: snapshot the dirt
    // and run again when the mark moved — the retry finds the changed class
    // dirty and tests the links — and when it will not settle, plan every
    // class structurally.
    retry_on_dirt(store, |structural: bool| async move {
        let no_rules = NoTypeRules(resolver);
        let resolver: &dyn ShapeResolver = if structural { &no_rules } else { resolver };
        select_ids_once(stop, store, shape, query_input, resolver, property).await
    })
    .await
}

/// One attempt of [`select_ids`]: the walk, the plan and its reads, with no
/// dirt check around them.
async fn select_ids_once(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    query_input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
    property: Option<&str>,
) -> Result<Option<Vec<Value>>, Error> {
    refuse_unanswerable_scope(query_input)?;
    let walked_input = with_walk(stop, store, query_input)?;
    let query_input = walked_input.as_ref().unwrap_or(query_input);
    refuse_unanswerable_link_author(query_input, shape, resolver)?;
    if per_anchor_limit(query_input).is_some()
        || level_limits(query_input).is_some()
        || !all_where_pushable(query_input, shape, Some(resolver))
    {
        return Ok(None);
    }
    let Some(predicate) = property else {
        // The kind's ids first, then their creation times (see `ids_query_of`).
        let ids = match ids_query(shape, query_input, Some(resolver)) {
            Some(ids_query) => {
                let rows: Vec<Value> =
                    serde_json::from_str(&store.query_async(stop, &ids_query).await?)?;
                let ids: Vec<String> = rows
                    .iter()
                    .filter_map(|r| r["source"].as_str().map(str::to_string))
                    .collect();
                if ids.is_empty() {
                    return Ok(Some(vec![]));
                }
                Some(ids)
            }
            None => None,
        };
        let sparql = created_at_query(shape, query_input, Some(resolver), ids.as_deref());
        return Ok(Some(serde_json::from_str(
            &store.query_async(stop, &sparql).await?,
        )?));
    };
    let pagination = SparqlPagination {
        sort_key: SortKey::Property(predicate.to_string()),
        direction: OrderDirection::ASC,
        offset: None,
        limit: None,
        keyset: None,
    };
    let InstanceQueryPlan::TwoPhase {
        pagination_subquery,
        ..
    } = build_instance_sparql(shape, query_input, Some(&pagination), Some(resolver))
    else {
        return Ok(None);
    };
    let rows_json = store.query_async(stop, &pagination_subquery).await?;
    Ok(Some(serde_json::from_str(&rows_json)?))
}

/// Phase two of a paged read: one hydration of whatever ids phase one (the
/// pagination subquery, a level walk, or the scope index) settled on. `predicate_filter`
/// limits the links read to the shape's own (see
/// [`instance_predicate_filter`]); the caller's link-status, proof and
/// `local` filters apply on top.
async fn hydrate_ids(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    query_input: &ModelQueryInput,
    predicate_filter: &str,
    ordered_ids: &[String],
) -> Result<Vec<Value>, Error> {
    if ordered_ids.is_empty() {
        return Ok(vec![]);
    }
    // Every id the store answered, whatever its text: an id that cannot sit in `<…>`
    // (a space, a quote) is matched by `STR`, escaped.
    let source_constraint = values_or_str_filter("source", ordered_ids);
    let local_status = local_status_filter(shape);
    let link_status = link_status_filter(query_input.link_status.as_ref());
    let proof_valid = proof_valid_filter(query_input.include_unverified);
    let property_sparql = format!(
        r#"SELECT ?source ?predicate ?target ?author ?timestamp WHERE {{
    {source_constraint}
{predicate_filter}    ?source ?predicate ?target .
    ?_reifier <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?source ?predicate ?target )>> .
    FILTER(isIRI(?predicate))
    ?_reifier <ad4m://ontology/author> ?author .
    ?_reifier <ad4m://ontology/timestamp> ?timestamp .
{link_status}{proof_valid}{local_status}}}"#
    );
    let result_json = store.query_async(stop, &property_sparql).await?;
    Ok(serde_json::from_str(&result_json)?)
}

/// Inner implementation with recursion depth tracking.
///
/// The `depth` parameter prevents infinite cycles when resolving nested
/// `include` relations (e.g. A includes B which includes A).  If depth
/// exceeds [`MAX_INCLUDE_DEPTH`], an empty result is returned.
pub(super) async fn execute_model_query_inner(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    query_input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
    depth: u8,
) -> Result<ModelQueryResult, Error> {
    #[cfg(test)]
    if depth == 0 {
        let include_unverified = query_input.include_unverified == Some(true);
        super::test_helpers::ensure_type_rules(store, &[shape], resolver, include_unverified);
    }
    if depth > MAX_INCLUDE_DEPTH {
        log::warn!(
            "Include resolution depth {} exceeded for class '{}'; returning empty",
            MAX_INCLUDE_DEPTH,
            shape.target_class
        );
        return Ok(ModelQueryResult {
            instances: vec![],
            total_count: query_input.count.unwrap_or(false).then_some(0),
            next_cursor: None,
        });
    }

    // The plan embeds each class's index row or its structural test as
    // `has_type_rule` reads the dirt; a scoped rebuild marked between the
    // plan and the reads — its chunks write straight into the derived
    // graphs — would hand them a partial set of the changed class's rows.
    // As `indexed_class_iris_of` does for its row reads: snapshot the dirt
    // across the run and run it again when the mark moved — the retry finds
    // the changed classes dirty and tests the links — and when it will not
    // settle, plan every class structurally.
    retry_on_dirt(store, |structural: bool| async move {
        let no_rules = NoTypeRules(resolver);
        let resolver: &dyn ShapeResolver = if structural { &no_rules } else { resolver };
        execute_model_query_once(stop, store, shape, query_input, resolver, depth).await
    })
    .await
}

/// Runs `run(false)` until the type dirt is the same before and after it, at most
/// [`TYPE_DIRT_RETRIES`] times; then `run(true)`, which plans every class
/// structurally ([`NoTypeRules`]) so no rebuild can cross it.
async fn retry_on_dirt<T, F: std::future::Future<Output = Result<T, Error>>>(
    store: &SparqlStore,
    run: impl Fn(bool) -> F,
) -> Result<T, Error> {
    for _ in 0..TYPE_DIRT_RETRIES {
        let before = store.type_dirt();
        let out = run(false).await?;
        if store.type_dirt() == before {
            return Ok(out);
        }
    }
    run(true).await
}

/// `resolver` reporting no usable type rule on any class: the last attempt of
/// a dirt-crossed query plans every class's membership structurally — the
/// `DirtSnapshot::ALL_STALE` of `indexed_class_iris_of`.
struct NoTypeRules<'a>(&'a dyn ShapeResolver);
impl ShapeResolver for NoTypeRules<'_> {
    fn has_type_rule(&self, _class: &str) -> bool {
        false
    }
    fn get_shape(&self, class_name: &str) -> Result<std::sync::Arc<ModelShape>, Error> {
        self.0.get_shape(class_name)
    }
}

#[cfg(test)]
thread_local! {
    /// Fires in `execute_model_query_once` after its SPARQL plan is built and
    /// before the plan's first read (a page the scope index gives builds no
    /// plan), so a test lands a scoped rebuild's mark and
    /// first chunks exactly between the two — the race a shape write gives a
    /// query that planned the index path.
    pub(super) static AFTER_PLAN: std::cell::RefCell<
        Option<Box<dyn FnOnce(&SparqlStore)>>,
    > = const { std::cell::RefCell::new(None) };
}

/// One attempt of [`execute_model_query_inner`]: refusals, the plan and
/// every read, with no dirt check around them.
async fn execute_model_query_once(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    query_input: &ModelQueryInput,
    resolver: &dyn ShapeResolver,
    depth: u8,
) -> Result<ModelQueryResult, Error> {
    refuse_unanswerable_scope(query_input)?;

    // A transitive scope over containment, bounded by `maxDepth`, or under a
    // guard that restricts links is walked here and handed to the builder as
    // pairs (see `ModelQueryInput::walked`), so the rows, the page and the
    // count all read the same walk.
    let walked_input = with_walk(stop, store, query_input)?;
    let query_input = walked_input.as_ref().unwrap_or(query_input);
    let walk_order = walk_order(query_input);

    // A per-link `author` condition is answered in the store or not at all.
    // The post-hydration fallback only knows the earliest link's author, so a
    // clause that would reach it is refused here, before any plan is chosen.
    refuse_unanswerable_link_author(query_input, shape, resolver)?;

    // Resolved up front so a bad key is an error on every query shape, not
    // only on the ones that go on to return rows.
    let link_keys = match &query_input.links {
        Some(requested) => resolve_link_keys(shape, requested)?,
        None => Vec::new(),
    };

    // Fast path: COUNT-only
    //
    // A walk cannot take it. The COUNT query is built from the scope as written, and the scope says
    // nothing about depth — `levels` is walked below, not in SPARQL — so this would answer for one
    // step from the anchors however many levels were asked for. That is the number the total in the
    // full pipeline was just taught not to report; leaving it here would mean the same walk answers
    // two different figures depending on whether the caller asked for rows alongside it, and
    // `count()` in TypeScript is exactly `limit: 0`. A walk has to be walked to be counted.
    let wants_count = query_input.count.unwrap_or(false);
    let is_count_only = query_input.limit == Some(0);
    // The count-only returns below answer before the page pipeline — and its
    // cursor refusals — runs, so the `after` checks have to come first: a
    // count-only query has no page a cursor can point into, and an `include`
    // cursor would be dropped the way it would be on any other early answer.
    // `refuse_unsupported_cursor` holds every `after` rule that needs no
    // shape (`model_query_classes_within` runs it ahead of its own empty
    // answers) and returns the decoded cursor the keyset block below pages
    // from; what is still refused there needs the shape.
    let cursor = if depth == 0 {
        refuse_unsupported_cursor(query_input)?
    } else {
        None
    };
    if is_count_only && !wants_count {
        return Ok(ModelQueryResult {
            instances: vec![],
            total_count: None,
            next_cursor: None,
        });
    }
    let count_only_can_skip_the_walk = !matches!(
        query_input.parent,
        Some(Scope::Traverse {
            levels: Some(_),
            ..
        })
    );
    if is_count_only
        && count_only_can_skip_the_walk
        && all_where_pushable(query_input, shape, Some(resolver))
    {
        if let Some(sparql) = build_count_sparql(shape, query_input, Some(resolver)) {
            let result_json = store.query(stop, &sparql)?;
            let results: Vec<Value> = serde_json::from_str(&result_json)?;
            let count = results
                .first()
                .and_then(|r| {
                    r["cnt"]
                        .as_str()
                        .and_then(|s| s.parse::<usize>().ok())
                        .or_else(|| r["cnt"].as_u64().map(|n| n as usize))
                })
                .unwrap_or(0);
            return Ok(ModelQueryResult {
                instances: vec![],
                total_count: Some(count),
                next_cursor: None,
            });
        }
    }

    // Full pipeline.
    let order_fully_pushable = order_fully_pushable(query_input, shape, resolver);
    let can_push_pagination =
        all_where_pushable(query_input, shape, Some(resolver)) && order_fully_pushable;

    // A per-anchor limit forces the two-phase shape even with no global limit.
    // The whole value of slicing per anchor is that it happens on the id phase,
    // before hydration; the single-phase query hydrates as it matches, so
    // slicing its output would mean having already paid for everything thrown
    // away. No global LIMIT is emitted in that case — the ordering is what
    // matters, and the truncation is per anchor.
    let anchor_limit = per_anchor_limit(query_input);
    let walk = level_limits(query_input).cloned();

    // A per-anchor limit picks its N *in the store*, so the store has to be able to express the
    // order that decides which N. Only the first key is emitted, and a key the builder cannot
    // translate falls back to the reifier timestamp — so an order the store cannot express fully
    // means the slice kept rows the caller did not ask for, and no amount of re-sorting afterwards
    // puts them back: the rows it dropped were never hydrated.
    //
    // Sorting the survivors instead is the tempting repair and it is the wrong one, twice over. It
    // cannot recover a discarded row, and where the order *was* pushed faithfully it would undo a
    // correct SPARQL ordering — projection counts and relation properties are not resolved at that
    // point in the pipeline, so sorting on them compares nulls.
    //
    // Refused rather than approximated, for the same reason `levels` + `transitive` is: a result
    // that answers a question the caller did not ask, while looking exactly like one that did.
    // An absent `order` is not refused — asking for no order is a legitimate "any N".
    if (anchor_limit.is_some() || walk.is_some()) && !order_fully_pushable {
        return Err(Error::msg(
            "Traverse scope: a per-anchor limit selects its results in the store, so `order` must \
             be one key the store can sort by — a timestamp synonym, a scalar property, a \
             projection count, or a relation path. Several keys, or a key outside that set, would \
             slice on a different ordering than the one requested.",
        ));
    }

    // A walk and a per-anchor limit are properties of the SCOPE, not of paging, so they need the
    // two-phase shape whether or not the filter can be pushed down — the first phase is where the
    // ids to slice come from. Tying them to `can_push_pagination` meant that any filter evaluated
    // after hydration silently took the single-phase plan and with it the whole walk. `author` is
    // always such a filter, being link metadata rather than a property of the shape, so a thread
    // hiding muted authors — which is any thread with a mute list behind it — came back one level
    // deep.
    //
    // The global LIMIT/OFFSET is pushed into the store only when the scope does NOT slice or walk.
    // A pushed LIMIT truncates the id phase *before* the per-anchor slice, so one prolific anchor's
    // rows fill the window and starve the others — and in a walk the same window would apply at
    // every level, an OFFSET skipping rows at every depth. When the scope needs the phases for its
    // own sake, the window is instead applied executor-side at the end, after the slice (and after
    // any post-hydration filter). It also stays un-pushed when the filter itself cannot be:
    // truncating in the store before a post-hydration filter runs would discard rows that filter
    // would have kept.
    //
    // The per-level slice is applied before such a filter, so a row it later removes has still
    // taken one of its parent's places. That is the same trade `limit_per_anchor` has always made,
    // and the alternative — fetching a level whole to filter it — is what the limit exists to avoid.
    let scope_needs_phases = anchor_limit.is_some() || walk.is_some();

    // Keyset cursor (`after`), top-level queries only: `Some(None)` = first
    // page in cursor mode, `Some(Some(c))` = continue after `c`. Only the
    // timestamp order, fully in the store, with a `limit` and without a
    // non-zero `offset`; see `cursor.rs`. A containment walk with no order is
    // ordered by the walk, not by timestamp, so it takes no cursor either.
    // Anything else that sends `after` is refused: a missing `nextCursor`
    // would read as the last page.
    let keyset: Option<Option<KeysetCursor>> = match query_input.after.as_deref() {
        Some(_) if depth == 0 => {
            // The rules that read only the query ran above; what remains
            // needs the shape: the page's `where` and `order` must be ones
            // the store can evaluate, or a `limit` cut in the store would
            // not be the page the caller asked for.
            if !can_push_pagination {
                return Err(Error::msg(
                    "`after` cursors need the timestamp order (no `order`, or one of \
                     timestamp/createdAt/updatedAt), a `limit`, a `where` the store can \
                     evaluate, no non-zero `offset`, and no per-anchor limit or `levels`. \
                     Page any other query with `offset`.",
                ));
            }
            Some(cursor)
        }
        _ => None,
    };

    // A containment walk with no order keeps the walk's order, which the
    // store cannot sort by: it is applied below, with the window, after
    // hydration.
    let sparql_pagination = if walk_order.is_some() {
        None
    } else if scope_needs_phases
        || keyset.is_some()
        || (can_push_pagination && (query_input.limit.is_some() || query_input.offset.is_some()))
    {
        let direction = query_input
            .order
            .as_ref()
            .and_then(|o| o.first())
            .map(|(_, d)| *d)
            .unwrap_or(OrderDirection::ASC);
        let sort_key = match &query_input.order {
            None => SortKey::Timestamp,
            Some(order) => {
                let key = &order[0].0;
                if key == "timestamp" || key == "createdAt" || key == "updatedAt" {
                    SortKey::Timestamp
                } else if let Some(prop) = shape
                    .properties
                    .iter()
                    .find(|p| p.name == *key && !p.is_collection && !p.predicate.is_empty())
                {
                    SortKey::Property(prop.predicate.clone())
                } else if key.starts_with('$') {
                    // Projection count sort — find the from-relation's predicate.
                    query_input
                        .projections
                        .as_ref()
                        .and_then(|projs| projs.get(key.as_str()))
                        .and_then(|proj| {
                            shape
                                .properties
                                .iter()
                                .find(|p| p.name == proj.from && !p.predicate.is_empty())
                                .map(|p| p.predicate.clone())
                        })
                        .map(SortKey::Projection)
                        .unwrap_or(SortKey::Timestamp)
                } else if let Some(dot_pos) = key.find('.') {
                    // Dotted relation-property path: "relName.propName"
                    let rel_name = &key[..dot_pos];
                    let prop_name = &key[dot_pos + 1..];
                    shape
                        .include_relations
                        .iter()
                        .find(|r| r.name == rel_name && !r.predicate.is_empty())
                        .and_then(|rel| {
                            resolver.get_shape(rel.target()).ok().and_then(|ts| {
                                ts.properties
                                    .iter()
                                    .find(|p| {
                                        p.name == prop_name
                                            && !p.is_collection
                                            && !p.predicate.is_empty()
                                    })
                                    .map(|p| SortKey::RelationProperty {
                                        rel_pred: rel.predicate.clone(),
                                        prop_pred: p.predicate.clone(),
                                    })
                            })
                        })
                        .unwrap_or(SortKey::Timestamp)
                } else {
                    SortKey::Timestamp
                }
            }
        };
        let push_window = can_push_pagination && !scope_needs_phases;
        Some(SparqlPagination {
            sort_key,
            direction,
            offset: if push_window {
                query_input.offset
            } else {
                None
            },
            limit: if push_window { query_input.limit } else { None },
            keyset: keyset.clone(),
        })
    } else {
        None
    };
    // Whether the caller's window has already been applied by the store. When false but a
    // pagination subquery still ran (a slicing/walking scope, or an un-pushable filter), the
    // window is applied executor-side at the end of the pipeline instead.
    let window_pushed = sparql_pagination
        .as_ref()
        .map(|pg| pg.limit.is_some() || pg.offset.is_some())
        .unwrap_or(false);

    // The scope index gives the page when the store applies the window and
    // the query is one it answers exactly — asked before the fallback plan is
    // built, so a page it serves pays neither the conformance plan nor the
    // parent-edge count the plan's probe decision reads. The index does not
    // page by a cursor, so a cursor query always takes the id phase.
    let indexed = match &sparql_pagination {
        Some(pg)
            if window_pushed && anchor_limit.is_none() && walk.is_none() && keyset.is_none() =>
        {
            index_path::index_page(stop, store, shape, query_input, pg)?
        }
        _ => None,
    };

    // Captures the source IRI order returned by the phase-1 pagination subquery
    // so we can restore it after hydration (which uses BTreeMap, alphabetical order).
    let mut pagination_source_order: Option<Vec<String>> = None;
    // The scope's size when the scope index gave the page (see `index_path`).
    let mut index_total: Option<usize> = None;
    // Cursor mode: size of the id page and its last `(first timestamp, id)`.
    let mut page_tail: Option<(usize, Option<(String, String)>)> = None;

    let raw_results: Vec<Value> = if let Some(page) = indexed {
        index_total = page.total;
        pagination_source_order = Some(page.ids.clone());
        hydrate_ids(
            stop,
            store,
            shape,
            query_input,
            &instance_predicate_filter(shape),
            &page.ids,
        )
        .await?
    } else {
        let query_plan = build_instance_sparql(
            shape,
            query_input,
            sparql_pagination.as_ref(),
            Some(resolver),
        );
        #[cfg(test)]
        AFTER_PLAN.with(|hook| {
            if let Some(hook) = hook.borrow_mut().take() {
                hook(store);
            }
        });
        match query_plan {
            InstanceQueryPlan::Single(sparql) => {
                let result_json = store.query_async(stop, &sparql).await?;
                serde_json::from_str(&result_json)?
            }
            InstanceQueryPlan::TwoPhase {
                pagination_subquery,
                predicate_filter,
            } => {
                // Phase one either asks once, or walks a level at a time — the difference being where
                // the ids come from. Phase two is the same either way: one hydration for whatever it
                // settled on, which is what keeps a three-level walk to a single pass over records.
                let ordered_ids: Vec<String> = match (&walk, walk_roots(query_input)) {
                    (Some(levels), Some((roots, predicate, direction))) => {
                        walk_levels(
                            stop,
                            store,
                            shape,
                            query_input,
                            resolver,
                            sparql_pagination
                                .as_ref()
                                .expect("a walk forces the two-phase plan, which needs pagination"),
                            roots,
                            &predicate,
                            direction,
                            levels,
                        )
                        .await?
                    }
                    _ => {
                        let page_json = store.query_async(stop, &pagination_subquery).await?;
                        let mut page_results: Vec<Value> = serde_json::from_str(&page_json)?;
                        if let Some(n) = anchor_limit {
                            slice_per_anchor(&mut page_results, n);
                        }
                        if keyset.is_some() {
                            let last = page_results.last().and_then(|r| {
                                Some((
                                    r["_first_ts"].as_str()?.to_string(),
                                    r["source"].as_str()?.to_string(),
                                ))
                            });
                            page_tail = Some((page_results.len(), last));
                        }
                        page_results
                            .iter()
                            .filter_map(|r| r["source"].as_str().map(|s| s.to_string()))
                            .collect()
                    }
                };

                pagination_source_order = Some(ordered_ids.clone());
                hydrate_ids(
                    stop,
                    store,
                    shape,
                    query_input,
                    &predicate_filter,
                    &ordered_ids,
                )
                .await?
            }
        }
    };

    let grouped = group_results_by_source(&raw_results, shape);
    let mut instances = hydrate_instances(shape, &grouped);

    // group_results_by_source uses BTreeMap (alphabetical by source IRI), so
    // after hydration the instances are in lexicographic IRI order, not the
    // sort order produced by the phase-1 pagination subquery.  Restore the
    // SPARQL-established order here so that subsequent steps (includes,
    // projections) see instances in the correct sequence.
    if let Some(ref source_order) = pagination_source_order {
        let pos: std::collections::HashMap<&str, usize> = source_order
            .iter()
            .enumerate()
            .map(|(i, id)| (id.as_str(), i))
            .collect();
        instances.sort_by_key(|inst| {
            inst["id"]
                .as_str()
                .and_then(|id| pos.get(id))
                .copied()
                .unwrap_or(usize::MAX)
        });
    }

    // Apply transform expressions for resolveLanguage properties. A language-backed value is a
    // fetch per row, so it is resolved only where it is needed, each once:
    //   - what the filter and sort below read (`read_before_window`), for every row, here;
    //   - what the query hands back (`returned`: every property when it names no `properties`)
    //     and the filter and sort did not read, for the page only, after the window.
    // A property in neither is never resolved: it keeps its hydrated value and is stripped.
    let read_before_window = read_before_window(query_input);
    let returned_keys = returned(query_input);
    let is_returned = |name: &str| {
        returned_keys
            .as_ref()
            .is_none_or(|keep| keep.iter().any(|k| k == name))
    };
    resolve_language_transforms(shape, &mut instances, |name| {
        read_before_window.contains(name)
    })
    .await?;

    // Reverse relations are a store read each, so by the same rule: what the filter and sort read
    // for every row, here; what the query returns and they did not read, for the page only, after
    // the window; the rest never.
    let (reverse_before_window, reverse_on_page): (Vec<_>, Vec<_>) = shape
        .properties
        .iter()
        .filter(|p| p.direction.as_deref() == Some("reverse"))
        .filter(|p| read_before_window.contains(&p.name) || is_returned(&p.name))
        .map(|p| (p.name.clone(), p.predicate.clone(), p.is_scalar_relation))
        .partition(|(name, _, _)| read_before_window.contains(name));
    resolve_reverse_relations(
        stop,
        store,
        &mut instances,
        &reverse_before_window,
        query_input.link_status.as_ref(),
        query_input.include_unverified,
    )?;

    // Apply post-hydration where-clause filters
    if let Some(ref where_clause) = query_input.where_clause {
        if !all_where_pushable(query_input, shape, Some(resolver)) {
            instances.retain(|inst| matches_where(inst, where_clause, shape));
        }
    }

    // Calculate total count
    //
    // A walk counts itself. The COUNT query is built from the scope as written, and the scope says
    // nothing about depth — `levels` is walked here, not there — so it answers for one step from
    // the anchors however many levels were asked for. For `levels: [1, 1]` over a thread it reports
    // every direct reply to the anchor while the walk returns one of them and one below it: not
    // "how many exist" and not "how many you got", but a third number belonging to neither, which a
    // client paging on it reads as more rows to fetch.
    //
    // The walk is bounded by its own figures, so "how many exist below the anchor" is not a
    // question it asked. What it has is the size of the union it built — that is the total the
    // window below pages through, which is what a total is for. `instances` is that union here:
    // hydrated, filtered, and not yet cut to the caller's page.
    //
    // A per-anchor limit without a walk keeps the store's count. There the scope *is* the whole
    // question — "how many replies exist under these anchors" — and the limit says how many of them
    // to return, exactly the "showing 5 of 320" reading a total carries everywhere else.
    //
    // A page the store cut short already tells the total, so no COUNT runs for it. That only holds
    // where the store applied the caller's window (`window_pushed`): then nothing after the id phase
    // drops rows (no post-hydration filter, no per-anchor slice), and the id phase groups by
    // `?source` over the same scope patterns the COUNT's `DISTINCT ?source` reads, so its page
    // length (not the hydrated instances) is the figure the COUNT would extend.
    //
    // A page after a cursor is the exception: the rows before the cursor are skipped by the keyset,
    // not by an `offset` the page could add back, so a short page there tells only how many rows
    // follow the cursor. Such a page takes the COUNT; a first cursor page (`after: ""`) starts at
    // the beginning, like offset 0, and keeps the shortcut.
    let after_a_cursor = matches!(keyset, Some(Some(_)));
    let page_total = if window_pushed && !after_a_cursor {
        pagination_source_order.as_ref().and_then(|page| {
            total_from_short_page(query_input.offset, query_input.limit, page.len())
        })
    } else {
        None
    };
    let total_count = if !wants_count {
        None
    } else if walk.is_some() {
        Some(instances.len())
    } else if let Some(total) = page_total {
        Some(total)
    } else if let Some(total) = index_total {
        Some(total)
    } else if sparql_pagination.is_some() {
        if let Some(count_sparql) = build_count_sparql(shape, query_input, Some(resolver)) {
            let result_json = store.query(stop, &count_sparql)?;
            let results: Vec<Value> = serde_json::from_str(&result_json)?;
            results
                .first()
                .and_then(|r| {
                    r["cnt"]
                        .as_str()
                        .and_then(|s| s.parse::<usize>().ok())
                        .or_else(|| r["cnt"].as_u64().map(|n| n as usize))
                })
                .or(Some(instances.len()))
        } else {
            Some(instances.len())
        }
    } else {
        Some(instances.len())
    };

    // Apply ordering and pagination
    let mut paginated: Vec<Value> = if window_pushed {
        // Ordering was pushed into the SPARQL pagination subquery and the
        // correct sequence has already been restored above — do not re-sort.
        // (Re-sorting here would also be a no-op-or-worse for Projection /
        // RelationProperty keys, since their source values — projection
        // counts, hydrated relations — aren't resolved yet at this point in
        // the pipeline.)
        instances
    } else if sparql_pagination.is_some() {
        // The pagination subquery ran — the order above is already right, so
        // no re-sort (see the previous arm) — but the caller's window was NOT
        // pushed into the store: either the scope slices or walks (a pushed
        // LIMIT would truncate the id phase before the slice) or the filter
        // runs after hydration (a pushed LIMIT would discard rows the filter
        // would have kept). Both have happened by this point, so the window
        // lands here.
        let offset = query_input.offset.unwrap_or(0);
        if let Some(limit) = query_input.limit {
            instances.into_iter().skip(offset).take(limit).collect()
        } else {
            instances.into_iter().skip(offset).collect()
        }
    } else {
        if let Some(positions) = &walk_order {
            instances.sort_by_key(|inst| {
                inst["id"]
                    .as_str()
                    .and_then(|id| positions.get(id))
                    .copied()
                    .unwrap_or(usize::MAX)
            });
        } else if let Some(ref order) = query_input.order {
            sort_instances(&mut instances, order);
        } else if query_input.limit.is_some() || query_input.offset.is_some() {
            sort_instances(
                &mut instances,
                &[("timestamp".to_string(), OrderDirection::ASC)],
            );
        }

        let offset = query_input.offset.unwrap_or(0);
        if let Some(limit) = query_input.limit {
            instances.into_iter().skip(offset).take(limit).collect()
        } else {
            instances.into_iter().skip(offset).collect()
        }
    };

    // A full page may have a successor; a short one is the last.
    let next_cursor = match (&keyset, query_input.limit, page_tail) {
        (Some(_), Some(limit), Some((len, Some((ts, id))))) if limit > 0 && len >= limit => {
            let direction = sparql_pagination
                .as_ref()
                .map(|pg| pg.direction)
                .unwrap_or(OrderDirection::ASC);
            Some(KeysetCursor::new(ts, id, direction).encode())
        }
        _ => None,
    };

    // The language-backed values the filter and sort did not read, for the page only, and of
    // those only what the query hands back: the strip below drops the rest.
    resolve_language_transforms(shape, &mut paginated, |name| {
        !read_before_window.contains(name) && is_returned(name)
    })
    .await?;

    // The reverse relations the filter and sort did not read, for the page only.
    resolve_reverse_relations(
        stop,
        store,
        &mut paginated,
        &reverse_on_page,
        query_input.link_status.as_ref(),
        query_input.include_unverified,
    )?;

    // Evaluate property/relation getters (post-pagination), only for what the query returns: they
    // run after the filter and sort, so those never read a getter's value.
    if !paginated.is_empty() {
        let deep_query = query_input.deep_query.unwrap_or(true);
        evaluate_getters(
            stop,
            store,
            &mut paginated,
            shape,
            returned_keys.as_deref(),
            deep_query,
            query_input.link_status.as_ref(),
            query_input.include_unverified,
        )?;
    }

    // Eager-load included relations
    if let Some(ref include) = query_input.include {
        if !paginated.is_empty() && !shape.include_relations.is_empty() {
            resolve_includes_recursive(
                stop,
                store,
                &mut paginated,
                include,
                shape,
                resolver,
                depth,
                query_input.link_status.as_ref(),
                query_input.include_unverified,
            )
            .await?;
        }
    }

    // Strip unrequested properties if specified
    let mut final_instances: Vec<Value> = if let Some(keep) = returned_keys {
        paginated
            .into_iter()
            .map(|inst| filter_properties(inst, &keep))
            .collect()
    } else {
        paginated
    };

    // After `filter_properties`, so a `properties` selection cannot strip it.
    attach_links(
        stop,
        store,
        shape,
        &link_keys,
        query_input.link_status.as_ref(),
        query_input.include_unverified,
        &mut final_instances,
    )
    .await?;

    // Attach projection results
    if let Some(ref projections) = query_input.projections {
        resolve_projections(
            stop,
            store,
            &mut final_instances,
            projections,
            shape,
            resolver,
            depth,
            query_input.link_status.as_ref(),
            query_input.include_unverified,
        )
        .await?;
    }

    Ok(ModelQueryResult {
        instances: final_instances,
        total_count,
        next_cursor,
    })
}

/// The keys a query hands back of each instance, or `None` when it names no `properties` and so
/// returns every one: the named properties, the `include` keys beside them, and [`ALWAYS_KEPT`] —
/// exactly what [`filter_properties`] keeps.
pub(super) fn returned(query: &ModelQueryInput) -> Option<Vec<String>> {
    let requested = query.properties.as_ref()?;
    let mut keep: Vec<String> = ALWAYS_KEPT.iter().map(|k| k.to_string()).collect();
    let include_keys = query.include.iter().flat_map(|include| include.keys());
    for name in requested.iter().chain(include_keys) {
        if !keep.contains(name) {
            keep.push(name.clone());
        }
    }
    Some(keep)
}

/// Every property the `where` and the `order` name, read as [`matches_where`] and
/// [`sort_instances`] read them: the values the post-hydration filter and sort need, so the ones a
/// language holds are resolved before them. A name too many costs a fetch per row; a name missing
/// would filter or sort on the undecoded value.
fn read_before_window(query: &ModelQueryInput) -> HashSet<String> {
    fn walk(clause: &BTreeMap<String, WhereCondition>, names: &mut HashSet<String>) {
        for (name, condition) in clause {
            match (name.as_str(), condition) {
                ("OR" | "AND", WhereCondition::SubClauses(branches)) => {
                    branches.iter().for_each(|branch| walk(branch, names))
                }
                ("NOT", _) => {
                    if let Some(branch) = condition.as_not_clause() {
                        walk(&branch, names);
                    }
                }
                _ => {
                    names.insert(name.clone());
                }
            }
        }
    }
    let mut names: HashSet<String> = HashSet::new();
    if let Some(clause) = &query.where_clause {
        walk(clause, &mut names);
    }
    // A dotted sort key (`file.name`) reads a field of the decoded `file`.
    names.extend(
        query
            .order
            .iter()
            .flatten()
            .map(|(key, _)| key.split('.').next().unwrap_or(key).to_string()),
    );
    names
}

/// Apply transform expressions to expression-resolved properties.
///
/// Properties whose values are stored as signed expression URIs (rather than
/// deterministic `literal:` IRIs) need their expression data fetched from the
/// language controller and the property's transform expression applied. Any
/// property with a non-`None` `resolve_language` falls in this bucket:
///   - `Some("literal")` → signed-envelope literal (per-value provenance).
///   - `Some(<addr>)`    → expression on that custom language.
///
/// Values stored as deterministic `literal:` IRIs (i.e. `resolve_language ==
/// None`) are left untouched by the per-value check below.
///
/// Only the properties whose name `resolve` accepts are touched, so a pipeline
/// can resolve what its filter reads before the filter and what it returns after
/// its page, each once (see `execute_model_query_inner`).
pub(super) async fn resolve_language_transforms(
    shape: &ModelShape,
    instances: &mut [Value],
    resolve: impl Fn(&str) -> bool,
) -> Result<(), Error> {
    // Two kinds of properties need post-hydration work here:
    //   - expression-resolved properties (`resolve_language` set): fetch the
    //     expression data, then transform.
    //   - deterministic-literal properties that carry a transform: their value
    //     is already decoded by hydration, but the transform still has to be
    //     applied to it (e.g. concat a prefix onto the stored literal).
    let resolve_props: Vec<&super::types::ShapeProperty> = shape
        .properties
        .iter()
        .filter(|p| !p.is_deterministic_literal() || p.transform.is_some())
        // A reverse property holds the ids of the instances that point here,
        // filled in between the two passes, not a value to resolve.
        .filter(|p| p.direction.as_deref() != Some("reverse"))
        .filter(|p| resolve(&p.name))
        .collect();

    if resolve_props.is_empty() {
        return Ok(());
    }

    let controller = crate::languages::LanguageController::global_instance();

    for instance in instances.iter_mut() {
        for prop in &resolve_props {
            // Compute the "resolved" focus value for the transform:
            //   - String that parses as a language expression URL → fetch via controller
            //   - Anything else (already-decoded literal string, object, etc.) → use as-is
            let current = instance[&prop.name].clone();
            // Only expression-resolved properties fetch their data from the
            // language controller. Deterministic-literal properties (with a
            // transform) use their already-decoded value as the transform focus
            // directly — never re-interpreted as an expression URL.
            let is_expr = !prop.is_deterministic_literal();
            let resolved: Option<Value> = match &current {
                Value::String(uri) if is_expr && !uri.starts_with("literal:") => {
                    match crate::languages::LanguageController::parse_expr_url(uri) {
                        Ok((lang, expr_addr)) => {
                            // Ensure the language is loaded before attempting to fetch the
                            // expression. The runtimes map only contains languages that have
                            // been explicitly installed/loaded; languages referenced via
                            // resolveLanguage (e.g. FILE_STORAGE_LANGUAGE) may not be
                            // loaded yet at query time.
                            if !controller.is_language_loaded(&lang).await {
                                if let Err(e) = controller.language_by_ref(&lang).await {
                                    log::warn!(
                                        "resolve_language_transforms: failed to load language {} \
                                         for property '{}': {}",
                                        lang,
                                        prop.name,
                                        e
                                    );
                                    instance[&prop.name] = current;
                                    continue;
                                }
                            }
                            match controller.get_expression(&lang, &expr_addr).await {
                                Ok(Some(expr_json)) => {
                                    let data =
                                        expr_json.get("data").cloned().unwrap_or(Value::Null);
                                    Some(match &data {
                                        Value::String(s) => serde_json::from_str(s).unwrap_or(data),
                                        _ => data,
                                    })
                                }
                                // Not a fetchable expression — fall back to the raw value
                                _ => Some(current.clone()),
                            }
                        }
                        Err(_) => Some(current.clone()),
                    }
                }
                Value::Object(_) => Some(current.clone()),
                Value::String(_) => Some(current.clone()),
                Value::Null => None,
                _ => Some(current.clone()),
            };

            if let Some(resolved) = resolved {
                let default_transform = super::types::default_file_decode();
                let transform = prop.transform.as_ref().unwrap_or(&default_transform);
                instance[&prop.name] = eval_transform(transform, &resolved, &resolved);
            }
        }
    }
    Ok(())
}
