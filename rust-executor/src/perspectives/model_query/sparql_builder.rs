//! SPARQL query construction for the model query pipeline.
//!
//! This module generates the SPARQL strings that find conforming model
//! instances and apply where-clause filters.  It produces two kinds of output:
//!
//! - **Conformance patterns** — triple patterns that identify instances
//!   belonging to a particular model class (based on required/flag properties).
//! - **Where-clause patterns** — `FILTER` and `VALUES` clauses that push
//!   client-specified conditions into the SPARQL query for server-side
//!   evaluation.
//!
//! The main entry points are [`build_instance_sparql`] (full row query) and
//! [`build_count_sparql`] (lightweight `COUNT`).  Both delegate to
//! [`build_query_patterns`] for the shared conformance + where logic.
//!
//! Every link either kind of pattern matches passes the query's [`LinkGuard`]
//! (`linkStatus`, `includeUnverified`), the same links hydration reads. So a
//! link that is withheld from an instance's values cannot select it, count it,
//! order it or exclude it either (#1120).

use serde_json::Value;

use crate::perspectives::sparql_store::type_index::{ALL_GRAPH, SHARED_GRAPH};
use crate::perspectives::sparql_store::{status_str, timestamp_literal};
use crate::perspectives::subject_classes_of::membership_triples;
use crate::types::LinkStatus;
use std::collections::BTreeMap;

use super::containment::{contains_patterns, has_child_only};
use super::link_author::{
    instance_author_filter, is_link_leaf, link_author_join, may_hold_link_author,
    side_by_side_author, side_by_side_scopes, split_leaf, LinkAuthorState,
};
use super::types::{
    ContainedScope, InstanceQueryPlan, ModelQueryInput, ModelShape, OrderDirection, Scope,
    ScopeDirection, ShapeResolver, SortKey, SparqlPagination, WhereCondition,
};
use super::utils::{
    binding_values_or_str_filter, emittable_iri, escape_sparql_string, format_literal_number,
    looks_like_absolute_iri, not_in_filter, validate_iri, values_or_str_filter,
};

/// The variable a [`Scope::Traverse`] binds its anchor to.
///
/// Projected out of the id phase whenever a per-anchor limit is asked for, so
/// the executor can group the ids it got back by the anchor each came from.
pub(super) const ANCHOR_VAR: &str = "_anchor";

/// The per-anchor limit this query asks for, if any.
///
/// Read off the scope rather than passed separately because three layers need
/// the same answer — the builder (project the anchor), the planner (force the
/// two-phase shape so the slice lands before hydration) and the executor (do
/// the slicing) — and a parameter threaded through all of them is a parameter
/// one of them will eventually be called without.
pub(super) fn per_anchor_limit(query: &ModelQueryInput) -> Option<usize> {
    match &query.parent {
        Some(Scope::Traverse {
            limit_per_anchor, ..
        }) => *limit_per_anchor,
        _ => None,
    }
}

/// The per-level breadth limits this query asks to walk, if any.
///
/// Read off the scope for the same reason `per_anchor_limit` is: the planner needs it to choose the
/// two-phase shape, and the executor needs it to drive the walk.
pub(super) fn level_limits(query: &ModelQueryInput) -> Option<&Vec<usize>> {
    match &query.parent {
        Some(Scope::Traverse { levels, .. }) => levels.as_ref(),
        _ => None,
    }
}

/// The most edges a parent may hold while a refused and uncounted class
/// under it keeps the join: the join enumerates the parent's edges
/// (~4 µs each), so within the bound it stays the cheap side whatever the
/// member side's uncounted size; past it that member side is the smaller
/// enumeration the probe was made for. A class the scope index counts
/// members of needs no bound: it probes while the member side is under a
/// tenth of the parent's edges (a probe row costs ~40 µs, a join edge
/// ~4 µs).
const PROBE_EDGE_LIMIT: usize = 256;

const XSD_STRING: &str = "http://www.w3.org/2001/XMLSchema#string";
const XSD_INTEGER: &str = "http://www.w3.org/2001/XMLSchema#integer";
const XSD_DECIMAL: &str = "http://www.w3.org/2001/XMLSchema#decimal";
const XSD_BOOLEAN: &str = "http://www.w3.org/2001/XMLSchema#boolean";
const XSD_DOUBLE: &str = "http://www.w3.org/2001/XMLSchema#double";

/// Render a finite f64 as a typed-literal SPARQL term, mirroring the
/// `xsd:integer` vs `xsd:decimal` split used by the storage layer.
fn typed_number_literal(n: f64) -> Option<String> {
    let s = format_literal_number(n)?;
    let dt = if n.fract() == 0.0 && n.abs() < (i64::MAX as f64) {
        XSD_INTEGER
    } else {
        XSD_DECIMAL
    };
    Some(format!("\"{s}\"^^<{dt}>"))
}

/// Build a targeted reifier timestamp probe for the pagination sub-query.
///
/// The timestamp probe finds the earliest reifier timestamp for each source
/// instance so that `ORDER BY ?_first_ts` can sort by creation time.  The
/// probe tries to use a specific conformance predicate (flag or required
/// property) for efficiency, falling back to a generic `?source ?_anyP ?_anyT`
/// pattern if no specific predicate is available.
///
/// It binds `?_first_ts_v`, one row per matching reifier, which the caller
/// folds to one row per source with `MIN`. The fallback pattern matches every
/// property of the source, so a source with three properties binds three
/// timestamps; a caller that read them as rows would count one instance three
/// times against a limit. Aggregating is therefore not an optimisation — it is
/// what makes a row mean an instance.
///
/// Only links the query's [`LinkGuard`] admits are probed (#1113, #1120), so
/// an unverified or other-status earlier link cannot move an instance up the
/// page. The probe joins one reifier per link, so the checks sit on that same
/// reifier. The probe is a required pattern, so its predicate is one that every
/// member carries.
///
/// Every branch binds the plain triple before its reifier, and the caller puts
/// the probe first in the id phase's `WHERE`. Oxigraph's join planner
/// (`sparopt::reorder_joins`) starts from the cheapest pattern and takes the
/// first one on a tie. A reifier pattern `?_r rdf:reifies <<( ?source <p> o )>>`
/// with `?source` free costs like a scan of every reifier, and so does a
/// conformance check such as `?_rcf proofValid true`. With the plain triple
/// `?source <p> <o>` first, the plan starts from the class's own instances,
/// and each reifier is then a lookup by its complete triple term.
///
/// The plain triple adds no condition: the store writes a link's triple and
/// its reifier in one transaction and removes the triple only with its last
/// reifier (`SparqlStore::write_link_quads_proof`,
/// `SparqlStore::remove_link_quads`), so the triple is present exactly when
/// some reifier of it is. The guard still filters on the reifier.
pub(super) fn build_timestamp_probe(shape: &ModelShape, guard: LinkGuard) -> String {
    let rdf_reifies = "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies";
    let ont_ts = "ad4m://ontology/timestamp";
    // The probe is a required pattern, so it must not drop a member: membership counts
    // `Shared` and `Local` evidence unless the read asks for `Shared` ([`class_member`]),
    // so a `Local` read probes both.
    let guard = LinkGuard {
        status: guard.status.filter(|status| **status == LinkStatus::Shared),
        ..guard
    };
    let verified = guard.on_reifier("?_r");

    if let Some(prop) = shape.properties.iter().find(|p| {
        // `emittable_iri` on the initial: the value is inlined as `<…>`
        // below, so an initial that is not a parseable IRI (e.g. "true")
        // must fall through to the variable-based probes instead of
        // emitting a term that makes the query fail to parse.
        p.is_flag
            && p.initial_value
                .as_ref()
                .map(|v| emittable_iri(v))
                .unwrap_or(false)
            && validate_iri(&p.predicate).is_ok()
    }) {
        let initial = prop.initial_value.as_ref().unwrap();
        return format!(
            "?source <{0}> <{initial}> . ?_r <{rdf_reifies}> <<( ?source <{0}> <{initial}> )>> . ?_r <{ont_ts}> ?_first_ts_v .{verified}",
            prop.predicate
        );
    }

    if let Some(prop) = shape
        .properties
        .iter()
        .find(|p| p.is_required && !p.predicate.is_empty() && validate_iri(&p.predicate).is_ok())
    {
        let safe_name = prop.name.replace(|c: char| !c.is_alphanumeric(), "_");
        return format!(
            "?source <{0}> ?_cf_{safe_name} . ?_r <{rdf_reifies}> <<( ?source <{0}> ?_cf_{safe_name} )>> . ?_r <{ont_ts}> ?_first_ts_v .{verified}",
            prop.predicate
        );
    }

    format!(
        "?source ?_anyP ?_anyT . ?_r <{rdf_reifies}> <<( ?source ?_anyP ?_anyT )>> . ?_r <{ont_ts}> ?_first_ts_v .{verified}"
    )
}

/// The predicates whose links make a record an instance of `shape`: those of the type index rule
/// ([`membership_triples`]), else those [`unindexed_member`] reads. A write that rests on an
/// instance being absent reads these.
pub(crate) fn existence_predicates(shape: &ModelShape) -> Vec<String> {
    let triples = membership_triples(shape);
    if !triples.is_empty() {
        return triples
            .into_iter()
            .map(|(predicate, _)| predicate)
            .collect();
    }
    match shape
        .properties
        .iter()
        .filter(|p| p.initial_value.is_some())
        .find(|p| validate_iri(&p.predicate).is_ok())
    {
        Some(p) => vec![p.predicate.clone()],
        None => structural_predicates(shape)
            .into_iter()
            .map(str::to_string)
            .collect(),
    }
}

/// The declared, valid predicates: what [`unindexed_member`] reads last.
fn structural_predicates(shape: &ModelShape) -> Vec<&str> {
    shape
        .properties
        .iter()
        .filter(|p| !p.predicate.is_empty() && validate_iri(&p.predicate).is_ok())
        .map(|p| p.predicate.as_str())
        .collect()
}

/// The predicates of the links hydration reads for an instance, deduplicated
/// and sorted. Empty means every predicate.
///
/// The instance's `author` and `timestamp` come from the earliest of these
/// links, so [`super::link_author::instance_author_filter`] reads the same set.
pub(super) fn instance_link_predicates(shape: &ModelShape) -> Vec<&str> {
    let unique: std::collections::BTreeSet<&str> = shape
        .properties
        .iter()
        .filter(|p| !p.predicate.is_empty())
        .filter(|p| !(p.is_collection && p.getter.is_some()))
        .map(|p| p.predicate.as_str())
        .collect();
    unique.into_iter().collect()
}

/// The `?predicate` filter hydration reads the shape's links under — a
/// filter, not `VALUES`: see `predicate_in_filter`. On its own for a page
/// the scope index gave, whose plan was never built.
pub(super) fn instance_predicate_filter(shape: &ModelShape) -> String {
    super::utils::predicate_in_filter(&instance_link_predicates(shape))
}

/// Cursor mode for the timestamp order: `HAVING` keeps rows strictly after
/// the cursor's `(first timestamp, id)`, and `?source` breaks timestamp ties
/// so the order is total and pages neither repeat nor skip rows.
fn keyset_suffix(direction: OrderDirection, after: &Option<super::cursor::KeysetCursor>) -> String {
    let (dir, cmp) = match direction {
        OrderDirection::ASC => ("ASC", ">"),
        OrderDirection::DESC => ("DESC", "<"),
    };
    let having = match after {
        None => String::new(),
        Some(c) => {
            let ts = timestamp_literal(&c.ts);
            let id = escape_sparql_string(&c.id);
            format!(
                "\n    HAVING (MIN(?_first_ts_v) {cmp} {ts} || (MIN(?_first_ts_v) = {ts} && STR(?source) {cmp} \"{id}\"))"
            )
        }
    };
    format!("{having}\n    ORDER BY {dir}(?_first_ts) {dir}(?source)")
}

/// Build the SPARQL query (or two-phase plan) that retrieves instance rows.
///
/// Returns an [`InstanceQueryPlan`]:
/// - [`Single`](InstanceQueryPlan::Single) when no pagination is needed.
/// - [`TwoPhase`](InstanceQueryPlan::TwoPhase) when `sparql_pagination` is
///   provided, splitting the work into a lightweight pagination sub-query
///   and a `VALUES`-based property fetch.
pub(super) fn build_instance_sparql(
    shape: &ModelShape,
    query: &ModelQueryInput,
    sparql_pagination: Option<&SparqlPagination>,
    resolver: Option<&dyn ShapeResolver>,
) -> InstanceQueryPlan {
    let (conformance, where_extra) = build_query_patterns(shape, query, resolver);
    let guard = LinkGuard::of(query);
    let selection = selection_of(&conformance, &where_extra);

    let predicate_filter = instance_predicate_filter(shape);

    let pagination_suffix = if let Some(pg) = sparql_pagination {
        let mut suffix = String::new();
        match &pg.sort_key {
            SortKey::Timestamp if pg.keyset.is_some() => {
                suffix.push_str(&keyset_suffix(pg.direction, pg.keyset.as_ref().unwrap()));
            }
            SortKey::Timestamp => match pg.direction {
                OrderDirection::DESC => suffix.push_str("\n    ORDER BY DESC(?_first_ts)"),
                OrderDirection::ASC => suffix.push_str("\n    ORDER BY ASC(?_first_ts)"),
            },
            SortKey::Property(_) => {
                let dir = match pg.direction {
                    OrderDirection::DESC => "DESC",
                    OrderDirection::ASC => "ASC",
                };
                suffix.push_str(&format!(
                    "\n    ORDER BY ASC(IF(BOUND(?_sort_str), 0, 1)) {dir}(?_sort_num) {dir}(?_sort_dt) {dir}(?_sort_str)"
                ));
            }
            SortKey::Projection(_) => {
                let dir = match pg.direction {
                    OrderDirection::DESC => "DESC",
                    OrderDirection::ASC => "ASC",
                };
                // COUNT returns 0 for sources with no matches (not unbound),
                // so no null-guard is needed here.
                suffix.push_str(&format!("\n    ORDER BY {dir}(?_proj_sort)"));
            }
            SortKey::RelationProperty { .. } => {
                let dir = match pg.direction {
                    OrderDirection::DESC => "DESC",
                    OrderDirection::ASC => "ASC",
                };
                // Same nulls-to-end + numeric-first logic as Property.
                suffix.push_str(&format!(
                    "\n    ORDER BY ASC(IF(BOUND(?_rp_str), 0, 1)) {dir}(?_rp_num) {dir}(?_rp_dt) {dir}(?_rp_str)"
                ));
            }
        }
        // Instances that tie on the sort key (created in the same millisecond, equal
        // values) keep one order, so a page never swaps them between queries. With
        // per-anchor grouping a source is one row per anchor, so the anchor breaks
        // the remaining tie.
        suffix.push_str(" ASC(?source)");
        if per_anchor_limit(query).is_some() || level_limits(query).is_some() {
            suffix.push_str(&format!(" ASC(?{ANCHOR_VAR})"));
        }
        if let Some(offset) = pg.offset {
            if offset > 0 {
                suffix.push_str(&format!("\n    OFFSET {offset}"));
            }
        }
        if let Some(limit) = pg.limit {
            suffix.push_str(&format!("\n    LIMIT {limit}"));
        }
        suffix
    } else {
        String::new()
    };

    // Carry the anchor out of the id phase when the executor will slice by it.
    // Grouping by (source, anchor) rather than source alone is deliberate: a
    // node reachable from two anchors is two rows here, because it occupies a
    // place in each of their top-N. Collapsing it would silently cost one
    // anchor a result.
    let (anchor_select, anchor_group) =
        if per_anchor_limit(query).is_some() || level_limits(query).is_some() {
            (format!(" ?{ANCHOR_VAR}"), format!(" ?{ANCHOR_VAR}"))
        } else {
            (String::new(), String::new())
        };

    if let Some(pg) = sparql_pagination {
        let subquery_body = match &pg.sort_key {
            SortKey::Timestamp => {
                // The probe goes first: see `build_timestamp_probe` for why the
                // join planner needs its plain triple ahead of every other pattern.
                let ts_probe = build_timestamp_probe(shape, guard);
                format!(
                    r#"SELECT DISTINCT ?source{anchor_select} (MIN(?_first_ts_v) AS ?_first_ts) WHERE {{
            {ts_probe}
{selection}
        }} GROUP BY ?source{anchor_group}{pagination_suffix}"#
                )
            }
            SortKey::Property(predicate) => {
                // `expression_data` yields the lexical form for a typed literal
                // and the inner `data` for a signed envelope — sorting a
                // `resolveLanguage:"literal"` property must compare on the
                // value, not on the envelope JSON (which would sort by author
                // and timestamp instead). Plain `STR()` would be enough for
                // deterministic literals alone, but not for envelopes, and the
                // ORDER BY sits inside a GROUP BY subquery over an already
                // filtered set, so there is no index to lose here.
                // The xsd:double cast yields the numeric sort key when the
                // value parses as a number, and the xsd:dateTime cast the
                // instant when it parses as a date-time, so numbers sort as
                // numbers and dates by instant (offsets compared), not as text.
                let link = order_key_link(guard, "?source", predicate, "?_sort_raw");
                format!(
                    r#"SELECT DISTINCT ?source{anchor_select} (SAMPLE(?_nv) AS ?_sort_num) (SAMPLE(?_dv) AS ?_sort_dt) (SAMPLE(?_sv) AS ?_sort_str) WHERE {{
{selection}
            OPTIONAL {{ {link} BIND(STR(<ad4m://fn/expression_data>(?_sort_raw)) AS ?_sv) BIND(<http://www.w3.org/2001/XMLSchema#double>(?_sv) AS ?_nv) BIND(<http://www.w3.org/2001/XMLSchema#dateTime>(?_sv) AS ?_dv) }}
        }} GROUP BY ?source{anchor_group}{pagination_suffix}"#
                )
            }
            SortKey::Projection(predicate) => {
                let link = order_key_link(guard, "?source", predicate, "?_proj_t");
                format!(
                    r#"SELECT DISTINCT ?source{anchor_select} (COUNT(DISTINCT ?_proj_t) AS ?_proj_sort) WHERE {{
{selection}
            OPTIONAL {{ {link} }}
        }} GROUP BY ?source{anchor_group}{pagination_suffix}"#
                )
            }
            SortKey::RelationProperty {
                rel_pred,
                prop_pred,
            } => {
                let rel_link = order_key_link(guard, "?source", rel_pred, "?_rp_rel");
                let prop_link = order_key_link(guard, "?_rp_rel", prop_pred, "?_rp_raw");
                format!(
                    r#"SELECT DISTINCT ?source{anchor_select} (SAMPLE(?_rp_num_v) AS ?_rp_num) (SAMPLE(?_rp_dt_v) AS ?_rp_dt) (SAMPLE(?_rp_str_v) AS ?_rp_str) WHERE {{
{selection}
            OPTIONAL {{ {rel_link} OPTIONAL {{ {prop_link} BIND(STR(<ad4m://fn/expression_data>(?_rp_raw)) AS ?_rp_str_v) BIND(<http://www.w3.org/2001/XMLSchema#double>(?_rp_str_v) AS ?_rp_num_v) BIND(<http://www.w3.org/2001/XMLSchema#dateTime>(?_rp_str_v) AS ?_rp_dt_v) }} }}
        }} GROUP BY ?source{anchor_group}{pagination_suffix}"#
                )
            }
        };
        InstanceQueryPlan::TwoPhase {
            pagination_subquery: subquery_body,
            predicate_filter,
        }
    } else {
        match ids_query_of(&conformance, &selection) {
            // A kind with a membership check reads its ids first, then their links: the
            // two-phase plan with no window.
            Some(ids_query) => InstanceQueryPlan::TwoPhase {
                pagination_subquery: ids_query,
                predicate_filter,
            },
            None => {
                let links = hydrated_links(shape, query, &predicate_filter);
                InstanceQueryPlan::Single(format!(
                    r#"SELECT DISTINCT ?source ?predicate ?target ?author ?timestamp WHERE {{
{where_extra}
{links}}}"#
                ))
            }
        }
    }
}

/// The ids a read selects, apart from their links: the membership check and the `where`.
/// `None` when the shape has no membership check, so the links are all that selects.
///
/// Oxigraph orders a join by how many terms each pattern binds, with no statistics. With the
/// membership check, the predicate list and the link patterns in one query it begins from the
/// links of every record that shares a predicate with the kind and joins the ids last: 803 ms
/// for 1,531 tasks, against about 215 ms with the ids found first and their links bound by
/// `VALUES`. A sub-select does not hold the order: Oxigraph plans it as part of the join
/// (about twice as slow as two queries).
///
/// Ordered by id, the order hydration gave an unpaged read. `isIRI`: a literal target the
/// membership check binds is no instance, and its text would read back as the node it names.
fn ids_query_of(conformance: &str, selection: &str) -> Option<String> {
    (!conformance.trim().is_empty())
        .then(|| format!("SELECT DISTINCT ?source WHERE {{\n{selection}\n}} ORDER BY ASC(?source)"))
}

/// The patterns that select instances, in every id query: the membership check, the `where`,
/// and `isIRI`, since a literal target the membership check binds is no instance. The order
/// link of a page is OPTIONAL and cannot make up for it.
fn selection_of(conformance: &str, where_extra: &str) -> String {
    format!("{conformance}\n{where_extra}\nFILTER(isIRI(?source))")
}

/// [`ids_query_of`] for a read's own shape and input.
pub(super) fn ids_query(
    shape: &ModelShape,
    query: &ModelQueryInput,
    resolver: Option<&dyn ShapeResolver>,
) -> Option<String> {
    let (conformance, where_extra) = build_query_patterns(shape, query, resolver);
    ids_query_of(&conformance, &selection_of(&conformance, &where_extra))
}

/// Every instance with its creation time as `?_first_ts`, earliest first: the earliest of the
/// links hydration reads, under its filters, which is the `timestamp` / `createdAt` its row
/// carries. Not the order of [`SortKey::Timestamp`], whose probe reads one conformance link (the
/// flag) and so can be later. A union over several classes orders on this, so every class's
/// creation time is the value its rows carry.
///
/// Over `ids` (the rows of [`ids_query`]) where the read has a membership check, else over the
/// patterns that select.
pub(super) fn created_at_query(
    shape: &ModelShape,
    query: &ModelQueryInput,
    resolver: Option<&dyn ShapeResolver>,
    ids: Option<&[String]>,
) -> String {
    let (conformance, where_extra) = build_query_patterns(shape, query, resolver);
    let selecting = match ids {
        Some(ids) => super::utils::values_or_str_filter("source", ids),
        None => format!("{conformance}\n{where_extra}"),
    };
    let predicate_filter = instance_predicate_filter(shape);
    let links = hydrated_links(shape, query, &predicate_filter);
    format!(
        r#"SELECT DISTINCT ?source (MIN(?timestamp) AS ?_first_ts) WHERE {{
{selecting}
{links}}} GROUP BY ?source ORDER BY ASC(?_first_ts) ASC(?source)"#
    )
}

/// The links the single plan hydrates an instance from, each bound as
/// `?source ?predicate ?target` with its `?author` and `?timestamp`: the
/// shape's predicates (`predicate_filter`), under the read's link status,
/// proof and `local` filters. [`created_at_query`] takes its `MIN` over the
/// same links, so it is the `timestamp` / `createdAt` the hydrated row carries.
fn hydrated_links(shape: &ModelShape, query: &ModelQueryInput, predicate_filter: &str) -> String {
    let local_status = local_status_filter(shape);
    let link_status = link_status_filter(query.link_status.as_ref());
    let proof_valid = proof_valid_filter(query.include_unverified);
    format!(
        r#"{predicate_filter}    ?source ?predicate ?target .
    ?_reifier <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?source ?predicate ?target )>> .
    FILTER(isIRI(?source) && isIRI(?predicate))
    ?_reifier <ad4m://ontology/author> ?author .
    ?_reifier <ad4m://ontology/timestamp> ?timestamp .
{link_status}{proof_valid}{local_status}"#
    )
}

/// The link an order key reads, `subject <predicate> object`, as the pattern
/// inside its `OPTIONAL`: only a link the guard admits supplies the key.
///
/// The guarded form is a sub-`SELECT`. Oxigraph evaluates an `OPTIONAL` over a
/// reifier join, or over `FILTER EXISTS`, row by row with a scan, which made a
/// page ordered by a property take seconds on a few thousand instances
/// (`test_perf_guarded_selection_paginated_query`); the sub-`SELECT` is
/// evaluated once. Plain triple when the guard is open.
fn order_key_link(guard: LinkGuard, subject: &str, predicate: &str, object: &str) -> String {
    let triple = format!("{subject} <{predicate}> {object} .");
    let join = guard.join("?_skr", subject, &format!("<{predicate}>"), object);
    if join.is_empty() {
        triple
    } else {
        format!("{{ SELECT {subject} {object} WHERE {{ {triple}{join} }} }}")
    }
}

/// SPARQL fragment restricting the rows that hydrate an instance to links of
/// one [`LinkStatus`], for every predicate: the `linkStatus` query option
/// (#1046 §7, #1116).
///
/// Each row of the instance query is one link joined through its own reifier,
/// so requiring `?_reifier <ad4m://ontology/status> "Shared"` keeps exactly the
/// Shared links. The pattern is required, not `OPTIONAL`: a link with no status
/// annotation is dropped, the same fail-closed rule as [`local_status_filter`].
/// So a link written by a binary that stored no status is invisible under
/// either value, and an old store can answer "no Shared links" without
/// anything being wrong. Only callers that opt in are affected.
/// The two compose. Under `Shared` a `local: true` property hydrates nothing,
/// because its links are Local by declaration. That is the answer to "this
/// instance as it exists in Shared links".
///
/// It sits next to [`proof_valid_filter`] on the same `?_reifier`, so the two
/// combine per link: a row is kept when its link has the status **and**
/// verified (or the query set `include_unverified`). A Local link that did not
/// verify is withheld under `Some(Local)` unless `include_unverified` is set.
///
/// Scope: this filters the rows that hydrate an instance, in both query plans,
/// including the include and `$` projection sub-queries that hydrate related
/// instances, and the `__links` rows. Everything that matches a bare triple
/// instead, which is what *selects* instances (conformance, `where`, `COUNT`,
/// the two-phase plan's order keys, scopes, projections) and the reverse
/// relations, applies the same status through [`LinkGuard`].
///
/// Empty when no status is requested.
pub(super) fn link_status_filter(status: Option<&LinkStatus>) -> String {
    match status {
        None => String::new(),
        Some(s) => format!("   {}\n", status_is("?_reifier", s)),
    }
}

/// SPARQL fragment withholding rows whose link signature did not verify — the
/// `model_query` default (#1046 §2, #1113).
///
/// Each row of the instance query is one link, joined through its own reifier,
/// and since #1064 the reifier's `proofValid` is computed from the signature on
/// every insert rather than taken from the caller. So requiring it to be
/// `"true"` drops exactly the links whose signature does not verify, and a link
/// with no verdict at all is dropped with them: the triple pattern is required,
/// not `OPTIONAL`, so absence fails closed. That is the same rule the flow
/// engine applies by hand (`proof.valid == Some(true)`), and the reason it
/// matters for hydration in particular is last-write-wins — without it, a later
/// forged link on a scalar property *becomes* the property's value.
///
/// Why the join is sound: the reifier IRI is keyed on author, source,
/// predicate, normalized target and timestamp (`make_reifier_iri` in
/// `sparql_store.rs`), not on the triple alone. Two links asserting the same
/// triple under different authors or timestamps get different reifiers, each
/// with one `author`, one `timestamp` and one `proofValid`. So putting this
/// pattern next to the `author`/`timestamp` reads is not a cross product, and a
/// forged link cannot borrow a genuine sibling's verdict. A reifier holds two
/// verdicts only when the same link expression is ingested twice, and then
/// every projected column is identical. That is also why the cut is "a `true`
/// exists" rather than "no `false` exists": the latter would let a
/// re-ingestion of a genuine link suppress it.
///
/// Scope: this filters the rows that hydrate an instance, in both query plans,
/// and the `__links` rows (`links.rs`). The reads that match a bare triple,
/// which exists as soon as any link asserts it, get the same verdict through
/// [`LinkGuard`]: conformance, pushed `where` (on the author's reifier when an
/// `author` scopes the link), `COUNT` / `totalCount`, the order keys of the
/// two-phase plan's pagination subquery ([`build_timestamp_probe`] on its own
/// reifier), scopes, `$` projections and the reverse relations. A transitive
/// scope or projection is walked one guarded step at a time
/// (`query::guarded_reach`). A typed relation's generated getter gets it in
/// `getters::verify_relation_getter`; a hand-written getter runs as written.
///
/// Empty when the query opts in with `includeUnverified`.
pub(super) fn proof_valid_filter(include_unverified: Option<bool>) -> String {
    if include_unverified.unwrap_or(false) {
        String::new()
    } else {
        format!("   {}\n", proof_is_valid("?_reifier"))
    }
}

/// One annotation of a link's reifier, required to hold `term`: the reifier's
/// `<ad4m://ontology/{name}>` read into a variable and compared in a `FILTER`.
///
/// Not the constant pattern `?r <…/proofValid> true`. Oxigraph plans joins by
/// how many terms each pattern binds and has no statistics, so a pattern with
/// two constants looks as cheap to start from as the query's own ids. It then
/// begins at every verified reifier in the store — every link anyone ever
/// wrote — and joins the ids last. On a space with 1,531 tasks that took a
/// kind's fetch from 191 ms to about 820 ms, and the plan it falls into depends
/// on which other patterns share the query. With the value in a variable the
/// pattern binds only the reifier, so it is joined after the reifier is known.
/// Same rows: the reifier has one value per annotation, and the filter keeps
/// exactly the rows the constant matched.
///
/// The variable is `?_ann_` and the annotation's name and the reifier's, so two guarded
/// reifiers in one query never share it, and no other generated variable (`?_r{prop}`,
/// `?_rcf{prop}`, ...) can be it: a required property called `name_proofValid` has the
/// reifier `?_rname_proofValid`.
pub(super) fn annotation_is(reifier: &str, name: &str, term: &str) -> String {
    let var = format!("?_ann_{name}_{}", reifier.trim_start_matches('?'));
    format!(" {reifier} <ad4m://ontology/{name}> {var} . FILTER({var} = {term})")
}

/// [`annotation_is`] for the link status, a string literal.
pub(super) fn status_is(reifier: &str, status: &LinkStatus) -> String {
    annotation_is(reifier, "status", &format!("\"{}\"", status_str(status)))
}

/// [`annotation_is`] for a verified link: `proofValid` is an `xsd:boolean`.
pub(super) fn proof_is_valid(reifier: &str) -> String {
    annotation_is(reifier, "proofValid", "true")
}

/// Which links a read may use: the query's `linkStatus` (#1116) and
/// `includeUnverified` (#1113), as one value.
///
/// Every read that matches a link goes through this, whether it hydrates an
/// instance or decides which instances match (#1120). The checks always sit on
/// **one** reifier variable: a link passes when *it* has the status and *it*
/// verified. Two clauses over two reifier variables would mean "a Shared link
/// exists and a verified link exists", which a verified Local link and a forged
/// Shared one on the same triple satisfy between them.
///
/// The default (`LinkGuard::default()`) is no status restriction and verified
/// links only. A missing annotation fails closed: both checks are required
/// triples, so a link with no status or no verdict does not pass.
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct LinkGuard<'a> {
    pub(crate) status: Option<&'a LinkStatus>,
    pub(crate) include_unverified: Option<bool>,
}

impl<'a> LinkGuard<'a> {
    /// The guard a query asks for.
    pub(super) fn of(query: &'a ModelQueryInput) -> Self {
        LinkGuard {
            status: query.link_status.as_ref(),
            include_unverified: query.include_unverified,
        }
    }

    /// No restriction at all: any status, unverified links included. The
    /// emitted SPARQL is then what it was before the guard existed.
    #[cfg(test)]
    pub(super) const ANY: LinkGuard<'static> = LinkGuard {
        status: None,
        include_unverified: Some(true),
    };

    /// Whether this guard lets every link through, so nothing is emitted.
    pub(super) fn is_open(&self) -> bool {
        self.status.is_none() && self.include_unverified.unwrap_or(false)
    }

    /// The checks as triple patterns on `reifier`, a variable the caller has
    /// already joined to the link through `rdf:reifies`. Empty when open.
    pub(super) fn on_reifier(&self, reifier: &str) -> String {
        let mut out = String::new();
        if let Some(s) = self.status {
            out.push_str(&status_is(reifier, s));
        }
        if !self.include_unverified.unwrap_or(false) {
            out.push_str(&proof_is_valid(reifier));
        }
        out
    }

    /// Join `reifier` to a link asserting `subject predicate object` and check
    /// it: what the patterns that *select* instances use. `predicate` is a
    /// term, `<iri>` or a variable; `reifier` must be a fresh `?_` variable,
    /// unique in the query. Empty when open.
    ///
    /// A join rather than [`Self::exists`]: Oxigraph evaluates a `FILTER
    /// EXISTS` over a triple term by scanning, which made a guarded page two
    /// orders of magnitude slower (`test_perf_guarded_selection_paginated_query`).
    /// Two passing links over one triple yield the solution twice, so every
    /// consumer of these patterns deduplicates: `COUNT(DISTINCT ?source)`, the
    /// id phase's `GROUP BY ?source`, and the single plan's `SELECT DISTINCT`.
    pub(crate) fn join(
        &self,
        reifier: &str,
        subject: &str,
        predicate: &str,
        object: &str,
    ) -> String {
        if self.is_open() {
            return String::new();
        }
        format!(
            " {reifier} <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
             <<( {subject} {predicate} {object} )>> .{}",
            self.on_reifier(reifier)
        )
    }

    /// [`join`] wrapped so the guarded triple yields at most one row per
    /// binding of the triple's variables, however many reifiers pass the
    /// checks — the `order_key_link` shape (`{ SELECT DISTINCT <vars> WHERE
    /// { triple join } }`). For the definition reads that must not let a
    /// second signer of one triple multiply a result row
    /// (`AbstractIndex::load`, `load_shape`): a join yields one row per
    /// passing reifier, and rows here are consumed without dedupe.
    pub(crate) fn join_once(
        &self,
        reifier: &str,
        subject: &str,
        predicate: &str,
        object: &str,
    ) -> String {
        let triple = format!("{subject} {predicate} {object} .");
        let join = self.join(reifier, subject, predicate, object);
        if join.is_empty() {
            return triple;
        }
        format!(
            "{{ SELECT DISTINCT {} WHERE {{ {triple}{join} }} }}",
            distinct_vars(subject, predicate, object)
        )
    }

    /// For a read that matches the bare triple `subject predicate object`
    /// rather than joining one reifier per row: kept when at least one link
    /// asserting the triple passes both checks on the same reifier.
    /// `FILTER EXISTS` rather than a join, so two passing links over one triple
    /// do not return the subject twice: the reads that hydrate a relation use
    /// it. `predicate` is a term: `<iri>` or a variable. Empty when open.
    ///
    /// The checks on the reifier sit in an inner `FILTER EXISTS`, where
    /// `?_pv` is bound. Side by side in one group, Oxigraph joins them to the
    /// `rdf:reifies` pattern without a key (it does not reorder joins inside
    /// an expression): a Cartesian product that scanned every reifier passing
    /// the checks, for every row. On 76k links that was a full scan per
    /// hydrated relation (`test_perf_exists_guard_binds_the_reifier`).
    pub(super) fn exists(&self, subject: &str, predicate: &str, object: &str) -> String {
        if self.is_open() {
            return String::new();
        }
        format!(
            " FILTER EXISTS {{ ?_pv <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
             <<( {subject} {predicate} {object} )>> . FILTER EXISTS {{{} }} }}",
            self.on_reifier("?_pv")
        )
    }
}

/// The `?var`s among `subject`, `predicate` and `object`, each once, for the
/// `SELECT DISTINCT` of a `join_once` wrapper.
fn distinct_vars(subject: &str, predicate: &str, object: &str) -> String {
    let mut vars = Vec::new();
    for term in [subject, predicate, object] {
        if term.starts_with('?') && !vars.contains(&term) {
            vars.push(term);
        }
    }
    vars.join(" ")
}

/// The [`LinkGuard::join`] for the one read that must admit the verdicts a
/// *display* read shows rather than the ones that count: `valid`,
/// `cantCheck`, `flagged` and a link with no verdict annotation at all —
/// every stored verdict but `invalid:*`, where `proofValid` is not asked.
/// `invalid` stays out: a forged declaration must never act for its victim.
///
/// For `ad4m://local`, where locality fails toward Local: a `true` a peer
/// sent whose judgement is still unresolved declares the property private
/// just as a verified one does — and an `invalid` `true` stays out, or a
/// forged declaration could stop the victim's writes being shared.
///
/// A join, so two shown links over one triple yield the solution twice: the
/// read deduplicates (`SELECT DISTINCT`). Never inside an `OPTIONAL` or a
/// `FILTER NOT EXISTS`, where Oxigraph evaluates it per left row by scanning
/// every reifier in the store.
pub(crate) fn shown_link_join(
    reifier: &str,
    subject: &str,
    predicate: &str,
    object: &str,
) -> String {
    format!(
        " {reifier} <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
         <<( {subject} {predicate} {object} )>> . \
         OPTIONAL {{ {reifier} <ad4m://ontology/linkVerdict> {reifier}_lv . }} \
         FILTER(!BOUND({reifier}_lv) || !STRSTARTS(STR({reifier}_lv), \"invalid:\"))"
    )
}

/// [`LinkGuard::exists`] for an IRI predicate, with the two options passed
/// separately: the reverse relations in `relations.rs`, and a typed relation's
/// generated getter and a relation's `where` (`getters.rs`).
///
/// Empty when no status is requested and `include_unverified` is `Some(true)`.
pub(super) fn verified_link_exists(
    subject: &str,
    predicate: &str,
    object: &str,
    status: Option<&LinkStatus>,
    include_unverified: Option<bool>,
) -> String {
    LinkGuard {
        status,
        include_unverified,
    }
    .exists(subject, &format!("<{predicate}>"), object)
}

/// SPARQL fragment restricting `local: true` properties to `LinkStatus::Local` links.
///
/// A peer can gossip a Shared link on a predicate the class declared local; without
/// this filter, hydration surfaces that foreign link as the local value. A Shared
/// link on a local predicate is foreign or pre-flag legacy data by definition, so it
/// is dropped rather than read.
///
/// A link carrying no status annotation is likewise dropped: `?_status` stays unbound,
/// the equality yields an error, and the row is excluded. Withholding is the safe
/// failure for a privacy-adjacent flag — the opposite default would gossip a value the
/// class declared executor-private.
///
/// Returns an empty string when the shape declares no local properties, leaving the
/// query byte-identical to before.
pub(super) fn local_status_filter(shape: &ModelShape) -> String {
    let preds = local_predicates(shape);
    if preds.is_empty() {
        return String::new();
    }

    format!(
        "    OPTIONAL {{ ?_reifier <ad4m://ontology/status> ?_status . }}\n    FILTER(!(?predicate IN ({})) || ?_status = \"Local\")\n",
        preds.join(", ")
    )
}

/// The `local: true` predicates, as `<iri>` terms, sorted and deduplicated.
pub(super) fn local_predicates(shape: &ModelShape) -> Vec<String> {
    let mut preds: Vec<String> = shape
        .properties
        .iter()
        .filter(|p| p.local && !p.predicate.is_empty())
        .filter_map(|p| validate_iri(&p.predicate).ok())
        .map(|p| format!("<{p}>"))
        .collect();
    preds.sort();
    preds.dedup();
    preds
}

/// Build a COUNT SPARQL query that returns the number of conforming instances.
pub(super) fn build_count_sparql(
    shape: &ModelShape,
    query: &ModelQueryInput,
    resolver: Option<&dyn ShapeResolver>,
) -> Option<String> {
    let (conformance, where_extra) = build_query_patterns(shape, query, resolver);

    if conformance.trim().is_empty() && where_extra.trim().is_empty() {
        return None;
    }

    Some(format!(
        r#"SELECT (COUNT(DISTINCT ?source) AS ?cnt) WHERE {{
{}
}}"#,
        selection_of(&conformance, &where_extra)
    ))
}

/// Check whether **all** where-clause conditions can be pushed into SPARQL.
///
/// Answered by *performing* the compilation and reporting whether it was
/// complete, so this cannot drift from what [`build_query_patterns`] actually
/// emits.
///
/// It used to be a second, hand-maintained judgement about which conditions the
/// emitter could handle, and the two disagreed. A scalar property was declared
/// pushable for any condition, while the emitter additionally required a
/// non-empty, IRI-valid predicate — so a `@Property({ getter })` field, which
/// carries no predicate, was reported pushable and then emitted nothing. The
/// caller skips post-hydration filtering when this returns `true`, so the
/// condition was applied in neither place and the query silently returned
/// unfiltered rows (and `count()` an unfiltered count).
///
/// When this returns `false`, post-hydration Rust-side filtering is required for
/// the remaining conditions, and SPARQL-level pagination must not be pushed.
pub(super) fn all_where_pushable(
    query: &ModelQueryInput,
    shape: &ModelShape,
    resolver: Option<&dyn ShapeResolver>,
) -> bool {
    match query.where_clause {
        None => true,
        Some(ref wc) => compile_where_clause(wc, shape, resolver, LinkGuard::of(query)).complete,
    }
}

/// Build the conformance and where-clause SPARQL pattern strings.
///
/// Returns `(conformance, where_extra)` — two SPARQL fragments that are
/// interpolated into both the instance query and the `COUNT` query.
///
/// **Conformance patterns** ensure only instances of the target model class
/// are matched — see [`class_member`].
///
/// **Where patterns** translate the query's `where` clause into SPARQL
/// `FILTER`/`VALUES` expressions for server-side evaluation.
pub(super) fn build_query_patterns(
    shape: &ModelShape,
    query: &ModelQueryInput,
    resolver: Option<&dyn ShapeResolver>,
) -> (String, String) {
    let mut conformance_patterns = Vec::new();
    let guard = LinkGuard::of(query);

    /// A scope the builder cannot express, as patterns that match nothing.
    ///
    /// Returning empty strings here instead drops the scope *and* the class
    /// conformance appended below it, leaving a query bounded by nothing at
    /// all: every link in the store, of every class. A caller who scoped to a
    /// parent and mistyped its predicate got the whole perspective back.
    ///
    /// Nothing is the honest answer. An id or predicate that cannot be written
    /// as a term cannot match a term, so a scope built on one selects no rows —
    /// the same reading the empty anchor list already has, and the opposite of
    /// the unbounded read this guards against.
    fn matches_nothing() -> (String, String) {
        ("    FILTER(false)".to_string(), String::new())
    }

    // Subject position for a parent id: inline `<id>` when it is a parseable
    // IRI, else a variable bound by the pattern plus a STR() filter — Flux ids
    // like `literal://string:x` exist as NamedNode subjects (never as XSD
    // literals; the write path uses `new_unchecked` for subjects), so STR()
    // matches their IRI text, but they cannot appear inside `<…>`
    // (see `emittable_iri`).
    fn parent_subject(id: &str) -> (String, Option<String>) {
        if emittable_iri(id) {
            (format!("<{id}>"), None)
        } else {
            (
                "?_parentSubj".to_string(),
                Some(format!(
                    "    FILTER(STR(?_parentSubj) = \"{}\")",
                    escape_sparql_string(id)
                )),
            )
        }
    }

    /// A single-edge parent scope test, kept in both its forms: the SPARQL
    /// terms it emits (`subj`, `pred`, `filters`) and the (`id`,
    /// `predicate`) the store counts its edges by — `None` when the scope's
    /// predicate is a variable, so the count is of every edge the parent
    /// holds.
    struct ParentEdge {
        subj: String,
        pred: String,
        filters: Vec<String>,
        id: String,
        predicate: Option<String>,
    }

    // A single-edge parent scope is a per-`?source` test: "`subj` reaches
    // `?source` over `pred` through a link the guard admits". Whether it runs
    // as a join (which binds `?source` to the parent's children) or a
    // `FILTER EXISTS` probe per row the class side already produced is decided
    // below, once `class_member` has said whether it binds `?source` at all —
    // see the comment there.
    let mut parent_edges: Vec<ParentEdge> = Vec::new();

    // Parent filter
    if let Some(ref parent) = query.parent {
        match parent {
            Scope::Raw { id, predicate } => {
                if let (Ok(safe_id), Ok(safe_pred)) = (validate_iri(id), validate_iri(predicate)) {
                    let (subj, filter) = parent_subject(safe_id);
                    parent_edges.push(ParentEdge {
                        subj,
                        pred: format!("<{safe_pred}>"),
                        filters: filter.into_iter().map(|f| f.trim().to_string()).collect(),
                        id: safe_id.to_string(),
                        predicate: Some(safe_pred.to_string()),
                    });
                } else {
                    log::warn!(
                        "Parent scope matches nothing: invalid IRI in id='{}' or predicate='{}'",
                        id,
                        predicate
                    );
                    return matches_nothing();
                }
            }
            Scope::Model { id, field, model } => {
                let safe_id = match validate_iri(id) {
                    Ok(s) => s,
                    Err(_) => {
                        log::warn!("Parent scope matches nothing: invalid IRI in id='{}'", id);
                        return matches_nothing();
                    }
                };
                if let Some(ref f) = field {
                    if let Ok(safe_f) = validate_iri(f) {
                        let (subj, filter) = parent_subject(safe_id);
                        parent_edges.push(ParentEdge {
                            subj,
                            pred: format!("<{safe_f}>"),
                            filters: filter.into_iter().map(|f| f.trim().to_string()).collect(),
                            id: safe_id.to_string(),
                            predicate: Some(safe_f.to_string()),
                        });
                    } else {
                        log::warn!("Parent scope matches nothing: invalid IRI in field='{}'", f);
                        return matches_nothing();
                    }
                } else {
                    let safe_model = escape_sparql_string(model);
                    let hash_model = format!("#{safe_model}");
                    let (subj, filter) = parent_subject(safe_id);
                    let mut filters: Vec<String> =
                        filter.into_iter().map(|f| f.trim().to_string()).collect();
                    filters.push(format!(
                        "FILTER(STRENDS(STR(?_parentPred), \"/{safe_model}\") || STRENDS(STR(?_parentPred), \"{hash_model}\"))",
                    ));
                    parent_edges.push(ParentEdge {
                        subj,
                        pred: "?_parentPred".to_string(),
                        filters,
                        id: safe_id.to_string(),
                        predicate: None,
                    });
                }
            }
            Scope::Traverse {
                ids,
                predicate,
                transitive,
                direction,
                limit_per_anchor: _,
                levels: _,
                max_depth: _,
            } => {
                // An anchor that cannot be written as a term contributes no
                // results; it must not widen the query to everything else.
                let safe_ids: Vec<String> = ids
                    .iter()
                    .filter(|id| validate_iri(id).is_ok())
                    .cloned()
                    .collect();
                if safe_ids.len() != ids.len() {
                    log::warn!(
                        "Traverse scope: {} of {} anchor ids are not valid IRIs and were dropped",
                        ids.len() - safe_ids.len(),
                        ids.len()
                    );
                }

                let anchor = format!("?{ANCHOR_VAR}");
                match predicate {
                    // A containment walk: the executor walked every edge with
                    // its holder check (`query::guarded_reach`) and the rows are
                    // the nodes it reached, whichever anchor reached them.
                    None if *transitive => {
                        let Some(pairs) = &query.walked else {
                            log::warn!(
                                "Traverse scope matches nothing: a containment walk is made \
                                 by the executor before the query is built"
                            );
                            return matches_nothing();
                        };
                        let mut seen = std::collections::HashSet::new();
                        let reached: Vec<String> = pairs
                            .iter()
                            .filter(|(_, node)| seen.insert(node.as_str()))
                            .map(|(_, node)| node.clone())
                            .collect();
                        conformance_patterns.push(format!(
                            "    {}",
                            binding_values_or_str_filter("source", &reached)
                        ));
                        conformance_patterns
                            .extend(not_in_filter("source", &safe_ids).map(|f| format!("    {f}")));
                    }
                    // One containment step: a UNION branch per edge, the
                    // holder check on whichever end holds.
                    None => {
                        let edges = query.containment.clone().unwrap_or_else(has_child_only);
                        let (holder, child) = match direction {
                            ScopeDirection::Out => (anchor.as_str(), "?source"),
                            ScopeDirection::In => ("?source", anchor.as_str()),
                        };
                        conformance_patterns.push(contains_patterns(&edges, holder, child, guard));
                        conformance_patterns.push(format!(
                            "    {}",
                            values_or_str_filter(ANCHOR_VAR, &safe_ids)
                        ));
                    }
                    Some(predicate) => {
                        let safe_pred = match validate_iri(predicate) {
                            Ok(p) => p,
                            Err(_) => {
                                log::warn!(
                                    "Traverse scope matches nothing: invalid IRI in predicate='{}'",
                                    predicate
                                );
                                return matches_nothing();
                            }
                        };

                        // `+` is one-or-more, so a transitive read excludes the anchor
                        // itself — in a tree. In a cycle it does not: `a → b → a` puts
                        // the anchor one-or-more steps from itself, so the path matches
                        // it and the caller gets their own anchor back as its own
                        // descendant. The exclusion the doc promises is stated below
                        // rather than inferred from the path operator.
                        //
                        // A single step is guarded like any other link. A path has no
                        // single link per hop to read a verdict or status from, so
                        // under a guard that restricts links the executor walks it
                        // (`query::guarded_reach`) and this binds the pairs it reached.
                        let path = if *transitive { "+" } else { "" };
                        let (subject, object) = match direction {
                            ScopeDirection::Out => (anchor.as_str(), "?source"),
                            ScopeDirection::In => ("?source", anchor.as_str()),
                        };
                        match (&query.walked, *transitive) {
                            (Some(pairs), true) => conformance_patterns.push(walked_pairs(
                                pairs,
                                &format!("    {subject} <{safe_pred}>+ {object} ."),
                            )),
                            _ => {
                                let guarded = if *transitive {
                                    String::new()
                                } else {
                                    guard.join("?_sr", subject, &format!("<{safe_pred}>"), object)
                                };
                                conformance_patterns.push(format!(
                                    "    {subject} <{safe_pred}>{path} {object} .{guarded}"
                                ));
                            }
                        }
                        // An empty anchor list yields an empty VALUES, which is legal
                        // and answers with nothing — the right answer for "the replies
                        // to none of these", and much better than an unbound `?_anchor`
                        // walking the whole store.
                        conformance_patterns.push(format!(
                            "    {}",
                            values_or_str_filter(ANCHOR_VAR, &safe_ids)
                        ));

                        // A walk excludes the anchors it started from — every one of
                        // them, not just the one a given row came through, so a caller
                        // naming two anchors where one sits below the other gets neither
                        // back. This is what `levels` already does by seeding `seen`
                        // with the roots; the two forms of the same walk should not
                        // disagree about what an anchor is.
                        //
                        // A single step makes no such promise and does not get this
                        // filter: there the scope is "the children of these nodes", and
                        // a node that really is its own child by one link is a fact
                        // about the graph, not an artefact of walking it. The other two
                        // `Scope` forms have never excluded anything either.
                        if *transitive {
                            conformance_patterns.extend(
                                not_in_filter("source", &safe_ids).map(|f| format!("    {f}")),
                            );
                        }
                    }
                }
            }
            // Contained in `id`: one UNION branch per containment edge, each
            // checking its holder class on `id` (see `super::containment`).
            Scope::Contained(ContainedScope { id }) => {
                let Ok(safe_id) = validate_iri(id) else {
                    log::warn!("Parent scope matches nothing: invalid IRI in id='{}'", id);
                    return matches_nothing();
                };
                let edges = query.containment.clone().unwrap_or_else(has_child_only);
                let (subj, filter) = parent_subject(safe_id);
                conformance_patterns.push(contains_patterns(&edges, &subj, "?source", guard));
                conformance_patterns.extend(filter);
            }
        }
    }

    // The scan of an unindexed class is a last resort, and a parent scope has already narrowed
    // `?source` to one node's children, so there it costs more than it excludes.
    let scoped_by_parent = !conformance_patterns.is_empty() || !parent_edges.is_empty();
    let member = member_pattern(
        shape,
        guard,
        "?source",
        !scoped_by_parent,
        resolver.is_none_or(|r| r.has_type_rule(&shape.target_class)),
    );

    // `member_pattern` answers "" when nothing restricts the read (a
    // Container, or a class with no marker and no property worth scanning) —
    // then the parent edge join is what binds `?source` to the parent's
    // children and it must stay a join. When the class side binds `?source`
    // the join's role is only a test, and one cost rule decides it: the join
    // enumerates every edge the parent holds through `pred` (~4 µs each; a
    // root with a million children scans a million rows to select the few
    // that are also members — measured ~4 s against 6 ms for the probe form
    // there), the probe costs ~40 µs per member row, so it stands while the
    // member rows are under a tenth of the parent's edges — the member side
    // is then the smaller enumeration for sure.
    //
    // A class the scope index counts answers its member side exactly: it
    // probes when `members * 10 < edges`, the parent's edge count capped at
    // `10 * members + 1` — the bound that decides it costs at most the probe
    // it enables (~150× faster was the join over a 30-edge parent than the
    // probe of a 10k-member refused class, in `index_measure_tests`; a
    // 200-member class under a 5-edge parent likewise keeps the ~20 µs
    // join). The member test of a class the type index refuses is its
    // direct triples — the case the probe was made for — but its row count
    // is the thing no index answers, so it probes only under a parent the
    // resolver counts past `PROBE_EDGE_LIMIT`. A parent that cannot be
    // counted keeps the probe: the join over an uncountable parent is the
    // read the probe exists to avoid. Everything else — an index-`GRAPH`
    // member of unknown count, an unindexed class's link scan — keeps the
    // join, which the read ran as before. Both keep every consumer's
    // `?source` dedupe sound.
    let member_binds_source = !member.text.trim().is_empty();
    let probe = member_binds_source
        && !parent_edges.is_empty()
        && match resolver.and_then(|r| r.member_count(&shape.target_class)) {
            Some(members) => {
                // The cost rule: the probe is ~40 µs a member row, the join
                // ~4 µs a parent edge — probe while the member side is
                // under a tenth of the edge side. `edge_count` is asked
                // only up to the cap that decides it, so the check costs at
                // most the probe it enables.
                let bound = members.saturating_mul(10);
                parent_edges.iter().all(|edge| {
                    resolver
                        .and_then(|r| {
                            r.edge_count(
                                &edge.id,
                                edge.predicate.as_deref(),
                                bound.saturating_add(1),
                            )
                        })
                        .is_none_or(|edges| bound < edges)
                })
            }
            None => {
                member.direct_triples
                    && parent_edges.iter().all(|edge| {
                        resolver
                            .and_then(|r| {
                                r.edge_count(
                                    &edge.id,
                                    edge.predicate.as_deref(),
                                    PROBE_EDGE_LIMIT + 1,
                                )
                            })
                            .is_none_or(|edges| edges > PROBE_EDGE_LIMIT)
                    })
            }
        };
    if probe {
        conformance_patterns.push(member.text);
        for ParentEdge {
            subj,
            pred,
            filters,
            ..
        } in parent_edges
        {
            let exists = guard.exists(&subj, &pred, "?source");
            let mut test = format!("{subj} {pred} ?source .");
            if !exists.is_empty() {
                test.push_str(&exists);
            }
            for f in filters {
                test.push_str(&format!(" {f}"));
            }
            conformance_patterns.push(format!("    FILTER EXISTS {{ {test} }}"));
        }
    } else {
        for ParentEdge {
            subj,
            pred,
            filters,
            ..
        } in parent_edges
        {
            let guarded = guard.join("?_sr", &subj, &pred, "?source");
            conformance_patterns.push(format!("    {subj} {pred} ?source .{guarded}"));
            conformance_patterns.extend(filters.into_iter().map(|f| format!("    {f}")));
        }
        conformance_patterns.push(member.text);
    }

    // WHERE clause filters that can be pushed to SPARQL.
    let where_patterns = query
        .where_clause
        .as_ref()
        .map(|wc| compile_where_clause(wc, shape, resolver, guard).patterns)
        .unwrap_or_default();

    let conformance = conformance_patterns.join("\n");
    let where_extra = where_patterns.join("\n");

    (conformance, where_extra)
}

/// Bind `?_anchor` and `?source` to exactly the `(anchor, node)` pairs of a
/// guarded walk.
///
/// A seekable `VALUES` when every id is an emittable IRI. Otherwise the ids are
/// matched as strings, and `path` (the unguarded property path) binds the two
/// variables: every guarded pair is also a path pair, so the intersection is
/// exactly the guarded pairs.
fn walked_pairs(pairs: &[(String, String)], path: &str) -> String {
    if pairs
        .iter()
        .all(|(a, s)| emittable_iri(a) && emittable_iri(s))
    {
        let rows = pairs
            .iter()
            .map(|(a, s)| format!("(<{a}> <{s}>)"))
            .collect::<Vec<_>>()
            .join(" ");
        format!("    VALUES (?{ANCHOR_VAR} ?source) {{ {rows} }}")
    } else {
        let rows = pairs
            .iter()
            .map(|(a, s)| {
                format!(
                    "(\"{}\" \"{}\")",
                    escape_sparql_string(a),
                    escape_sparql_string(s)
                )
            })
            .collect::<Vec<_>>()
            .join(" ");
        format!(
            "{path}\n    VALUES (?_walkedA ?_walkedS) {{ {rows} }}\n    FILTER(STR(?{ANCHOR_VAR}) = ?_walkedA && STR(?source) = ?_walkedS)"
        )
    }
}

/// The pattern that says "`subject` is an instance of this class": one triple on the type
/// index (`sparql_store::type_index`), `GRAPH <graph> { subject a <Class> }`.
///
/// The index holds the structural answer (the class's flags and required predicates, from links
/// with a valid proof), so no per-link check and no join over the shape is needed here. The two
/// graphs are the two guards a read can ask for: `linkStatus: shared` reads the `Shared`-evidence
/// graph, every other read the graph of `Shared` and `Local` evidence. A link that did not verify
/// is never evidence, so `includeUnverified` does not change membership: it only lets a read
/// return unverified links as values (see [`LinkGuard`]).
///
/// The index has no rule for a class with no flag and no required property, so such a class keeps
/// a query-time test ([`unindexed_member`]); a class that also declares no predicate restricts
/// nothing. A class IRI that is not an IRI matches nothing.
/// `Container` is classless: no pattern.
pub(super) fn class_member(
    shape: &ModelShape,
    guard: LinkGuard,
    subject: &str,
    allow_scan: bool,
    resolver: Option<&dyn ShapeResolver>,
) -> String {
    member_pattern(
        shape,
        guard,
        subject,
        allow_scan,
        resolver.is_none_or(|r| r.has_type_rule(&shape.target_class)),
    )
    .text
}

/// The member side's pattern, and which side of the parent-scope plan
/// decision it is.
pub(super) struct MemberPattern {
    /// The SPARQL that binds the member variable, or `""` when nothing
    /// restricts the read.
    pub(super) text: String,
    /// `text` is the direct-triple membership test of a class the type index
    /// has no rule for — the member form the parent-scope probe was made for.
    pub(super) direct_triples: bool,
}

pub(super) fn member_pattern(
    shape: &ModelShape,
    guard: LinkGuard,
    subject: &str,
    allow_scan: bool,
    indexed: bool,
) -> MemberPattern {
    let none = || MemberPattern {
        text: String::new(),
        direct_triples: false,
    };
    let direct_triples = |text: String| MemberPattern {
        text,
        direct_triples: true,
    };
    // Container reads any node that holds children: it has no class, so no triple.
    if shape.target_class == super::builtin_classes::CONTAINER_URI {
        return none();
    }
    if membership_triples(shape).is_empty() {
        return MemberPattern {
            text: unindexed_member(shape, guard, subject, allow_scan).unwrap_or_default(),
            direct_triples: false,
        };
    }
    if !indexed {
        let guard = LinkGuard {
            status: guard.status.filter(|s| **s == LinkStatus::Shared),
            include_unverified: Some(false),
        };
        log::debug!(
            "No usable membership rule for {}; testing links directly",
            shape.target_class
        );
        let Some(triples) = crate::perspectives::subject_classes_of::required_triples(shape) else {
            return direct_triples(" FILTER(false)".into());
        };
        let var = subject.replace(|c: char| !c.is_alphanumeric(), "_");
        let mut body = String::new();
        for (i, (p, v)) in triples.iter().enumerate() {
            if !emittable_iri(p) {
                return direct_triples(" FILTER(false)".into());
            }
            let pred = format!("<{p}>");
            let obj = format!("?_member_{var}_{i}");
            let join = guard.join(&format!("?_proof_{var}_{i}"), subject, &pred, &obj);
            body.push_str(&format!(" {subject} {pred} {obj} .{join}"));
            if let Some(value) = v {
                let term = crate::perspectives::sparql_store::target_to_storage_term(value);
                if let oxigraph::model::Term::NamedNode(n) = &term {
                    if !emittable_iri(n.as_str()) {
                        return direct_triples(" FILTER(false)".into());
                    }
                }
                body.push_str(&format!(" FILTER(sameTerm({obj}, {term})) "));
            }
        }
        return direct_triples(body);
    }
    let graph = if guard.status == Some(&LinkStatus::Shared) {
        SHARED_GRAPH
    } else {
        ALL_GRAPH
    };
    MemberPattern {
        text: match validate_iri(&shape.target_class) {
            Ok(class) if emittable_iri(class) => {
                format!("    GRAPH <{graph}> {{ {subject} a <{class}> }}")
            }
            // A class name that is not an absolute IRI is a term of the store all the same (the
            // index writes it unchecked), so it is matched by its text.
            Ok(class) => {
                let var = format!(
                    "?_cls_{}",
                    subject.replace(|c: char| !c.is_alphanumeric(), "_")
                );
                format!(
                    "    GRAPH <{graph}> {{ {subject} a {var} }} FILTER(STR({var}) = \"{}\")",
                    escape_sparql_string(class)
                )
            }
            Err(_) => "    FILTER(false)".to_string(),
        },
        direct_triples: false,
    }
}

/// The membership test of a class the type index has no rule for (no flag, no required
/// property): a link the guard admits gives `subject` the first initial value the class
/// declares, else (with `allow_scan`) holds any predicate it declares. `None` when neither
/// applies, so the read is not restricted.
fn unindexed_member(
    shape: &ModelShape,
    guard: LinkGuard,
    subject: &str,
    allow_scan: bool,
) -> Option<String> {
    let var = subject.replace(|c: char| !c.is_alphanumeric(), "_");
    let reifier = format!("?_rcls_{var}");
    let initial = shape
        .properties
        .iter()
        .filter(|p| validate_iri(&p.predicate).is_ok())
        .find(|p| p.initial_value.is_some());
    // A flag with an initial value is a rule of the index, so this one is no flag.
    if let Some(prop) = initial {
        let predicate = format!("<{}>", prop.predicate);
        let object = format!("?_cls_init_{var}");
        return Some(format!(
            "    {subject} {predicate} {object} .{}",
            guard.join(&reifier, subject, &predicate, &object)
        ));
    }
    let predicates: Vec<String> = structural_predicates(shape)
        .into_iter()
        .map(|predicate| format!("<{predicate}>"))
        .collect();
    if !allow_scan || predicates.is_empty() {
        return None;
    }
    let (p, o) = (format!("?_cls_p_{var}"), format!("?_cls_o_{var}"));
    Some(format!(
        "    {{ SELECT DISTINCT {subject} WHERE {{ {subject} {p} {o} . FILTER({p} IN ({})){} }} }}",
        predicates.join(", "),
        guard.join(&reifier, subject, &p, &o)
    ))
}

/// Whether something marks the instances of `shape`: a required property or an initial value.
pub(super) fn has_marker(shape: &ModelShape) -> bool {
    shape
        .properties
        .iter()
        .filter(|p| validate_iri(&p.predicate).is_ok())
        .any(|p| p.is_required || p.initial_value.is_some())
}

/// The outcome of compiling a where clause into SPARQL patterns.
pub(super) struct CompiledWhere {
    /// Patterns to splice into the query's WHERE block.
    ///
    /// Always sound to apply even when `complete` is false: every pattern is a
    /// conjunctive constraint, so a partial set narrows the candidates without
    /// ever excluding a row the full clause would have kept.
    pub(super) patterns: Vec<String>,
    /// Whether *every* condition in the clause reached `patterns`.
    ///
    /// When false the caller must still filter post-hydration, and must not push
    /// pagination — a `LIMIT` over a partially-filtered set returns the wrong
    /// rows, silently. This flag is the single source of that answer; deriving it
    /// separately from the emission is what let the two disagree.
    pub(super) complete: bool,
    /// Whether a per-link `author` condition was compiled anywhere in the
    /// clause, including a relation quantifier's nested clause (see
    /// [`super::link_author`]).
    ///
    /// Such a condition cannot be re-checked after hydration, so a clause that
    /// sets this and is not `complete` is refused rather than run.
    pub(super) link_author_scoped: bool,
    /// A malformed `author` or `eq` condition, with the reason. The query is
    /// refused with it.
    pub(super) link_author_error: Option<String>,
}

/// `None` when a condition produced no patterns at all.
///
/// Every unhandled match arm in [`compile_leaf_condition`] falls through to this,
/// so "the emitter did not understand this condition" is reported rather than
/// silently dropping the constraint.
fn finish(out: Vec<String>) -> Option<Vec<String>> {
    if out.is_empty() {
        None
    } else {
        Some(out)
    }
}

/// Does this pattern group bind `?source` on its own?
///
/// Only `UNION` branches need to care. SPARQL evaluates each branch
/// independently and joins the result with the surrounding group afterwards, so
/// a branch holding nothing but `FILTER(?source = <x>)` is evaluated with
/// `?source` unbound — the filter errors, the branch yields nothing, and the
/// disjunction quietly loses an arm. Inside the ordinary conjunction that is not
/// a concern, because the instance query's own `?source ?predicate ?target`
/// binds it.
///
/// Deliberately conservative: a false negative only costs pushdown for that
/// query, while a false positive would produce wrong results.
fn binds_source(patterns: &[String]) -> bool {
    patterns.iter().any(|p| {
        let t = p.trim();
        t.starts_with("?source <")
            || t.starts_with("{ ?source <")
            || t.starts_with("VALUES ?source ")
            || t.contains("> ?source .")
    })
}

/// Compile a where clause into SPARQL patterns, reporting whether all of it fit.
///
/// Combinators compile as follows, and each is all-or-nothing for a reason:
///
/// - `AND` — a conjunction, so a partially compiled branch is still sound; the
///   uncompiled parts fall to the post-hydration filter.
/// - `OR` — a disjunction, so partial compilation is **not** sound: emitting only
///   the arms that compiled would exclude rows the missing arm would have
///   matched. Every branch must compile *and* bind `?source`, or the whole `OR`
///   is left to post-hydration.
/// - `NOT` — same reasoning as `OR`; a partial `FILTER NOT EXISTS` excludes rows
///   it should keep. The branch need not bind `?source` itself, because
///   `FILTER NOT EXISTS` is evaluated per solution with outer bindings visible.
pub(super) fn compile_where_clause(
    wc: &BTreeMap<String, WhereCondition>,
    shape: &ModelShape,
    resolver: Option<&dyn ShapeResolver>,
    guard: LinkGuard,
) -> CompiledWhere {
    let mut seq = 0usize;
    let mut la = LinkAuthorState::default();
    let (patterns, complete) =
        compile_where_clause_seq(wc, shape, resolver, guard, &mut seq, &mut la);
    CompiledWhere {
        patterns,
        complete,
        link_author_scoped: la.per_link,
        link_author_error: la.error,
    }
}

/// The recursive body, threading a counter that makes every generated variable
/// name unique across the whole clause.
///
/// Variable names were derived from the property name alone. That is safe while a
/// where clause is a flat map — its keys are unique — but a combinator lets the
/// same property appear more than once, and two leaves on one property then emit
/// `BIND(… AS ?_pw_title_v)` twice into the same group. SPARQL forbids binding a
/// variable already in scope, so such a clause did not return the wrong rows: it
/// failed to parse.
///
/// The counter advances once per leaf, so variables *within* a leaf still share a
/// suffix and correlate as they must.
///
/// `la` collects what [`super::link_author`] needs to know about `author`:
/// whether a per-link one was compiled, and any malformed one. A top-level
/// `author` is side-by-side when this object has a link-backed sibling: it then
/// adds its instance-level filter here and scopes those siblings' links. It
/// never reaches into a sub-clause, and a sub-clause's never reaches out.
fn compile_where_clause_seq(
    wc: &BTreeMap<String, WhereCondition>,
    shape: &ModelShape,
    resolver: Option<&dyn ShapeResolver>,
    guard: LinkGuard,
    seq: &mut usize,
    la: &mut LinkAuthorState,
) -> (Vec<String>, bool) {
    let mut patterns = Vec::new();
    let mut complete = true;

    // Side-by-side: sugar for the bare instance-level `author` plus the same
    // `author` nested under every link-backed sibling. Both halves are pushed,
    // because the per-link half forbids the post-hydration fallback.
    let side_author = side_by_side_author(wc, shape);
    if let Some(author) = side_author {
        la.per_link = true;
        let tag = *seq;
        *seq += 1;
        match instance_author_filter(shape, author, &tag.to_string(), guard) {
            Some(p) => patterns.push(p),
            None => {
                la.fail(
                    "`author` must be a DID, an array of DIDs, `{ not: did | [dids] }` or \
                     `{ contains: text }`"
                        .to_string(),
                );
                complete = false;
            }
        }
    }

    for (prop_name, condition) in wc {
        match prop_name.as_str() {
            "AND" => match condition {
                WhereCondition::SubClauses(branches) => {
                    for branch in branches {
                        let (p, c) =
                            compile_where_clause_seq(branch, shape, resolver, guard, seq, la);
                        patterns.extend(p);
                        complete &= c;
                    }
                }
                _ => complete = false,
            },
            "OR" => match condition {
                WhereCondition::SubClauses(branches) if !branches.is_empty() => {
                    let mut arms = Vec::with_capacity(branches.len());
                    let mut ok = true;
                    // Every arm is compiled even after one fails, so that `la`
                    // hears about a per-link `author` in any of them: that is
                    // what decides whether the declined `OR` may fall back to
                    // post-hydration at all.
                    for branch in branches {
                        let (p, c) =
                            compile_where_clause_seq(branch, shape, resolver, guard, seq, la);
                        if !c || !binds_source(&p) {
                            ok = false;
                            continue;
                        }
                        arms.push(format!("{{\n{}\n    }}", p.join("\n")));
                    }
                    if ok {
                        patterns.push(format!("    {}", arms.join(" UNION ")));
                    } else {
                        complete = false;
                    }
                }
                _ => complete = false,
            },
            "NOT" => match condition.as_not_clause() {
                Some(branch) => {
                    let (p, c) = compile_where_clause_seq(&branch, shape, resolver, guard, seq, la);
                    if c && !p.is_empty() {
                        patterns.push(format!(
                            "    FILTER NOT EXISTS {{\n{}\n    }}",
                            p.join("\n")
                        ));
                    } else {
                        complete = false;
                    }
                }
                None => complete = false,
            },
            // A side-by-side `author` was emitted above and rides on the
            // siblings' reifier joins. A bare one falls through to the leaf
            // compiler, which declines it, so it is matched after hydration.
            "author" if side_author.is_some() => {}
            _ => {
                let scoping: Vec<&WhereCondition> = side_author
                    .filter(|_| side_by_side_scopes(prop_name, condition, shape))
                    .into_iter()
                    .collect();
                match compile_leaf_condition(
                    prop_name.as_str(),
                    condition,
                    shape,
                    resolver,
                    guard,
                    seq,
                    &scoping,
                    la,
                ) {
                    Some(p) => patterns.extend(p),
                    None => complete = false,
                }
            }
        }
    }

    (patterns, complete)
}

/// Compile one `(property, condition)` pair into SPARQL patterns.
///
/// `None` means "not expressible here" — an unknown property, a getter-backed
/// property with no link predicate, a predicate that is not a valid IRI, or a
/// condition shape no arm handles. The caller turns that into
/// `CompiledWhere::complete = false`, which is what routes the condition to the
/// post-hydration filter instead of dropping it.
///
/// The condition's own nested `author` (`{ eq: X, author: A }`) and the
/// `scoping` authors of a side-by-side `author` restrict the link that
/// satisfies the value condition; see [`super::link_author`]. A per-link author
/// sets `la.per_link`, and a malformed one is recorded in `la.error`.
#[allow(clippy::too_many_arguments)] // leaf compile carries the builder state plus the condition inputs
fn compile_leaf_condition(
    prop_name: &str,
    condition: &WhereCondition,
    shape: &ModelShape,
    resolver: Option<&dyn ShapeResolver>,
    guard: LinkGuard,
    seq: &mut usize,
    scoping: &[&WhereCondition],
    la: &mut LinkAuthorState,
) -> Option<Vec<String>> {
    let mut out: Vec<String> = Vec::new();
    // One id per leaf: variables inside a leaf share it, because they are meant
    // to correlate. Variables across leaves never do.
    let leaf_id = *seq;
    *seq += 1;

    // `value` is `None` for `{ author: A }` alone: some link, any value.
    let (value, nested_author) = match split_leaf(condition) {
        Ok(parts) => parts,
        Err(reason) => {
            la.fail(format!("`{prop_name}`: {reason}"));
            return None;
        }
    };
    if nested_author.is_some() && !is_link_leaf(prop_name, shape) {
        la.fail(format!(
            "`{prop_name}` has a nested `author`, but it is not a property stored as a link \
             (a getter property, `timestamp`, `id` or an unknown name), so there is no link \
             whose author could be checked"
        ));
        return None;
    }
    let authors: Vec<&WhereCondition> = nested_author
        .into_iter()
        .chain(scoping.iter().copied())
        .collect();
    if !authors.is_empty() {
        la.per_link = true;
    }

    // What restricts the link behind a triple this leaf emits: its author when
    // an `author` scopes the leaf (see `super::link_author`), and always the
    // query's `guard`, on the same reifier. Empty when neither applies, `None`
    // when an author cannot be rendered, which declines the leaf. `tag` tells
    // apart two triples of one leaf, the arms of a UNION.
    let author_join = |subject: &str, predicate: &str, object: &str, tag: &str| {
        link_author_join(
            &authors,
            subject,
            predicate,
            object,
            &format!("{leaf_id}{tag}"),
            guard,
        )
        .ok()
        .map(|join| join.map(|j| format!("\n{j}")).unwrap_or_default())
    };

    // Past the split, `condition` is the value condition alone.
    let condition: Option<&WhereCondition> = value.as_deref();

    if prop_name == "base" || prop_name == "id" {
        match condition? {
            WhereCondition::String(val) => {
                if emittable_iri(val) {
                    // `VALUES` rather than `FILTER(?source = <val>)`:
                    // it binds `?source` instead of merely testing it,
                    // which is what lets an `id` condition stand alone
                    // inside a `UNION` branch (see `binds_source`), and
                    // it hands Oxigraph a single subject to seek to
                    // rather than a predicate over every candidate.
                    out.push(format!("    VALUES ?source {{ <{val}> }}"));
                } else {
                    out.push(format!(
                        "    FILTER(STR(?source) = \"{}\")",
                        escape_sparql_string(val)
                    ));
                }
            }
            WhereCondition::StringArray(vals) => {
                let valid: Vec<&str> = vals
                    .iter()
                    .filter(|v| emittable_iri(v))
                    .map(|v| v.as_str())
                    .collect();
                if valid.len() == vals.len() {
                    let iris = valid
                        .iter()
                        .map(|v| format!("<{v}>"))
                        .collect::<Vec<_>>()
                        .join(" ");
                    out.push(format!("    VALUES ?source {{ {iris} }}"));
                } else {
                    let ids = vals
                        .iter()
                        .map(|v| format!("\"{}\"", escape_sparql_string(v)))
                        .collect::<Vec<_>>()
                        .join(", ");
                    out.push(format!("    FILTER(STR(?source) IN ({ids}))"));
                }
            }
            _ => {}
        }
        return finish(out);
    }

    // Relation-based where.
    //
    // Every relation is `is_collection` regardless of cardinality — `load_shape`
    // marks them so the pipeline hydrates them all as arrays, and
    // `is_scalar_relation` is what unwraps a `@HasOne` afterwards. So this
    // branch is "the property is a link", not "the property is many-valued", and
    // a quantifier over a to-one relation lands here like any other.
    if let Some(prop) = shape
        .properties
        .iter()
        .find(|p| p.name == prop_name && p.is_collection)
    {
        // Validated once for the whole branch rather than per arm: every arm
        // emits it into a triple pattern, and two of them used to trust it while
        // the property branch below checked. Declining is the sound failure —
        // the condition falls to the post-hydration filter instead of reaching
        // the store as malformed SPARQL. Empty counts as unemittable for the
        // same reason it does in the property branch: a getter-backed relation
        // has no predicate, and `<>` is a relative IRI that matches nothing
        // while reporting the clause pushed.
        if prop.predicate.is_empty() {
            return None;
        }
        let safe_pred = validate_iri(&prop.predicate).ok()?;
        let direction = prop.direction.as_deref().unwrap_or("forward");
        // `{ author: A }` alone: A wrote some link on the relation.
        let Some(condition) = condition else {
            let far = format!("?_ex_{leaf_id}");
            let (subject, object) = if direction == "reverse" {
                (far.as_str(), "?source")
            } else {
                ("?source", far.as_str())
            };
            let join = author_join(subject, safe_pred, object, "")?;
            out.push(format!("    {subject} <{safe_pred}> {object} .{join}"));
            return finish(out);
        };
        match condition {
            WhereCondition::String(val) => {
                if emittable_iri(val) {
                    if direction == "reverse" {
                        let join = author_join(&format!("<{val}>"), safe_pred, "?source", "")?;
                        out.push(format!("    <{val}> <{safe_pred}> ?source .{join}"));
                    } else {
                        let join = author_join("?source", safe_pred, &format!("<{val}>"), "")?;
                        out.push(format!("    ?source <{safe_pred}> <{val}> .{join}"));
                    }
                } else {
                    let safe_name = format!(
                        "{}_{leaf_id}",
                        prop_name.replace(|c: char| !c.is_alphanumeric(), "_")
                    );
                    let escaped = escape_sparql_string(val);
                    if direction == "reverse" {
                        let join =
                            author_join(&format!("?_rv_{safe_name}"), safe_pred, "?source", "")?;
                        out.push(format!(
                            "    ?_rv_{safe_name} <{safe_pred}> ?source . FILTER(STR(?_rv_{safe_name}) = \"{escaped}\"){join}"
                        ));
                    } else {
                        let join =
                            author_join("?source", safe_pred, &format!("?_ft_{safe_name}"), "")?;
                        out.push(format!(
                            "    ?source <{safe_pred}> ?_ft_{safe_name} . FILTER(STR(?_ft_{safe_name}) = \"{escaped}\"){join}"
                        ));
                    }
                }
            }
            WhereCondition::StringArray(vals) => {
                let safe_name = format!(
                    "{}_{leaf_id}",
                    prop_name.replace(|c: char| !c.is_alphanumeric(), "_")
                );
                let all_valid = vals.iter().all(|v| emittable_iri(v));
                // Every form below binds `?_rv_`/`?_ft_` as the far end of the
                // link, so one join covers them.
                let join = if direction == "reverse" {
                    author_join(&format!("?_rv_{safe_name}"), safe_pred, "?source", "")?
                } else {
                    author_join("?source", safe_pred, &format!("?_ft_{safe_name}"), "")?
                };
                if all_valid {
                    let iris = vals
                        .iter()
                        .map(|v| format!("<{v}>"))
                        .collect::<Vec<_>>()
                        .join(" ");
                    if direction == "reverse" {
                        out.push(format!(
                            "    VALUES ?_rv_{safe_name} {{ {iris} }}\n    ?_rv_{safe_name} <{safe_pred}> ?source .{join}"
                        ));
                    } else {
                        out.push(format!(
                            "    VALUES ?_ft_{safe_name} {{ {iris} }}\n    ?source <{safe_pred}> ?_ft_{safe_name} .{join}"
                        ));
                    }
                } else {
                    let str_list = vals
                        .iter()
                        .map(|v| format!("\"{}\"", escape_sparql_string(v)))
                        .collect::<Vec<_>>()
                        .join(", ");
                    if direction == "reverse" {
                        out.push(format!(
                            "    ?_rv_{safe_name} <{safe_pred}> ?source . FILTER(STR(?_rv_{safe_name}) IN ({str_list})){join}"
                        ));
                    } else {
                        out.push(format!(
                            "    ?source <{safe_pred}> ?_ft_{safe_name} . FILTER(STR(?_ft_{safe_name}) IN ({str_list})){join}"
                        ));
                    }
                }
            }
            WhereCondition::Ops(ops) if ops.some.is_some() || ops.none.is_some() => {
                // Every decline below ends the same way for the caller: the
                // clause is incomplete, the post-hydration filter rejects every
                // row, and the query returns nothing. That is the sound answer
                // but an opaque one, so each reason says itself here — once per
                // compile, where the reason is known, rather than once per row
                // in `matches_ops`, where it is not.
                //
                // A quantifier compiles to an EXISTS group and nothing else, so
                // any operator sitting beside it would be dropped on the way
                // out — and the post-hydration layer, which fails closed on a
                // quantifier, would not catch it either. Decline instead.
                if ops.not.is_some()
                    || ops.contains.is_some()
                    || ops.between.is_some()
                    || ops.lt.is_some()
                    || ops.lte.is_some()
                    || ops.gt.is_some()
                    || ops.gte.is_some()
                {
                    log::warn!(
                        "where: `{prop_name}` combines a relation quantifier with another \
                         operator. A quantifier compiles to an EXISTS group that carries \
                         nothing else, so the pair cannot be answered together. The query \
                         will return no rows."
                    );
                    return None;
                }
                let (inner, negate) = match (&ops.some, &ops.none) {
                    (Some(inner), None) => (inner, false),
                    (None, Some(inner)) => (inner, true),
                    // Both at once has no single sensible reading, and
                    // guessing one would be worse than declining.
                    _ => {
                        log::warn!(
                            "where: `{prop_name}` sets both `some` and `none`, which has no \
                             single reading. The query will return no rows."
                        );
                        return None;
                    }
                };
                let quantified = compile_relation_quantifier(
                    shape, prop, safe_pred, inner, negate, resolver, guard, leaf_id, &authors, la,
                )?;
                out.push(quantified);
            }
            _ => {}
        }
        return finish(out);
    }

    // Property-based where
    if let Some(prop) = shape
        .properties
        .iter()
        .find(|p| p.name == prop_name && !p.is_collection && !p.predicate.is_empty())
    {
        if validate_iri(&prop.predicate).is_err() {
            return None;
        }
        let safe_name = format!(
            "{}_{leaf_id}",
            prop_name.replace(|c: char| !c.is_alphanumeric(), "_")
        );
        let is_literal_prop = prop.is_deterministic_literal();
        // `{ author: A }` alone: A wrote some link on the property.
        let Some(condition) = condition else {
            let var = format!("?_pw_{safe_name}");
            out.push(format!(
                "    ?source <{}> {var} .{}",
                prop.predicate,
                author_join("?source", &prop.predicate, &var, "")?
            ));
            return finish(out);
        };
        match condition {
            WhereCondition::String(val) => {
                if is_literal_prop {
                    // Match the typed-literal storage form directly so
                    // Oxigraph's POS index handles the lookup.  When
                    // the value is itself a valid absolute IRI we keep
                    // a UNION fallback so constructor-seeded raw URIs
                    // on literal-resolveLanguage properties still
                    // resolve.
                    let escaped = escape_sparql_string(val);
                    let typed = format!("\"{escaped}\"^^<{XSD_STRING}>");
                    let join = author_join("?source", &prop.predicate, &typed, "")?;
                    if looks_like_absolute_iri(val) {
                        let iri_join =
                            author_join("?source", &prop.predicate, &format!("<{val}>"), "b")?;
                        out.push(format!(
                                    "    {{ ?source <{0}> {typed} .{join} }} UNION {{ ?source <{0}> <{val}> .{iri_join} }}",
                                    prop.predicate
                                ));
                    } else {
                        out.push(format!("    ?source <{}> {typed} .{join}", prop.predicate));
                    }
                } else {
                    // Expression-resolved storage (signed literal envelope
                    // or custom resolveLanguage): the stored term is the
                    // envelope/expression, never a NamedNode equal to
                    // `val`. Unwrap with `fn/expression_data` and compare on
                    // the decoded value. (Emitting `<val>` here would also
                    // be an invalid relative IRI for non-absolute values.)
                    let var = format!("?_pw_{safe_name}");
                    let escaped = escape_sparql_string(val);
                    out.push(format!(
                        "    ?source <{}> {var} .{}",
                        prop.predicate,
                        author_join("?source", &prop.predicate, &var, "")?
                    ));
                    out.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>({var}) = \"{escaped}\")"
                    ));
                }
            }
            WhereCondition::Number(n) => {
                if is_literal_prop {
                    if let Some(typed) = typed_number_literal(*n) {
                        let join = author_join("?source", &prop.predicate, &typed, "")?;
                        out.push(format!("    ?source <{}> {typed} .{join}", prop.predicate));
                    } else {
                        out.push("    FILTER(false)".to_string());
                    }
                } else {
                    let var = format!("?_pw_{safe_name}");
                    out.push(format!(
                        "    ?source <{}> {var} .{}",
                        prop.predicate,
                        author_join("?source", &prop.predicate, &var, "")?
                    ));
                    out.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>({var}) = \"{n}\")"
                    ));
                }
            }
            WhereCondition::Bool(b) => {
                if is_literal_prop {
                    let typed = format!("\"{b}\"^^<{XSD_BOOLEAN}>");
                    let join = author_join("?source", &prop.predicate, &typed, "")?;
                    out.push(format!("    ?source <{}> {typed} .{join}", prop.predicate));
                } else {
                    let var = format!("?_pw_{safe_name}");
                    out.push(format!(
                        "    ?source <{}> {var} .{}",
                        prop.predicate,
                        author_join("?source", &prop.predicate, &var, "")?
                    ));
                    out.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>({var}) = \"{b}\")"
                    ));
                }
            }
            WhereCondition::StringArray(vals) => {
                if is_literal_prop {
                    let mut items: Vec<String> = Vec::with_capacity(vals.len() * 2);
                    for v in vals {
                        let escaped = escape_sparql_string(v);
                        items.push(format!("\"{escaped}\"^^<{XSD_STRING}>"));
                        if looks_like_absolute_iri(v) {
                            items.push(format!("<{v}>"));
                        }
                    }
                    let iv_var = format!("?_iv_{safe_name}");
                    out.push(format!("    VALUES {iv_var} {{ {} }}", items.join(" ")));
                    out.push(format!(
                        "    ?source <{}> {iv_var} .{}",
                        prop.predicate,
                        author_join("?source", &prop.predicate, &iv_var, "")?
                    ));
                } else {
                    let values_list = vals
                        .iter()
                        .map(|v| format!("\"{}\"", escape_sparql_string(v)))
                        .collect::<Vec<_>>()
                        .join(", ");
                    let var = format!("?_pw_{safe_name}");
                    out.push(format!(
                        "    ?source <{}> {var} .{}",
                        prop.predicate,
                        author_join("?source", &prop.predicate, &var, "")?
                    ));
                    out.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>({var}) IN ({values_list}))"
                    ));
                }
            }
            WhereCondition::NumberArray(vals) => {
                if is_literal_prop {
                    let items: Vec<String> = vals
                        .iter()
                        .filter_map(|n| typed_number_literal(*n))
                        .collect();
                    if items.is_empty() {
                        out.push("    FILTER(false)".to_string());
                    } else {
                        let iv_var = format!("?_iv_{safe_name}");
                        out.push(format!("    VALUES {iv_var} {{ {} }}", items.join(" ")));
                        out.push(format!(
                            "    ?source <{}> {iv_var} .{}",
                            prop.predicate,
                            author_join("?source", &prop.predicate, &iv_var, "")?
                        ));
                    }
                } else {
                    let values_list = vals
                        .iter()
                        .map(|n| format!("\"{n}\""))
                        .collect::<Vec<_>>()
                        .join(", ");
                    let var = format!("?_pw_{safe_name}");
                    out.push(format!(
                        "    ?source <{}> {var} .{}",
                        prop.predicate,
                        author_join("?source", &prop.predicate, &var, "")?
                    ));
                    out.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>({var}) IN ({values_list}))"
                    ));
                }
            }
            WhereCondition::Ops(ops) => {
                let var = format!("?_pw_{safe_name}");
                let val_var = format!("?_pw_{safe_name}_v");
                out.push(format!(
                    "    ?source <{}> {var} .{}",
                    prop.predicate,
                    author_join("?source", &prop.predicate, &var, "")?
                ));
                // Compare on the lexical string rather than on a typed
                // literal term: Oxigraph treats a simple literal and an
                // `xsd:string` literal as distinct terms, so `?v != "x"^^xsd:string`
                // silently fails to match values stored either way.
                //
                // Deterministic literals expose their value via `STR()`
                // directly; envelope / custom-language values need
                // `expression_data` first to reach the inner `data`.
                let val_src = if is_literal_prop {
                    var.clone()
                } else {
                    format!("<ad4m://fn/expression_data>({var})")
                };
                out.push(format!("    BIND(STR({val_src}) AS {val_var})"));

                let mut filters = Vec::new();
                // A requested operator that produces no filter must not leave the
                // condition looking compiled. The triple pattern and BIND above are
                // already in `out`, so `finish` would return `Some` and the caller
                // would skip post-hydration filtering — silently dropping the
                // constraint. Today both layers ignore the same shapes, so no rows
                // differ; they agree by coincidence rather than by construction, and
                // this PR's whole point is that pushability follows the emission.
                let mut unhandled = false;

                if let Some(ref not_val) = ops.not {
                    match not_val {
                        Value::String(s) => {
                            filters.push(format!("{val_var} != \"{}\"", escape_sparql_string(s)));
                        }
                        Value::Number(n) => {
                            let n_f64 = n.as_f64().unwrap_or(0.0);
                            let n_str = if n_f64.fract() == 0.0 {
                                format!("{}", n_f64 as i64)
                            } else {
                                format!("{n_f64}")
                            };
                            filters.push(format!("{val_var} != \"{n_str}\""));
                        }
                        Value::Bool(b) => {
                            filters.push(format!("{val_var} != \"{b}\""));
                        }
                        Value::Array(arr) => {
                            let items: Vec<String> = arr
                                .iter()
                                .filter_map(|item| match item {
                                    Value::String(s) => {
                                        Some(format!("\"{}\"", escape_sparql_string(s)))
                                    }
                                    Value::Number(n) => {
                                        let f = n.as_f64().unwrap_or(0.0);
                                        let s = if f.fract() == 0.0 {
                                            format!("{}", f as i64)
                                        } else {
                                            format!("{f}")
                                        };
                                        Some(format!("\"{s}\""))
                                    }
                                    _ => None,
                                })
                                .collect();
                            if items.is_empty() {
                                // Either an empty array or one holding only shapes
                                // this cannot render.
                                unhandled = true;
                            } else {
                                filters.push(format!("{val_var} NOT IN ({})", items.join(", ")));
                            }
                        }
                        _ => unhandled = true,
                    }
                }

                let has_numeric = ops.gt.is_some()
                    || ops.gte.is_some()
                    || ops.lt.is_some()
                    || ops.lte.is_some()
                    || ops.between.is_some();

                if has_numeric {
                    let num_var = format!("?_pw_{safe_name}_num");
                    out.push(format!("    BIND(<{XSD_DOUBLE}>({val_var}) AS {num_var})"));
                    if let Some(gt) = ops.gt {
                        filters.push(format!("{num_var} > {gt}"));
                    }
                    if let Some(gte) = ops.gte {
                        filters.push(format!("{num_var} >= {gte}"));
                    }
                    if let Some(lt) = ops.lt {
                        filters.push(format!("{num_var} < {lt}"));
                    }
                    if let Some(lte) = ops.lte {
                        filters.push(format!("{num_var} <= {lte}"));
                    }
                    if let Some((lo, hi)) = ops.between {
                        filters.push(format!("{num_var} >= {lo} && {num_var} <= {hi}"));
                    }
                }

                if let Some(ref contains_val) = ops.contains {
                    let needle = match contains_val {
                        Value::String(s) => s.clone(),
                        other => other.to_string(),
                    };
                    filters.push(format!(
                        "CONTAINS(LCASE({val_var}), LCASE(\"{}\"))",
                        escape_sparql_string(&needle)
                    ));
                }

                // No filters at all means either an empty `{}` — no operator was
                // requested, so this constrains nothing and should not narrow to
                // "the property exists" — or every requested one was unrenderable.
                if filters.is_empty() || unhandled {
                    return None;
                }
                out.push(format!("    FILTER({})", filters.join(" && ")));
            }
            // SubClauses/SubClause are OR/AND/NOT combinators evaluated
            // Rust-side; the outer loop skips them before reaching here.
            WhereCondition::SubClauses(_) | WhereCondition::SubClause(_) => {}
        }
        return finish(out);
    }

    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::perspectives::model_query::test_helpers::{flag, prop, shape};

    fn make_pg(sort_key: SortKey, direction: OrderDirection) -> SparqlPagination {
        SparqlPagination {
            sort_key,
            direction,
            offset: None,
            limit: Some(10),
            keyset: None,
        }
    }

    fn pagination_subquery(shape: &ModelShape, pg: &SparqlPagination) -> String {
        match build_instance_sparql(shape, &ModelQueryInput::default(), Some(pg), None) {
            InstanceQueryPlan::TwoPhase {
                pagination_subquery,
                ..
            } => pagination_subquery,
            InstanceQueryPlan::Single(_) => panic!("Expected TwoPhase query plan, got Single"),
        }
    }

    #[test]
    fn test_pagination_subquery_projection_sort_contains_count_distinct() {
        let s = shape(
            "Post",
            vec![
                flag("type", "test://type", "test://post"),
                prop("title", "test://title"),
            ],
        );
        let pg = make_pg(
            SortKey::Projection("test://has-like".to_string()),
            OrderDirection::DESC,
        );
        let sparql = pagination_subquery(&s, &pg);

        assert!(
            sparql.contains("COUNT(DISTINCT ?_proj_t)"),
            "should emit COUNT(DISTINCT) for projection sort: {sparql}"
        );
        assert!(
            sparql.contains("?_proj_sort"),
            "should project ?_proj_sort: {sparql}"
        );
        assert!(
            sparql.contains(
                "OPTIONAL { { SELECT ?source ?_proj_t WHERE { ?source <test://has-like> ?_proj_t ."
            ),
            "should join via predicate OPTIONAL, guarded in a sub-SELECT: {sparql}"
        );
        assert!(
            sparql.contains("GROUP BY ?source"),
            "should use GROUP BY for count aggregate: {sparql}"
        );
        assert!(
            sparql.contains("DESC(?_proj_sort)"),
            "ORDER BY should use DESC: {sparql}"
        );
    }

    /// Instances that tie on the sort key must keep one order across queries,
    /// or a page can swap or repeat them.
    #[test]
    fn test_pagination_orders_ties_by_source() {
        let s = shape("Post", vec![flag("type", "test://type", "test://post")]);
        for (key, dir) in [
            (SortKey::Timestamp, OrderDirection::ASC),
            (SortKey::Timestamp, OrderDirection::DESC),
            (
                SortKey::Projection("test://has-like".to_string()),
                OrderDirection::DESC,
            ),
        ] {
            let sparql = pagination_subquery(&s, &make_pg(key, dir));
            let order = &sparql[sparql.find("ORDER BY").expect("ORDER BY")..];
            let order = order.lines().next().unwrap();
            assert!(
                order.ends_with(" ASC(?source)"),
                "tie-breaker last: {order}"
            );
        }
    }

    #[test]
    fn test_pagination_subquery_projection_sort_asc() {
        let s = shape("Post", vec![flag("type", "test://type", "test://post")]);
        let pg = make_pg(
            SortKey::Projection("test://has-comment".to_string()),
            OrderDirection::ASC,
        );
        let sparql = pagination_subquery(&s, &pg);
        assert!(
            sparql.contains("ASC(?_proj_sort)"),
            "ORDER BY should use ASC: {sparql}"
        );
    }

    #[test]
    fn test_pagination_subquery_relation_property_sort_contains_double_optional() {
        let s = shape(
            "Post",
            vec![
                flag("type", "test://type", "test://post"),
                prop("title", "test://title"),
            ],
        );
        let pg = make_pg(
            SortKey::RelationProperty {
                rel_pred: "test://has-location".to_string(),
                prop_pred: "test://location-name".to_string(),
            },
            OrderDirection::ASC,
        );
        let sparql = pagination_subquery(&s, &pg);

        assert!(
            sparql.contains("?source <test://has-location> ?_rp_rel"),
            "outer OPTIONAL should join via relation predicate: {sparql}"
        );
        assert!(
            sparql.contains("?_rp_rel <test://location-name> ?_rp_raw"),
            "inner OPTIONAL should join via property predicate: {sparql}"
        );
        assert!(
            sparql.contains("SAMPLE(?_rp_num_v)") && sparql.contains("SAMPLE(?_rp_str_v)"),
            "should project SAMPLE of numeric and string sort columns: {sparql}"
        );
        assert!(
            sparql.contains("ASC(IF(BOUND(?_rp_str), 0, 1))"),
            "ORDER BY should push nulls to end: {sparql}"
        );
        assert!(
            sparql.contains("GROUP BY ?source"),
            "should use GROUP BY: {sparql}"
        );
    }

    #[test]
    fn test_pagination_subquery_relation_property_sort_desc() {
        let s = shape("Post", vec![flag("type", "test://type", "test://post")]);
        let pg = make_pg(
            SortKey::RelationProperty {
                rel_pred: "test://has-location".to_string(),
                prop_pred: "test://location-name".to_string(),
            },
            OrderDirection::DESC,
        );
        let sparql = pagination_subquery(&s, &pg);
        assert!(
            sparql.contains("DESC(?_rp_num)") && sparql.contains("DESC(?_rp_str)"),
            "ORDER BY should use DESC: {sparql}"
        );
    }

    /// Same defect in the pagination timestamp probe: a non-IRI flag initial
    /// must make the probe fall through to a variable-based pattern instead
    /// of emitting `<true>` inside the reified triple.
    #[test]
    fn timestamp_probe_skips_flag_with_non_iri_initial() {
        let s = shape("Todo", vec![flag("done", "todo://done", "true")]);
        let probe = build_timestamp_probe(&s, LinkGuard::ANY);
        assert!(
            !probe.contains("<true>"),
            "must not inline a non-IRI initial: {probe}"
        );
        assert!(
            probe.contains("?_cf_done"),
            "falls through to the required-property probe: {probe}"
        );
        // A parseable initial keeps the targeted reified form.
        let s = shape("Todo", vec![flag("done", "todo://done", "todo://yes")]);
        let probe = build_timestamp_probe(&s, LinkGuard::ANY);
        assert!(
            probe.contains("<todo://yes>"),
            "a parseable initial stays targeted: {probe}"
        );
    }
}

#[cfg(test)]
mod where_compiler_tests {
    use super::*;
    use crate::perspectives::model_query::test_helpers::{prop, relation, shape};

    fn wc(pairs: Vec<(&str, WhereCondition)>) -> BTreeMap<String, WhereCondition> {
        pairs.into_iter().map(|(k, v)| (k.to_string(), v)).collect()
    }

    fn branch(pairs: Vec<(&str, WhereCondition)>) -> BTreeMap<String, WhereCondition> {
        wc(pairs)
    }

    fn test_shape() -> ModelShape {
        shape(
            "Post",
            vec![
                prop("title", "we://title"),
                prop("body", "we://body"),
                relation("signals", "we://signal"),
            ],
        )
    }

    /// A property defined by a getter carries no link predicate.
    fn getter_shape() -> ModelShape {
        let mut p = prop("computed", "");
        p.getter = Some("SELECT ?target WHERE { <Base> ?p ?target }".to_string());
        shape("Post", vec![prop("title", "we://title"), p])
    }

    // ---- the divergence this refactor closes -----------------------------

    #[test]
    fn test_getter_property_condition_is_not_pushable() {
        // Regression: `all_where_pushable` reported *any* condition on a scalar
        // property pushable, while the emitter additionally required a
        // non-empty, IRI-valid predicate. A getter-backed property has neither,
        // so the condition reached SPARQL from neither side and the caller —
        // seeing "pushable" — skipped post-hydration filtering too. The query
        // silently returned unfiltered rows.
        let s = getter_shape();
        let clause = wc(vec![(
            "computed",
            WhereCondition::String("anything".to_string()),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.patterns.is_empty(), "nothing can be emitted");
        assert!(
            !compiled.complete,
            "so the clause must be reported incomplete, sending it to the \
             post-hydration filter instead of being dropped",
        );
    }

    #[test]
    fn test_unknown_property_is_not_pushable() {
        let s = test_shape();
        let clause = wc(vec![("nope", WhereCondition::String("x".to_string()))]);
        assert!(!compile_where_clause(&clause, &s, None, LinkGuard::ANY).complete);
    }

    #[test]
    fn test_pushability_is_derived_from_emission() {
        // The property that makes the two impossible to desynchronise: a clause
        // is complete exactly when compiling it produced patterns for every key.
        let s = test_shape();
        let clause = wc(vec![
            ("title", WhereCondition::String("hello".to_string())),
            ("nope", WhereCondition::String("x".to_string())),
        ]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(!compiled.patterns.is_empty(), "the known key still pushes");
        assert!(!compiled.complete, "but the clause is not fully covered");
    }

    // ---- OR -> UNION -----------------------------------------------------

    #[test]
    fn test_or_compiles_to_union() {
        let s = test_shape();
        let clause = wc(vec![(
            "OR",
            WhereCondition::SubClauses(vec![
                branch(vec![("title", WhereCondition::String("a".to_string()))]),
                branch(vec![("body", WhereCondition::String("b".to_string()))]),
            ]),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.complete);
        let sparql = compiled.patterns.join("\n");
        assert!(sparql.contains("UNION"), "expected a UNION: {sparql}");
        assert!(sparql.contains("we://title"), "{sparql}");
        assert!(sparql.contains("we://body"), "{sparql}");
    }

    #[test]
    fn test_or_is_all_or_nothing() {
        // Emitting only the arms that compiled would exclude rows the missing
        // arm would have matched — unlike a conjunction, a partial disjunction
        // is not a sound narrowing.
        let s = test_shape();
        let clause = wc(vec![(
            "OR",
            WhereCondition::SubClauses(vec![
                branch(vec![("title", WhereCondition::String("a".to_string()))]),
                branch(vec![("nope", WhereCondition::String("b".to_string()))]),
            ]),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(
            compiled.patterns.is_empty(),
            "no half-disjunction is emitted"
        );
        assert!(!compiled.complete);
    }

    #[test]
    fn test_or_over_id_binds_source() {
        // `id` emits VALUES rather than a bare FILTER precisely so it can stand
        // alone inside a UNION branch, where `?source` is otherwise unbound.
        let s = test_shape();
        let clause = wc(vec![(
            "OR",
            WhereCondition::SubClauses(vec![
                branch(vec![(
                    "id",
                    WhereCondition::String("we://post/1".to_string()),
                )]),
                branch(vec![(
                    "id",
                    WhereCondition::String("we://post/2".to_string()),
                )]),
            ]),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.complete, "an id disjunction must push down");
        let sparql = compiled.patterns.join("\n");
        assert!(sparql.contains("VALUES ?source"), "{sparql}");
        assert!(!sparql.contains("FILTER(?source ="), "{sparql}");
    }

    #[test]
    fn test_or_refuses_a_branch_that_cannot_bind_source() {
        // A non-IRI id compiles to `FILTER(STR(?source) = …)`, which tests
        // `?source` without binding it. Sound in the main conjunction, useless
        // in a UNION arm — so the disjunction falls back rather than silently
        // losing that arm.
        //
        // Note `literal:string:x` does NOT exercise this: it parses as a valid
        // absolute IRI (scheme `literal`) and so takes the VALUES branch. The
        // value here has a space in it, which no IRI may.
        let s = test_shape();
        let clause = wc(vec![(
            "OR",
            WhereCondition::SubClauses(vec![
                branch(vec![(
                    "id",
                    WhereCondition::String("not an iri".to_string()),
                )]),
                branch(vec![("title", WhereCondition::String("a".to_string()))]),
            ]),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);
        assert!(!compiled.complete);
        assert!(compiled.patterns.is_empty());
    }

    // ---- NOT -> FILTER NOT EXISTS ----------------------------------------

    #[test]
    fn test_not_compiles_to_filter_not_exists() {
        let s = test_shape();
        let clause = wc(vec![(
            "NOT",
            WhereCondition::SubClause(branch(vec![(
                "title",
                WhereCondition::String("draft".to_string()),
            )])),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.complete);
        let sparql = compiled.patterns.join("\n");
        assert!(sparql.contains("FILTER NOT EXISTS"), "{sparql}");
        assert!(sparql.contains("we://title"), "{sparql}");
    }

    #[test]
    fn test_not_branch_need_not_bind_source() {
        // FILTER NOT EXISTS is evaluated per solution with the outer bindings
        // visible, so — unlike a UNION arm — its branch may test `?source`
        // without binding it.
        let s = test_shape();
        let clause = wc(vec![(
            "NOT",
            WhereCondition::SubClause(branch(vec![(
                "id",
                WhereCondition::String("not an iri".to_string()),
            )])),
        )]);

        assert!(compile_where_clause(&clause, &s, None, LinkGuard::ANY).complete);
    }

    // ---- AND -------------------------------------------------------------

    #[test]
    fn test_and_is_conjunctive_and_may_be_partial() {
        // A conjunction narrows, so pushing the arms that compiled is sound;
        // the rest is caught post-hydration, which `complete: false` requests.
        let s = test_shape();
        let clause = wc(vec![(
            "AND",
            WhereCondition::SubClauses(vec![
                branch(vec![("title", WhereCondition::String("a".to_string()))]),
                branch(vec![("nope", WhereCondition::String("b".to_string()))]),
            ]),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(!compiled.patterns.is_empty(), "the sound half still pushes");
        assert!(!compiled.complete);
    }

    #[test]
    fn test_nested_combinators_compile() {
        let s = test_shape();
        let inner = wc(vec![(
            "OR",
            WhereCondition::SubClauses(vec![
                branch(vec![("title", WhereCondition::String("a".to_string()))]),
                branch(vec![("title", WhereCondition::String("b".to_string()))]),
            ]),
        )]);
        let clause = wc(vec![(
            "AND",
            WhereCondition::SubClauses(vec![
                inner,
                branch(vec![("body", WhereCondition::String("c".to_string()))]),
            ]),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.complete);
        let sparql = compiled.patterns.join("\n");
        assert!(sparql.contains("UNION"), "{sparql}");
        assert!(sparql.contains("we://body"), "{sparql}");
    }
}
/// Rename every generated variable in `patterns` so they cannot collide with
/// the scope they are about to be nested into.
///
/// `FILTER EXISTS` shares the enclosing variable scope, so an inner clause
/// constraining the same property as the outer one would otherwise reuse the
/// same helper variable and silently correlate the two — the inner condition
/// would constrain the *outer* row rather than the linked one.
///
/// Only *variable tokens* are rewritten. A plain `str::replace` over the whole
/// pattern would also rewrite the text inside quoted literals and IRIs, so a
/// record whose title is the string `"?source"` would be searched for under the
/// linked record's variable name instead — a wrong answer with nothing on the
/// wire to say so. Scanning skips both, which also lets a single pass do the
/// job: `?source` and the helper variables are distinguished by name rather
/// than by substitution order, so nothing is rewritten twice. Nesting is still
/// safe because each pass prefixes whatever the previous pass produced, so
/// depth keeps the names distinct without threading a counter.
pub(super) fn rebase_into_subquery(
    patterns: &[String],
    namespace: &str,
    target_var: &str,
) -> Vec<String> {
    patterns
        .iter()
        .map(|p| rebase_pattern(p, namespace, target_var))
        .collect()
}

/// Whether the text after a `<` is an IRIREF: characters SPARQL allows in an
/// IRI, then `>`. Whitespace, a quote or another `<` first means the `<` was
/// an operator.
fn opens_iri(rest: impl Iterator<Item = char>) -> bool {
    for c in rest {
        match c {
            '>' => return true,
            '<' | '"' | '{' | '}' | '|' | '^' | '`' | '\\' => return false,
            c if c <= ' ' => return false,
            _ => {}
        }
    }
    false
}

/// Rewrite the SPARQL variables in one pattern, leaving lexical values alone.
fn rebase_pattern(pattern: &str, namespace: &str, target_var: &str) -> String {
    let mut out = String::with_capacity(pattern.len() + namespace.len());
    let mut chars = pattern.chars().peekable();

    while let Some(c) = chars.next() {
        match c {
            // A quoted literal is a value, not syntax. Copy it through verbatim,
            // honouring the backslash escapes `escape_sparql_string` writes so a
            // `\"` does not read as the end of the literal.
            '"' => {
                out.push(c);
                while let Some(lit) = chars.next() {
                    out.push(lit);
                    if lit == '\\' {
                        if let Some(escaped) = chars.next() {
                            out.push(escaped);
                        }
                    } else if lit == '"' {
                        break;
                    }
                }
            }
            // `<<(` opens a triple term, not an IRI: its subject and object
            // are ordinary terms, often `?source`, and must be rewritten. A
            // link-author join (`super::link_author`) emits one.
            '<' if chars.peek() == Some(&'<') => {
                out.push(c);
                out.push(chars.next().expect("peeked"));
            }
            // An IRI is opaque too, and may legitimately carry `?source` in a
            // query component. `validate_iri` guarantees no `>` inside one.
            // A `<` that does not open an IRIREF is the less-than operator
            // (`STR(?t1) < STR(?t0)`, `lt`), and the variables after it must
            // still be rewritten.
            '<' if opens_iri(chars.clone()) => {
                out.push(c);
                for iri in chars.by_ref() {
                    out.push(iri);
                    if iri == '>' {
                        break;
                    }
                }
            }
            '?' => {
                let mut name = String::new();
                while let Some(&n) = chars.peek() {
                    if n.is_alphanumeric() || n == '_' {
                        name.push(n);
                        chars.next();
                    } else {
                        break;
                    }
                }
                if name == "source" {
                    out.push_str(target_var);
                } else if let Some(rest) = name.strip_prefix('_') {
                    // Helper variables all begin `?_`; namespacing them is what
                    // keeps an inner clause from correlating with the outer one.
                    out.push_str("?_");
                    out.push_str(namespace);
                    out.push_str(rest);
                } else {
                    out.push('?');
                    out.push_str(&name);
                }
            }
            _ => out.push(c),
        }
    }

    out
}

/// Compile `{ rel: { some | none: { … } } }` into `FILTER [NOT] EXISTS`.
///
/// The nested clause constrains the **linked** record, not this one, so it is
/// compiled against the target class's shape and rebased onto the variable
/// bound by the relation triple.
///
/// Returns `None` — declining to push down — when the nested clause cannot be
/// compiled in full. A partial `EXISTS` would match rows the full clause
/// rejects, and a partial `NOT EXISTS` would reject rows it should keep;
/// neither is a sound narrowing, so this is all-or-nothing like `OR`.
///
/// An **empty** nested clause is the "has any" / "has none" case and needs no
/// target shape, so it compiles even without a resolver.
#[allow(clippy::too_many_arguments)] // quantifier compile carries the builder state plus the condition inputs
fn compile_relation_quantifier(
    shape: &ModelShape,
    prop: &super::types::ShapeProperty,
    safe_pred: &str,
    inner: &BTreeMap<String, WhereCondition>,
    negate: bool,
    resolver: Option<&dyn ShapeResolver>,
    guard: LinkGuard,
    leaf_id: usize,
    authors: &[&WhereCondition],
    la: &mut LinkAuthorState,
) -> Option<String> {
    // The caller found `prop` *by* this name, so the two cannot disagree.
    let prop_name = prop.name.as_str();
    // The leaf id keeps two quantifiers on the same relation apart. Each
    // `FILTER EXISTS` is already its own group, so this is belt-and-braces — but
    // it costs nothing and removes a case anyone would have to reason about.
    let namespace = format!(
        "q{leaf_id}{}",
        prop_name.replace(|c: char| !c.is_alphanumeric(), "_")
    );
    let target_var = format!("?_{namespace}t");

    // A reverse relation is `target → source`, so the linked record is the
    // subject of the triple rather than its object.
    //
    // A nested `author` restricts this link, inside the EXISTS: `some` is "A
    // wrote a link to a record satisfying the clause", `none` is "A wrote no
    // such link".
    let (subject, object) = if prop.direction.as_deref() == Some("reverse") {
        (target_var.as_str(), "?source")
    } else {
        ("?source", target_var.as_str())
    };
    let join = link_author_join(
        authors,
        subject,
        safe_pred,
        object,
        &format!("q{leaf_id}"),
        guard,
    )
    .ok()?
    .map(|j| format!("\n    {j}"))
    .unwrap_or_default();
    let link = format!("        {subject} <{safe_pred}> {object} .{join}");

    let mut body = vec![link];

    // `include_relations` is the shape's own record of every link-typed property
    // and the class it points at, written by `load_shape` from the SHACL — it is
    // not the query's `include` map, and nothing here depends on the caller
    // having asked to hydrate this relation. A relation is missing from it only
    // when the SDNA declares no target class at all, which is also the case
    // where there is no class to conform against.
    let target_class = shape
        .include_relations
        .iter()
        .find(|r| r.name == prop_name)
        .map(|r| r.target())
        .filter(|n| !n.is_empty());
    let target_shape = match (target_class, resolver) {
        (Some(class), Some(r)) => match r.get_shape(class) {
            Ok(s) => Some(s),
            Err(e) => {
                log::warn!(
                    "where: relation `{prop_name}` names target class `{class}`, which the \
                     shape resolver could not load ({e}). A quantifier over it cannot be \
                     compiled."
                );
                None
            }
        },
        _ => None,
    };

    // Being linked by the relation's predicate is not the same as being an
    // instance of the class it names. Hydration resolves the relation through
    // the target class's own query, which applies these patterns, so without
    // them a record can satisfy `some: { body: … }` and come back with its
    // `comments` empty — the filter and the row disagreeing about the same
    // link.
    if let Some(ref target_shape) = target_shape {
        body.push(class_member(
            target_shape.as_ref(),
            guard,
            &target_var,
            false,
            resolver,
        ));
    }

    if !inner.is_empty() {
        // The nested clause names properties of the *target* class, so it can
        // only be compiled with that class's shape in hand.
        let Some(target_shape) = target_shape.as_ref() else {
            log::warn!(
                "where: a nested clause on relation `{prop_name}` needs the target class's \
                 shape, and none is available — the relation declares no target class, or \
                 the query was compiled without a shape resolver. The query will return no \
                 rows."
            );
            // Uncompiled, the clause can still hold a per-link `author`, and
            // the refusal must hear of it from its syntax.
            la.per_link |= may_hold_link_author(inner);
            return None;
        };

        let compiled = compile_where_clause(inner, target_shape.as_ref(), resolver, guard);
        // Carried up before the clause can be declined below: a per-link
        // `author` in a nested clause the store cannot answer in full must
        // reach `refuse_unanswerable_link_author`. The post-hydration filter
        // happens to fail closed on every quantifier too, but that is not what
        // this refusal may rest on.
        la.merge(
            compiled.link_author_scoped,
            compiled.link_author_error.clone(),
        );
        if !compiled.complete || compiled.patterns.is_empty() {
            log::warn!(
                "where: the nested clause on relation `{prop_name}` could not be compiled to \
                 SPARQL in full. A partial EXISTS would match rows the clause rejects, so it \
                 is declined outright and the query will return no rows."
            );
            return None;
        }
        body.extend(rebase_into_subquery(
            &compiled.patterns,
            &namespace,
            &target_var,
        ));
    }

    let keyword = if negate {
        "FILTER NOT EXISTS"
    } else {
        "FILTER EXISTS"
    };
    Some(format!("    {keyword} {{\n{}\n    }}", body.join("\n")))
}

#[cfg(test)]
mod relation_quantifier_tests {
    use super::*;
    use crate::perspectives::model_query::test_helpers::{
        flag, prop, relation, scalar_relation, shape, StaticShapeResolver,
    };
    use crate::perspectives::model_query::types::{ShapeRelation, WhereOps};

    fn wc(pairs: Vec<(&str, WhereCondition)>) -> BTreeMap<String, WhereCondition> {
        pairs.into_iter().map(|(k, v)| (k.to_string(), v)).collect()
    }

    fn ops_with(
        some: Option<Vec<(&str, WhereCondition)>>,
        none: Option<Vec<(&str, WhereCondition)>>,
    ) -> WhereCondition {
        WhereCondition::Ops(Box::new(WhereOps {
            some: some.map(wc),
            none: none.map(wc),
            ..Default::default()
        }))
    }

    /// A Post whose `comments` relation names Comment as its target class.
    fn post_shape() -> ModelShape {
        let mut s = shape(
            "Post",
            vec![
                prop("title", "we://title"),
                relation("comments", "we://comment"),
            ],
        );
        s.include_relations.push(ShapeRelation {
            name: "comments".to_string(),
            predicate: "we://comment".to_string(),
            direction: "forward".to_string(),
            kind: "hasMany".to_string(),
            max_count: None,
            target_class_name: "Comment".to_string(),
            target_class_uri: String::new(),
            target_class: String::new(),
            polymorphic: false,
        });
        s
    }

    fn comment_shape() -> ModelShape {
        shape("Comment", vec![prop("body", "we://body")])
    }

    fn resolver_with_comment() -> StaticShapeResolver {
        let r = StaticShapeResolver::new();
        r.register("Comment", comment_shape());
        r
    }

    /// A Comment that declares its class the way a real model does — a required
    /// flag — so conformance has something to assert.
    fn flagged_comment_shape() -> ModelShape {
        shape(
            "Comment",
            vec![
                flag("type", "we://type", "we://comment"),
                prop("body", "we://body"),
            ],
        )
    }

    fn resolver_with_flagged_comment() -> StaticShapeResolver {
        let r = StaticShapeResolver::new();
        r.register("Comment", flagged_comment_shape());
        r
    }

    #[test]
    fn test_some_with_empty_clause_is_existence() {
        // "has at least one comment" — no target shape needed, so it compiles
        // even with no resolver available.
        let s = post_shape();
        let clause = wc(vec![("comments", ops_with(Some(vec![]), None))]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.complete);
        let sparql = compiled.patterns.join("\n");
        assert!(sparql.contains("FILTER EXISTS"), "{sparql}");
        assert!(sparql.contains("?source <we://comment>"), "{sparql}");
    }

    #[test]
    fn test_none_with_empty_clause_is_absence() {
        let s = post_shape();
        let clause = wc(vec![("comments", ops_with(None, Some(vec![])))]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.complete);
        assert!(compiled.patterns.join("\n").contains("FILTER NOT EXISTS"));
    }

    #[test]
    fn test_some_with_inner_clause_constrains_the_linked_record() {
        let s = post_shape();
        let r = resolver_with_comment();
        let clause = wc(vec![(
            "comments",
            ops_with(
                Some(vec![("body", WhereCondition::String("spam".to_string()))]),
                None,
            ),
        )]);

        let compiled = compile_where_clause(&clause, &s, Some(&r), LinkGuard::ANY);

        assert!(compiled.complete, "the target shape resolves, so it pushes");
        let sparql = compiled.patterns.join("\n");
        assert!(sparql.contains("FILTER EXISTS"), "{sparql}");
        // The nested condition must be rebased onto the linked record's
        // variable, never left on ?source — otherwise it would constrain the
        // Post rather than the Comment.
        assert!(sparql.contains("we://body"), "{sparql}");
        let body_line = sparql
            .lines()
            .find(|l| l.contains("we://body"))
            .expect("a pattern for the nested condition");
        assert!(
            !body_line.contains("?source"),
            "nested condition must not be left on the outer subject: {body_line}"
        );
    }

    #[test]
    fn an_operator_beside_a_quantifier_declines() {
        // The EXISTS group carries the quantifier and nothing else, so a `not`
        // riding along would vanish. `matches_ops` fails closed on the
        // quantifier rather than applying the `not`, so nothing downstream
        // would apply it either.
        let s = post_shape();
        let r = resolver_with_comment();
        let clause = wc(vec![(
            "comments",
            WhereCondition::Ops(Box::new(WhereOps {
                some: Some(BTreeMap::new()),
                not: Some(Value::String("we://c1".to_string())),
                ..Default::default()
            })),
        )]);
        assert!(!compile_where_clause(&clause, &s, Some(&r), LinkGuard::ANY).complete);
    }

    #[test]
    fn test_inner_clause_without_a_resolver_declines() {
        // Nothing can name Comment's properties without its shape, and a
        // partial EXISTS would match rows the full clause rejects.
        let s = post_shape();
        let clause = wc(vec![(
            "comments",
            ops_with(
                Some(vec![("body", WhereCondition::String("spam".to_string()))]),
                None,
            ),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.patterns.is_empty());
        assert!(!compiled.complete, "must fall back rather than half-push");
    }

    #[test]
    fn test_inner_clause_that_cannot_compile_declines() {
        let s = post_shape();
        let r = resolver_with_comment();
        let clause = wc(vec![(
            "comments",
            ops_with(
                Some(vec![(
                    "unknownProp",
                    WhereCondition::String("x".to_string()),
                )]),
                None,
            ),
        )]);

        let compiled = compile_where_clause(&clause, &s, Some(&r), LinkGuard::ANY);
        assert!(!compiled.complete);
        assert!(compiled.patterns.is_empty());
    }

    #[test]
    fn test_reverse_relation_quantifier_reverses_the_triple() {
        // For a @BelongsTo relation the linked record points *at* this one, so
        // the existence pattern must have the target as subject.
        let mut s = post_shape();
        let mut rel = relation("mentions", "we://mention");
        rel.direction = Some("reverse".to_string());
        s.properties.push(rel);

        let clause = wc(vec![("mentions", ops_with(Some(vec![]), None))]);
        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.complete);
        let sparql = compiled.patterns.join("\n");
        assert!(sparql.contains("<we://mention> ?source ."), "{sparql}");
    }

    #[test]
    fn the_linked_record_must_conform_to_the_target_class() {
        // Being linked by `we://comment` is not being a Comment. Hydration
        // resolves the relation through Comment's own query, so a quantifier
        // that asks only about the predicate can match a Post whose `comments`
        // then comes back empty.
        let s = post_shape();
        let r = resolver_with_flagged_comment();
        let clause = wc(vec![(
            "comments",
            ops_with(
                Some(vec![("body", WhereCondition::String("spam".to_string()))]),
                None,
            ),
        )]);

        let compiled = compile_where_clause(&clause, &s, Some(&r), LinkGuard::ANY);

        assert!(compiled.complete);
        let sparql = compiled.patterns.join("\n");
        let conformance = sparql
            .lines()
            .find(|l| l.contains("= \"Comment\""))
            .unwrap_or_else(|| panic!("the target class must be asserted: {sparql}"));
        // On the *linked* record, never the Post.
        assert!(
            !conformance.contains("?source"),
            "conformance must be rebased onto the linked record: {conformance}"
        );
    }

    #[test]
    fn conformance_helpers_are_namespaced_like_every_other_helper() {
        // The test of a class with no flag or required property binds a helper
        // variable. Named for anything but the linked record it would collide
        // with the outer class's helper, silently requiring the Post and the
        // Comment to share a value.
        let s = post_shape();
        let r = StaticShapeResolver::new();
        let mut c = shape("Comment", vec![prop("body", "we://body")]);
        c.properties.push({
            let mut p = prop("title", "we://title");
            p.initial_value = Some("literal:string:x".to_string());
            p
        });
        r.register("Comment", c);
        let clause = wc(vec![(
            "comments",
            ops_with(
                Some(vec![("body", WhereCondition::String("spam".to_string()))]),
                None,
            ),
        )]);

        let sparql = compile_where_clause(&clause, &s, Some(&r), LinkGuard::ANY)
            .patterns
            .join("\n");

        assert!(
            sparql.contains("<we://title> ?_cls_init__") && !sparql.contains("?_cls_init__source"),
            "the conformance helper must carry this quantifier's namespace: {sparql}"
        );
    }

    #[test]
    fn a_target_class_with_no_conformance_adds_nothing() {
        // The structural fallback is declined inside an EXISTS — the link triple
        // has already narrowed the subject, and a scan of every node sharing a
        // predicate would cost more than it excludes.
        let s = post_shape();
        let r = resolver_with_comment();
        let clause = wc(vec![(
            "comments",
            ops_with(
                Some(vec![("body", WhereCondition::String("spam".to_string()))]),
                None,
            ),
        )]);

        let sparql = compile_where_clause(&clause, &s, Some(&r), LinkGuard::ANY)
            .patterns
            .join("\n");

        assert!(
            !sparql.contains("SELECT DISTINCT"),
            "no structural scan inside the EXISTS: {sparql}"
        );
    }

    #[test]
    fn a_nested_value_that_looks_like_a_variable_is_left_alone() {
        // Rebasing renames variables, and a value is not one. A comment whose
        // body is literally "?source" must still be searched for by that text —
        // rewriting inside the quotes would look for the linked record's
        // variable name instead and quietly return the wrong rows.
        let s = post_shape();
        let r = resolver_with_comment();
        let clause = wc(vec![(
            "comments",
            ops_with(
                Some(vec![(
                    "body",
                    WhereCondition::String("?source".to_string()),
                )]),
                None,
            ),
        )]);

        let compiled = compile_where_clause(&clause, &s, Some(&r), LinkGuard::ANY);

        assert!(compiled.complete);
        let sparql = compiled.patterns.join("\n");
        assert!(
            sparql.contains("\"?source\""),
            "the literal value must survive rebasing: {sparql}"
        );
        // ...while the variable it shares a spelling with is still rebased: the
        // relation triple is the only place `?source` legitimately remains, and
        // that is the *outer* subject, above the rebased body.
        let body_line = sparql
            .lines()
            .find(|l| l.contains("we://body"))
            .expect("a pattern for the nested condition");
        assert!(
            !body_line.contains("?source <"),
            "the nested condition must not be left on the outer subject: {body_line}"
        );
    }

    #[test]
    fn rebasing_skips_variable_names_inside_iris() {
        // `?source` in a query component is part of the IRI, not a variable.
        let patterns = vec!["    ?source <we://p?source=1> ?_ft_x .".to_string()];

        let rebased = rebase_into_subquery(&patterns, "q0comments", "?_q0commentst");

        assert_eq!(
            rebased[0],
            "    ?_q0commentst <we://p?source=1> ?_q0commentsft_x ."
        );
    }

    #[test]
    fn rebasing_rewrites_variables_after_a_less_than_operator() {
        // A `<` that opens no IRI is the operator. Read as an IRI it swallowed
        // everything up to the next `>`, so `?_t0` and the `VALUES` variable
        // kept their outer names, and a creator check inside a quantifier
        // compared against an unbound variable (#1114).
        let patterns = vec![
            "FILTER(STR(?_t1) < STR(?_t0)) VALUES ?_p { <we://p> } FILTER(?_n <= 3)".to_string(),
        ];

        let rebased = rebase_into_subquery(&patterns, "q0", "?_q0t");

        assert_eq!(
            rebased[0],
            "FILTER(STR(?_q0t1) < STR(?_q0t0)) VALUES ?_q0p { <we://p> } FILTER(?_q0n <= 3)"
        );
    }

    #[test]
    fn rebasing_survives_an_escaped_quote_in_a_literal() {
        // An escaped quote does not end the literal; reading it as one would
        // put the rest of the value back into scanning range.
        let patterns =
            vec!["    FILTER(STR(?_ft_x) = \"a\\\"?source\") ?source <we://p> ?_r .".to_string()];

        let rebased = rebase_into_subquery(&patterns, "q0", "?_q0t");

        assert_eq!(
            rebased[0],
            "    FILTER(STR(?_q0ft_x) = \"a\\\"?source\") ?_q0t <we://p> ?_q0r ."
        );
    }

    #[test]
    fn a_to_one_relation_takes_a_quantifier_too() {
        // `{ author: { none: {} } }` on a `@HasOne` — "has nobody assigned" — is
        // the same question as `{ comments: { none: {} } }` on a `@HasMany`, and
        // is answered in the same place. `load_shape` marks every relation
        // `is_collection` whatever its cardinality (the pipeline hydrates them
        // all as arrays and `is_scalar_relation` unwraps the to-one ones
        // afterwards), so nothing routes this to the property arm, which would
        // produce no filter and leave the fail-closed post-hydration path to
        // return zero rows with no diagnostic.
        let mut s = post_shape();
        s.properties.push(scalar_relation("author", "we://author"));
        s.include_relations.push(ShapeRelation {
            name: "author".to_string(),
            predicate: "we://author".to_string(),
            direction: "forward".to_string(),
            kind: "hasOne".to_string(),
            max_count: Some(1),
            target_class_name: "Agent".to_string(),
            target_class_uri: String::new(),
            target_class: String::new(),
            polymorphic: false,
        });

        let clause = wc(vec![("author", ops_with(None, Some(vec![])))]);
        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);

        assert!(compiled.complete, "cardinality does not gate a quantifier");
        let sparql = compiled.patterns.join("\n");
        assert!(sparql.contains("FILTER NOT EXISTS"), "{sparql}");
        assert!(sparql.contains("?source <we://author>"), "{sparql}");
    }

    #[test]
    fn a_getter_backed_relation_declines_rather_than_emitting_an_empty_iri() {
        // The same hole `test_getter_property_condition_is_not_pushable` closed
        // on the property branch: a getter-backed relation carries no predicate,
        // and `<>` parses as a relative IRI, so the clause reported itself
        // pushed and matched nothing.
        let mut s = post_shape();
        let mut rel = relation("computed", "");
        rel.getter = Some("SELECT ?target WHERE { <Base> ?p ?target }".to_string());
        s.properties.push(rel);

        let clause = wc(vec![(
            "computed",
            WhereCondition::String("anything".to_string()),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);
        assert!(compiled.patterns.is_empty(), "nothing can be emitted");
        assert!(
            !compiled.complete,
            "so it must reach the post-hydration filter rather than be dropped"
        );
    }

    #[test]
    fn a_relation_with_an_unemittable_predicate_declines() {
        // Every arm of the relation branch drops the predicate into a triple
        // pattern, so it is validated once for the branch. Declining sends the
        // condition to the post-hydration filter; emitting would send malformed
        // SPARQL to the store.
        let mut s = post_shape();
        s.properties.push(relation("tags", "we://tags?<broken>"));

        let clause = wc(vec![(
            "tags",
            WhereCondition::String("not-an-iri".to_string()),
        )]);

        let compiled = compile_where_clause(&clause, &s, None, LinkGuard::ANY);
        assert!(!compiled.complete);
        assert!(compiled.patterns.is_empty());
    }

    #[test]
    fn test_some_and_none_together_is_refused() {
        // No single sensible reading; guessing one would be worse than
        // declining.
        let s = post_shape();
        let clause = wc(vec![("comments", ops_with(Some(vec![]), Some(vec![])))]);

        assert!(!compile_where_clause(&clause, &s, None, LinkGuard::ANY).complete);
    }
}

#[cfg(test)]
mod ops_completeness_tests {
    use super::*;
    use crate::perspectives::model_query::test_helpers::{prop, shape};
    use crate::perspectives::model_query::types::WhereOps;

    fn wc(p: Vec<(&str, WhereCondition)>) -> BTreeMap<String, WhereCondition> {
        p.into_iter().map(|(k, v)| (k.to_string(), v)).collect()
    }
    fn s() -> ModelShape {
        shape("Post", vec![prop("title", "ns://title")])
    }
    fn ops(o: WhereOps) -> WhereCondition {
        WhereCondition::Ops(Box::new(o))
    }

    #[test]
    fn a_renderable_operator_pushes_down() {
        let c = wc(vec![(
            "title",
            ops(WhereOps {
                not: Some(Value::String("draft".into())),
                ..Default::default()
            }),
        )]);
        assert!(compile_where_clause(&c, &s(), None, LinkGuard::ANY).complete);
    }

    #[test]
    fn an_unrenderable_not_shape_is_not_complete() {
        // An object is not a value this can compare against. The triple pattern and
        // BIND are already emitted, so without the guard `finish` would report the
        // clause compiled and the caller would skip the Rust filter entirely.
        let c = wc(vec![(
            "title",
            ops(WhereOps {
                not: Some(serde_json::json!({"a": 1})),
                ..Default::default()
            }),
        )]);
        let compiled = compile_where_clause(&c, &s(), None, LinkGuard::ANY);
        assert!(!compiled.complete);
        assert!(compiled.patterns.is_empty());
    }

    #[test]
    fn an_empty_not_array_is_not_complete() {
        let c = wc(vec![(
            "title",
            ops(WhereOps {
                not: Some(Value::Array(vec![])),
                ..Default::default()
            }),
        )]);
        assert!(!compile_where_clause(&c, &s(), None, LinkGuard::ANY).complete);
    }

    #[test]
    fn one_bad_operator_spoils_an_otherwise_good_ops() {
        // The `gt` renders fine, so filters is non-empty — the reason a bare
        // `filters.is_empty()` check would not have caught this.
        let c = wc(vec![(
            "title",
            ops(WhereOps {
                not: Some(serde_json::json!({"a": 1})),
                gt: Some(5.0),
                ..Default::default()
            }),
        )]);
        assert!(
            !compile_where_clause(&c, &s(), None, LinkGuard::ANY).complete,
            "a dropped `not` must not be masked by a rendered `gt`",
        );
    }

    #[test]
    fn an_empty_ops_object_constrains_nothing() {
        // `{}` requests no operator. Emitting the triple pattern alone would narrow
        // to "the property exists", which is not what the Rust filter does for the
        // same clause — it matches everything.
        let c = wc(vec![("title", ops(WhereOps::default()))]);
        let compiled = compile_where_clause(&c, &s(), None, LinkGuard::ANY);
        assert!(!compiled.complete);
        assert!(compiled.patterns.is_empty());
    }
}

/// Bounded traversal: multi-anchor scopes, transitive paths, inbound direction
/// and the per-anchor limit the executor applies between the two phases.
#[cfg(test)]
mod traverse_scope_tests {
    use super::*;
    use crate::perspectives::model_query::test_helpers::{flag, prop, shape};

    fn make_pg(sort_key: SortKey, direction: OrderDirection) -> SparqlPagination {
        SparqlPagination {
            sort_key,
            direction,
            offset: None,
            limit: Some(10),
            keyset: None,
        }
    }
    // --- Scope::Traverse ----------------------------------------------------
    fn traverse_shape() -> ModelShape {
        shape(
            "Comment",
            vec![
                flag("type", "test://type", "test://comment"),
                prop("text", "test://text"),
            ],
        )
    }

    fn traverse_query(scope: Scope) -> ModelQueryInput {
        ModelQueryInput {
            parent: Some(scope),
            ..Default::default()
        }
    }

    fn traverse(
        ids: Vec<&str>,
        transitive: bool,
        direction: ScopeDirection,
        limit_per_anchor: Option<usize>,
    ) -> Scope {
        Scope::Traverse {
            ids: ids.into_iter().map(String::from).collect(),
            predicate: Some("test://comment".to_string()),
            transitive,
            direction,
            limit_per_anchor,
            levels: None,
            max_depth: None,
        }
    }

    /// A source reachable from two anchors is two rows; the anchor breaks the
    /// tie the source leaves, so each anchor keeps the same top-N.
    #[test]
    fn per_anchor_pages_order_ties_by_anchor() {
        let q = traverse_query(traverse(
            vec!["test://a", "test://b"],
            false,
            ScopeDirection::Out,
            Some(3),
        ));
        let pg = make_pg(SortKey::Timestamp, OrderDirection::ASC);
        let sparql = match build_instance_sparql(&traverse_shape(), &q, Some(&pg), None) {
            InstanceQueryPlan::TwoPhase {
                pagination_subquery,
                ..
            } => pagination_subquery,
            _ => panic!("expected a paged plan"),
        };
        let order = sparql
            .lines()
            .find(|l| l.contains("ORDER BY"))
            .expect("ORDER BY");
        assert!(order.ends_with(" ASC(?source) ASC(?_anchor)"), "{order}");
    }

    #[test]
    fn traverse_scope_walks_outward_from_every_anchor() {
        let q = traverse_query(traverse(
            vec!["test://a", "test://b"],
            false,
            ScopeDirection::Out,
            None,
        ));
        let (conformance, _) = build_query_patterns(&traverse_shape(), &q, None);

        assert!(
            conformance.contains("?_anchor <test://comment> ?source ."),
            "anchor should be the subject when walking out: {conformance}"
        );
        assert!(
            conformance.contains("VALUES ?_anchor { <test://a> <test://b> }"),
            "both anchors should be bound in one query: {conformance}"
        );
        assert!(
            !conformance.contains("<test://comment>+"),
            "a non-transitive scope must stay one step: {conformance}"
        );
    }

    #[test]
    fn traverse_scope_transitive_emits_a_one_or_more_path() {
        let q = traverse_query(traverse(vec!["test://a"], true, ScopeDirection::Out, None));
        let (conformance, _) = build_query_patterns(&traverse_shape(), &q, None);

        assert!(
            conformance.contains("?_anchor <test://comment>+ ?source ."),
            "transitive should emit a `+` path: {conformance}"
        );
    }

    #[test]
    fn traverse_scope_inward_swaps_the_terms() {
        let q = traverse_query(traverse(vec!["test://a"], false, ScopeDirection::In, None));
        let (conformance, _) = build_query_patterns(&traverse_shape(), &q, None);

        assert!(
            conformance.contains("?source <test://comment> ?_anchor ."),
            "direction `in` should put the result in subject position: {conformance}"
        );
    }

    /// An anchor list that has been filtered down to nothing must answer with
    /// nothing. The dangerous failure here is the opposite: an unconstrained
    /// `?_anchor` walks every link in the store.
    #[test]
    fn traverse_scope_with_no_valid_anchors_matches_nothing() {
        let q = traverse_query(traverse(vec![], false, ScopeDirection::Out, None));
        let (conformance, _) = build_query_patterns(&traverse_shape(), &q, None);

        assert!(
            conformance.contains("VALUES ?_anchor {  }"),
            "an empty anchor list should bind an empty VALUES: {conformance}"
        );
    }

    #[test]
    fn per_anchor_limit_projects_and_groups_by_the_anchor() {
        let q = traverse_query(traverse(
            vec!["test://a"],
            false,
            ScopeDirection::Out,
            Some(5),
        ));
        let pg = make_pg(
            SortKey::Projection("test://has-like".to_string()),
            OrderDirection::DESC,
        );
        let sparql = match build_instance_sparql(&traverse_shape(), &q, Some(&pg), None) {
            InstanceQueryPlan::TwoPhase {
                pagination_subquery,
                ..
            } => pagination_subquery,
            InstanceQueryPlan::Single(_) => panic!("Expected TwoPhase query plan, got Single"),
        };

        assert!(
            sparql.contains("SELECT DISTINCT ?source ?_anchor"),
            "the anchor must reach the executor to be sliced by: {sparql}"
        );
        assert!(
            sparql.contains("GROUP BY ?source ?_anchor"),
            "a projected variable must be grouped by: {sparql}"
        );
    }

    /// The anchor is a cost on every row, so it is carried only when something
    /// will read it. This also pins that existing queries are byte-identical.
    #[test]
    fn without_a_per_anchor_limit_the_anchor_is_not_projected() {
        let q = traverse_query(traverse(vec!["test://a"], false, ScopeDirection::Out, None));
        let pg = make_pg(
            SortKey::Projection("test://has-like".to_string()),
            OrderDirection::DESC,
        );
        let sparql = match build_instance_sparql(&traverse_shape(), &q, Some(&pg), None) {
            InstanceQueryPlan::TwoPhase {
                pagination_subquery,
                ..
            } => pagination_subquery,
            InstanceQueryPlan::Single(_) => panic!("Expected TwoPhase query plan, got Single"),
        };

        assert!(
            sparql.contains("SELECT DISTINCT ?source (COUNT"),
            "the anchor should not be projected when nothing reads it: {sparql}"
        );
        assert!(
            sparql.contains("GROUP BY ?source\n") || sparql.contains("GROUP BY ?source "),
            "the GROUP BY should be unchanged: {sparql}"
        );
    }

    #[test]
    fn traverse_scope_ids_accept_a_bare_string() {
        let scope: Scope = serde_json::from_value(serde_json::json!({
            "ids": "test://a",
            "predicate": "test://comment",
            "transitive": true,
        }))
        .expect("a single anchor should deserialize without a wrapping list");

        match scope {
            Scope::Traverse {
                ids, transitive, ..
            } => {
                assert_eq!(ids, vec!["test://a".to_string()]);
                assert!(transitive);
            }
            other => panic!("expected a Traverse scope, got {other:?}"),
        }
    }

    /// The wire spelling is camelCase: TS spreads its `TraverseScope` verbatim
    /// into the query JSON, and serde ignores unknown fields on an untagged
    /// variant — so before the variant-level `rename_all`, `limitPerAnchor`
    /// deserialized to a scope with *no* limit. A wrong answer, not an error,
    /// which is why this is pinned.
    #[test]
    fn traverse_scope_fields_deserialize_from_the_camel_case_wire_spelling() {
        let scope: Scope = serde_json::from_value(serde_json::json!({
            "ids": "test://a",
            "predicate": "test://comment",
            "limitPerAnchor": 5,
        }))
        .expect("camelCase spelling");
        match scope {
            Scope::Traverse {
                limit_per_anchor, ..
            } => assert_eq!(
                limit_per_anchor,
                Some(5),
                "the TS-spelled field must reach the executor"
            ),
            other => panic!("expected a Traverse scope, got {other:?}"),
        }

        // The snake_case alias keeps Rust-side JSON working.
        let scope: Scope = serde_json::from_value(serde_json::json!({
            "ids": "test://a",
            "predicate": "test://comment",
            "limit_per_anchor": 3,
        }))
        .expect("snake_case alias");
        match scope {
            Scope::Traverse {
                limit_per_anchor, ..
            } => assert_eq!(limit_per_anchor, Some(3)),
            other => panic!("expected a Traverse scope, got {other:?}"),
        }
    }

    /// The untagged enum picks a variant by the fields present, so the existing
    /// two spellings must keep winning for payloads that have always meant them.
    #[test]
    fn existing_scope_spellings_still_deserialize_to_their_variants() {
        let raw: Scope = serde_json::from_value(serde_json::json!({
            "id": "test://a",
            "predicate": "test://comment",
        }))
        .expect("raw scope");
        assert!(matches!(raw, Scope::Raw { .. }), "got {raw:?}");

        let model: Scope = serde_json::from_value(serde_json::json!({
            "model": "Comment",
            "id": "test://a",
            "field": "comments",
        }))
        .expect("model scope");
        assert!(matches!(model, Scope::Model { .. }), "got {model:?}");
    }
}

/// A single-edge parent scope (`Scope::Raw`, `Scope::Model`) tests whether the
/// parent reaches `?source`. When the member side is the smaller enumeration
/// for sure — a class the scope index counts at under a tenth of the
/// parent's edges, or a refused class's direct-triple membership test under
/// a parent whose edges pass the probe bound — that test is a `FILTER
/// EXISTS` probe per member rather than a join enumerating the parent's
/// whole child list — the read a class with few or no members under a
/// million-child parent pays for. A class whose member side is not the
/// smaller enumeration keeps the join, since the probe there is the
/// per-member cost the join was avoiding, and a classless read keeps it
/// because the edge is what binds `?source` to the children. A parent whose
/// edge count cannot be read keeps the probe, for a counted class of any size
/// and for a refused class.
#[cfg(test)]
mod parent_scope_tests {
    use super::*;
    use crate::perspectives::model_query::test_helpers::{flag, prop, shape};
    use std::sync::Arc;

    /// A resolver that reports no type rule for a class — the member side is
    /// then the refused class's direct-triple test, the case the probe was
    /// made for — and no member count and no edge count, so the probe
    /// stands.
    struct Refused;
    impl ShapeResolver for Refused {
        fn has_type_rule(&self, _: &str) -> bool {
            false
        }
        fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
            Err(anyhow::anyhow!("no shape for {class}"))
        }
    }

    /// A resolver that reports the class indexed, with the member count and
    /// the parent's edge count it holds — the two numbers the cost rule
    /// reads.
    struct Counted {
        members: usize,
        edges: usize,
    }
    impl ShapeResolver for Counted {
        fn member_count(&self, _: &str) -> Option<usize> {
            Some(self.members)
        }
        fn edge_count(&self, _: &str, _: Option<&str>, _: usize) -> Option<usize> {
            Some(self.edges)
        }
        fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
            Err(anyhow::anyhow!("no shape for {class}"))
        }
    }

    /// The class the `Refused` resolver refuses, with the counts it reports:
    /// a counted member side decides the plan on its size whatever form the
    /// member test takes.
    struct RefusedCounted {
        members: usize,
        edges: usize,
    }
    impl ShapeResolver for RefusedCounted {
        fn has_type_rule(&self, _: &str) -> bool {
            false
        }
        fn member_count(&self, _: &str) -> Option<usize> {
            Some(self.members)
        }
        fn edge_count(&self, _: &str, _: Option<&str>, _: usize) -> Option<usize> {
            Some(self.edges)
        }
        fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
            Err(anyhow::anyhow!("no shape for {class}"))
        }
    }

    /// A refused class whose resolver also reports the parent's edge count —
    /// or `None`, the parent it cannot count.
    struct RefusedEdges(Option<usize>);
    impl ShapeResolver for RefusedEdges {
        fn has_type_rule(&self, _: &str) -> bool {
            false
        }
        fn edge_count(&self, _: &str, _: Option<&str>, _: usize) -> Option<usize> {
            self.0
        }
        fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
            Err(anyhow::anyhow!("no shape for {class}"))
        }
    }

    fn scoped_query() -> ModelQueryInput {
        ModelQueryInput {
            parent: Some(Scope::Raw {
                id: "test://parent".to_string(),
                predicate: "test://holds".to_string(),
            }),
            ..Default::default()
        }
    }

    /// The scope edge plus its reifier checks, inside one `FILTER EXISTS`, for
    /// each row a refused class's membership test produced.
    #[test]
    fn a_membered_class_probes_scope_membership_per_row() {
        let s = shape("Task", vec![flag("type", "test://type", "test://task")]);
        let (conformance, _) = build_query_patterns(&s, &scoped_query(), Some(&Refused));

        let probe = conformance
            .lines()
            .find(|l| l.contains("FILTER EXISTS { <test://parent> <test://holds> ?source ."))
            .unwrap_or_else(|| {
                panic!("the scope should probe membership per member:\n{conformance}")
            });
        assert!(
            probe.contains(
                "?_pv <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( <test://parent> <test://holds> ?source )>>"
            ),
            "the scope link's reifier check belongs inside the probe: {probe}"
        );
        assert!(
            !conformance.lines().any(|l| l
                .trim_start()
                .starts_with("<test://parent> <test://holds> ?source .")),
            "the child-list join line must be gone:\n{conformance}"
        );
    }

    /// `Scope::Model` is the same single edge once the field resolves.
    #[test]
    fn a_model_scope_probes_the_same_way() {
        let s = shape("Task", vec![flag("type", "test://type", "test://task")]);
        let query = ModelQueryInput {
            parent: Some(Scope::Model {
                id: "test://parent".to_string(),
                field: Some("test://holds".to_string()),
                model: "Task".to_string(),
            }),
            ..Default::default()
        };
        let (conformance, _) = build_query_patterns(&s, &query, Some(&Refused));
        assert!(
            conformance.contains("FILTER EXISTS { <test://parent> <test://holds> ?source ."),
            "{conformance}"
        );
    }

    /// A read nothing restricts but the parent (no flag, no marker, no scan
    /// allowed) keeps the join: the edge is what binds `?source` there.
    #[test]
    fn a_classless_read_keeps_the_scope_join() {
        let s = shape("Note", vec![prop("text", "test://text")]);
        let (conformance, _) = build_query_patterns(&s, &scoped_query(), None);

        assert!(
            conformance.lines().any(|l| l
                .trim_start()
                .starts_with("<test://parent> <test://holds> ?source .")),
            "without a member side the join is what binds ?source:\n{conformance}"
        );
        assert!(
            !conformance.contains("FILTER EXISTS { <test://parent>"),
            "a probe that binds nothing would answer nothing:\n{conformance}"
        );
    }

    /// With `include_unverified` the guard is open and the probe is the bare
    /// edge — no reifier check is asked for.
    #[test]
    fn an_open_guard_leaves_a_bare_edge_probe() {
        let s = shape("Task", vec![flag("type", "test://type", "test://task")]);
        let mut query = scoped_query();
        query.include_unverified = Some(true);
        let (conformance, _) = build_query_patterns(&s, &query, Some(&Refused));
        assert!(
            conformance.contains("FILTER EXISTS { <test://parent> <test://holds> ?source . }"),
            "the open guard should leave the bare edge inside the probe:\n{conformance}"
        );
    }

    /// An indexed class whose member count is unknown keeps the join the
    /// scope read ran as before — the probe is the per-member cost a large
    /// class under a small parent must not pay.
    #[test]
    fn an_indexed_class_of_unknown_count_keeps_the_scope_join() {
        let s = shape("Task", vec![flag("type", "test://type", "test://task")]);
        let (conformance, _) = build_query_patterns(&s, &scoped_query(), None);

        assert!(
            conformance.lines().any(|l| l
                .trim_start()
                .starts_with("<test://parent> <test://holds> ?source .")),
            "the join stays while the member side is not known small:\n{conformance}"
        );
        assert!(
            !conformance.contains("FILTER EXISTS { <test://parent>"),
            "an uncounted indexed class must not probe per member:\n{conformance}"
        );
    }

    /// A counted class keeps the join while its members are not under a
    /// tenth of the parent's edges — the probe there is the per-member cost
    /// the join was avoiding. The case a member-count bound alone got
    /// wrong: 200 members under a parent of 5 edges probe ~8 ms where the
    /// join costs ~20 µs, so the cost rule keeps the join — on the refused
    /// class's direct-triple member test too, since the count answers what
    /// the direct-triple heuristic was guessing at.
    #[test]
    fn a_class_counted_not_far_under_the_parents_edges_keeps_the_scope_join() {
        let s = shape("Task", vec![flag("type", "test://type", "test://task")]);
        let (conformance, _) = build_query_patterns(
            &s,
            &scoped_query(),
            Some(&Counted {
                members: 200,
                edges: 5,
            }),
        );
        assert!(
            conformance.lines().any(|l| l
                .trim_start()
                .starts_with("<test://parent> <test://holds> ?source ."))
                && !conformance.contains("FILTER EXISTS { <test://parent>"),
            "200 members under 5 edges join:\n{conformance}"
        );

        let (conformance, _) = build_query_patterns(
            &s,
            &scoped_query(),
            Some(&RefusedCounted {
                members: 200,
                edges: 5,
            }),
        );
        assert!(
            !conformance.contains("FILTER EXISTS { <test://parent>"),
            "a counted class joins whatever form its member test takes:\n{conformance}"
        );
    }

    /// A counted class probes while its members stay under a tenth of the
    /// parent's edges — the member side is then the smaller enumeration for
    /// sure. At exactly a tenth the join stays.
    #[test]
    fn a_class_counted_far_under_the_parents_edges_probes_scope_membership_per_row() {
        let s = shape("Task", vec![flag("type", "test://type", "test://task")]);
        for (edges, probes) in [(50, false), (51, true)] {
            let (conformance, _) =
                build_query_patterns(&s, &scoped_query(), Some(&Counted { members: 5, edges }));
            assert_eq!(
                conformance.contains("FILTER EXISTS { <test://parent>"),
                probes,
                "5 members under {edges} edges:\n{conformance}"
            );
        }
    }

    /// A refused and uncounted class keeps the join under a parent counted
    /// within the probe's edge bound: its member side is the size no index
    /// answers, and a bounded enumeration is the read not to pay a probe per
    /// row for.
    #[test]
    fn a_refused_class_under_a_counted_small_parent_keeps_the_scope_join() {
        let s = shape("Task", vec![flag("type", "test://type", "test://task")]);
        for edges in [0, PROBE_EDGE_LIMIT] {
            let (conformance, _) =
                build_query_patterns(&s, &scoped_query(), Some(&RefusedEdges(Some(edges))));
            assert!(
                conformance.lines().any(|l| l
                    .trim_start()
                    .starts_with("<test://parent> <test://holds> ?source ."))
                    && !conformance.contains("FILTER EXISTS { <test://parent>"),
                "edges {edges}: a refused class under a bounded parent joins:\n{conformance}"
            );
        }
    }

    /// Past the edge bound — or with no count to take — the refused class
    /// probes per member, the plan it always took.
    #[test]
    fn a_refused_class_under_a_big_parent_probes_scope_membership_per_row() {
        let s = shape("Task", vec![flag("type", "test://type", "test://task")]);
        for edges in [Some(PROBE_EDGE_LIMIT + 1), None] {
            let (conformance, _) =
                build_query_patterns(&s, &scoped_query(), Some(&RefusedEdges(edges)));
            assert!(
                conformance.contains("FILTER EXISTS { <test://parent> <test://holds> ?source ."),
                "edges {edges:?}: a refused class under a big parent probes:\n{conformance}"
            );
        }
    }
}
