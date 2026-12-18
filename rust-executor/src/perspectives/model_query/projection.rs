//! Projection resolution for lightweight relation aggregations.
//!
//! Projections (keys prefixed with `$` in the TS query) compute per-instance
//! counts or filtered lists over a relation predicate without fully hydrating
//! the related instances.  Each projection produces a single grouped SPARQL
//! query that runs against the store and attaches results to the parent
//! instances.
//!
//! Two modes are supported:
//! - **Count** (`count: true`) — attaches an integer count per parent.
//! - **List** (`count: false`) — attaches an array of target IRIs per parent,
//!   optionally ordered and limited.
//!
//! Projections can also filter by target properties (via `where`) and by
//! reifier metadata (author/timestamp).

use serde_json::Value;
use std::collections::{BTreeMap, HashMap, HashSet};

use super::sparql_builder::LinkGuard;
use super::types::{
    ModelQueryInput, ModelShape, OrderDirection, ProjectionInput, ShapeResolver, WhereCondition,
};
use super::utils::{
    escape_sparql_string, format_literal_number, looks_like_absolute_iri, validate_iri,
    values_or_str_filter,
};

const XSD_STRING: &str = "http://www.w3.org/2001/XMLSchema#string";
const XSD_INTEGER: &str = "http://www.w3.org/2001/XMLSchema#integer";
const XSD_DECIMAL: &str = "http://www.w3.org/2001/XMLSchema#decimal";
const XSD_BOOLEAN: &str = "http://www.w3.org/2001/XMLSchema#boolean";

/// Render a finite f64 as a typed-literal SPARQL term, mirroring the storage
/// layer's `xsd:integer` / `xsd:decimal` split.
fn typed_number_literal(n: f64) -> Option<String> {
    let s = format_literal_number(n)?;
    let dt = if n.fract() == 0.0 && n.abs() < (i64::MAX as f64) {
        XSD_INTEGER
    } else {
        XSD_DECIMAL
    };
    Some(format!("\"{s}\"^^<{dt}>"))
}
use crate::perspectives::sparql_store::{timestamp_literal, EvalStop, SparqlStore};
use crate::types::LinkStatus;

/// Resolve all projections for a set of parent instances.
///
/// For each projection key, builds and executes a single grouped SPARQL
/// query that collects either counts or target IRI lists, then merges the
/// results into the instance objects.
///
/// When `proj.target_shape` is set, raw target IRIs are replaced with fully
/// hydrated model instances via a recursive `execute_model_query_inner` call
/// (one batch per projection key, eliminating TS-side round-trips). That call
/// inherits the parent query's `link_status` and `include_unverified`.
#[allow(clippy::too_many_arguments)] // projection resolution carries the query context plus its own inputs
pub(super) async fn resolve_projections(
    stop: &EvalStop,
    store: &SparqlStore,
    instances: &mut [Value],
    projections: &HashMap<String, ProjectionInput>,
    shape: &ModelShape,
    resolver: &dyn ShapeResolver,
    depth: u8,
    link_status: Option<&LinkStatus>,
    include_unverified: Option<bool>,
) -> Result<(), anyhow::Error> {
    if instances.is_empty() || projections.is_empty() {
        return Ok(());
    }

    let parent_ids: Vec<String> = instances
        .iter()
        .filter_map(|inst| inst["id"].as_str())
        .filter_map(|id| validate_iri(id).ok().map(|s| s.to_string()))
        .collect();

    if parent_ids.is_empty() {
        return Ok(());
    }

    let parent_constraint = values_or_str_filter("parent", &parent_ids);
    let guard = LinkGuard {
        status: link_status,
        include_unverified,
    };

    for (key, proj) in projections {
        let predicate = match shape.properties.iter().find(|p| p.name == proj.from) {
            Some(p) if !p.predicate.is_empty() => p.predicate.clone(),
            Some(_) => {
                log::warn!(
                    "IncludeProjection '{}': relation '{}' has empty predicate — skipping",
                    key,
                    proj.from
                );
                continue;
            }
            None => {
                log::warn!(
                    "IncludeProjection '{}': relation '{}' not found in shape class={} — skipping",
                    key,
                    proj.from,
                    crate::call_diag::field_value(&crate::call_diag::model::bounded(
                        &crate::perspectives::shacl_parser::class_name_of(&shape.target_class),
                        512
                    ))
                );
                continue;
            }
        };

        let safe_pred = match validate_iri(&predicate) {
            Ok(p) => p.to_string(),
            Err(_) => {
                log::warn!(
                    "IncludeProjection '{}': predicate '{}' is not a valid IRI — skipping",
                    key,
                    predicate
                );
                continue;
            }
        };

        // A projection's `where` names the counted records' properties, and
        // `author` there is the projected link's. A per-link `author` nested
        // under a property has no reading here, and this builder drops
        // operators it does not know, so it is refused rather than ignored.
        if proj.where_clause.as_ref().is_some_and(|wc| {
            wc.values()
                .any(|c| matches!(c, WhereCondition::Ops(o) if o.author.is_some()))
        }) {
            return Err(anyhow::anyhow!(
                "IncludeProjection '{key}': a nested `author` is not supported in a projection's \
                 `where`; use its top-level `author` for the projected link's author"
            ));
        }
        let where_patterns =
            build_projection_where_patterns(&with_where_target(proj, shape), resolver, guard);
        let reifier_patterns = build_projection_reifier_patterns(proj, &safe_pred);
        let verified = projection_verified_pattern(
            proj.transitive,
            !reifier_patterns.is_empty(),
            &safe_pred,
            guard,
        );

        // A transitive projection counts (or lists) everything reachable, which
        // is what "42 replies" on a collapsed branch means to a reader. The
        // query is already grouped per parent and already asked of every row at
        // once, so the whole cost is one character in the emitted path.
        //
        // It cannot be combined with a link-author or link-timestamp filter:
        // those match the reification of a single link, and a path is a
        // reachability test with no one link to reify. Refused rather than
        // ignored — silently counting the whole subtree when the caller asked
        // for "replies by this author" is a wrong number, not a loose one.
        let path = if proj.transitive { "+" } else { "" };
        if proj.transitive && !reifier_patterns.is_empty() {
            log::warn!(
                "IncludeProjection '{}': transitive projections cannot filter on link author or \
                 timestamp — a property path has no single link to reify. Skipping.",
                key
            );
            continue;
        }
        // For the same reason a path cannot be restricted to the links the
        // guard admits. Unless the guard is open, the walk is done here, one
        // guarded step at a time (#1120).
        let walked = if proj.transitive && !guard.is_open() {
            Some(walk_guarded(
                stop,
                store,
                &parent_ids,
                &safe_pred,
                &where_patterns,
                proj,
                guard,
            )?)
        } else {
            None
        };

        if let Some(pairs) = walked.as_ref().filter(|_| proj.count) {
            for inst in instances.iter_mut() {
                if let Some(obj) = inst.as_object_mut() {
                    let id = obj.get("id").and_then(|v| v.as_str()).unwrap_or("");
                    let cnt = pairs.iter().filter(|(p, _)| p == id).count() as u64;
                    obj.insert(key.clone(), Value::Number(cnt.into()));
                }
            }
        } else if proj.count {
            let sparql = format!(
                concat!(
                    "SELECT ?parent (COUNT(DISTINCT ?t) AS ?n) WHERE {{\n",
                    "    {parent_constraint}\n",
                    "    ?parent <{safe_pred}>{path} ?t .\n",
                    "{where_patterns}",
                    "{reifier_patterns}",
                    "{verified}",
                    "}} GROUP BY ?parent"
                ),
                parent_constraint = parent_constraint,
                safe_pred = safe_pred,
                path = path,
                where_patterns = where_patterns,
                reifier_patterns = reifier_patterns,
                verified = verified,
            );

            let result_json = store.query(stop, &sparql)?;
            let rows: Vec<Value> = serde_json::from_str(&result_json)?;

            let mut count_map: HashMap<String, u64> = HashMap::new();
            for row in &rows {
                let parent = row["parent"].as_str().unwrap_or("").to_string();
                let n: u64 = row["n"]
                    .as_str()
                    .and_then(|s| s.parse().ok())
                    .or_else(|| row["n"].as_u64())
                    .unwrap_or(0);
                count_map.insert(parent, n);
            }

            for inst in instances.iter_mut() {
                if let Some(obj) = inst.as_object_mut() {
                    let id = obj
                        .get("id")
                        .and_then(|v| v.as_str())
                        .unwrap_or("")
                        .to_string();
                    let cnt = count_map.get(&id).copied().unwrap_or(0);
                    obj.insert(key.clone(), Value::Number(cnt.into()));
                }
            }
        } else {
            let order_clause = build_projection_order_clause(proj);

            let sparql = format!(
                concat!(
                    "SELECT ?parent ?t WHERE {{\n",
                    "    {parent_constraint}\n",
                    "    ?parent <{safe_pred}>{path} ?t .\n",
                    "{where_patterns}",
                    "{reifier_patterns}",
                    "{verified}",
                    "}}{order_clause}"
                ),
                parent_constraint = parent_constraint,
                safe_pred = safe_pred,
                path = path,
                where_patterns = where_patterns,
                reifier_patterns = reifier_patterns,
                verified = verified,
                order_clause = order_clause,
            );

            let rows: Vec<Value> = match walked {
                Some(pairs) => pairs
                    .into_iter()
                    .map(|(parent, t)| serde_json::json!({ "parent": parent, "t": t }))
                    .collect(),
                None => serde_json::from_str(&store.query(stop, &sparql)?)?,
            };

            // Collapse duplicate targets per parent.
            //
            // Only reachable when the projection filters on `author` or
            // `timestamp`: `build_projection_reifier_patterns` then joins the
            // reifier, and a triple asserted twice by the same author carries two
            // reifiers, so it matches twice. Without the filter the query selects
            // the direct triple alone and RDF set semantics have already
            // deduplicated it.
            //
            // The `count: true` branch above answers `COUNT(DISTINCT ?t)`, so
            // without this a filtered projection's list disagreed with the count
            // of the very same relation.
            //
            // Retaining the first sighting preserves `order_clause`'s ordering.
            let mut list_map: HashMap<String, Vec<Value>> = HashMap::new();
            let mut seen_per_parent: HashMap<String, std::collections::HashSet<String>> =
                HashMap::new();
            for row in &rows {
                if let Some(parent) = row["parent"].as_str() {
                    let t = row["t"]
                        .as_str()
                        .map(|s| Value::String(s.to_string()))
                        .unwrap_or(Value::Null);
                    if let Some(key) = t.as_str() {
                        if !seen_per_parent
                            .entry(parent.to_string())
                            .or_default()
                            .insert(key.to_string())
                        {
                            continue;
                        }
                    }
                    list_map.entry(parent.to_string()).or_default().push(t);
                }
            }

            // ----------------------------------------------------------------
            // 4. If a target class is named, hydrate raw IRIs → full model
            //    instances in-process — no TS round-trip required. The
            //    target shape is resolved through the in-perspective
            //    `ShapeResolver` (cache-backed since PR #827), which keeps
            //    SHACL the single source of truth across the recursion.
            // ----------------------------------------------------------------
            if let Some(ref target_class) = proj.target_class_name {
                if !proj.count && !target_class.is_empty() {
                    if let Ok(target_shape) = resolver.get_shape(target_class) {
                        // Collect all unique raw IRI strings.
                        let mut seen = std::collections::HashSet::new();
                        let mut all_ids: Vec<String> = Vec::new();
                        for vals in list_map.values() {
                            for v in vals {
                                if let Some(s) = v.as_str() {
                                    if seen.insert(s.to_string()) {
                                        all_ids.push(s.to_string());
                                    }
                                }
                            }
                        }

                        if !all_ids.is_empty() {
                            let mut sub_where = BTreeMap::new();
                            sub_where
                                .insert("id".to_string(), WhereCondition::StringArray(all_ids));
                            let sub_query = ModelQueryInput {
                                where_clause: Some(sub_where),
                                deep_query: Some(true),
                                link_status: link_status.cloned(),
                                include_unverified,
                                ..ModelQueryInput::default()
                            };

                            if let Ok(result) = Box::pin(super::query::execute_model_query_inner(
                                stop,
                                store,
                                &target_shape,
                                &sub_query,
                                resolver,
                                depth + 1,
                            ))
                            .await
                            {
                                let hydrated: HashMap<String, Value> = result
                                    .instances
                                    .into_iter()
                                    .filter_map(|inst| {
                                        let id = inst["id"].as_str()?.to_string();
                                        Some((id, inst))
                                    })
                                    .collect();

                                // Replace raw IRI strings with hydrated objects.
                                for vals in list_map.values_mut() {
                                    for v in vals.iter_mut() {
                                        if let Some(id) = v.as_str() {
                                            if let Some(obj) = hydrated.get(id) {
                                                *v = obj.clone();
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }

            for inst in instances.iter_mut() {
                if let Some(obj) = inst.as_object_mut() {
                    let id = obj
                        .get("id")
                        .and_then(|v| v.as_str())
                        .unwrap_or("")
                        .to_string();
                    let val = match proj.limit {
                        Some(1) => list_map
                            .get(&id)
                            .and_then(|v| v.first().cloned())
                            .unwrap_or(Value::Null),
                        Some(n) => Value::Array(
                            list_map
                                .get(&id)
                                .cloned()
                                .unwrap_or_default()
                                .into_iter()
                                .take(n)
                                .collect(),
                        ),
                        None => Value::Array(list_map.get(&id).cloned().unwrap_or_default()),
                    };
                    obj.insert(key.clone(), val);
                }
            }
        }
    }

    Ok(())
}

/// The projection to read a `where` against: `proj` itself, or, when it names
/// no target class, a copy naming the target `shape` declares for `from`.
///
/// The SDK leaves a projection under a polymorphic include untagged, because
/// the members are of several classes. `hydrate_polymorphic` runs each class's
/// members with that class's own shape, so `shape` here is the member's class
/// and its relation names the right target. Without one, every property
/// condition matched no predicate and was dropped: a count came back too high
/// and said nothing.
///
/// Only the `where` reads it. A list projection without a target stays a list
/// of IRIs rather than becoming hydrated records.
fn with_where_target<'a>(
    proj: &'a ProjectionInput,
    shape: &ModelShape,
) -> std::borrow::Cow<'a, ProjectionInput> {
    if proj.target_class_name.is_some() || proj.where_clause.is_none() {
        return std::borrow::Cow::Borrowed(proj);
    }
    match shape
        .include_relations
        .iter()
        .find(|r| r.name == proj.from && !r.target_class_name.is_empty())
    {
        Some(rel) => std::borrow::Cow::Owned(ProjectionInput {
            target_class_name: Some(rel.target().to_string()),
            ..proj.clone()
        }),
        None => std::borrow::Cow::Borrowed(proj),
    }
}

/// Build SPARQL where-clause patterns for a projection's `where` filter.
///
/// Translates property-level conditions (string, number, bool, array) into
/// `FILTER` expressions that constrain which targets are counted/listed.
/// Conditions on `id`/`base` filter on `?t` directly; conditions on
/// `author`/`timestamp` are handled by [`build_projection_reifier_patterns`]
/// instead.
pub(super) fn build_projection_where_patterns(
    proj: &ProjectionInput,
    resolver: &dyn ShapeResolver,
    guard: LinkGuard,
) -> String {
    let Some(ref wc) = proj.where_clause else {
        return String::new();
    };

    // Resolve the target class's shape through the perspective cache so we
    // can translate property names in the projection's where-clause into the
    // predicate IRIs they map to in the store. The second tuple element
    // records whether each property carries `resolveLanguage: "literal"` —
    // only that resolver stores deterministic `literal:*:` targets that we
    // can probe directly. Other resolvers wrap values in author-signed
    // expression IRIs, so we fall back to `fn/expression_data` for those.
    let (pred_lookup, resolution_failed) = if let Some(ref target_name) = proj.target_class_name {
        match resolver.get_shape(target_name) {
            Ok(target_shape) => {
                let mut map: HashMap<String, (String, bool)> = HashMap::new();
                for p in &target_shape.properties {
                    if !p.predicate.is_empty() {
                        map.insert(
                            p.name.clone(),
                            (p.predicate.clone(), p.is_deterministic_literal()),
                        );
                    }
                }
                for r in &target_shape.include_relations {
                    if !r.predicate.is_empty() {
                        map.insert(r.name.clone(), (r.predicate.clone(), false));
                    }
                }
                (map, false)
            }
            Err(e) => {
                log::warn!(
                    "Projection where-clause resolution failed for target '{target_name}': {e}"
                );
                (HashMap::<String, (String, bool)>::new(), true)
            }
        }
    } else {
        (HashMap::<String, (String, bool)>::new(), false)
    };

    // Fail closed when the projection has non-system property filters but
    // the target shape could not be resolved.  Silently emitting an empty
    // pred_lookup would drop those filters and unexpectedly broaden the
    // projection results.
    if resolution_failed {
        let has_property_filters = wc.keys().any(|k| {
            k != "id"
                && k != "base"
                && k != "author"
                && k != "timestamp"
                && k != "OR"
                && k != "AND"
                && k != "NOT"
        });
        if has_property_filters {
            return "    FILTER(false)\n".to_string();
        }
    }

    let mut patterns = Vec::new();
    let mut filter_idx = 0usize;
    // `?t <pred> object .`, kept only when a link the guard admits asserts it:
    // a withheld link on a target neither counts it nor lists it. Each
    // condition's reifier is named after its `?_pwN` variable.
    let triple = |var: &str, pred: &str, object: &str| {
        format!(
            "    ?t <{pred}> {object} .{}\n",
            guard.join(&format!("?{var}r"), "?t", &format!("<{pred}>"), object)
        )
    };

    for (prop_name, condition) in wc {
        // OR/AND/NOT combinators are not supported in projection where clauses
        // (projections use SPARQL, not the Rust post-filter path); skip silently.
        if prop_name == "OR" || prop_name == "AND" || prop_name == "NOT" {
            continue;
        }

        if prop_name == "id" || prop_name == "base" {
            match condition.eq_normalized() {
                WhereCondition::String(val) => {
                    let escaped = escape_sparql_string(val);
                    patterns.push(format!("    FILTER(STR(?t) = \"{escaped}\")\n"));
                }
                WhereCondition::StringArray(vals) => {
                    let list = vals
                        .iter()
                        .map(|v| format!("\"{}\"", escape_sparql_string(v)))
                        .collect::<Vec<_>>()
                        .join(", ");
                    patterns.push(format!("    FILTER(STR(?t) IN ({list}))\n"));
                }
                _ => {}
            }
            continue;
        }

        if prop_name == "author" || prop_name == "timestamp" {
            continue;
        }

        let (pred, is_literal_prop) = match pred_lookup.get(prop_name) {
            Some(v) => (v.0.clone(), v.1),
            None => continue,
        };

        if validate_iri(&pred).is_err() {
            continue;
        }

        let var = format!("_pw{filter_idx}");
        filter_idx += 1;

        match condition.eq_normalized() {
            WhereCondition::String(val) => {
                if is_literal_prop {
                    let escaped = escape_sparql_string(val);
                    let mut items = vec![format!("\"{escaped}\"^^<{XSD_STRING}>")];
                    if looks_like_absolute_iri(val) {
                        items.push(format!("<{val}>"));
                    }
                    patterns.push(format!("    VALUES ?{var} {{ {} }}\n", items.join(" ")));
                    patterns.push(triple(&var, &pred, &format!("?{var}")));
                } else {
                    let escaped = escape_sparql_string(val);
                    patterns.push(triple(&var, &pred, &format!("?{var}")));
                    patterns.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>(?{var}) = \"{escaped}\")\n",
                    ));
                }
            }
            WhereCondition::Bool(b) => {
                if is_literal_prop {
                    patterns.push(triple(&var, &pred, &format!("\"{b}\"^^<{XSD_BOOLEAN}>")));
                } else {
                    let bval = if *b { "true" } else { "false" };
                    patterns.push(triple(&var, &pred, &format!("?{var}")));
                    patterns.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>(?{var}) = \"{bval}\")\n",
                    ));
                }
            }
            WhereCondition::Number(n) => {
                if is_literal_prop {
                    if let Some(typed) = typed_number_literal(*n) {
                        patterns.push(triple(&var, &pred, &typed));
                    } else {
                        patterns.push("    FILTER(false)\n".to_string());
                    }
                } else {
                    patterns.push(triple(&var, &pred, &format!("?{var}")));
                    patterns.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>(?{var}) = \"{n}\")\n",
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
                    patterns.push(format!("    VALUES ?{var} {{ {} }}\n", items.join(" ")));
                    patterns.push(triple(&var, &pred, &format!("?{var}")));
                } else {
                    let list = vals
                        .iter()
                        .map(|v| format!("\"{}\"", escape_sparql_string(v)))
                        .collect::<Vec<_>>()
                        .join(", ");
                    patterns.push(triple(&var, &pred, &format!("?{var}")));
                    patterns.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>(?{var}) IN ({list}))\n",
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
                        patterns.push("    FILTER(false)\n".to_string());
                    } else {
                        patterns.push(format!("    VALUES ?{var} {{ {} }}\n", items.join(" ")));
                        patterns.push(triple(&var, &pred, &format!("?{var}")));
                    }
                } else {
                    let list = vals
                        .iter()
                        .map(|n| format!("\"{n}\""))
                        .collect::<Vec<_>>()
                        .join(", ");
                    patterns.push(triple(&var, &pred, &format!("?{var}")));
                    patterns.push(format!(
                        "    FILTER(<ad4m://fn/expression_data>(?{var}) IN ({list}))\n",
                    ));
                }
            }
            _ => {}
        }
    }

    patterns.join("")
}

/// Build an `ORDER BY` clause for a projection query.
///
/// Only `id`/`base` ordering is supported (ordering by `?t`).  Other
/// property-level ordering would require joining additional triples and
/// is not implemented for projections.
pub(super) fn build_projection_order_clause(proj: &ProjectionInput) -> String {
    let Some(ref order) = proj.order else {
        return String::new();
    };
    let terms: Vec<String> = order
        .iter()
        .filter_map(|(k, dir)| {
            if k == "id" || k == "base" {
                Some(match dir {
                    OrderDirection::ASC => "ASC(?t)".to_string(),
                    OrderDirection::DESC => "DESC(?t)".to_string(),
                })
            } else {
                None
            }
        })
        .collect();
    if terms.is_empty() {
        String::new()
    } else {
        let joined = terms.join(" ");
        format!("\nORDER BY {joined}")
    }
}

/// The query's [`LinkGuard`] for one projection's `?parent <predicate> ?t`
/// link: its `linkStatus` and #1113 verdict.
///
/// With an `author` / `timestamp` filter the query already joins that link's
/// reifier as `?_prj_reif`, so the checks are read off the same reifier: a
/// passing link by someone else must not stand in for the one the filter
/// matched. Without one, [`LinkGuard::join`] joins a reifier of its own; two
/// passing links over one target yield it twice, which `COUNT(DISTINCT ?t)`
/// and the list's per-parent deduplication absorb.
///
/// Empty for a transitive projection, which [`walk_guarded`] answers instead,
/// and when the guard is open.
pub(super) fn projection_verified_pattern(
    transitive: bool,
    joins_reifier: bool,
    safe_pred: &str,
    guard: LinkGuard,
) -> String {
    if transitive || guard.is_open() {
        String::new()
    } else if joins_reifier {
        format!("   {}\n", guard.on_reifier("?_prj_reif"))
    } else {
        format!(
            "   {}\n",
            guard.join("?_prj_link", "?parent", &format!("<{safe_pred}>"), "?t")
        )
    }
}

/// A transitive projection's `(parent, target)` pairs, reached over links the
/// guard admits only ([`super::query::guarded_reach`]), in the projection's
/// `order` and deduplicated.
///
/// A property path (`<p>+`) has no link per hop whose status or verdict it
/// could read, so the walk is done in Rust, one guarded step per depth. The
/// projection's `where` is applied afterwards to the reached targets, with the
/// same guarded patterns the non-transitive form uses.
fn walk_guarded(
    stop: &EvalStop,
    store: &SparqlStore,
    parent_ids: &[String],
    safe_pred: &str,
    where_patterns: &str,
    proj: &ProjectionInput,
    guard: LinkGuard,
) -> Result<Vec<(String, String)>, anyhow::Error> {
    let edge = super::containment::ContainmentEdge {
        predicate: safe_pred.to_string(),
        holder: None,
    };
    let mut pairs = super::query::guarded_reach(
        stop,
        store,
        parent_ids,
        std::slice::from_ref(&edge),
        super::types::ScopeDirection::Out,
        guard,
        None,
    )?;

    if !where_patterns.is_empty() && !pairs.is_empty() {
        let targets: Vec<String> = pairs
            .iter()
            .map(|(_, t)| t.clone())
            .collect::<std::collections::BTreeSet<_>>()
            .into_iter()
            .collect();
        let sparql = format!(
            "SELECT DISTINCT ?t WHERE {{\n    {}\n{where_patterns}}}",
            values_or_str_filter("t", &targets)
        );
        let rows: Vec<Value> = serde_json::from_str(&store.query(stop, &sparql)?)?;
        let passing: HashSet<&str> = rows.iter().filter_map(|r| r["t"].as_str()).collect();
        pairs.retain(|(_, t)| passing.contains(t.as_str()));
    }

    // `build_projection_order_clause` orders by `?t` alone; the same here.
    let direction = proj.order.as_ref().and_then(|order| {
        order
            .iter()
            .find(|(k, _)| k == "id" || k == "base")
            .map(|(_, d)| d)
    });
    match direction {
        Some(OrderDirection::ASC) => pairs.sort_by(|a, b| a.1.cmp(&b.1)),
        Some(OrderDirection::DESC) => pairs.sort_by(|a, b| b.1.cmp(&a.1)),
        None => {}
    }
    Ok(pairs)
}

/// Build SPARQL patterns that filter projection targets by reifier metadata.
///
/// When the projection's where clause includes `author` or `timestamp`
/// conditions, this generates triple patterns that join against the RDF 1.2
/// reifier (the statement that records who created the link and when).
pub(super) fn build_projection_reifier_patterns(proj: &ProjectionInput, safe_pred: &str) -> String {
    let Some(ref wc) = proj.where_clause else {
        return String::new();
    };

    let author_cond = wc.get("author");
    let timestamp_cond = wc.get("timestamp");

    if author_cond.is_none() && timestamp_cond.is_none() {
        return String::new();
    }

    let mut patterns = Vec::new();

    patterns.push(format!(
        "    ?_prj_reif <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<(?parent <{safe_pred}> ?t)>> .\n"
    ));

    if let Some(cond) = author_cond {
        patterns.push("    ?_prj_reif <ad4m://ontology/author> ?_prj_author .\n".to_string());
        if let WhereCondition::String(did) = cond {
            let escaped = escape_sparql_string(did);
            patterns.push(format!("    FILTER(STR(?_prj_author) = \"{escaped}\")\n"));
        }
    }

    if let Some(cond) = timestamp_cond {
        patterns.push("    ?_prj_reif <ad4m://ontology/timestamp> ?_prj_timestamp .\n".to_string());
        if let WhereCondition::String(ts) = cond {
            // By instant: the stored time is an `xsd:dateTime`.
            patterns.push(format!(
                "    FILTER(?_prj_timestamp = {})\n",
                timestamp_literal(ts)
            ));
        }
    }

    patterns.join("")
}
