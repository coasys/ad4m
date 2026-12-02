//! The id phase from the scope index: the fast path of a paged query.
//!
//! The two-phase plan first asks the store for one page of instance ids, in
//! order, then hydrates those ids. For the most common page (the newest N
//! instances of a class, or of a class under one parent) the first query
//! groups every instance by its earliest link of the class's probe and sorts
//! them all, so its cost grows with the class. The scope index
//! ([`crate::perspectives::scope_index`]) keeps these lists sorted already, so
//! the page is one seek and a scan of N entries.
//!
//! [`index_page`] gives the ids the SPARQL id phase would give, or `None` when
//! the query is not one the index answers exactly. Then the caller runs the
//! SPARQL id phase as before. Hydration is the same on both paths.
//!
//! [`union_index_page`] does the same for a query over an abstract class, or over the same
//! concrete classes by name. That query sorts on the creation time of a record, with the id
//! ascending for equal times. The scopes of the abstract class hold the creation time. The
//! conditions below apply, with these differences:
//!
//! - `order` is absent (oldest first), `timestamp` or `createdAt`. `updatedAt` goes to SPARQL.
//! - Each shape reads the links that its rule holds, and the classes of the shapes are all the
//!   concrete classes of one abstract class in the type rules.
//! - A `count` over more than one parent scope goes to SPARQL: these scopes give no total.
//!
//! # When the index answers
//!
//! All of these must hold. Each one makes the index read equal the SPARQL
//! read:
//!
//! - The id phase sorts by the reifier timestamp (`order` absent, or one
//!   timestamp synonym, ascending or descending), and the store applies the
//!   window (no per-anchor limit, no walk, no filter after hydration).
//! - `limit` is set and not 0, and `offset` is at most [`MAX_INDEX_OFFSET`].
//! - No `after` cursor: the index pages by offset only.
//! - No `where`, and `includeUnverified` is not `true`: the index holds
//!   members by verified links only.
//! - `linkStatus` is absent (the view of `Shared` and `Local` links) or
//!   `shared` (the view of `Shared` links). `local` goes to SPARQL: the type
//!   index has no view of it.
//! - The type rules of the store hold the class of this shape.
//! - The SPARQL path orders by the probe of that rule (its first flag triple,
//!   else its first required predicate), and the shape's conformance is the
//!   triples of the rule.
//! - No member of the class has a timestamp that is not canonical: then the
//!   index's time order and SPARQL's string order agree.
//! - No type rule changed while the index was read, and no write ran.
//! - The parent is absent (the class scope), `{ id, predicate }`,
//!   `{ model, id, field }` with a field (one `Under` scope), or `{ id }` over
//!   containment (one `Under` scope per containment edge whose holder check
//!   passes on `id`). A traversal or a model scope without a field goes to
//!   SPARQL.
//!
//! # Order and ties
//!
//! SPARQL sorts by the earliest probe time, then by IRI ascending. The index
//! sorts by the earliest probe time, then by `seq`. The two differ only inside
//! one millisecond. So the read takes the first `offset + limit` entries and
//! then every entry with the same millisecond as the last one, and sorts what
//! it read by time and IRI before it cuts the window. A millisecond that holds
//! more than [`MAX_TIE_READ`] extra entries (a bulk import) goes to SPARQL.
//!
//! # Offset, not cursors
//!
//! A query names its window with `offset` and `limit`; it cannot carry a scope
//! cursor ([`crate::perspectives::scope_index::Cursor`]) yet, because that is a
//! change to the RPC contract and the SDK. An index read with an offset scans
//! the skipped entries, so its cost grows with the offset. Up to
//! [`MAX_INDEX_OFFSET`] that scan is still far cheaper than the SPARQL id
//! phase; past it the query goes to SPARQL, which costs the same at any
//! offset. Infinite scroll asks for small offsets first and seldom goes far.

use deno_core::anyhow::Error;
use serde_json::Value;
use std::collections::{BTreeSet, HashMap};
use std::sync::Arc;

use super::containment::{edge_patterns, has_child_only, ContainmentEdge};
use super::sparql_builder::{instance_link_predicates, LinkGuard};
use super::types::{
    ContainedScope, ModelQueryInput, ModelShape, OrderDirection, Scope as QueryScope,
    ShapeProperty, SortKey, SparqlPagination,
};
use super::utils::{emittable_iri, validate_iri};
use crate::perspectives::scope_index::{class_key, ClassId, MemberKey, Scope};
use crate::perspectives::sparql_store::type_index::{self, ClassRule};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::perspectives::subject_classes_of::required_triples;
use crate::types::LinkStatus;

/// The largest `offset` the index serves. See the module documentation.
pub(super) const MAX_INDEX_OFFSET: usize = 1000;

/// The most entries one millisecond may add past the window. See the module
/// documentation.
pub(super) const MAX_TIE_READ: usize = 10_000;

/// The most entries [`read_scope`] reserves room for before it reads: a
/// larger window grows the list as it reads.
const MAX_RESERVE: usize = 1024;

/// A page of ids from the index.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct IndexPage {
    /// The page, in the query's order.
    pub ids: Vec<String>,
    /// The number of instances in the whole scope, when the index knows it
    /// (one scope). `None` for a union of scopes: the caller counts it.
    pub total: Option<usize>,
}

/// The ids of `query`'s page from the scope index, or `None` when the index
/// does not answer this query exactly (see the module documentation).
///
/// `pagination` is the id phase's plan. The caller passes it only when the
/// store applies the window: no per-anchor limit, no walk, no filter after
/// hydration.
pub(super) fn index_page(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    query: &ModelQueryInput,
    pagination: &SparqlPagination,
) -> Result<Option<IndexPage>, Error> {
    // A stop that fired already fails the query, as on the SPARQL path, also
    // when the page needs no SPARQL read.
    if let Some(err) = stop.stopped_err("query") {
        return Err(err);
    }
    let Some(guard) = Guard::open(store) else {
        return Ok(None);
    };
    let Some((rule, view)) = indexed_rule(store, shape, query, pagination) else {
        return Ok(None);
    };
    let Some(limit) = pagination.limit else {
        return Ok(None);
    };
    let window = Window {
        newest_first: pagination.direction == OrderDirection::DESC,
        offset: pagination.offset.unwrap_or(0),
        limit,
        // The caller counts.
        needs_total: false,
    };
    let class = class_key(view, &rule.class);
    read_page(stop, store, guard, &class, query, window)
}

/// The ids of the page of a query over several classes, in the union's order (creation time,
/// then id ascending), or `None` when the index does not answer it exactly. `shapes` are the
/// shapes (or views) the union reads.
///
/// The index answers when the classes of `shapes` are the concrete classes of one abstract
/// class of the type rules, each shape reads what its rule says, and the query names a window
/// (`limit`, `offset`) in creation-time order. The other conditions are those of
/// [`index_page`]. Several scopes give no total, so a query that asks for `count` goes to
/// SPARQL then.
pub(crate) fn union_index_page(
    stop: &EvalStop,
    store: &SparqlStore,
    shapes: &[Arc<ModelShape>],
    query: &ModelQueryInput,
) -> Result<Option<IndexPage>, Error> {
    if let Some(err) = stop.stopped_err("query") {
        return Err(err);
    }
    let Some(guard) = Guard::open(store) else {
        return Ok(None);
    };
    let Some(limit) = query.limit else {
        return Ok(None);
    };
    let offset = query.offset.unwrap_or(0);
    let newest_first = match query.order.as_deref() {
        None | Some([]) => false,
        Some([(key, direction)]) if matches!(key.as_str(), "timestamp" | "createdAt") => {
            *direction == OrderDirection::DESC
        }
        Some(_) => return Ok(None),
    };
    if query.after.is_some() {
        return Ok(None);
    }
    let Some(view) = indexed_view(query, limit, offset) else {
        return Ok(None);
    };
    let rules = store.type_rules();
    let mut classes: BTreeSet<&str> = BTreeSet::new();
    for shape in shapes {
        let Some(rule) = rules.classes.iter().find(|r| r.class == shape.target_class) else {
            return Ok(None);
        };
        if !union_serves(shape, rule) {
            return Ok(None);
        }
        classes.insert(&shape.target_class);
    }
    let Some(abstract_class) = rules.abstract_over(&classes) else {
        return Ok(None);
    };
    let class = class_key(view, abstract_class);
    let window = Window {
        newest_first,
        offset,
        limit,
        needs_total: query.count == Some(true),
    };
    read_page(stop, store, guard, &class, query, window)
}

/// The state of the index before a page is read. Both are read before the rule is checked,
/// and compared after the reads. Installing a rule (and building it) raises the epoch and not
/// the write generation. Every index write raises the generation before the writer lock is
/// released (see `SparqlStore::settled_write_generation`); a clear raises it before it empties
/// the index, after it marks every class not ready, so a clear the reads can see changes the
/// generation after this.
#[derive(Clone, Copy)]
struct Guard {
    epoch: u64,
    generation: u64,
}

impl Guard {
    fn open(store: &SparqlStore) -> Option<Self> {
        let epoch = store.scope_index_epoch()?;
        Some(Guard {
            epoch,
            generation: store.write_generation(),
        })
    }

    /// Whether no write ran and no rule changed since [`Guard::open`].
    fn holds(self, store: &SparqlStore) -> Result<bool, Error> {
        Ok(store.settled_write_generation()? == Some(self.generation)
            && store.scope_index_epoch() == Some(self.epoch))
    }
}

/// The window of a page.
struct Window {
    newest_first: bool,
    offset: usize,
    limit: usize,
    /// Decline a page whose total the index does not know.
    needs_total: bool,
}

/// The page of `class` (a class key) in the parent scope of `query`.
fn read_page(
    stop: &EvalStop,
    store: &SparqlStore,
    guard: Guard,
    class: &str,
    query: &ModelQueryInput,
    window: Window,
) -> Result<Option<IndexPage>, Error> {
    let Window {
        newest_first,
        offset,
        limit,
        needs_total,
    } = window;
    let Some(scopes) = scopes_of(stop, store, class, query)? else {
        return Ok(None);
    };
    // A union of scopes has no total.
    if needs_total && scopes.len() > 1 {
        return Ok(None);
    }
    #[cfg(test)]
    before_reads(store);
    // Each read below takes its own snapshot of the store.
    let reader = store.scope_reader();
    let class_id = ClassId::of(class);
    let noncanonical = reader.noncanonical(class_id)?;
    if noncanonical != 0 {
        if store.scope_index_first_noncanonical(class_id) {
            log::warn!(
                "Scope index: class '{class}' has {noncanonical} member(s) without an exact \
                 time; its queries use the SPARQL path"
            );
        }
        return Ok(None);
    }
    // A window past `usize::MAX` goes to SPARQL.
    let Some(need) = offset.checked_add(limit) else {
        return Ok(None);
    };

    // Every scope's first `need` entries and its boundary millisecond. The
    // same member has the same key in every scope of its class.
    let mut read: HashMap<String, MemberKey> = HashMap::new();
    for scope in &scopes {
        if let Some(err) = stop.stopped_err("query") {
            return Err(err);
        }
        let Some(entries) = read_scope(store, scope, newest_first, need)? else {
            return Ok(None);
        };
        read.extend(entries);
    }
    let mut members: Vec<(String, MemberKey)> = read.into_iter().collect();
    members.sort_by(|(a_id, a), (b_id, b)| {
        let by_time = if newest_first {
            b.t_ms().cmp(&a.t_ms())
        } else {
            a.t_ms().cmp(&b.t_ms())
        };
        by_time.then_with(|| a_id.cmp(b_id))
    });
    let ids = members
        .into_iter()
        .skip(offset)
        .take(limit)
        .map(|(id, _)| id)
        .collect();
    let total = match scopes.as_slice() {
        [] => Some(0),
        [one] => Some(reader.count(one)?.max(0) as usize),
        _ => None,
    };
    #[cfg(test)]
    after_reads(store);
    // The guards above ran before the reads. A write during them (a flag time
    // outside the executor's form, even one removed again), or a rule
    // installed (even one replaced and installed again), means what was read
    // may not answer this query: the caller's SPARQL id phase does.
    if !guard.holds(store)? {
        return Ok(None);
    }
    #[cfg(test)]
    PAGES_SERVED.with(|n| n.set(n.get() + 1));
    Ok(Some(IndexPage { ids, total }))
}

#[cfg(test)]
thread_local! {
    /// Pages [`index_page`] gave on this thread, so a test can tell which
    /// path answered a query.
    pub(super) static PAGES_SERVED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    /// Fires in [`index_page`] after its reads and before the guards re-check
    /// them, so a test can commit what a concurrent write would.
    pub(super) static AFTER_READS: std::cell::RefCell<Option<Box<dyn FnOnce(&SparqlStore)>>> =
        std::cell::RefCell::new(None);
    /// Fires in [`index_page`] after the rule check and before its reads, so
    /// a test can start what a concurrent write would.
    pub(super) static BEFORE_READS: std::cell::RefCell<Option<Box<dyn FnOnce(&SparqlStore)>>> =
        std::cell::RefCell::new(None);
}

/// Fire the hook a test armed (see [`BEFORE_READS`]).
#[cfg(test)]
fn before_reads(store: &SparqlStore) {
    BEFORE_READS.with(|h| {
        if let Some(hook) = h.borrow_mut().take() {
            hook(store);
        }
    });
}

/// Fire the hook a test armed (see [`AFTER_READS`]).
#[cfg(test)]
fn after_reads(store: &SparqlStore) {
    AFTER_READS.with(|h| {
        if let Some(hook) = h.borrow_mut().take() {
            hook(store);
        }
    });
}

/// The first `need` entries of `scope` in the order asked, plus every later
/// entry in the last one's millisecond. `None` when that millisecond holds
/// more than [`MAX_TIE_READ`] entries past `need`.
fn read_scope(
    store: &SparqlStore,
    scope: &Scope,
    newest_first: bool,
    need: usize,
) -> Result<Option<Vec<(String, MemberKey)>>, Error> {
    let reader = store.scope_reader();
    // `need` comes from the caller's limit: reserve for a page, not for it.
    let mut out: Vec<(String, MemberKey)> = Vec::with_capacity(need.min(MAX_RESERVE));
    for item in reader.entries(scope.id(), None, None, newest_first) {
        let (member, key) = item?;
        if out.len() >= need {
            let boundary = out.last().map(|(_, k)| k.t_ms());
            if boundary != Some(key.t_ms()) {
                break;
            }
            if out.len() >= need.saturating_add(MAX_TIE_READ) {
                return Ok(None);
            }
        }
        out.push((member, key));
    }
    Ok(Some(out))
}

/// The view of the type index the query reads, when the conditions on the query that do not
/// depend on its order hold (see the module documentation).
fn indexed_view(query: &ModelQueryInput, limit: usize, offset: usize) -> Option<&'static str> {
    if limit == 0 || offset > MAX_INDEX_OFFSET {
        return None;
    }
    if query.where_clause.as_ref().is_some_and(|w| !w.is_empty())
        || query.include_unverified == Some(true)
        || query.walked.is_some()
    {
        return None;
    }
    // The type index has a view of Shared links and a view of all links. A query for Local
    // links only has no view.
    match query.link_status {
        None => Some(type_index::ALL_GRAPH),
        Some(LinkStatus::Shared) => Some(type_index::SHARED_GRAPH),
        Some(LinkStatus::Local) => None,
    }
}

/// The type-index rule of the class and the view the query reads, when every condition on
/// the query and the shape holds (all but the parent and the noncanonical count).
fn indexed_rule(
    store: &SparqlStore,
    shape: &ModelShape,
    query: &ModelQueryInput,
    pagination: &SparqlPagination,
) -> Option<(ClassRule, &'static str)> {
    if !matches!(pagination.sort_key, SortKey::Timestamp) {
        return None;
    }
    let view = indexed_view(query, pagination.limit?, pagination.offset.unwrap_or(0))?;
    let order_is_time = match &query.order {
        None => true,
        Some(order) => {
            order.len() == 1
                && matches!(order[0].0.as_str(), "timestamp" | "createdAt" | "updatedAt")
        }
    };
    if !order_is_time || shape.target_class.is_empty() {
        return None;
    }
    let rule = store.type_rule(&shape.target_class)?;
    index_serves(shape, &rule).then_some((rule, view))
}

/// The type rule of `class` (a target class IRI) with the shape `shape`, or `None` when the
/// shape has a predicate that is not an IRI.
pub(crate) fn class_rule(class: String, shape: &ModelShape) -> Option<ClassRule> {
    let mut rule = ClassRule {
        class,
        hydrated: instance_link_predicates(shape)
            .into_iter()
            .map(str::to_string)
            .collect(),
        local: shape
            .properties
            .iter()
            .filter(|p| p.local && !p.predicate.is_empty())
            .map(|p| p.predicate.clone())
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect(),
        ..ClassRule::default()
    };
    for (predicate, value) in required_triples(shape)? {
        match value {
            Some(value) => rule.flags.push((predicate, value)),
            None => rule.required.push(predicate),
        }
    }
    Some(rule)
}

/// Whether a union reads of `shape` what `rule` holds: the same conformance triples, and the
/// same links for the creation time.
fn union_serves(shape: &ModelShape, rule: &ClassRule) -> bool {
    conformance_is_rule(shape, rule)
        && class_rule(rule.class.clone(), shape)
            .is_some_and(|r| r.hydrated == rule.hydrated && r.local == rule.local)
}

/// Whether the index can answer queries of `shape` under `rule`: the SPARQL path orders by
/// the probe the rule orders by, and the shape's conformance is the triples of the rule. A
/// shape that fails this always goes to SPARQL.
pub(crate) fn index_serves(shape: &ModelShape, rule: &ClassRule) -> bool {
    probe_is_rule(shape, rule) && conformance_is_rule(shape, rule)
}

/// The `(predicate, flag value)` of every triple of the rule.
fn rule_triples(rule: &ClassRule) -> Vec<(String, Option<String>)> {
    let mut triples: Vec<(String, Option<String>)> = rule
        .flags
        .iter()
        .map(|(p, v)| (p.clone(), Some(v.clone())))
        .chain(rule.required.iter().map(|p| (p.clone(), None)))
        .collect();
    triples.sort();
    triples
}

/// The probe of the rule: its first flag, else its first required predicate.
fn rule_probe(rule: &ClassRule) -> Option<(String, Option<String>)> {
    rule.flags
        .first()
        .map(|(p, v)| (p.clone(), Some(v.clone())))
        .or_else(|| rule.required.first().map(|p| (p.clone(), None)))
}

/// Whether the SPARQL id phase's timestamp probe reads the probe of `rule` (the same choice
/// as `sparql_builder::build_timestamp_probe`).
fn probe_is_rule(shape: &ModelShape, rule: &ClassRule) -> bool {
    let probe = shape
        .properties
        .iter()
        .find(|p| {
            p.is_flag
                && p.initial_value.as_deref().is_some_and(emittable_iri)
                && validate_iri(&p.predicate).is_ok()
        })
        .map(|p| (p.predicate.clone(), p.initial_value.clone()))
        .or_else(|| {
            shape
                .properties
                .iter()
                .find(|p| {
                    p.is_required && !p.predicate.is_empty() && validate_iri(&p.predicate).is_ok()
                })
                .map(|p| (p.predicate.clone(), None))
        });
    probe.is_some() && probe == rule_probe(rule)
}

/// Whether the shape's conformance patterns are the triples of `rule` (the same tiers as
/// `sparql_builder::shape_conformance_patterns`): every required property with a valid
/// predicate, else the first property with an initial value.
fn conformance_is_rule(shape: &ModelShape, rule: &ClassRule) -> bool {
    let as_triple = |p: &ShapeProperty| {
        (
            p.predicate.clone(),
            (p.is_flag && p.initial_value.is_some()).then(|| p.initial_value.clone().unwrap()),
        )
    };
    let mut required: Vec<(String, Option<String>)> = shape
        .properties
        .iter()
        .filter(|p| p.is_required && validate_iri(&p.predicate).is_ok())
        .map(as_triple)
        .collect();
    if required.is_empty() {
        required = shape
            .properties
            .iter()
            .find(|p| p.initial_value.is_some() && validate_iri(&p.predicate).is_ok())
            .map(|p| vec![(p.predicate.clone(), p.initial_value.clone())])
            .unwrap_or_default();
    }
    required.sort();
    required.dedup();
    !required.is_empty() && required == rule_triples(rule)
}

/// The scopes whose union is the query's parent scope, or `None` when the
/// parent is not one the index holds.
fn scopes_of(
    stop: &EvalStop,
    store: &SparqlStore,
    class: &str,
    query: &ModelQueryInput,
) -> Result<Option<Vec<Scope>>, Error> {
    let under_scope = |id: &str, predicate: &str| Scope::Under {
        class: class.to_string(),
        parent: id.to_string(),
        relation: predicate.to_string(),
    };
    let Some(parent) = &query.parent else {
        return Ok(Some(vec![Scope::Class {
            class: class.to_string(),
        }]));
    };
    let under = |id: &str, predicate: &str| -> Option<Vec<Scope>> {
        (emittable_iri(id) && emittable_iri(predicate)).then(|| vec![under_scope(id, predicate)])
    };
    match parent {
        QueryScope::Raw { id, predicate } => Ok(under(id, predicate)),
        QueryScope::Model {
            id,
            field: Some(field),
            ..
        } => Ok(under(id, field)),
        QueryScope::Contained(ContainedScope { id }) => {
            if !emittable_iri(id) {
                return Ok(None);
            }
            let edges = query.containment.clone().unwrap_or_else(has_child_only);
            let mut scopes = Vec::new();
            for edge in edges.iter() {
                if !emittable_iri(&edge.predicate) {
                    return Ok(None);
                }
                if holds_through(stop, store, edge, id, LinkGuard::of(query))? {
                    scopes.push(under_scope(id, &edge.predicate));
                }
            }
            Ok(Some(scopes))
        }
        QueryScope::Model { field: None, .. } | QueryScope::Traverse { .. } => Ok(None),
    }
}

/// Whether `id` can hold children through `edge`: always for an edge any
/// node holds through (`has_child`), else when `id` holds at least one node
/// through the edge with its holder check. The holder check reads only `id`,
/// so when one child passes it, the edge's children under `id` are exactly the
/// `Under` scope of its predicate.
fn holds_through(
    stop: &EvalStop,
    store: &SparqlStore,
    edge: &ContainmentEdge,
    id: &str,
    guard: LinkGuard,
) -> Result<bool, Error> {
    if edge.holder.is_none() {
        return Ok(true);
    }
    let sparql = format!(
        "SELECT ?_held WHERE {{ {} }} LIMIT 1",
        edge_patterns(edge, 0, &format!("<{id}>"), "?_held", guard)
    );
    let rows: Vec<Value> = serde_json::from_str(&store.query(stop, &sparql)?)?;
    Ok(!rows.is_empty())
}
