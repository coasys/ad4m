//! The id phase from the scope index: the fast path of a paged query.
//!
//! The two-phase plan first asks the store for one page of instance ids, in
//! order, then hydrates those ids. For the most common page (the newest N
//! instances of a class, or of a class under one parent) the first query
//! groups every instance by its earliest flag link and sorts them all, so its
//! cost grows with the class. The scope index
//! ([`crate::perspectives::scope_index`]) keeps these lists sorted already, so
//! the page is one seek and a scan of N entries.
//!
//! [`index_page`] gives the ids the SPARQL id phase would give, or `None` when
//! the query is not one the index answers exactly. Then the caller runs the
//! SPARQL id phase as before. Hydration is the same on both paths.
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
//! - No `where` and no `linkStatus`.
//! - The links the index does not list name at most [`MAX_UNINDEXED_NODES`]
//!   nodes, and each of their members' times is a whole millisecond (see
//!   [Members the index does not list](#members-the-index-does-not-list)).
//! - The class has a flag, its rule in the index is the rule of this shape,
//!   and the class is ready.
//! - The SPARQL path orders by the same flag triple (its timestamp probe), and
//!   the membership rule of the class ([`membership_triples`]) is that flag
//!   triple alone: then the index's members are the instances a model query
//!   reads.
//! - No member of the class has a time that is not a whole millisecond (or not
//!   a time at all): the index orders by the millisecond, SPARQL by the
//!   instant.
//! - The parent is absent (the class scope), `{ id, predicate }`,
//!   `{ model, id, field }` with a field (one `Under` scope), or `{ id }` over
//!   containment (one `Under` scope per containment edge whose holder check
//!   passes on `id`). A traversal or a model scope without a field goes to
//!   SPARQL.
//!
//! # Order and ties
//!
//! SPARQL sorts by the earliest flag time, then by IRI ascending. The index
//! sorts by the earliest flag time, then by `seq`. The two differ only inside
//! one millisecond. So the read takes the first `offset + limit` entries and
//! then every entry with the same millisecond as the last one, and sorts what
//! it read by time and IRI before it cuts the window. A millisecond that holds
//! more than [`MAX_TIE_READ`] extra entries (a bulk import) goes to SPARQL.
//!
//! # Members the index does not list
//!
//! The index lists the members that admitted shared links make: the default
//! graph of the shared store. A read runs on the reader's dataset: the shared
//! store and the reader's private store (its `Local` links), each with its
//! admitted links, and with its unadmitted links too
//! (`ad4m://graph/unadmitted`) when the read includes them (`includeUnverified`,
//! or the perspective setting `includeUnverifiedByDefault`; the handle is
//! `SparqlStore::with_unadmitted`). The links the index does not list are the
//! private links of the read and the unadmitted shared links of the read.
//! They only add to the dataset, so they cannot take a member out of a scope;
//! they can add a member (a flag link, or a link from the parent with the
//! scope's relation) and make a member's earliest flag time earlier (a flag
//! link). The unindexed nodes are the nodes such links name: the subjects of
//! their flag links of the class, and the nodes their links from each scope's
//! parent with that scope's relation point at
//! ([`SparqlStore::unindexed_ends`]). Under a parent, a flagged node counts
//! only when the reader sees a link to it from the parent with the scope's
//! relation (a shared one included): a private member of another channel
//! costs a lookup, not a placing read. They are read from those links alone;
//! another agent's private store is never read. Every other member has the
//! place the index gives it. A holder check of a containment edge runs on the
//! reader's dataset, so a private or unadmitted link that makes the parent a
//! holder adds the edge's scope, as on the SPARQL path.
//!
//! The read places the unindexed nodes with the SPARQL id phase over them
//! alone ([`PLACE_CHUNK`] nodes per read, in a `VALUES` block; a node that is
//! not such an IRI sends the query to SPARQL), on the reader's dataset: it gives
//! the ones the query selects, with their earliest flag times. A time that is
//! not a whole millisecond goes to SPARQL, as for a shared member. Each
//! scope's read then takes `offset + limit + p` entries, `p` the number of
//! unindexed nodes (and the ties of the last millisecond), drops the unindexed
//! nodes' entries, adds the placed members, and sorts by time and IRI. That is
//! the SPARQL page: an entry that is not read has at least `offset + limit + p`
//! entries before it in its scope, of which at most `p` are unindexed nodes,
//! so at least `offset + limit` members of the reader's dataset come before
//! it. The total of one scope is its count plus the placed members that are
//! not in it.
//!
//! Placing costs about 60 to 100 microseconds per unindexed node on a RocksDB
//! store: with 10,000 of 100,000 messages private, the newest 20 under one
//! channel take 1.2 s on this path and 7.1 s on SPARQL
//! (`bench_newest_20_of_100k_with_local_messages`). More than
//! [`MAX_UNINDEXED_NODES`] unindexed nodes, private and unadmitted together, go
//! to SPARQL.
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

use anyhow::Error;
use serde_json::Value;
use std::collections::{HashMap, HashSet};

use super::containment::{edge_patterns, has_child_only, ContainmentEdge};
use super::sparql_builder::timestamp_ids_of;
use super::types::{
    ContainedScope, ModelQueryInput, ModelShape, OrderDirection, Scope as QueryScope,
    ShapeProperty, SortKey, SparqlPagination,
};
use super::utils::{emittable_iri, validate_iri};
use crate::perspectives::scope_index::writer::ClassRule;
use crate::perspectives::scope_index::{parse_timestamp, MemberKey, Readiness, Scope};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::perspectives::subject_classes_of::membership_triples;

/// The largest `offset` the index serves. See the module documentation.
pub(super) const MAX_INDEX_OFFSET: usize = 1000;

/// The most entries one millisecond may add past the window. See the module
/// documentation.
pub(super) const MAX_TIE_READ: usize = 10_000;

/// The most unindexed nodes (of private links and of unadmitted links
/// together) the index path places by a SPARQL read of their own. See the
/// module documentation.
pub(super) const MAX_UNINDEXED_NODES: usize = 20_000;

/// The unindexed nodes one SPARQL read of [`place_nodes`] places. The
/// store's join planner estimates a `VALUES` block by its rows and a pattern
/// with a bound subject and predicate (`<parent> <relation> ?source`) at 10, and
/// starts from the smallest: below 10 rows the read starts from the nodes and
/// costs tens of microseconds per node; from 10 rows on it may start from the
/// parent and scan its whole scope in every read.
const PLACE_CHUNK: usize = 8;

/// The most entries [`read_scope`] reserves room for before it reads: a
/// larger window grows the list as it reads.
const MAX_RESERVE: usize = 1024;

/// A page of ids from the index.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct IndexPage {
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
    // Both are read before the rule is checked, and compared after the reads.
    // Installing a rule (and building it) raises the epoch and not the write
    // generation. Every index write raises the generation before the writer
    // lock is released (see `SparqlStore::settled_write_generation`); a clear
    // raises it before it empties the index, after it marks every class not
    // ready, so a clear the reads can see changes the generation after this.
    let Some(epoch) = store.scope_index_epoch() else {
        return Ok(None);
    };
    let generation = store.write_generation();
    let Some(rule) = indexed_rule(store, shape, query, pagination) else {
        return Ok(None);
    };
    let Some(scopes) = scopes_of(stop, store, &rule, query)? else {
        return Ok(None);
    };
    #[cfg(test)]
    before_reads(store);
    // Each read below takes its own snapshot of the store.
    let reader = store.scope_reader();
    let noncanonical = reader.noncanonical(&rule.class)?;
    if noncanonical != 0 {
        if store.scope_index_first_noncanonical(&rule) {
            log::warn!(
                "Scope index: class '{}' has {noncanonical} member(s) whose flag timestamp is \
                 not in the executor's form; its queries use the SPARQL path",
                rule.class
            );
        }
        return Ok(None);
    }
    let offset = pagination.offset.unwrap_or(0);
    let Some(limit) = pagination.limit else {
        return Ok(None);
    };
    let newest_first = pagination.direction == OrderDirection::DESC;
    // A window past `usize::MAX` goes to SPARQL.
    let Some(need) = offset.checked_add(limit) else {
        return Ok(None);
    };
    let Some(unindexed) = unindexed_nodes(stop, store, &rule, &scopes)? else {
        return Ok(None);
    };
    // Their places on the reader's dataset, as the SPARQL id phase gives them.
    let Some(placed) = place_nodes(stop, store, shape, query, &unindexed)? else {
        return Ok(None);
    };

    // Every scope's first `need` entries past the unindexed nodes, and its
    // boundary millisecond. The same member has the same key in every scope
    // of its class. An unindexed node's entry gives way to its place on the
    // reader's dataset.
    let read_need = need.saturating_add(unindexed.len());
    let mut read: HashMap<String, u64> = HashMap::new();
    for scope in &scopes {
        if let Some(err) = stop.stopped_err("query") {
            return Err(err);
        }
        let Some(entries) = read_scope(stop, store, scope, newest_first, read_need)? else {
            return Ok(None);
        };
        read.extend(
            entries
                .into_iter()
                .filter(|(id, _)| !unindexed.contains(id))
                .map(|(id, key)| (id, key.t_ms())),
        );
    }
    let mut members: Vec<(String, u64)> = read.into_iter().collect();
    members.extend(placed.iter().cloned());
    if let Some(err) = stop.stopped_err("query") {
        return Err(err);
    }
    members.sort_by(|(a_id, a), (b_id, b)| {
        let by_time = if newest_first { b.cmp(a) } else { a.cmp(b) };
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
        [one] => {
            // The placed members the index does not list in the scope.
            let mut added = 0;
            for (id, _) in &placed {
                added += !reader.contains(one, id)? as usize;
            }
            Some(reader.count(one)?.max(0) as usize + added)
        }
        _ => None,
    };
    #[cfg(test)]
    after_reads(store);
    // The guards above ran before the reads. A write during them (a flag time
    // outside the executor's form, even one removed again), or a rule
    // installed (even one replaced and installed again), means what was read
    // may not answer this query: the caller's SPARQL id phase does.
    if store.settled_write_generation()? != Some(generation)
        || store.scope_index_epoch() != Some(epoch)
    {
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
    pub(super) static CANCEL_SCAN: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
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
    stop: &EvalStop,
    store: &SparqlStore,
    scope: &Scope,
    newest_first: bool,
    need: usize,
) -> Result<Option<Vec<(String, MemberKey)>>, Error> {
    let reader = store.scope_reader();
    // `need` comes from the caller's limit: reserve for a page, not for it.
    let mut out: Vec<(String, MemberKey)> = Vec::with_capacity(need.min(MAX_RESERVE));
    for item in reader.entries(scope.id(), None, None, newest_first) {
        if out.len().is_multiple_of(128) {
            #[cfg(test)]
            if out.len() == 128 && CANCEL_SCAN.with(|c| c.replace(false)) {
                stop.cancel();
            }
            if let Some(err) = stop.stopped_err("query") {
                return Err(err);
            }
        }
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

/// The class's rule, when every condition on the query and the shape holds
/// (all but the parent and the noncanonical count).
fn indexed_rule(
    store: &SparqlStore,
    shape: &ModelShape,
    query: &ModelQueryInput,
    pagination: &SparqlPagination,
) -> Option<ClassRule> {
    if !matches!(pagination.sort_key, SortKey::Timestamp)
        || pagination.limit.is_none_or(|l| l == 0)
        || pagination.offset.unwrap_or(0) > MAX_INDEX_OFFSET
    {
        return None;
    }
    if query.where_clause.as_ref().is_some_and(|w| !w.is_empty())
        || query.link_status.is_some()
        || query.walked.is_some()
    {
        return None;
    }
    let order_is_time = match &query.order {
        None => true,
        Some(order) => {
            order.len() == 1
                && matches!(order[0].0.as_str(), "timestamp" | "createdAt" | "updatedAt")
        }
    };
    if !order_is_time {
        return None;
    }
    let rule = ClassRule::from_shape(shape)?;
    if store.scope_index_rule(&rule.class).as_ref() != Some(&rule)
        || store.scope_index_readiness(&rule) != Readiness::Ready
    {
        return None;
    }
    index_serves(shape, &rule).then_some(rule)
}

/// Whether the index can answer queries of `shape` under `rule`: the SPARQL
/// path orders by the flag triple of `rule` (its timestamp probe), and the
/// membership rule of the class ([`membership_triples`]) is that flag
/// triple alone, so the index's members are the instances a model query
/// reads. A shape
/// that fails this always goes to SPARQL, so the store does not index it
/// ([`SparqlStore::scope_index_ensure`]).
pub(crate) fn index_serves(shape: &ModelShape, rule: &ClassRule) -> bool {
    probe_is_flag(shape, rule) && membership_is_flag(shape, rule)
}

/// Whether `prop` is the flag property of `rule`.
fn is_rule_flag(prop: &ShapeProperty, rule: &ClassRule) -> bool {
    prop.is_flag
        && prop.predicate == rule.flag_predicate
        && prop.initial_value.as_deref() == Some(rule.flag_value.as_str())
}

/// Whether the SPARQL id phase's timestamp probe reads the flag triple of
/// `rule` (the same choice as `sparql_builder::build_timestamp_probe`).
fn probe_is_flag(shape: &ModelShape, rule: &ClassRule) -> bool {
    shape
        .properties
        .iter()
        .find(|p| {
            p.is_flag
                && p.initial_value.as_deref().is_some_and(emittable_iri)
                && validate_iri(&p.predicate).is_ok()
        })
        .is_some_and(|p| is_rule_flag(p, rule))
}

/// Whether the membership rule of the shape ([`membership_triples`]) is the
/// flag triple of `rule` alone: a model query's members are then the
/// subjects of that triple.
fn membership_is_flag(shape: &ModelShape, rule: &ClassRule) -> bool {
    membership_triples(shape) == [(rule.flag_predicate.clone(), Some(rule.flag_value.clone()))]
}

/// The nodes whose place in `scopes` the links the index does not list can
/// change: the subjects of their flag links of the class, and the nodes their
/// links from a scope's parent with the scope's relation point at. These links
/// are the reader's private links and, in a read that includes them, the
/// unadmitted links ([`SparqlStore::unindexed_ends`]). When every scope is
/// under a parent, a flagged node counts only if the reader sees a link to it
/// from one of those parents with the scope's relation, of any store or
/// graph: no other flagged node can be a member there. `None` when the nodes
/// are more than [`MAX_UNINDEXED_NODES`].
pub(super) fn unindexed_nodes(
    stop: &EvalStop,
    store: &SparqlStore,
    rule: &ClassRule,
    scopes: &[Scope],
) -> Result<Option<HashSet<String>>, Error> {
    let mut nodes = HashSet::new();
    let flags = store.unindexed_ends(
        stop,
        None,
        &rule.flag_predicate,
        Some(&rule.flag_value),
        MAX_UNINDEXED_NODES,
        &mut nodes,
    )?;
    if !flags {
        return Ok(None);
    }
    let parents: Vec<(&str, &str)> = scopes
        .iter()
        .filter_map(|scope| match scope {
            Scope::Under {
                parent, relation, ..
            } => Some((parent.as_str(), relation.as_str())),
            _ => None,
        })
        .collect();
    if parents.len() == scopes.len() {
        let mut under = HashSet::new();
        for node in nodes {
            if let Some(err) = stop.stopped_err("query") {
                return Err(err);
            }
            for (parent, relation) in &parents {
                if store.reads_link(parent, relation, &node)? {
                    under.insert(node);
                    break;
                }
            }
        }
        nodes = under;
    }
    for (parent, relation) in parents {
        if !store.unindexed_ends(
            stop,
            Some(parent),
            relation,
            None,
            MAX_UNINDEXED_NODES,
            &mut nodes,
        )? {
            return Ok(None);
        }
    }
    Ok(Some(nodes))
}

/// The nodes of `nodes` that `query` selects on the reader's dataset, each
/// with its earliest flag time in ms: the SPARQL id phase over these nodes
/// alone, [`PLACE_CHUNK`] at a time. `None` when one of those times is not
/// canonical (see [`parse_timestamp`]): the index's order would not be
/// SPARQL's. `None` too when a node is not an IRI a `VALUES` block can name:
/// its read would scan the class for every chunk, so the query goes to SPARQL.
fn place_nodes(
    stop: &EvalStop,
    store: &SparqlStore,
    shape: &ModelShape,
    query: &ModelQueryInput,
    nodes: &HashSet<String>,
) -> Result<Option<Vec<(String, u64)>>, Error> {
    if !nodes.iter().all(|node| emittable_iri(node)) {
        return Ok(None);
    }
    let nodes: Vec<String> = nodes.iter().cloned().collect();
    let mut members = Vec::new();
    for chunk in nodes.chunks(PLACE_CHUNK) {
        let sparql = timestamp_ids_of(shape, query, chunk);
        let rows: Vec<Value> = serde_json::from_str(&store.query(stop, &sparql)?)?;
        for row in rows {
            let (Some(id), Some(ts)) = (row["source"].as_str(), row["_first_ts"].as_str()) else {
                return Ok(None);
            };
            let (t_ms, canonical) = parse_timestamp(ts);
            if !canonical {
                return Ok(None);
            }
            members.push((id.to_string(), t_ms));
        }
    }
    Ok(Some(members))
}

/// The scopes whose union is the query's parent scope, or `None` when the
/// parent is not one the index holds.
fn scopes_of(
    stop: &EvalStop,
    store: &SparqlStore,
    rule: &ClassRule,
    query: &ModelQueryInput,
) -> Result<Option<Vec<Scope>>, Error> {
    let Some(parent) = &query.parent else {
        return Ok(Some(vec![rule.class_scope()]));
    };
    let under = |id: &str, predicate: &str| -> Option<Vec<Scope>> {
        (emittable_iri(id) && emittable_iri(predicate)).then(|| vec![rule.under(id, predicate)])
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
                if holds_through(stop, store, edge, id)? {
                    scopes.push(rule.under(id, &edge.predicate));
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
) -> Result<bool, Error> {
    if edge.holder.is_none() {
        return Ok(true);
    }
    let sparql = format!(
        "SELECT ?_held WHERE {{ {} }} LIMIT 1",
        edge_patterns(
            edge,
            &format!("<{id}>"),
            "?_held",
            store.reads_private_only()
        )
    );
    let rows: Vec<Value> = serde_json::from_str(&store.query(stop, &sparql)?)?;
    Ok(!rows.is_empty())
}
