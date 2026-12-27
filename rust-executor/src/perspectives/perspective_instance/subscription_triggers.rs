//! Which writes re-run a model subscription (#1237).
//!
//! A model subscription used to re-run whenever a batch wrote any predicate
//! its class declares. That was wrong in both directions:
//!
//! - **Too narrow.** Only the subscribed class's own predicates counted, so an
//!   edit to a record the query reaches through `include` (a comment's text
//!   under `include: { comments: true }`) re-ran nothing and the update was
//!   lost.
//! - **Too wide.** Classes share predicates. Every class that shares one
//!   predicate of its membership rule re-ran on every create, whatever class was created.
//!
//! [`TriggerRules`] widens what is watched (the classes reached through
//! `include`, projections, dotted `order` keys, `where` quantifiers and the
//! parent scope) and
//! matches each written link on more than its predicate. A write re-runs the
//! subscription when one of these holds, checked in this order:
//!
//! 1. **`any`**: the predicate alone decides, as before. Used where the
//!    query's reads cannot be told apart by node: `links`, `producedByFlow`,
//!    property getters, transitive reads, classes whose membership rule has
//!    no constraint, and, when the query has a window, the property a dotted
//!    `order` key sorts by (the sort reads it on every linked target, member
//!    of its class or not).
//! 2. **`near`**: a predicate read on records in the result, written on a
//!    node that is in the last result or is a parent-scope anchor. For a node
//!    in the last result this is a fast path: `scan` (a top-level record is
//!    an instance of its class) or `via` (an included record is linked to its
//!    parent in the result) matches the same write, after a store read.
//! 3. **`holders`**: under a containment step in (`parent: { ids,
//!    direction: "in" }` without a predicate), a predicate a holder class is
//!    recognised by, written on a node that links an anchor through that
//!    class's edge. This is how a node becomes a holder of an anchor when the
//!    subscribed class does not read the holder's flag (#1461 review).
//! 4. **`scan`**: a predicate of a scanned class (the subscribed class and
//!    any class a `where` quantifier reads), written on a node that the type
//!    index lists as an instance of that class. This is how a record that is
//!    not in the result yet moves into a filter or a page. A write of a
//!    constraint of the class's membership rule (a fixed-value or a required
//!    predicate) also re-runs when every other constraint holds for its
//!    source, in the store or by a write of the same batch: the write makes
//!    the node an instance (a new record enters) or stops making it one (a
//!    deleted one leaves the count), which the index no longer shows.
//! 5. **`via`**: a `near` predicate written on a node linked, through a
//!    relation the query includes, projects or orders by (`comments.text`),
//!    to a node in the last result.
//!    This is how an included record that was filtered out, or did not conform
//!    yet, enters the include. It is also what lets a polymorphic include be
//!    watched without knowing its members' classes. A typed relation counts
//!    as included even without `include`: its conformance getter decides its
//!    ids on every query, from the target's membership rule.
//!
//! Wherever the query reads something these rules cannot describe, the rules
//! fall back to `every_write` or to `any` for the predicates involved. Missing
//! a write loses an update; an extra re-run costs one query. So every
//! uncertain case falls back to re-running.

use std::collections::{HashMap, HashSet};
use std::sync::Arc;

use serde_json::Value;

use crate::perspectives::model_query::containment::{watched_predicates, ContainmentEdge};
use crate::perspectives::model_query::types::{ScopeDirection, ShapeProperty};
use crate::perspectives::model_query::{
    conformance_predicates, IncludeValue, ModelQueryInput, ModelShape, Scope, ShapeResolver,
    WhereCondition,
};
use crate::perspectives::sparql_store::{
    canonical_target, stored_as_literal, type_index, SparqlStore,
};
use crate::perspectives::subject_classes_of::membership_triples;
use crate::types::DecoratedLinkExpression;

/// Past this many distinct links in one batch, a batch keeps only its
/// predicates and every model subscription falls back to predicate matching.
/// A bulk import must not hold every triple it wrote until the next check.
const MAX_TRACKED_LINKS: usize = 10_000;

/// How many links touching one node, through one `via` relation, the `via`
/// rule reads before it stops and re-runs. A node with more than this is a
/// large container, and scanning it on every write would cost more than the
/// query it might save.
const MAX_NEIGHBOURS: usize = 2_000;

/// The writes of one subscription-check batch.
#[derive(Debug, Clone, Default)]
pub(super) struct Writes {
    /// Every predicate written or removed. Raw SPARQL subscriptions match on
    /// these alone.
    pub(super) predicates: HashSet<String>,
    /// Each link written or removed, or `None` once the batch passed
    /// [`MAX_TRACKED_LINKS`].
    links: Option<HashSet<Written>>,
}

/// One written or removed link, with what every subscription's check needs
/// to know about its target worked out once.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Written {
    source: String,
    predicate: String,
    target: String,
    /// `target` as it reads back from the store (see [`canonical_target`]).
    canonical: String,
    /// The target is stored as an RDF literal: the link is a value on its
    /// source and never links into a record (see [`stored_as_literal`]).
    literal: bool,
}

impl Writes {
    pub(super) fn new() -> Self {
        Writes {
            predicates: HashSet::new(),
            links: Some(HashSet::new()),
        }
    }

    /// Record one written or removed link that has a predicate.
    pub(super) fn record(&mut self, source: &str, predicate: &str, target: &str) {
        self.predicates.insert(predicate.to_string());
        if let Some(links) = &mut self.links {
            if links.len() >= MAX_TRACKED_LINKS {
                self.links = None;
            } else {
                links.insert(Written {
                    source: source.into(),
                    predicate: predicate.into(),
                    target: target.into(),
                    canonical: canonical_target(target),
                    literal: stored_as_literal(target),
                });
            }
        }
    }

    /// Fold another batch's writes into this one.
    pub(super) fn extend(&mut self, other: Writes) {
        self.predicates.extend(other.predicates);
        match (&mut self.links, other.links) {
            (Some(mine), Some(theirs)) if mine.len() + theirs.len() <= MAX_TRACKED_LINKS => {
                mine.extend(theirs)
            }
            _ => self.links = None,
        }
    }
}

impl From<HashSet<String>> for Writes {
    /// Predicates without their links: model subscriptions fall back to
    /// predicate matching. For tests that only care about predicates.
    fn from(predicates: HashSet<String>) -> Self {
        Writes {
            predicates,
            links: None,
        }
    }
}

/// Collect a diff's links into [`Writes`]. `None` when a link has no
/// predicate, which leaves nothing to match on: check every subscription.
pub(super) fn writes_of<'a>(
    links: impl IntoIterator<Item = &'a DecoratedLinkExpression>,
) -> Option<Writes> {
    let mut writes = Writes::new();
    for link in links {
        let predicate = link.data.predicate.as_deref()?;
        writes.record(&link.data.source, predicate, &link.data.target);
    }
    Some(writes)
}

/// A set of predicates, or all of them.
#[derive(Debug, Clone, Default, PartialEq)]
enum Predicates {
    #[default]
    None,
    Some(HashSet<String>),
    All,
}

impl Predicates {
    fn add(&mut self, predicate: &str) {
        if predicate.is_empty() {
            return;
        }
        match self {
            Predicates::All => {}
            Predicates::Some(set) => {
                set.insert(predicate.to_string());
            }
            Predicates::None => *self = Predicates::Some([predicate.to_string()].into()),
        }
    }

    /// Every predicate either set holds.
    fn extend(&mut self, other: Predicates) {
        match other {
            Predicates::All => *self = Predicates::All,
            Predicates::None => {}
            Predicates::Some(theirs) => theirs.iter().for_each(|p| self.add(p)),
        }
    }

    fn contains(&self, predicate: &str) -> bool {
        match self {
            Predicates::None => false,
            Predicates::Some(set) => set.contains(predicate),
            Predicates::All => true,
        }
    }

    fn is_none(&self) -> bool {
        matches!(self, Predicates::None)
    }
}

/// A class a subscription scans, and what makes a node an instance of it: the membership rule
/// of its shape (`subject_classes_of::membership_triples`), `(predicate, Some(value))` for a
/// fixed-value constraint, `(predicate, None)` for a required predicate.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Scanned {
    class: String,
    constraints: Vec<(String, Option<String>)>,
}

/// What a model subscription watches, built once from its class and query
/// at subscribe time. See the module docs for the rules.
#[derive(Debug, Default)]
pub(super) struct TriggerRules {
    every_write: bool,
    any: HashSet<String>,
    near: Predicates,
    /// Predicate → the scanned classes that declare it. A write re-runs when either end is an
    /// instance of one of them, or the write makes (or stops making) its source one.
    scan: HashMap<String, Vec<Scanned>>,
    via: Predicates,
    /// Parent-scope anchors. They count as result nodes for `near`.
    anchors: HashSet<String>,
    /// A parent scope whose predicate is not known (`Scope::Model` without a
    /// `field`): any write touching an anchor re-runs.
    anchors_any_predicate: bool,
    /// A containment step in from the anchors: predicate a holder class is
    /// recognised by → the edge predicates that class holds through. A write
    /// of one re-runs when its source links an anchor through one of them:
    /// the node just became (or stopped being) a holder of an anchor.
    holders: HashMap<String, Predicates>,
}

impl TriggerRules {
    fn every_write() -> Self {
        TriggerRules {
            every_write: true,
            ..Default::default()
        }
    }

    /// Every predicate these rules can re-run on, or `None` for any. The
    /// predicate-only fallback for a batch too large to keep its links.
    fn predicates(&self) -> Option<HashSet<&str>> {
        if self.every_write
            || self.anchors_any_predicate
            || matches!(self.near, Predicates::All)
            || matches!(self.via, Predicates::All)
        {
            return None;
        }
        let mut out: HashSet<&str> = self.any.iter().map(String::as_str).collect();
        out.extend(self.scan.keys().map(String::as_str));
        out.extend(self.holders.keys().map(String::as_str));
        for set in [&self.near, &self.via] {
            if let Predicates::Some(set) = set {
                out.extend(set.iter().map(String::as_str));
            }
        }
        Some(out)
    }

    /// Fold `other` in: the result re-runs on every write either would.
    /// Matching is a disjunction over the rules, so the union never misses a
    /// write one of the two matches; it can only match a few more.
    fn merge(&mut self, other: TriggerRules) {
        self.every_write |= other.every_write;
        self.any.extend(other.any);
        self.near.extend(other.near);
        self.via.extend(other.via);
        for (predicate, classes) in other.scan {
            let entry = self.scan.entry(predicate).or_default();
            for class in classes {
                if !entry.contains(&class) {
                    entry.push(class);
                }
            }
        }
        self.anchors.extend(other.anchors);
        self.anchors_any_predicate |= other.anchors_any_predicate;
        for (predicate, edges) in other.holders {
            self.holders.entry(predicate).or_default().extend(edges);
        }
    }
}

impl super::PerspectiveInstance {
    /// The trigger for a model subscription over `class_names` with
    /// `query_json`, watching the nodes of its first `result`. Each class
    /// contributes its own rules; a query over several classes (#1238)
    /// re-runs on a write any of them matches.
    #[cfg(test)]
    pub(super) fn build_model_trigger<'a>(
        &self,
        class_names: impl IntoIterator<Item = &'a str>,
        query_json: &str,
        result: &str,
    ) -> ModelTrigger {
        let query: ModelQueryInput = serde_json::from_str(query_json).unwrap_or_default();
        let edges = crate::perspectives::model_query::containment::reads_containment(&query)
            .then(|| self.containment_edges().expect("containment edges"));
        self.build_model_trigger_with(
            &self.shape_resolver(),
            class_names,
            query_json,
            result,
            edges.as_deref().map(Vec::as_slice),
        )
    }

    /// [`Self::build_model_trigger`] reading shapes through `resolver`: the
    /// views of an abstract class's classes (#1435), whose `where` keys are
    /// the abstract class's names.
    pub(super) fn build_model_trigger_with<'a>(
        &self,
        resolver: &dyn ShapeResolver,
        class_names: impl IntoIterator<Item = &'a str>,
        query_json: &str,
        result: &str,
        containment: Option<&[ContainmentEdge]>,
    ) -> ModelTrigger {
        let mut rules: Option<TriggerRules> = None;
        for class_name in class_names {
            let shape = resolver.get_shape(class_name).ok();
            let side = self.model_query_side_predicates(shape.as_deref(), query_json);
            let class_rules = build_rules(
                class_name,
                query_json,
                resolver,
                side,
                &super::extract_predicates_from_sparql,
                containment.unwrap_or_default(),
            );
            match &mut rules {
                Some(rules) => rules.merge(class_rules),
                None => rules = Some(class_rules),
            }
        }
        // No class to watch: nothing to tell writes apart by.
        ModelTrigger::new(rules.unwrap_or_else(TriggerRules::every_write), result)
    }

    /// Predicates a model query reads beside its classes' shapes, which a
    /// subscription matches on the predicate alone.
    pub(super) fn model_query_side_predicates(
        &self,
        shape: Option<&ModelShape>,
        query_json: &str,
    ) -> Vec<String> {
        let mut predicates = Vec::new();

        // `links` reaches predicates the shape does not declare (a revocation
        // tombstone); a subscription asking for one must re-run when it lands.
        if let Some(shape) = shape {
            if let Ok(query) = serde_json::from_str::<
                crate::perspectives::model_query::ModelQueryInput,
            >(query_json)
            {
                predicates.extend(crate::perspectives::model_query::links_trigger_predicates(
                    shape,
                    &query,
                    &self.shape_resolver(),
                ));
            }
        }

        if let Ok(query) = serde_json::from_str::<serde_json::Value>(query_json) {
            // `producedByFlow` resolves through the flow's receipts and
            // the flow catalogue, not the shape: re-run when a receipt's
            // index entry or body lands (sync may deliver them apart) —
            // the reads `load_flow_receipts` makes — or a flow is
            // registered, whose definition is written with its
            // `http://www.w3.org/1999/02/22-rdf-syntax-ns#type ad4m://Flow` link.
            if query
                .get("where")
                .and_then(|w| w.get("producedByFlow"))
                .is_some()
            {
                use crate::perspectives::flow_instance::{produced, receipt};
                predicates.push(produced::FLOW_RECEIPT_INDEX_PREDICATE.to_string());
                predicates.push(receipt::FLOW_RECEIPT_CONTENT_PREDICATE.to_string());
                predicates.push("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".to_string());
            }
        }

        predicates
    }
}

/// Build the rules for a subscription on `class_name` with `query_json`.
///
/// `extra_any` are predicates the query reads beside its classes' shapes
/// (`links`, `producedByFlow`; see `model_query_side_predicates`), matched on
/// the predicate alone. `getter_predicates` names the predicates a property
/// getter's SPARQL reads. `containment` is the edge set a containment scope
/// reads.
pub(super) fn build_rules(
    class_name: &str,
    query_json: &str,
    resolver: &dyn ShapeResolver,
    extra_any: impl IntoIterator<Item = String>,
    getter_predicates: &dyn Fn(&str) -> HashSet<String>,
    containment: &[ContainmentEdge],
) -> TriggerRules {
    let Ok(shape) = resolver.get_shape(class_name) else {
        return TriggerRules::every_write();
    };
    let Ok(query) = serde_json::from_str::<ModelQueryInput>(query_json) else {
        return TriggerRules::every_write();
    };
    let mut walk = Walk {
        rules: TriggerRules::default(),
        resolver,
        getter_predicates,
        containment,
    };
    walk.rules.any.extend(extra_any);
    walk.scan_class(&shape, query.where_clause.as_ref());
    walk.query(&shape, &query);
    if let Some(parent) = &query.parent {
        walk.parent(parent);
    }
    walk.rules
}

struct Walk<'a> {
    rules: TriggerRules,
    resolver: &'a dyn ShapeResolver,
    getter_predicates: &'a dyn Fn(&str) -> HashSet<String>,
    containment: &'a [ContainmentEdge],
}

impl Walk<'_> {
    /// Watch `shape`'s predicates on result nodes (`near`), and what its
    /// getters read.
    fn watch_class(&mut self, shape: &ModelShape) {
        for p in &shape.properties {
            self.rules.near.add(&p.predicate);
            match (p.getter.as_deref(), p.direction.is_some()) {
                (Some(getter), true) => self.relation_getter(p, getter),
                (Some(getter), false) => self.any_getter(p, getter),
                (None, _) => {}
            }
        }
        for r in &shape.include_relations {
            self.rules.near.add(&r.predicate);
        }
    }

    /// A relation with a getter is filled by it on every query, `include` or
    /// not: a typed relation's conformance getter lists only the targets that
    /// carry the target class's flag and required properties, and its
    /// `where_filter` drops the ones whose values fail it. So a write on a
    /// linked target changes the relation. Watch it as an `include: true`
    /// one level down: the predicates read on the target in `near`, the
    /// relation in `via`. Without recursing, since only the ids are read.
    fn relation_getter(&mut self, p: &ShapeProperty, getter: &str) {
        let Some(on_target) = conformance_predicates(getter, &p.predicate) else {
            // The model author's own SPARQL: its reads cannot be placed on
            // the target, so match them by predicate.
            self.any_getter(p, getter);
            self.rules
                .any
                .extend(p.where_predicates.iter().flat_map(|w| w.values().cloned()));
            return;
        };
        self.rules.via.add(&p.predicate);
        let filtered = p.where_predicates.iter().flat_map(|w| w.values());
        for predicate in on_target.iter().chain(filtered) {
            self.rules.near.add(predicate);
        }
    }

    /// A getter that reads triples the shape does not name, from nodes other
    /// than the record: re-run on the property's predicate and on every
    /// predicate the getter names. A getter with a variable predicate names
    /// none, and may read any.
    fn any_getter(&mut self, p: &ShapeProperty, getter: &str) {
        if !p.predicate.is_empty() {
            self.rules.any.insert(p.predicate.clone());
        }
        let read = (self.getter_predicates)(getter);
        if read.is_empty() {
            self.rules.every_write = true;
        }
        self.rules.any.extend(read);
    }

    /// A class whose records can enter the result through a write on the
    /// record itself: the subscribed class, and every class a `where`
    /// quantifier reads.
    fn scan_class(
        &mut self,
        shape: &ModelShape,
        where_clause: Option<&std::collections::BTreeMap<String, WhereCondition>>,
    ) {
        self.watch_class(shape);
        let constraints: Vec<_> = membership_triples(shape)
            .into_iter()
            .filter(|(predicate, _)| !predicate.is_empty())
            .collect();
        if constraints.is_empty() || shape.target_class.is_empty() {
            // No constraint, so the type index has no members of the class:
            // any write to the class's predicates re-runs.
            self.rules.any.extend(shape.predicates());
        } else {
            let scanned = Scanned {
                class: shape.target_class.clone(),
                constraints,
            };
            for predicate in shape.predicates() {
                let entry = self.rules.scan.entry(predicate).or_default();
                if !entry.contains(&scanned) {
                    entry.push(scanned.clone());
                }
            }
        }
        if let Some(clause) = where_clause {
            self.quantifiers(shape, clause);
        }
    }

    /// Scan the target class of every relation quantifier (`some` / `none`)
    /// in `clause`, which is a `where` on `shape`.
    fn quantifiers(
        &mut self,
        shape: &ModelShape,
        clause: &std::collections::BTreeMap<String, WhereCondition>,
    ) {
        for (key, condition) in clause {
            match condition {
                WhereCondition::SubClauses(branches) => {
                    for branch in branches {
                        self.quantifiers(shape, branch);
                    }
                }
                WhereCondition::SubClause(inner) => self.quantifiers(shape, inner),
                WhereCondition::Ops(ops) if ops.some.is_some() || ops.none.is_some() => {
                    let target = shape
                        .include_relations
                        .iter()
                        .find(|r| r.name == *key && !r.target_class_name.is_empty())
                        .and_then(|r| self.resolver.get_shape(r.target()).ok());
                    let Some(target) = target else {
                        // The quantified records' class is unknown, so there is
                        // no membership rule to recognise one by.
                        self.rules.every_write = true;
                        return;
                    };
                    for inner in [&ops.some, &ops.none].into_iter().flatten() {
                        self.scan_class(&target, Some(inner));
                    }
                }
                _ => {}
            }
        }
    }

    /// Walk `query`'s includes, projections and order keys, which read from
    /// `shape`. Recurses over the query, never over the shapes, so it ends.
    fn query(&mut self, shape: &ModelShape, query: &ModelQueryInput) {
        // A dotted order key (`comments.text`) sorts by a property of the
        // relation's targets, `include` or not: the page query joins them
        // through the class's declared relation (`SortKey::RelationProperty`).
        // Watch the target as an include one level down, without recursing:
        // only its own properties are read. A key naming no declared relation
        // sorts by nothing (the query falls back to the timestamp).
        //
        // Under a window (`limit` / `offset`) the last result holds only the
        // page, so a target linked to a record off the page is near nothing
        // in it, and `near` / `via` miss the edit that moves that record onto
        // the page. Re-run on any write of the sorted property then: the sort
        // reads it on every linked target, whether or not the target is an
        // instance of its class, so `scan` would miss a target that is not one.
        // Without a window every match is in the result already.
        let windowed = query.limit.is_some() || query.offset.is_some();
        for key in query.order.iter().flatten().map(|(key, _)| key.as_str()) {
            let Some((rel_name, prop_name)) = key.split_once('.') else {
                continue;
            };
            let Some(rel) = shape.include_relations.iter().find(|r| r.name == rel_name) else {
                continue;
            };
            self.rules.via.add(&rel.predicate);
            let target = (!rel.target_class_name.is_empty())
                .then(|| self.resolver.get_shape(rel.target()).ok())
                .flatten();
            match target {
                Some(target) => {
                    self.watch_class(&target);
                    if windowed {
                        match target.properties.iter().find(|p| p.name == prop_name) {
                            Some(p) => self.rules.any.extend([p.predicate.clone()]),
                            None => self.rules.any.extend(target.predicates()),
                        }
                    }
                }
                // The targets' class is not known, so neither is the sorted
                // property's predicate: any write on a target may move it.
                None => self.rules.near = Predicates::All,
            }
        }
        for (name, value) in query.include.iter().flatten() {
            let sub = match value {
                IncludeValue::Bool(false) => continue,
                IncludeValue::Bool(true) => ModelQueryInput::default(),
                IncludeValue::SubQuery(sub) => (**sub).clone(),
            };
            // The query skips a relation the shape does not declare.
            let Some(rel) = shape.include_relations.iter().find(|r| r.name == *name) else {
                continue;
            };
            self.rules.via.add(&rel.predicate);
            let target = (!sub.polymorphic.unwrap_or(false))
                .then_some(())
                .filter(|_| !rel.target_class_name.is_empty())
                .and_then(|_| self.resolver.get_shape(rel.target()).ok());
            match target {
                Some(target) => {
                    self.watch_class(&target);
                    if let Some(clause) = &sub.where_clause {
                        self.quantifiers(&target, clause);
                    }
                    self.query(&target, &sub);
                }
                None => self.unknown_members(&sub),
            }
        }
        for proj in query.projections.iter().flat_map(|p| p.values()) {
            let declared = shape
                .properties
                .iter()
                .map(|p| (&p.name, &p.predicate))
                .chain(
                    shape
                        .include_relations
                        .iter()
                        .map(|r| (&r.name, &r.predicate)),
                );
            let Some(predicate) = declared
                .filter(|(name, predicate)| **name == proj.from && !predicate.is_empty())
                .map(|(_, predicate)| predicate.clone())
                .next()
            else {
                continue;
            };
            let target_name = proj.target_class_name.clone().or_else(|| {
                shape
                    .include_relations
                    .iter()
                    .find(|r| r.name == proj.from && !r.target_class_name.is_empty())
                    .map(|r| r.target().to_string())
            });
            let target = target_name.and_then(|n| self.resolver.get_shape(&n).ok());
            if proj.transitive {
                // Reachable at any depth: a link far below the result changes
                // the projection, and its nodes are in no result.
                self.rules.any.insert(predicate);
                match &target {
                    Some(target) if proj.where_clause.is_some() => {
                        self.rules.any.extend(target.predicates())
                    }
                    Some(_) => {}
                    None if proj.where_clause.is_some() => self.rules.every_write = true,
                    None => {}
                }
                continue;
            }
            self.rules.via.add(&predicate);
            self.rules.near.add(&predicate);
            match &target {
                Some(target) => {
                    self.watch_class(target);
                    if let Some(clause) = &proj.where_clause {
                        self.quantifiers(target, clause);
                    }
                }
                None => {
                    self.rules.near = Predicates::All;
                    if proj.where_clause.as_ref().is_some_and(has_quantifier) {
                        self.rules.every_write = true;
                    }
                }
            }
        }
    }

    /// An include whose members' class is not known (polymorphic, or a
    /// relation that declares no class): any predicate on a member, and any
    /// relation from it, may be read. A member's typed relations are read
    /// even without a sub-include: `hydrate_polymorphic` runs each member
    /// class's query, which fills them through their conformance getters.
    /// So a write on a node linked to a member by any predicate may change
    /// the result.
    ///
    /// The cost: a write on a node outside the result reads all its links.
    /// A class marker (a flag's value) is linked to every instance, so a
    /// create re-runs when an instance of its class is in the result, or
    /// when the class has more than [`MAX_NEIGHBOURS`] instances. That is
    /// about `dev`'s behaviour for these subscriptions. Narrowing it to
    /// the relation predicates of the registered classes would miss a
    /// class registered after subscribing.
    fn unknown_members(&mut self, sub: &ModelQueryInput) {
        self.rules.near = Predicates::All;
        self.rules.via = Predicates::All;
        if sub.where_clause.as_ref().is_some_and(has_quantifier) {
            self.rules.every_write = true;
        }
    }

    fn parent(&mut self, parent: &Scope) {
        match parent {
            Scope::Raw { id, predicate } => {
                self.rules.anchors.insert(id.clone());
                self.rules.near.add(predicate);
            }
            Scope::Model { id, field, .. } => {
                self.rules.anchors.insert(id.clone());
                match field {
                    Some(field) => self.rules.near.add(field),
                    None => self.rules.anchors_any_predicate = true,
                }
            }
            Scope::Traverse {
                ids,
                predicate,
                transitive,
                levels,
                direction,
                ..
            } => {
                // One step in: the rows hold an anchor. A node that becomes a
                // holder is not an anchor and may be in no result yet (the
                // subscribed class does not read the holder's flag), so its
                // flag write is related back to the anchors (`holders`).
                if predicate.is_none()
                    && !*transitive
                    && levels.is_none()
                    && *direction == ScopeDirection::In
                {
                    for edge in self.containment {
                        let Some(holder) = &edge.holder else {
                            continue;
                        };
                        for recognised_by in holder.recognised_by() {
                            self.rules
                                .holders
                                .entry(recognised_by)
                                .or_default()
                                .add(&edge.predicate);
                        }
                    }
                }
                self.rules.anchors.extend(ids.iter().cloned());
                // A containment traversal follows every edge's predicate, and
                // a node that becomes a holder changes it too (see
                // `Scope::Contained` below).
                let followed: Vec<String> = match predicate {
                    Some(predicate) => vec![predicate.clone()],
                    None => watched_predicates(self.containment),
                };
                for predicate in &followed {
                    if *transitive || levels.is_some() {
                        // Below the first level, a link's ends are neither
                        // anchors nor (when a level limit cut them) result
                        // nodes.
                        self.rules.any.insert(predicate.clone());
                    } else {
                        self.rules.near.add(predicate);
                    }
                }
            }
            // Every edge's predicate on the anchor, and the predicates its
            // holder classes are recognised by: a flag written on the anchor
            // turns its existing links on that class's predicate into
            // containment.
            Scope::Contained(c) => {
                self.rules.anchors.insert(c.id.clone());
                for predicate in watched_predicates(self.containment) {
                    self.rules.near.add(&predicate);
                }
            }
        }
    }
}

fn has_quantifier(clause: &std::collections::BTreeMap<String, WhereCondition>) -> bool {
    clause.values().any(|c| match c {
        WhereCondition::Ops(ops) => ops.some.is_some() || ops.none.is_some(),
        WhereCondition::SubClauses(branches) => branches.iter().any(has_quantifier),
        WhereCondition::SubClause(inner) => has_quantifier(inner),
        _ => false,
    })
}

/// A model subscription's trigger: its rules, and the nodes of its last
/// result. Cheap to clone; [`ModelTrigger::with_result`] replaces the nodes.
#[derive(Debug, Clone)]
pub(super) struct ModelTrigger {
    rules: Arc<TriggerRules>,
    /// Every `id` in the last result, at any depth, in both the spelling the
    /// result used and its canonical link-target spelling.
    nodes: Arc<HashSet<String>>,
}

impl ModelTrigger {
    pub(super) fn new(rules: TriggerRules, result: &str) -> Self {
        ModelTrigger {
            rules: Arc::new(rules),
            nodes: Arc::new(result_nodes(result)),
        }
    }

    /// The same rules, watching the nodes of `result`.
    pub(super) fn with_result(&self, result: &str) -> Self {
        ModelTrigger {
            rules: self.rules.clone(),
            nodes: Arc::new(result_nodes(result)),
        }
    }

    /// Whether `writes` may change this subscription's result.
    pub(super) fn matches(&self, writes: &Writes, store: &mut StoreLookups) -> bool {
        let rules = &self.rules;
        if rules.every_write {
            return true;
        }
        let Some(links) = &writes.links else {
            return match rules.predicates() {
                None => true,
                Some(watched) => writes
                    .predicates
                    .iter()
                    .any(|p| watched.contains(p.as_str())),
            };
        };
        links
            .iter()
            .any(|link| self.matches_link(link, links, store))
    }

    fn matches_link(
        &self,
        link: &Written,
        batch: &HashSet<Written>,
        store: &mut StoreLookups,
    ) -> bool {
        let rules = &self.rules;
        let Written {
            source,
            predicate,
            target,
            canonical,
            literal,
        } = link;
        if rules.any.contains(predicate) {
            return true;
        }
        // A `literal:` target can be spelled more than one way (see
        // `canonical_target`); compare both spellings.
        let spellings = [source, target, canonical];
        if rules.anchors_any_predicate && spellings.iter().any(|e| rules.anchors.contains(*e)) {
            return true;
        }
        let near = rules.near.contains(predicate);
        if near
            && spellings
                .iter()
                .any(|e| self.nodes.contains(*e) || rules.anchors.contains(*e))
        {
            return true;
        }
        // A holder's flag, on a node that links an anchor through that
        // holder's edge. Read around the source only: the target is a flag
        // value, which every instance links.
        if let Some(edges) = rules.holders.get(predicate) {
            if store.linked_through(source, edges, &rules.anchors) {
                return true;
            }
        }
        // The ends a write can change a record at. A target stored as an RDF
        // literal is a value on the source: no record is made one by it,
        // and no relation reaches it. Shared values (`true`, a status, an
        // emoji) are hubs, so reading around one would cost the most.
        let both = [source, target];
        let ends = if *literal { &both[..1] } else { &both[..] };
        if let Some(classes) = rules.scan.get(predicate) {
            if classes.iter().any(|class| {
                ends.iter().any(|e| store.is_instance(e, &class.class))
                    || class.flipped_by(link, batch, store)
            }) {
                return true;
            }
        }
        if near && !rules.via.is_none() {
            return ends
                .iter()
                .any(|e| store.linked_through(e, &rules.via, &self.nodes));
        }
        false
    }
}

impl Scanned {
    /// Whether `link` makes its source an instance of the class, or stops making it one: the
    /// link is one of the constraints, and the source meets every other constraint, in the store
    /// or by a write of the same batch. A node that is an instance already is the caller's test.
    fn flipped_by(
        &self,
        link: &Written,
        batch: &HashSet<Written>,
        store: &mut StoreLookups,
    ) -> bool {
        let is_written = |w: &Written, (predicate, value): &(String, Option<String>)| {
            w.predicate == *predicate
                && value
                    .as_ref()
                    .is_none_or(|v| *v == w.target || canonical_target(v) == w.canonical)
        };
        if !self.constraints.iter().any(|c| is_written(link, c)) {
            return false;
        }
        self.constraints
            .iter()
            .filter(|c| !is_written(link, c))
            .all(|c| {
                batch
                    .iter()
                    .any(|w| w.source == link.source && is_written(w, c))
                    || store.holds(&link.source, &c.0, c.1.as_deref())
            })
    }
}

/// Every `id` in a model result, at any depth. Included records carry their
/// `id` like top-level ones do.
fn result_nodes(result: &str) -> HashSet<String> {
    fn walk(v: &Value, out: &mut HashSet<String>) {
        match v {
            Value::Object(map) => {
                for (k, v) in map {
                    match (k.as_str(), v) {
                        ("id", Value::String(id)) => {
                            out.insert(canonical_target(id));
                            out.insert(id.clone());
                        }
                        _ => walk(v, out),
                    }
                }
            }
            Value::Array(items) => items.iter().for_each(|v| walk(v, out)),
            _ => {}
        }
    }
    let mut out = HashSet::new();
    if let Ok(v) = serde_json::from_str::<Value>(result) {
        walk(&v, &mut out);
    }
    out
}

/// Store reads for one subscription check, memoised across subscriptions:
/// forty subscriptions asking whether the same node is an instance of the same class
/// read it once.
pub(super) struct StoreLookups<'a> {
    store: &'a SparqlStore,
    /// `(node, class)` → whether the type index lists the node as an instance.
    instances: HashMap<(String, String), bool>,
    /// `(node, predicate, value)` → whether the node has such a link.
    held: HashMap<(String, String, Option<String>), bool>,
    /// `(node, predicate)` → `(predicate, other end)` of each link touching
    /// the node, with that predicate (`None`: with any), or `None` past
    /// [`MAX_NEIGHBOURS`].
    neighbours: HashMap<(String, Option<String>), Neighbours>,
}

/// `(predicate, other end)` of the links read around a node, or `None` past
/// [`MAX_NEIGHBOURS`].
type Neighbours = Option<Vec<(String, String)>>;

impl<'a> StoreLookups<'a> {
    pub(super) fn new(store: &'a SparqlStore) -> Self {
        StoreLookups {
            store,
            instances: HashMap::new(),
            held: HashMap::new(),
            neighbours: HashMap::new(),
        }
    }

    /// Whether the type index lists `node` as an instance of `class`. A rule change not yet
    /// published leaves the index stale: every node counts as an instance then (re-run rather
    /// than miss).
    fn is_instance(&mut self, node: &str, class: &str) -> bool {
        let key = (node.to_string(), class.to_string());
        if let Some(hit) = self.instances.get(&key) {
            return *hit;
        }
        let hit = self.store.class_dirty(class)
            || type_index::types_of(self.store, type_index::ALL_GRAPH, node)
                .iter()
                .any(|c| c == class);
        self.instances.insert(key, hit);
        hit
    }

    /// Whether `node` has a link with `predicate` and, when given, `value`. A failed read counts
    /// as a yes.
    fn holds(&mut self, node: &str, predicate: &str, value: Option<&str>) -> bool {
        let key = (
            node.to_string(),
            predicate.to_string(),
            value.map(str::to_string),
        );
        if let Some(hit) = self.held.get(&key) {
            return *hit;
        }
        let hit = match value {
            Some(value) => self.store.has_triple(node, predicate, value),
            None => self.store.has_source_link(node, predicate),
        }
        .unwrap_or(true);
        self.held.insert(key, hit);
        hit
    }

    /// Whether `node` is linked, through one of `via`, to one of `nodes`.
    /// Reads only the links with a `via` predicate when `via` names them, so
    /// a node with many other links (a flag value every instance points at)
    /// costs nothing. More than [`MAX_NEIGHBOURS`] such links, or a failed
    /// read, answers yes.
    fn linked_through(&mut self, node: &str, via: &Predicates, nodes: &HashSet<String>) -> bool {
        let predicates: Vec<Option<&str>> = match via {
            Predicates::None => return false,
            Predicates::Some(set) => set.iter().map(|p| Some(p.as_str())).collect(),
            Predicates::All => vec![None],
        };
        predicates.into_iter().any(|predicate| {
            let store = self.store;
            let neighbours = self
                .neighbours
                .entry((node.to_string(), predicate.map(str::to_string)))
                .or_insert_with(|| {
                    store
                        .neighbours(node, predicate, MAX_NEIGHBOURS)
                        .ok()
                        .flatten()
                });
            match neighbours {
                None => true,
                Some(links) => links.iter().any(|(_, other)| nodes.contains(other)),
            }
        })
    }
}

#[cfg(test)]
pub(super) mod reruns {
    //! Test hook: how many times each subscription was re-run.
    use std::collections::HashMap;
    use std::sync::{LazyLock, Mutex};

    static RERUNS: LazyLock<Mutex<HashMap<String, usize>>> = LazyLock::new(Default::default);

    pub(in crate::perspectives) fn note(subscription_id: &str) {
        *RERUNS
            .lock()
            .unwrap()
            .entry(subscription_id.to_string())
            .or_default() += 1;
    }

    pub(in crate::perspectives) fn count(subscription_id: &str) -> usize {
        RERUNS
            .lock()
            .unwrap()
            .get(subscription_id)
            .copied()
            .unwrap_or(0)
    }
}

#[cfg(test)]
mod tests;
