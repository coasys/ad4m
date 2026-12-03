//! Plain SPARQL answered from the ordered index.
//!
//! [`answer`] reads the algebra of a `SELECT` query. Three shapes have an answer from the
//! index ([`crate::perspectives::scope_index`]):
//!
//! - **A page of members of a class**, in the order of creation time:
//!   `SELECT ?m (MIN(?t) AS ?c) WHERE { GRAPH <ad4m://derived/all> { ?m a <C> }
//!   [<parent> <relation> ?m .] ?m <probe> ?x . ?r rdf:reifies <<( ?m <probe> ?x )>> ;
//!   ad4m://ontology/timestamp ?t } GROUP BY ?m ORDER BY DESC(?c) LIMIT n [OFFSET k]`.
//!   `<probe>` is the probe of the class's type rule: its first flag (then `?x` is the flag
//!   value), else its first required predicate.
//! - **A page of the links of one source and predicate**, in the order of the link time:
//!   `?r rdf:reifies <<( <source> <predicate> ?target )>> ; ad4m://ontology/timestamp ?t`,
//!   with any other join, `OPTIONAL` and `FILTER`, `ORDER BY DESC(?t) LIMIT n [OFFSET k]`.
//! - **A count** of the members of a class (under one parent or not), or of the links of one
//!   source and predicate.
//!
//! **The index selects candidates, SPARQL does the rest.** For a page, the index gives the
//! members (or reifiers) at the start of the order. The query then runs with them bound by
//! `LATERAL`, so its patterns, filters, order, offset and limit stay in effect. When the
//! filters leave fewer rows than the limit, the read takes more candidates, up to
//! [`MAX_SCAN`]. Past that, the query runs without the index. A count is a lookup: the
//! aggregate becomes its value.
//!
//! A query that does not have one of these shapes runs without the index. So does a page
//! with an offset above [`MAX_INDEX_OFFSET`], a scope with a time that is not in the
//! executor's form, and a read during a write or a rule change.

use super::datasets::{View, LOCAL_LINKS, SHARED_LINKS};
use super::type_index::{self, ClassRule};
use super::{target_to_storage_term, SparqlStore, ONT_TIMESTAMP, RDF_REIFIES};
use crate::perspectives::scope_index::links::LinkScope;
use crate::perspectives::scope_index::page::{with_ties, Guard, MAX_INDEX_OFFSET};
use crate::perspectives::scope_index::{class_key, ClassId, Scope};
use crate::types::prefixes;
use anyhow::Error;
use oxigraph::model::{Literal, NamedNode, Term};
use serde_json::Value;
use spargebra::algebra::{
    AggregateExpression, AggregateFunction, Expression, GraphPattern, OrderExpression,
};
use spargebra::term::{GroundTerm, NamedNodePattern, TermPattern, TriplePattern, Variable};
use spargebra::Query;
use std::collections::BTreeSet;

/// The most candidates one read of a page takes before it gives up on the index.
pub(crate) const MAX_SCAN: usize = 20_000;

#[cfg(test)]
thread_local! {
    /// The queries this thread answered from the index.
    pub(crate) static ANSWERED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// The rows of `query_string` on a store read through `view`, from the index, or `None` when
/// the index does not answer it. `run` evaluates a query on the store.
pub(super) fn answer(
    store: &SparqlStore,
    view: View,
    query_string: &str,
    mut run: impl FnMut(Query) -> Result<Vec<Value>, Error>,
) -> Result<Option<Vec<Value>>, Error> {
    if !may_match(query_string) {
        return Ok(None);
    }
    let Ok(query @ Query::Select { dataset: None, .. }) =
        prefixes::sparql_parser().parse_query(query_string)
    else {
        return Ok(None);
    };
    let Query::Select { pattern, .. } = &query else {
        return Ok(None);
    };
    let Some(guard) = Guard::open(store) else {
        return Ok(None);
    };
    let rows = if let Some(page) = Page::of(store, view, pattern) {
        read_page(store, guard, &query, &page, &mut run)?
    } else if let Some(count) = Count::of(store, view, pattern) {
        read_count(store, guard, &query, &count, &mut run)?
    } else {
        None
    };
    #[cfg(test)]
    if rows.is_some() {
        ANSWERED.with(|n| n.set(n.get() + 1));
    }
    Ok(rows)
}

#[cfg(test)]
#[path = "ordered_tests.rs"]
mod tests;

/// A cheap test on the text, so that other queries are not parsed twice.
fn may_match(query_string: &str) -> bool {
    if !query_string.contains("reifies") && !query_string.contains("ad4m://derived/") {
        return false;
    }
    let lower = query_string.to_ascii_lowercase();
    lower.contains("limit") || lower.contains("count")
}

/// The list of the index that gives the candidates of a page.
enum Source {
    /// The members of a class scope.
    Members { scope: Scope },
    /// The reifiers of the links of a source and predicate, in these links graphs
    /// ([`LinkScope::local`]).
    Links {
        source: String,
        predicate: String,
        graphs: Vec<bool>,
    },
}

/// A query that asks for a page in time order.
struct Page {
    source: Source,
    /// The variable the candidates bind.
    candidate: Variable,
    newest_first: bool,
    offset: usize,
    limit: usize,
}

/// Whether a read of links sees `Local` links too.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Evidence {
    All,
    Shared,
}

impl Evidence {
    /// The evidence of the link patterns in `graph` (`None`: the default graph) of a query
    /// on `view`.
    fn of(view: View, graph: Option<&NamedNode>) -> Option<Self> {
        match graph.map(NamedNode::as_str) {
            None => match view {
                View::Admitted => Some(Evidence::All),
                View::Shared => Some(Evidence::Shared),
                // Links that do not count are in this default graph: the index has none.
                View::Links => None,
            },
            Some(SHARED_LINKS) => Some(Evidence::Shared),
            Some(_) => None,
        }
    }

    fn type_graph(self) -> &'static str {
        match self {
            Evidence::All => type_index::ALL_GRAPH,
            Evidence::Shared => type_index::SHARED_GRAPH,
        }
    }
}

/// The links graphs ([`LinkScope::local`]) that link patterns in `graph` read.
fn link_graphs(view: View, graph: Option<&NamedNode>) -> Option<Vec<bool>> {
    if graph.map(NamedNode::as_str) == Some(LOCAL_LINKS) {
        return (view != View::Shared).then(|| vec![true]);
    }
    Some(match Evidence::of(view, graph)? {
        Evidence::All => vec![false, true],
        Evidence::Shared => vec![false],
    })
}

/// A triple pattern that every result matches, with the graph it is in.
#[derive(Clone, Copy)]
struct Required<'a> {
    graph: Option<&'a NamedNode>,
    triple: &'a TriplePattern,
}

/// Add to `out` the triple patterns that every result of `pattern` matches.
fn required<'a>(
    pattern: &'a GraphPattern,
    graph: Option<&'a NamedNode>,
    out: &mut Vec<Required<'a>>,
) {
    match pattern {
        GraphPattern::Bgp { patterns } => {
            out.extend(patterns.iter().map(|triple| Required { graph, triple }))
        }
        GraphPattern::Join { left, right } => {
            required(left, graph, out);
            required(right, graph, out);
        }
        GraphPattern::Graph {
            name: NamedNodePattern::NamedNode(name),
            inner,
        } => required(inner, Some(name), out),
        GraphPattern::LeftJoin { left, .. } => required(left, graph, out),
        GraphPattern::Filter { inner, .. } | GraphPattern::Extend { inner, .. } => {
            required(inner, graph, out)
        }
        _ => {}
    }
}

/// Whether each result of `pattern` is on its own: no sub-select, aggregate, `MINUS` or
/// `SERVICE`, so a restriction of its input gives a restriction of its results.
fn per_row(pattern: &GraphPattern) -> bool {
    match pattern {
        GraphPattern::Bgp { .. } | GraphPattern::Path { .. } | GraphPattern::Values { .. } => true,
        GraphPattern::Join { left, right }
        | GraphPattern::Union { left, right }
        | GraphPattern::LeftJoin { left, right, .. } => per_row(left) && per_row(right),
        GraphPattern::Filter { inner, .. }
        | GraphPattern::Extend { inner, .. }
        | GraphPattern::Graph { inner, .. } => per_row(inner),
        _ => false,
    }
}

/// Split a pattern of joins, `GRAPH <g>` and `OPTIONAL` (without a filter) into its required
/// and optional triple patterns. `false` for any other pattern.
fn joins<'a>(
    pattern: &'a GraphPattern,
    graph: Option<&'a NamedNode>,
    out: &mut Vec<Required<'a>>,
    optional: &mut Vec<Required<'a>>,
) -> bool {
    match pattern {
        GraphPattern::Bgp { patterns } => {
            out.extend(patterns.iter().map(|triple| Required { graph, triple }));
            true
        }
        GraphPattern::Join { left, right } => {
            joins(left, graph, out, optional) && joins(right, graph, out, optional)
        }
        GraphPattern::Graph {
            name: NamedNodePattern::NamedNode(name),
            inner,
        } => joins(inner, Some(name), out, optional),
        GraphPattern::LeftJoin {
            left,
            right,
            expression: None,
        } => {
            let mut inner = Vec::new();
            let plain = joins(right, graph, &mut inner, optional);
            optional.extend(inner);
            plain && joins(left, graph, out, optional)
        }
        _ => false,
    }
}

fn variable(term: &TermPattern) -> Option<&Variable> {
    match term {
        TermPattern::Variable(v) => Some(v),
        _ => None,
    }
}

fn iri(term: &TermPattern) -> Option<&NamedNode> {
    match term {
        TermPattern::NamedNode(n) => Some(n),
        _ => None,
    }
}

fn predicate(triple: &TriplePattern) -> Option<&str> {
    match &triple.predicate {
        NamedNodePattern::NamedNode(n) => Some(n.as_str()),
        NamedNodePattern::Variable(_) => None,
    }
}

/// Whether `triple` names one of `variables`, in a triple term too.
fn mentions(triple: &TriplePattern, variables: &[&Variable]) -> bool {
    let term = |term: &TermPattern| match term {
        TermPattern::Variable(v) => variables.contains(&v),
        TermPattern::Triple(inner) => mentions(inner, variables),
        _ => false,
    };
    matches!(&triple.predicate, NamedNodePattern::Variable(v) if variables.contains(&v))
        || term(&triple.subject)
        || term(&triple.object)
}

/// `?r rdf:reifies <<( s p o )>>`: the reifier and the triple.
fn reifies(triple: &TriplePattern) -> Option<(&Variable, &TriplePattern)> {
    if predicate(triple) != Some(RDF_REIFIES) {
        return None;
    }
    match &triple.object {
        TermPattern::Triple(inner) => Some((variable(&triple.subject)?, inner)),
        _ => None,
    }
}

/// The variable of `?reifier ad4m://ontology/timestamp ?t` in the graph of `reified`.
fn time_of<'a>(patterns: &[Required<'a>], reified: &Required<'a>) -> Option<(usize, &'a Variable)> {
    let (reifier, _) = reifies(reified.triple)?;
    patterns.iter().enumerate().find_map(|(i, p)| {
        let time = predicate(p.triple) == Some(ONT_TIMESTAMP)
            && p.graph == reified.graph
            && variable(&p.triple.subject) == Some(reifier);
        time.then(|| variable(&p.triple.object))?.map(|t| (i, t))
    })
}

/// The variable `name` stands for under the `BIND(?x AS ?name)` and `FILTER` wrappers of
/// `pattern`, and the pattern under them.
fn unwrap<'a>(
    mut pattern: &'a GraphPattern,
    mut name: &'a Variable,
) -> (&'a GraphPattern, &'a Variable) {
    loop {
        match pattern {
            GraphPattern::Extend {
                inner,
                variable,
                expression,
            } => {
                if variable == name {
                    if let Expression::Variable(other) = expression {
                        name = other;
                    }
                }
                pattern = inner;
            }
            GraphPattern::Filter { inner, .. } => pattern = inner,
            _ => return (pattern, name),
        }
    }
}

impl Page {
    fn of(store: &SparqlStore, view: View, pattern: &GraphPattern) -> Option<Self> {
        let GraphPattern::Slice {
            inner,
            start,
            length: Some(limit),
        } = pattern
        else {
            return None;
        };
        let (offset, limit) = (*start, *limit);
        if limit == 0 || limit > MAX_SCAN || offset > MAX_INDEX_OFFSET {
            return None;
        }
        let GraphPattern::Project { inner, .. } = inner.as_ref() else {
            return None;
        };
        let GraphPattern::OrderBy { inner, expression } = inner.as_ref() else {
            return None;
        };
        let (newest_first, key) = match expression.first()? {
            OrderExpression::Desc(Expression::Variable(v)) => (true, v),
            OrderExpression::Asc(Expression::Variable(v)) => (false, v),
            _ => return None,
        };
        let (under, key) = unwrap(inner, key);
        let (source, candidate) = match under {
            GraphPattern::Group {
                inner,
                variables,
                aggregates,
            } => Self::members(store, view, inner, variables, aggregates, key)?,
            _ => Self::links(store, view, inner, key)?,
        };
        Some(Page {
            source,
            candidate,
            newest_first,
            offset,
            limit,
        })
    }

    /// A page of members: `pattern` grouped by `variables`, ordered by the aggregate `key`.
    fn members(
        store: &SparqlStore,
        view: View,
        pattern: &GraphPattern,
        variables: &[Variable],
        aggregates: &[(Variable, AggregateExpression)],
        key: &Variable,
    ) -> Option<(Source, Variable)> {
        let [member] = variables else {
            return None;
        };
        let time = aggregates
            .iter()
            .find_map(|(v, aggregate)| match aggregate {
                AggregateExpression::FunctionCall {
                    name: AggregateFunction::Min,
                    expr: Expression::Variable(time),
                    ..
                } if v == key => Some(time),
                _ => None,
            })?;
        let (mut patterns, mut optional) = (Vec::new(), Vec::new());
        if !joins(pattern, None, &mut patterns, &mut optional) {
            return None;
        }
        let (class, graph) = patterns.iter().find_map(|p| class_of(p, member))?;
        let rule = store.type_rule(class)?;
        // The reifier and time patterns of the probe.
        let probe = patterns.iter().enumerate().find_map(|(i, p)| {
            let (reifier, triple) = reifies(p.triple)?;
            let (j, t) = time_of(&patterns, p)?;
            let probe = t == time
                && variable(&triple.subject) == Some(member)
                && Evidence::of(view, p.graph).map(Evidence::type_graph) == Some(graph);
            probe.then_some((i, j, reifier, triple))
        })?;
        let (i, j, reifier, triple) = probe;
        let value = probe_value(&rule, triple)?;
        // The probe's variables restrict no other pattern: else a reifier or a value could
        // leave the group, and the earliest time with it. The probe's own link pattern is not
        // such a restriction: each reifier's triple is in its graph.
        let mut own: Vec<&Variable> = vec![reifier, time];
        if let Some(x) = value {
            if x == member || x == reifier || x == time {
                return None;
            }
            own.push(x);
        }
        let others = patterns
            .iter()
            .enumerate()
            .filter(|(n, _)| *n != i && *n != j)
            .map(|(_, p)| p)
            .filter(|p| !(p.graph == patterns[i].graph && p.triple == triple))
            .chain(&optional);
        if others.into_iter().any(|p| mentions(p.triple, &own)) {
            return None;
        }
        let class_scope = class_key(graph, class);
        if store
            .scope_reader()
            .noncanonical(ClassId::of(&class_scope))
            .ok()?
            != 0
        {
            return None;
        }
        let scope = patterns
            .iter()
            .find_map(|p| parent_of(p, view, graph, member))
            .map_or(
                Scope::Class {
                    class: class_scope.clone(),
                },
                |(parent, relation)| Scope::Under {
                    class: class_scope.clone(),
                    parent,
                    relation,
                },
            );
        Some((Source::Members { scope }, member.clone()))
    }

    /// A page of links: `pattern` ordered by the link time `key`.
    fn links(
        store: &SparqlStore,
        view: View,
        pattern: &GraphPattern,
        key: &Variable,
    ) -> Option<(Source, Variable)> {
        if !per_row(pattern) {
            return None;
        }
        let mut patterns = Vec::new();
        required(pattern, None, &mut patterns);
        let (reified, reifier, triple) = patterns.iter().find_map(|p| {
            let (reifier, triple) = reifies(p.triple)?;
            let (_, t) = time_of(&patterns, p)?;
            (t == key).then_some((p, reifier, triple))
        })?;
        let (source, predicate_iri) = (iri(&triple.subject)?, predicate(triple)?);
        let graphs = link_graphs(view, reified.graph)?;
        for local in &graphs {
            let scope = LinkScope {
                local: *local,
                source: source.as_str(),
                predicate: predicate_iri,
            };
            if scope.noncanonical(&store.store).ok()? != 0 {
                return None;
            }
        }
        let source = Source::Links {
            source: source.as_str().to_string(),
            predicate: predicate_iri.to_string(),
            graphs,
        };
        Some((source, reifier.clone()))
    }
}

/// `GRAPH <derived> { ?member a <class> }`: the class and the graph.
fn class_of<'a>(p: &Required<'a>, member: &Variable) -> Option<(&'a str, &'static str)> {
    let graph = p.graph?.as_str();
    let graph = [type_index::ALL_GRAPH, type_index::SHARED_GRAPH]
        .into_iter()
        .find(|g| *g == graph)?;
    if predicate(p.triple) != Some(type_index::RDF_TYPE)
        || variable(&p.triple.subject) != Some(member)
    {
        return None;
    }
    Some((iri(&p.triple.object)?.as_str(), graph))
}

/// `<parent> <relation> ?member`, in the links of the evidence of `type_graph`.
fn parent_of(
    p: &Required<'_>,
    view: View,
    type_graph: &str,
    member: &Variable,
) -> Option<(String, String)> {
    if variable(&p.triple.object) != Some(member)
        || Evidence::of(view, p.graph).map(Evidence::type_graph) != Some(type_graph)
    {
        return None;
    }
    let parent = iri(&p.triple.subject)?;
    Some((
        parent.as_str().to_string(),
        predicate(p.triple)?.to_string(),
    ))
}

/// Whether `triple` is the probe of `rule`: `Some(None)` for its flag triple, `Some(?x)` for
/// its required predicate with the value `?x`.
fn probe_value<'a>(rule: &ClassRule, triple: &'a TriplePattern) -> Option<Option<&'a Variable>> {
    let found = predicate(triple)?;
    if let Some((flag, value)) = rule.flags.first() {
        let object: Term = match &triple.object {
            TermPattern::NamedNode(n) => n.clone().into(),
            TermPattern::Literal(l) => l.clone().into(),
            _ => return None,
        };
        return (found == flag && object == target_to_storage_term(value)).then_some(None);
    }
    (rule.required.first().map(String::as_str) == Some(found))
        .then(|| variable(&triple.object))?
        .map(Some)
}

/// The candidates of `page` among the first `window` entries of its lists, and whether they
/// are all the entries. `None` when one millisecond holds too many.
fn candidates(
    store: &SparqlStore,
    page: &Page,
    window: usize,
) -> Result<Option<(Vec<String>, bool)>, Error> {
    let lists: Vec<Vec<(String, u64)>> = match &page.source {
        Source::Members { scope } => {
            let reader = store.scope_reader();
            let entries = reader
                .entries(scope.id(), None, None, page.newest_first)
                .map(|e| e.map(|(member, key)| (member, key.t_ms())));
            match with_ties(entries, window)? {
                Some(list) => vec![list],
                None => return Ok(None),
            }
        }
        Source::Links {
            source,
            predicate,
            graphs,
        } => {
            let mut lists = Vec::new();
            for local in graphs {
                let scope = LinkScope {
                    local: *local,
                    source,
                    predicate,
                };
                match with_ties(scope.entries(&store.store, page.newest_first), window)? {
                    Some(list) => lists.push(list),
                    None => return Ok(None),
                }
            }
            lists
        }
    };
    // A list that stops early is complete only up to its last time: no candidate may be
    // past the nearest such time.
    let ends = lists
        .iter()
        .filter(|list| list.len() >= window)
        .filter_map(|list| list.last().map(|(_, t)| *t));
    let horizon = if page.newest_first {
        ends.max()
    } else {
        ends.min()
    };
    let found: BTreeSet<String> = lists
        .into_iter()
        .flatten()
        .filter(|(_, t)| match horizon {
            Some(end) if page.newest_first => *t >= end,
            Some(end) => *t <= end,
            None => true,
        })
        .map(|(id, _)| id)
        .collect();
    Ok(Some((found.into_iter().collect(), horizon.is_none())))
}

/// `query` with the variable `candidate` bound to `ids` before the pattern under its order
/// (inside the group of a grouped query).
fn restricted(query: &Query, candidate: &Variable, ids: Vec<String>) -> Query {
    let mut query = query.clone();
    if let Query::Select { pattern, .. } = &mut query {
        if let Some(target) = target_mut(pattern) {
            let inner = std::mem::take(target);
            *target = GraphPattern::Lateral {
                left: Box::new(GraphPattern::Values {
                    variables: vec![candidate.clone()],
                    bindings: ids
                        .into_iter()
                        .map(|id| vec![Some(GroundTerm::NamedNode(NamedNode::new_unchecked(id)))])
                        .collect(),
                }),
                right: Box::new(inner),
            };
        }
    }
    query
}

/// The pattern [`restricted`] restricts.
fn target_mut(pattern: &mut GraphPattern) -> Option<&mut GraphPattern> {
    let GraphPattern::Slice { inner, .. } = pattern else {
        return None;
    };
    let GraphPattern::Project { inner, .. } = inner.as_mut() else {
        return None;
    };
    let GraphPattern::OrderBy { inner, .. } = inner.as_mut() else {
        return None;
    };
    if grouped(inner) {
        let mut next: &mut GraphPattern = inner;
        loop {
            next = match next {
                GraphPattern::Extend { inner, .. } | GraphPattern::Filter { inner, .. } => inner,
                GraphPattern::Group { inner, .. } => return Some(inner),
                _ => return None,
            };
        }
    }
    Some(inner)
}

/// Whether the pattern under the `BIND` and `FILTER` wrappers of `pattern` is a group.
fn grouped(pattern: &GraphPattern) -> bool {
    match pattern {
        GraphPattern::Extend { inner, .. } | GraphPattern::Filter { inner, .. } => grouped(inner),
        GraphPattern::Group { .. } => true,
        _ => false,
    }
}

fn read_page(
    store: &SparqlStore,
    guard: Guard,
    query: &Query,
    page: &Page,
    run: &mut impl FnMut(Query) -> Result<Vec<Value>, Error>,
) -> Result<Option<Vec<Value>>, Error> {
    let mut window = page.offset + page.limit;
    loop {
        let Some((ids, complete)) = candidates(store, page, window)? else {
            return Ok(None);
        };
        if !guard.holds(store)? {
            return Ok(None);
        }
        let rows = run(restricted(query, &page.candidate, ids))?;
        if complete || rows.len() >= page.limit {
            return Ok(Some(rows));
        }
        if window >= MAX_SCAN {
            return Ok(None);
        }
        window = window.saturating_mul(4).min(MAX_SCAN);
    }
}

/// A query that counts a list of the index.
enum Count {
    Members(Scope),
    Links {
        source: String,
        predicate: String,
        graphs: Vec<bool>,
    },
}

/// The group under the `BIND` wrappers of a `SELECT (COUNT(..) AS ?n)` query: its pattern
/// and its one aggregate.
fn counted(pattern: &GraphPattern) -> Option<(&GraphPattern, &AggregateExpression)> {
    let GraphPattern::Project { inner, .. } = pattern else {
        return None;
    };
    let mut next = inner.as_ref();
    loop {
        next = match next {
            GraphPattern::Extend { inner, .. } => inner,
            GraphPattern::Group {
                inner,
                variables,
                aggregates,
            } => {
                return match aggregates.as_slice() {
                    [(_, aggregate)] if variables.is_empty() => Some((inner, aggregate)),
                    _ => None,
                }
            }
            _ => return None,
        };
    }
}

/// Whether `aggregate` counts the results: `COUNT(*)`, `COUNT(?x)` of a variable in `any`,
/// or `COUNT(DISTINCT ?x)` of `key`, the variable that has one value per result.
fn counts_results(aggregate: &AggregateExpression, key: &Variable, any: &[&Variable]) -> bool {
    match aggregate {
        AggregateExpression::CountSolutions { .. } => true,
        AggregateExpression::FunctionCall {
            name: AggregateFunction::Count,
            expr: Expression::Variable(v),
            distinct,
        } => v == key || (!distinct && any.contains(&v)),
        _ => false,
    }
}

impl Count {
    fn of(store: &SparqlStore, view: View, pattern: &GraphPattern) -> Option<Self> {
        let (pattern, aggregate) = counted(pattern)?;
        let (mut patterns, mut optional) = (Vec::new(), Vec::new());
        if !joins(pattern, None, &mut patterns, &mut optional) || !optional.is_empty() {
            return None;
        }
        Self::members(store, view, &patterns, aggregate)
            .or_else(|| Self::links(view, &patterns, aggregate))
    }

    /// `?m a <class>` and at most `<parent> <relation> ?m`.
    fn members(
        store: &SparqlStore,
        view: View,
        patterns: &[Required<'_>],
        aggregate: &AggregateExpression,
    ) -> Option<Self> {
        let (typed, parent) = match patterns {
            [one] => (one, None),
            [a, b] if a.graph.is_some() && variable(&a.triple.subject).is_some() => (a, Some(b)),
            [a, b] => (b, Some(a)),
            _ => return None,
        };
        let member = variable(&typed.triple.subject)?;
        let (class, graph) = class_of(typed, member)?;
        let rules = store.type_rules();
        if !rules.classes.iter().any(|r| r.class == class)
            && !rules.abstracts.iter().any(|(a, _)| a == class)
        {
            return None;
        }
        if !counts_results(aggregate, member, &[]) {
            return None;
        }
        let class = class_key(graph, class);
        Some(Count::Members(match parent {
            None => Scope::Class { class },
            Some(p) => {
                let (parent, relation) = parent_of(p, view, graph, member)?;
                Scope::Under {
                    class,
                    parent,
                    relation,
                }
            }
        }))
    }

    /// `?r rdf:reifies <<( <source> <predicate> ?target )>>` and at most its time.
    fn links(
        view: View,
        patterns: &[Required<'_>],
        aggregate: &AggregateExpression,
    ) -> Option<Self> {
        let reified = patterns.iter().find(|p| reifies(p.triple).is_some())?;
        let (reifier, triple) = reifies(reified.triple)?;
        let target = variable(&triple.object)?;
        let time = match patterns.len() {
            1 => None,
            2 => Some(time_of(patterns, reified)?.1),
            _ => return None,
        };
        if target == reifier || time.is_some_and(|t| t == reifier || t == target) {
            return None;
        }
        let mut any = vec![target];
        any.extend(time);
        if !counts_results(aggregate, reifier, &any) {
            return None;
        }
        Some(Count::Links {
            source: iri(&triple.subject)?.as_str().to_string(),
            predicate: predicate(triple)?.to_string(),
            graphs: link_graphs(view, reified.graph)?,
        })
    }
}

fn read_count(
    store: &SparqlStore,
    guard: Guard,
    query: &Query,
    count: &Count,
    run: &mut impl FnMut(Query) -> Result<Vec<Value>, Error>,
) -> Result<Option<Vec<Value>>, Error> {
    let total = match count {
        Count::Members(scope) => store.scope_reader().count(scope)?.max(0),
        Count::Links {
            source,
            predicate,
            graphs,
        } => {
            let mut total = 0;
            for local in graphs {
                let scope = LinkScope {
                    local: *local,
                    source,
                    predicate,
                };
                total += scope.count(&store.store)? as i64;
            }
            total
        }
    };
    if !guard.holds(store)? {
        return Ok(None);
    }
    let mut query = query.clone();
    if let Query::Select { pattern, .. } = &mut query {
        replace_group(pattern, total);
    }
    run(query).map(Some)
}

/// Replace the group of a count query with the value it counts.
fn replace_group(pattern: &mut GraphPattern, total: i64) {
    match pattern {
        GraphPattern::Project { inner, .. } | GraphPattern::Extend { inner, .. } => {
            replace_group(inner, total)
        }
        GraphPattern::Group { aggregates, .. } => {
            let variables = aggregates.iter().map(|(v, _)| v.clone()).collect();
            *pattern = GraphPattern::Values {
                variables,
                bindings: vec![vec![Some(GroundTerm::Literal(Literal::from(total)))]],
            };
        }
        _ => {}
    }
}
