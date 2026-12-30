//! Plain SPARQL answered from the scope index.
//!
//! [`answer`] reads the algebra of a `SELECT` or `CONSTRUCT` query ([`spargebra`]). Two shapes
//! have an answer from the scope index ([`crate::perspectives::scope_index`]). The model queries
//! of [`crate::perspectives::model_query`] have them as sub-selects joined to the rows of their
//! fields (`sites_of` finds them: in a join or a `UNION`, on the left of a `LATERAL` or
//! `OPTIONAL`, not on the right, where the left binds them; one page for each query, any number
//! of counts); a caller of `querySparql` can write them at the top of a `SELECT`, or as a
//! sub-select of a `CONSTRUCT`:
//!
//! - **A page of members of a class**, in the order of their earliest flag link, of the class or
//!   of the class under one parent (or under several, as one `UNION` of `<parent> <relation> ?m`):
//!   `SELECT ?m (MIN(?t) AS ?c) WHERE { ?r rdf:reifies <<( ?m <flag> <value> )>> .
//!   ?r <ad4m://ontology/timestamp> ?t . [<parent> <relation> ?m .] ... } GROUP BY ?m
//!   ORDER BY DESC(?c) LIMIT n [OFFSET k]`. `<flag> <value>` is the flag of a class the index
//!   holds and has ready.
//! - **A count** of the members of such a class, under one parent or not:
//!   `SELECT (COUNT(DISTINCT ?m) AS ?n) WHERE { ?m <flag> ?x . FILTER(sameTerm(?x, <value>))
//!   [<parent> <relation> ?m .] [FILTER(isIRI(?m))] }`, or with `?m <flag> <value>`.
//!
//! A `<parent>` can be a variable that a `VALUES` of one row binds to the IRI, in the same group:
//! how a client binds a parameter of its query. A `VALUES` of the member, the flag link or its
//! time selects from the list: not one of these shapes.
//!
//! **The index selects candidates, SPARQL does the rest.** For a page, the index gives the
//! members at the start of the order, with every one in the millisecond of the last. The query
//! then runs with them bound by `VALUES`, joined to the patterns that bind them, so its patterns,
//! filters, order, offset and limit stay in effect. Rows of other members all sort after the
//! candidates (the candidates end at a millisecond, ties included), so when the rows reach the
//! limit they are the rows of the whole query. When the filters leave fewer rows, the read takes
//! more candidates, up to [`MAX_SCAN`] past the page. Past that, the query runs without the
//! index. A count is a lookup: the aggregate becomes its value.
//!
//! The members the index does not list (the caller's `Local` links, and the unadmitted links of
//! a read that includes them) are placed by the query itself over those nodes alone, and join the
//! candidates ([`super::candidates`]).
//!
//! A query that does not have one of these shapes runs without the index. So does a page with a
//! `LIMIT` above [`MAX_SCAN`] or an `OFFSET` above [`MAX_INDEX_OFFSET`], a pattern that restricts
//! the flag link or its time, a class with a time that is not a whole millisecond, a read of the
//! private store alone, a read with more than
//! [`MAX_UNINDEXED_NODES`](super::candidates::MAX_UNINDEXED_NODES) unindexed nodes, a count of a
//! union of parents, a read during a rule change, and a read with a write during each of its
//! [`MAX_INDEX_READS`] tries.

use super::candidates::{flag_rule, Check, Guard, Reader, MAX_INDEX_OFFSET, MAX_SCAN, PLACE_CHUNK};
use super::ordered_rewrite::{inject, values, with_count};
use super::{EvalStop, SparqlStore, ONT_TIMESTAMP, RDF_REIFIES};
use crate::perspectives::scope_index::parse_timestamp;
use crate::perspectives::scope_index::writer::ClassRule;
use crate::perspectives::scope_index::Scope;
use crate::types::prefixes;
use anyhow::Error;
use oxigraph::model::NamedNode;
use serde_json::Value;
use spargebra::algebra::{
    AggregateExpression, AggregateFunction, Expression, Function, GraphPattern, OrderExpression,
};
use spargebra::term::{GroundTerm, NamedNodePattern, TermPattern, TriplePattern, Variable};
use spargebra::Query;

// A query runs on a blocking thread of the runtime, not the test's, so the test hooks are
// process-wide; the crate's tests run one at a time.
/// What a test commits at a point of a read, as a concurrent write would.
#[cfg(test)]
pub(crate) type Hook = Box<dyn FnOnce(&SparqlStore) + Send>;

/// The queries the index answered.
#[cfg(test)]
pub(crate) static ANSWERED: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
/// The pages of members the index answered.
#[cfg(test)]
pub(crate) static PAGES: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
/// The reads of the index that started, one per try of a query.
#[cfg(test)]
pub(crate) static INDEX_READS: std::sync::atomic::AtomicUsize =
    std::sync::atomic::AtomicUsize::new(0);
/// While set, no query is answered from the index, so a test can run the plain path on a store
/// whose index could answer.
#[cfg(test)]
pub(crate) static INDEX_OFF: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);
/// Fires after the guard opens and before the index is read.
#[cfg(test)]
pub(crate) static BEFORE_READS: std::sync::Mutex<Option<Hook>> = std::sync::Mutex::new(None);
/// Fires after the rewritten query ran and before the guard checks it.
#[cfg(test)]
pub(crate) static AFTER_READS: std::sync::Mutex<Option<Hook>> = std::sync::Mutex::new(None);

#[cfg(test)]
fn fire(hook: &std::sync::Mutex<Option<Hook>>, store: &SparqlStore) {
    let taken = hook.lock().unwrap().take();
    if let Some(hook) = taken {
        hook(store);
    }
}

/// The rendered rows of a query: the JSON a caller gets, and how many rows it holds.
pub(super) struct Rendered {
    pub json: String,
    pub rows: usize,
}

/// The JSON rows of `query_string` on `store`, from the index, or `None` when the index does not
/// answer it. `run` evaluates a query on the store's dataset.
pub(super) fn answer(
    store: &SparqlStore,
    stop: &EvalStop,
    query_string: &str,
    mut run: impl FnMut(Query) -> Result<Rendered, Error>,
) -> Result<Option<String>, Error> {
    if !may_match(query_string) {
        return Ok(None);
    }
    #[cfg(test)]
    if INDEX_OFF.load(std::sync::atomic::Ordering::SeqCst) {
        return Ok(None);
    }
    let Ok(query) = prefixes::sparql_parser().parse_query(query_string) else {
        return Ok(None);
    };
    let Some(asked) = Asked::of(&query) else {
        return Ok(None);
    };
    // The guard is opened before the index is read, and checked after the query ran: a write
    // that the reads or the query could see changes the generation by then, and the index is
    // read again, up to `MAX_INDEX_READS` times. A rule installed meanwhile ends the reads at
    // once.
    for _ in 0..MAX_INDEX_READS {
        #[cfg(test)]
        INDEX_READS.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        let Some(guard) = Guard::open(store) else {
            return Ok(None);
        };
        let mut sites = Vec::new();
        sites_of(store, asked.pattern, &mut sites)?;
        let pages = sites
            .iter()
            .filter(|s| matches!(s.kind, Kind::Page(_)))
            .count();
        #[cfg(test)]
        let is_page = pages > 0;
        let read = if sites.is_empty() || pages > 1 {
            Read::Declined
        } else {
            read_sites(store, stop, &guard, &sites, &asked, &mut run)?
        };
        match read {
            Read::Served(json) => {
                #[cfg(test)]
                {
                    ANSWERED.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
                    if is_page {
                        PAGES.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
                    }
                }
                return Ok(Some(json));
            }
            Read::Declined => return Ok(None),
            Read::Written => {}
        }
    }
    Ok(None)
}

/// How many times a query reads the index while writes land during the reads; then it runs on
/// the plain path.
pub(crate) const MAX_INDEX_READS: usize = 3;

/// The query a caller sent: a `SELECT` or a `CONSTRUCT` of the whole dataset.
struct Asked<'a> {
    query: &'a Query,
    /// Its `WHERE`.
    pattern: &'a GraphPattern,
}

impl<'a> Asked<'a> {
    fn of(query: &'a Query) -> Option<Self> {
        match query {
            Query::Select {
                dataset: None,
                pattern,
                ..
            }
            | Query::Construct {
                dataset: None,
                pattern,
                ..
            } => Some(Asked { query, pattern }),
            _ => None,
        }
    }

    fn is_select(&self) -> bool {
        matches!(self.query, Query::Select { .. })
    }

    /// A `SELECT` of `pattern`: how a sub-select of the query runs on its own.
    fn select(&self, pattern: GraphPattern) -> Query {
        let (Query::Select { base_iri, .. }
        | Query::Construct { base_iri, .. }
        | Query::Describe { base_iri, .. }
        | Query::Ask { base_iri, .. }) = self.query;
        Query::Select {
            dataset: None,
            pattern,
            base_iri: base_iri.clone(),
        }
    }

    /// The query with `pattern` as its `WHERE`.
    fn with(&self, pattern: GraphPattern) -> Query {
        match self.query {
            Query::Construct {
                template, base_iri, ..
            } => Query::Construct {
                template: template.clone(),
                dataset: None,
                pattern,
                base_iri: base_iri.clone(),
            },
            _ => self.select(pattern),
        }
    }
}

/// The outcome of one read of the index.
enum Read {
    /// The rows of the query.
    Served(String),
    /// The index cannot answer the query, or a rule changed: the plain path runs.
    Declined,
    /// A write landed during the read: the index may be read again.
    Written,
}

/// What the index answers in a query.
enum Kind {
    Page(Page),
    Count(Count),
}

/// A sub-select (or the whole query) the index answers.
struct Site<'a> {
    node: &'a GraphPattern,
    kind: Kind,
}

/// The sub-selects of `pattern` that are a page or a count. A model query compiled by
/// [`crate::perspectives::model_query`] holds its page and its total as sub-selects joined to
/// the rows of the fields. The search enters the patterns that run once whatever the rest binds:
/// not the right side of a `LATERAL`, nor of an `OPTIONAL`, which run per row of the left.
fn sites_of<'a>(
    store: &SparqlStore,
    pattern: &'a GraphPattern,
    out: &mut Vec<Site<'a>>,
) -> Result<(), Error> {
    if let Some(page) = Page::of(store, pattern)? {
        out.push(Site {
            node: pattern,
            kind: Kind::Page(page),
        });
        return Ok(());
    }
    if let Some(count) = Count::of(store, pattern)? {
        out.push(Site {
            node: pattern,
            kind: Kind::Count(count),
        });
        return Ok(());
    }
    match pattern {
        GraphPattern::Project { inner, .. }
        | GraphPattern::OrderBy { inner, .. }
        | GraphPattern::Distinct { inner }
        | GraphPattern::Reduced { inner }
        | GraphPattern::Slice { inner, .. }
        | GraphPattern::Extend { inner, .. }
        | GraphPattern::Filter { inner, .. }
        | GraphPattern::Graph { inner, .. } => sites_of(store, inner, out),
        GraphPattern::Join { left, right } | GraphPattern::Union { left, right } => {
            sites_of(store, left, out)?;
            sites_of(store, right, out)
        }
        GraphPattern::Lateral { left, .. } | GraphPattern::LeftJoin { left, .. } => {
            sites_of(store, left, out)
        }
        _ => Ok(()),
    }
}

/// `pattern` with each node of `swaps` (by address) replaced. The nodes lie on the paths that
/// [`sites_of`] enters.
fn replace(pattern: &GraphPattern, swaps: &[(*const GraphPattern, GraphPattern)]) -> GraphPattern {
    if let Some((_, with)) = swaps.iter().find(|(at, _)| std::ptr::eq(*at, pattern)) {
        return with.clone();
    }
    let again = |inner: &GraphPattern| Box::new(replace(inner, swaps));
    match pattern {
        GraphPattern::Project { inner, variables } => GraphPattern::Project {
            inner: again(inner),
            variables: variables.clone(),
        },
        GraphPattern::OrderBy { inner, expression } => GraphPattern::OrderBy {
            inner: again(inner),
            expression: expression.clone(),
        },
        GraphPattern::Distinct { inner } => GraphPattern::Distinct {
            inner: again(inner),
        },
        GraphPattern::Reduced { inner } => GraphPattern::Reduced {
            inner: again(inner),
        },
        GraphPattern::Slice {
            inner,
            start,
            length,
        } => GraphPattern::Slice {
            inner: again(inner),
            start: *start,
            length: *length,
        },
        GraphPattern::Extend {
            inner,
            variable,
            expression,
        } => GraphPattern::Extend {
            inner: again(inner),
            variable: variable.clone(),
            expression: expression.clone(),
        },
        GraphPattern::Filter { expr, inner } => GraphPattern::Filter {
            expr: expr.clone(),
            inner: again(inner),
        },
        GraphPattern::Graph { name, inner } => GraphPattern::Graph {
            name: name.clone(),
            inner: again(inner),
        },
        GraphPattern::Join { left, right } => GraphPattern::Join {
            left: again(left),
            right: again(right),
        },
        GraphPattern::Union { left, right } => GraphPattern::Union {
            left: again(left),
            right: again(right),
        },
        GraphPattern::Lateral { left, right } => GraphPattern::Lateral {
            left: again(left),
            right: right.clone(),
        },
        GraphPattern::LeftJoin {
            left,
            right,
            expression,
        } => GraphPattern::LeftJoin {
            left: again(left),
            right: right.clone(),
            expression: expression.clone(),
        },
        other => other.clone(),
    }
}

/// A cheap test on the text, so that other queries are not parsed twice: a page has a `LIMIT`,
/// a count a `COUNT`.
fn may_match(query_string: &str) -> bool {
    let lower = query_string.to_ascii_lowercase();
    lower.contains("limit") || lower.contains("count")
}

/// A query that asks for a page of members by the time of their earliest flag link.
struct Page {
    rule: ClassRule,
    scopes: Vec<Scope>,
    /// The variable the candidates bind: the member.
    member: Variable,
    /// The variable of the earliest time, the aggregate of the group.
    first: Variable,
    /// The group of the members, as the query states it.
    group: GraphPattern,
    newest_first: bool,
    offset: usize,
    limit: usize,
}

/// A query that asks for the number of members of a class.
struct Count {
    rule: ClassRule,
    scope: Scope,
    /// The variable counted: the member.
    member: Variable,
    /// The variable the aggregate binds.
    aggregate: Variable,
    /// The patterns under the count.
    inner: GraphPattern,
}

/// A triple pattern that every row matches, with the graph it is in (`None`: the default graph).
#[derive(Clone, Copy)]
struct Required<'a> {
    graph: Option<&'a NamedNode>,
    triple: &'a TriplePattern,
}

/// What every row of a pattern of joins matches.
#[derive(Default)]
struct Parts<'a> {
    required: Vec<Required<'a>>,
    filters: Vec<&'a Expression>,
    /// The `BIND`s: each variable with the expression it is bound to.
    extends: Vec<(&'a Variable, &'a Expression)>,
    /// The `UNION`s, not read into.
    unions: Vec<&'a GraphPattern>,
    /// Whether an `OPTIONAL` is among the joins.
    optional: bool,
    /// What each `VALUES` of one row binds.
    bound: Vec<(&'a Variable, Option<&'a GroundTerm>)>,
}

/// Split a pattern of joins, `GRAPH <g>`, `FILTER`, `BIND`, `OPTIONAL` and one-row `VALUES` into
/// [`Parts`]. `false` for any other pattern (a sub-select, `MINUS`, a longer `VALUES`, a path).
fn collect<'a>(
    pattern: &'a GraphPattern,
    graph: Option<&'a NamedNode>,
    parts: &mut Parts<'a>,
) -> bool {
    match pattern {
        GraphPattern::Bgp { patterns } => {
            parts
                .required
                .extend(patterns.iter().map(|triple| Required { graph, triple }));
            true
        }
        GraphPattern::Join { left, right } => {
            collect(left, graph, parts) && collect(right, graph, parts)
        }
        GraphPattern::Graph {
            name: NamedNodePattern::NamedNode(name),
            inner,
        } => collect(inner, Some(name), parts),
        GraphPattern::Filter { expr, inner } => {
            conjuncts(expr, &mut parts.filters);
            collect(inner, graph, parts)
        }
        GraphPattern::Extend {
            inner,
            variable,
            expression,
        } => {
            parts.extends.push((variable, expression));
            collect(inner, graph, parts)
        }
        GraphPattern::LeftJoin { left, .. } => {
            parts.optional = true;
            collect(left, graph, parts)
        }
        GraphPattern::Union { .. } => {
            parts.unions.push(pattern);
            true
        }
        GraphPattern::Values {
            variables,
            bindings,
        } => {
            let [row] = bindings.as_slice() else {
                return false;
            };
            parts
                .bound
                .extend(variables.iter().zip(row.iter().map(Option::as_ref)));
            true
        }
        _ => false,
    }
}

/// The conjuncts of a filter: `a && b && c` holds when each of them does.
fn conjuncts<'a>(expr: &'a Expression, out: &mut Vec<&'a Expression>) {
    match expr {
        Expression::And(left, right) => {
            conjuncts(left, out);
            conjuncts(right, out);
        }
        other => out.push(other),
    }
}

/// The branches of nested `UNION`s.
fn branches<'a>(pattern: &'a GraphPattern, out: &mut Vec<&'a GraphPattern>) {
    match pattern {
        GraphPattern::Union { left, right } => {
            branches(left, out);
            branches(right, out);
        }
        other => out.push(other),
    }
}

fn variable(term: &TermPattern) -> Option<&Variable> {
    match term {
        TermPattern::Variable(v) => Some(v),
        _ => None,
    }
}

fn predicate(triple: &TriplePattern) -> Option<&str> {
    match &triple.predicate {
        NamedNodePattern::NamedNode(n) => Some(n.as_str()),
        NamedNodePattern::Variable(_) => None,
    }
}

/// The IRI of a term pattern.
fn iri(term: &TermPattern) -> Option<&str> {
    match term {
        TermPattern::NamedNode(n) => Some(n.as_str()),
        _ => None,
    }
}

impl<'a> Parts<'a> {
    /// The IRI `term` stands for: written, or bound to it by a `VALUES`.
    fn iri<'t>(&'t self, term: &'t TermPattern) -> Option<&'t str> {
        let name = match term {
            TermPattern::NamedNode(n) => return Some(n.as_str()),
            TermPattern::Variable(v) => v,
            _ => return None,
        };
        let mut terms = self.bound.iter().filter(|(v, _)| *v == name);
        let (_, Some(GroundTerm::NamedNode(first))) = terms.next()? else {
            return None;
        };
        // Two `VALUES` that differ leave no rows: no parent to read the index for.
        terms
            .all(|(_, t)| matches!(t, Some(GroundTerm::NamedNode(n)) if n == first))
            .then_some(first.as_str())
    }

    /// Whether a `VALUES` binds one of `names`.
    fn binds(&self, names: &[&str]) -> bool {
        self.bound.iter().any(|(v, _)| names.contains(&v.as_str()))
    }
}

/// `?reifier rdf:reifies <<( s p o )>>`: the reifier and the triple.
fn reifies(triple: &TriplePattern) -> Option<(&Variable, &TriplePattern)> {
    if predicate(triple) != Some(RDF_REIFIES) {
        return None;
    }
    match &triple.object {
        TermPattern::Triple(inner) => Some((variable(&triple.subject)?, inner)),
        _ => None,
    }
}

/// Whether `text` (SPARQL) names the variable `name`.
fn names_variable(text: &str, name: &str) -> bool {
    text.match_indices(['?', '$']).any(|(at, _)| {
        let rest = &text[at + 1..];
        rest.starts_with(name)
            && !rest[name.len()..]
                .chars()
                .next()
                .is_some_and(|c| c.is_alphanumeric() || c == '_')
    })
}

fn triple_mentions(triple: &TriplePattern, names: &[&str]) -> bool {
    let term = |term: &TermPattern| match term {
        TermPattern::Variable(v) => names.contains(&v.as_str()),
        TermPattern::Triple(inner) => triple_mentions(inner, names),
        _ => false,
    };
    matches!(&triple.predicate, NamedNodePattern::Variable(v) if names.contains(&v.as_str()))
        || term(&triple.subject)
        || term(&triple.object)
}

/// Whether a filter names one of `names`.
fn filter_mentions(expr: &Expression, names: &[&str]) -> bool {
    let text = expr.to_string();
    names.iter().any(|name| names_variable(&text, name))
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
    fn of(store: &SparqlStore, pattern: &GraphPattern) -> Result<Option<Self>, Error> {
        let GraphPattern::Slice {
            inner,
            start,
            length: Some(limit),
        } = pattern
        else {
            return Ok(None);
        };
        let (offset, limit) = (*start, *limit);
        if limit == 0 || limit > MAX_SCAN || offset > MAX_INDEX_OFFSET {
            return Ok(None);
        }
        let mut node = inner.as_ref();
        while let GraphPattern::Distinct { inner } | GraphPattern::Reduced { inner } = node {
            node = inner;
        }
        let GraphPattern::Project { inner, .. } = node else {
            return Ok(None);
        };
        let GraphPattern::OrderBy { inner, expression } = inner.as_ref() else {
            return Ok(None);
        };
        let (newest_first, key) = match expression.first() {
            Some(OrderExpression::Desc(Expression::Variable(v))) => (true, v),
            Some(OrderExpression::Asc(Expression::Variable(v))) => (false, v),
            _ => return Ok(None),
        };
        let (under, key) = unwrap(inner, key);
        let GraphPattern::Group {
            inner,
            variables,
            aggregates,
        } = under
        else {
            return Ok(None);
        };
        let Some((rule, scopes, member)) = members(store, inner, variables, aggregates, key)?
        else {
            return Ok(None);
        };
        Ok(Some(Page {
            rule,
            scopes,
            member,
            first: key.clone(),
            group: under.clone(),
            newest_first,
            offset,
            limit,
        }))
    }
}

/// The parent of `member` that `parts` state: `<x> <relation> ?member`.
fn parent_of(parts: &Parts, member: &Variable) -> Option<(String, String)> {
    parts.required.iter().find_map(|r| {
        let object = variable(&r.triple.object)?;
        (r.graph.is_none() && object == member).then_some(())?;
        Some((
            parts.iri(&r.triple.subject)?.to_string(),
            predicate(r.triple)?.to_string(),
        ))
    })
}

/// The flag link of `member` in the default graph, `<flag> <value>` with both IRIs.
fn flag_of<'a>(triple: &'a TriplePattern, member: &Variable) -> Option<(&'a str, &'a str)> {
    (variable(&triple.subject) == Some(member)).then_some(())?;
    Some((predicate(triple)?, iri(&triple.object)?))
}

/// A page of members: `pattern` grouped by the member, ordered by the `MIN` of the times of its
/// flag links, `key`. The rule of the flag's class, the scopes the parents name (the class when
/// the query names none), and the member.
fn members(
    store: &SparqlStore,
    pattern: &GraphPattern,
    variables: &[Variable],
    aggregates: &[(Variable, AggregateExpression)],
    key: &Variable,
) -> Result<Option<(ClassRule, Vec<Scope>, Variable)>, Error> {
    let [member] = variables else {
        return Ok(None);
    };
    let Some(time) = aggregates
        .iter()
        .find_map(|(v, aggregate)| match aggregate {
            AggregateExpression::FunctionCall {
                name: AggregateFunction::Min,
                expr: Expression::Variable(time),
                ..
            } if v == key => Some(time),
            _ => None,
        })
    else {
        return Ok(None);
    };
    let mut parts = Parts::default();
    if !collect(pattern, None, &mut parts) {
        return Ok(None);
    }
    // The time: `?reifier <ad4m://ontology/timestamp> ?time`, of a reifier of the flag link,
    // `?reifier rdf:reifies <<( ?member <flag> <value> )>>`, both in the default graph.
    let Some((stamp_at, reifier)) = parts.required.iter().enumerate().find_map(|(i, r)| {
        (r.graph.is_none()
            && predicate(r.triple) == Some(ONT_TIMESTAMP)
            && variable(&r.triple.object) == Some(time))
        .then(|| Some((i, variable(&r.triple.subject)?)))?
    }) else {
        return Ok(None);
    };
    let Some((reifies_at, (flag, value))) = parts.required.iter().enumerate().find_map(|(i, r)| {
        let (v, triple) = reifies(r.triple)?;
        (r.graph.is_none() && v == reifier).then_some(())?;
        Some((i, flag_of(triple, member)?))
    }) else {
        return Ok(None);
    };
    // The parents: the one triple, or one per branch of the `UNION`. A holder check in a branch
    // only restricts the rows.
    let mut parents: Vec<(String, String)> = Vec::new();
    let mut branch_parts: Vec<Parts> = Vec::new();
    match parts.unions.as_slice() {
        [] => parents.extend(parent_of(&parts, member)),
        [union] => {
            let mut all = Vec::new();
            branches(union, &mut all);
            for branch in all {
                let mut inner = Parts::default();
                if !collect(branch, None, &mut inner) || !inner.unions.is_empty() {
                    return Ok(None);
                }
                branch_parts.push(inner);
            }
            // A branch without a parent: the class holds every member of the union.
            let named: Option<Vec<_>> = branch_parts.iter().map(|b| parent_of(b, member)).collect();
            parents.extend(named.into_iter().flatten());
        }
        _ => return Ok(None),
    }
    // No other pattern restricts the flag link or its time: the earliest of them would not be
    // the member's time in the index then. A `VALUES` of the members selects from the list. A
    // `BIND` from them is the same restriction under another name.
    let selected = [member.as_str(), time.as_str(), reifier.as_str()];
    let mut own = vec![time.as_str(), reifier.as_str()];
    let extends: Vec<&(&Variable, &Expression)> = parts
        .extends
        .iter()
        .chain(branch_parts.iter().flat_map(|b| b.extends.iter()))
        .collect();
    while let Some((alias, _)) = extends
        .iter()
        .find(|(alias, expr)| !own.contains(&alias.as_str()) && filter_mentions(expr, &own))
    {
        own.push(alias.as_str());
    }
    let restricted = parts
        .required
        .iter()
        .enumerate()
        .any(|(n, r)| n != stamp_at && n != reifies_at && triple_mentions(r.triple, &own))
        || parts.filters.iter().any(|f| filter_mentions(f, &own))
        || parts.binds(&selected)
        || branch_parts.iter().any(|b| {
            b.required.iter().any(|r| triple_mentions(r.triple, &own))
                || b.filters.iter().any(|f| filter_mentions(f, &own))
                || b.binds(&selected)
        });
    if restricted {
        return Ok(None);
    }
    let Some(rule) = flag_rule(store, flag, value)? else {
        return Ok(None);
    };
    let scopes = if parents.is_empty() {
        vec![rule.class_scope()]
    } else {
        parents
            .iter()
            .map(|(parent, relation)| rule.under(parent, relation))
            .collect()
    };
    Ok(Some((rule, scopes, member.clone())))
}

impl Count {
    fn of(store: &SparqlStore, pattern: &GraphPattern) -> Result<Option<Self>, Error> {
        let mut node = pattern;
        let (inner, variables, aggregates) = loop {
            match node {
                GraphPattern::Project { inner, .. } | GraphPattern::Extend { inner, .. } => {
                    node = inner
                }
                GraphPattern::Group {
                    inner,
                    variables,
                    aggregates,
                } => break (inner, variables, aggregates),
                _ => return Ok(None),
            }
        };
        let [(
            aggregate,
            AggregateExpression::FunctionCall {
                name: AggregateFunction::Count,
                expr: Expression::Variable(member),
                distinct: true,
            },
        )] = aggregates.as_slice()
        else {
            return Ok(None);
        };
        if !variables.is_empty() {
            return Ok(None);
        }
        let mut parts = Parts::default();
        if !collect(inner, None, &mut parts) {
            return Ok(None);
        }
        let Some((rule, scope)) = members_count(store, &parts, member)? else {
            return Ok(None);
        };
        Ok(Some(Count {
            rule,
            scope,
            member: member.clone(),
            aggregate: aggregate.clone(),
            inner: inner.as_ref().clone(),
        }))
    }
}

/// The members of one class, under one parent or not, when `parts` hold that and nothing else:
/// the flag link `?counted <flag> <value>` (or `?counted <flag> ?x` with
/// `FILTER(sameTerm(?x, <value>))`), the parent `<parent> <relation> ?counted`, and
/// `FILTER(isIRI(?counted))`.
fn members_count(
    store: &SparqlStore,
    parts: &Parts,
    counted: &Variable,
) -> Result<Option<(ClassRule, Scope)>, Error> {
    if parts.optional || !parts.unions.is_empty() || !parts.extends.is_empty() {
        return Ok(None);
    }
    if parts.required.iter().any(|r| r.graph.is_some()) {
        return Ok(None);
    }
    let parent = parent_of(parts, counted);
    let is_parent = |r: &Required| {
        variable(&r.triple.object) == Some(counted) && parts.iri(&r.triple.subject).is_some()
    };
    let flags: Vec<&Required> = parts.required.iter().filter(|r| !is_parent(r)).collect();
    let ([flag], true) = (flags.as_slice(), parts.required.len() <= 2) else {
        return Ok(None);
    };
    if parent.is_none() && parts.required.len() != 1 {
        return Ok(None);
    }
    let triple = flag.triple;
    // No `VALUES` selects among the members or their flag values.
    let selected: Vec<&str> = [Some(counted), variable(&triple.object)]
        .into_iter()
        .flatten()
        .map(Variable::as_str)
        .collect();
    if parts.binds(&selected) {
        return Ok(None);
    }
    let (Some(flag_predicate), true) = (
        predicate(triple),
        variable(&triple.subject) == Some(counted),
    ) else {
        return Ok(None);
    };
    // The value: in the pattern, or in the one `sameTerm` filter on the object's variable.
    let value_of = |expr: &Expression, object: &Variable| -> Option<String> {
        let Expression::SameTerm(left, right) = expr else {
            return None;
        };
        match (left.as_ref(), right.as_ref()) {
            (Expression::Variable(v), Expression::NamedNode(n))
            | (Expression::NamedNode(n), Expression::Variable(v))
                if v == object =>
            {
                Some(n.as_str().to_string())
            }
            _ => None,
        }
    };
    let is_iri = |expr: &Expression| {
        matches!(
            expr,
            Expression::FunctionCall(Function::IsIri, args)
                if matches!(args.as_slice(), [Expression::Variable(v)] if v == counted)
        )
    };
    let value = match &triple.object {
        TermPattern::NamedNode(n) => {
            if !parts.filters.iter().all(|f| is_iri(f)) {
                return Ok(None);
            }
            n.as_str().to_string()
        }
        TermPattern::Variable(object) if object != counted => {
            let values: Vec<String> = parts
                .filters
                .iter()
                .filter_map(|f| value_of(f, object))
                .collect();
            let [value] = values.as_slice() else {
                return Ok(None);
            };
            if parts.filters.len() != 1 + parts.filters.iter().filter(|f| is_iri(f)).count() {
                return Ok(None);
            }
            value.clone()
        }
        _ => return Ok(None),
    };
    let Some(rule) = flag_rule(store, flag_predicate, &value)? else {
        return Ok(None);
    };
    let scope = match &parent {
        None => rule.class_scope(),
        Some((parent, relation)) => rule.under(parent, relation),
    };
    Ok(Some((rule, scope)))
}

/// The rows of `query_of` over the unindexed nodes of `reader`, [`PLACE_CHUNK`] nodes per query.
fn place(
    reader: &Reader,
    run: &mut impl FnMut(Query) -> Result<Rendered, Error>,
    query_of: impl Fn(&[String]) -> Query,
) -> Result<Vec<Value>, Error> {
    let nodes: Vec<String> = reader.unindexed().iter().cloned().collect();
    let mut rows = Vec::new();
    for chunk in nodes.chunks(PLACE_CHUNK) {
        let rendered = run(query_of(chunk))?;
        rows.extend(serde_json::from_str::<Vec<Value>>(&rendered.json)?);
    }
    Ok(rows)
}

/// The unindexed nodes `page` selects, each with its earliest flag time in ms in the dataset:
/// the page's group over these nodes alone. `None` when one of those times is not a whole
/// millisecond (see [`parse_timestamp`]): the index's order would not be SPARQL's.
fn place_page(
    page: &Page,
    reader: &Reader,
    asked: &Asked,
    run: &mut impl FnMut(Query) -> Result<Rendered, Error>,
) -> Result<Option<Vec<(String, u64)>>, Error> {
    let rows = place(reader, run, |chunk| {
        asked.select(GraphPattern::Project {
            inner: Box::new(inject(&page.group, &values(&page.member, chunk))),
            variables: vec![page.member.clone(), page.first.clone()],
        })
    })?;
    let mut placed = Vec::with_capacity(rows.len());
    for row in rows {
        let (Some(id), Some(ts)) = (
            row[page.member.as_str()].as_str(),
            row[page.first.as_str()].as_str(),
        ) else {
            return Ok(None);
        };
        let (t_ms, canonical) = parse_timestamp(ts);
        if !canonical {
            return Ok(None);
        }
        placed.push((id.to_string(), t_ms));
    }
    Ok(Some(placed))
}

/// The unindexed nodes `count` counts: its patterns over these nodes alone.
fn place_count(
    count: &Count,
    reader: &Reader,
    asked: &Asked,
    run: &mut impl FnMut(Query) -> Result<Rendered, Error>,
) -> Result<Vec<String>, Error> {
    let rows = place(reader, run, |chunk| {
        asked.select(GraphPattern::Distinct {
            inner: Box::new(GraphPattern::Project {
                inner: Box::new(GraphPattern::Join {
                    left: Box::new(values(&count.member, chunk)),
                    right: Box::new(count.inner.clone()),
                }),
                variables: vec![count.member.clone()],
            }),
        })
    })?;
    Ok(rows
        .iter()
        .filter_map(|row| row[count.member.as_str()].as_str().map(str::to_string))
        .collect())
}

/// The candidates of `page` as a `VALUES` joined into its sub-select `node`, and the rows of that
/// sub-select alone. The window grows until it has a full page or holds every member. `None`:
/// the index cannot answer the page.
fn read_page(
    reader: &Reader,
    stop: &EvalStop,
    page: &Page,
    node: &GraphPattern,
    asked: &Asked,
    run: &mut impl FnMut(Query) -> Result<Rendered, Error>,
) -> Result<Option<(GraphPattern, Rendered)>, Error> {
    let Some(placed) = place_page(page, reader, asked, run)? else {
        return Ok(None);
    };
    let first = page.offset.saturating_add(page.limit);
    let ceiling = first.saturating_add(MAX_SCAN);
    let mut need = first;
    loop {
        if let Some(err) = stop.stopped_err("query") {
            return Err(err);
        }
        let Some(window) = reader.window(stop, page.newest_first, need, &placed)? else {
            return Ok(None);
        };
        let restricted = inject(node, &values(&page.member, &window.names));
        let rendered = run(asked.select(restricted.clone()))?;
        // Every other row sorts after the candidates, so a full page is the page of the query.
        if window.complete || rendered.rows >= page.limit {
            return Ok(Some((restricted, rendered)));
        }
        if need >= ceiling {
            return Ok(None);
        }
        need = need.saturating_mul(4).min(ceiling);
    }
}

/// The sub-selects of `pattern` the index answers, and the rows of the pattern with their answers
/// in place: a count becomes its value, a page its candidates.
fn read_sites(
    store: &SparqlStore,
    stop: &EvalStop,
    guard: &Guard,
    sites: &[Site],
    asked: &Asked,
    run: &mut impl FnMut(Query) -> Result<Rendered, Error>,
) -> Result<Read, Error> {
    let mut swaps: Vec<(*const GraphPattern, GraphPattern)> = Vec::new();
    // The rows of the one page, when the query is a `SELECT` of that page alone.
    let mut alone: Option<Rendered> = None;
    #[cfg(test)]
    fire(&BEFORE_READS, store);
    for site in sites {
        if let Some(err) = stop.stopped_err("query") {
            return Err(err);
        }
        match &site.kind {
            Kind::Count(count) => {
                let Some(reader) = Reader::open(store, &count.rule, vec![count.scope.clone()])?
                else {
                    return Ok(Read::Declined);
                };
                let placed = place_count(count, &reader, asked, run)?;
                let Some(total) = reader.count(&placed)? else {
                    return Ok(Read::Declined);
                };
                swaps.push((site.node, with_count(site.node, &count.aggregate, total)));
            }
            Kind::Page(page) => {
                let Some(reader) = Reader::open(store, &page.rule, page.scopes.clone())? else {
                    return Ok(Read::Declined);
                };
                let Some((restricted, rendered)) =
                    read_page(&reader, stop, page, site.node, asked, run)?
                else {
                    return Ok(Read::Declined);
                };
                if asked.is_select() && std::ptr::eq(site.node, asked.pattern) {
                    alone = Some(rendered);
                }
                swaps.push((site.node, restricted));
            }
        }
    }
    let rendered = match alone {
        Some(rendered) => rendered,
        None => run(asked.with(replace(asked.pattern, &swaps)))?,
    };
    #[cfg(test)]
    fire(&AFTER_READS, store);
    // A write during the reads or the query, or a rule installed (even one replaced and installed
    // again), means the answers may not be the query's.
    match guard.check(store)? {
        Check::Holds => Ok(Read::Served(rendered.json)),
        Check::Written => Ok(Read::Written),
        Check::Changed => Ok(Read::Declined),
    }
}
