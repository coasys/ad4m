//! Plain SPARQL answered from the ordered index.
//!
//! [`answer`] reads the algebra of a `SELECT` or `CONSTRUCT` query ([`spargebra`]). Three shapes
//! have an answer from the scope index ([`crate::perspectives::scope_index`]). The model queries
//! of [`crate::perspectives::model_query`] have the first and the third, as sub-selects joined to
//! the rows of their fields (`sites_of` finds them: in a join or a `UNION`, on the left of a
//! `LATERAL` or `OPTIONAL`, not on the right, where the left binds them; one page for each
//! query, any number of counts); a caller of `querySparql` can write all of them at the top of a
//! `SELECT`, or as a sub-select of a `CONSTRUCT`:
//!
//! - **A page of members of a class**, in the order of their creation time, of the class or of
//!   the class under one parent (or under several, as one `UNION` of `<parent> <relation> ?m`):
//!   `SELECT ?m (MIN(?t) AS ?c) WHERE { GRAPH <ad4m://derived/all> { ?m a <C> }
//!   [<parent> <relation> ?m .] ?m <flag> <v> . ?r rdf:reifies <<( ?m <flag> <v> )>> ;
//!   ad4m://ontology/timestamp ?t } GROUP BY ?m ORDER BY DESC(?c) LIMIT n [OFFSET k]`.
//!   `<flag> <v>` is the probe of the class's type rule ([`ClassRule::probe`]).
//! - **A page of the links of one source and predicate**, in the order of the link time:
//!   `?r rdf:reifies <<( <source> <predicate> ?target )>> ; ad4m://ontology/timestamp ?t`,
//!   with any other join, `OPTIONAL` and `FILTER`, `ORDER BY DESC(?t) LIMIT n [OFFSET k]`.
//! - **A count** of the members of a class (an abstract class too, under one parent or not), or
//!   of the links of one source and predicate: `SELECT (COUNT(DISTINCT ?m) AS ?n) WHERE { ... }`
//!   over those patterns alone.
//!
//! A `<parent>` or `<source>` can be a variable that a `VALUES` of one row binds to the IRI, in
//! the same group: how a client binds a parameter of its query. A `VALUES` of what the list
//! itself holds (the member, the reifier, its time) selects from the list: not one of these
//! shapes.
//!
//! **The index selects candidates, SPARQL does the rest.** For a page, the index gives the
//! members (or reifiers) at the start of the order, with every one at the time of the last. The
//! query then runs with them bound by `VALUES`, joined to the patterns that bind them, so its
//! patterns, filters, order, offset and limit stay in effect. A page of links is evaluated from
//! the candidates out ([`super::ordered_rewrite`]). Rows of other members all sort
//! after the candidates (the candidates end at an instant, ties included), so when the rows
//! reach the limit they are the rows of the whole query. When the filters leave fewer rows, the
//! read takes more candidates, up to [`MAX_SCAN`] past the page. Past that, the query runs
//! without the index. An `OFFSET` has no bound: the read walks the keys up to it.
//! A count is a lookup: the aggregate becomes its value.
//!
//! A query that does not have one of these shapes runs without the index. So does a page with a
//! `LIMIT` above [`MAX_SCAN`], a scope with a time that is not an instant, a dataset that reads
//! the links that are not admitted or the private store alone, and a read during a write or a
//! rule change. The readers of the lists are in [`super::candidates`].

use super::candidates::{concrete_classes, probe_of, Guard, Reader, Target, MAX_SCAN};
use super::ordered_rewrite::{inject, values, with_count};
use super::type_index::{TypeRules, ALL_GRAPH, RDF_TYPE};
use super::{EvalStop, SparqlStore, ONT_TIMESTAMP, RDF_REIFIES};
use crate::types::prefixes;
use anyhow::Error;
use oxigraph::model::vocab::xsd;
use oxigraph::model::NamedNode;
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
    // that the reads or the query could see changes the generation or the rules by then.
    let guard = Guard::open(store);
    let mut sites = Vec::new();
    sites_of(guard.rules(), asked.pattern, &mut sites);
    let pages = sites
        .iter()
        .filter(|s| matches!(s.kind, Kind::Page(_)))
        .count();
    let read = if sites.is_empty() || pages > 1 {
        None
    } else {
        read_sites(store, stop, &guard, &sites, &asked, &mut run)?
    };
    #[cfg(test)]
    if read.is_some() {
        ANSWERED.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
    }
    Ok(read)
}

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
fn sites_of<'a>(rules: &TypeRules, pattern: &'a GraphPattern, out: &mut Vec<Site<'a>>) {
    if let Some(page) = Page::of(rules, pattern) {
        out.push(Site {
            node: pattern,
            kind: Kind::Page(page),
        });
        return;
    }
    if let Some(count) = Count::of(rules, pattern) {
        out.push(Site {
            node: pattern,
            kind: Kind::Count(count),
        });
        return;
    }
    match pattern {
        GraphPattern::Project { inner, .. }
        | GraphPattern::OrderBy { inner, .. }
        | GraphPattern::Distinct { inner }
        | GraphPattern::Reduced { inner }
        | GraphPattern::Slice { inner, .. }
        | GraphPattern::Extend { inner, .. }
        | GraphPattern::Filter { inner, .. }
        | GraphPattern::Graph { inner, .. } => sites_of(rules, inner, out),
        GraphPattern::Join { left, right } | GraphPattern::Union { left, right } => {
            sites_of(rules, left, out);
            sites_of(rules, right, out);
        }
        GraphPattern::Lateral { left, .. } | GraphPattern::LeftJoin { left, .. } => {
            sites_of(rules, left, out)
        }
        _ => {}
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

/// A query that asks for a page in time order.
struct Page {
    targets: Vec<Target>,
    /// The variable the candidates bind.
    candidate: Variable,
    newest_first: bool,
    offset: usize,
    limit: usize,
}

/// A query that asks for the size of a list.
struct Count {
    targets: Vec<Target>,
    /// The variable the aggregate binds.
    aggregate: Variable,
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
        // Two `VALUES` that differ leave no rows: no source to read the index for.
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
    fn of(rules: &TypeRules, pattern: &GraphPattern) -> Option<Self> {
        let GraphPattern::Slice {
            inner,
            start,
            length: Some(limit),
        } = pattern
        else {
            return None;
        };
        let (offset, limit) = (*start, *limit);
        if limit == 0 || limit > MAX_SCAN {
            return None;
        }
        let mut node = inner.as_ref();
        while let GraphPattern::Distinct { inner } | GraphPattern::Reduced { inner } = node {
            node = inner;
        }
        let GraphPattern::Project { inner, .. } = node else {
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
        let (targets, candidate) = match under {
            GraphPattern::Group {
                inner,
                variables,
                aggregates,
            } => members(rules, inner, variables, aggregates, key)?,
            other => links(other, key)?,
        };
        Some(Page {
            targets,
            candidate,
            newest_first,
            offset,
            limit,
        })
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

/// Whether `r` says `member` is an instance of some class, in the derived graph of the type index.
fn is_class_triple(r: &Required, member: &Variable) -> bool {
    r.graph.is_some_and(|g| g.as_str() == ALL_GRAPH)
        && predicate(r.triple) == Some(RDF_TYPE)
        && variable(&r.triple.subject) == Some(member)
}

/// The text `STR(?variable) = "text"` compares `variable` with: how a class name that is not an
/// IRI is matched. Only a plain string (no language tag, datatype `xsd:string`) can equal the
/// result of `STR`.
fn string_of(expr: &Expression, variable: &Variable) -> Option<String> {
    let Expression::Equal(left, right) = expr else {
        return None;
    };
    let (call, literal) = match (left.as_ref(), right.as_ref()) {
        (call @ Expression::FunctionCall(..), Expression::Literal(l))
        | (Expression::Literal(l), call @ Expression::FunctionCall(..)) => (call, l),
        _ => return None,
    };
    if literal.language().is_some() || literal.datatype() != xsd::STRING {
        return None;
    }
    match call {
        Expression::FunctionCall(Function::Str, args) if matches!(args.as_slice(), [Expression::Variable(v)] if v == variable) => {
            Some(literal.value().to_string())
        }
        _ => None,
    }
}

/// The classes `member` is required to be an instance of, and how many class patterns state
/// them. A class pattern whose class the query does not name is left out of the first, and so is
/// one whose `STR` filters name two different classes (no row matches it then).
fn classes_of(parts: &Parts, member: &Variable) -> (Vec<String>, usize) {
    let triples: Vec<&Required> = parts
        .required
        .iter()
        .filter(|r| is_class_triple(r, member))
        .collect();
    let classes = triples
        .iter()
        .filter_map(|r| match &r.triple.object {
            TermPattern::NamedNode(class) => Some(class.as_str().to_string()),
            TermPattern::Variable(v) => {
                let mut names = parts.filters.iter().filter_map(|f| string_of(f, v));
                let first = names.next()?;
                names.all(|name| name == first).then_some(first)
            }
            _ => None,
        })
        .collect();
    (classes, triples.len())
}

/// A page of members: `pattern` grouped by the member, ordered by the `MIN` of the probe's
/// timestamps, `key`.
fn members(
    rules: &TypeRules,
    pattern: &GraphPattern,
    variables: &[Variable],
    aggregates: &[(Variable, AggregateExpression)],
    key: &Variable,
) -> Option<(Vec<Target>, Variable)> {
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
    let mut parts = Parts::default();
    if !collect(pattern, None, &mut parts) {
        return None;
    }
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
                    return None;
                }
                parents.push(parent_of(&inner, member)?);
                branch_parts.push(inner);
            }
        }
        _ => return None,
    }
    // The probe: `?r rdf:reifies <<( ?member <flag> <value> )>>` and `?r timestamp ?time`.
    let (class, probe_at, time_at, reifier) =
        parts.required.iter().enumerate().find_map(|(i, r)| {
            let (reifier, triple) = reifies(r.triple)?;
            let is_probe = r.graph.is_none()
                && variable(&triple.subject) == Some(member)
                && !matches!(triple.predicate, NamedNodePattern::Variable(_));
            is_probe.then_some(())?;
            let TermPattern::NamedNode(value) = &triple.object else {
                return None;
            };
            let flag = (predicate(triple)?, value.as_str());
            let (j, _) = parts.required.iter().enumerate().find(|(_, t)| {
                t.graph.is_none()
                    && predicate(t.triple) == Some(ONT_TIMESTAMP)
                    && variable(&t.triple.subject) == Some(reifier)
                    && variable(&t.triple.object) == Some(time)
            })?;
            let class = classes_of(&parts, member).0.into_iter().find(|class| {
                probe_of(rules, class).is_some_and(|p| (p.0.as_str(), p.1.as_str()) == flag)
            })?;
            Some((class, i, j, reifier))
        })?;
    // No other pattern restricts the probe's reifiers or times: the earliest of them would not
    // be the member's time in the index then. A `VALUES` of the members selects from the list.
    // A `BIND` from the reifier or the time is the same restriction under another name.
    let selected = [member.as_str(), reifier.as_str(), time.as_str()];
    let mut own = vec![reifier.as_str(), time.as_str()];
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
        .any(|(n, r)| n != probe_at && n != time_at && triple_mentions(r.triple, &own))
        || parts.filters.iter().any(|f| filter_mentions(f, &own))
        || parts.binds(&selected)
        || branch_parts.iter().any(|b| {
            b.required.iter().any(|r| triple_mentions(r.triple, &own))
                || b.filters.iter().any(|f| filter_mentions(f, &own))
                || b.binds(&selected)
        });
    if restricted {
        return None;
    }
    let scope = |parent| Target::Members {
        class: class.clone(),
        parent,
    };
    let targets = if parents.is_empty() {
        vec![scope(None)]
    } else {
        parents.into_iter().map(|p| scope(Some(p))).collect()
    };
    Some((targets, member.clone()))
}

/// A page of the links of one source and predicate: the reifier `?r` with its timestamp `key`.
fn links(pattern: &GraphPattern, key: &Variable) -> Option<(Vec<Target>, Variable)> {
    let mut parts = Parts::default();
    if !collect(pattern, None, &mut parts) || !parts.unions.is_empty() {
        return None;
    }
    let reifier = parts.required.iter().find_map(|t| {
        (t.graph.is_none()
            && predicate(t.triple) == Some(ONT_TIMESTAMP)
            && variable(&t.triple.object) == Some(key))
        .then(|| variable(&t.triple.subject))?
    })?;
    let target = parts.required.iter().find_map(|r| {
        let (variable, triple) = reifies(r.triple)?;
        (r.graph.is_none() && variable == reifier).then_some(())?;
        Some(Target::Links {
            source: parts.iri(&triple.subject)?.to_string(),
            predicate: predicate(triple)?.to_string(),
        })
    })?;
    // A `VALUES` of the reifiers or the times selects from the list.
    if parts.binds(&[reifier.as_str(), key.as_str()]) {
        return None;
    }
    Some((vec![target], reifier.clone()))
}

impl Count {
    fn of(rules: &TypeRules, pattern: &GraphPattern) -> Option<Self> {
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
                _ => return None,
            }
        };
        let [(aggregate, function)] = aggregates.as_slice() else {
            return None;
        };
        if !variables.is_empty() {
            return None;
        }
        let mut parts = Parts::default();
        if !collect(inner, None, &mut parts) || !parts.unions.is_empty() {
            return None;
        }
        let targets = match function {
            AggregateExpression::FunctionCall {
                name: AggregateFunction::Count,
                expr: Expression::Variable(counted),
                distinct,
            } => {
                let reifier = parts
                    .required
                    .iter()
                    .find_map(|r| reifies(r.triple).map(|(v, _)| v));
                if reifier == Some(counted) {
                    links_count(&parts)?
                } else if *distinct {
                    members_count(rules, &parts, counted)?
                } else {
                    return None;
                }
            }
            AggregateExpression::CountSolutions { .. } => links_count(&parts)?,
            _ => return None,
        };
        Some(Count {
            targets,
            aggregate: aggregate.clone(),
        })
    }
}

/// The links of one source and predicate, when `parts` hold that and nothing else: one row per
/// link.
fn links_count(parts: &Parts) -> Option<Vec<Target>> {
    let [only] = parts.required.as_slice() else {
        return None;
    };
    let (reifier, triple) = reifies(only.triple)?;
    // Any target: a variable of its own (not the source's, not the reifier's), that no `VALUES`
    // binds.
    let plain_object = variable(&triple.object).is_some_and(|object| {
        variable(&triple.subject) != Some(object)
            && object != reifier
            && !parts.binds(&[object.as_str(), reifier.as_str()])
    });
    let clean = only.graph.is_none()
        && plain_object
        && parts.filters.is_empty()
        && !parts.optional
        && !matches!(triple.predicate, NamedNodePattern::Variable(_));
    clean.then_some(())?;
    Some(vec![Target::Links {
        source: parts.iri(&triple.subject)?.to_string(),
        predicate: predicate(triple)?.to_string(),
    }])
}

/// The members of one class (or of its concrete classes), under one parent or not, when `parts`
/// hold that and nothing else.
fn members_count(rules: &TypeRules, parts: &Parts, counted: &Variable) -> Option<Vec<Target>> {
    if parts.optional {
        return None;
    }
    let (classes, class_patterns) = classes_of(parts, counted);
    let class = classes.first()?;
    if classes.len() != class_patterns || classes.iter().any(|other| other != class) {
        return None;
    }
    // Every filter is `isIRI(?counted)` or the match of a class name.
    let is_iri = |expr: &Expression| {
        matches!(
            expr,
            Expression::FunctionCall(Function::IsIri, args)
                if matches!(args.as_slice(), [Expression::Variable(v)] if v == counted)
        )
    };
    let names_class = |expr: &Expression| {
        parts
            .required
            .iter()
            .filter(|r| is_class_triple(r, counted))
            .filter_map(|r| variable(&r.triple.object))
            .any(|v| string_of(expr, v).is_some())
    };
    if !parts.filters.iter().all(|f| is_iri(f) || names_class(f)) {
        return None;
    }
    // No `VALUES` selects among the members or their class.
    let selected: Vec<&str> = parts
        .required
        .iter()
        .filter(|r| is_class_triple(r, counted))
        .filter_map(|r| variable(&r.triple.object))
        .chain([counted])
        .map(Variable::as_str)
        .collect();
    if parts.binds(&selected) {
        return None;
    }
    // Every pattern is a class pattern or the parent.
    let parent = parent_of(parts, counted);
    if parts.required.len() != class_patterns + usize::from(parent.is_some()) {
        return None;
    }
    Some(
        concrete_classes(rules, class)?
            .into_iter()
            .map(|class| Target::Members {
                class,
                parent: parent.clone(),
            })
            .collect(),
    )
}

/// The candidates of `page` as a `VALUES` joined into its sub-select `node`, and the rows of that
/// sub-select alone. The window grows until it has a full page or holds every member.
fn read_page(
    reader: &Reader,
    stop: &EvalStop,
    page: &Page,
    node: &GraphPattern,
    asked: &Asked,
    run: &mut impl FnMut(Query) -> Result<Rendered, Error>,
) -> Result<Option<(GraphPattern, Rendered)>, Error> {
    let first = page.offset.saturating_add(page.limit);
    let ceiling = first.saturating_add(MAX_SCAN);
    let mut need = first;
    loop {
        if let Some(err) = stop.stopped_err("query") {
            return Err(err);
        }
        let Some(window) = reader.window(stop, &page.targets, page.newest_first, need)? else {
            return Ok(None);
        };
        let restricted = inject(node, &values(&page.candidate, &window.names));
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

/// The sub-selects of `pattern` the index answers, and the pattern with their answers in place.
fn read_sites(
    store: &SparqlStore,
    stop: &EvalStop,
    guard: &Guard,
    sites: &[Site],
    asked: &Asked,
    run: &mut impl FnMut(Query) -> Result<Rendered, Error>,
) -> Result<Option<String>, Error> {
    let Some(reader) = Reader::open(store) else {
        return Ok(None);
    };
    #[cfg(test)]
    fire(&BEFORE_READS, store);
    let mut swaps: Vec<(*const GraphPattern, GraphPattern)> = Vec::new();
    // The rows of the one page, when the query is a `SELECT` of that page alone.
    let mut alone: Option<Rendered> = None;
    for site in sites {
        match &site.kind {
            Kind::Count(count) => {
                let Some(total) = reader.count(&count.targets)? else {
                    return Ok(None);
                };
                swaps.push((site.node, with_count(site.node, &count.aggregate, total)));
            }
            Kind::Page(page) => {
                let Some((restricted, rendered)) =
                    read_page(&reader, stop, page, site.node, asked, run)?
                else {
                    return Ok(None);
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
    // A write during the reads or the query, or rules installed (even ones replaced and
    // installed again), means the answers may not be the query's: the plain path runs.
    if !guard.holds(store)? {
        return Ok(None);
    }
    Ok(Some(rendered.json))
}
