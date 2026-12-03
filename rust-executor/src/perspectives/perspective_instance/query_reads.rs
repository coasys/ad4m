//! What a SPARQL query reads: the link predicates whose writes can change its result.
//!
//! The executor re-runs a SPARQL live query when a committed write has one of these
//! predicates. The answer comes from the parsed query, not from its text, so it holds for
//! every way to write a pattern (`;` lists, `a`, prefixed names, property paths, `EXISTS`,
//! sub-selects).
//!
//! A query that can read more than its predicates name re-runs on every write:
//! - a variable predicate, a negated property set, or `DESCRIBE`;
//! - a graph that is not a link graph (a derived graph changes when the membership of its
//!   subjects changes), or a graph variable;
//! - link metadata (author, timestamp, status) of a reifier that no pattern beside it ties
//!   to a predicate;
//! - a path of length zero between two variables, which matches every node;
//! - `SERVICE`, and text that does not parse.
//!
//! An extra re-run costs one query. A missed one leaves a client with an old result.

use crate::perspectives::sparql_store::datasets::{LOCAL_LINKS, SHARED_LINKS};
use crate::perspectives::sparql_store::is_link_metadata;
use crate::types::prefixes;
use spargebra::algebra::{
    AggregateExpression, Expression, GraphPattern, OrderExpression, PropertyPathExpression,
};
use spargebra::term::{NamedNodePattern, TermPattern, TriplePattern};
use spargebra::Query;
use std::collections::HashSet;

const RDF_REIFIES: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies";

/// The base of relative IRIs while parsing. A getter writes its record as `<Base>`.
const PLACEHOLDER_BASE: &str = "ad4m-reads:/";

/// The predicates whose writes can change the result of `query`. An empty set means that
/// every write can.
pub(super) fn read_predicates(query: &str) -> HashSet<String> {
    parsed_reads(query).unwrap_or_default()
}

/// `None`: every write can change the result.
fn parsed_reads(query: &str) -> Option<HashSet<String>> {
    let parser = prefixes::sparql_parser()
        .with_base_iri(PLACEHOLDER_BASE)
        .ok()?;
    let (dataset, pattern) = match parser.parse_query(query).ok()? {
        Query::Select {
            dataset, pattern, ..
        }
        | Query::Ask {
            dataset, pattern, ..
        }
        | Query::Construct {
            dataset, pattern, ..
        } => (dataset, pattern),
        Query::Describe { .. } => return None,
    };
    if let Some(dataset) = dataset {
        let mut named = dataset.default.iter().chain(dataset.named.iter().flatten());
        if named.any(|graph| !is_link_graph(graph.as_str())) {
            return None;
        }
    }
    let mut reads = Reads(HashSet::new());
    reads.pattern(&pattern)?;
    Some(reads.0)
}

fn is_link_graph(graph: &str) -> bool {
    graph == SHARED_LINKS || graph == LOCAL_LINKS
}

/// Whether `path` can match a node against itself with no link.
fn matches_length_zero(path: &PropertyPathExpression) -> bool {
    use PropertyPathExpression as Path;
    match path {
        Path::ZeroOrMore(_) | Path::ZeroOrOne(_) => true,
        Path::Reverse(inner) | Path::OneOrMore(inner) => matches_length_zero(inner),
        Path::Sequence(a, b) => matches_length_zero(a) && matches_length_zero(b),
        Path::Alternative(a, b) => matches_length_zero(a) || matches_length_zero(b),
        Path::NamedNode(_) | Path::NegatedPropertySet(_) => false,
    }
}

/// The predicates collected so far. Each method answers `None` when the part it reads can
/// change with any write.
struct Reads(HashSet<String>);

impl Reads {
    fn predicate(&mut self, predicate: &str) -> Option<()> {
        if is_link_metadata(predicate) || predicate.starts_with(PLACEHOLDER_BASE) {
            return None;
        }
        self.0.insert(predicate.to_string());
        Some(())
    }

    fn pattern(&mut self, pattern: &GraphPattern) -> Option<()> {
        match pattern {
            GraphPattern::Bgp { patterns } => self.triples(patterns),
            GraphPattern::Path {
                subject,
                path,
                object,
            } => {
                let open = |term: &TermPattern| {
                    matches!(term, TermPattern::Variable(_) | TermPattern::BlankNode(_))
                };
                if open(subject) && open(object) && matches_length_zero(path) {
                    return None;
                }
                self.path(path)
            }
            GraphPattern::Join { left, right }
            | GraphPattern::Lateral { left, right }
            | GraphPattern::Union { left, right }
            | GraphPattern::Minus { left, right } => {
                self.pattern(left)?;
                self.pattern(right)
            }
            GraphPattern::LeftJoin {
                left,
                right,
                expression,
            } => {
                self.pattern(left)?;
                self.pattern(right)?;
                expression.iter().try_for_each(|e| self.expression(e))
            }
            GraphPattern::Filter { expr, inner } => {
                self.expression(expr)?;
                self.pattern(inner)
            }
            GraphPattern::Extend {
                inner, expression, ..
            } => {
                self.expression(expression)?;
                self.pattern(inner)
            }
            GraphPattern::OrderBy { inner, expression } => {
                for key in expression {
                    let (OrderExpression::Asc(e) | OrderExpression::Desc(e)) = key;
                    self.expression(e)?;
                }
                self.pattern(inner)
            }
            GraphPattern::Group {
                inner, aggregates, ..
            } => {
                for (_, aggregate) in aggregates {
                    if let AggregateExpression::FunctionCall { expr, .. } = aggregate {
                        self.expression(expr)?;
                    }
                }
                self.pattern(inner)
            }
            GraphPattern::Graph { name, inner } => match name {
                NamedNodePattern::NamedNode(graph) if is_link_graph(graph.as_str()) => {
                    self.pattern(inner)
                }
                _ => None,
            },
            GraphPattern::Project { inner, .. }
            | GraphPattern::Distinct { inner }
            | GraphPattern::Reduced { inner }
            | GraphPattern::Slice { inner, .. } => self.pattern(inner),
            GraphPattern::Values { .. } => Some(()),
            GraphPattern::Service { .. } => None,
        }
    }

    /// One basic graph pattern. The metadata of a reifier changes with the links of the
    /// predicate that the same pattern says it reifies.
    fn triples(&mut self, triples: &[TriplePattern]) -> Option<()> {
        let tied: HashSet<&TermPattern> = triples
            .iter()
            .filter(|t| {
                matches!(&t.predicate, NamedNodePattern::NamedNode(p) if p.as_str() == RDF_REIFIES)
                    && matches!(&t.object, TermPattern::Triple(link)
                        if matches!(link.predicate, NamedNodePattern::NamedNode(_)))
            })
            .map(|t| &t.subject)
            .collect();
        for triple in triples {
            let NamedNodePattern::NamedNode(predicate) = &triple.predicate else {
                return None;
            };
            let predicate = predicate.as_str();
            if predicate == RDF_REIFIES {
                let TermPattern::Triple(link) = &triple.object else {
                    return None;
                };
                let NamedNodePattern::NamedNode(reified) = &link.predicate else {
                    return None;
                };
                self.predicate(reified.as_str())?;
            } else if is_link_metadata(predicate) {
                if !tied.contains(&triple.subject) {
                    return None;
                }
            } else {
                self.predicate(predicate)?;
            }
        }
        Some(())
    }

    fn path(&mut self, path: &PropertyPathExpression) -> Option<()> {
        use PropertyPathExpression as Path;
        match path {
            Path::NamedNode(predicate) => self.predicate(predicate.as_str()),
            Path::Reverse(inner)
            | Path::ZeroOrMore(inner)
            | Path::OneOrMore(inner)
            | Path::ZeroOrOne(inner) => self.path(inner),
            Path::Sequence(a, b) | Path::Alternative(a, b) => {
                self.path(a)?;
                self.path(b)
            }
            Path::NegatedPropertySet(_) => None,
        }
    }

    /// An expression reads links through `EXISTS` only.
    fn expression(&mut self, expression: &Expression) -> Option<()> {
        use Expression as E;
        match expression {
            E::Exists(pattern) => self.pattern(pattern),
            E::NamedNode(_) | E::Literal(_) | E::Variable(_) | E::Bound(_) => Some(()),
            E::UnaryPlus(a) | E::UnaryMinus(a) | E::Not(a) => self.expression(a),
            E::Or(a, b)
            | E::And(a, b)
            | E::Equal(a, b)
            | E::SameTerm(a, b)
            | E::Greater(a, b)
            | E::GreaterOrEqual(a, b)
            | E::Less(a, b)
            | E::LessOrEqual(a, b)
            | E::Add(a, b)
            | E::Subtract(a, b)
            | E::Multiply(a, b)
            | E::Divide(a, b) => {
                self.expression(a)?;
                self.expression(b)
            }
            E::If(a, b, c) => {
                self.expression(a)?;
                self.expression(b)?;
                self.expression(c)
            }
            E::In(a, rest) => {
                self.expression(a)?;
                rest.iter().try_for_each(|e| self.expression(e))
            }
            E::Coalesce(all) | E::FunctionCall(_, all) => {
                all.iter().try_for_each(|e| self.expression(e))
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::read_predicates;

    fn reads(query: &str) -> Vec<String> {
        let mut out: Vec<String> = read_predicates(query).into_iter().collect();
        out.sort();
        out
    }

    #[test]
    fn every_way_to_write_a_pattern_names_its_predicates() {
        for (where_clause, expected) in [
            ("?s <p://a> ?t", vec!["p://a"]),
            (
                "<n://x> <p://a> ?t . ?t <p://b> \"v\"",
                vec!["p://a", "p://b"],
            ),
            ("?s <p://a> ?x ; <p://b> ?y", vec!["p://a", "p://b"]),
            (
                "?s a <n://T> ; <p://a> ?x",
                vec!["http://www.w3.org/1999/02/22-rdf-syntax-ns#type", "p://a"],
            ),
            ("?s <p://a>/^<p://b> ?o", vec!["p://a", "p://b"]),
            ("?s <p://a>+ ?o", vec!["p://a"]),
            ("<n://x> <p://a>* ?o", vec!["p://a"]),
            (
                "?s <p://a> ?x OPTIONAL { ?s <p://b> ?y } MINUS { ?s <p://c> ?z }",
                vec!["p://a", "p://b", "p://c"],
            ),
            (
                "?s <p://a> ?x FILTER NOT EXISTS { ?s <p://b> ?y }",
                vec!["p://a", "p://b"],
            ),
            (
                "?s <p://a> ?x { SELECT ?s (COUNT(?y) AS ?n) { ?s <p://b> ?y } GROUP BY ?s }",
                vec!["p://a", "p://b"],
            ),
            (
                "?s <p://a> ?x LATERAL { SELECT ?x ?y { ?x <p://b> ?y } LIMIT 1 }",
                vec!["p://a", "p://b"],
            ),
            (
                "GRAPH <ad4m://graph/shared> { ?s <p://a> ?x }",
                vec!["p://a"],
            ),
            (
                "?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?s <p://a> ?o )>> ; \
                 <ad4m://ontology/author> ?who",
                vec!["p://a"],
            ),
            ("?s <p://a> <Base>", vec!["p://a"]),
        ] {
            let query = format!("SELECT * WHERE {{ {where_clause} }}");
            assert_eq!(reads(&query), expected, "{where_clause}");
        }
        assert_eq!(
            reads("PREFIX ex: <ex://> ASK { ?s ex:a ?o }"),
            ["ex://a"],
            "a prefixed name"
        );
        assert_eq!(
            reads("CONSTRUCT { ?s <p://made> ?o } WHERE { ?s <p://a> ?o }"),
            ["p://a"],
            "the template reads nothing"
        );
    }

    #[test]
    fn a_query_that_reads_more_than_it_names_re_runs_on_every_write() {
        for query in [
            "SELECT * { ?s ?p ?o }",
            "SELECT * { ?s <p://a> ?x . ?x ?p ?o }",
            "SELECT * { ?s !<p://a> ?o }",
            "SELECT * { ?s <p://a>* ?o }",
            "SELECT * { GRAPH ?g { ?s <p://a> ?o } }",
            "SELECT * { GRAPH <ad4m://derived/current> { ?s <p://a> ?o } }",
            "SELECT * FROM <ad4m://derived/current> { ?s <p://a> ?o }",
            "SELECT * { GRAPH <ad4m://derived/shared> { ?s a <n://T> } }",
            "SELECT * { ?r <ad4m://ontology/author> ?who }",
            "SELECT * { ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> ?link }",
            "SELECT * { <<?s ?p ?o>> <ad4m://ontology/author> ?who }",
            "SELECT * { ?s <p://a> ?o FILTER EXISTS { ?s ?p ?x } }",
            "SELECT * { SERVICE <http://other/sparql> { ?s <p://a> ?o } }",
            "DESCRIBE <n://x>",
            "SELECT * { ?s <relative> ?o }",
            "not a query",
        ] {
            assert_eq!(reads(query), Vec::<String>::new(), "{query}");
        }
    }
}
