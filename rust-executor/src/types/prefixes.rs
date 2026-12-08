//! The prefix table: the short forms the executor expands to full IRIs.
//!
//! A term is expanded when it is exactly `<prefix>:<local>`, with a prefix of [`PREFIXES`] and a
//! local name of letters, digits, `_`, `-` and `.`. All other text stays: `literal:…`, `did:…`,
//! `ad4m://…`, `http://…`, other schemes, and a value with a second `:`.
//!
//! Where the expansion applies:
//!
//! - A link that a client writes ([`expand_link`]): source, predicate and target are expanded
//!   before the link is signed, so the signature covers the full IRIs.
//! - A link query and a model query: the terms that name links ([`expand`],
//!   [`deserialize_term`]).
//! - SPARQL: the prefixes are declared in each query ([`sparql_parser`], [`with_prefixes`]). A
//!   `PREFIX` line of the query replaces the declaration. An IRI in `<…>` is not expanded.
//!
//! A link that arrives signed (from a peer, or `addLinkExpression`) is not changed: a change
//! would break its signature.

use std::borrow::Cow;

use oxigraph::sparql::SparqlEvaluator;
use serde::{Deserialize, Deserializer};
use spargebra::SparqlParser;

use super::core::Link;

/// Each prefix and the IRI it stands for.
pub const PREFIXES: [(&str, &str); 7] = [
    ("rdf", "http://www.w3.org/1999/02/22-rdf-syntax-ns#"),
    ("rdfs", "http://www.w3.org/2000/01/rdf-schema#"),
    ("sh", "http://www.w3.org/ns/shacl#"),
    ("xsd", "http://www.w3.org/2001/XMLSchema#"),
    ("prov", "http://www.w3.org/ns/prov#"),
    ("ldp", "http://www.w3.org/ns/ldp#"),
    ("ad4m", "ad4m://ontology/"),
];

/// `term` with its prefix expanded, or `term` itself (see the module documentation).
pub fn expand(term: &str) -> Cow<'_, str> {
    let Some((prefix, local)) = term.split_once(':') else {
        return Cow::Borrowed(term);
    };
    let named = |c: char| c.is_ascii_alphanumeric() || matches!(c, '_' | '-' | '.');
    if local.is_empty() || !local.chars().all(named) {
        return Cow::Borrowed(term);
    }
    match PREFIXES.iter().find(|(name, _)| *name == prefix) {
        Some((_, iri)) => Cow::Owned(format!("{iri}{local}")),
        None => Cow::Borrowed(term),
    }
}

/// A link that a client writes, with each term expanded. Do not use it on a signed link.
pub fn expand_link(link: Link) -> Link {
    let term = |value: String| match expand(&value) {
        Cow::Owned(full) => full,
        Cow::Borrowed(_) => value,
    };
    Link {
        source: term(link.source),
        predicate: link.predicate.map(term),
        target: term(link.target),
    }
}

/// A SPARQL parser that knows [`PREFIXES`].
pub fn sparql_parser() -> SparqlParser {
    PREFIXES
        .iter()
        .fold(SparqlParser::new(), |parser, (name, iri)| {
            parser
                .with_prefix(*name, *iri)
                .expect("the IRIs of the prefix table are valid")
        })
}

/// `evaluator`, which also knows [`PREFIXES`].
pub fn with_prefixes(evaluator: SparqlEvaluator) -> SparqlEvaluator {
    PREFIXES.iter().fold(evaluator, |evaluator, (name, iri)| {
        evaluator
            .with_prefix(*name, *iri)
            .expect("the IRIs of the prefix table are valid")
    })
}

/// Deserialize a term of a query that names links, expanded.
pub fn deserialize_term<'de, D: Deserializer<'de>>(deserializer: D) -> Result<String, D::Error> {
    let term = String::deserialize(deserializer)?;
    Ok(expand(&term).into_owned())
}

/// [`deserialize_term`] for an optional term.
pub fn deserialize_optional_term<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<String>, D::Error> {
    let term = Option::<String>::deserialize(deserializer)?;
    Ok(term.map(|term| expand(&term).into_owned()))
}

/// [`deserialize_term`] for an optional list of terms. A property name has no `:`, so it stays.
pub fn deserialize_optional_terms<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<Vec<String>>, D::Error> {
    let terms = Option::<Vec<String>>::deserialize(deserializer)?;
    Ok(terms.map(|terms| terms.iter().map(|term| expand(term).into_owned()).collect()))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_an_exact_prefixed_name_is_expanded() {
        assert_eq!(
            expand("rdf:type"),
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type"
        );
        assert_eq!(expand("ad4m:author"), "ad4m://ontology/author");
        assert_eq!(
            expand("xsd:dateTime"),
            "http://www.w3.org/2001/XMLSchema#dateTime"
        );
        for unchanged in [
            "literal:string:rdf:type",
            "literal:rdf",
            "did:key:z6Mk",
            "ad4m://self",
            "http://example.org/rdf:type",
            "sh://path",
            "rdf:",
            "rdf:type:x",
            "ad4m:sealed-box:v1",
            "flux:body",
            "RDF:type",
            "no prefix",
            "sh:a b",
        ] {
            assert_eq!(expand(unchanged), unchanged);
        }
    }

    #[test]
    fn a_prefix_line_of_a_query_replaces_the_declared_one() {
        let query = "PREFIX sh: <test://mine/> SELECT * WHERE { ?s sh:path ?o }";
        let parsed = sparql_parser().parse_query(query).unwrap().to_string();
        assert!(parsed.contains("<test://mine/path>"), "{parsed}");
        let parsed = sparql_parser()
            .parse_query("SELECT * WHERE { ?s rdf:type ?o }")
            .unwrap()
            .to_string();
        assert!(parsed.contains("rdf-syntax-ns#type>"), "{parsed}");
    }
}
