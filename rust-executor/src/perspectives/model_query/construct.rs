//! A page of roots as one RDF graph.
//!
//! A client that holds a page of root ids can read them with one SPARQL
//! CONSTRUCT instead of a hydration pass per class: the answer is the roots'
//! own triples, and a client maps them to its objects. `querySparql` runs the
//! text this module builds.

use super::utils::{emittable_iri, validate_iri};
use crate::perspectives::sparql_store::datasets::View;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};

/// The CONSTRUCT that returns every triple of `roots`, or only the triples
/// with a predicate in `predicates` when that list is not empty.
///
/// An id or predicate that cannot be written as an IRI term matches nothing,
/// so it is left out. With no usable root the query matches nothing.
pub fn construct_roots(roots: &[String], predicates: &[String]) -> String {
    fn term(s: &String) -> Option<&str> {
        validate_iri(s).ok().filter(|s| emittable_iri(s))
    }
    let values = |list: Vec<&str>| {
        list.iter()
            .map(|iri| format!("<{iri}>"))
            .collect::<Vec<_>>()
            .join(" ")
    };
    let roots = values(roots.iter().filter_map(|s| term(s)).collect());
    let filter = if predicates.is_empty() {
        String::new()
    } else {
        let usable = values(predicates.iter().filter_map(|s| term(s)).collect());
        format!(" VALUES ?p {{ {usable} }}")
    };
    format!("CONSTRUCT {{ ?s ?p ?o }} WHERE {{ VALUES ?s {{ {roots} }}{filter} ?s ?p ?o }}")
}

/// Read `roots` from `store` as triples of admitted links: a JSON list of
/// `{subject, predicate, object}`.
pub fn read_roots(
    store: &SparqlStore,
    stop: &EvalStop,
    roots: &[String],
    predicates: &[String],
) -> anyhow::Result<String> {
    store
        .viewing(View::Admitted)
        .query_arbitrary(stop, &construct_roots(roots, predicates))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn roots_and_predicates_are_values_lists() {
        let q = construct_roots(&["ns://a".into(), "ns://b".into()], &["ns://p".into()]);
        assert_eq!(
            q,
            "CONSTRUCT { ?s ?p ?o } WHERE { VALUES ?s { <ns://a> <ns://b> } \
             VALUES ?p { <ns://p> } ?s ?p ?o }"
        );
    }

    #[test]
    fn an_id_that_is_no_iri_is_left_out() {
        let q = construct_roots(&["ns://a".into(), "a> . } DROP".into()], &[]);
        assert_eq!(
            q,
            "CONSTRUCT { ?s ?p ?o } WHERE { VALUES ?s { <ns://a> } ?s ?p ?o }"
        );
    }
}
