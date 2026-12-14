//! The plan of a restricted page of links. That its rows are those of the query is checked on
//! random worlds in `model_query::ordered_index_tests`.

use super::{inject, values};
use oxigraph::sparql::{QueryResults, SparqlEvaluator};
use oxigraph::store::Store;
use serde_json::Value;
use spargebra::term::Variable;
use spargebra::{Query, SparqlParser};

const LINKS: usize = 2_000;
const PAGE: usize = 20;

/// The most rows one operator of the plan produced.
fn widest(node: &Value) -> u64 {
    let here = node["number of results"].as_u64().unwrap_or(0);
    let children = node["children"].as_array();
    children
        .into_iter()
        .flatten()
        .map(widest)
        .fold(here, u64::max)
}

/// `LINKS` links of one source, each reified with its time, author and body.
fn store() -> Store {
    let mut data = String::new();
    for i in 0..LINKS {
        data.push_str(&format!(
            "<si://s> <si://p> <si://m/{i}> . <si://m/{i}> <si://body> \"{i}\" . \
             <si://r/{i}> <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
             <<( <si://s> <si://p> <si://m/{i}> )>> ; <si://at> {i} ; <si://by> <si://a> . "
        ));
    }
    let store = Store::new().unwrap();
    store.update(&format!("INSERT DATA {{ {data} }}")).unwrap();
    store
}

/// Each way to write the group of a page of links: no operator of the restricted query reads
/// the list, whether the source is written or bound by a `VALUES`.
#[test]
fn a_page_of_links_is_evaluated_from_its_candidates() {
    let store = store();
    let names: Vec<String> = (LINKS - PAGE..LINKS)
        .map(|i| format!("si://r/{i}"))
        .collect();
    let candidates = values(&Variable::new_unchecked("r"), &names);
    for (bound, source) in [("", "<si://s>"), ("VALUES ?s { <si://s> }", "?s")] {
        let link = format!("{source} <si://p> ?m .");
        let reifier = format!(
            "?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> \
             <<( {source} <si://p> ?m )>> ; <si://at> ?t ."
        );
        for group in [
            reifier.clone(),
            format!("{link} {reifier}"),
            format!("{reifier} {link}"),
            format!("{link} {reifier} ?r <si://by> ?who . ?m <si://body> ?body"),
            format!("{link} {reifier} OPTIONAL {{ ?m <si://body> ?body }}"),
            format!("{link} {reifier} FILTER(?t >= 0)"),
        ] {
            let sparql = format!(
                "SELECT ?r ?m ?t WHERE {{ {bound} {group} }} ORDER BY DESC(?t) LIMIT {PAGE}"
            );
            let Ok(Query::Select { pattern, .. }) = SparqlParser::new().parse_query(&sparql) else {
                panic!("not a SELECT: {sparql}");
            };
            let restricted = Query::Select {
                dataset: None,
                pattern: inject(&pattern, &candidates),
                base_iri: None,
            };
            let (results, explanation) = SparqlEvaluator::new()
                .for_query(restricted)
                .on_store(&store)
                .compute_statistics()
                .explain();
            let Ok(QueryResults::Solutions(solutions)) = results else {
                panic!("no solutions: {sparql}");
            };
            assert_eq!(solutions.count(), PAGE, "{sparql}");
            let mut json = Vec::new();
            explanation.write_in_json(&mut json).unwrap();
            let json: Value = serde_json::from_slice(&json).unwrap();
            let widest = widest(&json["plan"]);
            assert!(widest > 0, "the plan has no counts: {:#}", json["plan"]);
            assert!(
                widest <= PAGE as u64,
                "an operator produced {widest} rows for a page of {PAGE}: {sparql}\n{:#}",
                json["plan"]
            );
        }
    }
}
