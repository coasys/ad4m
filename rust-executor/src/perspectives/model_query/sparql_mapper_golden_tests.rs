//! The store side of the golden files of the SDK's SPARQL mapper.
//!
//! `core/src/model/sparql-mapper.test.ts` writes the shapes of its classes, the `model_query`
//! input of each case and the SPARQL its mapper sends. This test loads the shapes into a store,
//! adds links, runs each SPARQL query as `querySparql` does and each case with `model_query`.
//! The results must equal the committed ones, which the SDK test reads. Set `UPDATE_GOLDEN=1`
//! to write them again.

use super::query::execute_model_query;
use super::shape::load_shape;
use super::test_helpers::StaticShapeResolver;
use super::types::{ModelQueryInput, ShapeResolver};
use crate::agent::signatures::TestSigner;
use crate::perspectives::shacl_parser::parse_shacl_to_links;
use crate::perspectives::sparql_store::type_index::TypeRules;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::perspectives::subject_classes_of::{class_rules, concrete_subject_classes};
use crate::types::{Link, LinkExpression, LinkStatus};
use serde_json::{json, Map, Value};
use std::path::PathBuf;

/// The author the results name, in place of the key this run generates.
const AUTHOR: &str = "did:test:author";

fn fixture(name: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../core/src/model/__fixtures__")
        .join(name)
}

/// The data of the cases. Each link is one millisecond after the one before it.
const DATA: &[(&str, &str, &str)] = &[
    ("ns://p/1", "ns://kind", "ns://person"),
    ("ns://p/1", "ns://name", "literal:string:Ada"),
    ("ns://t/1", "ns://kind", "ns://task"),
    ("ns://t/1", "ns://title", "literal:string:draft"),
    ("ns://t/1", "ns://rank", "literal:number:1"),
    ("ns://t/1", "ns://done", "literal:boolean:false"),
    ("ns://t/1", "ns://tag", "ns://tags/a"),
    ("ns://t/1", "ns://tag", "literal:string:plain%20text"),
    ("ns://t/1", "ns://tag", "ns://tags/a"),
    ("ns://t/1", "ns://owner", "ns://p/1"),
    ("ns://t/2", "ns://kind", "ns://task"),
    ("ns://t/2", "ns://title", "literal:string:second"),
    ("ns://t/2", "ns://rank", "literal:number:3"),
    ("ns://t/2", "ns://done", "literal:boolean:true"),
    // Not a Person, so the typed relation does not hold it.
    ("ns://t/2", "ns://owner", "ns://nobody"),
    // The later values win.
    (
        "ns://t/1",
        "ns://title",
        "literal:string:first%20%22quoted%22%0Aline%20%5C%20%C3%A9",
    ),
    ("ns://t/1", "ns://done", "literal:boolean:true"),
    ("ns://t/3", "ns://kind", "ns://task"),
    ("ns://t/3", "ns://title", "literal:string:third"),
    ("ns://t/4", "ns://kind", "ns://task"),
    ("ns://t/4", "ns://title", "literal:string:fourth"),
    ("ns://t/4", "ns://rank", "literal:number:2.5"),
    // No title, so not a Task.
    ("ns://t/5", "ns://kind", "ns://task"),
    ("ns://c/1", "ns://kind", "ns://comment_kind"),
    ("ns://c/1", "ns://body", "literal:string:one"),
    ("ns://c/2", "ns://kind", "ns://comment_kind"),
    ("ns://c/2", "ns://body", "literal:string:two"),
    ("ns://t/1", "ns://comment", "ns://c/2"),
    ("ns://t/1", "ns://comment", "ns://c/1"),
    ("ns://t/1", "ns://comment", "ns://not_a_comment"),
    ("ns://project", "ns://has_task", "ns://t/3"),
    ("ns://project", "ns://has_task", "ns://t/1"),
    ("ns://project", "ns://has_task", "ns://not_a_task"),
];

fn signed(
    signer: &TestSigner,
    millis: usize,
    source: &str,
    predicate: &str,
    target: &str,
) -> LinkExpression {
    let at = chrono::DateTime::from_timestamp_millis(1_700_000_000_000 + millis as i64)
        .expect("timestamp");
    let link = Link {
        source: source.to_string(),
        predicate: Some(predicate.to_string()),
        target: target.to_string(),
    };
    let mut expression = LinkExpression::from(signer.sign_at(link.normalize(), at));
    expression.status = Some(LinkStatus::Shared);
    expression
}

/// A store with the shapes and the data, and the resolver of those shapes.
fn store(signer: &TestSigner, shapes: &Map<String, Value>) -> (SparqlStore, StaticShapeResolver) {
    let store = SparqlStore::new(None).unwrap();
    let mut millis = 0;
    for (name, shape) in shapes {
        for link in parse_shacl_to_links(&shape.to_string(), name).expect("shape JSON") {
            millis += 1;
            let predicate = link.predicate.as_deref().unwrap_or_default();
            store
                .add_link(&signed(
                    signer,
                    millis,
                    &link.source,
                    predicate,
                    &link.target,
                ))
                .unwrap();
        }
    }
    let resolver = StaticShapeResolver::new();
    let mut classes = Vec::new();
    for name in shapes.keys() {
        let shape = load_shape(&store, name).expect("load shape");
        classes.push(shape.target_class.clone());
        resolver.register(&shape.target_class.clone(), shape.clone());
        resolver.register(name, shape);
    }
    let registered = concrete_subject_classes(&EvalStop::none(), &store).unwrap();
    assert_eq!(registered.len(), classes.len(), "{registered:?}");
    store
        .set_type_rules(TypeRules {
            classes: class_rules(&resolver, registered),
            ..TypeRules::default()
        })
        .unwrap();
    for (i, (source, predicate, target)) in DATA.iter().enumerate() {
        store
            .add_link(&signed(signer, 10_000 + i, source, predicate, target))
            .unwrap();
    }
    // A forged link is not admitted: neither path shows it.
    let mut forged = signed(signer, 20_000, "ns://t/3", "ns://rank", "literal:number:9");
    forged.proof.signature = "00".repeat(64);
    store.add_link(&forged).unwrap();
    (store, resolver)
}

#[tokio::test]
async fn the_sdk_mapper_queries_give_the_committed_results() {
    let golden: Value = serde_json::from_str(
        &std::fs::read_to_string(fixture("sparql-mapper.queries.json")).expect("queries file"),
    )
    .unwrap();
    let signer = TestSigner::generate();
    let (store, resolver) = store(&signer, golden["shapes"].as_object().expect("shapes"));

    let mut results = Map::new();
    for query in golden["queries"].as_array().expect("queries") {
        let query = query.as_str().expect("query text");
        let rows = store
            .query_client(&EvalStop::none(), query, None)
            .unwrap_or_else(|e| panic!("{e}\n{query}"));
        let mut rows: Value = serde_json::from_str(&rows.replace(&signer.did, AUTHOR)).unwrap();
        // The order of the rows of a union is free. The ids query has an order of its own.
        if !query.contains("ORDER BY") {
            rows.as_array_mut()
                .expect("rows")
                .sort_by_key(Value::to_string);
        }
        results.insert(query.to_string(), rows);
    }

    let mut instances = Map::new();
    for case in golden["cases"].as_array().expect("cases") {
        let name = case["name"].as_str().expect("name");
        let shape = resolver
            .get_shape(case["className"].as_str().expect("className"))
            .expect("shape of the case");
        let input: ModelQueryInput =
            serde_json::from_str(case["queryJson"].as_str().expect("queryJson")).unwrap();
        let found = execute_model_query(&store, &shape, &input, &resolver)
            .await
            .unwrap_or_else(|e| panic!("{name}: {e}"));
        let text = serde_json::to_string(&found.instances).unwrap();
        instances.insert(
            name.to_string(),
            serde_json::from_str(&text.replace(&signer.did, AUTHOR)).unwrap(),
        );
    }

    let got = json!({ "results": results, "instances": instances });
    let path = fixture("sparql-mapper.results.json");
    if std::env::var_os("UPDATE_GOLDEN").is_some() {
        let text = serde_json::to_string_pretty(&got).unwrap() + "\n";
        std::fs::write(&path, text).unwrap();
        return;
    }
    let committed: Value =
        serde_json::from_str(&std::fs::read_to_string(&path).expect("results file")).unwrap();
    assert_eq!(
        got, committed,
        "set UPDATE_GOLDEN=1 to write the file again"
    );
}
