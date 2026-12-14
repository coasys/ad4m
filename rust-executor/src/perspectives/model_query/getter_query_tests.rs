//! Getters inside the model query: one store query returns the instances with their getter values,
//! and a getter the filter or sort reads is evaluated for it.

use super::getter_query::select_with_source;
use super::test_helpers::{
    prop, read_fixture, read_from_json, shape, signed_link, StaticShapeResolver,
};
use super::types::{ModelQueryInput, ModelQueryResult};
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::LinkExpression;
use serde_json::{json, Value};

pub(super) const SHAPE: &str = r#"{
    "className": "Post",
    "properties": {
        "type": { "predicate": "ad4m://type", "required": true, "flag": true, "initial": "post://Post" },
        "title": { "predicate": "post://title" },
        "hasFlag": { "predicate": "post://never_stored",
            "getter": "ASK WHERE { <Base> <post://flag> ?f }" },
        "latest": { "predicate": "post://never_stored",
            "getter": "SELECT ?v WHERE { <Base> <post://version> ?v } ORDER BY DESC(?v) LIMIT 1" },
        "kinds": { "predicate": "post://never_stored",
            "getter": "SELECT DISTINCT ?target WHERE { <Base> <post://tag> ?tag . ?tag rdf:type ?target }" }
    },
    "relations": {
        "replies": { "predicate": "post://reply", "kind": "hasMany",
            "getter": "SELECT ?target WHERE { <Base> <post://reply> ?target }" }
    }
}"#;

const RDF_TYPE: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
const RDFS_CLASS: &str = "http://www.w3.org/2000/01/rdf-schema#Class";

fn link(source: &str, predicate: &str, target: &str, ts: u32) -> LinkExpression {
    signed_link(
        source,
        predicate,
        target,
        &format!("2024-01-01T00:00:{ts:02}Z"),
    )
}

/// Post `n`: its flag and title.
fn post(store: &SparqlStore, n: usize, ts: &mut u32) -> String {
    let id = format!("post://{n}");
    for (p, t) in [
        ("ad4m://type", "post://Post".to_string()),
        ("post://title", format!("literal:string:post {n}")),
    ] {
        *ts += 1;
        store.add_link(&link(&id, p, &t, *ts)).unwrap();
    }
    id
}

fn add(store: &SparqlStore, ts: &mut u32, s: &str, p: &str, t: &str) {
    *ts += 1;
    store.add_link(&link(s, p, t, *ts)).unwrap();
}

async fn find(store: &SparqlStore, query: Value) -> ModelQueryResult {
    let input: ModelQueryInput = serde_json::from_value(query).unwrap();
    read_from_json(store, "Post", &input, SHAPE).await.unwrap()
}

fn instance<'a>(result: &'a ModelQueryResult, id: &str) -> &'a Value {
    result
        .instances
        .iter()
        .find(|i| i["id"] == id)
        .unwrap_or_else(|| panic!("{id} in {:?}", result.instances))
}

/// Posts 1..=3: post 1 has a flag, two versions, two replies and a tag whose class is read through
/// the `rdf:` prefix; post 2 has one reply; post 3 has nothing.
pub(super) fn seeded() -> SparqlStore {
    let store = SparqlStore::new(None).unwrap();
    let mut ts = 0;
    let p1 = post(&store, 1, &mut ts);
    let p2 = post(&store, 2, &mut ts);
    post(&store, 3, &mut ts);
    add(&store, &mut ts, &p1, "post://flag", "literal:boolean:true");
    add(&store, &mut ts, &p1, "post://version", "literal:number:1");
    add(&store, &mut ts, &p1, "post://version", "literal:number:7");
    add(&store, &mut ts, &p1, "post://reply", "reply://a");
    add(&store, &mut ts, &p1, "post://reply", "reply://b");
    add(&store, &mut ts, &p1, "post://tag", "tag://x");
    add(&store, &mut ts, "tag://x", RDF_TYPE, RDFS_CLASS);
    add(&store, &mut ts, &p2, "post://reply", "reply://c");
    store
}

/// A page query answers its getters in the hydration query itself: one store query reads them, as
/// a `LATERAL` subquery, and the values are the getters' results per instance.
#[tokio::test]
async fn a_page_query_carries_its_getters_in_one_store_query() {
    let store = seeded();
    let before = store.queries_run().len();

    let result = find(
        &store,
        json!({ "order": [["timestamp", "ASC"]], "limit": 3 }),
    )
    .await;

    let queries = store.queries_run().split_off(before);
    let with_getters: Vec<&String> = queries
        .iter()
        .filter(|q| q.contains("BIND(\"g\" AS ?_side)"))
        .collect();
    assert_eq!(with_getters.len(), 1, "{queries:#?}");
    assert!(with_getters[0].contains("LATERAL"), "{}", with_getters[0]);

    let one = instance(&result, "post://1");
    assert_eq!(one["hasFlag"], json!(true));
    assert_eq!(one["latest"], json!("7"));
    let mut replies: Vec<&str> = one["replies"]
        .as_array()
        .unwrap()
        .iter()
        .filter_map(Value::as_str)
        .collect();
    replies.sort();
    assert_eq!(replies, vec!["reply://a", "reply://b"]);
    assert_eq!(instance(&result, "post://2")["hasFlag"], json!(false));
    assert_eq!(
        instance(&result, "post://2")["replies"],
        json!(["reply://c"])
    );
    assert_eq!(instance(&result, "post://3")["replies"], json!([]));
    assert!(instance(&result, "post://3").get("latest").is_none());
}

/// A getter names its instance `?source` (or `$source`) as well as `<Base>`: each instance reads
/// only its own values. The same text inside an IRI or a string, or inside a longer variable name,
/// is left as it is written.
#[tokio::test]
async fn a_getter_may_name_its_instance_source() {
    let shape = r#"{
        "className": "Post",
        "properties": {
            "type": { "predicate": "ad4m://type", "required": true, "flag": true, "initial": "post://Post" },
            "hasFlag": { "predicate": "post://never_stored",
                "getter": "ASK WHERE { ?source <post://flag> ?f }" },
            "latest": { "predicate": "post://never_stored",
                "getter": "SELECT ?v WHERE { ?source <post://version> ?v } ORDER BY DESC(?v) LIMIT 1" },
            "origin": { "predicate": "post://never_stored",
                "getter": "SELECT ?sourceId WHERE { $source <post://from?source=feed> ?sourceId FILTER(STRLEN(\"?source\") = 7) }" }
        },
        "relations": {
            "replies": { "predicate": "post://reply", "kind": "hasMany",
                "getter": "SELECT ?source ?target WHERE { ?source <post://reply> ?target }" }
        }
    }"#;
    let store = seeded();
    let mut ts = 30;
    add(
        &store,
        &mut ts,
        "post://2",
        "post://from?source=feed",
        "feed://a",
    );

    let input: ModelQueryInput = serde_json::from_value(json!({ "limit": 3 })).unwrap();
    let result = read_from_json(&store, "Post", &input, shape).await.unwrap();

    let read = |id: &str| {
        let post = instance(&result, id);
        let mut replies: Vec<&str> = post["replies"]
            .as_array()
            .unwrap()
            .iter()
            .filter_map(Value::as_str)
            .collect();
        replies.sort();
        json!([post["hasFlag"], post["latest"], post["origin"], replies])
    };
    assert_eq!(
        read("post://1"),
        json!([true, "7", null, ["reply://a", "reply://b"]])
    );
    assert_eq!(
        read("post://2"),
        json!([false, null, "feed://a", ["reply://c"]])
    );
    assert_eq!(read("post://3"), json!([false, null, null, []]));
}

/// A getter that names `rdf:` reads it as the evaluator's prefix table defines it.
#[tokio::test]
async fn a_getter_body_may_use_the_prefix_table() {
    let store = seeded();

    let result = find(&store, json!({ "limit": 3 })).await;

    assert_eq!(instance(&result, "post://1")["kinds"], json!(RDFS_CLASS));
}

/// The scalar getter's own `LIMIT 1` holds for each instance, not for the whole page.
#[tokio::test]
async fn a_scalar_getter_limit_applies_per_instance() {
    let store = SparqlStore::new(None).unwrap();
    let mut ts = 0;
    for n in 1..=3 {
        let id = post(&store, n, &mut ts);
        for v in 0..3 {
            add(
                &store,
                &mut ts,
                &id,
                "post://version",
                &format!("literal:number:{}", n * 10 + v),
            );
        }
    }

    let result = find(&store, json!({ "limit": 3 })).await;

    for (n, want) in [(1, "12"), (2, "22"), (3, "32")] {
        assert_eq!(
            instance(&result, &format!("post://{n}"))["latest"],
            json!(want)
        );
    }
}

/// A `where` on a getter-backed property the store cannot answer reads the getter's value, and
/// the total counts what it kept.
#[tokio::test]
async fn a_where_on_a_getter_reads_its_value() {
    let store = seeded();

    let result = find(
        &store,
        json!({ "where": { "hasFlag": true }, "count": true }),
    )
    .await;

    let ids: Vec<&str> = result
        .instances
        .iter()
        .map(|i| i["id"].as_str().unwrap())
        .collect();
    assert_eq!(ids, vec!["post://1"], "{:?}", result.instances);
    assert_eq!(result.total_count, Some(1));
}

#[test]
fn the_source_is_projected_by_a_getter_select() {
    let (select, column) = select_with_source(
        "SELECT DISTINCT ?target WHERE { ?source <p> ?target }",
        "?source",
    )
    .unwrap();
    assert_eq!(column, "target");
    assert!(
        select.starts_with("SELECT DISTINCT ?source ?target"),
        "{select}"
    );

    let (select, column) =
        select_with_source("SELECT ?source ?v WHERE { ?source <p> ?v }", "?source").unwrap();
    assert_eq!(column, "v");
    assert_eq!(select, "SELECT ?source ?v WHERE { ?source <p> ?v }");

    let (_, column) = select_with_source(
        "SELECT (COUNT(?x) AS ?n) WHERE { ?source <p> ?x }",
        "?source",
    )
    .unwrap();
    assert_eq!(column, "n");

    assert!(select_with_source("SELECT * WHERE { ?source <p> ?x }", "?source").is_none());
}

/// A property whose getter the store cannot be asked has no value: the instances are read without
/// it.
#[tokio::test]
async fn a_getter_that_is_neither_ask_nor_select_gives_no_value() {
    let store = seeded();
    let mut odd = shape(
        "Post",
        vec![prop("title", "post://title"), prop("odd", "post://odd")],
    );
    odd.target_class = "test://class/Post".to_string();
    odd.properties[1].getter = Some("CONSTRUCT { ?s ?p ?o } WHERE { ?s ?p ?o }".to_string());

    let result = read_fixture(
        &store,
        &odd,
        &ModelQueryInput::default(),
        &StaticShapeResolver::new(),
    )
    .await
    .unwrap();
    assert_eq!(result.instances.len(), 3, "{:?}", result.instances);
    assert!(result.instances.iter().all(|i| i.get("odd").is_none()));
}

/// Timing of a page query over 1,000 posts with four getters each, against the same query with
/// `properties: ["title"]` (no getter runs). Run with `--ignored --nocapture`.
#[tokio::test]
#[ignore]
async fn perf_getters_over_a_thousand_instances() {
    let store = SparqlStore::new(None).unwrap();
    let mut ts = 0;
    for n in 0..1000 {
        let id = post(&store, n, &mut ts);
        add(&store, &mut ts, &id, "post://flag", "literal:boolean:true");
        add(
            &store,
            &mut ts,
            &id,
            "post://version",
            &format!("literal:number:{n}"),
        );
        add(
            &store,
            &mut ts,
            &id,
            "post://reply",
            &format!("reply://{n}"),
        );
        add(&store, &mut ts, &id, "post://tag", "tag://x");
    }
    add(&store, &mut ts, "tag://x", RDF_TYPE, RDFS_CLASS);
    for (what, query) in [
        (
            "1000 instances, no getter",
            json!({ "properties": ["title"] }),
        ),
        ("1000 instances, 4 getters", json!({})),
        (
            "page of 20, 4 getters",
            json!({ "limit": 20, "order": [["timestamp", "ASC"]] }),
        ),
    ] {
        let mut samples = Vec::new();
        for _ in 0..5 {
            let start = std::time::Instant::now();
            let result = find(&store, query.clone()).await;
            samples.push(start.elapsed());
            assert!(!result.instances.is_empty());
        }
        samples.sort();
        eprintln!("{what}: median {:?}", samples[2]);
    }
}

/// A read through the compiler: the getters are compiled into the one query.
async fn read_post(store: &SparqlStore, query: Value) -> Vec<Value> {
    use super::read::read_model;
    use super::test_helpers::StaticShapeResolver;
    use crate::perspectives::sparql_store::EvalStop;

    let (resolver, shape) = StaticShapeResolver::from_json(
        "post://Post",
        &SHAPE.replace("\"className\": \"Post\"", "\"className\": \"post://Post\""),
    )
    .expect("a shape");
    super::test_helpers::ensure_type_rules(store, &[shape.as_ref()], &resolver);
    let input: ModelQueryInput = serde_json::from_value(query).expect("a query");
    read_model(
        &EvalStop::none(),
        &store.as_sole_private_owner().with_unadmitted(),
        &[shape],
        &input,
        &resolver,
        None,
        &[],
    )
    .await
    .expect("a read")
    .instances
}

fn ids_of(instances: &[Value]) -> Vec<&str> {
    instances
        .iter()
        .map(|i| i["id"].as_str().expect("an id"))
        .collect()
}

#[tokio::test]
async fn the_compiler_gives_the_getter_values_in_the_one_query() {
    let store = seeded();
    let found = read_post(&store, json!({})).await;
    let one = found.iter().find(|i| i["id"] == "post://1").unwrap();
    assert_eq!(one["hasFlag"], json!(true));
    assert_eq!(one["latest"], json!("7"));
    assert_eq!(one["kinds"], json!(RDFS_CLASS));
    let mut replies: Vec<&str> = one["replies"]
        .as_array()
        .unwrap()
        .iter()
        .map(|v| v.as_str().unwrap())
        .collect();
    replies.sort();
    assert_eq!(replies, vec!["reply://a", "reply://b"]);
    let three = found.iter().find(|i| i["id"] == "post://3").unwrap();
    assert_eq!(three["hasFlag"], json!(false));
    assert_eq!(three["replies"], json!([]));
}

#[tokio::test]
async fn a_getter_filters_and_orders_the_page() {
    let store = seeded();
    let flagged = read_post(&store, json!({ "where": { "hasFlag": true } })).await;
    assert_eq!(ids_of(&flagged), vec!["post://1"]);
    let unflagged = read_post(&store, json!({ "where": { "hasFlag": false } })).await;
    let mut ids = ids_of(&unflagged);
    ids.sort();
    assert_eq!(ids, vec!["post://2", "post://3"]);
    let latest = read_post(&store, json!({ "where": { "latest": { "gte": 7 } } })).await;
    assert_eq!(ids_of(&latest), vec!["post://1"]);
    // Ascending puts a post with no value last, and the one that has it first.
    let by_latest = read_post(&store, json!({ "order": [["latest", "ASC"]], "limit": 1 })).await;
    assert_eq!(ids_of(&by_latest), vec!["post://1"]);
    let by_flag = read_post(
        &store,
        json!({ "order": [["hasFlag", "DESC"]], "limit": 1 }),
    )
    .await;
    assert_eq!(ids_of(&by_flag), vec!["post://1"]);
}
