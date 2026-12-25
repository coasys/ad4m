//! A page ordered by creation time: an instance's `createdAt` is its earliest admitted link, and
//! the page is cut in that order.
//!
//! The store holds a plain triple exactly when at least one reifier of it exists
//! (`write_link_quads_proof` writes both, `remove_link_quads` keeps the triple while a reifier
//! remains), so a query may bind the triple first and then read its reifiers.
//!
//! The cases: two links on one triple from different authors, a removed link, an unverified link
//! and links of both statuses.

use super::test_helpers::read_from_json;
use super::types::{ModelQueryInput, OrderDirection};
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::types::{Link, LinkExpression, LinkStatus};

const RDF_REIFIES: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies";

/// A class the type index serves is dated by its derived `since`: one plain triple of the
/// type index, no reifier. A class it does not serve has none.
#[test]
fn an_indexed_class_is_dated_by_its_derived_since() {
    use super::compile::since_pattern;
    use super::lower::read_shape;
    use std::collections::HashMap;

    let model = |class: &str, json: &str| {
        super::shape::parse_shape_from_json(json, class).expect("the shape parses")
    };
    let task = model(
        "pt://Task",
        r#"{"className":"pt://Task","properties":{"type":{"predicate":"pt://type","required":true,"flag":true,"initial":"pt://Task"}},"relations":{}}"#,
    );
    let note = model(
        "pt://Note",
        r#"{"className":"pt://Note","properties":{"title":{"predicate":"pt://title","required":true}},"relations":{}}"#,
    );
    let free = model(
        "pt://Free",
        r#"{"className":"pt://Free","properties":{"free":{"predicate":"pt://free"}},"relations":{}}"#,
    );
    let named = HashMap::new();
    assert_eq!(
        since_pattern(&read_shape(&task, &named, None, true), "?s", "?t").as_deref(),
        Some("GRAPH derived:all { ?s <ad4m://derived/since/pt://Task> ?t }")
    );
    assert_eq!(
        since_pattern(&read_shape(&note, &named, None, true), "?s", "?t").as_deref(),
        Some("GRAPH derived:all { ?s <ad4m://derived/since/pt://Note> ?t }")
    );
    // A class with no constraint has no `since`, and a read with no type rule has no index.
    assert_eq!(
        since_pattern(&read_shape(&free, &named, None, true), "?s", "?t"),
        None
    );
    assert_eq!(
        since_pattern(&read_shape(&task, &named, None, false), "?s", "?t"),
        None
    );
}

const TASK_SHAPE_JSON: &str = r#"{
    "className": "Task",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"pt://Task"}
    },
    "relations": {}
}"#;

const NOTE_SHAPE_JSON: &str = r#"{
    "className": "Note",
    "properties": {
        "title": {"predicate":"pt://title","required":true}
    },
    "relations": {}
}"#;

fn at(second: u32) -> chrono::DateTime<chrono::Utc> {
    use chrono::TimeZone;
    chrono::Utc
        .with_ymd_and_hms(2026, 9, 23, 12, 0, second)
        .unwrap()
}

/// A link signed by `signer` at `second`, with `status`.
fn signed(
    signer: &TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    second: u32,
    status: LinkStatus,
) -> LinkExpression {
    let mut l = LinkExpression::from(signer.sign_at(
        Link {
            source: source.to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        },
        at(second),
    ));
    l.status = Some(status);
    assert!(l.compute_proof_valid(), "the fixture must verify");
    l
}

/// A Shared link that names `signer` as its author but whose signature does
/// not cover its target.
fn forged(
    signer: &TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    second: u32,
) -> LinkExpression {
    let mut l = signed(
        signer,
        source,
        predicate,
        "literal:string:what-was-signed",
        second,
        LinkStatus::Shared,
    );
    l.data.target = target.to_string();
    assert!(!l.compute_proof_valid(), "the fixture must not verify");
    l
}

/// Instances `p/1` to `p/6` on `predicate` = `target`, each a case of the
/// contract (the earliest admitted link, by second):
///
/// - `p/1`: one link at 10.
/// - `p/2`: the same triple from author A at 20 and author B at 5: 5.
/// - `p/3`: A at 3 and B at 1, then B's link removed: 3. The triple stays.
/// - `p/4`: one link at 2, removed: not an instance.
/// - `p/5`: an unverified link at 0 and a verified one at 15: 15, or 0 on the
///   handle that reads the unadmitted links.
/// - `p/6`: a Local link at 4 and a Shared one at 25: 4, 25 under
///   `linkStatus: Shared`, 4 under `linkStatus: Local`.
fn seed(store: &SparqlStore, predicate: &str, target: &str) {
    let a = TestSigner::generate();
    let b = TestSigner::generate();
    let shared = LinkStatus::Shared;
    let link = |signer: &TestSigner, source: &str, second: u32, status: LinkStatus| {
        signed(signer, source, predicate, target, second, status)
    };

    store
        .add_link(&link(&a, "pt://p/1", 10, shared.clone()))
        .unwrap();

    store
        .add_link(&link(&a, "pt://p/2", 20, shared.clone()))
        .unwrap();
    store
        .add_link(&link(&b, "pt://p/2", 5, shared.clone()))
        .unwrap();

    store
        .add_link(&link(&a, "pt://p/3", 3, shared.clone()))
        .unwrap();
    let removed = link(&b, "pt://p/3", 1, shared.clone());
    store.add_link(&removed).unwrap();
    store.remove_link(&removed).unwrap();

    let gone = link(&a, "pt://p/4", 2, shared.clone());
    store.add_link(&gone).unwrap();
    store.remove_link(&gone).unwrap();

    store
        .add_link(&forged(&a, "pt://p/5", predicate, target, 0))
        .unwrap();
    store
        .add_link(&link(&b, "pt://p/5", 15, shared.clone()))
        .unwrap();

    store
        .add_link(&link(&a, "pt://p/6", 4, LinkStatus::Local))
        .unwrap();
    store.add_link(&link(&b, "pt://p/6", 25, shared)).unwrap();
}

/// The store invariant: no reifier of a link triple exists without the triple, after adds and
/// removals.
fn assert_every_reifier_has_its_triple(store: &SparqlStore) {
    let orphans = store
        .query(
            &EvalStop::none(),
            &format!(
                "SELECT ?r WHERE {{ ?r <{RDF_REIFIES}> <<( ?s ?p ?o )>> . \
                 FILTER NOT EXISTS {{ ?s ?p ?o }} }}"
            ),
        )
        .unwrap();
    let rows: Vec<serde_json::Value> = serde_json::from_str(&orphans).unwrap();
    assert!(rows.is_empty(), "reifiers without their triple: {orphans}");
}

async fn ids(
    store: &SparqlStore,
    class: &str,
    shape_json: &str,
    q: ModelQueryInput,
) -> Vec<String> {
    read_from_json(store, class, &q, shape_json)
        .await
        .unwrap()
        .instances
        .iter()
        .map(|i| i["id"].as_str().unwrap().to_string())
        .collect()
}

fn page(
    limit: Option<usize>,
    offset: Option<usize>,
    direction: OrderDirection,
    link_status: Option<LinkStatus>,
) -> ModelQueryInput {
    ModelQueryInput {
        order: Some(vec![("createdAt".to_string(), direction)]),
        limit,
        offset,
        link_status,
        ..Default::default()
    }
}

fn sorted(mut v: Vec<String>) -> Vec<String> {
    v.sort();
    v
}

/// Every case of [`seed`] through a page, for one class.
async fn assert_paged_contract(class: &str, shape_json: &str, predicate: &str, target: &str) {
    let store = SparqlStore::new(None).unwrap();
    seed(&store, predicate, target);
    assert_every_reifier_has_its_triple(&store);

    let p = |n: u32| format!("pt://p/{n}");
    let asc = OrderDirection::ASC;
    let desc = OrderDirection::DESC;

    // Default guard: verified links of any status.
    let expected = vec![p(3), p(6), p(2), p(1), p(5)];
    let got = ids(&store, class, shape_json, page(Some(10), None, asc, None)).await;
    assert_eq!(got, expected, "{class}: default guard, ascending");
    let got = ids(&store, class, shape_json, page(Some(10), None, desc, None)).await;
    let mut reversed = expected.clone();
    reversed.reverse();
    assert_eq!(got, reversed, "{class}: default guard, descending");
    let got = ids(&store, class, shape_json, page(Some(2), Some(1), asc, None)).await;
    assert_eq!(got, vec![p(6), p(2)], "{class}: limit 2, offset 1");
    // A page selects the same instances as a read without one.
    let unpaged = ids(&store, class, shape_json, page(None, None, asc, None)).await;
    assert_eq!(sorted(unpaged), sorted(expected), "{class}: no page");

    // An unverified earlier link moves p/5 only on the handle that reads it.
    let got = ids(
        &store.with_unadmitted(),
        class,
        shape_json,
        page(Some(10), None, asc, None),
    )
    .await;
    assert_eq!(
        got,
        vec![p(5), p(3), p(6), p(2), p(1)],
        "{class}: with the unadmitted links"
    );

    // Status: the order reads only links of the asked status.
    let got = ids(
        &store,
        class,
        shape_json,
        page(Some(10), None, asc, Some(LinkStatus::Shared)),
    )
    .await;
    assert_eq!(
        got,
        vec![p(3), p(2), p(1), p(5), p(6)],
        "{class}: linkStatus Shared"
    );
    let got = ids(
        &store,
        class,
        shape_json,
        page(Some(10), None, asc, Some(LinkStatus::Local)),
    )
    .await;
    assert_eq!(got, vec![p(6)], "{class}: linkStatus Local");
}

#[tokio::test]
async fn a_paged_flag_class_keeps_its_instances_and_order() {
    assert_paged_contract("Task", TASK_SHAPE_JSON, "ad4m://type", "pt://Task").await;
}

#[tokio::test]
async fn a_paged_required_class_keeps_its_instances_and_order() {
    assert_paged_contract("Note", NOTE_SHAPE_JSON, "pt://title", "literal:string:note").await;
}
