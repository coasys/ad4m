//! The `activity` order key ([`super::ACTIVITY_ORDER_KEY`]).
//!
//! The last activity of an instance is the newest link it is the source of
//! (its creation, its `updatedAt`) or the target of (a row that attached to
//! it). These tests seed a store with links at known seconds and read the
//! order a query gives.

use super::test_helpers::execute_model_query_from_json;
use super::types::{ModelQueryInput, OrderDirection};
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::{ExpressionProof, Link, LinkExpression, LinkStatus};

const TOPIC_SHAPE_JSON: &str = r#"{
    "className": "Topic",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"pt://Topic"},
        "title": {"predicate":"pt://title"}
    },
    "relations": {}
}"#;

fn at(second: u32) -> chrono::DateTime<chrono::Utc> {
    use chrono::TimeZone;
    chrono::Utc
        .with_ymd_and_hms(2026, 11, 18, 12, 0, second)
        .unwrap()
}

fn add(store: &SparqlStore, signer: &TestSigner, s: &str, p: &str, t: &str, second: u32) {
    let mut l = LinkExpression::from(signer.sign_at(
        Link {
            source: s.to_string(),
            predicate: Some(p.to_string()),
            target: t.to_string(),
        },
        at(second),
    ));
    l.status = Some(LinkStatus::Shared);
    assert!(l.compute_proof_valid(), "the fixture must verify");
    store.add_link(&l).unwrap();
}

/// Three topics, created at 1, 2 and 3. Topic 1 gets a new title at 10.
/// Topic 2 gets a row that points to it at 20 (a row of another class that
/// attached to it).
fn seed(store: &SparqlStore) {
    let a = TestSigner::generate();
    for (n, second) in [(1, 1), (2, 2), (3, 3)] {
        let id = format!("pt://topic/{n}");
        add(store, &a, &id, "ad4m://type", "pt://Topic", second);
        add(
            store,
            &a,
            &id,
            "pt://title",
            &format!("literal:string:Topic%20{n}"),
            second,
        );
    }
    add(
        store,
        &a,
        "pt://topic/1",
        "pt://title",
        "literal:string:Topic%201%20renamed",
        10,
    );
    add(store, &a, "pt://item/x", "pt://about", "pt://topic/2", 20);
}

async fn ids(store: &SparqlStore, q: ModelQueryInput) -> Vec<String> {
    execute_model_query_from_json(store, "Topic", &q, TOPIC_SHAPE_JSON)
        .await
        .unwrap()
        .instances
        .iter()
        .map(|i| i["id"].as_str().unwrap().to_string())
        .collect()
}

fn ordered(key: &str, limit: Option<usize>) -> ModelQueryInput {
    ModelQueryInput {
        order: Some(vec![(key.to_string(), OrderDirection::DESC)]),
        limit,
        ..Default::default()
    }
}

#[tokio::test]
async fn activity_puts_a_node_first_after_a_row_attaches_to_it() {
    let store = SparqlStore::new(None).unwrap();
    seed(&store);
    // Creation time alone: newest created first.
    assert_eq!(
        ids(&store, ordered("createdAt", None)).await,
        vec!["pt://topic/3", "pt://topic/2", "pt://topic/1"]
    );
    // Activity: topic 2 (a row attached at 20), topic 1 (changed at 10),
    // topic 3 (created at 3).
    assert_eq!(
        ids(&store, ordered("activity", None)).await,
        vec!["pt://topic/2", "pt://topic/1", "pt://topic/3"]
    );
}

#[tokio::test]
async fn activity_pages_in_the_store_and_counts_all_rows() {
    let store = SparqlStore::new(None).unwrap();
    seed(&store);
    let result = execute_model_query_from_json(
        &store,
        "Topic",
        &ModelQueryInput {
            count: Some(true),
            ..ordered("activity", Some(2))
        },
        TOPIC_SHAPE_JSON,
    )
    .await
    .unwrap();
    let page: Vec<&str> = result
        .instances
        .iter()
        .map(|i| i["id"].as_str().unwrap())
        .collect();
    assert_eq!(page, vec!["pt://topic/2", "pt://topic/1"]);
    assert_eq!(result.total_count, Some(3));

    // Ascending: the least active first.
    let asc = ModelQueryInput {
        order: Some(vec![("activity".to_string(), OrderDirection::ASC)]),
        ..Default::default()
    };
    assert_eq!(
        ids(&store, asc).await,
        vec!["pt://topic/3", "pt://topic/1", "pt://topic/2"]
    );
}

/// A bare `author` filter is matched after hydration. Activity still forces
/// the two-phase plan, whose store COUNT does not see that filter. The total
/// is the filtered rows, not every row the store ordered.
#[tokio::test]
async fn activity_with_a_bare_author_filter_counts_the_matching_rows() {
    let store = SparqlStore::new(None).unwrap();
    let older = TestSigner::generate();
    let newer = TestSigner::generate();
    add(
        &store,
        &older,
        "pt://topic/1",
        "ad4m://type",
        "pt://Topic",
        1,
    );
    add(
        &store,
        &older,
        "pt://topic/1",
        "pt://title",
        "literal:string:Topic%201",
        1,
    );
    add(
        &store,
        &newer,
        "pt://topic/2",
        "ad4m://type",
        "pt://Topic",
        20,
    );
    add(
        &store,
        &newer,
        "pt://topic/2",
        "pt://title",
        "literal:string:Topic%202",
        20,
    );
    let q = ModelQueryInput {
        order: Some(vec![("activity".to_string(), OrderDirection::DESC)]),
        where_clause: Some(
            serde_json::from_value(serde_json::json!({ "author": older.did })).unwrap(),
        ),
        limit: Some(1),
        count: Some(true),
        ..Default::default()
    };
    let result = execute_model_query_from_json(&store, "Topic", &q, TOPIC_SHAPE_JSON)
        .await
        .unwrap();
    let page: Vec<&str> = result
        .instances
        .iter()
        .map(|i| i["id"].as_str().unwrap())
        .collect();
    assert_eq!(page, vec!["pt://topic/1"]);
    assert_eq!(result.total_count, Some(1));
}

/// A `where` the store cannot answer runs after hydration. The activity
/// order still holds, and the window is applied after the filter.
#[tokio::test]
async fn activity_order_holds_with_a_filter() {
    let store = SparqlStore::new(None).unwrap();
    seed(&store);
    let q = ModelQueryInput {
        order: Some(vec![("activity".to_string(), OrderDirection::DESC)]),
        where_clause: Some(
            serde_json::from_value(serde_json::json!({
                "title": {"contains": "Topic"}
            }))
            .unwrap(),
        ),
        limit: Some(2),
        ..Default::default()
    };
    assert_eq!(ids(&store, q).await, vec!["pt://topic/2", "pt://topic/1"]);
}

/// The activity plan sorts by activity alone: a second key would be silently
/// ignored, so the query is refused.
#[tokio::test]
async fn an_activity_order_with_a_second_key_is_refused() {
    let store = SparqlStore::new(None).unwrap();
    seed(&store);
    let q = ModelQueryInput {
        order: Some(vec![
            ("activity".to_string(), OrderDirection::DESC),
            ("title".to_string(), OrderDirection::DESC),
        ]),
        ..Default::default()
    };
    let err = execute_model_query_from_json(&store, "Topic", &q, TOPIC_SHAPE_JSON)
        .await
        .expect_err("a second key after activity must be refused");
    assert!(err.to_string().contains("only key"), "{err}");
}

/// A metadata activity key in any position is the activity plan, which can
/// apply only that key. `title` then `activity` used to sort by title.
#[tokio::test]
async fn activity_as_a_later_key_is_refused() {
    let store = SparqlStore::new(None).unwrap();
    seed(&store);
    for key in ["activity", super::query::ACTIVITY_META_ORDER_KEY] {
        let q = ModelQueryInput {
            order: Some(vec![
                ("title".to_string(), OrderDirection::ASC),
                (key.to_string(), OrderDirection::DESC),
            ]),
            ..Default::default()
        };
        let err = execute_model_query_from_json(&store, "Topic", &q, TOPIC_SHAPE_JSON)
            .await
            .unwrap_err();
        assert!(
            err.to_string().contains("only key"),
            "{key} after title must be refused, got: {err}"
        );
    }
}

/// A declared scalar `activity` is that property, so it may follow another
/// key. `@activity` is still last-activity metadata and stays the only key.
#[tokio::test]
async fn a_declared_activity_property_may_follow_another_key() {
    const SHAPE: &str = r#"{
    "className": "Topic",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"pt://Topic"},
        "title": {"predicate":"pt://title"},
        "activity": {"predicate":"pt://activity"}
    },
    "relations": {}
}"#;
    let store = SparqlStore::new(None).unwrap();
    let a = TestSigner::generate();
    for (id, title, value, second) in [
        ("pt://topic/1", "literal:string:A", "literal:number:1", 1),
        ("pt://topic/2", "literal:string:A", "literal:number:9", 2),
        ("pt://topic/3", "literal:string:B", "literal:number:100", 3),
    ] {
        add(&store, &a, id, "ad4m://type", "pt://Topic", second);
        add(&store, &a, id, "pt://title", title, second);
        add(&store, &a, id, "pt://activity", value, second);
    }
    let q = ModelQueryInput {
        order: Some(vec![
            ("title".to_string(), OrderDirection::ASC),
            ("activity".to_string(), OrderDirection::DESC),
        ]),
        ..Default::default()
    };
    let got: Vec<String> = execute_model_query_from_json(&store, "Topic", &q, SHAPE)
        .await
        .expect("a declared activity property may follow another key")
        .instances
        .iter()
        .map(|i| i["id"].as_str().unwrap().to_string())
        .collect();
    // Title A before B; within A the higher property value first.
    assert_eq!(got, vec!["pt://topic/2", "pt://topic/1", "pt://topic/3"]);

    let meta = ModelQueryInput {
        order: Some(vec![
            ("title".to_string(), OrderDirection::ASC),
            (
                super::query::ACTIVITY_META_ORDER_KEY.to_string(),
                OrderDirection::DESC,
            ),
        ]),
        ..Default::default()
    };
    let err = execute_model_query_from_json(&store, "Topic", &meta, SHAPE)
        .await
        .expect_err("@activity after another key must be refused");
    assert!(err.to_string().contains("only key"), "{err}");
}

/// A shape that declares a scalar property named `activity` keeps ordering by
/// that property's value, not by last activity.
#[tokio::test]
async fn a_declared_activity_property_orders_by_its_value() {
    const SHAPE: &str = r#"{
    "className": "Topic",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"pt://Topic"},
        "activity": {"predicate":"pt://activity"}
    },
    "relations": {}
}"#;
    let store = SparqlStore::new(None).unwrap();
    let a = TestSigner::generate();
    // Topic 1 is older but has the higher value.
    add(&store, &a, "pt://topic/1", "ad4m://type", "pt://Topic", 1);
    add(
        &store,
        &a,
        "pt://topic/1",
        "pt://activity",
        "literal:number:100",
        1,
    );
    add(&store, &a, "pt://topic/2", "ad4m://type", "pt://Topic", 2);
    add(
        &store,
        &a,
        "pt://topic/2",
        "pt://activity",
        "literal:number:1",
        2,
    );
    let got: Vec<String> =
        execute_model_query_from_json(&store, "Topic", &ordered("activity", None), SHAPE)
            .await
            .unwrap()
            .instances
            .iter()
            .map(|i| i["id"].as_str().unwrap().to_string())
            .collect();
    assert_eq!(got, vec!["pt://topic/1", "pt://topic/2"]);
}

/// `@activity` stays last-activity order when the class declares a property
/// named `activity`. Topic 2 was written later, so it comes first even though
/// its property value is the smaller one.
#[tokio::test]
async fn meta_activity_key_ignores_a_declared_activity_property() {
    const SHAPE: &str = r#"{
    "className": "Topic",
    "properties": {
        "type": {"predicate":"ad4m://type","required":true,"flag":true,"initial":"pt://Topic"},
        "activity": {"predicate":"pt://activity"}
    },
    "relations": {}
}"#;
    let store = SparqlStore::new(None).unwrap();
    let a = TestSigner::generate();
    add(&store, &a, "pt://topic/1", "ad4m://type", "pt://Topic", 1);
    add(
        &store,
        &a,
        "pt://topic/1",
        "pt://activity",
        "literal:number:100",
        1,
    );
    add(&store, &a, "pt://topic/2", "ad4m://type", "pt://Topic", 2);
    add(
        &store,
        &a,
        "pt://topic/2",
        "pt://activity",
        "literal:number:1",
        2,
    );
    let got: Vec<String> = execute_model_query_from_json(
        &store,
        "Topic",
        &ordered(super::query::ACTIVITY_META_ORDER_KEY, None),
        SHAPE,
    )
    .await
    .unwrap()
    .instances
    .iter()
    .map(|i| i["id"].as_str().unwrap().to_string())
    .collect();
    assert_eq!(got, vec!["pt://topic/2", "pt://topic/1"]);
}

/// `2025-01-01T10:00:00+02:00` is 08:00Z, earlier than `2025-01-01T09:00:00Z`,
/// but it sorts later as text. A later epoch-digit timestamp sorts earlier as
/// text than either. Activity order follows the instant. The stored text is
/// unchanged. An unparseable timestamp does not win on its spelling.
#[tokio::test]
async fn activity_orders_timestamps_as_instants() {
    let store = SparqlStore::new(None).unwrap();
    // Lexical descending order would be garbage, offset, zulu, digits.
    for (id, ts) in [
        ("pt://topic/offset", "2025-01-01T10:00:00+02:00"),
        ("pt://topic/zulu", "2025-01-01T09:00:00Z"),
        ("pt://topic/digits", "1893456000000"),
        ("pt://topic/garbage", "not-a-time"),
    ] {
        store
            .add_link(&LinkExpression {
                author: "did:key:activity-order".to_string(),
                timestamp: ts.to_string(),
                data: Link {
                    source: id.to_string(),
                    predicate: Some("ad4m://type".to_string()),
                    target: "pt://Topic".to_string(),
                },
                proof: ExpressionProof {
                    key: "key".to_string(),
                    signature: "00".to_string(),
                },
                status: Some(LinkStatus::Shared),
            })
            .unwrap();
    }
    let q = ModelQueryInput {
        order: Some(vec![("activity".to_string(), OrderDirection::DESC)]),
        include_unverified: Some(true),
        ..Default::default()
    };
    assert_eq!(
        ids(&store, q).await,
        vec![
            "pt://topic/digits",
            "pt://topic/zulu",
            "pt://topic/offset",
            "pt://topic/garbage",
        ]
    );
    let stored = store
        .query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            r#"SELECT ?ts WHERE {
                <pt://topic/offset> ?p ?o .
                ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( <pt://topic/offset> ?p ?o )>> .
                ?r <ad4m://ontology/timestamp> ?ts
            }"#,
        )
        .unwrap();
    assert!(
        stored.contains("2025-01-01T10:00:00+02:00"),
        "the stored timestamp stays the signed text: {stored}"
    );
}
