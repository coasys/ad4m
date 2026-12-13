//! Mount visibility and signed-only evidence through every model-query plan.
use super::query::execute_model_query;
use super::test_helpers::{flag, prop, relation, shape, signed_link, StaticShapeResolver};
use super::types::{ModelQueryInput, VerificationPolicy};
use super::union::execute_union_query;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::{ExpressionProof, LinkStatus};
use serde_json::json;

fn mounted(store: &SparqlStore, source: &str, predicate: &str, target: &str, time: &str) {
    let mut link = signed_link(source, predicate, target, time);
    link.author = "mounttest://author".to_string();
    link.proof = ExpressionProof::default();
    link.status = Some(LinkStatus::Local);
    store.add_mount_links(&[link], "mounttest").unwrap();
}

fn fixture() -> (SparqlStore, StaticShapeResolver) {
    let store = SparqlStore::new(None).unwrap();
    let resolver = StaticShapeResolver::new();
    resolver.register(
        "Task",
        shape(
            "Task",
            vec![
                flag("type", "test://type", "test://Task"),
                prop("title", "test://title"),
                relation("children", "test://child"),
            ],
        ),
    );
    for (id, time) in [("test://a", "20"), ("test://b", "10")] {
        for (predicate, target) in [
            ("test://type", "test://Task"),
            ("test://title", "literal:string:signed"),
        ] {
            store
                .add_link(&signed_link(id, predicate, target, time))
                .unwrap();
        }
    }
    mounted(&store, "test://mirror", "test://type", "test://Task", "1");
    mounted(
        &store,
        "test://mirror",
        "test://title",
        "literal:string:mirror",
        "1",
    );
    // These can change a signed instance's creation time and hydrated value separately.
    mounted(
        &store,
        "test://a",
        "test://title",
        "literal:string:early",
        "2",
    );
    mounted(
        &store,
        "test://a",
        "test://title",
        "literal:string:late",
        "30",
    );
    (store, resolver)
}

#[tokio::test]
async fn mount_policy_survives_ids_selection_count_and_property_fetch() {
    use super::types::ShapeResolver;
    let (store, resolver) = fixture();
    let shape = resolver.get_shape("Task").unwrap();
    for value in [
        json!({}),
        json!({"limit": 2}),
        json!({"limit": 0}),
        json!({"order": {"title": "ASC"}, "limit": 2}),
        json!({"where": {"title": "signed"}}),
    ] {
        for include in [false, true] {
            let mut query: ModelQueryInput = serde_json::from_value(value.clone()).unwrap();
            query.count = Some(true);
            query.include_unverified = Some(include);
            query.verification_policy = VerificationPolicy::SignedOnly;
            let result = execute_model_query(&store, &shape, &query, &resolver)
                .await
                .unwrap();
            assert_eq!(result.total_count, Some(2), "{value}, include={include}");
            assert_eq!(
                result.instances.len(),
                if query.limit == Some(0) { 0 } else { 2 }
            );
            for row in result.instances {
                assert_ne!(row["id"], "test://mirror");
                assert_eq!(row["title"], "signed", "{value}: {row}");
            }
        }
    }
    let ordinary = execute_model_query(&store, &shape, &ModelQueryInput::default(), &resolver)
        .await
        .unwrap();
    assert_eq!(ordinary.instances.len(), 3);
    assert_eq!(
        ordinary
            .instances
            .iter()
            .find(|r| r["id"] == "test://a")
            .unwrap()["title"],
        "late"
    );
}

#[tokio::test]
async fn mount_policy_survives_union_created_at_selection() {
    let (store, resolver) = fixture();
    let classes = vec!["Task".to_string()];
    for (policy, expected) in [
        (VerificationPolicy::SignedOnly, vec!["test://b", "test://a"]),
        (
            VerificationPolicy::SignedOrMounted,
            vec!["test://mirror", "test://a", "test://b"],
        ),
    ] {
        let query = ModelQueryInput {
            count: Some(true),
            verification_policy: policy,
            ..Default::default()
        };
        let result = execute_union_query(&store, &classes, &query, &resolver)
            .await
            .unwrap();
        assert_eq!(result.total_count, Some(expected.len()));
        let ids: Vec<_> = result
            .instances
            .iter()
            .map(|r| r["id"].as_str().unwrap())
            .collect();
        assert_eq!(ids, expected);
        if policy == VerificationPolicy::SignedOnly {
            assert_eq!(result.instances[1]["timestamp"], "1970-01-01T00:00:00.020Z");
        }
    }
}

#[tokio::test]
async fn mount_policy_survives_union_projection_order_before_paging() {
    let (store, resolver) = fixture();
    store
        .add_link(&signed_link("test://b", "test://child", "test://one", "40"))
        .unwrap();
    mounted(&store, "test://a", "test://child", "test://one", "40");
    mounted(&store, "test://a", "test://child", "test://two", "40");
    for include in [false, true] {
        let mut query: ModelQueryInput = serde_json::from_value(json!({
            "order": {"$children": "DESC"}, "limit": 1,
            "projections": {"$children": {"from": "children", "count": true}},
            "includeUnverified": include
        }))
        .unwrap();
        query.verification_policy = VerificationPolicy::SignedOnly;
        let result = execute_union_query(&store, &["Task".to_string()], &query, &resolver)
            .await
            .unwrap();
        assert_eq!(
            result.instances[0]["id"], "test://b",
            "unsigned edges moved the evidence page: {:?}",
            result.instances
        );
        assert_eq!(result.instances[0]["$children"], 1);
    }
}

#[test]
fn mount_writes_advance_the_store_generation_and_wake_readers() {
    let store = SparqlStore::new(None).unwrap();
    let watch = store.watch_writes();
    let before = store.write_generation();
    mounted(
        &store,
        "test://mirror",
        "test://title",
        "literal:string:hello",
        "1",
    );
    assert_eq!(store.write_generation(), before + 1);
    assert!(watch.has_changed().unwrap());
    let added = store
        .additions_since(before, before + 1)
        .expect("new mirror links are additions");
    assert_eq!(added.len(), 1);
    assert_eq!(added[0].source.as_str(), "test://mirror");
    // Rewriting an existing reifier is not an additions-only write.
    mounted(
        &store,
        "test://mirror",
        "test://title",
        "literal:string:hello",
        "1",
    );
    assert_eq!(store.write_generation(), before + 2);
    assert!(store.additions_since(before + 1, before + 2).is_none());
}
