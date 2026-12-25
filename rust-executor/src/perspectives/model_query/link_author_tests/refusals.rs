//! A per-link `author` is answered on the link itself, whatever stands beside
//! it, and an `author` where there is no link to check is an `Err`.

use super::*;

/// `ns://r/forged`: Mallory wrote `agent -> mallory` on admin's instance.
/// `ns://r/admin`: admin wrote that link.
fn forged_and_admin_written() -> SparqlStore {
    let store = SparqlStore::new(None).unwrap();
    for (id, writer) in [("ns://r/forged", MALLORY), ("ns://r/admin", ADMIN)] {
        role_instance(
            &store,
            id,
            ADMIN,
            &[
                (writer, "ns://agent", lit(MALLORY)),
                (ADMIN, "ns://note", lit("seen")),
            ],
        );
    }
    store
}

/// A per-link `author`, nested or side by side, still reads the author of the
/// link when it stands beside a time condition or inside an `OR` with one.
#[tokio::test]
async fn a_per_link_author_beside_a_time_condition_reads_the_link() {
    let store = forged_and_admin_written();
    for where_clause in [
        json!({ "agent": { "eq": MALLORY, "author": ADMIN }, "timestamp": T0 }),
        json!({ "agent": MALLORY, "author": ADMIN, "timestamp": T0 }),
        json!({ "OR": [
            { "agent": { "eq": MALLORY, "author": ADMIN } },
            { "timestamp": "1999-01-01T00:00:00.000Z" }
        ] }),
    ] {
        assert_eq!(
            ids_on_every_plan(&store, where_clause.clone()).await,
            vec!["ns://r/admin"],
            "{where_clause}"
        );
    }
}

/// `not` on a relation with an `author`: that author wrote a link of the
/// relation, and none of the links they wrote reaches the value.
#[tokio::test]
async fn not_with_an_author_on_a_relation_reads_their_links() {
    let store = SparqlStore::new(None).unwrap();
    role_instance(
        &store,
        "ns://r/bob",
        ADMIN,
        &[
            (ADMIN, "ns://member", BOB.to_string()),
            (MALLORY, "ns://member", ALICE.to_string()),
        ],
    );
    role_instance(
        &store,
        "ns://r/alice",
        ADMIN,
        &[(ADMIN, "ns://member", ALICE.to_string())],
    );
    role_instance(
        &store,
        "ns://r/mallorys",
        ADMIN,
        &[(MALLORY, "ns://member", BOB.to_string())],
    );
    assert_eq!(
        ids_on_every_plan(
            &store,
            json!({ "member": { "not": ALICE, "author": ADMIN } })
        )
        .await,
        vec!["ns://r/bob"]
    );
}

/// Beside a getter the side-by-side form scopes the link-backed siblings, and
/// the getter condition holds as it is written.
#[tokio::test]
async fn side_by_side_beside_a_getter_and_a_link_scopes_the_link() {
    let store = forged_and_admin_written();
    let (resolver, shape) = reviewer_with_getter();

    assert_eq!(
        ids_on_every_plan_of(
            &store,
            &shape,
            &resolver,
            json!({ "agent": MALLORY, "computed": { "not": "x" }, "author": ADMIN }),
        )
        .await,
        vec!["ns://r/admin"]
    );
    assert!(ids_on_every_plan_of(
        &store,
        &shape,
        &resolver,
        json!({ "agent": MALLORY, "computed": { "not": "seen" }, "author": ADMIN }),
    )
    .await
    .is_empty());
}

/// A per-link `author` inside a quantifier's nested clause reads the linked
/// record's own link, with a time condition on that record beside it.
#[tokio::test]
async fn a_per_link_author_inside_a_quantifier_reads_the_linked_link() {
    let (store, task_shape, resolver) = task_review_fixture();
    let nested = |verdict: Value, timestamp: &str| json!({ "reviews": { "some": { "verdict": verdict, "timestamp": timestamp } } });
    let by_admin = json!({ "eq": "approved", "author": ADMIN });

    assert_eq!(
        ids_on_every_plan_of(&store, &task_shape, &resolver, nested(by_admin.clone(), T0)).await,
        vec!["ns://t/honest"]
    );
    assert_eq!(
        ids_on_every_plan_of(
            &store,
            &task_shape,
            &resolver,
            nested(json!("approved"), T0)
        )
        .await,
        vec!["ns://t/forged", "ns://t/honest"]
    );
    // The reviews were created at `T0`, not a second later.
    assert!(ids_on_every_plan_of(
        &store,
        &task_shape,
        &resolver,
        nested(by_admin, "2026-01-01T00:00:01.000Z")
    )
    .await
    .is_empty());
}

/// `author` nested under a getter property inside a quantifier's nested clause
/// is the malformed-`author` error, the same as at the top level.
#[tokio::test]
async fn a_nested_author_under_a_getter_inside_a_quantifier_is_an_error() {
    use super::super::types::ShapeResolver;

    let (store, task_shape, resolver) = task_review_fixture();
    // The Review shape plus `computed`, a getter-backed property, as in
    // `reviewer_with_getter`.
    let mut review_shape = (*resolver.get_shape("Review").unwrap()).clone();
    let mut computed = review_shape
        .properties
        .iter()
        .find(|p| p.name == "verdict")
        .unwrap()
        .clone();
    computed.name = "computed".to_string();
    computed.predicate = String::new();
    computed.getter = Some("SELECT ?target WHERE { <Base> <ns://verdict> ?target }".to_string());
    review_shape.properties.push(computed);
    resolver.register("Review", review_shape);

    let nested = |computed: Value| json!({ "reviews": { "some": { "computed": computed } } });

    let err = refused_on_every_plan_of(
        &store,
        &task_shape,
        &resolver,
        nested(json!({ "eq": "approved", "author": ADMIN })),
    )
    .await;
    assert!(err.contains("not a property stored as a link"), "{err}");

    // The control: without the `author` the same clause is not an error.
    ids_on_every_plan_of(&store, &task_shape, &resolver, nested(json!("approved"))).await;
}

/// `author` nested under something with no link to check is malformed.
#[tokio::test]
async fn a_nested_author_without_a_link_is_an_error() {
    let store = SparqlStore::new(None).unwrap();
    role_instance(
        &store,
        "ns://r/forged",
        ADMIN,
        &[(MALLORY, "ns://agent", lit(MALLORY))],
    );
    let (resolver, shape) = reviewer_with_getter();

    for where_clause in [
        json!({ "computed": { "eq": "x", "author": ADMIN } }),
        json!({ "timestamp": { "author": ADMIN } }),
        json!({ "id": { "eq": "ns://r/forged", "author": ADMIN } }),
        json!({ "OR": [{ "timestamp": { "gt": 0, "author": ADMIN } }] }),
    ] {
        let err = refused_on_every_plan_of(&store, &shape, &resolver, where_clause).await;
        assert!(err.contains("not a property stored as a link"), "{err}");
    }
}

/// `eq` beside another value operator, and an author value that is not a DID
/// form, are malformed and say why.
#[tokio::test]
async fn malformed_eq_and_author_values_are_errors() {
    let store = SparqlStore::new(None).unwrap();
    role_instance(&store, "ns://r/a", ADMIN, &[]);

    for (where_clause, reason) in [
        (
            json!({ "agent": { "eq": "x", "not": "y" } }),
            "`eq` cannot be combined",
        ),
        (
            json!({ "agent": { "eq": { "gt": 1 } } }),
            "`eq` takes a value",
        ),
        (
            json!({ "agent": { "author": { "gt": 1 } } }),
            "`author` must be a DID",
        ),
        (
            json!({ "agent": "x", "author": { "gt": 1 } }),
            "`author` must be a DID",
        ),
    ] {
        let err = refused_on_every_plan(&store, where_clause.clone()).await;
        assert!(err.contains(reason), "{where_clause}: {err}");
    }
}

/// A `where` on a value that a Language holds is tested in Rust, where an instance has no links.
/// What asks about a link stays in the store; where it cannot, the query is refused, so neither
/// a dropped condition nor a negated one admits a row.
#[tokio::test]
async fn a_per_link_author_beside_a_language_held_value_is_never_skipped() {
    let store = forged_and_admin_written();
    for id in ["ns://r/forged", "ns://r/admin"] {
        store
            .add_link(&link(ADMIN, id, "ns://file", &lit("doc"), T0))
            .unwrap();
    }
    let (_, mut shape) = reviewer();
    let mut file = shape
        .properties
        .iter()
        .find(|p| p.name == "note")
        .unwrap()
        .clone();
    file.name = "file".to_string();
    file.predicate = "ns://file".to_string();
    file.resolve_language = Some("test://lang".to_string());
    shape.properties.push(file);
    let resolver = StaticShapeResolver::new();
    resolver.register("Reviewer", shape.clone());

    let held = json!({ "contains": "doc" });
    let admin_wrote = json!({ "eq": MALLORY, "author": ADMIN });
    for (where_clause, expected) in [
        (
            json!({ "file": held }),
            vec!["ns://r/admin", "ns://r/forged"],
        ),
        (
            json!({ "file": held, "agent": admin_wrote }),
            vec!["ns://r/admin"],
        ),
        (
            json!({ "file": held, "NOT": { "agent": admin_wrote } }),
            vec!["ns://r/forged"],
        ),
        (
            json!({ "author": ADMIN, "OR": [{ "file": held }] }),
            vec!["ns://r/admin", "ns://r/forged"],
        ),
    ] {
        let found = ids_on_every_plan_of(&store, &shape, &resolver, where_clause.clone()).await;
        assert_eq!(found, expected, "{where_clause}");
    }

    for where_clause in [
        json!({ "file": held, "agent": MALLORY, "author": ADMIN }),
        json!({ "file": { "contains": "doc", "author": ADMIN } }),
        json!({ "OR": [{ "agent": admin_wrote }, { "file": held }] }),
        json!({ "NOT": { "file": { "contains": "absent" }, "agent": admin_wrote } }),
        json!({ "OR": [{ "file": held, "author": ADMIN }] }),
    ] {
        let err = refused_on_every_plan_of(&store, &shape, &resolver, where_clause.clone()).await;
        assert!(err.contains("a Language holds"), "{where_clause}: {err}");
    }
}
