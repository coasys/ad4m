//! A per-anchor limit is the first N rows of each anchor.
//!
//! The store cuts each anchor in a `LATERAL` subquery. The oracle runs the same id phase
//! without a limit, which gives every `(source, anchor)` row in the order of the page, and keeps
//! the first N rows of each anchor. The two row lists must be equal, in the same order.

use super::index_membership_tests::Rng;
use super::sparql_builder::build_instance_sparql;
use super::test_helpers::{ensure_type_rules, flag, prop, shape, signed_link, StaticShapeResolver};
use super::types::{
    InstanceQueryPlan, ModelQueryInput, ModelShape, OrderDirection, Scope, ScopeDirection, SortKey,
    SparqlPagination,
};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use serde_json::Value;
use std::collections::HashMap;

const KIND: &str = "ns://kind";
const RANK: &str = "ns://rank";
const REPLY: &str = "ns://reply";
const LIKE: &str = "ns://like";
const BY: &str = "ns://by";
const NAME: &str = "ns://name";

/// Anchors in `<…>` form, and one that cannot be written so (the store holds it all the same).
const ANCHORS: [&str; 5] = [
    "ns://a/0",
    "ns://a/1",
    "ns://a/2",
    "ns://a/3",
    "literal://string:legacy",
];

fn comment() -> ModelShape {
    shape(
        "ns://models/Comment",
        vec![flag("kind", KIND, "ns://comment"), prop("rank", RANK)],
    )
}

/// Comments under the anchors. A comment can be under two anchors, ranks and timestamps
/// repeat, and each comment has some likes and an author with a name.
fn store() -> SparqlStore {
    let store = SparqlStore::new(None).unwrap();
    let mut rng = Rng(0x6A09_E667_F3BC_C908);
    let mut tick = 0u64;
    let mut add = |subject: &str, predicate: &str, target: &str| {
        tick += 1;
        // Three links share one timestamp, so ties are common.
        let link = signed_link(subject, predicate, target, &(tick / 3).to_string());
        store.add_link(&link).unwrap();
    };
    for person in 0..4 {
        let name = format!("literal:string:p{}", person % 3);
        add(&format!("ns://person/{person}"), NAME, &name);
    }
    for i in 0..80 {
        let id = format!("ns://c/{i}");
        add(&id, KIND, "ns://comment");
        let anchor = ANCHORS[rng.below(ANCHORS.len() as u64) as usize];
        add(anchor, REPLY, &id);
        add(anchor, "ad4m://has_child", &id);
        if rng.below(4) == 0 {
            let other = ANCHORS[rng.below(ANCHORS.len() as u64) as usize];
            add(other, REPLY, &id);
        }
        if rng.below(5) != 0 {
            let rank = format!("literal:number:{}", rng.below(7));
            add(&id, RANK, &rank);
        }
        for like in 0..rng.below(4) {
            add(&id, LIKE, &format!("ns://like/{i}/{like}"));
        }
        let person = format!("ns://person/{}", rng.below(4));
        add(&id, BY, &person);
    }
    ensure_type_rules(&store, &[&comment()], &StaticShapeResolver::new(), false);
    store
}

fn sort_keys() -> Vec<fn() -> SortKey> {
    vec![
        || SortKey::Timestamp,
        || SortKey::Property(RANK.to_string()),
        || SortKey::Projection(LIKE.to_string()),
        || SortKey::RelationProperty {
            rel_pred: BY.to_string(),
            prop_pred: NAME.to_string(),
        },
    ]
}

/// The `(source, anchor)` rows of the id phase.
fn rows(
    store: &SparqlStore,
    query: &ModelQueryInput,
    sort_key: SortKey,
    direction: OrderDirection,
    per_anchor: Option<usize>,
) -> Vec<(String, String)> {
    let pagination = SparqlPagination {
        sort_key,
        direction,
        offset: None,
        limit: None,
        keyset: None,
        per_anchor,
    };
    let InstanceQueryPlan::TwoPhase {
        pagination_subquery,
        ..
    } = build_instance_sparql(&comment(), query, Some(&pagination), None)
    else {
        panic!("a paged plan has two phases");
    };
    assert_eq!(
        pagination_subquery.contains("LATERAL"),
        per_anchor.is_some()
    );
    let json = store
        .query(&EvalStop::none(), &pagination_subquery)
        .unwrap_or_else(|e| panic!("{e}\n{pagination_subquery}"));
    let rows: Vec<Value> = serde_json::from_str(&json).unwrap();
    rows.iter()
        .map(|row| {
            (
                row["source"].as_str().unwrap().to_string(),
                row["_anchor"].as_str().unwrap().to_string(),
            )
        })
        .collect()
}

fn first_of_each_anchor(rows: &[(String, String)], n: usize) -> Vec<(String, String)> {
    let mut kept: HashMap<&str, usize> = HashMap::new();
    rows.iter()
        .filter(|(_, anchor)| {
            let count = kept.entry(anchor).or_default();
            *count += 1;
            *count <= n
        })
        .cloned()
        .collect()
}

fn scoped(anchors: &[&str], predicate: &str, direction: ScopeDirection) -> ModelQueryInput {
    ModelQueryInput {
        parent: Some(Scope::Traverse {
            ids: anchors.iter().map(|a| a.to_string()).collect(),
            predicate: Some(predicate.to_string()),
            transitive: false,
            direction,
            limit_per_anchor: Some(3),
            levels: None,
            max_depth: None,
        }),
        ..Default::default()
    }
}

fn check(store: &SparqlStore, query: &ModelQueryInput, label: &str) {
    for sort_key in sort_keys() {
        for direction in [OrderDirection::ASC, OrderDirection::DESC] {
            let every = rows(store, query, sort_key(), direction, None);
            assert!(!every.is_empty(), "{label}: the scope has rows");
            for n in [0, 1, 3, 100] {
                assert_eq!(
                    rows(store, query, sort_key(), direction, Some(n)),
                    first_of_each_anchor(&every, n),
                    "{label}: n = {n}, {direction:?}"
                );
            }
        }
    }
}

#[test]
fn the_lateral_limit_keeps_the_first_rows_of_each_anchor() {
    let store = store();
    check(
        &store,
        &scoped(&ANCHORS[..4], REPLY, ScopeDirection::Out),
        "outward",
    );
    // An anchor given twice is one anchor.
    check(
        &store,
        &scoped(
            &[ANCHORS[0], ANCHORS[0], ANCHORS[1]],
            REPLY,
            ScopeDirection::Out,
        ),
        "repeated anchor",
    );
    check(
        &store,
        &scoped(&ANCHORS, REPLY, ScopeDirection::Out),
        "with an anchor that is no IRI reference",
    );
    check(
        &store,
        &scoped(
            &["ns://person/0", "ns://person/1", "ns://person/2"],
            BY,
            ScopeDirection::In,
        ),
        "inward",
    );
    // One containment step: the scope names no predicate.
    let mut containment = scoped(&ANCHORS[..4], REPLY, ScopeDirection::Out);
    let Some(Scope::Traverse { predicate, .. }) = &mut containment.parent else {
        panic!("a traversal");
    };
    *predicate = None;
    check(&store, &containment, "containment");
    // A transitive read, as a property path and as the pairs a guarded walk reached.
    for anchors in [&ANCHORS[..4], &ANCHORS[..]] {
        let mut transitively = scoped(anchors, REPLY, ScopeDirection::Out);
        let Some(Scope::Traverse { transitive, .. }) = &mut transitively.parent else {
            panic!("a traversal");
        };
        *transitive = true;
        check(&store, &transitively, "property path");
        // A walk reaches some of the pairs of the path: here every second one.
        let path_pairs = rows(
            &store,
            &transitively,
            SortKey::Timestamp,
            OrderDirection::ASC,
            None,
        );
        transitively.walked = Some(
            path_pairs
                .into_iter()
                .step_by(2)
                .map(|(source, anchor)| (anchor, source))
                .collect(),
        );
        check(&store, &transitively, "walked pairs");
    }
}
