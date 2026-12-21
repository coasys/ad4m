//! The parent-scope `FILTER EXISTS` probe is only a plan choice: it and the
//! edge join it replaces answer the same `?source` set on the same store —
//! over a member side of direct triples, a scope triple two reifiers hold,
//! and a second parent that holds members the first does not.

use super::sparql_builder::{build_count_sparql, build_instance_sparql, ids_query};
use super::test_helpers::{flag, prop, shape, StaticShapeResolver};
use super::types::{
    ModelQueryInput, ModelShape, OrderDirection, Scope, ShapeResolver, SortKey, SparqlPagination,
};
use crate::agent::signatures::TestSigner;
use crate::perspectives::scope_index::test_support::{signed, T0};
use crate::perspectives::sparql_store::type_index::TypeRules;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::perspectives::subject_classes_of::class_rules;
use serde_json::Value;
use std::sync::Arc;

const POST: &str = "m://Post";
const KIND: &str = "m://kind";
const TEXT: &str = "m://text";
const HOLDS: &str = "m://holds";
const PARENT: &str = "m://parent";
const ITEM: &str = "m://item/";

/// A resolver that reports no type rule: the member side is the refused
/// class's direct-triple test, which the plan probes.
struct Refused;
impl ShapeResolver for Refused {
    fn has_type_rule(&self, _: &str) -> bool {
        false
    }
    fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
        Err(anyhow::anyhow!("no shape for {class}"))
    }
}

fn post_shape() -> ModelShape {
    let mut text = prop("text", TEXT);
    text.is_required = true;
    shape(POST, vec![flag("kind", KIND, "m://post"), text])
}

fn rows(store: &SparqlStore, sparql: &str) -> Vec<String> {
    let rows: Vec<Value> =
        serde_json::from_str(&store.query(&EvalStop::none(), sparql).unwrap()).unwrap();
    let mut rows: Vec<String> = rows.iter().map(Value::to_string).collect();
    rows.sort();
    rows
}

/// On a store where `m://parent` holds members 0..4, a non-member child, and
/// a second parent holds member 5 — with two reifiers over member 2's flag
/// link and member 3's scope link — the probe plan and the join plan select
/// the same members (0,1,2,3), count the same, and page the same.
#[test]
fn the_probe_and_the_join_select_the_same_members() {
    let store = SparqlStore::new(None).unwrap();
    let (me, other) = (TestSigner::generate(), TestSigner::generate());
    let shape = post_shape();
    let mut links = Vec::new();
    for i in 0..6u64 {
        let id = format!("{ITEM}{i}");
        links.push(signed(&me, &id, KIND, "m://post", T0 + i));
        links.push(signed(&me, &id, TEXT, "literal:string:x", T0 + i));
    }
    // A second author signs member 2's flag: the membership link has two
    // reifiers.
    links.push(signed(
        &other,
        &format!("{ITEM}2"),
        KIND,
        "m://post",
        T0 + 100,
    ));
    for i in 0..4u64 {
        links.push(signed(
            &me,
            PARENT,
            HOLDS,
            &format!("{ITEM}{i}"),
            T0 + 200 + i,
        ));
    }
    // A child that is no member.
    links.push(signed(&me, PARENT, HOLDS, "m://item/9", T0 + 210));
    // Member 3's scope link has a second reifier.
    links.push(signed(&other, PARENT, HOLDS, &format!("{ITEM}3"), T0 + 211));
    // Member 5 belongs to a second parent, not this one.
    links.push(signed(
        &me,
        "m://parent2",
        HOLDS,
        &format!("{ITEM}5"),
        T0 + 212,
    ));
    store.apply_diff(&[], &links, false).unwrap();

    let query = ModelQueryInput {
        parent: Some(Scope::Raw {
            id: PARENT.to_string(),
            predicate: HOLDS.to_string(),
        }),
        ..Default::default()
    };

    let probe = ids_query(&shape, &query, Some(&Refused)).unwrap();
    assert!(
        probe.contains("FILTER EXISTS"),
        "the refused class should plan a probe:\n{probe}"
    );

    // The join plan: an indexed member of an uncounted class. Its `GRAPH`
    // member pattern needs the type index, so give the store the class's
    // rule — on the same links the probe ran over.
    let resolver = StaticShapeResolver::new();
    resolver.register(POST, post_shape());
    store
        .set_type_rules(TypeRules {
            classes: class_rules(&resolver as &dyn ShapeResolver, [POST.to_string()]),
            ..TypeRules::default()
        })
        .unwrap();
    let join = ids_query(&shape, &query, Some(&resolver)).unwrap();
    assert!(
        !join.contains("FILTER EXISTS"),
        "an indexed class of unknown count keeps the join:\n{join}"
    );

    let expected: Vec<String> = (0..4)
        .map(|i| format!("{{\"source\":\"{ITEM}{i}\"}}"))
        .collect();
    assert_eq!(rows(&store, &probe), expected, "probe rows:\n{probe}");
    assert_eq!(rows(&store, &join), expected, "join rows:\n{join}");

    // COUNT agrees over each plan's selection.
    for (name, sparql) in [
        ("probe", build_count_sparql(&shape, &query, Some(&Refused))),
        ("join", build_count_sparql(&shape, &query, Some(&resolver))),
    ] {
        let sparql = sparql.unwrap();
        let rows = rows(&store, &sparql);
        assert_eq!(rows.len(), 1, "{name} count rows:\n{sparql}");
        assert!(
            rows[0].contains("\"4\""),
            "{name} count should be 4, got {}:\n{sparql}",
            rows[0]
        );
    }

    // A page agrees too: the pagination subquery of each plan selects the
    // same two members.
    let page = SparqlPagination {
        sort_key: SortKey::Timestamp,
        direction: OrderDirection::ASC,
        offset: Some(1),
        limit: Some(2),
        keyset: None,
    };
    let mut pages = Vec::new();
    for (name, plan) in [
        (
            "probe",
            build_instance_sparql(&shape, &query, Some(&page), Some(&Refused)),
        ),
        (
            "join",
            build_instance_sparql(&shape, &query, Some(&page), Some(&resolver)),
        ),
    ] {
        let super::types::InstanceQueryPlan::TwoPhase {
            pagination_subquery,
            ..
        } = plan
        else {
            panic!("{name}: a paged read plans two phases");
        };
        let page_rows = rows(&store, &pagination_subquery);
        assert_eq!(
            page_rows.len(),
            2,
            "{name} page rows:\n{pagination_subquery}"
        );
        pages.push((name, page_rows));
    }
    assert_eq!(
        pages[0].1, pages[1].1,
        "the plans page different members: {pages:?}"
    );
}
