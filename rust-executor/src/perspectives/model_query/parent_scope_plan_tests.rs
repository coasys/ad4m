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
use crate::perspectives::scope_index::test_support::{
    channel_link, flag_link, message_shape, signed, IN_CHANNEL, T0,
};
use crate::perspectives::scope_index::Readiness;
use crate::perspectives::sparql_store::type_index::TypeRules;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore, EDGE_COUNT_CANCEL_AT};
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
/// class's direct-triple test. It reports no edge count either, so the
/// probe stands.
struct Refused;
impl ShapeResolver for Refused {
    fn has_type_rule(&self, _: &str) -> bool {
        false
    }
    fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
        Err(anyhow::anyhow!("no shape for {class}"))
    }
}

/// A resolver that reports the class indexed (the default `has_type_rule`,
/// so its member side is the `GRAPH` pattern), with the member count and
/// the parent's edge count it holds — the two numbers the cost rule reads:
/// a member count far under the edge count picks the probe, one near it
/// the join.
struct Counted {
    members: usize,
    edges: usize,
}
impl ShapeResolver for Counted {
    fn member_count(&self, _: &ModelShape) -> Option<usize> {
        Some(self.members)
    }
    fn edge_count(&self, _: &str, _: Option<&str>, _: usize) -> Option<usize> {
        Some(self.edges)
    }
    fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
        Err(anyhow::anyhow!("no shape for {class}"))
    }
}

/// A refused class whose resolver also reports the parent's edge count: an
/// edge count within the probe's bound keeps the join over the same
/// direct-triple member side.
struct RefusedEdges(usize);
impl ShapeResolver for RefusedEdges {
    fn has_type_rule(&self, _: &str) -> bool {
        false
    }
    fn edge_count(&self, _: &str, _: Option<&str>, _: usize) -> Option<usize> {
        Some(self.0)
    }
    fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
        Err(anyhow::anyhow!("no shape for {class}"))
    }
}

/// A resolver that reports the class indexed and counted, and records every
/// `edge_count` call — the parent-edge estimate the probe decision reads.
struct EdgeCounted {
    shape: Arc<ModelShape>,
    calls: std::sync::atomic::AtomicUsize,
}
impl ShapeResolver for EdgeCounted {
    fn member_count(&self, _: &ModelShape) -> Option<usize> {
        Some(0)
    }
    fn edge_count(&self, _: &str, _: Option<&str>, _: usize) -> Option<usize> {
        self.calls
            .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        Some(usize::MAX)
    }
    fn get_shape(&self, _: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
        Ok(self.shape.clone())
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

/// The `source` of each row, in the order the query returned them.
fn ordered_sources(store: &SparqlStore, sparql: &str) -> Vec<String> {
    let rows: Vec<Value> =
        serde_json::from_str(&store.query(&EvalStop::none(), sparql).unwrap()).unwrap();
    rows.iter()
        .filter_map(|r| r["source"].as_str().map(str::to_string))
        .collect()
}

/// On a store where `m://parent` holds members 0..4, a non-member child, and
/// `m://parent2` holds member 5 — member 2 is a child of both parents, two
/// reifiers hold member 2's flag link and member 3's scope link — every
/// plan a member side and a count can reach selects the same members (0..4),
/// counts the same, and pages the same.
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
    // Member 5 belongs to the second parent only, member 2 to both.
    links.push(signed(
        &me,
        "m://parent2",
        HOLDS,
        &format!("{ITEM}5"),
        T0 + 212,
    ));
    links.push(signed(
        &me,
        "m://parent2",
        HOLDS,
        &format!("{ITEM}2"),
        T0 + 213,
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
        probe.contains("FILTER EXISTS") && !probe.contains("GRAPH"),
        "the refused class should plan a probe over its direct triples:\n{probe}"
    );

    // The indexed plans read membership from the type index, so give the
    // store the class's rule — on the same links the probe ran over.
    let resolver = StaticShapeResolver::new();
    resolver.register(POST, post_shape());
    store
        .set_type_rules(TypeRules {
            classes: class_rules(&resolver as &dyn ShapeResolver, [POST.to_string()]),
            ..TypeRules::default()
        })
        .unwrap();

    // A class the scope index counts far under the parent's edge count
    // probes with the `GRAPH` member pattern; counted at or over a tenth of
    // it, or not counted at all (`resolver` reports no count), it keeps the
    // join.
    let counted_probe = ids_query(
        &shape,
        &query,
        Some(&Counted {
            members: 0,
            edges: usize::MAX,
        }),
    )
    .unwrap();
    assert!(
        counted_probe.contains("FILTER EXISTS") && counted_probe.contains("GRAPH"),
        "a class counted far under the parent's edges probes its index members:\n{counted_probe}"
    );
    let join = ids_query(&shape, &query, Some(&resolver)).unwrap();
    assert!(
        !join.contains("FILTER EXISTS"),
        "an indexed class of unknown count keeps the join:\n{join}"
    );
    let counted_join = ids_query(
        &shape,
        &query,
        Some(&Counted {
            members: usize::MAX,
            edges: usize::MAX,
        }),
    )
    .unwrap();
    assert!(
        !counted_join.contains("FILTER EXISTS") && counted_join.contains("GRAPH"),
        "a class counted near the parent's edges joins its index members:\n{counted_join}"
    );

    // The refused member side keeps the join too, under a parent counted
    // within the probe's edge bound — a fifth plan, the same answer.
    let refused_join = ids_query(&shape, &query, Some(&RefusedEdges(0))).unwrap();
    assert!(
        !refused_join.contains("FILTER EXISTS") && !refused_join.contains("GRAPH"),
        "a refused class under a bounded parent joins its direct triples:\n{refused_join}"
    );

    let expected: Vec<String> = (0..4)
        .map(|i| format!("{{\"source\":\"{ITEM}{i}\"}}"))
        .collect();
    for (name, sparql) in [
        ("probe", &probe),
        ("counted probe", &counted_probe),
        ("join", &join),
        ("counted join", &counted_join),
        ("refused join", &refused_join),
    ] {
        assert_eq!(rows(&store, sparql), expected, "{name} rows:\n{sparql}");
    }

    // COUNT agrees over each plan's selection.
    for (name, resolver) in [
        ("probe", &Refused as &dyn ShapeResolver),
        (
            "counted probe",
            &Counted {
                members: 0,
                edges: usize::MAX,
            },
        ),
        ("join", &resolver),
        (
            "counted join",
            &Counted {
                members: usize::MAX,
                edges: usize::MAX,
            },
        ),
        ("refused join", &RefusedEdges(0)),
    ] {
        let sparql = build_count_sparql(&shape, &query, Some(resolver)).unwrap();
        let count = rows(&store, &sparql);
        assert_eq!(count.len(), 1, "{name} count rows:\n{sparql}");
        assert!(
            count[0].contains("\"4\""),
            "{name} count should be 4, got {}:\n{sparql}",
            count[0]
        );
    }

    // A page agrees too: the pagination subquery of each plan selects the
    // same two members — and in the order asked: ASC skips member 0 for
    // members 1, 2 (their flag times T0+1, T0+2), DESC skips member 3 for
    // members 2, 1.
    for (direction, expected_page) in [
        (
            OrderDirection::ASC,
            [format!("{ITEM}1"), format!("{ITEM}2")],
        ),
        (
            OrderDirection::DESC,
            [format!("{ITEM}2"), format!("{ITEM}1")],
        ),
    ] {
        let page = SparqlPagination {
            sort_key: SortKey::Timestamp,
            direction,
            offset: Some(1),
            limit: Some(2),
            keyset: None,
        };
        let mut pages = Vec::new();
        for (name, resolver) in [
            ("probe", &Refused as &dyn ShapeResolver),
            (
                "counted probe",
                &Counted {
                    members: 0,
                    edges: usize::MAX,
                },
            ),
            ("join", &resolver),
            (
                "counted join",
                &Counted {
                    members: usize::MAX,
                    edges: usize::MAX,
                },
            ),
            ("refused join", &RefusedEdges(0)),
        ] {
            let super::types::InstanceQueryPlan::TwoPhase {
                pagination_subquery,
                ..
            } = build_instance_sparql(&shape, &query, Some(&page), Some(resolver))
            else {
                panic!("{name}: a paged read plans two phases");
            };
            assert_eq!(
                ordered_sources(&store, &pagination_subquery),
                expected_page,
                "{name} {direction:?} page:\n{pagination_subquery}"
            );
            let page_rows = rows(&store, &pagination_subquery);
            assert_eq!(
                page_rows.len(),
                2,
                "{name} page rows:\n{pagination_subquery}"
            );
            pages.push((name, page_rows));
        }
        for (name, page_rows) in &pages[1..] {
            assert_eq!(
                page_rows, &pages[0].1,
                "{name} {direction:?} pages differently: {pages:?}"
            );
        }
    }

    // A parent that holds no child selects nothing on either plan.
    let empty = ModelQueryInput {
        parent: Some(Scope::Raw {
            id: "m://empty".to_string(),
            predicate: HOLDS.to_string(),
        }),
        ..Default::default()
    };
    for (name, resolver) in [
        ("probe", &Refused as &dyn ShapeResolver),
        (
            "counted probe",
            &Counted {
                members: 0,
                edges: usize::MAX,
            },
        ),
        ("join", &resolver),
        (
            "counted join",
            &Counted {
                members: usize::MAX,
                edges: usize::MAX,
            },
        ),
        ("refused join", &RefusedEdges(0)),
    ] {
        let sparql = ids_query(&shape, &empty, Some(resolver)).unwrap();
        assert!(
            rows(&store, &sparql).is_empty(),
            "{name} under an empty parent:\n{sparql}"
        );
    }
}

/// The edge count the bound reads: a parent's link triples on the scope's
/// predicate — a second reifier is still one edge — exact below the cap and
/// capped at it.
#[test]
fn the_parent_edge_count_is_exact_below_the_cap() {
    let store = SparqlStore::new(None).unwrap();
    let (me, other) = (TestSigner::generate(), TestSigner::generate());
    let mut links: Vec<_> = (0..5u64)
        .map(|i| signed(&me, PARENT, HOLDS, &format!("{ITEM}{i}"), T0 + i))
        .collect();
    links.push(signed(&me, PARENT, "m://knows", "m://item/0", T0 + 9));
    links.push(signed(&other, PARENT, HOLDS, &format!("{ITEM}2"), T0 + 10));
    links.push(signed(
        &me,
        "m://parent2",
        HOLDS,
        &format!("{ITEM}0"),
        T0 + 11,
    ));
    store.apply_diff(&[], &links, false).unwrap();

    let count =
        |p: &str, r: Option<&str>, cap| store.parent_edge_count(&EvalStop::none(), p, r, cap);
    assert_eq!(count(PARENT, Some(HOLDS), 10), Some(5));
    assert_eq!(count(PARENT, Some(HOLDS), 3), Some(3), "capped");
    assert_eq!(count(PARENT, None, 10), Some(6), "no predicate counts all");
    assert_eq!(count(PARENT, Some("m://other"), 10), Some(0));
    assert_eq!(count("m://empty", Some(HOLDS), 10), Some(0));
    assert_eq!(count("m://parent2", Some(HOLDS), 10), Some(1));
}

/// A page the scope index serves is answered before the fallback plan is
/// built, so the plan's probe decision — and the parent-edge count it reads
/// — never runs for it.
#[tokio::test]
async fn a_ready_index_page_never_counts_the_parents_edges() {
    let store = SparqlStore::new(None).unwrap();
    let me = TestSigner::generate();
    let shape = Arc::new(message_shape());
    let mut links = Vec::new();
    for i in 0..6u64 {
        let id = format!("{ITEM}{i}");
        links.push(flag_link(&me, &id, T0 + i));
        links.push(channel_link(&me, PARENT, &id, T0 + 200 + i));
    }
    store.apply_diff(&[], &links, false).unwrap();
    let (rule, _) = store.scope_index_register(&shape).unwrap().unwrap();
    store.scope_index_build_now(&rule).unwrap();
    assert_eq!(store.scope_index_readiness(&rule), Readiness::Ready);

    let resolver = EdgeCounted {
        shape: shape.clone(),
        calls: std::sync::atomic::AtomicUsize::new(0),
    };
    let query = ModelQueryInput {
        parent: Some(Scope::Raw {
            id: PARENT.to_string(),
            predicate: IN_CHANNEL.to_string(),
        }),
        limit: Some(3),
        ..Default::default()
    };
    let result = super::query::execute_model_query(&store, &shape, &query, &resolver)
        .await
        .unwrap();
    assert_eq!(result.instances.len(), 3);
    assert_eq!(
        resolver.calls.load(std::sync::atomic::Ordering::Relaxed),
        0,
        "a page the scope index serves never plans the probe"
    );
}

/// The parent-edge count answers `None` once the eval's stop has fired: the
/// scan checks the stop between chunks instead of running a large parent's
/// edges to their end while the cancelled query still holds its slot. The
/// plan then treats the parent as uncountable, and the eval it builds
/// reports the stop.
#[test]
fn a_stopped_eval_ends_the_parent_edge_count_early() {
    let store = SparqlStore::new(None).unwrap();
    let me = TestSigner::generate();
    let links: Vec<_> = (0..300u64)
        .map(|i| signed(&me, PARENT, HOLDS, &format!("{ITEM}{i}"), T0 + i))
        .collect();
    store.apply_diff(&[], &links, false).unwrap();

    // Unarmed, the same parent counts to its end.
    assert_eq!(
        store.parent_edge_count(&EvalStop::none(), PARENT, Some(HOLDS), 1000),
        Some(300)
    );

    let stop = EvalStop::none();
    EDGE_COUNT_CANCEL_AT.with(|c| c.set(Some(150)));
    assert_eq!(
        store.parent_edge_count(&stop, PARENT, Some(HOLDS), 1000),
        None,
        "a stopped eval's count answers as uncountable"
    );
    assert!(stop.is_stopped(), "the armed stop did not fire mid-scan");
}

/// The count also misses a stop it never meets a chunk check for: an empty
/// scan never enters the loop, and a stop that fires after the last check
/// a short scan reaches leaves the loop answering `Some` under a fired
/// stop. `parent_edge_count` reads the stop once more before it answers.
#[test]
fn a_stopped_eval_ends_a_short_parent_edge_count_too() {
    let store = SparqlStore::new(None).unwrap();
    let me = TestSigner::generate();
    let links: Vec<_> = (0..300u64)
        .map(|i| signed(&me, PARENT, HOLDS, &format!("{ITEM}{i}"), T0 + i))
        .collect();
    store.apply_diff(&[], &links, false).unwrap();

    // Fired before the count: an empty scan never enters the loop.
    assert_eq!(
        store.parent_edge_count(&EvalStop::cancelled(), "m://empty", Some(HOLDS), 10),
        None,
        "a fired stop ends even a count whose scan sees no rows"
    );

    // Fired past the last chunk check the 300-row scan reaches (256).
    let stop = EvalStop::none();
    EDGE_COUNT_CANCEL_AT.with(|c| c.set(Some(280)));
    assert_eq!(
        store.parent_edge_count(&stop, PARENT, Some(HOLDS), 1000),
        None,
        "a stop past the scan's last chunk check still ends the count"
    );
    assert!(stop.is_stopped(), "the armed stop did not fire mid-scan");
}
