//! The current-value graphs hold what hydration reads.
//!
//! A random store (valid and forged links, `Shared` and `Local`, equal timestamps, removals)
//! is read two ways for each guard: the single-valued properties of every instance the model
//! query hydrates, and the triples of the current-value graph of the same evidence. The two
//! sets must be equal.

use super::index_membership_tests::Rng;
use super::test_helpers::{flag, prop, shape, signed_link, StaticShapeResolver};
use super::types::{ModelQueryInput, ModelShape, ShapeProperty};
use crate::perspectives::sparql_store::current;
use crate::perspectives::sparql_store::type_index::{self, TypeRules};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::perspectives::subject_classes_of::{class_rules, single_valued};
use crate::types::{LinkExpression, LinkStatus};
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

const KIND: &str = "ns://kind";
const TITLE: &str = "ns://title";
const DONE: &str = "ns://done";
const DRAFT: &str = "ns://draft";
const OWNER: &str = "ns://owner";
const TAG: &str = "ns://tag";
const TASK: &str = "ns://models/Task";
const NOTE: &str = "ns://models/Note";

/// `(subject, predicate, value)`.
type Values = BTreeSet<(String, String, String)>;

fn shapes() -> Vec<ModelShape> {
    let mut title = prop("title", TITLE);
    title.is_required = true;
    let draft = ShapeProperty {
        local: true,
        ..prop("draft", DRAFT)
    };
    // A to-one relation, as a shape read from a store gives it.
    let owner = ShapeProperty {
        is_collection: true,
        is_scalar_relation: true,
        ..prop("owner", OWNER)
    };
    let tags = ShapeProperty {
        is_collection: true,
        ..prop("tags", TAG)
    };
    vec![
        shape(
            TASK,
            vec![
                flag("kind", KIND, "ns://task"),
                title.clone(),
                prop("done", DONE),
                draft,
                owner,
                tags,
            ],
        ),
        shape(
            NOTE,
            vec![flag("kind", KIND, "ns://note"), title, prop("done", DONE)],
        ),
    ]
}

/// A store with the rules of [`shapes`] and a resolver for them.
fn registered() -> (SparqlStore, StaticShapeResolver) {
    let resolver = StaticShapeResolver::new();
    for s in shapes() {
        resolver.register(&s.target_class.clone(), s);
    }
    let store = SparqlStore::new(None).unwrap();
    store
        .set_type_rules(TypeRules {
            classes: class_rules(&resolver, [TASK.to_string(), NOTE.to_string()]),
            ..TypeRules::default()
        })
        .unwrap();
    (store, resolver)
}

fn link(subject: &str, predicate: &str, target: &str, tick: u64, local: bool) -> LinkExpression {
    let mut link = signed_link(subject, predicate, target, &tick.to_string());
    link.status = Some(if local {
        LinkStatus::Local
    } else {
        LinkStatus::Shared
    });
    link
}

/// Add `count` random links, and remove one of the links written so far now and then.
fn write(
    store: &SparqlStore,
    live: &mut Vec<LinkExpression>,
    rng: &mut Rng,
    tick: &mut u64,
    count: usize,
) {
    for _ in 0..count {
        *tick += 1;
        if !live.is_empty() && rng.below(8) == 0 {
            let gone = live.swap_remove(rng.below(live.len() as u64) as usize);
            store.remove_link(&gone).unwrap();
            continue;
        }
        let subject = format!("ns://s/{}", rng.below(20));
        let (predicate, target) = match rng.below(7) {
            0 => (KIND, "ns://task".to_string()),
            1 => (KIND, "ns://note".to_string()),
            2 => (TITLE, format!("literal:string:t{}", rng.below(9))),
            3 => (DONE, format!("literal:string:d{}", rng.below(9))),
            4 => (DRAFT, format!("literal:string:w{}", rng.below(9))),
            5 => (OWNER, format!("ns://person/{}", rng.below(5))),
            _ => (TAG, format!("ns://tags/{}", rng.below(5))),
        };
        // Four writes share one timestamp, so equal timestamps are common.
        let mut link = link(&subject, predicate, &target, *tick / 4, rng.below(3) == 0);
        if rng.below(6) == 0 {
            // A forged link: the signature covers another target.
            link.data.target = format!("{}-forged", link.data.target);
        }
        store.add_link(&link).unwrap();
        live.push(link);
    }
}

/// The single-valued properties of every instance the model query hydrates.
async fn hydrated(
    store: &SparqlStore,
    resolver: &StaticShapeResolver,
    status: Option<LinkStatus>,
) -> Values {
    let mut out = Values::new();
    for shape in shapes() {
        let names: BTreeMap<String, String> = single_valued(&shape)
            .into_iter()
            .map(|single| {
                let p = shape
                    .properties
                    .iter()
                    .find(|p| p.predicate == single.predicate)
                    .unwrap();
                (p.name.clone(), single.predicate)
            })
            .collect();
        let query = ModelQueryInput {
            link_status: status.clone(),
            ..Default::default()
        };
        let result = super::query::execute_model_query(store, &shape, &query, resolver)
            .await
            .unwrap();
        for instance in result.instances {
            for (name, predicate) in &names {
                if let Some(value) = instance[name].as_str() {
                    out.insert((
                        instance["id"].as_str().unwrap().to_string(),
                        predicate.clone(),
                        value.to_string(),
                    ));
                }
            }
        }
    }
    out
}

/// The rows of a `SELECT` as the text of the variables `vars`.
fn select(store: &SparqlStore, query: &str, vars: &[&str]) -> Vec<Vec<String>> {
    let json = store.query_arbitrary(&EvalStop::none(), query).unwrap();
    let rows: Vec<Value> = serde_json::from_str(&json).unwrap();
    rows.iter()
        .map(|row| {
            vars.iter()
                .map(|var| row[var].as_str().unwrap().to_string())
                .collect()
        })
        .collect()
}

/// The triples of the current-value graph `graph`. A subject has one value per predicate.
fn derived(store: &SparqlStore, graph: &str) -> Values {
    let query = format!("SELECT ?s ?p (STR(?o) AS ?v) WHERE {{ GRAPH <{graph}> {{ ?s ?p ?o }} }}");
    let rows = select(store, &query, &["s", "p", "v"]);
    let count = rows.len();
    let out: Values = rows
        .into_iter()
        .map(|row| (row[0].clone(), row[1].clone(), row[2].clone()))
        .collect();
    let keys: BTreeSet<(&String, &String)> = out.iter().map(|(s, p, _)| (s, p)).collect();
    assert_eq!(keys.len(), count, "one value per property in <{graph}>");
    out
}

#[tokio::test]
async fn the_current_value_graphs_hold_what_hydration_reads() {
    let (store, resolver) = registered();
    let mut rng = Rng(0x2545_F491_4F6C_DD1D);
    let mut live = Vec::new();
    let mut tick = 0u64;
    for round in 0..6 {
        write(&store, &mut live, &mut rng, &mut tick, 120);
        for (status, graph) in [
            (None, current::ALL_GRAPH),
            (Some(LinkStatus::Shared), current::SHARED_GRAPH),
        ] {
            let want = hydrated(&store, &resolver, status).await;
            assert!(want.len() > 5, "round {round}: {} values", want.len());
            assert_eq!(derived(&store, graph), want, "round {round}: <{graph}>");
        }
    }
    let drafts = |graph| derived(&store, graph).iter().any(|(_, p, _)| p == DRAFT);
    assert!(drafts(current::ALL_GRAPH));
    assert!(!drafts(current::SHARED_GRAPH), "a local property");
}

/// Times compare as instants: `.123Z` is before `.123001Z`, though it sorts after it as text,
/// and two spellings of one instant are equal, so the greater target is current. The graph and
/// hydration agree.
#[tokio::test]
async fn the_current_value_is_the_latest_instant() {
    let (store, resolver) = registered();
    let at = |subject: &str, predicate: &str, target: &str, time: &str| {
        let mut link = signed_link(subject, predicate, target, time);
        link.status = Some(LinkStatus::Shared);
        link
    };
    for link in [
        at("ns://s/1", KIND, "ns://task", "2026-01-01T00:00:00.000Z"),
        at(
            "ns://s/1",
            TITLE,
            "literal:string:later",
            "2026-01-01T00:00:00.123001Z",
        ),
        at(
            "ns://s/1",
            TITLE,
            "literal:string:earlier",
            "2026-01-01T00:00:00.123Z",
        ),
        at("ns://s/2", KIND, "ns://task", "2026-01-01T00:00:00.000Z"),
        at(
            "ns://s/2",
            TITLE,
            "literal:string:b",
            "2026-01-01T10:00:00.000+10:00",
        ),
        at(
            "ns://s/2",
            TITLE,
            "literal:string:a",
            "2026-01-01T00:00:00Z",
        ),
    ] {
        store.add_link(&link).unwrap();
    }
    let titles = |values: Values| -> Vec<(String, String)> {
        values
            .into_iter()
            .filter(|(_, p, _)| p == TITLE)
            .map(|(s, _, v)| (s, v))
            .collect()
    };
    let want = [
        ("ns://s/1".to_string(), "later".to_string()),
        ("ns://s/2".to_string(), "b".to_string()),
    ];
    assert_eq!(
        titles(derived(&store, current::ALL_GRAPH)),
        want,
        "the graph"
    );
    let hydrated = titles(hydrated(&store, &resolver, None).await);
    assert_eq!(hydrated, want, "hydration");
}

/// The values are derived from the links: a wipe takes them with the links.
#[test]
fn clear_removes_the_current_values() {
    let (store, _) = registered();
    for link in [
        link("ns://s/1", KIND, "ns://task", 1, false),
        link("ns://s/1", TITLE, "literal:string:t", 2, false),
    ] {
        store.add_link(&link).unwrap();
    }
    for graph in [current::ALL_GRAPH, current::SHARED_GRAPH] {
        assert!(!derived(&store, graph).is_empty(), "before the wipe");
    }
    store.clear().unwrap();
    for graph in [current::ALL_GRAPH, current::SHARED_GRAPH] {
        assert!(
            derived(&store, graph).is_empty(),
            "<{graph}> after the wipe"
        );
    }
}

/// The default graph holds links only: a query names a derived graph to read it.
#[test]
fn a_query_names_a_derived_graph_to_read_it() {
    let (store, _) = registered();
    for link in [
        link("ns://s/1", KIND, "ns://task", 1, false),
        link("ns://s/1", TITLE, "literal:string:old", 2, false),
        link("ns://s/1", TITLE, "literal:string:new", 3, false),
        link("ns://s/1", TITLE, "literal:string:mine", 4, true),
    ] {
        store.add_link(&link).unwrap();
    }
    let titles = |graph: Option<&str>| -> Vec<String> {
        let pattern = format!("<ns://s/1> <{TITLE}> ?o");
        let pattern = match graph {
            Some(graph) => format!("GRAPH <{graph}> {{ {pattern} }}"),
            None => pattern,
        };
        let query = format!("SELECT (STR(?o) AS ?v) WHERE {{ {pattern} }} ORDER BY ?v");
        select(&store, &query, &["v"]).concat()
    };
    // `STR` of a typed literal is its value.
    assert_eq!(titles(None), ["mine", "new", "old"], "every link");
    assert_eq!(titles(Some(current::ALL_GRAPH)), ["mine"]);
    assert_eq!(titles(Some(current::SHARED_GRAPH)), ["new"]);

    let ask = |pattern: &str| {
        store
            .query_arbitrary(&EvalStop::none(), &format!("ASK {{ {pattern} }}"))
            .unwrap()
    };
    let typed = format!("<ns://s/1> a <{TASK}>");
    assert_eq!(ask(&typed), "false");
    let shared = format!("GRAPH <{}> {{ {typed} }}", type_index::SHARED_GRAPH);
    assert_eq!(ask(&shared), "true");
}
