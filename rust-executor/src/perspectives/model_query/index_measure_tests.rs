//! Timing of the id query of a class read: membership from the type index, against the join of
//! the shape's links that the index replaced.
//!
//! The "join" form is the id query the builder emits, with its one index pattern replaced by one
//! guarded pattern per flag and required property. Both forms run on the same store and must
//! give the same rows.
//!
//! Ignored: a timing is a measurement. Run with
//! `cargo test --release --lib -- --ignored --nocapture index_read_times`.

use super::sparql_builder::{ids_query, LinkGuard};
use super::test_helpers::{flag, prop, shape, StaticShapeResolver};
use super::types::{ModelQueryInput, ModelShape, ShapeResolver};
use super::{execute_model_query, execute_union_query};
use crate::agent::signatures::TestSigner;
use crate::mcp::tools::subscriptions::MENTION_WINDOW;
use crate::perspectives::sparql_store::type_index::{TypeRules, ALL_GRAPH};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::perspectives::subject_classes_of::class_rules;
use crate::types::{Link, LinkExpression, LinkStatus};
use chrono::{DateTime, Utc};
use serde_json::{json, Value};
use std::sync::Arc;
use std::time::{Duration, Instant};

const POST: &str = "m://Post";
const MESSAGE: &str = "m://Message";
const KIND: &str = "m://kind";
const TEXT: &str = "m://text";
const RANK: &str = "m://rank";
const STATUS: &str = "m://status";

fn shape_of(class: &str, kind: &str) -> ModelShape {
    let mut text = prop("text", TEXT);
    text.is_required = true;
    shape(
        class,
        vec![
            flag("kind", KIND, kind),
            text,
            prop("rank", RANK),
            prop("status", STATUS),
        ],
    )
}

fn link(
    signer: &TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    ms: i64,
) -> LinkExpression {
    let mut le = LinkExpression::from(
        signer.sign_at(
            Link {
                source: source.to_string(),
                predicate: Some(predicate.to_string()),
                target: target.to_string(),
            }
            .normalize(),
            DateTime::<Utc>::from_timestamp_millis(ms).expect("epoch millis"),
        ),
    );
    le.status = Some(LinkStatus::Shared);
    le
}

/// `instances` records, half `Post` and half `Message`, each with a flag, a text, a rank and a
/// status. One text in 100 names "data". Two authors.
fn seeded(instances: usize) -> (SparqlStore, String) {
    let store = SparqlStore::new(None).unwrap();
    let (me, other) = (TestSigner::generate(), TestSigner::generate());
    let mut batch = Vec::new();
    for i in 0..instances {
        let id = format!("m://item/{i:06}");
        let kind = if i % 2 == 0 {
            "m://post"
        } else {
            "m://message"
        };
        let author = if i % 3 == 0 { &me } else { &other };
        let name = if i % 100 == 1 || i % 100 == 2 {
            "data"
        } else {
            "words"
        };
        let ms = 1_700_000_000_000 + i as i64 * 10;
        let status = if i % 4 < 2 { "open" } else { "done" };
        for (predicate, target) in [
            (KIND, kind.to_string()),
            (TEXT, format!("literal:string:{name}%20{i}")),
            (RANK, format!("literal:number:{}", i % 1000)),
            (STATUS, format!("literal:string:{status}")),
        ] {
            batch.push(link(author, &id, predicate, &target, ms));
        }
        if batch.len() >= 4000 || i + 1 == instances {
            store.apply_diff(&[], &batch, false).unwrap();
            batch.clear();
        }
    }
    (store, me.did)
}

/// The patterns that selected a member of `shape` before the type index: its flag, then each other
/// required property, each on a link the default guard admits.
fn join_patterns(shape: &ModelShape) -> String {
    let guard = LinkGuard::default();
    let mut out = String::new();
    for p in shape.properties.iter().filter(|p| p.is_required) {
        let (object, reifier) = match &p.initial_value {
            Some(value) if p.is_flag => (
                format!("<{value}>"),
                format!(
                    "?_rcf{}",
                    format!("{}<{value}>", p.predicate)
                        .replace(|c: char| !c.is_alphanumeric(), "_")
                ),
            ),
            _ => (format!("?_cf_{}", p.name), format!("?_rcf_{}", p.name)),
        };
        out.push_str(&format!(
            "    ?source <{0}> {object} .{1}\n",
            p.predicate,
            guard.join(&reifier, "?source", &format!("<{}>", p.predicate), &object)
        ));
    }
    out
}

fn rows(store: &SparqlStore, sparql: &str) -> Vec<String> {
    let rows: Vec<Value> =
        serde_json::from_str(&store.query(&EvalStop::none(), sparql).unwrap()).unwrap();
    let mut rows: Vec<String> = rows.iter().map(Value::to_string).collect();
    rows.sort();
    rows
}

fn median(mut runs: Vec<Duration>) -> Duration {
    runs.sort();
    runs[runs.len() / 2]
}

/// The median time of each query over `runs` runs. The two queries take turns, so that a change in
/// machine load touches both.
fn time_in_turns(store: &SparqlStore, runs: usize, queries: [&str; 2]) -> [Duration; 2] {
    let mut times = [Vec::new(), Vec::new()];
    for _ in 0..runs {
        for (query, times) in queries.iter().zip(&mut times) {
            let start = Instant::now();
            store.query(&EvalStop::none(), query).unwrap();
            times.push(start.elapsed());
        }
    }
    times.map(median)
}

/// Times each id query that `ran` holds in both forms, and checks that the rows agree.
fn compare(store: &SparqlStore, name: &str, ran: &[String], shapes: &[&ModelShape]) {
    let mut compared = 0;
    for query in ran {
        for shape in shapes {
            let index = format!(
                "GRAPH <{ALL_GRAPH}> {{ ?source a <{}> }}",
                shape.target_class
            );
            if !query.contains(&index) {
                continue;
            }
            let joined = query.replace(&index, &join_patterns(shape));
            let expected = rows(store, query);
            assert_eq!(rows(store, &joined), expected, "{name}: {joined}");
            let [after, before] = time_in_turns(store, 9, [query, &joined]);
            eprintln!(
                "ID QUERY [{name}] {}: join {before:?}, index {after:?}, {} rows",
                shape.target_class,
                expected.len()
            );
            compared += 1;
        }
    }
    assert!(compared > 0, "{name}: no id query used the index: {ran:#?}");
}

#[tokio::test]
#[ignore]
async fn index_read_times() {
    for instances in [10_000usize, 100_000] {
        let start = Instant::now();
        let (store, me) = seeded(instances);
        eprintln!("SEED [{instances}]: {:?}", start.elapsed());

        let post = shape_of(POST, "m://post");
        let message = shape_of(MESSAGE, "m://message");
        let resolver = StaticShapeResolver::new();
        resolver.register(POST, shape_of(POST, "m://post"));
        resolver.register(MESSAGE, shape_of(MESSAGE, "m://message"));
        let classes = vec![POST.to_string(), MESSAGE.to_string()];
        let start = Instant::now();
        store
            .set_type_rules(TypeRules {
                classes: class_rules(&resolver as &dyn ShapeResolver, classes.clone()),
                ..TypeRules::default()
            })
            .unwrap();
        eprintln!("INDEX BUILD [{instances}]: {:?}", start.elapsed());

        for (name, query) in [
            (
                "where + order by property + limit",
                json!({ "where": { "status": "open" }, "order": { "rank": "DESC" }, "limit": 20 }),
            ),
            (
                "where + order by createdAt + limit",
                json!({ "where": { "status": "open" }, "order": { "createdAt": "DESC" }, "limit": 20 }),
            ),
        ] {
            let query: ModelQueryInput = serde_json::from_value(query).unwrap();
            let name = format!("{instances} {name}");
            let logged = store.queries_run().len();
            let result = execute_model_query(&store, &post, &query, &resolver)
                .await
                .unwrap();
            assert_eq!(result.instances.len(), 20, "{name}");
            let ran = store.queries_run()[logged..].to_vec();
            compare(&store, &name, &ran, &[&post]);
            let mut runs = Vec::new();
            for _ in 0..5 {
                let start = Instant::now();
                execute_model_query(&store, &post, &query, &resolver)
                    .await
                    .unwrap();
                runs.push(start.elapsed());
            }
            eprintln!("WHOLE READ [{name}]: {:?}", median(runs));
        }

        // The waker's text query: newest first, text that names the agent, from another author.
        let waker: ModelQueryInput = serde_json::from_value(json!({
            "where": { "OR": [{ "text": { "contains": "data", "author": { "not": me } } }] },
            "order": { "timestamp": "DESC" },
            "limit": MENTION_WINDOW,
            "properties": ["text"],
            "links": ["text"],
        }))
        .unwrap();
        let name = format!("{instances} waker text, newest first");
        let logged = store.queries_run().len();
        let result = execute_union_query(&store, &classes, &waker, &resolver)
            .await
            .unwrap();
        assert!(!result.instances.is_empty(), "{name}");
        let ran = store.queries_run()[logged..].to_vec();
        compare(&store, &name, &ran, &[&post, &message]);
        let mut runs = Vec::new();
        for _ in 0..5 {
            let start = Instant::now();
            execute_union_query(&store, &classes, &waker, &resolver)
                .await
                .unwrap();
            runs.push(start.elapsed());
        }
        eprintln!(
            "WHOLE READ [{name}]: {:?}, {} rows",
            median(runs),
            result.instances.len()
        );
    }
}

/// A class with many members under a parent with few edges: the member side
/// of a parent scope is the expensive half of the read here, so the builder
/// must keep the edge join and not probe once per member. The probe form is
/// forced with a resolver that reports the class small, to time both plans
/// on the same store and confirm they answer the same members.
///
/// Run with `cargo test --release --lib -- --ignored --nocapture
/// parent_scope_plan_times`.
#[tokio::test]
#[ignore]
async fn parent_scope_plan_times() {
    const MEMBERS: usize = 20_000;
    const EDGES: usize = 60;
    let start = Instant::now();
    let (store, _me) = seeded(MEMBERS);
    eprintln!("SEED [{MEMBERS}]: {:?}", start.elapsed());

    // `seeded` made MEMBERS items, half Post; the parent holds EDGES of them,
    // the small side of the read.
    let signer = TestSigner::generate();
    let edges: Vec<LinkExpression> = (0..EDGES)
        .step_by(2)
        .map(|i| {
            link(
                &signer,
                "m://parent",
                "m://holds",
                &format!("m://item/{i:06}"),
                1_800_000_000_000 + i as i64,
            )
        })
        .collect();
    store.apply_diff(&[], &edges, false).unwrap();

    let post = shape_of(POST, "m://post");
    let resolver = StaticShapeResolver::new();
    resolver.register(POST, shape_of(POST, "m://post"));
    let start = Instant::now();
    store
        .set_type_rules(TypeRules {
            classes: class_rules(&resolver as &dyn ShapeResolver, [POST.to_string()]),
            ..TypeRules::default()
        })
        .unwrap();
    eprintln!("INDEX BUILD [{MEMBERS}]: {:?}", start.elapsed());

    /// Reports the member count and the parent's edge count it holds — the
    /// two numbers the cost rule reads, so the plan choice the builder makes
    /// is read off it.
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
        fn get_shape(&self, _: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
            unreachable!()
        }
    }

    let query: ModelQueryInput = serde_json::from_value(json!({
        "parent": { "id": "m://parent", "predicate": "m://holds" }
    }))
    .unwrap();
    let joined = ids_query(
        &post,
        &query,
        Some(&Counted {
            members: usize::MAX,
            edges: usize::MAX,
        }),
    )
    .unwrap();
    let probed = ids_query(
        &post,
        &query,
        Some(&Counted {
            members: 0,
            edges: usize::MAX,
        }),
    )
    .unwrap();
    assert!(
        !joined.contains("FILTER EXISTS"),
        "a large class must join:\n{joined}"
    );
    assert!(
        probed.contains("FILTER EXISTS"),
        "a small class must probe:\n{probed}"
    );

    let expected = rows(&store, &joined);
    assert_eq!(
        rows(&store, &probed),
        expected,
        "probe and join disagree:\n{probed}"
    );
    let [join_t, probe_t] = time_in_turns(&store, 9, [&joined, &probed]);
    eprintln!(
        "PARENT SCOPE [{} Post members, {} edges, {} rows]: join {join_t:?}, probe {probe_t:?}",
        MEMBERS / 2,
        EDGES / 2,
        expected.len()
    );
}

/// The case the member count cannot cover: a class the type index refuses,
/// so its member side is the direct-triple test and `member_count` is
/// `None`. The plan bounds it by the parent's edge count — and a parent it
/// cannot count (`Refused` reports none) keeps the probe it had. Here that
/// class has many members under a small parent, so the probe runs once per
/// member where the join enumerates the parent's few edges: the regression
/// the edge bound is for. The join form is forced with a count over the
/// limit on the same refused member test.
///
/// Run with `cargo test --release --lib -- --ignored --nocapture
/// refused_parent_scope_plan_times`.
#[tokio::test]
#[ignore]
async fn refused_parent_scope_plan_times() {
    const MEMBERS: usize = 20_000;
    const EDGES: usize = 60;
    let start = Instant::now();
    let (store, _me) = seeded(MEMBERS);
    eprintln!("SEED [{MEMBERS}]: {:?}", start.elapsed());

    let signer = TestSigner::generate();
    let edges: Vec<LinkExpression> = (0..EDGES)
        .step_by(2)
        .map(|i| {
            link(
                &signer,
                "m://parent",
                "m://holds",
                &format!("m://item/{i:06}"),
                1_800_000_000_000 + i as i64,
            )
        })
        .collect();
    store.apply_diff(&[], &edges, false).unwrap();

    /// No type rule and no member count: the probe plan a refused and
    /// uncounted class takes with no size check.
    struct Refused;
    impl ShapeResolver for Refused {
        fn has_type_rule(&self, _: &str) -> bool {
            false
        }
        fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
            Err(anyhow::anyhow!("no shape for {class}"))
        }
    }

    /// No type rule, but a member count far over the parent's edge count:
    /// the join over the same direct-triple member test the probe form
    /// runs.
    struct RefusedCounted(usize);
    impl ShapeResolver for RefusedCounted {
        fn has_type_rule(&self, _: &str) -> bool {
            false
        }
        fn member_count(&self, _: &ModelShape) -> Option<usize> {
            Some(self.0)
        }
        fn edge_count(&self, _: &str, _: Option<&str>, _: usize) -> Option<usize> {
            Some(0)
        }
        fn get_shape(&self, class: &str) -> Result<Arc<ModelShape>, anyhow::Error> {
            Err(anyhow::anyhow!("no shape for {class}"))
        }
    }

    let post = shape_of(POST, "m://post");
    let query: ModelQueryInput = serde_json::from_value(json!({
        "parent": { "id": "m://parent", "predicate": "m://holds" }
    }))
    .unwrap();
    let probed = ids_query(&post, &query, Some(&Refused)).unwrap();
    let joined = ids_query(&post, &query, Some(&RefusedCounted(usize::MAX))).unwrap();
    assert!(
        probed.contains("FILTER EXISTS"),
        "a refused and uncounted class probes:\n{probed}"
    );
    assert!(
        !joined.contains("FILTER EXISTS"),
        "the same member test counted far over the parent's edges joins:\n{joined}"
    );

    let expected = rows(&store, &joined);
    assert_eq!(
        rows(&store, &probed),
        expected,
        "probe and join disagree:\n{probed}"
    );
    let [probe_t, join_t] = time_in_turns(&store, 9, [&probed, &joined]);
    eprintln!(
        "PARENT SCOPE refused [{} Post members, {} edges, {} rows]: probe {probe_t:?}, join {join_t:?}",
        MEMBERS / 2,
        EDGES / 2,
        expected.len()
    );
}
