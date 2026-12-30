//! The compiled model queries (`compile.rs`) put the page in a sub-select, joined to the rows of
//! the fields, and the total in a second one. The ordered index answers both: a read with the
//! index and a read with it off (`INDEX_OFF`) give the same instances and totals, on the random
//! worlds of `ordered_index_tests`.

use super::ordered_index_tests::{pages_served, query, random_query, World};
use super::read::read_model;
use super::rows::Instances;
use super::shape::parse_shape_from_json;
use super::types::ModelQueryInput;
use crate::perspectives::scope_index::test_support::{IN_CHANNEL, MESSAGE, TYPE};
use crate::perspectives::sparql_store::ordered::INDEX_OFF;
use crate::perspectives::sparql_store::EvalStop;
use rand::rngs::StdRng;
use rand::SeedableRng;
use serde_json::json;
use std::sync::atomic::Ordering;

/// The class of the members: the compiler writes a class as an IRI.
const CLASS: &str = "si://class/Message";

/// A world whose members are of the class [`CLASS`].
fn world(seed: u64, members: usize) -> World {
    let shape = parse_shape_from_json(
        &format!(
            r#"{{
    "className": "{CLASS}",
    "properties": {{
        "type": {{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{MESSAGE}"}},
        "body": {{"predicate":"si://body","required":false}}
    }},
    "relations": {{}}
}}"#
        ),
        CLASS,
    )
    .expect("the shape parses");
    World::random_of(seed, members, shape, None)
}

/// The read of `input` through the compiler, as a model query runs it.
async fn read(world: &World, input: &ModelQueryInput) -> Result<Instances, String> {
    read_model(
        &EvalStop::none(),
        &world.indexed,
        std::slice::from_ref(&world.shape),
        input,
        &world.resolver,
        None,
        &[],
    )
    .await
    .map(|r| Instances {
        instances: r.instances,
        total: r.total_count,
    })
    .map_err(|e| e.to_string())
}

/// The read with the index, then with it off. Both agree; returns whether the index answered.
async fn compare(world: &World, input: &ModelQueryInput, what: &str) -> bool {
    let before = pages_served();
    let fast = read(world, input).await;
    let used_index = pages_served() > before;
    INDEX_OFF.store(true, Ordering::SeqCst);
    let slow = read(world, input).await;
    INDEX_OFF.store(false, Ordering::SeqCst);
    match (fast, slow) {
        (Ok(fast), Ok(slow)) => {
            let ids = |r: &Instances| -> Vec<String> {
                r.instances
                    .iter()
                    .map(|i| i["id"].as_str().unwrap_or_default().to_string())
                    .collect()
            };
            assert_eq!(
                ids(&fast),
                ids(&slow),
                "{what}: the ids differ (index path: {used_index})"
            );
            assert_eq!(
                fast.instances, slow.instances,
                "{what}: the instances differ (index path: {used_index})"
            );
            assert_eq!(
                fast.total, slow.total,
                "{what}: the totals differ (index path: {used_index})"
            );
        }
        (fast, slow) => panic!(
            "{what}: one path failed: index {:?}, plain {:?}",
            fast.map(|f| f.instances.len()),
            slow.map(|s| s.instances.len())
        ),
    }
    used_index
}

/// The newest page of a class, under a parent or not, at any offset, with the total: the index
/// serves the page and the total sub-selects, and the answer is the plain one.
#[tokio::test]
async fn a_compiled_page_and_total_come_from_the_index() {
    let world = world(5, 300);
    let parent = json!({"id": world.channels[0], "predicate": IN_CHANNEL});
    for (n, q) in [
        json!({"limit": 20, "order": [["timestamp", "DESC"]]}),
        json!({"limit": 20, "offset": 7, "order": [["timestamp", "DESC"]], "count": true}),
        json!({"limit": 5, "order": [["timestamp", "ASC"]], "parent": parent}),
        json!({"limit": 5, "offset": 3, "order": [["timestamp", "DESC"]], "parent": parent,
               "count": true}),
        json!({"count": true, "limit": 1}),
    ]
    .into_iter()
    .enumerate()
    {
        assert!(
            compare(&world, &query(q.clone()), &format!("{n}: {q}")).await,
            "{n}: the index must answer {q}"
        );
    }
}

/// About a thousand random model queries over three random worlds: the compiled read gives the
/// same instances and totals with and without the index, and the index answers most of them.
#[tokio::test]
async fn random_compiled_queries_equal_the_plain_answer() {
    let (mut fast, mut total) = (0, 0);
    for (seed, members) in [(11u64, 240usize), (12, 120), (13, 360)] {
        let world = world(seed, members);
        let mut rng = StdRng::seed_from_u64(seed * 1000);
        for n in 0..334 {
            let (input, _, q, _) = random_query(&mut rng, &world);
            // A parent of another class, and containment, name `Channel`, which has no IRI here.
            if q["parent"].get("model").is_some() || q.get("containment").is_some() {
                continue;
            }
            let what = format!("world {seed}, query {n}: {q}");
            fast += compare(&world, &input, &what).await as usize;
            total += 1;
        }
    }
    eprintln!("index path: {fast} of {total} random compiled queries");
    assert!(
        fast * 2 > total,
        "most random compiled queries should take the index path: {fast} of {total}"
    );
}
