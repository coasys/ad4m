//! The id phase from the scope index gives what the SPARQL id phase gives.
//!
//! Each world is one store whose type rules (so its scope index) cover `Message`.
//! Every query runs twice on it, once with the index and once with the index
//! switched off ([`INDEX_OFF`]), and the two results (instances and total) must be
//! equal. A counter of the pages the index gave says which path answered, so each
//! test also checks that the fast path ran exactly when its conditions hold.

use chrono::{TimeZone, Utc};
use rand::rngs::StdRng;
use rand::seq::SliceRandom;
use rand::{Rng, SeedableRng};
use serde_json::{json, Value};
use std::sync::atomic::Ordering;
use std::sync::Arc;

use super::containment::{ContainmentEdge, ContainmentEdges, Holder, HAS_CHILD};
use super::read::read_model;
use super::shape::parse_shape_from_json;
use super::test_helpers::{ensure_type_rules, read_fixture, StaticShapeResolver};
use super::types::{ModelQueryInput, ModelQueryResult, ModelShape};
use crate::agent::signatures::TestSigner;
use crate::perspectives::scope_index::test_support::{
    channel_link, flag_link, forged, message_shape, signed, signed_at, IN_CHANNEL, MESSAGE, T0,
    TYPE,
};
use crate::perspectives::scope_index::Scope;
use crate::perspectives::sparql_store::ordered::{
    Hook, AFTER_READS, ANSWERED, BEFORE_READS, INDEX_OFF,
};
use crate::perspectives::sparql_store::type_index::{ClassRule, TypeRules};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::types::LinkExpression;

/// The flag value of class `Channel`.
const CHANNEL: &str = "si://Channel";
/// The queries the index answered on this thread so far.
pub(super) fn pages_served() -> usize {
    ANSWERED.load(Ordering::SeqCst)
}

fn channel_shape() -> ModelShape {
    parse_shape_from_json(
        &format!(
            r#"{{
    "className": "Channel",
    "properties": {{
        "type": {{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{CHANNEL}"}}
    }},
    "relations": {{}}
}}"#
        ),
        "Channel",
    )
    .unwrap()
}

/// A store whose `Message` class is read from the scope index, or from SPARQL
/// with the index off.
pub(super) struct World {
    pub(super) indexed: SparqlStore,
    pub(super) resolver: StaticShapeResolver,
    pub(super) shape: Arc<ModelShape>,
    pub(super) channel: Arc<ModelShape>,
    pub(super) channels: Vec<String>,
    /// `has_child`, and the channel's messages for an instance of `Channel`.
    pub(super) edges: ContainmentEdges,
}

impl World {
    fn empty() -> Self {
        World::with_store(SparqlStore::new(None).unwrap())
    }

    fn with_store(indexed: SparqlStore) -> Self {
        let resolver = StaticShapeResolver::new();
        let shape = Arc::new(message_shape());
        resolver.register_arc("Message", shape.clone());
        let channel = Arc::new(channel_shape());
        resolver.register_arc("Channel", channel.clone());
        World {
            indexed,
            resolver,
            shape,
            channel: channel.clone(),
            channels: (0..4).map(|i| format!("si://ch/{i}")).collect(),
            edges: Arc::new(vec![
                ContainmentEdge::has_child(),
                ContainmentEdge {
                    predicate: IN_CHANNEL.to_string(),
                    holder: Some(Holder {
                        class: "Channel".to_string(),
                        shape: channel,
                    }),
                },
            ]),
        }
    }

    /// Write `link` as its author does: a `Local` one goes to the author's private store.
    fn add(&self, link: &LinkExpression) {
        self.indexed.view_for(&link.author).add_link(link).unwrap();
    }

    fn remove(&self, link: &LinkExpression) {
        self.indexed
            .view_for(&link.author)
            .remove_link(link)
            .unwrap();
    }

    /// Install the type rules of `Message` and `Channel`: one transaction computes the classes
    /// and the scope index of every link written so far, and later writes keep both.
    fn index(&self) {
        ensure_type_rules(&self.indexed, &[&self.shape, &self.channel], &self.resolver);
        assert!(
            self.indexed
                .type_rules()
                .classes
                .iter()
                .any(|r| r.class == self.shape.target_class),
            "the rules cover Message"
        );
    }

    /// A random world from `seed`: `members` messages, many in the same
    /// millisecond, with IRIs in no relation to their times; flags by two
    /// authors and forged flags; channel links and `has_child` links, some
    /// forged; and removals. Half the links come before the index is built,
    /// half after.
    pub(super) fn random(seed: u64, members: usize, path: Option<&str>) -> Self {
        World::random_of(seed, members, message_shape(), path)
    }

    /// [`World::random`] with `message` as the shape of the class of the members.
    pub(super) fn random_of(
        seed: u64,
        members: usize,
        message: ModelShape,
        path: Option<&str>,
    ) -> Self {
        let mut world = World::with_store(SparqlStore::new(path).unwrap());
        world.shape = Arc::new(message);
        world.resolver.register_arc("Message", world.shape.clone());
        let mut rng = StdRng::seed_from_u64(seed);
        let signers = [TestSigner::generate(), TestSigner::generate()];
        let mut adds: Vec<LinkExpression> = Vec::new();
        let mut removes: Vec<LinkExpression> = Vec::new();
        // Channels 0 and 1 are instances of Channel; channel 2 only by a
        // forged flag; channel 3 not at all.
        for ch in &world.channels[..2] {
            adds.push(signed(&signers[0], ch, TYPE, CHANNEL, T0));
        }
        adds.push(forged(&signers[0], &world.channels[2], TYPE, CHANNEL, T0));
        for i in 0..members {
            let id = format!("si://m/{:08x}-{i}", rng.gen::<u32>());
            let t = T0 + rng.gen_range(0..members as u64 / 3);
            let author = &signers[rng.gen_range(0..2)];
            let flag = if rng.gen_bool(0.08) {
                forged(author, &id, TYPE, MESSAGE, t)
            } else {
                flag_link(author, &id, t)
            };
            adds.push(flag.clone());
            if rng.gen_bool(0.15) {
                // The same triple by the other author, earlier or later.
                let t2 = T0 + rng.gen_range(0..members as u64 / 3);
                adds.push(flag_link(&signers[1], &id, t2));
            }
            if rng.gen_bool(0.05) {
                // A forged flag before the valid one does not move it.
                adds.push(forged(author, &id, TYPE, MESSAGE, T0.saturating_sub(1)));
            }
            if rng.gen_bool(0.05) {
                removes.push(flag);
            }
            adds.push(signed(
                author,
                &id,
                "si://body",
                &format!("literal:string:{i}"),
                t,
            ));
            for _ in 0..rng.gen_range(0..3) {
                let ch = world.channels.choose(&mut rng).unwrap();
                let edge = if rng.gen_bool(0.05) {
                    forged(author, ch, IN_CHANNEL, &id, t)
                } else {
                    channel_link(author, ch, &id, t)
                };
                adds.push(edge.clone());
                if rng.gen_bool(0.08) {
                    removes.push(edge);
                }
            }
            if rng.gen_bool(0.4) {
                let ch = world.channels.choose(&mut rng).unwrap();
                adds.push(signed(author, ch, HAS_CHILD, &id, t));
            }
        }
        adds.shuffle(&mut rng);
        let half = adds.len() / 2;
        for l in &adds[..half] {
            world.add(l);
        }
        world.index();
        for l in &adds[half..] {
            world.add(l);
        }
        for l in &removes {
            world.remove(l);
        }
        world
    }

    async fn run(&self, store: &SparqlStore, query: &ModelQueryInput) -> ModelQueryResult {
        self.run_within(store, query, &[]).await
    }

    /// [`World::run`] with `edges` as the containment of the read (none: `has_child` alone).
    async fn run_within(
        &self,
        store: &SparqlStore,
        query: &ModelQueryInput,
        edges: &[ContainmentEdge],
    ) -> ModelQueryResult {
        ensure_type_rules(store, &[&self.shape], &self.resolver);
        read_model(
            &EvalStop::none(),
            store,
            std::slice::from_ref(&self.shape),
            query,
            &self.resolver,
            None,
            edges,
        )
        .await
        .unwrap_or_else(|e| panic!("{query:?} failed: {e}"))
    }

    /// `query` with the index off: the SPARQL path.
    async fn run_sparql(&self, query: &ModelQueryInput) -> ModelQueryResult {
        INDEX_OFF.store(true, Ordering::SeqCst);
        let result = self.run(&self.indexed, query).await;
        INDEX_OFF.store(false, Ordering::SeqCst);
        result
    }

    /// Run `query` on both stores, check they agree, and return whether the
    /// indexed store gave the page from the index.
    async fn compare(&self, query: &ModelQueryInput, what: &str) -> bool {
        self.compare_within(query, &[], what).await
    }

    async fn compare_within(
        &self,
        query: &ModelQueryInput,
        edges: &[ContainmentEdge],
        what: &str,
    ) -> bool {
        let before = pages_served();
        let fast = self.run_within(&self.indexed, query, edges).await;
        let used_index = pages_served() > before;
        INDEX_OFF.store(true, Ordering::SeqCst);
        let slow = self.run_within(&self.indexed, query, edges).await;
        INDEX_OFF.store(false, Ordering::SeqCst);
        assert_eq!(
            ids(&fast),
            ids(&slow),
            "{what}: the ids differ (index path: {used_index})"
        );
        assert_eq!(
            fast.instances, slow.instances,
            "{what}: the instances differ"
        );
        assert_eq!(
            fast.total_count, slow.total_count,
            "{what}: the totals differ (index path: {used_index})"
        );
        used_index
    }
}

fn ids(result: &ModelQueryResult) -> Vec<String> {
    result
        .instances
        .iter()
        .map(|i| i["id"].as_str().unwrap_or_default().to_string())
        .collect()
}

pub(super) fn query(value: Value) -> ModelQueryInput {
    serde_json::from_value(value).unwrap()
}

/// A random query, whether the index may answer it (it must not when `false`: an order by a
/// property, a page without a limit, unverified links), its JSON, and the containment edges it
/// reads (none: `has_child` alone).
pub(super) fn random_query(
    rng: &mut StdRng,
    world: &World,
) -> (ModelQueryInput, bool, Value, ContainmentEdges) {
    let mut eligible = true;
    let mut q = json!({});
    match rng.gen_range(0..10) {
        0 => eligible = false,
        _ => q["limit"] = json!(rng.gen_range(1..=25)),
    }
    match rng.gen_range(0..20) {
        0..=9 => {}
        10..=16 => q["offset"] = json!(rng.gen_range(0..80)),
        _ => q["offset"] = json!(rng.gen_range(80..2_000)),
    }
    match rng.gen_range(0..20) {
        0..=5 => {}
        6..=10 => q["order"] = json!([["timestamp", "DESC"]]),
        11..=14 => q["order"] = json!([["timestamp", "ASC"]]),
        15 => q["order"] = json!([["createdAt", "DESC"]]),
        16 => q["order"] = json!([["updatedAt", "ASC"]]),
        17..=18 => {
            q["order"] = json!([["body", "ASC"]]);
            eligible = false;
        }
        _ => {
            q["order"] = json!([["timestamp", "DESC"], ["body", "ASC"]]);
            eligible = false;
        }
    }
    let ch = world.channels.choose(rng).unwrap().clone();
    let mut contained = false;
    match rng.gen_range(0..20) {
        0..=4 => {}
        5..=9 => q["parent"] = json!({"id": ch, "predicate": IN_CHANNEL}),
        10..=12 => q["parent"] = json!({"model": "Channel", "id": ch, "field": IN_CHANNEL}),
        13..=17 => {
            q["parent"] = json!({ "id": ch });
            contained = true;
        }
        18 => {
            q["parent"] = json!({"model": "Channel", "id": ch});
        }
        _ => {
            // A parent with no instance under it.
            q["parent"] = json!({"id": "si://ch/none", "predicate": IN_CHANNEL});
        }
    }
    match rng.gen_range(0..25) {
        0 => {
            q["linkStatus"] = json!("shared");
        }
        1..=3 => {
            q["where"] = json!({"body": "literal:string:3"});
        }
        _ => {}
    }
    if rng.gen_bool(0.2) {
        q["count"] = json!(true);
    }
    let input = query(q.clone());
    let mut edges = ContainmentEdges::default();
    if contained && rng.gen_bool(0.5) {
        edges = world.edges.clone();
        q["containment"] = json!("has_child + Channel");
    }
    (input, eligible, q, edges)
}

/// About 1,000 random queries over three random worlds: the index path and
/// the SPARQL path give the same instances and totals, and the index path
/// answers exactly the queries its conditions admit.
#[tokio::test]
async fn the_index_path_equals_the_sparql_path_on_random_queries() {
    let mut fast = 0;
    let mut total = 0;
    for (seed, members) in [(1u64, 240usize), (2, 120), (3, 360)] {
        let dir = tempfile::tempdir().unwrap();
        let db = dir.path().join("store");
        // World 3 is on disk, and queried after the store is closed and opened again: the
        // index it reads is the one the reopened store found, given the same rules.
        let path = if seed == 3 { db.to_str() } else { None };
        let mut world = World::random(seed, members, path);
        if path.is_some() {
            drop(world.indexed);
            world.indexed = SparqlStore::new(path).unwrap();
            world.index();
        }
        let mut rng = StdRng::seed_from_u64(seed * 1000);
        for n in 0..334 {
            let (input, eligible, q, edges) = random_query(&mut rng, &world);
            let what = format!("world {seed}, query {n}: {q}");
            let used_index = world.compare_within(&input, &edges, &what).await;
            // The total of a query is answered from the index whatever its page is.
            assert!(
                eligible || q.get("count").is_some() || !used_index,
                "{what}: the index answered a query it must decline"
            );
            fast += used_index as usize;
            total += 1;
        }
    }
    eprintln!("index path: {fast} of {total} random queries");
    assert!(
        fast * 2 > total,
        "most random queries should take the index path: {fast} of {total}"
    );
}

/// Every window of a world where all members share one millisecond: then the
/// order is by IRI alone, which the index reads past its window to get.
#[tokio::test]
async fn one_millisecond_orders_by_iri() {
    let world = World::empty();
    let s = TestSigner::generate();
    let ch = world.channels[0].clone();
    let mut rng = StdRng::seed_from_u64(9);
    for i in 0..60 {
        let id = format!("si://m/{:08x}-{i}", rng.gen::<u32>());
        world.add(&flag_link(&s, &id, T0));
        world.add(&channel_link(&s, &ch, &id, T0));
    }
    world.index();
    for offset in [0, 1, 7, 30, 59, 60] {
        for limit in [1, 5, 20, 100] {
            for order in ["ASC", "DESC"] {
                for parent in [json!(null), json!({"id": ch, "predicate": IN_CHANNEL})] {
                    let q = json!({
                        "offset": offset, "limit": limit,
                        "order": [["timestamp", order]], "parent": parent
                    });
                    assert!(world.compare(&query(q.clone()), &q.to_string()).await);
                }
            }
        }
    }
}

/// A page at any offset is the page SPARQL gives, and the index serves it: it walks the keys up
/// to the offset, whatever the offset. The members share milliseconds, so ties cross pages.
#[tokio::test]
async fn a_deep_offset_page_equals_the_sparql_page() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..1_300u64 {
        let id = format!("si://m/{i:05}");
        let t = T0 + i / 3;
        world.add(&flag_link(&s, &id, t));
        world.add(&channel_link(&s, &world.channels[(i % 2) as usize], &id, t));
    }
    world.index();
    for parent in [None, Some(&world.channels[1])] {
        let members = if parent.is_some() { 650 } else { 1_300 };
        for order in ["DESC", "ASC"] {
            for offset in [
                0usize,
                7,
                999,
                1_000,
                1_001,
                1_250,
                members - 1,
                members,
                5_000,
            ] {
                let mut q = json!({"limit": 5, "offset": offset, "order": [["timestamp", order]],
                    "count": true});
                if let Some(ch) = parent {
                    q["parent"] = json!({"id": ch, "predicate": IN_CHANNEL});
                }
                let what = format!("{q}");
                assert!(
                    world.compare(&query(q.clone()), &what).await,
                    "the index serves {what}"
                );
                let page = world.run(&world.indexed, &query(q)).await;
                assert_eq!(page.total_count, Some(members), "{what}");
                assert_eq!(
                    page.instances.len(),
                    members.saturating_sub(offset).min(5),
                    "{what}"
                );
            }
        }
    }
}

/// A member whose flag time is no instant the index key holds makes the class go
/// to SPARQL, which orders by the stored value.
#[tokio::test]
async fn a_time_that_is_no_instant_goes_to_sparql() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    let q = query(json!({"limit": 3}));
    assert!(world.compare(&q, "instants").await);
    // A time before 1970 verifies, but it has no nanosecond key.
    let old = signed_at(
        &s,
        "si://m/old",
        TYPE,
        MESSAGE,
        Utc.timestamp_millis_opt(-1000).single().unwrap(),
    );
    assert!(old.compute_proof_valid(), "the timestamp still verifies");
    world.add(&old);
    assert!(!world.compare(&q, "no instant").await);
    world.remove(&old);
    assert!(world.compare(&q, "instants again").await);
}

/// A shape that requires more than the flag of its class is answered from the index as a
/// window the query filters: the window grows until the page is full or the scope is read.
#[tokio::test]
async fn a_shape_that_requires_more_than_its_flag_filters_the_window() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    let q = query(json!({"limit": 3}));
    // The first query installs the type rules, which fills the index in one
    // transaction: there is no state in which the class is not ready.
    assert!(world.compare(&q, "first query").await);

    // A shape with another required property: its conformance is not the
    // flag alone.
    let stricter = Arc::new(
        parse_shape_from_json(
            &format!(
                r#"{{"className":"Message","properties":{{
                    "type":{{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{MESSAGE}"}},
                    "body":{{"predicate":"si://body","required":true}}
                }},"relations":{{}}}}"#
            ),
            "Message",
        )
        .unwrap(),
    );
    let run = |off: bool| {
        let (world, stricter, q) = (&world, &stricter, &q);
        async move {
            INDEX_OFF.store(off, Ordering::SeqCst);
            let result = read_fixture(&world.indexed, stricter, q, &world.resolver)
                .await
                .unwrap();
            INDEX_OFF.store(false, Ordering::SeqCst);
            result
        }
    };
    let strict = run(false).await;
    assert!(strict.instances.is_empty(), "no message has a body");
    // The bodies of the two newest messages: the first window holds none of them.
    for i in [3, 4] {
        world.add(&signed(
            &s,
            &format!("si://m/{i}"),
            "si://body",
            "literal:string:b",
            T0 + i,
        ));
    }
    let before = pages_served();
    let strict = run(false).await;
    assert!(pages_served() > before, "the index answered");
    assert_eq!(ids(&strict), ["si://m/3", "si://m/4"]);
    assert_eq!(strict.instances, run(true).await.instances);
}

/// The scope index of the shared store and the caller's private store merge: a caller whose
/// private store holds a member of the class gets it in the page, as the plain path gives it.
#[tokio::test]
async fn a_local_member_in_the_callers_private_store_is_merged() {
    let world = World::empty();
    let (shared, mine, other) = (
        TestSigner::generate(),
        TestSigner::generate(),
        TestSigner::generate(),
    );
    for i in 0..4 {
        world.add(&flag_link(&shared, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    let mut local = flag_link(&mine, "si://m/local", T0 + 10);
    local.status = Some(crate::types::LinkStatus::Local);
    world.add(&local);
    let q = query(json!({"order": [["timestamp", "DESC"]], "limit": 3}));

    // A caller with no private member of the class is served from the index.
    let before = pages_served();
    let outsider = world.run(&world.indexed.view_for(&other.did), &q).await;
    assert!(
        pages_served() > before,
        "no private member: the index serves"
    );
    assert_eq!(ids(&outsider), ["si://m/3", "si://m/2", "si://m/1"]);

    // The author of the private member sees it first, from the index.
    let before = pages_served();
    let viewer = world.indexed.view_for(&mine.did);
    let page = world.run(&viewer, &q).await;
    assert!(
        pages_served() > before,
        "a private member: the index merges"
    );
    assert_eq!(ids(&page), ["si://m/local", "si://m/3", "si://m/2"]);
    INDEX_OFF.store(true, Ordering::SeqCst);
    let plain = world.run(&viewer, &q).await;
    INDEX_OFF.store(false, Ordering::SeqCst);
    assert_eq!(page.instances, plain.instances);
}

fn median(mut samples: Vec<std::time::Duration>) -> std::time::Duration {
    samples.sort();
    samples[samples.len() / 2]
}

/// Time `query` on `store`: 2 warm-up runs, then the median of 7.
async fn time_query(
    world: &World,
    sparql: bool,
    query: &ModelQueryInput,
) -> (std::time::Duration, ModelQueryResult) {
    let run = || async {
        if sparql {
            world.run_sparql(query).await
        } else {
            world.run(&world.indexed, query).await
        }
    };
    for _ in 0..2 {
        run().await;
    }
    let mut samples = Vec::new();
    let mut last = None;
    for _ in 0..7 {
        let start = std::time::Instant::now();
        let result = run().await;
        samples.push(start.elapsed());
        last = Some(result);
    }
    (median(samples), last.unwrap())
}

/// A RocksDB store of `members` messages spread over `anchors` channels (two to a millisecond,
/// each with a body and a `has_child` link from its channel), beside as many notes of another
/// class. The type rules are not installed.
fn bench_world(dir: &std::path::Path, members: u64, anchors: u64) -> (World, Vec<String>) {
    let store = SparqlStore::new(Some(dir.join("store").to_str().unwrap())).unwrap();
    let world = World::with_store(store);
    let s = TestSigner::generate();
    let channels: Vec<String> = (0..anchors).map(|a| format!("si://ch/{a}")).collect();
    let start = std::time::Instant::now();
    let mut batch = Vec::new();
    for i in 0..members {
        let ch = channels[(i % anchors) as usize].clone();
        let id = format!("si://m/{i:06}");
        let t = T0 + i / 2;
        batch.push(flag_link(&s, &id, t));
        batch.push(channel_link(&s, &ch, &id, t));
        batch.push(signed(&s, &ch, HAS_CHILD, &id, t));
        batch.push(signed(
            &s,
            &id,
            "si://body",
            &format!("literal:string:{i}"),
            t,
        ));
        // The background: a note per message, with a body.
        let note = format!("si://n/{i:06}");
        batch.push(signed(&s, &note, TYPE, "si://Note", t));
        batch.push(signed(
            &s,
            &note,
            "si://body",
            &format!("literal:string:n{i}"),
            t,
        ));
        if batch.len() >= 5_000 {
            world.indexed.apply_diff(&[], &batch, &|_| true).unwrap();
            batch.clear();
        }
    }
    world.indexed.apply_diff(&[], &batch, &|_| true).unwrap();
    eprintln!("wrote {} links in {:?}", members * 6, start.elapsed());
    (world, channels)
}

/// 100,000 messages under one channel, beside 100,000 instances of another
/// class, in a RocksDB store. The type rules are installed after the writes (one
/// rebuild), then the same query runs on the SPARQL path and on the index path:
/// the whole query, and the id phase alone. `BENCH_QUERY` picks the query: `parent` (the
/// newest 20 under the channel, the default), `class` (the newest 20 of the
/// class) or `offset` (20 under the channel at offset 500).
///
/// `BENCH_QUERY=parent cargo test --release --lib ordered_index_tests::bench_newest -- --ignored --nocapture --test-threads=1`
#[tokio::test]
#[ignore]
async fn bench_newest_20_of_100k_under_one_parent() {
    const MEMBERS: u64 = 100_000;
    let dir = tempfile::tempdir().unwrap();
    let (world, channels) = bench_world(dir.path(), MEMBERS, 1);
    let ch = channels[0].clone();

    let (name, q) = match std::env::var("BENCH_QUERY").as_deref() {
        Ok("class") => (
            "newest 20 of the class",
            json!({"limit": 20, "order": [["timestamp", "DESC"]]}),
        ),
        Ok("offset") => (
            "20 under the channel at offset 500",
            json!({"limit": 20, "offset": 500, "order": [["timestamp", "DESC"]], "parent": {"id": ch, "predicate": IN_CHANNEL}}),
        ),
        _ => (
            "newest 20 under the channel",
            json!({"limit": 20, "order": [["timestamp", "DESC"]], "parent": {"id": ch, "predicate": IN_CHANNEL}}),
        ),
    };
    let mut q = query(q);
    // The total is asserted below, and comes only when asked for.
    q.count = Some(true);
    let store = &world.indexed;

    let start = std::time::Instant::now();
    world.index();
    eprintln!(
        "first build of the type and scope index: {:?}",
        start.elapsed()
    );

    let before = store.queries_run().len();
    let (slow, slow_result) = time_query(&world, true, &q).await;
    let id_sparql = store.queries_run()[before..]
        .iter()
        .rev()
        .find(|q| q.contains("MIN(?_first_ts_v)"))
        .expect("the SPARQL path ran its id phase")
        .clone();
    let mut samples = Vec::new();
    for n in 0..9 {
        let start = std::time::Instant::now();
        raw(store, &id_sparql, true);
        if n >= 2 {
            samples.push(start.elapsed());
        }
    }
    let slow_ids = median(samples);

    let before = pages_served();
    let (fast, fast_result) = time_query(&world, false, &q).await;
    // Each run answers its id query and its count query from the index.
    assert_eq!(pages_served() - before, 18, "every run took the index path");
    assert_eq!(fast_result.instances, slow_result.instances);
    assert_eq!(fast_result.total_count, slow_result.total_count);
    assert_eq!(fast_result.total_count, Some(MEMBERS as usize));
    let mut samples = Vec::new();
    for n in 0..9 {
        let start = std::time::Instant::now();
        let (rows, used) = raw(store, &id_sparql, false);
        assert!(used);
        if n >= 2 {
            samples.push(start.elapsed());
        }
        assert_eq!(rows.matches("si://m/").count(), 20);
    }
    let fast_ids = median(samples);
    let ratio = |a: std::time::Duration, b: std::time::Duration| a.as_secs_f64() / b.as_secs_f64();
    eprintln!(
        "{name} (medians of 7 after 2 warm-ups):\n  whole query: SPARQL path {slow:?}, index path {fast:?} ({:.0}x)\n  id phase:    SPARQL {slow_ids:?}, index {fast_ids:?} ({:.0}x)",
        ratio(slow, fast),
        ratio(slow_ids, fast_ids)
    );
}

/// A world of `n` messages, `Message` indexed and ready.
fn small_world(n: u64) -> World {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..n {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    world
}

/// The page SPARQL the model query of `q` ran on the plain path of `world`.
async fn id_sparql(world: &World, q: &ModelQueryInput) -> String {
    let before = world.indexed.queries_run().len();
    world.run_sparql(q).await;
    world.indexed.queries_run()[before..]
        .iter()
        .rev()
        .find(|q| q.contains("(MIN(?t) AS ?c)"))
        .expect("the plain path ran its page query")
        .clone()
}

/// A limit as large as `u64` allows neither overflows the window nor reserves memory for it.
#[tokio::test]
async fn a_huge_limit_reads_what_the_scope_holds() {
    let world = small_world(5);
    for offset in [0, 2] {
        let q = query(json!({"limit": u64::MAX, "offset": offset}));
        world.compare(&q, "a huge limit").await;
    }
}

/// A query whose stop fired (cancelled, or past its deadline) fails on the index path as on the
/// plain path.
#[tokio::test]
async fn a_stopped_query_fails_on_the_index_path() {
    let world = small_world(3);
    let sparql = id_sparql(&world, &query(json!({"limit": 2}))).await;
    let before = pages_served();
    let err = world
        .indexed
        .query(&EvalStop::cancelled(), &sparql)
        .expect_err("a stopped query fails");
    assert!(err.to_string().contains("query cancelled"), "{err}");
    assert_eq!(pages_served(), before);
}

/// A query cancelled while its scan of one list is under way fails, and the index gives no page.
#[tokio::test]
async fn a_query_cancelled_during_a_scan_fails() {
    let world = small_world(512);
    let sparql = id_sparql(&world, &query(json!({"limit": 512}))).await;
    let before = pages_served();
    crate::perspectives::sparql_store::candidates::CANCEL_SCAN.with(|c| c.set(true));
    let result = world.indexed.query(&EvalStop::none(), &sparql);
    crate::perspectives::sparql_store::candidates::CANCEL_SCAN.with(|c| c.set(false));
    let err = result.expect_err("cancelled during the scan");
    assert!(err.to_string().contains("query cancelled"), "{err}");
    assert_eq!(pages_served(), before);
}

/// A leap second is no instant the index key holds: the class goes to SPARQL, which orders it.
#[tokio::test]
async fn a_leap_second_goes_to_sparql() {
    let world = World::empty();
    let s = TestSigner::generate();
    world.add(&flag_link(&s, "si://next", 1483228800100));
    let leap = signed_at(
        &s,
        "si://leap",
        TYPE,
        MESSAGE,
        "2016-12-31T23:59:60.900Z".parse().unwrap(),
    );
    assert!(leap.compute_proof_valid());
    world.add(&leap);
    world.index();
    assert!(
        !world
            .compare(&query(json!({"limit": 2})), "leap second")
            .await
    );
}

/// Type rules that do not hold `Message`.
fn other_rules() -> TypeRules {
    TypeRules {
        classes: vec![ClassRule {
            class: "Other".to_string(),
            flags: vec![(TYPE.to_string(), "si://Other".to_string())],
            required: Vec::new(),
            single: Vec::new(),
        }],
        ..TypeRules::default()
    }
}

/// Run the newest 3 of a world while `hook` fires at `at`; the answer is the plain path's (the
/// guard saw the change), and it holds `expect`.
async fn changed_during_the_reads(world: &World, begin: Option<Hook>, end: Hook, expect: &[&str]) {
    *BEFORE_READS.lock().unwrap() = begin;
    *AFTER_READS.lock().unwrap() = Some(end);
    let before = pages_served();
    let page = world
        .run(
            &world.indexed,
            &query(json!({"limit": 3, "order": [["timestamp", "DESC"]]})),
        )
        .await;
    assert_eq!(pages_served(), before, "the plain path answered");
    assert_eq!(ids(&page), expect);
}

/// A member written while the page's entries were read is caught by the guard after them: the
/// query goes to the plain path, which sees it.
#[tokio::test]
async fn a_write_committed_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    let s = TestSigner::generate();
    let late = flag_link(&s, "si://m/late", T0 + 10);
    changed_during_the_reads(
        &world,
        None,
        Box::new(move |store| {
            store.add_link(&late).unwrap();
        }),
        &["si://m/late", "si://m/4", "si://m/3"],
    )
    .await;
}

/// A member written and removed again during the reads leaves the index as it was, but the
/// reads may hold it: any write during the reads sends the query to the plain path.
#[tokio::test]
async fn a_member_written_and_removed_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    let s = TestSigner::generate();
    let late = flag_link(&s, "si://m/late", T0 + 10);
    changed_during_the_reads(
        &world,
        None,
        Box::new(move |store| {
            store.add_link(&late).unwrap();
            store.remove_link(&late).unwrap();
            assert_eq!(
                store
                    .scope_reader()
                    .count(&Scope::Class {
                        class: "Message".into()
                    })
                    .unwrap(),
                5
            );
        }),
        &["si://m/4", "si://m/3", "si://m/2"],
    )
    .await;
}

/// Other type rules installed during the reads: what was read can hold the other rules' members,
/// so the query goes to the plain path.
#[tokio::test]
async fn a_new_rule_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    let before = pages_served();
    *BEFORE_READS.lock().unwrap() = None;
    *AFTER_READS.lock().unwrap() = Some(Box::new(|store: &SparqlStore| {
        store.set_type_rules(other_rules()).unwrap();
    }));
    // The plain path of the model query reads the store under the new rules.
    let page = world.run(&world.indexed, &query(json!({"limit": 3}))).await;
    assert_eq!(pages_served(), before, "the plain path answered");
    assert!(
        page.instances.is_empty(),
        "Message is no class of the new rules"
    );
}

/// The rules replaced and then installed again during the reads: the rules are the same at the
/// end, but the reads may hold the other rules' entries, so the query goes to the plain path.
#[tokio::test]
async fn a_rule_replaced_and_restored_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    let rules = (*world.indexed.type_rules()).clone();
    changed_during_the_reads(
        &world,
        None,
        Box::new(move |store| {
            store.set_type_rules(other_rules()).unwrap();
            store.set_type_rules(rules).unwrap();
        }),
        &["si://m/4", "si://m/3", "si://m/2"],
    )
    .await;
}

/// A clear that raised the write generation but had not emptied the index when the page read it,
/// and that ended before the last check: the reads hold entries of links the store no longer
/// has, so the query goes to the plain path.
#[tokio::test]
async fn a_clear_that_ends_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    changed_during_the_reads(
        &world,
        Some(Box::new(|store| {
            store.begin_clear_for_test().unwrap();
        })),
        Box::new(|store| {
            store.finish_clear().unwrap();
        }),
        &[],
    )
    .await;
}
/// The field read of a page must not join a `VALUES` block of instance ids with the `VALUES`
/// block of predicates: Oxigraph then scans every triple of the store, so the read of 50
/// instances grew with the perspective (about 0.8 s at 800 000 links, 10 s at 8 million). The
/// compiled query binds each instance from its page sub-select through `LATERAL`, which the
/// planner answers by one lookup per instance.
#[tokio::test]
async fn the_field_read_of_a_page_binds_the_instances_from_the_page() {
    let world = World::random(7, 60, None);
    let before = world.indexed.queries_run().len();
    let q = query(json!({"limit": 10, "order": [["timestamp", "DESC"]]}));
    let used = world.compare(&q, "newest 10").await;
    assert!(used, "the index gave the page");
    let ran = world.indexed.queries_run()[before..].to_vec();
    let reads: Vec<&String> = ran.iter().filter(|s| s.contains("VALUES ?p ")).collect();
    assert!(
        !reads.is_empty(),
        "the fields of the page were read: {ran:?}"
    );
    for sparql in reads {
        assert!(
            !sparql.contains("VALUES ?s "),
            "two VALUES blocks make the planner scan the store:\n{sparql}"
        );
        let lateral = sparql.find("LATERAL {").expect("a LATERAL field read");
        assert!(
            lateral < sparql.find("VALUES ?p ").unwrap(),
            "the predicates are read inside the LATERAL:\n{sparql}"
        );
    }
}

/// The raw SPARQL a caller writes for the shapes the index answers. `Some(true)` in the first
/// field of the result: the index must answer it on a store with the whole index.
fn raw_queries(rng: &mut StdRng, world: &World) -> Vec<(String, bool)> {
    let ch = world.channels.choose(rng).unwrap().clone();
    let other = world.channels.iter().find(|c| **c != ch).unwrap();
    let (dir, limit, offset) = (
        ["ASC", "DESC"][rng.gen_range(0..2)],
        rng.gen_range(1..=30),
        [0, 0, 1, 7, 40, 200][rng.gen_range(0..6)],
    );
    let class = |extra: &str| {
        format!(
            "?m <{TYPE}> <{MESSAGE}> . ?r <{REIFIES}> <<( ?m <{TYPE}> <{MESSAGE}> )>> . \
             ?r <{TS}> ?t . GRAPH <{ALL}> {{ ?m a ?c }} FILTER(STR(?c) = \"Message\") {extra}"
        )
    };
    let page = |body: String| {
        format!(
            "SELECT ?m (MIN(?t) AS ?first) WHERE {{ {body} }} GROUP BY ?m \
             ORDER BY {dir}(?first) ASC(?m) LIMIT {limit} OFFSET {offset}"
        )
    };
    let count = |body: String| format!("SELECT (COUNT(DISTINCT ?m) AS ?n) WHERE {{ {body} }}");
    let counted = |extra: &str| {
        format!(
            "GRAPH <{ALL}> {{ ?m a ?c }} FILTER(STR(?c) = \"Message\") FILTER(isIRI(?m)) {extra}"
        )
    };
    let parent = format!("<{ch}> <{IN_CHANNEL}> ?m .");
    let child = format!("<{ch}> <{HAS_CHILD}> ?o");
    let links = |dir: &str, key: &str| {
        format!(
            "SELECT ?r ?t WHERE {{ ?r <{REIFIES}> <<( {child} )>> . ?r <{TS}> ?t }} \
             ORDER BY {dir}({key}) ASC(?r) LIMIT {limit} OFFSET {offset}"
        )
    };
    vec![
        (page(class("")), true),
        (page(class(&parent)), true),
        (links(dir, "?t"), true),
        (count(counted("")), true),
        (count(counted(&parent)), true),
        (
            format!("SELECT (COUNT(*) AS ?n) WHERE {{ ?r <{REIFIES}> <<( {child} )>> }}"),
            true,
        ),
        (
            format!("SELECT (COUNT(?r) AS ?n) WHERE {{ ?r <{REIFIES}> <<( {child} )>> }}"),
            true,
        ),
        // A source or a parent that a one-row `VALUES` binds is as good as the IRI.
        (
            format!(
                "SELECT ?r ?t WHERE {{ VALUES ?ch {{ <{ch}> }} \
                 ?r <{REIFIES}> <<( ?ch <{HAS_CHILD}> ?o )>> . ?r <{TS}> ?t }} \
                 ORDER BY {dir}(?t) ASC(?r) LIMIT {limit} OFFSET {offset}"
            ),
            true,
        ),
        (
            format!(
                "SELECT (COUNT(*) AS ?n) WHERE {{ VALUES ?ch {{ <{ch}> }} \
                 ?r <{REIFIES}> <<( ?ch <{HAS_CHILD}> ?o )>> }}"
            ),
            true,
        ),
        (
            page(format!(
                "VALUES ?ch {{ <{ch}> }} {}",
                class(&format!("?ch <{IN_CHANNEL}> ?m ."))
            )),
            true,
        ),
        (
            count(format!(
                "VALUES ?ch {{ <{ch}> }} {}",
                counted(&format!("?ch <{IN_CHANNEL}> ?m ."))
            )),
            true,
        ),
        // The rest of the group of a page of links: the link itself, an `OPTIONAL`, a `FILTER`,
        // a blank node.
        (
            format!(
                "SELECT ?r ?o ?body WHERE {{ VALUES ?ch {{ <{ch}> }} ?ch <{HAS_CHILD}> ?o . \
                 ?r <{REIFIES}> <<( ?ch <{HAS_CHILD}> ?o )>> ; <{TS}> ?t . \
                 OPTIONAL {{ ?o <si://body> ?body }} FILTER(isIRI(?o)) }} \
                 ORDER BY {dir}(?t) ASC(?r) ASC(?body) LIMIT {limit} OFFSET {offset}"
            ),
            true,
        ),
        (
            format!(
                "SELECT ?r ?o WHERE {{ ?r <{REIFIES}> <<( {child} )>> ; <{TS}> ?t . \
                 {child} . ?o <si://body> [] }} \
                 ORDER BY {dir}(?t) ASC(?r) LIMIT {limit} OFFSET {offset}"
            ),
            true,
        ),
        // Two rows are two sources, and a `VALUES` of what the list holds is a selection of
        // it: not index shapes.
        (
            format!(
                "SELECT ?r ?t WHERE {{ VALUES ?ch {{ <{ch}> <{other}> }} \
                 ?r <{REIFIES}> <<( ?ch <{HAS_CHILD}> ?o )>> . ?r <{TS}> ?t }} \
                 ORDER BY {dir}(?t) ASC(?r) LIMIT {limit}"
            ),
            false,
        ),
        (
            format!(
                "SELECT (COUNT(*) AS ?n) WHERE {{ VALUES ?o {{ <{other}> }} \
                 ?r <{REIFIES}> <<( {child} )>> }}"
            ),
            false,
        ),
        (
            count(format!("VALUES ?m {{ <{other}> }} {}", counted(""))),
            false,
        ),
        (
            page(format!("VALUES ?m {{ <{other}> }} {}", class(""))),
            false,
        ),
        // The order is not the time of the probe: not an index shape.
        (
            format!(
                "SELECT ?m WHERE {{ {} }} GROUP BY ?m ORDER BY ASC(?m) LIMIT {limit}",
                class("")
            ),
            false,
        ),
    ]
}

const REIFIES: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies";
const TS: &str = "ad4m://ontology/timestamp";
const ALL: &str = "ad4m://derived/all";

/// The result of a raw query on `store`, and whether the index answered it.
fn raw(store: &SparqlStore, sparql: &str, index_off: bool) -> (String, bool) {
    INDEX_OFF.store(index_off, Ordering::SeqCst);
    let before = pages_served();
    let rows = store
        .query(&EvalStop::none(), sparql)
        .unwrap_or_else(|e| panic!("{sparql}: {e}"));
    INDEX_OFF.store(false, Ordering::SeqCst);
    (rows, pages_served() > before)
}

/// About 1,000 random raw queries over three worlds: newest and oldest N of a class, with
/// offsets, under a parent, the links of a source by time, and counts of each. The index and the
/// plain path give the same rows, and the index answers the shapes it is meant to.
#[test]
fn raw_sparql_equals_the_plain_path_on_random_worlds() {
    let mut served = 0;
    let mut total = 0;
    for (seed, members) in [(11u64, 240usize), (12, 120), (13, 360)] {
        let world = World::random(seed, members, None);
        let mut rng = StdRng::seed_from_u64(seed * 77);
        for n in 0..40 {
            for (sparql, must_serve) in raw_queries(&mut rng, &world) {
                let (plain, off_served) = raw(&world.indexed, &sparql, true);
                let (fast, used) = raw(&world.indexed, &sparql, false);
                assert!(!off_served);
                assert_eq!(fast, plain, "world {seed}, round {n}: {sparql}");
                assert!(
                    used || !must_serve,
                    "world {seed}, round {n}: the index must answer {sparql}"
                );
                assert!(must_serve || !used, "must not be answered: {sparql}");
                served += used as usize;
                total += 1;
            }
        }
    }
    eprintln!("raw queries answered by the index: {served} of {total}");
    assert!(served * 2 > total);
}

/// The triples of a `CONSTRUCT` on `store`, and whether the index answered it.
fn graph(
    store: &SparqlStore,
    sparql: &str,
    index_off: bool,
) -> (std::collections::BTreeSet<String>, bool) {
    INDEX_OFF.store(index_off, Ordering::SeqCst);
    let before = pages_served();
    let triples = store
        .query_graph(&EvalStop::none(), sparql)
        .unwrap_or_else(|e| panic!("{sparql}: {e}"));
    INDEX_OFF.store(false, Ordering::SeqCst);
    (triples, pages_served() > before)
}

/// A `CONSTRUCT` with a page sub-select, as a live query of a page of a channel writes it: the
/// channel bound by a `VALUES` in the sub-select and around it, or the page alone as the whole
/// `WHERE`. The index answers it with the triples of the plain path.
#[test]
fn a_construct_with_a_page_sub_select_equals_the_plain_path() {
    for (seed, members) in [(21u64, 240usize), (22, 360)] {
        let world = World::random(seed, members, None);
        let mut found = 0;
        for ch in &world.channels {
            for limit in [1, 7, 20, 500] {
                let channel = format!("VALUES ?ch {{ <{ch}> }}");
                let sub_select = format!(
                    "SELECT ?r ?m ?t WHERE {{ {channel} ?ch <{HAS_CHILD}> ?m . \
                     ?r <{REIFIES}> <<( ?ch <{HAS_CHILD}> ?m )>> ; <{TS}> ?t }} \
                     ORDER BY DESC(?t) ?r LIMIT {limit}"
                );
                let joined = format!(
                    "CONSTRUCT {{ ?r <si://at> ?t ; <si://body> ?body ; <si://in> ?ch }} \
                     WHERE {{ {channel} {{ {sub_select} }} ?m <si://body> ?body }}"
                );
                let alone = format!(
                    "CONSTRUCT {{ ?r <si://at> ?t ; <si://of> ?m }} WHERE {{ {sub_select} }}"
                );
                for sparql in [joined, alone] {
                    let (plain, off_served) = graph(&world.indexed, &sparql, true);
                    let (fast, used) = graph(&world.indexed, &sparql, false);
                    assert!(!off_served);
                    assert!(used, "the index must answer {sparql}");
                    assert_eq!(fast, plain, "world {seed}: {sparql}");
                    found += plain.len();
                }
            }
        }
        assert!(found > 0, "the queries of world {seed} found nothing");
    }
}

/// Shapes the index cannot prove equal to its answer go to SPARQL: a filter on a `BIND` alias of
/// the time, `STR` filters that name two classes or a class with a language tag, and a link
/// target that must be its own reifier.
#[test]
fn raw_queries_the_index_cannot_prove_fall_back_to_sparql() {
    let world = World::empty();
    let (a, b) = (TestSigner::generate(), TestSigner::generate());
    // Member A has the times 1 and 100, member B the time 50.
    world.add(&flag_link(&a, "si://m/a", T0 + 1));
    world.add(&flag_link(&b, "si://m/a", T0 + 100));
    world.add(&flag_link(&a, "si://m/b", T0 + 50));
    world.add(&signed(&a, &world.channels[0], HAS_CHILD, "si://m/a", T0));
    world.index();
    let after = Utc
        .timestamp_millis_opt((T0 + 10) as i64)
        .unwrap()
        .to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
    let class = format!(
        "?m <{TYPE}> <{MESSAGE}> . ?r <{REIFIES}> <<( ?m <{TYPE}> <{MESSAGE}> )>> . \
         ?r <{TS}> ?t . GRAPH <{ALL}> {{ ?m a ?c }}"
    );
    let first_after = format!(
        "SELECT ?m (MIN(?t) AS ?first) WHERE {{ {class} FILTER(STR(?c) = \"Message\") \
         BIND(?t AS ?u) FILTER(?u > \"{after}\"^^<http://www.w3.org/2001/XMLSchema#dateTime>) }} \
         GROUP BY ?m ORDER BY ASC(?first) ASC(?m) LIMIT 1"
    );
    let count = |filter: &str| {
        format!(
            "SELECT (COUNT(DISTINCT ?m) AS ?n) WHERE {{ GRAPH <{ALL}> {{ ?m a ?c }} {filter} \
             FILTER(isIRI(?m)) }}"
        )
    };
    let ch = &world.channels[0];
    let cases = [
        (first_after, "si://m/b"),
        (
            count("FILTER(STR(?c) = \"Message\") FILTER(STR(?c) = \"Other\")"),
            "0",
        ),
        (count("FILTER(STR(?c) = \"Message\"@en)"), "0"),
        (
            format!(
                "SELECT (COUNT(*) AS ?n) WHERE {{ ?r <{REIFIES}> <<( <{ch}> <{HAS_CHILD}> ?r )>> }}"
            ),
            "0",
        ),
    ];
    let mut wrong = Vec::new();
    for (sparql, expected) in cases {
        let (plain, _) = raw(&world.indexed, &sparql, true);
        let (fast, used) = raw(&world.indexed, &sparql, false);
        match expected {
            "0" => assert_eq!(counted_rows(&plain), 0, "{sparql}"),
            id => assert!(
                plain.contains(id) && !plain.contains("si://m/a"),
                "{sparql}: {plain}"
            ),
        }
        if used || fast != plain {
            wrong.push(format!("{sparql}\n  index: {fast}\n  plain: {plain}"));
        }
    }
    assert!(
        wrong.is_empty(),
        "the index answered:\n{}",
        wrong.join("\n")
    );
}

/// The number a one-row `COUNT` answer holds.
fn counted_rows(rows: &str) -> u64 {
    let rows: Vec<Value> = serde_json::from_str(rows).unwrap();
    let n = &rows[0]["n"];
    n.as_u64()
        .or_else(|| n.as_str().and_then(|s| s.parse().ok()))
        .unwrap_or_else(|| panic!("no count in {rows:?}"))
}

/// Counts over random worlds, with removals, forged flags and a caller's private links: the
/// index answers every count from the counters of the scopes (the shared one, and the private
/// store's names the shared lists do not hold), and each equals the SPARQL count. The model
/// path's `limit: 0` count and the total of a page agree too, and the counter of a scope is the
/// number of members the plain path counts.
#[tokio::test]
async fn counts_from_the_counters_equal_sparql_on_random_worlds() {
    let mine = TestSigner::generate();
    let mut served = 0;
    for (seed, members) in [(41u64, 150usize), (42, 300), (43, 90)] {
        let world = World::random(seed, members, None);
        let mut rng = StdRng::seed_from_u64(seed);
        let local = |mut link: LinkExpression| {
            link.status = Some(crate::types::LinkStatus::Local);
            link
        };
        for i in 0..rng.gen_range(3..15u64) {
            let id = format!("si://p/{seed}-{i}");
            let t = T0 + rng.gen_range(0..60);
            world.add(&local(flag_link(&mine, &id, t)));
            let ch = world.channels.choose(&mut rng).unwrap();
            world.add(&local(channel_link(&mine, ch, &id, t)));
            world.add(&local(signed(&mine, ch, HAS_CHILD, &id, t)));
        }
        let viewers = [
            ("shared", world.indexed.shared_only()),
            ("mine", world.indexed.view_for(&mine.did)),
            ("no viewer", world.indexed.clone()),
        ];
        let member = |extra: &str| {
            format!(
                "SELECT (COUNT(DISTINCT ?m) AS ?n) WHERE {{ GRAPH <{ALL}> {{ ?m a ?c }} \
                 FILTER(STR(?c) = \"Message\") FILTER(isIRI(?m)) {extra} }}"
            )
        };
        let mut counts = vec![member("")];
        for ch in &world.channels {
            counts.push(member(&format!("<{ch}> <{IN_CHANNEL}> ?m .")));
            counts.push(format!(
                "SELECT (COUNT(*) AS ?n) WHERE {{ ?r <{REIFIES}> <<( <{ch}> <{HAS_CHILD}> ?o )>> }}"
            ));
        }
        for (who, view) in &viewers {
            for sparql in &counts {
                let (plain, _) = raw(view, sparql, true);
                let (fast, used) = raw(view, sparql, false);
                assert_eq!(fast, plain, "{who}, world {seed}: {sparql}");
                assert!(used, "{who}, world {seed}: the counter answers {sparql}");
                served += 1;
            }
            for q in [
                json!({"limit": 0, "count": true}),
                json!({"limit": 3, "count": true}),
                json!({"limit": 0, "count": true, "parent": {"id": world.channels[0], "predicate": IN_CHANNEL}}),
                json!({"limit": 4, "offset": 2, "count": true, "parent": {"id": world.channels[1], "predicate": IN_CHANNEL}}),
            ] {
                let input = query(q.clone());
                let fast = world.run(view, &input).await;
                INDEX_OFF.store(true, Ordering::SeqCst);
                let plain = world.run(view, &input).await;
                INDEX_OFF.store(false, Ordering::SeqCst);
                assert!(fast.total_count.is_some(), "{who}, world {seed}: {q}");
                assert_eq!(
                    fast.total_count, plain.total_count,
                    "{who}, world {seed}: {q}"
                );
            }
        }
        let shared = world.indexed.shared_only();
        let (plain, _) = raw(&shared, &counts[0], true);
        assert_eq!(
            world
                .indexed
                .scope_reader()
                .count(&Scope::Class {
                    class: "Message".into()
                })
                .unwrap() as u64,
            counted_rows(&plain),
            "world {seed}: the counter of the class"
        );
    }
    assert_eq!(served, 3 * 3 * 9, "every count was answered by the index");
}

/// A world whose shared store holds 40 messages in 4 channels (times collide), and whose caller
/// `mine` has a private store holding: new members, some at a shared member's time; channel links
/// of shared members and of its own; and an earlier flag of a shared member.
fn world_with_private_links() -> (World, TestSigner, TestSigner) {
    let world = World::empty();
    let (shared, mine, other) = (
        TestSigner::generate(),
        TestSigner::generate(),
        TestSigner::generate(),
    );
    for i in 0..40u64 {
        let id = format!("si://m/{i:02}");
        let t = T0 + i / 3;
        world.add(&flag_link(&shared, &id, t));
        world.add(&channel_link(
            &shared,
            &world.channels[(i % 4) as usize],
            &id,
            t,
        ));
    }
    world.index();
    let local = |mut link: LinkExpression| {
        link.status = Some(crate::types::LinkStatus::Local);
        link
    };
    for i in 0..8u64 {
        let id = format!("si://p/{i}");
        world.add(&local(flag_link(&mine, &id, T0 + i)));
        world.add(&local(channel_link(
            &mine,
            &world.channels[(i % 2) as usize],
            &id,
            T0 + i,
        )));
    }
    // A shared member put under another channel privately, and one flagged earlier privately.
    world.add(&local(channel_link(
        &mine,
        &world.channels[3],
        "si://m/00",
        T0 + 50,
    )));
    world.add(&local(flag_link(&mine, "si://m/39", T0)));
    (world, mine, other)
}

/// A caller with a private store gets the page and the count of the merged index of the shared
/// store and its private store, as the plain path gives them; the shared view and a caller with
/// nothing private still get theirs from the shared index alone.
#[tokio::test]
async fn a_private_store_merges_into_the_answer() {
    let (world, mine, other) = world_with_private_links();
    let mut rng = StdRng::seed_from_u64(5);
    let viewers = [
        ("mine", world.indexed.view_for(&mine.did)),
        ("other", world.indexed.view_for(&other.did)),
        ("shared", world.indexed.shared_only()),
        ("no viewer", world.indexed.clone()),
    ];
    let mut private_served = 0;
    for round in 0..60 {
        for (sparql, must_serve) in raw_queries(&mut rng, &world) {
            for (who, view) in &viewers {
                let (plain, _) = raw(view, &sparql, true);
                let (fast, used) = raw(view, &sparql, false);
                assert_eq!(fast, plain, "{who}, round {round}: {sparql}");
                assert!(used || !must_serve, "{who} must be served: {sparql}");
                private_served += (*who == "mine" && used) as usize;
            }
        }
    }
    assert!(
        private_served > 200,
        "served for the private caller: {private_served}"
    );
    // The private store is in the answer: `mine` flagged m/39 earlier than the shared store did
    // (its time is the earlier one), and has new members at T0.
    let q = query(json!({"order": [["timestamp", "ASC"]], "limit": 8}));
    let mine_page = world.run(&world.indexed.view_for(&mine.did), &q).await;
    assert!(
        ids(&mine_page).contains(&"si://m/39".to_string()),
        "{:?}",
        ids(&mine_page)
    );
    assert!(
        ids(&mine_page).contains(&"si://p/0".to_string()),
        "{:?}",
        ids(&mine_page)
    );
    let other_page = world.run(&world.indexed.view_for(&other.did), &q).await;
    assert!(
        !ids(&other_page).contains(&"si://m/39".to_string()),
        "{:?}",
        ids(&other_page)
    );
}

/// A query whose dataset holds the links that are not admitted, or the private store alone,
/// is not answered from the index (it lists admitted links of the shared store), and gives what
/// the plain path gives.
#[test]
fn a_dataset_beyond_the_admitted_links_is_not_answered_from_the_index() {
    let (world, mine, _) = world_with_private_links();
    // A forged flag: a member only the unadmitted graph holds.
    let forger = TestSigner::generate();
    world.add(&forged(&forger, "si://m/forged", TYPE, MESSAGE, T0 + 99));
    let mut rng = StdRng::seed_from_u64(6);
    let views = [
        (
            "unadmitted",
            world.indexed.view_for(&mine.did).with_unadmitted(),
        ),
        (
            "private only",
            world.indexed.view_for(&mine.did).private_only(),
        ),
    ];
    for (sparql, _) in raw_queries(&mut rng, &world) {
        for (what, view) in &views {
            let (plain, _) = raw(view, &sparql, true);
            let (fast, used) = raw(view, &sparql, false);
            assert_eq!(fast, plain, "{what}: {sparql}");
            assert!(!used, "{what} reads beyond the index: {sparql}");
        }
    }
    // The shared view is answered from the index; a view with the unadmitted graph is not.
    let newest = format!(
        "SELECT ?m (MIN(?t) AS ?first) WHERE {{ ?m <{TYPE}> <{MESSAGE}> . \
         ?r <{REIFIES}> <<( ?m <{TYPE}> <{MESSAGE}> )>> . ?r <{TS}> ?t . \
         GRAPH <{ALL}> {{ ?m a ?c }} FILTER(STR(?c) = \"Message\") }} \
         GROUP BY ?m ORDER BY DESC(?first) ASC(?m) LIMIT 1"
    );
    let (_, used) = raw(&views[0].1, &newest, false);
    assert!(!used);
    let (rows, used) = raw(&world.indexed.shared_only(), &newest, false);
    assert!(used, "the shared view is answered from the index");
    assert!(!rows.contains("si://m/forged"), "{rows}");
}

/// The count of an abstract class is the sum of the counts of the concrete classes that conform
/// to it, read from the index; its page is the plain path's.
#[tokio::test]
async fn an_abstract_class_counts_from_the_index() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..30u64 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i / 2));
        if i % 3 == 0 {
            world.add(&signed(
                &s,
                &format!("si://n/{i}"),
                TYPE,
                "si://Note",
                T0 + i,
            ));
            world.add(&channel_link(
                &s,
                &world.channels[0],
                &format!("si://n/{i}"),
                T0 + i,
            ));
        }
        world.add(&channel_link(
            &s,
            &world.channels[0],
            &format!("si://m/{i}"),
            T0 + i,
        ));
    }
    let mut rules = crate::perspectives::scope_index::test_support::message_rules();
    rules.classes.push(ClassRule {
        class: "Note".to_string(),
        flags: vec![(TYPE.to_string(), "si://Note".to_string())],
        required: Vec::new(),
        single: Vec::new(),
    });
    rules.abstracts.push((
        "Item".to_string(),
        vec!["Message".to_string(), "Note".to_string()],
    ));
    world.indexed.set_type_rules(rules).unwrap();
    let count = |extra: &str| {
        format!(
            "SELECT (COUNT(DISTINCT ?m) AS ?n) WHERE {{ GRAPH <{ALL}> {{ ?m a ?c }} \
             FILTER(STR(?c) = \"Item\") FILTER(isIRI(?m)) {extra} }}"
        )
    };
    for sparql in [
        count(""),
        count(&format!("<{}> <{IN_CHANNEL}> ?m .", world.channels[0])),
        count(&format!("<{}> <{IN_CHANNEL}> ?m .", world.channels[1])),
    ] {
        let (plain, _) = raw(&world.indexed, &sparql, true);
        let (fast, used) = raw(&world.indexed, &sparql, false);
        assert_eq!(fast, plain, "{sparql}");
        assert!(
            used,
            "the count of an abstract class is read from the index: {sparql}"
        );
    }
    let (rows, _) = raw(&world.indexed, &count(""), false);
    assert!(rows.contains("40"), "30 messages and 10 notes: {rows}");
    // A page of an abstract class has no index of its own: the plain path answers it, equally.
    let page = format!(
        "SELECT ?m (MIN(?t) AS ?first) WHERE {{ ?m <{TYPE}> <{MESSAGE}> . \
         ?r <{REIFIES}> <<( ?m <{TYPE}> <{MESSAGE}> )>> . ?r <{TS}> ?t . \
         GRAPH <{ALL}> {{ ?m a ?c }} FILTER(STR(?c) = \"Item\") }} \
         GROUP BY ?m ORDER BY DESC(?first) ASC(?m) LIMIT 5"
    );
    let (plain, _) = raw(&world.indexed, &page, true);
    let (fast, used) = raw(&world.indexed, &page, false);
    assert_eq!(fast, plain);
    assert!(!used);
}

/// The raw SPARQL shapes on a RocksDB store of `BENCH_MEMBERS` messages (500,000 by default):
/// newest 20 of a class, newest 20 under a parent, newest 20 links of a source, and the counts of
/// a class and under a parent. Each runs on the plain path and from the index; the rows must
/// be equal.
///
/// `cargo test --release --lib ordered_index_tests::bench_raw -- --ignored --nocapture --test-threads=1`
#[test]
#[ignore]
fn bench_raw_shapes_at_500k() {
    let members: u64 = std::env::var("BENCH_MEMBERS")
        .ok()
        .and_then(|n| n.parse().ok())
        .unwrap_or(500_000);
    let dir = tempfile::tempdir().unwrap();
    let (world, channels) = bench_world(dir.path(), members, 1);
    let ch = channels[0].clone();
    let start = std::time::Instant::now();
    world.index();
    eprintln!("type and scope index built in {:?}", start.elapsed());

    let class = format!(
        "?m <{TYPE}> <{MESSAGE}> . ?r <{REIFIES}> <<( ?m <{TYPE}> <{MESSAGE}> )>> . \
         ?r <{TS}> ?t . GRAPH <{ALL}> {{ ?m a ?c }} FILTER(STR(?c) = \"Message\")"
    );
    let parent = format!("<{ch}> <{IN_CHANNEL}> ?m .");
    let page = |body: &str| {
        format!(
            "SELECT ?m (MIN(?t) AS ?first) WHERE {{ {body} }} GROUP BY ?m \
             ORDER BY DESC(?first) ASC(?m) LIMIT 20"
        )
    };
    let counted = |extra: &str| {
        format!(
            "SELECT (COUNT(DISTINCT ?m) AS ?n) WHERE {{ GRAPH <{ALL}> {{ ?m a ?c }} \
             FILTER(STR(?c) = \"Message\") FILTER(isIRI(?m)) {extra} }}"
        )
    };
    let shapes = [
        ("newest 20 of the class", page(&class)),
        (
            "newest 20 under a parent",
            page(&format!("{class} {parent}")),
        ),
        (
            "newest 20 links of a source",
            format!(
                "SELECT ?r ?t WHERE {{ ?r <{REIFIES}> <<( <{ch}> <{HAS_CHILD}> ?o )>> . \
                 ?r <{TS}> ?t }} ORDER BY DESC(?t) ASC(?r) LIMIT 20"
            ),
        ),
        ("count of the class", counted("")),
        ("count under a parent", counted(&parent)),
        (
            "20 of the class at an offset of four fifths of the members",
            format!(
                "SELECT ?m (MIN(?t) AS ?first) WHERE {{ {class} }} GROUP BY ?m \
                 ORDER BY DESC(?first) ASC(?m) LIMIT 20 OFFSET {}",
                members / 5 * 4
            ),
        ),
    ];
    let time = |sparql: &str, off: bool| {
        let mut samples = Vec::new();
        let mut rows = String::new();
        for n in 0..9 {
            let start = std::time::Instant::now();
            rows = raw(&world.indexed, sparql, off).0;
            if n >= 2 {
                samples.push(start.elapsed());
            }
        }
        (median(samples), rows)
    };
    for (name, sparql) in &shapes {
        let (fast, fast_rows) = time(sparql, false);
        let (slow, slow_rows) = time(sparql, true);
        assert_eq!(fast_rows, slow_rows, "{name}");
        eprintln!(
            "{name}: index {fast:?}, plain SPARQL {slow:?} ({:.0}x)",
            slow.as_secs_f64() / fast.as_secs_f64()
        );
    }
    // A counter is a RocksDB merge operand sum: a read right after the writes resolves the
    // operands, and a compaction folds them into one value.
    world
        .indexed
        .raw_store()
        .compact_aux_range(&[], &[0xFF; 64])
        .unwrap();
    for (name, sparql) in shapes.iter().filter(|(name, _)| name.starts_with("count")) {
        let (fast, fast_rows) = time(sparql, false);
        let (slow, slow_rows) = time(sparql, true);
        assert_eq!(fast_rows, slow_rows, "{name}");
        eprintln!(
            "{name}, counters compacted: index {fast:?}, plain SPARQL {slow:?} ({:.0}x)",
            slow.as_secs_f64() / fast.as_secs_f64()
        );
    }
}

/// The model path on a RocksDB store of `BENCH_MEMBERS` messages (500,000 by default) over 100
/// channels: the count of the class and of a channel from the counters, the newest 3 per
/// channel over all 100 (`LATERAL` per anchor), and the page of 20 at four fifths of the members. Each runs
/// on the index path (median of 7 after 2 warm-ups) and on the SPARQL path (median of 3 after
/// 1 warm-up, which takes minutes at this size); the results must be equal.
///
/// `cargo test --release --lib ordered_index_tests::bench_model -- --ignored --nocapture --test-threads=1`
#[tokio::test]
#[ignore]
async fn bench_model_counts_lateral_and_deep_offset_at_500k() {
    let members: u64 = std::env::var("BENCH_MEMBERS")
        .ok()
        .and_then(|n| n.parse().ok())
        .unwrap_or(500_000);
    let dir = tempfile::tempdir().unwrap();
    let (world, channels) = bench_world(dir.path(), members, 100);
    world.index();
    // The counters are merge operands until a compaction folds them (the raw bench measures
    // both); the numbers here are those of a store that has compacted.
    world
        .indexed
        .raw_store()
        .compact_aux_range(&[], &[0xFF; 64])
        .unwrap();
    let ids_of = |channels: &[String]| json!(channels);
    let cases = [
        (
            "count of the class (limit 0)",
            json!({"limit": 0, "count": true}),
        ),
        (
            "count under a channel (limit 0)",
            json!({"limit": 0, "count": true, "parent": {"id": channels[0], "predicate": IN_CHANNEL}}),
        ),
        (
            "newest 3 per channel over 100 channels (LATERAL)",
            json!({"order": [["timestamp", "DESC"]],
                "parent": {"ids": ids_of(&channels), "predicate": IN_CHANNEL, "limitPerAnchor": 3}}),
        ),
        (
            "20 of the class at an offset of four fifths of the members",
            json!({"limit": 20, "offset": members / 5 * 4, "order": [["timestamp", "DESC"]], "count": true}),
        ),
    ];
    for (name, q) in cases {
        let q = query(q);
        let before = pages_served();
        let (fast, fast_result) = time_query(&world, false, &q).await;
        let served = pages_served() > before;
        // A per-anchor slice is cut by the store's `LATERAL`, not read from a list: it is
        // measured, not required, to take the index path.
        assert!(
            served || name.contains("LATERAL"),
            "{name}: the index answered"
        );
        let run = || async { world.run_sparql(&q).await };
        run().await;
        let mut samples = Vec::new();
        let mut slow_result = None;
        for _ in 0..3 {
            let start = std::time::Instant::now();
            slow_result = Some(run().await);
            samples.push(start.elapsed());
        }
        let (slow, slow_result) = (median(samples), slow_result.unwrap());
        let mut a = ids(&fast_result);
        let mut b = ids(&slow_result);
        if q.limit.is_none() {
            a.sort();
            b.sort();
        }
        assert_eq!(a, b, "{name}");
        assert_eq!(fast_result.total_count, slow_result.total_count, "{name}");
        eprintln!(
            "{name}: index {fast:?}, SPARQL path {slow:?} ({:.0}x), {} rows, total {:?}, served by the index: {served}",
            slow.as_secs_f64() / fast.as_secs_f64(),
            fast_result.instances.len(),
            fast_result.total_count,
        );
    }
}

/// `Message` with getters: an `ASK` on the body, a scalar `SELECT` and a collection `SELECT` over
/// `si://reply` links.
fn getter_message_shape() -> ModelShape {
    parse_shape_from_json(
        &format!(
            r#"{{
    "className": "Message",
    "properties": {{
        "type": {{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{MESSAGE}"}},
        "body": {{"predicate":"si://body","required":false}},
        "hasBody": {{"predicate":"si://body","getter":"ASK WHERE {{ <Base> <si://body> ?b }}"}}
    }},
    "relations": {{
        "replies": {{"predicate":"si://reply","kind":"hasMany",
            "getter":"SELECT ?target WHERE {{ <Base> <si://reply> ?target }}"}},
        "firstReply": {{"predicate":"si://reply","kind":"hasOne",
            "getter":"SELECT ?r WHERE {{ <Base> <si://reply> ?r }} ORDER BY ?r LIMIT 1"}}
    }}
}}"#
        ),
        "Message",
    )
    .expect("the getter shape parses")
}

/// Getters inside a page query: on random worlds and windows, the index path and the SPARQL path
/// return the same instances with the same getter values, and each value is the one the links
/// say.
#[tokio::test]
async fn getter_values_are_exact_on_the_index_path_and_the_sparql_path() {
    for (seed, members) in [(11u64, 150usize), (12, 90)] {
        let mut world = World::random(seed, members, None);
        world.shape = Arc::new(getter_message_shape());
        let signer = TestSigner::generate();
        let all = world.run(&world.indexed, &query(json!({}))).await.instances;
        let mut rng = StdRng::seed_from_u64(seed * 77);
        let mut replies: std::collections::HashMap<String, Vec<String>> = Default::default();
        for (n, inst) in all.iter().enumerate() {
            let id = inst["id"].as_str().unwrap().to_string();
            for k in 0..rng.gen_range(0..4) {
                let reply = format!("si://reply/{seed}-{n}-{k}");
                world.add(&signed(&signer, &id, "si://reply", &reply, T0 + k as u64));
                replies.entry(id.clone()).or_default().push(reply);
            }
        }
        for n in 0..60 {
            let mut q = json!({});
            if rng.gen_bool(0.7) {
                q["limit"] = json!(rng.gen_range(1..30));
            }
            if rng.gen_bool(0.3) {
                q["offset"] = json!(rng.gen_range(0..40));
            }
            if rng.gen_bool(0.5) {
                q["order"] = json!([["timestamp", "DESC"]]);
            }
            let what = format!("world {seed}, query {n}: {q}");
            world.compare(&query(q.clone()), &what).await;
            for inst in world.run(&world.indexed, &query(q)).await.instances {
                let id = inst["id"].as_str().unwrap();
                let mut expected = replies.get(id).cloned().unwrap_or_default();
                expected.sort();
                let mut got: Vec<String> = inst["replies"]
                    .as_array()
                    .unwrap_or_else(|| panic!("{what}: {inst}"))
                    .iter()
                    .map(|v| v.as_str().unwrap().to_string())
                    .collect();
                got.sort();
                assert_eq!(got, expected, "{what}: replies of {id}");
                assert_eq!(
                    inst["firstReply"].as_str().map(str::to_string),
                    expected.first().cloned(),
                    "{what}: firstReply of {id}"
                );
                assert_eq!(
                    inst["hasBody"],
                    json!(inst["body"].is_string()),
                    "{what}: hasBody of {id}"
                );
            }
        }
    }
}
