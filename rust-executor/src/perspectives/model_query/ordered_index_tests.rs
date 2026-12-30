//! The store answers the page sub-select of a model query from the scope index, and gives what
//! plain SPARQL gives.
//!
//! Each world is written twice: into a store whose `Message` class is indexed and ready, and into
//! a store that has no index for it. Every query runs on both, and the two results (instances and
//! total) must be equal. The counter of the pages the index gave (`ordered::PAGES`) says which
//! path answered, so each test also checks that the index answered exactly when its conditions
//! hold. The counters and hooks are process-wide: the crate's tests run one at a time.

use rand::rngs::StdRng;
use rand::seq::SliceRandom;
use rand::{Rng, SeedableRng};
use serde_json::{json, Value};
use std::sync::atomic::Ordering;
use std::sync::Arc;

use super::containment::{ContainmentEdge, ContainmentEdges, Holder, HAS_CHILD};
use super::read::read_model;
use super::shape::parse_shape_from_json;
use super::test_helpers::{read_fixture, StaticShapeResolver};
use super::types::{ModelQueryInput, ModelQueryResult, ModelShape};
use crate::agent::signatures::TestSigner;
use crate::perspectives::scope_index::test_support::{
    channel_link, flag_link, forged, message_shape, signed, IN_CHANNEL, MESSAGE, T0, TYPE,
};
use crate::perspectives::scope_index::Readiness;
use crate::perspectives::sparql_store::candidates::{CANCEL_SCAN, MAX_SCAN};
use crate::perspectives::sparql_store::ordered::{
    Hook, AFTER_READS, BEFORE_READS, INDEX_READS, PAGES,
};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::types::LinkExpression;

mod private;
mod raw;

/// The flag value of class `Channel`.
pub(super) const CHANNEL: &str = "si://Channel";

/// The pages of members the index gave so far.
pub(super) fn pages_served() -> usize {
    PAGES.load(Ordering::SeqCst)
}

/// The reads of the index that started so far.
fn index_reads() -> usize {
    INDEX_READS.load(Ordering::SeqCst)
}

/// The rows of `sparql` on `store` and whether the index gave a page of them. With `index_off`
/// the store answers on the plain path.
pub(super) fn raw(store: &SparqlStore, sparql: &str, index_off: bool) -> (String, bool) {
    use crate::perspectives::sparql_store::ordered::INDEX_OFF;
    INDEX_OFF.store(index_off, Ordering::SeqCst);
    let before = pages_served();
    let rows = store.query(&EvalStop::none(), sparql);
    INDEX_OFF.store(false, Ordering::SeqCst);
    let rows = rows.unwrap_or_else(|e| panic!("{sparql}: {e}"));
    (rows, pages_served() > before)
}

/// The instance (`?s`) of each row of a page sub-select.
pub(super) fn sources(rows: &str) -> Vec<String> {
    let rows: Vec<Value> = serde_json::from_str(rows).unwrap();
    rows.iter()
        .map(|row| row["s"].as_str().unwrap_or_default().to_string())
        .collect()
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

/// Two stores with the same links: `indexed` has the scope index of `Message`, `plain` has
/// none.
pub(super) struct World {
    pub(super) indexed: SparqlStore,
    pub(super) plain: SparqlStore,
    pub(super) resolver: StaticShapeResolver,
    pub(super) shape: Arc<ModelShape>,
    pub(super) channels: Vec<String>,
    /// `has_child`, and the channel's messages for an instance of `Channel`.
    pub(super) edges: ContainmentEdges,
}

impl World {
    pub(super) fn empty() -> Self {
        World::with_stores(
            SparqlStore::new(None).unwrap(),
            SparqlStore::new(None).unwrap(),
        )
    }

    pub(super) fn with_stores(indexed: SparqlStore, plain: SparqlStore) -> Self {
        World::of(indexed, plain, message_shape())
    }

    /// [`World::with_stores`] with `message` as the shape of the class of the members.
    fn of(indexed: SparqlStore, plain: SparqlStore, message: ModelShape) -> Self {
        let resolver = StaticShapeResolver::new();
        let shape = Arc::new(message);
        resolver.register_arc("Message", shape.clone());
        let channel = Arc::new(channel_shape());
        resolver.register_arc("Channel", channel.clone());
        World {
            indexed,
            plain,
            resolver,
            shape,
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

    pub(super) fn add(&self, link: &LinkExpression) {
        self.indexed.add_link(link).unwrap();
        self.plain.add_link(link).unwrap();
    }

    fn remove(&self, link: &LinkExpression) {
        self.indexed.remove_link(link).unwrap();
        self.plain.remove_link(link).unwrap();
    }

    /// Index `Message` in `indexed`, build it to the end, and check it is ready.
    pub(super) fn index(&self) {
        let (rule, _) = self
            .indexed
            .scope_index_register(&self.shape)
            .unwrap()
            .unwrap();
        self.indexed.scope_index_build_now(&rule).unwrap();
        assert_eq!(self.indexed.scope_index_readiness(&rule), Readiness::Ready);
    }

    /// A random world from `seed`: `members` messages, many in the same millisecond, with IRIs
    /// in no relation to their times; flags by two authors and forged flags; channel links and
    /// `has_child` links, some forged; and removals. Half the links come before the index is
    /// built, half after.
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
        let world = World::of(
            SparqlStore::new(path).unwrap(),
            SparqlStore::new(None).unwrap(),
            message,
        );
        let mut rng = StdRng::seed_from_u64(seed);
        let signers = [TestSigner::generate(), TestSigner::generate()];
        let mut adds: Vec<LinkExpression> = Vec::new();
        let mut removes: Vec<LinkExpression> = Vec::new();
        // Channels 0 and 1 are instances of Channel; channel 2 only by a forged flag; channel 3
        // not at all.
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

    pub(super) async fn run(
        &self,
        store: &SparqlStore,
        query: &ModelQueryInput,
    ) -> ModelQueryResult {
        self.run_within(store, query, &[]).await
    }

    /// [`World::run`] with `edges` as the containment of the read (none: `has_child` alone).
    pub(super) async fn run_within(
        &self,
        store: &SparqlStore,
        query: &ModelQueryInput,
        edges: &[ContainmentEdge],
    ) -> ModelQueryResult {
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

    /// The page sub-select that `query` runs on `store`, as a query of its own: the shape the
    /// scope index answers.
    pub(super) async fn id_sparql(&self, store: &SparqlStore, query: &ModelQueryInput) -> String {
        let before = store.queries_run().len();
        self.run(store, query).await;
        let compiled = store.queries_run()[before..]
            .iter()
            .rev()
            .find(|q| q.contains("(MIN(?t) AS ?c)"))
            .expect("the model query ran its page query")
            .clone();
        let prefixes = &compiled[..compiled.find("SELECT").unwrap()];
        let start = compiled.find("{ SELECT ?s ").expect("a page sub-select") + 2;
        let end = start
            + compiled[start..]
                .find(" }\nLATERAL {")
                .expect("the page sub-select ends before the field read");
        format!("{prefixes}{}", &compiled[start..end])
    }

    /// Run `query` on both stores, check they agree, and return whether the index gave the
    /// page of the indexed store.
    async fn compare(&self, query: &ModelQueryInput, what: &str) -> bool {
        self.compare_as(None, query, what).await
    }

    /// [`Self::compare`] on both stores read as `viewer` (the shared store and the viewer's
    /// private store), or with no viewer.
    pub(super) async fn compare_as(
        &self,
        viewer: Option<&str>,
        query: &ModelQueryInput,
        what: &str,
    ) -> bool {
        self.compare_within(viewer, query, &[], what).await
    }

    /// [`Self::compare_as`] with `edges` as the containment of the read.
    pub(super) async fn compare_within(
        &self,
        viewer: Option<&str>,
        query: &ModelQueryInput,
        edges: &[ContainmentEdge],
        what: &str,
    ) -> bool {
        self.compare_reading(viewer, false, query, edges, what)
            .await
    }

    /// [`Self::compare_within`], and with `unadmitted` the read includes the links that are not
    /// admitted, as `includeUnverified` makes it ([`SparqlStore::with_unadmitted`]).
    pub(super) async fn compare_reading(
        &self,
        viewer: Option<&str>,
        unadmitted: bool,
        query: &ModelQueryInput,
        edges: &[ContainmentEdge],
        what: &str,
    ) -> bool {
        let view = |store: &SparqlStore| {
            let store = match viewer {
                Some(did) => store.view_for(did),
                None => store.clone(),
            };
            if unadmitted {
                store.with_unadmitted()
            } else {
                store
            }
        };
        let before = pages_served();
        let fast = self.run_within(&view(&self.indexed), query, edges).await;
        let used_index = pages_served() > before;
        let slow = self.run_within(&view(&self.plain), query, edges).await;
        assert_eq!(
            ids(&fast),
            ids(&slow),
            "{what}: the ids differ (index: {used_index})"
        );
        assert_eq!(
            fast.instances, slow.instances,
            "{what}: the instances differ"
        );
        assert_eq!(
            fast.total_count, slow.total_count,
            "{what}: the totals differ (index: {used_index})"
        );
        used_index
    }
}

pub(super) fn ids(result: &ModelQueryResult) -> Vec<String> {
    result
        .instances
        .iter()
        .map(|i| i["id"].as_str().unwrap_or_default().to_string())
        .collect()
}

pub(super) fn query(value: Value) -> ModelQueryInput {
    serde_json::from_value(value).unwrap()
}

/// A random query, whether the index must give its page, its JSON, and the containment edges it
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
        17..=18 => q["offset"] = json!(rng.gen_range(995..=1000)),
        _ => {
            q["offset"] = json!(rng.gen_range(1001..1100));
            eligible = false;
        }
    }
    match rng.gen_range(0..20) {
        0..=5 => {}
        6..=10 => q["order"] = json!([["timestamp", "DESC"]]),
        11..=14 => q["order"] = json!([["timestamp", "ASC"]]),
        15 => q["order"] = json!([["createdAt", "DESC"]]),
        // The time of an instance's latest link: the index orders by the earliest flag link.
        16 => {
            q["order"] = json!([["updatedAt", "ASC"]]);
            eligible = false;
        }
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
        // A parent scope by model alone follows the declared relations whose predicate ends in
        // `/Channel`. No class of the world declares one, so the read has no page to give.
        18 => {
            q["parent"] = json!({"model": "Channel", "id": ch});
            eligible = false;
        }
        _ => {
            // A parent with no instance under it.
            q["parent"] = json!({"id": "si://ch/none", "predicate": IN_CHANNEL});
        }
    }
    match rng.gen_range(0..25) {
        // The shared store alone: the links the index lists, with no private node to place.
        0 => q["linkStatus"] = json!("shared"),
        // A pattern of the query filters the candidates.
        1..=3 => q["where"] = json!({"body": "literal:string:3"}),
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

/// About 1,000 random queries over three random worlds: the index and the plain path give the
/// same instances and totals, and the index gives exactly the pages its conditions admit.
#[tokio::test]
async fn the_index_equals_the_sparql_path_on_random_queries() {
    let mut fast = 0;
    let mut total = 0;
    for (seed, members) in [(1u64, 240usize), (2, 120), (3, 360)] {
        let dir = tempfile::tempdir().unwrap();
        let db = dir.path().join("store");
        let path = if seed == 3 { db.to_str() } else { None };
        let mut world = World::random(seed, members, path);
        if path.is_some() {
            drop(world.indexed);
            world.indexed = SparqlStore::new(path).unwrap();
        }
        let mut rng = StdRng::seed_from_u64(seed * 1000);
        for n in 0..334 {
            let (input, eligible, q, edges) = random_query(&mut rng, &world);
            let what = format!("world {seed}, query {n}: {q}");
            let used_index = world.compare_within(None, &input, &edges, &what).await;
            assert_eq!(used_index, eligible, "{what}: the index gave the page");
            fast += used_index as usize;
            total += 1;
        }
    }
    eprintln!("index: {fast} of {total} random queries");
    assert!(
        fast * 2 > total,
        "the index should give most pages: {fast} of {total}"
    );
}

/// Every window of a world where all members share one millisecond: then the order is by IRI
/// alone, which the index reads past its window to get.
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

/// A member whose flag time is not a whole millisecond makes the class go to SPARQL, which
/// orders by the exact instant.
#[tokio::test]
async fn a_time_not_in_the_executor_form_goes_to_sparql() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    let q = query(json!({"limit": 3}));
    assert!(world.compare(&q, "whole milliseconds").await);
    let mut odd = flag_link(&s, "si://m/odd", T0 + 10);
    // A time between two milliseconds: still signed (the signature covers the millisecond),
    // but the index holds whole milliseconds.
    odd.timestamp = odd.timestamp.replace(".010Z", ".0105Z");
    assert!(odd.compute_proof_valid(), "the timestamp still verifies");
    world.add(&odd);
    assert!(!world.compare(&q, "noncanonical").await);
    // The query logged the class once: a later one does not log it again.
    let rule = world.indexed.scope_index_rule("Message").unwrap();
    assert!(!world.indexed.scope_index_first_noncanonical(&rule));
    world.remove(&odd);
    assert!(world.compare(&q, "whole milliseconds again").await);
}

/// The index is read only when it is ready and holds a rule of this flag. A shape that requires
/// more than its flag gets the page too: its patterns filter the candidates.
#[tokio::test]
async fn only_a_ready_index_of_this_flag_is_read() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    let q = query(json!({"limit": 3}));
    // Not indexed.
    assert!(!world.compare(&q, "not indexed").await);
    // Registered, not built.
    let (rule, _) = world
        .indexed
        .scope_index_register(&world.shape)
        .unwrap()
        .unwrap();
    assert_eq!(
        world.indexed.scope_index_readiness(&rule),
        Readiness::Building
    );
    assert!(!world.compare(&q, "building").await);
    world.indexed.scope_index_build_now(&rule).unwrap();
    assert!(world.compare(&q, "ready").await);

    // A shape with another required property.
    let stricter = parse_shape_from_json(
        &format!(
            r#"{{"className":"Message","properties":{{
                "type":{{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{MESSAGE}"}},
                "body":{{"predicate":"si://body","required":true}}
            }},"relations":{{}}}}"#
        ),
        "Message",
    )
    .unwrap();
    let strict = |store: SparqlStore| {
        let (stricter, q, resolver) = (&stricter, &q, &world.resolver);
        async move { read_fixture(&store, stricter, q, resolver).await.unwrap() }
    };
    let before = pages_served();
    let none = strict(world.indexed.clone()).await;
    assert_eq!(pages_served(), before + 1, "the index gives the page");
    assert!(none.instances.is_empty(), "no message has a body");
    for i in [1u64, 3] {
        world.add(&signed(
            &s,
            &format!("si://m/{i}"),
            "si://body",
            "literal:string:b",
            T0 + i,
        ));
    }
    let fast = strict(world.indexed.clone()).await;
    let slow = strict(world.plain.clone()).await;
    // The default order is the oldest first.
    assert_eq!(ids(&fast), ["si://m/1", "si://m/3"]);
    assert_eq!(fast.instances, slow.instances);
}

pub(super) fn median(mut samples: Vec<std::time::Duration>) -> std::time::Duration {
    samples.sort();
    samples[samples.len() / 2]
}

/// Time `query` on `store`: 2 warm-up runs, then the median of 7.
pub(super) async fn time_query(
    world: &World,
    store: &SparqlStore,
    query: &ModelQueryInput,
) -> (std::time::Duration, ModelQueryResult) {
    for _ in 0..2 {
        world.run(store, query).await;
    }
    let mut samples = Vec::new();
    let mut last = None;
    for _ in 0..7 {
        let start = std::time::Instant::now();
        let result = world.run(store, query).await;
        samples.push(start.elapsed());
        last = Some(result);
    }
    (median(samples), last.unwrap())
}

/// The median time of `sparql` on `store` over 7 runs after 2 warm-ups.
pub(super) fn time_sparql(store: &SparqlStore, sparql: &str) -> std::time::Duration {
    let mut samples = Vec::new();
    for n in 0..9 {
        let start = std::time::Instant::now();
        store.query(&EvalStop::none(), sparql).unwrap();
        if n >= 2 {
            samples.push(start.elapsed());
        }
    }
    median(samples)
}

/// 100,000 messages under one channel, beside 100,000 instances of another class, in a RocksDB
/// store. The same query runs on the plain path, then (after the first build of the index) from
/// the index: the whole query, and the page sub-select alone. `BENCH_QUERY` picks the query:
/// `parent` (the newest 20 under the channel, the default), `class` (the newest 20 of the class)
/// or `offset` (20 under the channel at offset 500).
///
/// `BENCH_QUERY=parent cargo test --release --lib ordered_index_tests::bench -- --ignored --nocapture --test-threads=1`
#[tokio::test]
#[ignore]
async fn bench_newest_20_of_100k_under_one_parent() {
    const MEMBERS: u64 = 100_000;
    let dir = tempfile::tempdir().unwrap();
    let store = SparqlStore::new(Some(dir.path().join("store").to_str().unwrap())).unwrap();
    // Only `indexed` holds the links: it is timed before and after its index is built.
    let world = World::with_stores(store, SparqlStore::new(None).unwrap());
    let s = TestSigner::generate();
    let ch = world.channels[0].clone();
    let start = std::time::Instant::now();
    let mut batch = Vec::new();
    for i in 0..MEMBERS {
        let id = format!("si://m/{i:06}");
        // Two messages in most milliseconds.
        let t = T0 + i / 2;
        batch.push(flag_link(&s, &id, t));
        batch.push(channel_link(&s, &ch, &id, t));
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
    eprintln!("wrote {} links in {:?}", MEMBERS * 5, start.elapsed());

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

    let (slow, slow_result) = time_query(&world, store, &q).await;
    let id_sparql = world.id_sparql(store, &q).await;
    let slow_ids = time_sparql(store, &id_sparql);

    let start = std::time::Instant::now();
    world.index();
    eprintln!("first build of the class index: {:?}", start.elapsed());

    let before = pages_served();
    let (fast, fast_result) = time_query(&world, store, &q).await;
    assert_eq!(pages_served() - before, 9, "the index gave every page");
    assert_eq!(fast_result.instances, slow_result.instances);
    assert_eq!(fast_result.total_count, slow_result.total_count);
    assert_eq!(fast_result.total_count, Some(MEMBERS as usize));
    let before = pages_served();
    let fast_ids = time_sparql(store, &id_sparql);
    assert_eq!(pages_served() - before, 9, "the index gave every id page");
    let ratio = |a: std::time::Duration, b: std::time::Duration| a.as_secs_f64() / b.as_secs_f64();
    eprintln!(
        "{name} (medians of 7 after 2 warm-ups):\n  whole query: plain {slow:?}, index {fast:?} ({:.0}x)\n  page query:  plain {slow_ids:?}, index {fast_ids:?} ({:.0}x)",
        ratio(slow, fast),
        ratio(slow_ids, fast_ids)
    );
}

/// A world of `n` messages, `Message` indexed and ready.
pub(super) fn small_world(n: u64) -> World {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..n {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    world
}

/// The page sub-select of the newest `limit` messages of [`small_world`] at `offset`.
async fn newest_sparql(world: &World, offset: usize, limit: usize) -> String {
    let q = query(json!({"offset": offset, "limit": limit, "order": [["timestamp", "DESC"]]}));
    world.id_sparql(&world.indexed, &q).await
}

/// The page sub-select with its `LIMIT` replaced by `limit`.
fn with_limit(sparql: &str, limit: &str) -> String {
    let at = sparql
        .rfind("LIMIT ")
        .expect("the page sub-select has a LIMIT");
    let end = sparql[at + 6..]
        .find(|c: char| !c.is_ascii_digit())
        .map_or(sparql.len(), |n| at + 6 + n);
    format!("{}LIMIT {limit}{}", &sparql[..at], &sparql[end..])
}

/// A limit up to [`MAX_SCAN`] reads what the scope holds; a larger one, up to the largest
/// `usize`, goes to SPARQL with the same rows.
#[tokio::test]
async fn a_limit_past_the_scan_bound_goes_to_sparql() {
    let world = small_world(5);
    let sparql = newest_sparql(&world, 0, 2).await;
    let newest: Vec<String> = (0..5).rev().map(|i| format!("si://m/{i}")).collect();
    for (limit, served) in [
        (MAX_SCAN.to_string(), true),
        ((MAX_SCAN + 1).to_string(), false),
        (usize::MAX.to_string(), false),
    ] {
        let sparql = with_limit(&sparql, &limit);
        let (rows, used) = raw(&world.indexed, &sparql, false);
        assert_eq!(used, served, "LIMIT {limit}");
        assert_eq!(sources(&rows), newest, "LIMIT {limit}");
    }
}

/// A query whose stop fires (cancelled, or past its deadline) while the index is read fails as
/// on the plain path.
#[tokio::test]
async fn a_stopped_query_fails_on_the_index_read() {
    let world = small_world(3);
    let sparql = newest_sparql(&world, 0, 2).await;
    let (reads, pages) = (index_reads(), pages_served());
    let stop = EvalStop::none();
    let fire = stop.clone();
    *BEFORE_READS.lock().unwrap() = Some(Box::new(move |_: &SparqlStore| fire.cancel()));
    let err = world
        .indexed
        .query(&stop, &sparql)
        .expect_err("a stopped query fails");
    assert!(err.to_string().contains("query cancelled"), "{err}");
    assert_eq!(index_reads(), reads + 1, "the index was read");
    assert_eq!(pages_served(), pages);
}

/// A query cancelled while the index reads a long scope fails.
#[tokio::test]
async fn a_query_cancelled_during_a_scope_scan_fails() {
    let world = small_world(512);
    let sparql = newest_sparql(&world, 0, 512).await;
    CANCEL_SCAN.store(true, Ordering::SeqCst);
    let err = world
        .indexed
        .query(&EvalStop::none(), &sparql)
        .expect_err("cancelled during the scan");
    assert!(
        !CANCEL_SCAN.load(Ordering::SeqCst),
        "the scan ran past 128 entries"
    );
    assert!(err.to_string().contains("query cancelled"), "{err}");
}

/// The index lists the members admitted links make. A read that includes the links that are not
/// admitted gets the index page too, with the members an unadmitted flag makes placed on it.
#[tokio::test]
async fn a_read_that_includes_unadmitted_links_gets_the_index_page() {
    let world = small_world(3);
    let s = TestSigner::generate();
    world.add(&forged(&s, "si://m/forged", TYPE, MESSAGE, T0 + 10));
    let q = query(json!({"limit": 2, "count": true, "order": [["timestamp", "DESC"]]}));
    let page = |store: SparqlStore| {
        let (world, q) = (&world, &q);
        async move {
            let before = pages_served();
            let result = world.run(&store, q).await;
            assert_eq!(pages_served(), before + 1, "the index gave the page");
            result
        }
    };
    let admitted = page(world.indexed.clone()).await;
    assert_eq!(ids(&admitted), ["si://m/2", "si://m/1"]);
    assert_eq!(admitted.total_count, Some(3));
    let all = page(world.indexed.with_unadmitted()).await;
    assert_eq!(ids(&all), ["si://m/forged", "si://m/2"]);
    assert_eq!(all.total_count, Some(4));
}

/// The `Message` shape with another flag's initial value.
fn shape_with_flag(flag: &str) -> ModelShape {
    let mut shape = message_shape();
    for p in &mut shape.properties {
        if p.is_flag {
            p.initial_value = Some(flag.to_string());
        }
    }
    shape
}

/// `odd`: a flag of a new message whose time is between two milliseconds, not in the
/// executor's form.
fn noncanonical_flag() -> LinkExpression {
    let s = TestSigner::generate();
    let mut odd = flag_link(&s, "si://m/odd", T0 + 10);
    odd.timestamp = odd.timestamp.replace(".010Z", ".0105Z");
    assert!(odd.compute_proof_valid(), "the timestamp still verifies");
    odd
}

/// The page sub-select of [`small_world`] run with `before` and `after` set as the hooks of its
/// first read of the index: the rows, whether the index gave them, and the reads of the index.
async fn changed_during_the_reads(
    before: Option<Hook>,
    after: Option<Hook>,
) -> (World, String, String, bool, usize) {
    let world = small_world(5);
    let sparql = newest_sparql(&world, 0, 3).await;
    *BEFORE_READS.lock().unwrap() = before;
    *AFTER_READS.lock().unwrap() = after;
    let reads = index_reads();
    let (rows, used) = raw(&world.indexed, &sparql, false);
    let reads = index_reads() - reads;
    (world, sparql, rows, used, reads)
}

/// A flag whose time is outside the executor's form, committed while the page was read, is
/// caught by the guard after the read: the index is read again, sees the time, and the query
/// goes to SPARQL, whose order the page could not match.
#[tokio::test]
async fn a_noncanonical_time_committed_during_the_reads_goes_to_sparql() {
    let odd = noncanonical_flag();
    let (world, sparql, rows, used, reads) = changed_during_the_reads(
        None,
        Some(Box::new(move |store: &SparqlStore| {
            store.add_link(&odd).unwrap();
        })),
    )
    .await;
    assert!(!used);
    assert_eq!(reads, 2, "the write made the index read again");
    assert_eq!(rows, raw(&world.indexed, &sparql, true).0);
    assert_eq!(sources(&rows)[0], "si://m/odd");
}

/// A flag outside the executor's form that is written and removed again while the page was
/// read leaves the noncanonical count at zero, but the read may hold it: any write during the
/// read makes the index read again, and the second read gives the page.
#[tokio::test]
async fn a_noncanonical_time_written_and_removed_during_the_reads_reads_again() {
    let odd = noncanonical_flag();
    let (world, sparql, rows, used, reads) = changed_during_the_reads(
        None,
        Some(Box::new(move |store: &SparqlStore| {
            store.add_link(&odd).unwrap();
            store.remove_link(&odd).unwrap();
            assert_eq!(
                store.scope_reader().noncanonical("si://Message").unwrap(),
                0
            );
        })),
    )
    .await;
    assert!(used, "the second read gave the page");
    assert_eq!(reads, 2);
    assert_eq!(rows, raw(&world.indexed, &sparql, true).0);
}

/// Another rule of the class installed while the page was read is caught by the guard after
/// it: what was read can hold the other rule's members, so the query goes to SPARQL at once.
#[tokio::test]
async fn a_new_rule_during_the_reads_goes_to_sparql() {
    let (world, sparql, rows, used, reads) = changed_during_the_reads(
        None,
        Some(Box::new(|store: &SparqlStore| {
            store
                .scope_index_register(&shape_with_flag("si://Other"))
                .unwrap();
        })),
    )
    .await;
    assert!(!used);
    assert_eq!(reads, 1, "a rule change is not read again");
    assert_eq!(rows, raw(&world.indexed, &sparql, true).0);
}

/// The class's rule replaced and then installed and built again while the page was read: the
/// rule is the same and ready at the end, but the read may hold the other rule's entries, so
/// the query goes to SPARQL.
#[tokio::test]
async fn a_rule_replaced_and_restored_during_the_reads_goes_to_sparql() {
    let shape = message_shape();
    let (world, sparql, rows, used, reads) = changed_during_the_reads(
        None,
        Some(Box::new(move |store: &SparqlStore| {
            for shape in [shape_with_flag("si://Other"), shape] {
                let (rule, _) = store.scope_index_register(&shape).unwrap().unwrap();
                store.scope_index_build_now(&rule).unwrap();
                assert_eq!(store.scope_index_readiness(&rule), Readiness::Ready);
            }
        })),
    )
    .await;
    assert!(!used);
    assert_eq!(reads, 1);
    assert_eq!(rows, raw(&world.indexed, &sparql, true).0);
}

/// A clear that raised the write generation but had not emptied the index when the page read
/// it, and that ended before the guard's check: the read holds entries of links the store no
/// longer has, so the index is read again. The clear leaves every class ready and empty, and the
/// second read gives the empty page.
#[tokio::test]
async fn a_clear_that_ends_during_the_reads_reads_again() {
    let (world, sparql, rows, used, reads) = changed_during_the_reads(
        Some(Box::new(|store: &SparqlStore| {
            store.begin_clear_for_test().unwrap();
        })),
        Some(Box::new(|store: &SparqlStore| {
            store.finish_clear().unwrap();
        })),
    )
    .await;
    assert!(used, "the second read gave the page");
    assert_eq!(reads, 2);
    assert_eq!(sources(&rows), Vec::<String>::new(), "the store is empty");
    assert_eq!(rows, raw(&world.indexed, &sparql, true).0);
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

/// A flag at a leap second has no millisecond in the index's form: the class goes to SPARQL.
#[tokio::test]
async fn a_leap_second_goes_to_sparql() {
    let world = World::empty();
    let s = TestSigner::generate();
    let mut leap = flag_link(&s, "si://leap", 1483228800900);
    let status = leap.status.clone();
    leap = LinkExpression::from(s.sign_at(leap.data, "2016-12-31T23:59:60.900Z".parse().unwrap()));
    leap.status = status;
    assert!(leap.compute_proof_valid());
    world.add(&leap);
    world.add(&flag_link(&s, "si://next", 1483228800100));
    world.index();
    assert!(
        !world
            .compare(&query(json!({"limit":2})), "leap second")
            .await
    );
}

/// A message whose flag and body are Shared and whose only parent edge is a `Local` link in the
/// reader's private store: the reader's page and total include it (as plain SPARQL over the
/// reader's dataset does), another reader's page does not, and both get the page from the index.
#[tokio::test]
async fn a_local_parent_edge_of_a_shared_member_is_in_the_readers_page() {
    let world = World::empty();
    let author = TestSigner::generate();
    let ch = world.channels[0].clone();
    for i in 0..5u64 {
        let id = format!("si://m/{i}");
        world.add(&flag_link(&author, &id, T0 + i));
        world.add(&channel_link(&author, &ch, &id, T0 + i));
    }
    // Shared flag, no shared parent edge: the edge below is the only one.
    let hidden = "si://m/hidden";
    world.add(&flag_link(&author, hidden, T0 + 10));
    world.index();
    let reader = flag_link(&author, hidden, T0).author;
    let parents = [
        json!({"id": ch, "predicate": IN_CHANNEL}),
        json!({"model": "Channel", "id": ch, "field": IN_CHANNEL}),
        json!({"id": ch}),
    ];
    for (n, parent) in parents.iter().enumerate() {
        let edge_predicate = if n == 2 { HAS_CHILD } else { IN_CHANNEL };
        let mut edge = signed(&author, &ch, edge_predicate, hidden, T0 + 10);
        edge.status = Some(crate::types::LinkStatus::Local);
        world.indexed.view_for(&reader).add_link(&edge).unwrap();
        world.plain.view_for(&reader).add_link(&edge).unwrap();
        let q = query(
            json!({"limit": 20, "count": true, "order": [["timestamp", "DESC"]], "parent": parent}),
        );
        assert!(
            world
                .compare_as(Some(&reader), &q, &format!("reader, parent {parent}"))
                .await
        );
        let mine = world.run(&world.indexed.view_for(&reader), &q).await;
        assert!(
            ids(&mine).contains(&hidden.to_string()),
            "parent {parent}: the reader's page holds the private edge's member"
        );
        assert!(
            world
                .compare_as(
                    Some("did:key:other"),
                    &q,
                    &format!("other, parent {parent}")
                )
                .await
        );
        let other = world
            .run(&world.indexed.view_for("did:key:other"), &q)
            .await;
        assert!(
            !ids(&other).contains(&hidden.to_string()),
            "parent {parent}: another reader sees no private edge"
        );
        // Drop the edge again for the next parent form.
        world.indexed.view_for(&reader).remove_link(&edge).unwrap();
        world.plain.view_for(&reader).remove_link(&edge).unwrap();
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

/// Getters inside a page query: on random worlds and windows, the index and the plain store
/// return the same instances with the same getter values, and each value is the one the links
/// say.
#[tokio::test]
async fn getter_values_are_exact_on_the_index_and_the_plain_path() {
    for (seed, members) in [(11u64, 150usize), (12, 90)] {
        let world = World::random_of(seed, members, getter_message_shape(), None);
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
