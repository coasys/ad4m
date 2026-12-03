//! The id phase from the scope index gives what the SPARQL id phase gives.
//!
//! Each world is written twice: into a store whose `Message` class is indexed
//! and ready, and into a store that has no index for it. Every query runs on
//! both, and the two results (instances and total) must be equal. A counter of
//! the pages the index gave says which path answered, so each test also checks
//! that the fast path ran exactly when its conditions hold.

use rand::rngs::StdRng;
use rand::seq::SliceRandom;
use rand::{Rng, SeedableRng};
use serde_json::{json, Value};
use std::sync::Arc;

use super::containment::{ContainmentEdge, ContainmentEdges, Holder, HAS_CHILD};
use super::index_path::{
    index_page, AFTER_READS, BEFORE_READS, FILTER_SCAN_CAP, MAX_FILTER_SCAN, PAGES_SERVED,
};
use super::query::execute_model_query;
use super::shape::parse_shape_from_json;
use super::test_helpers::StaticShapeResolver;
use super::types::{
    ModelQueryInput, ModelQueryResult, ModelShape, OrderDirection, SortKey, SparqlPagination,
};
use super::union::execute_union_query;
use crate::agent::signatures::TestSigner;
use crate::perspectives::scope_index::page::INDEX_OFF;
use crate::perspectives::scope_index::test_support::{
    channel_link, flag_link, forged, local, message_shape, rules_of, signed, IN_CHANNEL, MESSAGE,
    T0, TYPE,
};
use crate::perspectives::scope_index::{class_key, ClassId, Scope};
use crate::perspectives::sparql_store::type_index::ALL_GRAPH;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::types::LinkExpression;

/// The flag value of class `Channel`.
const CHANNEL: &str = "si://Channel";
/// The flag value of class `Note`.
const NOTE: &str = "si://Note";
/// The one property of class `Note`.
const TITLE: &str = "si://title";
/// The abstract class of the test rules: its concrete classes are `Message` and `Note`.
const TEXTUAL: &str = "si://Textual";
/// The pages the index gave on this thread so far.
fn pages_served() -> usize {
    PAGES_SERVED.with(|n| n.get())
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

fn note_shape() -> ModelShape {
    parse_shape_from_json(
        &format!(
            r#"{{
    "className": "Note",
    "properties": {{
        "type": {{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{NOTE}"}},
        "title": {{"predicate":"{TITLE}","required":false}}
    }},
    "relations": {{}}
}}"#
        ),
        "Note",
    )
    .unwrap()
}

/// Two stores with the same links and the same type rules. `indexed` reads from the scope
/// index where it can; `plain` is read with the index off, so it gives the SPARQL answer.
struct World {
    indexed: SparqlStore,
    plain: SparqlStore,
    resolver: StaticShapeResolver,
    shape: Arc<ModelShape>,
    channels: Vec<String>,
    /// `has_child`, and the channel's messages for an instance of `Channel`.
    edges: ContainmentEdges,
    /// The DIDs that sign the links of a random world.
    authors: Vec<String>,
}

impl World {
    fn empty() -> Self {
        World::with_stores(
            SparqlStore::new(None).unwrap(),
            SparqlStore::new(None).unwrap(),
        )
    }

    fn with_stores(indexed: SparqlStore, plain: SparqlStore) -> Self {
        let resolver = StaticShapeResolver::new();
        let shape = Arc::new(message_shape());
        resolver.register_arc("Message", shape.clone());
        resolver.register_arc("Note", Arc::new(note_shape()));
        let channel = Arc::new(channel_shape());
        resolver.register_arc("Channel", channel.clone());
        World {
            indexed,
            plain,
            resolver,
            shape,
            channels: (0..4).map(|i| format!("si://ch/{i}")).collect(),
            authors: Vec::new(),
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

    fn add(&self, link: &LinkExpression) {
        self.indexed.add_link(link).unwrap();
        self.plain.add_link(link).unwrap();
    }

    fn remove(&self, link: &LinkExpression) {
        self.indexed.remove_link(link).unwrap();
        self.plain.remove_link(link).unwrap();
    }

    /// The type rules of `Message`, `Note`, `Channel` and the abstract class over `Message`
    /// and `Note`, which makes each store
    /// build the index of what it holds and keep it from then on.
    fn index(&self) {
        let (channel, note) = (channel_shape(), note_shape());
        let mut rules = rules_of(&[&self.shape, &note, &channel]);
        rules.abstracts = vec![(
            TEXTUAL.to_string(),
            vec![self.shape.target_class.clone(), note.target_class],
        )];
        self.plain.set_type_rules(rules.clone()).unwrap();
        self.indexed.set_type_rules(rules).unwrap();
    }

    /// Rules for `Channel` only, so that `Message` has no type rule.
    fn rules_without_message(&self) {
        let rules = rules_of(&[&channel_shape()]);
        self.plain.set_type_rules(rules.clone()).unwrap();
        self.indexed.set_type_rules(rules).unwrap();
    }

    /// The class key of `Message` in the view of every link.
    fn message_class(&self) -> ClassId {
        ClassId::of(&class_key(ALL_GRAPH, &self.shape.target_class))
    }

    /// A random world from `seed`: `members` messages, many in the same
    /// millisecond, with IRIs in no relation to their times; flags by two
    /// authors and forged flags; channel links and `has_child` links, some
    /// forged; and removals. Half the links come before the index is built,
    /// half after.
    fn random(seed: u64, members: usize) -> Self {
        let mut world = World::empty();
        let mut rng = StdRng::seed_from_u64(seed);
        let signers = [TestSigner::generate(), TestSigner::generate()];
        world.authors = signers.iter().map(|s| s.did.clone()).collect();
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
            if rng.gen_bool(0.1) {
                // The same flag as a Local link: a member of the view of
                // every link, and of the shared view only by the shared one.
                adds.push(local(flag_link(
                    author,
                    &id,
                    T0 + rng.gen_range(0..members as u64 / 3),
                )));
            }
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
            if rng.gen_bool(0.05) {
                // A message that only a Local link makes one.
                let only_local = format!("si://local/{i}");
                adds.push(local(flag_link(author, &only_local, t)));
                adds.push(local(channel_link(
                    author,
                    &world.channels[0],
                    &only_local,
                    t,
                )));
            }
            for _ in 0..rng.gen_range(0..3) {
                let ch = world.channels.choose(&mut rng).unwrap();
                let edge = if rng.gen_bool(0.05) {
                    forged(author, ch, IN_CHANNEL, &id, t)
                } else if rng.gen_bool(0.1) {
                    local(channel_link(author, ch, &id, t))
                } else {
                    channel_link(author, ch, &id, t)
                };
                adds.push(edge.clone());
                if rng.gen_bool(0.08) {
                    removes.push(edge);
                }
            }
            let under_has_child = rng.gen_bool(0.4);
            if under_has_child {
                let ch = world.channels.choose(&mut rng).unwrap();
                adds.push(signed(author, ch, HAS_CHILD, &id, t));
            }
            if rng.gen_bool(0.15) {
                // Also a Note. Its two links have the time of the body, so both
                // classes give the record one creation time.
                adds.push(signed(author, &id, TYPE, NOTE, t));
                adds.push(signed(author, &id, TITLE, "literal:string:both", t));
            } else if rng.gen_bool(0.1) {
                // An earlier body: the union orders by it, the Message query
                // by the flag.
                let earlier = t - rng.gen_range(1..20);
                adds.push(signed(
                    author,
                    &id,
                    "si://body",
                    "literal:string:old",
                    earlier,
                ));
            }
        }
        // Records that are only Notes. A title can be before or after the flag,
        // forged, Local or removed.
        for i in 0..members / 3 {
            let id = format!("si://n/{:08x}-{i}", rng.gen::<u32>());
            let span = members as u64 / 3;
            let t = T0 + rng.gen_range(0..span);
            let author = &signers[rng.gen_range(0..2)];
            adds.push(if rng.gen_bool(0.08) {
                forged(author, &id, TYPE, NOTE, t)
            } else {
                signed(author, &id, TYPE, NOTE, t)
            });
            let title = signed(
                author,
                &id,
                TITLE,
                &format!("literal:string:{i}"),
                T0 + rng.gen_range(0..span),
            );
            if rng.gen_bool(0.05) {
                removes.push(title.clone());
            }
            adds.push(if rng.gen_bool(0.1) {
                local(title)
            } else {
                title
            });
            if rng.gen_bool(0.1) {
                adds.push(forged(author, &id, TITLE, "literal:string:no", T0 - 5));
            }
            let ch = world.channels.choose(&mut rng).unwrap();
            adds.push(channel_link(author, ch, &id, t));
            if rng.gen_bool(0.4) {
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
        execute_model_query(store, &self.shape, query, &self.resolver)
            .await
            .unwrap_or_else(|e| panic!("{query:?} failed: {e}"))
    }

    /// [`World::run`] on `plain`, with the index off.
    async fn run_plain(&self, query: &ModelQueryInput) -> ModelQueryResult {
        INDEX_OFF.with(|off| off.set(true));
        let result = self.run(&self.plain, query).await;
        INDEX_OFF.with(|off| off.set(false));
        result
    }

    /// Run `query` on both stores, check they agree, and return whether the
    /// indexed store gave the page from the index.
    async fn compare(&self, query: &ModelQueryInput, what: &str) -> bool {
        let before = pages_served();
        let fast = self.run(&self.indexed, query).await;
        let used_index = pages_served() > before;
        let slow = self.run_plain(query).await;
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

    async fn run_union(&self, store: &SparqlStore, query: &ModelQueryInput) -> ModelQueryResult {
        execute_union_query(store, &textual(), query, &self.resolver)
            .await
            .unwrap_or_else(|e| panic!("{query:?} failed: {e}"))
    }

    /// [`World::compare`] for a query over the concrete classes of the abstract
    /// class.
    async fn compare_union(&self, query: &ModelQueryInput, what: &str) -> bool {
        let before = pages_served();
        let fast = self.run_union(&self.indexed, query).await;
        let used_index = pages_served() > before;
        INDEX_OFF.with(|off| off.set(true));
        let slow = self.run_union(&self.plain, query).await;
        INDEX_OFF.with(|off| off.set(false));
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

/// The classes a query over the abstract class reads.
fn textual() -> [String; 2] {
    ["Message".to_string(), "Note".to_string()]
}

fn ids(result: &ModelQueryResult) -> Vec<String> {
    result
        .instances
        .iter()
        .map(|i| i["id"].as_str().unwrap_or_default().to_string())
        .collect()
}

fn query(value: Value) -> ModelQueryInput {
    serde_json::from_value(value).unwrap()
}

/// A random query and whether the index path must answer it.
fn random_query(rng: &mut StdRng, world: &World) -> (ModelQueryInput, bool, Value) {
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
        6..=10 => q["order"] = json!({"timestamp": "DESC"}),
        11..=14 => q["order"] = json!({"timestamp": "ASC"}),
        15 => q["order"] = json!({"createdAt": "DESC"}),
        16 => q["order"] = json!({"updatedAt": "ASC"}),
        17..=18 => {
            q["order"] = json!({"body": "ASC"});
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
            eligible = false;
        }
        _ => {
            // A parent with no instance under it.
            q["parent"] = json!({"id": "si://ch/none", "predicate": IN_CHANNEL});
        }
    }
    match rng.gen_range(0..25) {
        0 | 5..=8 => q["linkStatus"] = json!("shared"),
        4 => {
            q["linkStatus"] = json!("local");
            eligible = false;
        }
        1 => {
            q["includeUnverified"] = json!(true);
            eligible = false;
        }
        2 => {
            q["includeUnverified"] = json!(false);
        }
        _ => {}
    }
    if rng.gen_bool(0.2) {
        q["count"] = json!(true);
    }
    let mut input = query(q.clone());
    if contained && rng.gen_bool(0.5) {
        input.containment = Some(world.edges.clone());
        q["containment"] = json!("has_child + Channel");
    }
    (input, eligible, q)
}

/// About 1,000 random queries over three random worlds: the index path and
/// the SPARQL path give the same instances and totals, and the index path
/// answers exactly the queries its conditions admit.
#[tokio::test]
async fn the_index_path_equals_the_sparql_path_on_random_queries() {
    let mut fast = 0;
    let mut total = 0;
    for (seed, members) in [(1u64, 240usize), (2, 120), (3, 360)] {
        let world = World::random(seed, members);
        let mut rng = StdRng::seed_from_u64(seed * 1000);
        for n in 0..334 {
            let (input, eligible, q) = random_query(&mut rng, &world);
            let what = format!("world {seed}, query {n}: {q}");
            let used_index = world.compare(&input, &what).await;
            assert_eq!(
                used_index, eligible,
                "{what}: the index path ran: {used_index}"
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

/// Whether the union path must answer a query that [`random_query`] made. The
/// union orders by creation time, so `updatedAt` goes to SPARQL, and so does a
/// `count` over more than one scope.
fn union_eligible(world: &World, input: &ModelQueryInput, q: &Value, eligible: bool) -> bool {
    let by_updated_at = q["order"].get("updatedAt").is_some();
    // Two containment edges hold on a real Channel: two scopes.
    let two_scopes = input.containment.is_some()
        && q["parent"]["id"]
            .as_str()
            .is_some_and(|id| world.channels[..2].iter().any(|c| c == id));
    eligible && !by_updated_at && !(two_scopes && input.count == Some(true))
}

/// The same for queries over the abstract class: records of one or two concrete
/// classes, `Local` and `Shared` links, parents, counts and offsets.
#[tokio::test]
async fn the_union_index_path_equals_the_sparql_path_on_random_queries() {
    let mut fast = 0;
    let mut total = 0;
    for (seed, members) in [(11u64, 240usize), (12, 120), (13, 360)] {
        let world = World::random(seed, members);
        let mut rng = StdRng::seed_from_u64(seed * 1000);
        for n in 0..334 {
            let (input, eligible, q) = random_query(&mut rng, &world);
            let eligible = union_eligible(&world, &input, &q, eligible);
            let what = format!("world {seed}, union query {n}: {q}");
            let used_index = world.compare_union(&input, &what).await;
            assert_eq!(
                used_index, eligible,
                "{what}: the index path ran: {used_index}"
            );
            fast += used_index as usize;
            total += 1;
        }
    }
    eprintln!("union index path: {fast} of {total} random queries");
    assert!(
        fast * 2 > total,
        "most random queries should take the index path: {fast} of {total}"
    );
}

/// A random `where` of the forms that read links: a value, `contains`, a per-link author,
/// and `OR` over them. Some match many records, some few, some none.
fn random_where(rng: &mut StdRng, world: &World) -> Value {
    let author = world.authors.choose(rng).unwrap();
    let digit = rng.gen_range(0..10).to_string();
    match rng.gen_range(0..7) {
        0 => json!({"body": format!("literal:string:{digit}")}),
        1 => json!({"body": {"contains": digit}}),
        2 => json!({"body": {"contains": "no such text"}}),
        3 => json!({"body": {"contains": digit, "author": {"not": author}}}),
        4 => json!({"body": {"author": author}}),
        5 => json!({"OR": [
            {"body": {"contains": digit, "author": {"not": author}}},
            {"body": {"contains": "both"}},
        ]}),
        _ => json!({"body": {"contains": "string"}}),
    }
}

/// Queries with `where`, on one class and over the abstract class: the candidates of the
/// index give the same rows as the SPARQL path.
#[tokio::test]
async fn a_query_with_where_equals_the_sparql_path_on_random_queries() {
    let (mut fast, mut fast_union, mut total, mut union_total) = (0, 0, 0, 0);
    for (seed, members) in [(21u64, 240usize), (22, 120), (23, 360)] {
        let world = World::random(seed, members);
        let mut rng = StdRng::seed_from_u64(seed * 1000);
        for n in 0..150 {
            let (mut input, _, mut q) = random_query(&mut rng, &world);
            let clause = random_where(&mut rng, &world);
            input.where_clause = serde_json::from_value(clause.clone()).unwrap();
            // `Note` has no `body`: a per-link `author` on it is refused over the union.
            let by_author = clause.to_string().contains("author");
            q["where"] = clause;
            let what = format!("world {seed}, query {n}: {q}");
            fast += world.compare(&input, &what).await as usize;
            total += 1;
            if !by_author {
                fast_union += world.compare_union(&input, &what).await as usize;
                union_total += 1;
            }
        }
    }
    eprintln!(
        "candidates from the index: {fast} of {total}, {fast_union} of {union_total} (union)"
    );
    assert!(
        fast * 2 > total && fast_union * 2 > union_total,
        "most random queries should take candidates from the index"
    );
}

/// A match that is older than every candidate up to the scan limit: the query runs on SPARQL
/// and gives it. A match among the candidates comes from them.
#[tokio::test]
async fn a_where_match_past_the_scan_limit_is_still_found() {
    let world = World::empty();
    let signer = TestSigner::generate();
    for i in 0..400u64 {
        let id = format!("si://m/{i}");
        world.add(&flag_link(&signer, &id, T0 + i));
        let body = match i {
            3 => "literal:string:old",
            398 => "literal:string:new",
            _ => "literal:string:other",
        };
        world.add(&signed(&signer, &id, "si://body", body, T0 + i));
    }
    world.index();
    FILTER_SCAN_CAP.with(|cap| cap.set(300));
    for (text, expected, reads) in [("new", "si://m/398", 1), ("old", "si://m/3", 2)] {
        let input = query(json!({
            "where": {"body": {"contains": text}},
            "order": {"timestamp": "DESC"},
            "limit": 1,
        }));
        let before = pages_served();
        let result = world.run(&world.indexed, &input).await;
        assert_eq!(ids(&result), [expected], "{text}");
        // "old": 200 candidates, then 300, then the usual read.
        assert_eq!(pages_served() - before, reads, "{text}: candidate reads");
        assert!(world.compare(&input, text).await);
    }
    FILTER_SCAN_CAP.with(|cap| cap.set(MAX_FILTER_SCAN));
}

/// A record of two concrete classes that give it two creation times has no one
/// place in the union's order: queries over the abstract class go to SPARQL
/// while it exists.
#[tokio::test]
async fn two_creation_times_send_a_union_to_sparql() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + 10 + i));
    }
    world.index();
    let q = query(json!({"limit": 3, "count": true, "order": {"timestamp": "DESC"}}));
    assert!(world.compare_union(&q, "one class each").await);
    // Message hydrates the body, Note does not.
    let body = signed(&s, "si://m/two", "si://body", "literal:string:early", T0);
    world.add(&body);
    world.add(&flag_link(&s, "si://m/two", T0 + 30));
    world.add(&signed(&s, "si://m/two", TYPE, NOTE, T0 + 31));
    assert!(!world.compare_union(&q, "two creation times").await);
    world.remove(&body);
    assert!(world.compare_union(&q, "one creation time again").await);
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
                        "order": {"timestamp": order}, "parent": parent
                    });
                    assert!(world.compare(&query(q.clone()), &q.to_string()).await);
                }
            }
        }
    }
}

/// A cursor query goes to SPARQL: the index pages by offset only, so it would
/// give the first page again and drop the cursor.
#[tokio::test]
async fn a_cursor_query_goes_to_sparql() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    assert!(
        world
            .compare(&query(json!({"limit": 2})), "no cursor")
            .await
    );
    let first = query(json!({"limit": 2, "after": ""}));
    assert!(!world.compare(&first, "first page").await);
    let after = world.run_plain(&first).await.next_cursor.unwrap();
    let second = query(json!({"limit": 2, "after": after}));
    assert!(!world.compare(&second, "second page").await);
}

/// A member whose flag time is not in the executor's form makes the class go
/// to SPARQL, which then gives what it always gave.
#[tokio::test]
async fn a_time_not_in_the_executor_form_goes_to_sparql() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    let q = query(json!({"limit": 3}));
    assert!(world.compare(&q, "canonical").await);
    let mut odd = flag_link(&s, "si://m/odd", T0 + 10);
    // A time with microseconds: the signature covers the milliseconds, so it still
    // verifies, and the form is not canonical.
    odd.timestamp = odd.timestamp.replace(".010Z", ".010123Z");
    assert!(odd.compute_proof_valid(), "the timestamp still verifies");
    world.add(&odd);
    assert!(!world.compare(&q, "noncanonical").await);
    // The query logged the class once: a later one does not log it again.
    assert!(!world
        .indexed
        .scope_index_first_noncanonical(world.message_class()));
    world.remove(&odd);
    assert!(world.compare(&q, "canonical again").await);
}

/// A shape of class `Message` with the properties `properties` (JSON members).
fn shape_of(properties: &str) -> ModelShape {
    let json =
        format!(r#"{{"className":"Message","properties":{{{properties}}},"relations":{{}}}}"#);
    parse_shape_from_json(&json, "Message").unwrap()
}

/// The index is read only when the store holds this class's type rule, and
/// only for a shape that takes the creation time from the rule's probe.
#[tokio::test]
async fn only_a_class_with_a_type_rule_is_read() {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    let q = query(json!({"limit": 3}));
    // Rules without this class: SPARQL has no member of it either.
    world.rules_without_message();
    assert!(!world.compare(&q, "no rule").await);
    world.index();
    assert!(world.compare(&q, "rule installed").await);
    world.rules_without_message();
    assert!(!world.compare(&q, "rule removed").await);
    world.index();
    assert!(world.compare(&q, "rule installed again").await);

    // A shape of the class with another required property. The class triple selects the
    // members for it too, so the index and SPARQL still give one answer.
    let stricter = shape_of(&format!(
        r#""type":{{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{MESSAGE}"}},
           "body":{{"predicate":"si://body","required":true}}"#
    ));
    let run = |store| execute_model_query(store, &stricter, &q, &world.resolver);
    let fast = run(&world.indexed).await.unwrap();
    INDEX_OFF.with(|off| off.set(true));
    let slow = run(&world.plain).await.unwrap();
    INDEX_OFF.with(|off| off.set(false));
    assert_eq!(ids(&fast), ids(&slow), "a stricter shape");

    // A shape whose creation time comes from another predicate than the rule's.
    let other_probe = shape_of(&format!(
        r#""seen":{{"predicate":"si://seen","required":true,"flag":true,"initial":"{MESSAGE}"}},
           "type":{{"predicate":"{TYPE}","required":true,"flag":true,"initial":"{MESSAGE}"}}"#
    ));
    let before = pages_served();
    execute_model_query(&world.indexed, &other_probe, &q, &world.resolver)
        .await
        .unwrap();
    assert_eq!(pages_served(), before, "another probe goes to SPARQL");
}

fn median(mut samples: Vec<std::time::Duration>) -> std::time::Duration {
    samples.sort();
    samples[samples.len() / 2]
}

/// Time `query` on `store`: 2 warm-up runs, then the median of 7.
async fn time_query(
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

/// Write the links of `members` messages and as many notes into `world.indexed`,
/// in diffs of 5,000 links, and say how long it took. Two messages share most
/// milliseconds; every fifth message is by `other`.
fn write_bench_links(
    world: &World,
    members: u64,
    s: &TestSigner,
    other: &TestSigner,
) -> std::time::Duration {
    let ch = &world.channels[0];
    let start = std::time::Instant::now();
    let mut batch = Vec::new();
    for i in 0..members {
        let id = format!("si://m/{i:06}");
        let t = T0 + i / 2;
        let author = if i % 5 == 0 { other } else { s };
        batch.push(flag_link(author, &id, t));
        batch.push(channel_link(s, ch, &id, t));
        batch.push(signed(
            s,
            &id,
            "si://body",
            &format!("literal:string:{i}"),
            t,
        ));
        // The background: a note per message, with a body.
        let note = format!("si://n/{i:06}");
        batch.push(signed(s, &note, TYPE, "si://Note", t));
        batch.push(signed(
            s,
            &note,
            "si://body",
            &format!("literal:string:n{i}"),
            t,
        ));
        if batch.len() >= 5_000 {
            world.indexed.apply_diff(&[], &batch, false).unwrap();
            batch.clear();
        }
    }
    world.indexed.apply_diff(&[], &batch, false).unwrap();
    start.elapsed()
}

/// The resident memory of this process in kB, from `/proc/self/status`.
fn resident_kb() -> u64 {
    std::fs::read_to_string("/proc/self/status")
        .unwrap()
        .lines()
        .find_map(|l| l.strip_prefix("VmRSS:"))
        .and_then(|v| v.trim().trim_end_matches("kB").trim().parse().ok())
        .expect("VmRSS")
}

/// `BENCH_MEMBERS` messages (100,000 when it is not set) under one channel,
/// beside as many instances of another class, in a RocksDB store. After the first build of
/// the indexes, the same query runs on the SPARQL path (ordered index off) and on the index
/// path: the whole query, and the id phase alone. `BENCH_QUERY`
/// picks the query: `parent` (the newest 20 under the channel, the default),
/// `class` (the newest 20 of the class) or `offset` (20 under the channel at
/// offset 500).
///
/// `BENCH_MEMBERS=1000000 BENCH_QUERY=parent cargo test --release --lib index_path_tests::bench -- --ignored --nocapture --test-threads=1`
#[tokio::test]
#[ignore]
async fn bench_newest_20_of_100k_under_one_parent() {
    let members: u64 = std::env::var("BENCH_MEMBERS")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(100_000);
    let dir = tempfile::tempdir().unwrap();
    let store_dir = dir.path().join("store");
    let store = SparqlStore::new(Some(store_dir.to_str().unwrap())).unwrap();
    // Only `indexed` holds the links: it is timed before and after its
    // index is built.
    let world = World::with_stores(store, SparqlStore::new(None).unwrap());
    let s = TestSigner::generate();
    let other = TestSigner::generate();
    let ch = world.channels[0].clone();
    let written = write_bench_links(&world, members, &s, &other);
    eprintln!("wrote {} links in {written:?}", members * 5);
    world.indexed.flush().unwrap();
    let disk_before = crate::perspectives::memory_diagnostics::dir_size(&store_dir);
    let rss_before = resident_kb();
    eprintln!("disk without the index: {} MiB", disk_before >> 20);

    let (name, q, offset) = match std::env::var("BENCH_QUERY").as_deref() {
        Ok("class") => (
            "newest 20 of the class",
            json!({"limit": 20, "order": {"timestamp": "DESC"}}),
            0,
        ),
        Ok("offset") => (
            "20 under the channel at offset 500",
            json!({"limit": 20, "offset": 500, "order": {"timestamp": "DESC"}, "parent": {"id": ch, "predicate": IN_CHANNEL}}),
            500,
        ),
        _ => (
            "newest 20 under the channel",
            json!({"limit": 20, "order": {"timestamp": "DESC"}, "parent": {"id": ch, "predicate": IN_CHANNEL}}),
            0,
        ),
    };
    let mut q = query(q);
    // The total is asserted below, and comes only when asked for.
    q.count = Some(true);
    let store = &world.indexed;

    let start = std::time::Instant::now();
    world.index();
    eprintln!(
        "first build of the type and class index: {:?}",
        start.elapsed()
    );
    world.indexed.flush().unwrap();
    let disk_after = crate::perspectives::memory_diagnostics::dir_size(&store_dir);
    eprintln!(
        "disk with the indexes: {} MiB (+{} MiB); resident memory {} MiB -> {} MiB",
        disk_after >> 20,
        disk_after.saturating_sub(disk_before) >> 20,
        rss_before >> 10,
        resident_kb() >> 10
    );

    // The SPARQL path: the same store, with the type index and without the ordered index.
    let before = store.queries_run().len();
    INDEX_OFF.with(|off| off.set(true));
    let (slow, slow_result) = time_query(&world, store, &q).await;
    INDEX_OFF.with(|off| off.set(false));
    let id_sparql = store.queries_run()[before..]
        .iter()
        .rev()
        .find(|q| q.contains("MIN(?_first_ts_v)"))
        .cloned()
        .expect("the SPARQL path ran its id phase");
    let mut samples = Vec::new();
    for n in 0..9 {
        let start = std::time::Instant::now();
        store.query(&EvalStop::none(), &id_sparql).unwrap();
        if n >= 2 {
            samples.push(start.elapsed());
        }
    }
    let slow_ids = median(samples);

    let class_scope = Scope::Class {
        class: class_key(ALL_GRAPH, &world.shape.target_class),
    };
    let mut samples = Vec::new();
    for _ in 0..9 {
        let start = std::time::Instant::now();
        let n = store.scope_reader().count(&class_scope).unwrap();
        samples.push(start.elapsed());
        assert_eq!(n, members as i64);
    }
    eprintln!("count of the class from the index: {:?}", median(samples));

    let before = pages_served();
    let (fast, fast_result) = time_query(&world, store, &q).await;
    assert_eq!(pages_served() - before, 9, "every run took the index path");
    assert_eq!(fast_result.instances, slow_result.instances);
    assert_eq!(fast_result.total_count, slow_result.total_count);
    assert_eq!(fast_result.total_count, Some(members as usize));
    let pagination = SparqlPagination {
        sort_key: SortKey::Timestamp,
        direction: OrderDirection::DESC,
        offset: Some(offset),
        limit: Some(20),
        keyset: None,
        per_anchor: None,
    };
    let mut samples = Vec::new();
    for n in 0..9 {
        let start = std::time::Instant::now();
        let page = index_page(&EvalStop::none(), store, &world.shape, &q, &pagination)
            .unwrap()
            .expect("the index answers");
        if n >= 2 {
            samples.push(start.elapsed());
        }
        assert_eq!(page.ids.len(), 20);
    }
    let fast_ids = median(samples);
    let ratio = |a: std::time::Duration, b: std::time::Duration| a.as_secs_f64() / b.as_secs_f64();
    eprintln!(
        "{name} (medians of 7 after 2 warm-ups):\n  whole query: SPARQL path {slow:?}, index path {fast:?} ({:.0}x)\n  id phase:    SPARQL {slow_ids:?}, index {fast_ids:?} ({:.0}x)",
        ratio(slow, fast),
        ratio(slow_ids, fast_ids)
    );
}

/// Pages of one class and of an abstract class over `BENCH_MEMBERS` messages and
/// as many notes (100,000 of each when it is not set), in a compacted RocksDB store: each
/// query once on the SPARQL path (ordered index off), then on the index path (median of 7).
/// The last queries have the `where` forms a waker sends: a `contains` that
/// many records match, the same by authors other than one, an `OR` of two of those,
/// and one that too few records match for the scan of the index (it goes back to
/// SPARQL).
///
/// `BENCH_MEMBERS=100000 cargo test --release --lib index_path_tests::bench_newest_20_of_an_abstract -- --ignored --nocapture --test-threads=1`
#[tokio::test]
#[ignore]
async fn bench_newest_20_of_an_abstract_class() {
    let members: u64 = std::env::var("BENCH_MEMBERS")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(100_000);
    let dir = tempfile::tempdir().unwrap();
    let store = SparqlStore::new(Some(dir.path().join("store").to_str().unwrap())).unwrap();
    let world = World::with_stores(store, SparqlStore::new(None).unwrap());
    let s = TestSigner::generate();
    let other = TestSigner::generate();
    let written = write_bench_links(&world, members, &s, &other);
    eprintln!("wrote {} links in {written:?}", members * 5);

    let newest = query(json!({"limit": 20, "order": {"timestamp": "DESC"}}));
    let counted = query(json!({"limit": 20, "order": {"timestamp": "DESC"}, "count": true}));
    let offset = query(json!({"limit": 20, "offset": 500, "order": {"timestamp": "DESC"}}));
    let filtered = |filter: Value| {
        query(json!({"limit": 50, "order": {"timestamp": "DESC"}, "where": filter}))
    };
    let by_others = |term: &str| json!({"body": {"contains": term, "author": {"not": other.did}}});
    let contains = filtered(json!({"body": {"contains": "99"}}));
    let waker = filtered(by_others("99"));
    let waker_or = filtered(json!({"OR": [by_others("99"), by_others("98")]}));
    let rare = filtered(by_others("99999"));
    let queries = [
        ("newest 20", &newest),
        ("newest 20 and count", &counted),
        ("20 at offset 500", &offset),
        ("newest 50 where body contains", &contains),
        ("newest 50 where body contains, by others", &waker),
        ("newest 50 where OR of two, by others", &waker_or),
        ("where a rare body contains, by others", &rare),
    ];
    let start = std::time::Instant::now();
    world.index();
    eprintln!(
        "first build of the type and class index: {:?}",
        start.elapsed()
    );
    world.indexed.raw_store().optimize().unwrap();

    // The same `where` forms on one class (`Message`), which is what the waker reads.
    for (name, q) in &queries {
        INDEX_OFF.with(|off| off.set(true));
        let start = std::time::Instant::now();
        let slow = world.run(&world.indexed, q).await;
        let slow_took = start.elapsed();
        INDEX_OFF.with(|off| off.set(false));
        let before = pages_served();
        let (took, result) = time_query(&world, &world.indexed, q).await;
        let used_index = pages_served() > before;
        eprintln!(
            "class, {name}: SPARQL path {slow_took:?}, with the index {took:?} (index path: {used_index})"
        );
        assert_eq!(ids(&result), ids(&slow), "{name}");
        assert_eq!(result.total_count, slow.total_count, "{name}");
    }

    // The union of the abstract class, without the `author` forms: a union refuses a nested
    // `author` unless each of its classes stores the property as a link.
    for (name, q) in &queries[..4] {
        INDEX_OFF.with(|off| off.set(true));
        let start = std::time::Instant::now();
        let slow = world.run_union(&world.indexed, q).await;
        let slow_took = start.elapsed();
        INDEX_OFF.with(|off| off.set(false));
        let before = pages_served();
        let (took, result) = time_union(&world, q, 7).await;
        let used_index = pages_served() > before;
        eprintln!(
            "union, {name}: SPARQL path {slow_took:?}, with the index {took:?} (index path: {used_index})"
        );
        if q.where_clause.is_none() {
            assert!(used_index, "{name}");
        }
        assert_eq!(ids(&result), ids(&slow), "{name}");
        assert_eq!(result.total_count, slow.total_count, "{name}");
    }
}

/// The median of `runs` union queries on the indexed store, after one warm-up.
async fn time_union(
    world: &World,
    query: &ModelQueryInput,
    runs: usize,
) -> (std::time::Duration, ModelQueryResult) {
    world.run_union(&world.indexed, query).await;
    let mut samples = Vec::new();
    let mut last = None;
    for _ in 0..runs {
        let start = std::time::Instant::now();
        let result = world.run_union(&world.indexed, query).await;
        samples.push(start.elapsed());
        last = Some(result);
    }
    (median(samples), last.expect("at least one run"))
}

/// `BENCH_MEMBERS` messages (1,000,000 when it is not set) and as many notes, written with
/// the type rules installed, so the indexes come from the write path alone. Times the
/// writes, gives the compacted disk size, then times the queries on the index path: the
/// newest 20 of the class and under the channel, 20 at offset 500, the count, the newest 20
/// of the abstract class over both classes, and the scan for the newest 20 of authors other
/// than one. `BENCH_NO_RULES=1` writes without the indexes and stops after the disk size.
///
/// `BENCH_MEMBERS=1000000 cargo test --release --lib index_path_tests::bench_index_only -- --ignored --nocapture --test-threads=1`
#[tokio::test]
#[ignore]
async fn bench_index_only_at_scale() {
    let members: u64 = std::env::var("BENCH_MEMBERS")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(1_000_000);
    let dir = tempfile::tempdir().unwrap();
    let store_dir = dir.path().join("store");
    let store = SparqlStore::new(Some(store_dir.to_str().unwrap())).unwrap();
    let world = World::with_stores(store, SparqlStore::new(None).unwrap());
    let without_rules = std::env::var("BENCH_NO_RULES").is_ok();
    if !without_rules {
        world.index();
    }
    let s = TestSigner::generate();
    let other = TestSigner::generate();
    let ch = world.channels[0].clone();
    let rss_before = resident_kb();
    let written = write_bench_links(&world, members, &s, &other);
    let links = members * 5;
    let indexes = if without_rules {
        "without the indexes"
    } else {
        "with both indexes"
    };
    eprintln!(
        "wrote {links} links {indexes} in {written:?} ({:.1} us per link)",
        written.as_secs_f64() * 1e6 / links as f64
    );
    // The disk size depends on how far RocksDB has compacted, and the directory also holds
    // files that wait for removal: compact, then measure a checkpoint (the live files only).
    world.indexed.flush().unwrap();
    world.indexed.raw_store().optimize().unwrap();
    let checkpoint = dir.path().join("checkpoint");
    world.indexed.backup(&checkpoint).unwrap();
    eprintln!(
        "disk {} MiB; resident memory {} MiB -> {} MiB",
        crate::perspectives::memory_diagnostics::dir_size(&checkpoint) >> 20,
        rss_before >> 10,
        resident_kb() >> 10
    );
    if without_rules {
        return;
    }
    let class_scope = Scope::Class {
        class: class_key(ALL_GRAPH, &world.shape.target_class),
    };
    let mut samples = Vec::new();
    for _ in 0..9 {
        let start = std::time::Instant::now();
        let n = world.indexed.scope_reader().count(&class_scope).unwrap();
        samples.push(start.elapsed());
        assert_eq!(n, members as i64);
    }
    eprintln!("count of the class from the index: {:?}", median(samples));
    let order = json!({"timestamp": "DESC"});
    for (name, q) in [
        (
            "newest 20 of the class",
            json!({"limit": 20, "order": order}),
        ),
        (
            "newest 20 under the channel",
            json!({"limit": 20, "order": order, "parent": {"id": ch, "predicate": IN_CHANNEL}}),
        ),
        (
            "20 under the channel at offset 500",
            json!({"limit": 20, "offset": 500, "order": order, "parent": {"id": ch, "predicate": IN_CHANNEL}}),
        ),
    ] {
        let mut q = query(q);
        q.count = Some(true);
        let before = pages_served();
        let (whole, result) = time_query(&world, &world.indexed, &q).await;
        assert_eq!(pages_served() - before, 9, "every run took the index path");
        assert_eq!(result.total_count, Some(members as usize));
        eprintln!("{name}: whole query {whole:?} (with the count)");
    }
    // The abstract class holds the messages and the notes.
    let mut q = query(json!({"limit": 20, "order": {"timestamp": "DESC"}}));
    q.count = Some(true);
    let before = pages_served();
    let (whole, result) = time_union(&world, &q, 7).await;
    assert_eq!(pages_served() - before, 8, "every run took the index path");
    assert_eq!(result.total_count, Some(2 * members as usize));
    eprintln!("newest 20 of the abstract class: whole query {whole:?} (with the count)");
    let me = other.did.clone();
    let mut samples = Vec::new();
    let mut found = Vec::new();
    for _ in 0..5 {
        let start = std::time::Instant::now();
        found.clear();
        let mut after = None;
        while found.len() < 20 {
            let page = world
                .indexed
                .scope_reader()
                .page(&class_scope, after, 50)
                .unwrap();
            for (member, _) in &page.members {
                let author = world
                    .indexed
                    .query(
                        &EvalStop::none(),
                        &format!(
                            "SELECT ?a WHERE {{ ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( <{member}> <{TYPE}> <{MESSAGE}> )>> . ?r <ad4m://ontology/author> ?a }} LIMIT 1"
                        ),
                    )
                    .unwrap();
                if !author.contains(&me) && found.len() < 20 {
                    found.push(member.clone());
                }
            }
            if page.members.is_empty() {
                break;
            }
            after = page.after;
        }
        samples.push(start.elapsed());
    }
    eprintln!(
        "newest 20 of authors other than one: index scan with an author lookup per member {:?} ({} ids)",
        median(samples),
        found.len()
    );
}

/// A world of `n` messages, `Message` indexed and ready, and a pagination of
/// the newest first.
fn small_world(n: u64) -> World {
    let world = World::empty();
    let s = TestSigner::generate();
    for i in 0..n {
        world.add(&flag_link(&s, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    world
}

fn newest_first(offset: usize, limit: usize) -> SparqlPagination {
    SparqlPagination {
        sort_key: SortKey::Timestamp,
        direction: OrderDirection::DESC,
        offset: Some(offset),
        limit: Some(limit),
        keyset: None,
        per_anchor: None,
    }
}

/// A limit as large as `usize` allows neither overflows the window nor
/// reserves memory for it: the index reads what the scope holds, and a
/// window past `usize::MAX` goes to SPARQL.
#[test]
fn a_huge_limit_reads_what_the_scope_holds() {
    let world = small_world(5);
    let q = query(json!({}));
    let page = index_page(
        &EvalStop::none(),
        &world.indexed,
        &world.shape,
        &q,
        &newest_first(0, usize::MAX),
    )
    .unwrap()
    .expect("the index answers");
    assert_eq!(
        page.ids,
        (0..5)
            .rev()
            .map(|i| format!("si://m/{i}"))
            .collect::<Vec<_>>()
    );
    assert_eq!(page.total, Some(5));
    let page = index_page(
        &EvalStop::none(),
        &world.indexed,
        &world.shape,
        &q,
        &newest_first(2, usize::MAX),
    )
    .unwrap();
    assert_eq!(page, None, "offset + limit does not fit: SPARQL answers");
}

/// A query whose stop fired (cancelled, or past its deadline) fails on the
/// index path as on the SPARQL path, also for a class scope that needs no
/// SPARQL read.
#[test]
fn a_stopped_query_fails_on_the_index_path() {
    let world = small_world(3);
    let err = index_page(
        &EvalStop::cancelled(),
        &world.indexed,
        &world.shape,
        &query(json!({})),
        &newest_first(0, 2),
    )
    .expect_err("a stopped query fails");
    assert!(err.to_string().contains("query cancelled"), "{err}");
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

/// The type rules of `shape_with_flag(flag)` alone.
fn rules_with_flag(flag: &str) -> crate::perspectives::sparql_store::type_index::TypeRules {
    rules_of(&[&shape_with_flag(flag)])
}

/// A flag whose time is outside the executor's form, committed while the
/// page's entries and count were read, is caught by the guard after them:
/// the class goes to SPARQL, whose string order the page could not match.
#[test]
fn a_noncanonical_time_committed_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    let s = TestSigner::generate();
    let mut odd = flag_link(&s, "si://m/odd", T0 + 10);
    odd.timestamp = odd.timestamp.replace(".010Z", ".01Z");
    assert!(odd.compute_proof_valid(), "the timestamp still verifies");
    AFTER_READS.with(|h| {
        *h.borrow_mut() = Some(Box::new(move |store: &SparqlStore| {
            store.add_link(&odd).unwrap();
        }));
    });
    let page = index_page(
        &EvalStop::none(),
        &world.indexed,
        &world.shape,
        &query(json!({})),
        &newest_first(0, 3),
    )
    .unwrap();
    assert_eq!(page, None);
}

/// A flag outside the executor's form that is written and removed again
/// while the page's entries and count were read leaves the noncanonical
/// count at zero, but the reads may hold it: any write during the reads
/// sends the query to SPARQL.
#[test]
fn a_noncanonical_time_written_and_removed_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    let s = TestSigner::generate();
    let mut odd = flag_link(&s, "si://m/odd", T0 + 10);
    odd.timestamp = odd.timestamp.replace(".010Z", ".01Z");
    assert!(odd.compute_proof_valid(), "the timestamp still verifies");
    AFTER_READS.with(|h| {
        *h.borrow_mut() = Some(Box::new(move |store: &SparqlStore| {
            store.add_link(&odd).unwrap();
            store.remove_link(&odd).unwrap();
            assert_eq!(
                store
                    .scope_reader()
                    .noncanonical(ClassId::of(&class_key(ALL_GRAPH, "Message")))
                    .unwrap(),
                0
            );
        }));
    });
    let page = index_page(
        &EvalStop::none(),
        &world.indexed,
        &world.shape,
        &query(json!({})),
        &newest_first(0, 3),
    )
    .unwrap();
    assert_eq!(page, None);
}

/// Other type rules installed while the page's entries and count were read
/// are caught by the guard after them: what was read can hold the other
/// rules' members, so the query goes to SPARQL.
#[test]
fn a_new_rule_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    AFTER_READS.with(|h| {
        *h.borrow_mut() = Some(Box::new(|store: &SparqlStore| {
            store.set_type_rules(rules_with_flag("si://Other")).unwrap();
        }));
    });
    let page = index_page(
        &EvalStop::none(),
        &world.indexed,
        &world.shape,
        &query(json!({})),
        &newest_first(0, 3),
    )
    .unwrap();
    assert_eq!(page, None);
}

/// The class's rule replaced and then installed again while the page's
/// entries and count were read: the rule is the same at the end, but the
/// reads may hold the other rule's entries, so the query goes to SPARQL.
#[test]
fn a_rule_replaced_and_restored_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    let same = rules_of(&[&world.shape, &channel_shape()]);
    AFTER_READS.with(|h| {
        *h.borrow_mut() = Some(Box::new(move |store: &SparqlStore| {
            store.set_type_rules(rules_with_flag("si://Other")).unwrap();
            store.set_type_rules(same).unwrap();
        }));
    });
    let page = index_page(
        &EvalStop::none(),
        &world.indexed,
        &world.shape,
        &query(json!({})),
        &newest_first(0, 3),
    )
    .unwrap();
    assert_eq!(page, None);
}

/// A clear that raised the write generation but had not emptied the index
/// when the page read it, and that ended before the last check: the reads
/// hold entries of links the store no longer has, so the query goes to
/// SPARQL.
#[test]
fn a_clear_that_ends_during_the_reads_goes_to_sparql() {
    let world = small_world(5);
    BEFORE_READS.with(|h| {
        *h.borrow_mut() = Some(Box::new(|store: &SparqlStore| {
            store.begin_clear_for_test().unwrap();
        }));
    });
    AFTER_READS.with(|h| {
        *h.borrow_mut() = Some(Box::new(|store: &SparqlStore| {
            store.finish_clear().unwrap();
        }));
    });
    let page = index_page(
        &EvalStop::none(),
        &world.indexed,
        &world.shape,
        &query(json!({})),
        &newest_first(0, 3),
    )
    .unwrap();
    assert_eq!(page, None);
}

/// The hydration read of a page must not join `VALUES ?source` with
/// `VALUES ?predicate`: Oxigraph then scans every triple of the store, so the
/// read of 50 instances grew with the perspective (about 0.8 s at 800 000
/// links, 10 s at 8 million). The predicates are a `FILTER` after the pattern
/// then, which the planner answers by one lookup per `?source`.
#[tokio::test]
async fn the_hydration_of_a_page_does_not_join_two_values_blocks() {
    let world = World::random(7, 60);
    let before = world.indexed.queries_run().len();
    let q = query(json!({"limit": 10, "order": {"timestamp": "DESC"}}));
    let used = world.compare(&q, "newest 10").await;
    assert!(used, "the index gave the page");
    let ran = world.indexed.queries_run()[before..].to_vec();
    let hydrations: Vec<&String> = ran
        .iter()
        .filter(|s| s.contains("VALUES ?source") && s.contains("ad4m://ontology/author"))
        .collect();
    assert!(!hydrations.is_empty(), "the page was hydrated: {ran:?}");
    for sparql in hydrations {
        assert!(
            !sparql.contains("VALUES ?predicate"),
            "two VALUES blocks make the planner scan the store:\n{sparql}"
        );
        assert!(
            sparql.contains("FILTER(?predicate IN ("),
            "the predicates filter the links of the bound sources:\n{sparql}"
        );
    }
}
