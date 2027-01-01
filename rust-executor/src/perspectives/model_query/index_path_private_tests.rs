//! The id phase from the scope index for a reader whose private store holds
//! members of the class, or links out of the parent, and for a read that
//! includes the unadmitted links: the page and the total equal those of the
//! SPARQL id phase over the reader's dataset (the shared store and the
//! reader's private store, with or without their unadmitted links), and the
//! index gives the page.

use rand::rngs::StdRng;
use rand::seq::SliceRandom;
use rand::{Rng, SeedableRng};
use serde_json::json;

use super::containment::HAS_CHILD;
use super::index_path::{index_page, unindexed_nodes, MAX_UNINDEXED_NODES};
use super::index_path_tests::{
    ids, median, newest_first, pages_served, query, random_query, time_query, World, CHANNEL,
};
use crate::agent::signatures::TestSigner;
use crate::perspectives::scope_index::test_support::{
    channel_link, flag_link, forged, signed, IN_CHANNEL, MESSAGE, T0, TYPE,
};
use crate::perspectives::scope_index::writer::ClassRule;
use crate::perspectives::scope_index::Scope;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::types::{LinkExpression, LinkStatus};

/// The reader whose private store the tests fill.
const READER: &str = "did:key:reader";
/// Another agent with a private store of its own.
const OTHER: &str = "did:key:other";

/// `link`, stated `Local`.
fn local(mut link: LinkExpression) -> LinkExpression {
    link.status = Some(LinkStatus::Local);
    link
}

/// Write `links` as `Local` into `viewer`'s private store, in both stores.
fn add_local(world: &World, viewer: &str, links: &[LinkExpression]) {
    let links: Vec<LinkExpression> = links.iter().cloned().map(local).collect();
    for store in [&world.indexed, &world.plain] {
        store
            .view_for(viewer)
            .apply_diff(&[], &links, true)
            .unwrap();
    }
}

/// A channel of shared messages, `Message` indexed, and private links of
/// [`READER`] and [`OTHER`] that change the channel's pages:
///
/// - private messages (flag and both parent edges `Local`) newer than every
///   shared one, older than every shared one, and in a millisecond a shared
///   message has (so the IRI breaks the tie);
/// - a private message with no parent edge (a member of the class only);
/// - a private flag on a shared member, earlier than its shared flag (it
///   moves the member) and on another, later (it does not);
/// - private parent edges to a shared member outside the channel, to a
///   shared member already in it, and to a node that is not a message;
/// - [`OTHER`]'s private messages, newest of all.
fn mount_world() -> World {
    let world = World::empty();
    let author = TestSigner::generate();
    let ch = world.channels[0].clone();
    world.add(&signed(&author, &ch, TYPE, CHANNEL, T0));
    for i in 0..40u64 {
        let id = format!("si://m/s{i:02}");
        // Two shared messages in each millisecond.
        let t = T0 + 10 + 2 * (i / 2);
        world.add(&flag_link(&author, &id, t));
        world.add(&channel_link(&author, &ch, &id, t));
        world.add(&signed(&author, &ch, HAS_CHILD, &id, t));
    }
    world.add(&flag_link(&author, "si://m/loose", T0 + 30));
    world.add(&signed(
        &author,
        "si://n/x",
        "si://body",
        "literal:string:x",
        T0,
    ));
    // Built before the private links: the index never sees them.
    world.index();

    let message = |id: &str, t: u64| {
        vec![
            flag_link(&author, id, t),
            channel_link(&author, &ch, id, t),
            signed(&author, &ch, HAS_CHILD, id, t),
        ]
    };
    let mut private = Vec::new();
    for (j, t) in [100, 101, 101, 140, 1, 2, 3, 12, 12, 30, 48]
        .iter()
        .enumerate()
    {
        private.extend(message(&format!("si://m/p{j:02}"), T0 + t));
    }
    private.push(flag_link(&author, "si://m/ponly", T0 + 95));
    private.push(flag_link(&author, "si://m/s05", T0 + 1));
    private.push(flag_link(&author, "si://m/s30", T0 + 500));
    private.push(channel_link(&author, &ch, "si://m/loose", T0 + 60));
    private.push(signed(&author, &ch, HAS_CHILD, "si://m/loose", T0 + 60));
    private.push(channel_link(&author, &ch, "si://m/s10", T0 + 60));
    private.push(channel_link(&author, &ch, "si://n/x", T0 + 60));
    private.push(signed(&author, &ch, HAS_CHILD, "si://n/x", T0 + 60));
    add_local(&world, READER, &private);

    let mut other = Vec::new();
    for j in 0..3 {
        other.extend(message(&format!("si://m/o{j}"), T0 + 900 + j));
    }
    add_local(&world, OTHER, &other);
    world
}

/// The parent forms the index serves, for the world's first channel.
fn parents(world: &World) -> Vec<(serde_json::Value, bool)> {
    let ch = &world.channels[0];
    vec![
        (json!(null), false),
        (json!({"id": ch, "predicate": IN_CHANNEL}), false),
        (
            json!({"model": "Channel", "id": ch, "field": IN_CHANNEL}),
            false,
        ),
        (json!({ "id": ch }), false),
        // Over `has_child` and the channel's messages.
        (json!({ "id": ch }), true),
    ]
}

/// Every window, order and parent form, read as [`READER`], as [`OTHER`] and
/// with no viewer: the index gives each page, and it equals the SPARQL
/// path's page over that reader's dataset, total included.
#[tokio::test]
async fn private_members_are_placed_on_the_index_page() {
    let world = mount_world();
    for (parent, edges) in parents(&world) {
        for order in ["DESC", "ASC"] {
            for offset in [0, 1, 3, 10, 30, 55] {
                for limit in [1, 4, 20, 100] {
                    let q = json!({
                        "offset": offset, "limit": limit, "count": true,
                        "order": {"timestamp": order}, "parent": parent,
                    });
                    let mut input = query(q.clone());
                    if edges {
                        input.containment = Some(world.edges.clone());
                    }
                    for viewer in [Some(READER), Some(OTHER), None] {
                        let what = format!("{viewer:?}, edges {edges}: {q}");
                        assert!(
                            world.compare_as(viewer, &input, &what).await,
                            "{what}: the index gives the page"
                        );
                    }
                }
            }
        }
    }
}

/// The pages above are the reader's own: its private members are on them,
/// in their places, and another agent's are not.
#[tokio::test]
async fn the_page_holds_the_readers_private_members_only() {
    let world = mount_world();
    let ch = world.channels[0].clone();
    let page = |viewer: &'static str, q: serde_json::Value| {
        let world = &world;
        async move {
            let store = world.indexed.view_for(viewer);
            let before = pages_served();
            let result = world.run(&store, &query(q)).await;
            assert_eq!(pages_served(), before + 1, "the index gave the page");
            result
        }
    };
    let class = page(
        READER,
        json!({"limit": 5, "count": true, "order": {"timestamp": "DESC"}}),
    )
    .await;
    assert_eq!(
        ids(&class),
        [
            "si://m/p03",
            "si://m/p01",
            "si://m/p02",
            "si://m/p00",
            "si://m/ponly"
        ]
        .map(String::from)
        .to_vec(),
        "the newest of the class: private members, a tie broken by the IRI"
    );
    let s30 = page(
        READER,
        json!({"limit": 1, "order": {"timestamp": "DESC"}, "parent": {"id": ch, "predicate": IN_CHANNEL}, "offset": 13}),
    )
    .await;
    assert_eq!(
        ids(&s30),
        ["si://m/s30"].map(String::from).to_vec(),
        "a later private flag does not move a shared member"
    );
    // 40 shared in the channel, loose, ponly; 11 private messages.
    assert_eq!(class.total_count, Some(53));
    let oldest = page(
        READER,
        json!({"limit": 6, "order": {"timestamp": "ASC"}, "parent": {"id": ch, "predicate": IN_CHANNEL}}),
    )
    .await;
    assert_eq!(
        ids(&oldest),
        [
            "si://m/p04",
            "si://m/s05",
            "si://m/p05",
            "si://m/p06",
            "si://m/s00",
            "si://m/s01"
        ]
        .map(String::from)
        .to_vec(),
        "an earlier private flag moves a shared member"
    );
    let under = page(
        READER,
        json!({"limit": 100, "count": true, "parent": {"id": ch, "predicate": IN_CHANNEL}}),
    )
    .await;
    let under_ids = ids(&under);
    assert!(under_ids.contains(&"si://m/loose".to_string()));
    assert!(!under_ids.contains(&"si://m/ponly".to_string()));
    assert!(!under_ids.contains(&"si://n/x".to_string()));
    assert!(!under_ids.iter().any(|id| id.starts_with("si://m/o")));
    // 40 shared, loose, 11 private messages.
    assert_eq!(under.total_count, Some(52));
    let other = page(OTHER, json!({"limit": 3, "order": {"timestamp": "DESC"}})).await;
    assert_eq!(
        ids(&other),
        ["si://m/o2", "si://m/o1", "si://m/o0"]
            .map(String::from)
            .to_vec()
    );
}

/// A private flag whose time is not a whole millisecond and is the member's
/// earliest goes to SPARQL, which orders by the instant. The same time on a
/// member whose earlier shared flag is its time does not.
#[tokio::test]
async fn a_noncanonical_private_time_goes_to_sparql_when_it_is_the_earliest() {
    let world = mount_world();
    let author = TestSigner::generate();
    let q = query(json!({"limit": 5, "count": true}));
    let mut later = flag_link(&author, "si://m/s20", T0 + 990);
    later.timestamp = later.timestamp.replace(".990Z", ".9905Z");
    assert!(later.compute_proof_valid(), "the timestamp still verifies");
    add_local(&world, READER, &[later]);
    assert!(
        world
            .compare_as(Some(READER), &q, "later noncanonical")
            .await,
        "the member's time is its shared flag's"
    );
    let mut odd = flag_link(&author, "si://m/odd", T0 + 990);
    odd.timestamp = odd.timestamp.replace(".990Z", ".9905Z");
    assert!(odd.compute_proof_valid(), "the timestamp still verifies");
    add_local(&world, READER, &[odd]);
    assert!(
        !world
            .compare_as(Some(READER), &q, "earliest noncanonical")
            .await
    );
    assert!(
        world.compare_as(Some(OTHER), &q, "another reader").await,
        "another reader's dataset lacks it"
    );
}

/// Random private links of `viewer` over a random world: new messages, flags
/// on shared members at random times, parent edges to shared members, a
/// `Channel` flag that makes channel 3 a holder for this reader, and forged
/// flags and parent edges (unadmitted in the private store).
async fn add_random_private(world: &World, rng: &mut StdRng, viewer: &str, n: usize) {
    let author = TestSigner::generate();
    let shared = ids(&world.run(&world.plain, &query(json!({}))).await);
    let mut links = vec![signed(&author, &world.channels[3], TYPE, CHANNEL, T0)];
    for i in 0..n {
        let t = T0 + rng.gen_range(0..200);
        let id = if rng.gen_bool(0.5) {
            format!("si://m/{viewer}-{:08x}-{i}", rng.gen::<u32>())
        } else {
            shared.choose(rng).unwrap().clone()
        };
        match rng.gen_range(0..10) {
            0 => links.push(forged(&author, &id, TYPE, MESSAGE, t)),
            1..=5 => links.push(flag_link(&author, &id, t)),
            _ => {}
        }
        for _ in 0..rng.gen_range(0..3) {
            let ch = world.channels.choose(rng).unwrap();
            let predicate = if rng.gen_bool(0.5) {
                IN_CHANNEL
            } else {
                HAS_CHILD
            };
            links.push(if rng.gen_bool(0.2) {
                forged(&author, ch, predicate, &id, t)
            } else {
                signed(&author, ch, predicate, &id, t)
            });
        }
    }
    add_local(world, viewer, &links);
}

/// The random queries of `index_path_tests` over random worlds, read by a
/// reader with random private links, by another reader with its own and with
/// no viewer, each with and without the unadmitted links (the world's forged
/// shared links and the forged private links): the index path answers the
/// queries it answers with no private links, and gives what the SPARQL path
/// gives over each reader's dataset.
#[tokio::test]
async fn the_index_path_equals_the_sparql_path_for_readers_with_private_links() {
    for (seed, members) in [(11u64, 200usize), (12, 90)] {
        let world = World::random(seed, members, None);
        let mut rng = StdRng::seed_from_u64(seed * 7);
        add_random_private(&world, &mut rng, READER, 60).await;
        add_random_private(&world, &mut rng, OTHER, 30).await;
        for n in 0..150 {
            let (input, eligible, q) = random_query(&mut rng, &world);
            for viewer in [Some(READER), Some(OTHER), None] {
                for unadmitted in [false, true] {
                    let what = format!(
                        "world {seed}, query {n}, {viewer:?}, unadmitted {unadmitted}: {q}"
                    );
                    let used_index = world
                        .compare_reading(viewer, unadmitted, &input, &what)
                        .await;
                    assert_eq!(used_index, eligible, "{what}: the index path ran");
                }
            }
        }
    }
}

/// 100,000 messages under one channel in a RocksDB store, every
/// `BENCH_LOCAL_EVERY`th (default 10) a `Local` message of the reader (its
/// flag, channel edge and body). The newest 20 under the channel (or of the
/// class with `BENCH_QUERY=class`) as that reader, on the SPARQL path and then
/// on the index path, and the SPARQL read that places the unindexed nodes.
///
/// `cargo test --release --lib index_path_private_tests::bench -- --ignored --nocapture --test-threads=1`
#[tokio::test]
#[ignore]
async fn bench_newest_20_of_100k_with_local_messages() {
    bench_local_messages(false).await;
}

/// [`bench_newest_20_of_100k_with_local_messages`] with mounted records: each
/// `Local` link has a proof that does not verify, so it is unadmitted in the
/// reader's private store, and the reads include the unadmitted links
/// (`includeUnverified`).
#[tokio::test]
#[ignore]
async fn bench_newest_20_of_100k_with_mounted_messages() {
    bench_local_messages(true).await;
}

/// The body of the two benches above: `mounted` makes every `Local` link
/// unadmitted and reads with the unadmitted links.
async fn bench_local_messages(mounted: bool) {
    const MEMBERS: u64 = 100_000;
    let every: u64 = std::env::var("BENCH_LOCAL_EVERY")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(10);
    let dir = tempfile::tempdir().unwrap();
    let store = SparqlStore::new(Some(dir.path().join("store").to_str().unwrap())).unwrap();
    let world = World::with_stores(store, SparqlStore::new(None).unwrap());
    let s = TestSigner::generate();
    let ch = world.channels[0].clone();
    let (mut shared, mut private) = (Vec::new(), Vec::new());
    for i in 0..MEMBERS {
        let id = format!("si://m/{i:06}");
        let t = T0 + i / 2;
        let links = [
            flag_link(&s, &id, t),
            channel_link(&s, &ch, &id, t),
            signed(&s, &id, "si://body", &format!("literal:string:{i}"), t),
        ];
        if i % every == 0 && mounted {
            private.extend(
                [
                    forged(&s, &id, TYPE, MESSAGE, t),
                    forged(&s, &ch, IN_CHANNEL, &id, t),
                    forged(&s, &id, "si://body", &format!("literal:string:{i}"), t),
                ]
                .into_iter()
                .map(local),
            );
        } else if i % every == 0 {
            private.extend(links.into_iter().map(local));
        } else {
            shared.extend(links);
        }
        if shared.len() >= 5_000 {
            world.indexed.apply_diff(&[], &shared, true).unwrap();
            shared.clear();
        }
        if private.len() >= 5_000 {
            world
                .indexed
                .view_for(READER)
                .apply_diff(&[], &private, true)
                .unwrap();
            private.clear();
        }
    }
    world.indexed.apply_diff(&[], &shared, true).unwrap();
    world
        .indexed
        .view_for(READER)
        .apply_diff(&[], &private, true)
        .unwrap();
    let q = match std::env::var("BENCH_QUERY").as_deref() {
        Ok("class") => json!({"limit": 20, "count": true, "order": {"timestamp": "DESC"}}),
        _ => json!({"limit": 20, "count": true, "order": {"timestamp": "DESC"},
                    "parent": {"id": ch, "predicate": IN_CHANNEL}}),
    };
    let q = query(q);
    let store = if mounted {
        world.indexed.view_for(READER).with_unadmitted()
    } else {
        world.indexed.view_for(READER)
    };
    let (slow, slow_result) = time_query(&world, &store, &q).await;
    world.index();
    let before = pages_served();
    let (fast, fast_result) = time_query(&world, &store, &q).await;
    assert_eq!(pages_served() - before, 9, "every run took the index path");
    assert_eq!(fast_result.instances, slow_result.instances);
    assert_eq!(fast_result.total_count, slow_result.total_count);
    assert_eq!(fast_result.total_count, Some(MEMBERS as usize));
    let (mut id_phase, mut placing) = (Vec::new(), Vec::new());
    for _ in 0..7 {
        let ran = store.queries_run().len();
        let start = std::time::Instant::now();
        let page = index_page(
            &EvalStop::none(),
            &store,
            &world.shape,
            &q,
            &newest_first(0, 20),
        )
        .unwrap();
        id_phase.push(start.elapsed());
        assert!(page.is_some());
        let placements: Vec<String> = store.queries_run()[ran..]
            .iter()
            .filter(|q| q.contains("VALUES ?source") && q.contains("MIN(?_first_ts_v)"))
            .cloned()
            .collect();
        assert!(!placements.is_empty(), "the unindexed nodes were placed");
        let start = std::time::Instant::now();
        for placement in &placements {
            store.query(&EvalStop::none(), placement).unwrap();
        }
        placing.push(start.elapsed());
    }
    eprintln!(
        "{} {} nodes; whole query (medians of 7): SPARQL path {slow:?}, index path {fast:?}; \
         index id phase {:?}, of which placing them {:?}",
        MEMBERS.div_ceil(every),
        if mounted { "mounted" } else { "private" },
        median(id_phase),
        median(placing)
    );
}

/// More private nodes than [`MAX_UNINDEXED_NODES`] go to SPARQL; as many as
/// that does not.
#[test]
fn more_private_nodes_than_the_bound_go_to_sparql() {
    let world = World::empty();
    let author = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&author, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    let flags: Vec<LinkExpression> = (0..MAX_UNINDEXED_NODES as u64)
        .map(|i| local(flag_link(&author, &format!("si://m/p{i}"), T0 + 10 + i)))
        .collect();
    world
        .indexed
        .view_for(READER)
        .apply_diff(&[], &flags, true)
        .unwrap();
    let page = || {
        index_page(
            &EvalStop::none(),
            &world.indexed.view_for(READER),
            &world.shape,
            &query(json!({})),
            &newest_first(0, 3),
        )
        .unwrap()
    };
    let at_bound = page().expect("the index answers at the bound");
    assert_eq!(
        at_bound.ids,
        (MAX_UNINDEXED_NODES as u64 - 3..MAX_UNINDEXED_NODES as u64)
            .rev()
            .map(|i| format!("si://m/p{i}"))
            .collect::<Vec<_>>()
    );
    assert_eq!(at_bound.total, Some(5 + MAX_UNINDEXED_NODES));
    let past = local(flag_link(&author, "si://m/past", T0));
    world.indexed.view_for(READER).add_link(&past).unwrap();
    assert_eq!(page(), None);
}

/// Under a parent, a privately flagged node counts as unindexed only when the
/// reader sees a link to it from the parent (a shared link included); the
/// class scope counts every one. A private member of another channel adds no
/// placing read to the channel's page.
#[test]
fn under_a_parent_only_the_nodes_it_links_to_are_unindexed() {
    let world = World::empty();
    let author = TestSigner::generate();
    let ch = world.channels[0].clone();
    world.add(&flag_link(&author, "si://m/shared", T0));
    world.add(&channel_link(&author, &ch, "si://m/shared", T0));
    // A legacy id that is not a valid IRI, in the channel by a shared link.
    world.add(&channel_link(&author, &ch, LEGACY, T0));
    world.index();
    let mut private: Vec<LinkExpression> = (0..50u64)
        .map(|i| flag_link(&author, &format!("si://m/elsewhere{i}"), T0 + 1 + i))
        .collect();
    private.push(flag_link(&author, "si://m/mine", T0 + 100));
    private.push(channel_link(&author, &ch, "si://m/mine", T0 + 100));
    // An earlier private flag on the shared member, which a shared link puts in the channel.
    private.push(flag_link(&author, "si://m/shared", T0 - 1));
    private.push(flag_link(&author, LEGACY, T0 + 200));
    add_local(&world, READER, &private);

    let rule = ClassRule::from_shape(&world.shape).expect("Message has a rule");
    let reader = world.indexed.view_for(READER);
    let nodes = |scopes: &[Scope]| {
        let mut nodes: Vec<String> = unindexed_nodes(&EvalStop::none(), &reader, &rule, scopes)
            .unwrap()
            .expect("within the bound")
            .into_iter()
            .collect();
        nodes.sort();
        nodes
    };
    assert_eq!(
        nodes(&[rule.under(&ch, IN_CHANNEL)]),
        [LEGACY, "si://m/mine", "si://m/shared"]
    );
    assert_eq!(nodes(&[rule.class_scope()]).len(), 53);
    assert!(nodes(&[]).is_empty(), "no scope, no member");
    // The legacy member cannot be placed with `VALUES`: the channel's page goes to SPARQL.
    let page = index_page(
        &EvalStop::none(),
        &reader,
        &world.shape,
        &query(json!({"parent": {"id": ch, "predicate": IN_CHANNEL}})),
        &newest_first(0, 3),
    )
    .unwrap();
    assert_eq!(page, None);
}

/// A legacy id that is not a valid IRI.
const LEGACY: &str = "literal://string:legacy";

/// The scan for unindexed links stops when the query stops.
#[test]
fn the_unindexed_scan_ends_when_the_query_stops() {
    let world = World::empty();
    let author = TestSigner::generate();
    world.index();
    add_local(&world, READER, &[flag_link(&author, "si://m/p", T0)]);
    let rule = ClassRule::from_shape(&world.shape).expect("Message has a rule");
    let scan = |stop: &EvalStop| {
        world.indexed.view_for(READER).unindexed_ends(
            stop,
            None,
            &rule.flag_predicate,
            Some(&rule.flag_value),
            MAX_UNINDEXED_NODES,
            &mut Default::default(),
        )
    };
    assert!(scan(&EvalStop::none()).unwrap());
    assert!(scan(&EvalStop::cancelled()).is_err());
}

/// The flag and both parent edges of message `id` at `ms`, each with a proof
/// that does not verify: a store keeps them unadmitted. As `Local` links of
/// a reader they are a mounted record.
fn unadmitted_message(author: &TestSigner, ch: &str, id: &str, ms: u64) -> Vec<LinkExpression> {
    vec![
        forged(author, id, TYPE, MESSAGE, ms),
        forged(author, ch, IN_CHANNEL, id, ms),
        forged(author, ch, HAS_CHILD, id, ms),
    ]
}

/// [`mount_world`] and links with proofs that do not verify, which change the
/// pages of a read that includes the unadmitted links:
///
/// - in the shared store: a message (`si://m/u-shared`), a flag on `s20`
///   earlier than its admitted flag, a parent edge to `out1` (a message
///   outside the channel), and a `Channel` flag on channel 1, which holds
///   `s00` to `s04` through `IN_CHANNEL` by admitted links;
/// - in [`READER`]'s private store, as `Local` links: mounted records
///   (`mount0` to `mount3`), two newer than every message but
///   [`OTHER`]'s, one in a millisecond shared messages have; a flag on `s25`
///   earlier than its admitted flag; and a parent edge to `out2`, another
///   message outside the channel;
/// - in [`OTHER`]'s private store: mounted records, newest of all.
fn unadmitted_world() -> World {
    let world = mount_world();
    let author = TestSigner::generate();
    let ch = world.channels[0].clone();
    let ch1 = world.channels[1].clone();
    for id in ["si://m/out1", "si://m/out2"] {
        world.add(&flag_link(&author, id, T0 + 70));
    }
    for i in 0..5u64 {
        let id = format!("si://m/s{i:02}");
        world.add(&channel_link(&author, &ch1, &id, T0 + 10 + 2 * (i / 2)));
    }
    for link in unadmitted_message(&author, &ch, "si://m/u-shared", T0 + 120) {
        world.add(&link);
    }
    world.add(&forged(&author, "si://m/s20", TYPE, MESSAGE, T0));
    world.add(&forged(&author, &ch, IN_CHANNEL, "si://m/out1", T0 + 70));
    world.add(&forged(&author, &ch1, TYPE, CHANNEL, T0));

    let mut private = Vec::new();
    for (j, t) in [150, 150, 20, 4].iter().enumerate() {
        private.extend(unadmitted_message(
            &author,
            &ch,
            &format!("si://m/mount{j}"),
            T0 + t,
        ));
    }
    private.push(forged(&author, "si://m/s25", TYPE, MESSAGE, T0));
    private.push(forged(&author, &ch, IN_CHANNEL, "si://m/out2", T0 + 70));
    add_local(&world, READER, &private);

    let mut other = Vec::new();
    for j in 0..3 {
        other.extend(unadmitted_message(
            &author,
            &ch,
            &format!("si://m/omount{j}"),
            T0 + 950 + j,
        ));
    }
    add_local(&world, OTHER, &other);
    world
}

/// Every window, order and parent form (channel 1's too, whose holder check
/// passes only on an unadmitted flag), read as [`READER`], as [`OTHER`] and
/// with no viewer, with and without the unadmitted links: the index gives
/// each page, and it equals the SPARQL path's page over that dataset, total
/// included.
#[tokio::test]
async fn unadmitted_members_are_placed_on_the_index_page() {
    let world = unadmitted_world();
    let ch1 = &world.channels[1];
    let mut forms = parents(&world);
    forms.push((json!({"id": ch1, "predicate": IN_CHANNEL}), false));
    forms.push((json!({ "id": ch1 }), true));
    for (parent, edges) in forms {
        for order in ["DESC", "ASC"] {
            for offset in [0, 1, 3, 10, 30, 55] {
                for limit in [1, 4, 20, 100] {
                    let q = json!({
                        "offset": offset, "limit": limit, "count": true,
                        "order": {"timestamp": order}, "parent": parent,
                    });
                    let mut input = query(q.clone());
                    if edges {
                        input.containment = Some(world.edges.clone());
                    }
                    for viewer in [Some(READER), Some(OTHER), None] {
                        for unadmitted in [false, true] {
                            let what =
                                format!("{viewer:?}, unadmitted {unadmitted}, edges {edges}: {q}");
                            assert!(
                                world
                                    .compare_reading(viewer, unadmitted, &input, &what)
                                    .await,
                                "{what}: the index gives the page"
                            );
                        }
                    }
                }
            }
        }
    }
}

/// A mounted record (a `Local` link whose proof does not verify) stays out of
/// the reader's page and count, and comes into both when the read includes
/// the unadmitted links. With them: an unadmitted flag moves a member
/// earlier, an unadmitted edge from the parent adds a member, an unadmitted
/// holder flag adds the edge's scope, and another agent's unadmitted links
/// stay out. The index gives every page.
#[tokio::test]
async fn mounted_records_come_in_with_the_unadmitted_links() {
    let world = unadmitted_world();
    let ch = world.channels[0].clone();
    let ch1 = world.channels[1].clone();
    let page = |viewer: &'static str, unadmitted: bool, q: serde_json::Value| {
        let world = &world;
        let edges = world.edges.clone();
        async move {
            let mut store = world.indexed.view_for(viewer);
            if unadmitted {
                store = store.with_unadmitted();
            }
            // `parent: { id }` reads over the world's containment edges.
            let contained = q["parent"].is_object() && q["parent"].get("predicate").is_none();
            let mut input = query(q);
            if contained {
                input.containment = Some(edges);
            }
            let before = pages_served();
            let result = world.run(&store, &input).await;
            assert_eq!(pages_served(), before + 1, "the index gave the page");
            result
        }
    };
    let newest = json!({"limit": 4, "count": true, "order": {"timestamp": "DESC"}});
    let admitted = page(READER, false, newest.clone()).await;
    assert_eq!(
        ids(&admitted),
        ["si://m/p03", "si://m/p01", "si://m/p02", "si://m/p00"]
            .map(String::from)
            .to_vec(),
        "no mounted record without the unadmitted links"
    );
    // 53 of `mount_world`, out1 and out2.
    assert_eq!(admitted.total_count, Some(55));
    let all = page(READER, true, newest).await;
    assert_eq!(
        ids(&all),
        [
            "si://m/mount0",
            "si://m/mount1",
            "si://m/p03",
            "si://m/u-shared"
        ]
        .map(String::from)
        .to_vec(),
        "the mounted records and the shared unadmitted message"
    );
    // And u-shared, mount0 to mount3.
    assert_eq!(all.total_count, Some(60));

    let under = json!({"limit": 100, "count": true, "parent": {"id": ch, "predicate": IN_CHANNEL}});
    let admitted = page(READER, false, under.clone()).await;
    assert_eq!(admitted.total_count, Some(52));
    let all = page(READER, true, under).await;
    let all_ids = ids(&all);
    for id in ["si://m/out1", "si://m/out2", "si://m/mount3"] {
        assert!(all_ids.contains(&id.to_string()), "{id} is in the channel");
        assert!(!ids(&admitted).contains(&id.to_string()));
    }
    assert!(
        !all_ids.iter().any(|id| id.starts_with("si://m/omount")),
        "another agent's mounted records stay out"
    );
    // And u-shared, mount0 to mount3, out1, out2.
    assert_eq!(all.total_count, Some(59));

    let oldest = json!({"limit": 7, "order": {"timestamp": "ASC"}, "parent": {"id": ch, "predicate": IN_CHANNEL}});
    assert_eq!(
        ids(&page(READER, true, oldest).await),
        [
            "si://m/s20",
            "si://m/s25",
            "si://m/p04",
            "si://m/s05",
            "si://m/p05",
            "si://m/p06",
            "si://m/mount3"
        ]
        .map(String::from)
        .to_vec(),
        "an unadmitted flag, shared or private, moves an admitted member earlier"
    );

    let contained = json!({"limit": 10, "count": true, "parent": { "id": ch1 }});
    let admitted = page(READER, false, contained.clone()).await;
    assert!(ids(&admitted).is_empty(), "channel 1 is no holder");
    let all = page(READER, true, contained).await;
    assert_eq!(
        ids(&all),
        (0..5)
            .map(|i| format!("si://m/s{i:02}"))
            .collect::<Vec<_>>(),
        "an unadmitted Channel flag makes channel 1 a holder"
    );

    let other = page(
        OTHER,
        true,
        json!({"limit": 3, "order": {"timestamp": "DESC"}}),
    )
    .await;
    assert_eq!(
        ids(&other),
        ["si://m/omount2", "si://m/omount1", "si://m/omount0"]
            .map(String::from)
            .to_vec()
    );
}

/// The bound counts the nodes of unadmitted shared links together with the
/// reader's private nodes, in a read that includes the unadmitted links. A
/// read of the admitted links alone does not count the unadmitted ones.
#[test]
fn the_bound_counts_shared_unadmitted_and_private_nodes() {
    let world = World::empty();
    let author = TestSigner::generate();
    for i in 0..5 {
        world.add(&flag_link(&author, &format!("si://m/{i}"), T0 + i));
    }
    world.index();
    let half = MAX_UNINDEXED_NODES as u64 / 2;
    let shared: Vec<LinkExpression> = (0..half)
        .map(|i| forged(&author, &format!("si://m/u{i}"), TYPE, MESSAGE, T0 + 10 + i))
        .collect();
    world.indexed.apply_diff(&[], &shared, true).unwrap();
    let private: Vec<LinkExpression> = (half..MAX_UNINDEXED_NODES as u64)
        .map(|i| local(flag_link(&author, &format!("si://m/p{i}"), T0 + 10 + i)))
        .collect();
    let reader = world.indexed.view_for(READER);
    reader.apply_diff(&[], &private, true).unwrap();
    let page = |store: &SparqlStore| {
        index_page(
            &EvalStop::none(),
            store,
            &world.shape,
            &query(json!({})),
            &newest_first(0, 3),
        )
        .unwrap()
    };
    let at_bound = page(&reader.with_unadmitted()).expect("the index answers at the bound");
    assert_eq!(at_bound.total, Some(5 + MAX_UNINDEXED_NODES));
    world
        .indexed
        .add_link(&forged(&author, "si://m/past", TYPE, MESSAGE, T0))
        .unwrap();
    assert_eq!(page(&reader.with_unadmitted()), None, "past the bound");
    let admitted = page(&reader).expect("the admitted read counts the private nodes alone");
    assert_eq!(
        admitted.total,
        Some(5 + MAX_UNINDEXED_NODES - half as usize)
    );
}
