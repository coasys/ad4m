//! `querySparql` text the store answers from the scope index: pages of members by the time of
//! their earliest flag link, and counts of members. The index and the plain path give the same
//! rows, and the index answers exactly the shapes it is meant to.

use rand::rngs::StdRng;
use rand::seq::SliceRandom;
use rand::{Rng, SeedableRng};
use serde_json::Value;
use std::collections::BTreeSet;
use std::sync::atomic::Ordering;

use super::super::containment::HAS_CHILD;
use super::{raw, small_world, World};
use crate::agent::signatures::TestSigner;
use crate::perspectives::scope_index::test_support::{flag_link, IN_CHANNEL, MESSAGE, T0, TYPE};
use crate::perspectives::sparql_store::ordered::{ANSWERED, INDEX_OFF};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};

const REIFIES: &str = "http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies";
const TS: &str = "ad4m://ontology/timestamp";

/// The queries the index answered so far, pages and counts.
fn answered() -> usize {
    ANSWERED.load(Ordering::SeqCst)
}

/// The rows of `sparql` on `store`, and whether the index answered it (a page or a count).
fn answer(store: &SparqlStore, sparql: &str) -> (String, bool) {
    let before = answered();
    let rows = store
        .query(&EvalStop::none(), sparql)
        .unwrap_or_else(|e| panic!("{sparql}: {e}"));
    (rows, answered() > before)
}

/// The rows of `sparql` on the plain path.
fn plain(store: &SparqlStore, sparql: &str) -> String {
    raw(store, sparql, true).0
}

/// The flag link of `Message` and the time of a reifier of it.
fn probe() -> String {
    format!(
        "?m <{TYPE}> <{MESSAGE}> . ?r <{REIFIES}> <<( ?m <{TYPE}> <{MESSAGE}> )>> . ?r <{TS}> ?t ."
    )
}

/// Random raw queries on `world`, each with whether the index must answer it.
fn raw_queries(rng: &mut StdRng, world: &World) -> Vec<(String, bool)> {
    let ch = world.channels.choose(rng).unwrap().clone();
    let other = world.channels.choose(rng).unwrap().clone();
    let (dir, limit, offset) = (
        ["ASC", "DESC"][rng.gen_range(0..2)],
        rng.gen_range(1..=30),
        [0, 0, 1, 7, 40, 200][rng.gen_range(0..6)],
    );
    let page = |body: String| {
        format!(
            "SELECT ?m (MIN(?t) AS ?first) WHERE {{ {body} }} GROUP BY ?m \
             ORDER BY {dir}(?first) ASC(?m) LIMIT {limit} OFFSET {offset}"
        )
    };
    let count = |body: String| format!("SELECT (COUNT(DISTINCT ?m) AS ?n) WHERE {{ {body} }}");
    let parent = format!("<{ch}> <{IN_CHANNEL}> ?m .");
    let union = format!("{{ <{ch}> <{IN_CHANNEL}> ?m }} UNION {{ <{other}> <{HAS_CHILD}> ?m }}");
    let flag = format!("?m <{TYPE}> ?x . FILTER(sameTerm(?x, <{MESSAGE}>))");
    vec![
        (page(probe()), true),
        (page(format!("{} {parent}", probe())), true),
        (page(format!("{} {union}", probe())), true),
        // The reifier alone, with no stated flag link.
        (
            page(format!(
                "?r <{REIFIES}> <<( ?m <{TYPE}> <{MESSAGE}> )>> . ?r <{TS}> ?t ."
            )),
            true,
        ),
        // Another pattern filters the candidates.
        (page(format!("{} ?m <si://body> ?body .", probe())), true),
        (count(format!("?m <{TYPE}> <{MESSAGE}> .")), true),
        (count(format!("{flag} FILTER(isIRI(?m))")), true),
        (count(format!("{flag} {parent}")), true),
        // A union of parents is no counter of one scope.
        (count(format!("?m <{TYPE}> <{MESSAGE}> . {union}")), false),
        // A parent that a one-row `VALUES` binds is as good as the IRI.
        (
            page(format!(
                "VALUES ?ch {{ <{ch}> }} {} ?ch <{IN_CHANNEL}> ?m .",
                probe()
            )),
            true,
        ),
        (
            count(format!(
                "VALUES ?ch {{ <{ch}> }} ?m <{TYPE}> <{MESSAGE}> . ?ch <{IN_CHANNEL}> ?m ."
            )),
            true,
        ),
        // Two rows are two parents, and a `VALUES` of the member is a selection of members.
        (
            page(format!(
                "VALUES ?ch {{ <{ch}> <{other}> }} {} ?ch <{IN_CHANNEL}> ?m .",
                probe()
            )),
            false,
        ),
        (
            count(format!(
                "VALUES ?ch {{ <{ch}> <{other}> }} ?m <{TYPE}> <{MESSAGE}> . \
                 ?ch <{IN_CHANNEL}> ?m ."
            )),
            false,
        ),
        (
            page(format!("VALUES ?m {{ <{other}> }} {}", probe())),
            false,
        ),
        (
            count(format!(
                "VALUES ?m {{ <{other}> }} ?m <{TYPE}> <{MESSAGE}> ."
            )),
            false,
        ),
        // The order is not the time of the flag link.
        (
            format!(
                "SELECT ?m WHERE {{ {} }} GROUP BY ?m ORDER BY ASC(?m) LIMIT {limit}",
                probe()
            ),
            false,
        ),
    ]
}

/// About 1,200 random raw queries over three worlds: newest and oldest N of a class, with
/// offsets, under a parent or a union of parents, with a filtering pattern, and counts. The index
/// and the plain path give the same rows, and the index answers the shapes it is meant to.
#[test]
fn raw_sparql_equals_the_plain_path_on_random_worlds() {
    let mut served = 0;
    let mut total = 0;
    for (seed, members) in [(11u64, 240usize), (12, 120), (13, 360)] {
        let world = World::random(seed, members, None);
        let mut rng = StdRng::seed_from_u64(seed * 77);
        for n in 0..40 {
            for (sparql, must_serve) in raw_queries(&mut rng, &world) {
                let slow = plain(&world.indexed, &sparql);
                let (fast, used) = answer(&world.indexed, &sparql);
                assert_eq!(fast, slow, "world {seed}, round {n}: {sparql}");
                assert_eq!(
                    used, must_serve,
                    "world {seed}, round {n}: the index answered {sparql}"
                );
                served += used as usize;
                total += 1;
            }
        }
    }
    eprintln!("raw queries answered by the index: {served} of {total}");
}

/// A pattern that restricts the flag link's reifier or its time makes the earliest time of a
/// member another one than the index holds: such a query goes to SPARQL. So does a `BIND`
/// alias of the time under a filter.
#[test]
fn a_restricted_time_goes_to_sparql() {
    let world = World::empty();
    let (a, b) = (TestSigner::generate(), TestSigner::generate());
    // Member A has the times 1 and 100, member B the time 50.
    world.add(&flag_link(&a, "si://m/a", T0 + 1));
    world.add(&flag_link(&b, "si://m/a", T0 + 100));
    world.add(&flag_link(&a, "si://m/b", T0 + 50));
    world.index();
    let after = chrono::DateTime::from_timestamp_millis((T0 + 10) as i64)
        .unwrap()
        .to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
    let after = format!("\"{after}\"^^<http://www.w3.org/2001/XMLSchema#dateTime>");
    let page = |extra: &str| {
        format!(
            "SELECT ?m (MIN(?t) AS ?first) WHERE {{ {} {extra} }} GROUP BY ?m \
             ORDER BY ASC(?first) ASC(?m) LIMIT 1",
            probe()
        )
    };
    let (rows, used) = answer(&world.indexed, &page(""));
    assert!(used, "the plain page is answered");
    assert!(rows.contains("si://m/a"), "{rows}");
    // With the time filters, the earliest time of A after the bound is 100, so B comes first.
    for (extra, first) in [
        (format!("FILTER(?t > {after})"), "si://m/b"),
        (format!("BIND(?t AS ?u) FILTER(?u > {after})"), "si://m/b"),
        (
            "?r <ad4m://ontology/author> ?who . FILTER(?who != \"nobody\")".to_string(),
            "si://m/a",
        ),
    ] {
        let sparql = page(&extra);
        let slow = plain(&world.indexed, &sparql);
        let (fast, used) = answer(&world.indexed, &sparql);
        assert!(!used, "the index must not answer {sparql}");
        assert_eq!(fast, slow, "{sparql}");
        let rows: Vec<Value> = serde_json::from_str(&fast).unwrap();
        assert_eq!(rows[0]["m"], first, "{sparql}: {fast}");
    }
}

/// A raw page of a class whose index is not ready goes to SPARQL.
#[test]
fn a_raw_page_of_a_class_with_no_ready_index_goes_to_sparql() {
    let world = small_world(4);
    let sparql = format!(
        "SELECT ?m (MIN(?t) AS ?first) WHERE {{ ?m <{TYPE}> <si://Note> . \
         ?r <{REIFIES}> <<( ?m <{TYPE}> <si://Note> )>> . ?r <{TS}> ?t . }} GROUP BY ?m \
         ORDER BY DESC(?first) LIMIT 2"
    );
    let (_, used) = answer(&world.indexed, &sparql);
    assert!(!used);
    let (rows, used) = answer(&world.indexed, &sparql.replace("si://Note", MESSAGE));
    assert!(used);
    let rows: Vec<Value> = serde_json::from_str(&rows).unwrap();
    assert_eq!(rows.len(), 2);
    assert_eq!(rows[0]["m"], "si://m/3");
}

/// The triples of a `CONSTRUCT` on `store`, and whether the index answered it.
fn graph(store: &SparqlStore, sparql: &str, index_off: bool) -> (BTreeSet<String>, bool) {
    INDEX_OFF.store(index_off, Ordering::SeqCst);
    let before = answered();
    let triples = store
        .query_graph(&EvalStop::none(), sparql)
        .unwrap_or_else(|e| panic!("{sparql}: {e}"));
    INDEX_OFF.store(false, Ordering::SeqCst);
    (triples, answered() > before)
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
                    "SELECT ?m (MIN(?t) AS ?first) WHERE {{ {channel} {} ?ch <{IN_CHANNEL}> ?m . }} \
                     GROUP BY ?m ORDER BY DESC(?first) ASC(?m) LIMIT {limit}",
                    probe()
                );
                let joined = format!(
                    "CONSTRUCT {{ ?m <si://at> ?first ; <si://body> ?body ; <si://in> ?ch }} \
                     WHERE {{ {channel} {{ {sub_select} }} ?m <si://body> ?body }}"
                );
                let alone = format!("CONSTRUCT {{ ?m <si://at> ?first }} WHERE {{ {sub_select} }}");
                for sparql in [joined, alone] {
                    let (slow, off_answered) = graph(&world.indexed, &sparql, true);
                    let (fast, used) = graph(&world.indexed, &sparql, false);
                    assert!(!off_answered);
                    assert!(used, "the index must answer {sparql}");
                    assert_eq!(fast, slow, "world {seed}: {sparql}");
                    found += slow.len();
                }
            }
        }
        assert!(found > 0, "the queries of world {seed} found nothing");
    }
}
