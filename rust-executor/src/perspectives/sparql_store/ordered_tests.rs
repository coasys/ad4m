//! Plain SPARQL answered from the ordered index gives what Oxigraph gives.
//!
//! Each query runs twice on one store: with the index and with the index off. The rows must
//! be equal. A counter says which path answered, so each test also checks that the index
//! answered exactly the queries it must.

use rand::rngs::StdRng;
use rand::seq::SliceRandom;
use rand::{Rng, SeedableRng};
use serde_json::Value;

use super::{ANSWERED, MAX_SCAN};
use crate::agent::signatures::TestSigner;
use crate::perspectives::model_query::shape::parse_shape_from_json;
use crate::perspectives::scope_index::links::LinkScope;
use crate::perspectives::scope_index::page::INDEX_OFF;
use crate::perspectives::scope_index::test_support::{
    channel_link, flag_link, forged, local, message_shape, rules_of, signed, IN_CHANNEL, MESSAGE,
    T0, TYPE,
};
use crate::perspectives::sparql_store::type_index::TypeRules;
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::types::{LinkExpression, LinkStatus};

const PREFIXES: &str = "PREFIX rdf: <http://www.w3.org/1999/02/22-rdf-syntax-ns#>\n\
                        PREFIX ad4m: <ad4m://ontology/>\n";
const BODY: &str = "si://body";

fn channel(n: usize) -> String {
    format!("si://ch/{n}")
}

/// The class IRI of the rules: SPARQL text needs a full IRI.
fn class() -> String {
    "si://class/Message".to_string()
}

fn rules() -> TypeRules {
    let mut shape = message_shape();
    shape.target_class = class();
    rules_of(&[&shape])
}

/// Run `query` with the index and without it, and compare the rows. Returns the rows and
/// whether the index answered.
fn compare(store: &SparqlStore, query: &str) -> (Vec<Value>, bool) {
    let query = format!("{PREFIXES}{query}");
    let run = || {
        let text = store
            .query_client(&EvalStop::none(), &query, None)
            .unwrap_or_else(|e| panic!("{query}\nfailed: {e}"));
        serde_json::from_str::<Vec<Value>>(&text).unwrap()
    };
    let before = ANSWERED.with(|n| n.get());
    let indexed = run();
    let answered = ANSWERED.with(|n| n.get()) > before;
    INDEX_OFF.with(|off| off.set(true));
    let plain = run();
    INDEX_OFF.with(|off| off.set(false));
    assert_eq!(indexed, plain, "{query}");
    (indexed, answered)
}

#[track_caller]
fn answered(store: &SparqlStore, query: &str) -> Vec<Value> {
    let (rows, answered) = compare(store, query);
    assert!(answered, "the index did not answer {query}");
    rows
}

#[track_caller]
fn declined(store: &SparqlStore, query: &str) -> Vec<Value> {
    let (rows, answered) = compare(store, query);
    assert!(!answered, "the index answered {query}");
    rows
}

/// The SDK's query for a page of members, newest or oldest first.
fn members(parent: Option<&str>, order: &str, page: &str) -> String {
    let class = class();
    let parent = parent
        .map(|p| format!("<{p}> <{IN_CHANNEL}> ?source ."))
        .unwrap_or_default();
    format!(
        "SELECT ?source (MIN(?at) AS ?created) WHERE {{
           ?source <{TYPE}> <{MESSAGE}> .
           ?r rdf:reifies <<( ?source <{TYPE}> <{MESSAGE}> )>> ; ad4m:timestamp ?at .
           GRAPH <ad4m://derived/all> {{ ?source a <{class}> }}
           {parent}
         }} GROUP BY ?source ORDER BY {order}(?created) ASC(?source) {page}"
    )
}

/// [`members`] over the `Shared` links only.
fn shared_members(parent: Option<&str>, order: &str, page: &str) -> String {
    let class = class();
    let parent = parent
        .map(|p| format!("<{p}> <{IN_CHANNEL}> ?source ."))
        .unwrap_or_default();
    format!(
        "SELECT ?source (MIN(?at) AS ?created) WHERE {{
           GRAPH <ad4m://graph/shared> {{
             ?source <{TYPE}> <{MESSAGE}> .
             ?r rdf:reifies <<( ?source <{TYPE}> <{MESSAGE}> )>> ; ad4m:timestamp ?at .
             {parent}
           }}
           GRAPH <ad4m://derived/shared> {{ ?source a <{class}> }}
         }} GROUP BY ?source ORDER BY {order}(?created) ASC(?source) {page}"
    )
}

/// A page of the messages of a channel by the time of the link that puts each there, with
/// `extra` patterns.
fn channel_page(source: &str, extra: &str, order: &str, page: &str) -> String {
    format!(
        "SELECT ?msg ?t WHERE {{
           ?r rdf:reifies <<( <{source}> <{IN_CHANNEL}> ?msg )>> ; ad4m:timestamp ?t .
           {extra}
         }} ORDER BY {order}(?t) ASC(?msg) {page}"
    )
}

fn member_count(parent: Option<&str>) -> String {
    let class = class();
    let parent = parent
        .map(|p| format!("<{p}> <{IN_CHANNEL}> ?source ."))
        .unwrap_or_default();
    format!(
        "SELECT (COUNT(DISTINCT ?source) AS ?n) WHERE {{
           GRAPH <ad4m://derived/all> {{ ?source a <{class}> }} {parent}
         }}"
    )
}

fn link_count(source: &str, count: &str, time: &str) -> String {
    format!(
        "SELECT ({count} AS ?n) WHERE {{
           ?r rdf:reifies <<( <{source}> <{IN_CHANNEL}> ?msg )>> {time} .
         }}"
    )
}

/// `members` messages in three channels: many in one millisecond, two flag authors, forged
/// and `Local` links, bodies, and removals. Half of the links come before the type rules.
fn random_store(seed: u64, count: usize) -> SparqlStore {
    let store = SparqlStore::new(None).unwrap();
    let mut rng = StdRng::seed_from_u64(seed);
    let signers = [TestSigner::generate(), TestSigner::generate()];
    let mut adds: Vec<LinkExpression> = Vec::new();
    let mut removes: Vec<LinkExpression> = Vec::new();
    let span = count as u64 / 3;
    for i in 0..count {
        let id = format!("si://m/{:08x}-{i}", rng.gen::<u32>());
        let t = T0 + rng.gen_range(0..span);
        let author = &signers[rng.gen_range(0..2)];
        adds.push(if rng.gen_bool(0.08) {
            forged(author, &id, TYPE, MESSAGE, t)
        } else {
            flag_link(author, &id, t)
        });
        if rng.gen_bool(0.15) {
            adds.push(flag_link(&signers[1], &id, T0 + rng.gen_range(0..span)));
        }
        let word = if rng.gen_bool(0.1) { "rare" } else { "usual" };
        if rng.gen_bool(0.9) {
            adds.push(signed(
                author,
                &id,
                BODY,
                &format!("literal:string:{word}-{i}"),
                t,
            ));
        }
        for _ in 0..rng.gen_range(0..3) {
            let ch = channel(*[0, 1, 2].choose(&mut rng).unwrap());
            let at = T0 + rng.gen_range(0..span);
            let edge = if rng.gen_bool(0.05) {
                forged(author, &ch, IN_CHANNEL, &id, at)
            } else if rng.gen_bool(0.1) {
                local(channel_link(author, &ch, &id, at))
            } else {
                channel_link(author, &ch, &id, at)
            };
            adds.push(edge.clone());
            if rng.gen_bool(0.08) {
                removes.push(edge);
            }
        }
    }
    adds.shuffle(&mut rng);
    let (before, after) = adds.split_at(adds.len() / 2);
    for link in before {
        store.add_link(link).unwrap();
    }
    store.set_type_rules(rules()).unwrap();
    for link in after {
        store.add_link(link).unwrap();
    }
    for link in &removes {
        store.remove_link(link).unwrap();
    }
    store
}

#[test]
fn raw_sparql_from_the_index_equals_oxigraph_on_random_stores() {
    for seed in 0..6u64 {
        let store = random_store(seed, 240);
        let mut rng = StdRng::seed_from_u64(seed + 100);
        for _ in 0..40 {
            let ch = channel(rng.gen_range(0..4));
            let parent = rng.gen_bool(0.5).then_some(ch.as_str());
            let order = if rng.gen_bool(0.7) { "DESC" } else { "ASC" };
            let limit = *[1, 3, 20, 500].choose(&mut rng).unwrap();
            let offset = *[0, 0, 2, 37, 400].choose(&mut rng).unwrap();
            let page = format!("LIMIT {limit} OFFSET {offset}");
            answered(&store, &members(parent, order, &page));
            answered(&store, &shared_members(parent, order, &page));
            answered(&store, &channel_page(&ch, "", order, &page));
            // A join and a filter that keep few of the candidates.
            let rare = format!("?msg <{BODY}> ?body . FILTER(CONTAINS(STR(?body), \"rare\"))");
            answered(&store, &channel_page(&ch, &rare, order, &page));
            let optional = format!("OPTIONAL {{ ?msg <{BODY}> ?body }}");
            answered(&store, &channel_page(&ch, &optional, order, &page));
            answered(&store, &member_count(parent));
            answered(&store, &link_count(&ch, "COUNT(*)", ""));
            answered(&store, &link_count(&ch, "COUNT(?r)", "; ad4m:timestamp ?t"));
        }
    }
}

#[test]
fn the_shared_links_graph_reads_the_shared_scopes() {
    let store = random_store(11, 240);
    for ch in 0..3 {
        let source = channel(ch);
        let page = format!(
            "SELECT ?msg ?t WHERE {{ GRAPH <ad4m://graph/shared> {{
               ?r rdf:reifies <<( <{source}> <{IN_CHANNEL}> ?msg )>> ; ad4m:timestamp ?t .
             }} }} ORDER BY DESC(?t) ASC(?msg) LIMIT 30"
        );
        let shared = answered(&store, &page);
        let local = page.replace("ad4m://graph/shared", "ad4m://graph/local");
        let local = answered(&store, &local);
        let both = answered(&store, &channel_page(&source, "", "DESC", "LIMIT 500"));
        assert!(!local.is_empty() && local.len() < shared.len() && shared.len() <= both.len());
    }
}

#[test]
fn a_class_with_a_required_property_and_no_flag_is_read_by_that_property() {
    let json = format!(
        r#"{{"className":"Titled","properties":{{"body":{{"predicate":"{BODY}","required":true}}}},"relations":{{}}}}"#
    );
    let mut shape = parse_shape_from_json(&json, "Titled").unwrap();
    shape.target_class = class();
    let store = random_store(3, 120);
    store.set_type_rules(rules_of(&[&shape])).unwrap();
    let class = class();
    for order in ["DESC", "ASC"] {
        let page = format!(
            "SELECT ?source (MIN(?at) AS ?created) WHERE {{
               ?source <{BODY}> ?marked .
               ?r rdf:reifies <<( ?source <{BODY}> ?marked )>> ; ad4m:timestamp ?at .
               GRAPH <ad4m://derived/all> {{ ?source a <{class}> }}
             }} GROUP BY ?source ORDER BY {order}(?created) ASC(?source) LIMIT 7 OFFSET 3"
        );
        assert_eq!(answered(&store, &page).len(), 7);
    }
}

#[test]
fn queries_of_other_shapes_go_to_oxigraph() {
    let store = random_store(7, 120);
    let ch = channel(0);
    // No limit, a sub-select, DISTINCT, a variable predicate, an order that is not the time.
    declined(&store, &channel_page(&ch, "", "DESC", ""));
    declined(
        &store,
        &channel_page(
            &ch,
            "{ SELECT ?msg WHERE { ?msg ?p ?o } LIMIT 1 }",
            "DESC",
            "LIMIT 5",
        ),
    );
    declined(
        &store,
        &channel_page(&ch, "", "DESC", "LIMIT 5").replace("SELECT", "SELECT DISTINCT"),
    );
    declined(
        &store,
        &channel_page(&ch, "", "DESC", "LIMIT 5").replace(&format!("<{IN_CHANNEL}>"), "?p"),
    );
    declined(
        &store,
        &channel_page(&ch, "", "DESC", "LIMIT 5").replace("DESC(?t) ", ""),
    );
    declined(
        &store,
        &channel_page(&ch, "", "DESC", "LIMIT 5 OFFSET 5000"),
    );
    // A filter on the time of the probe changes which time is the earliest.
    declined(
        &store,
        &members(None, "DESC", "LIMIT 5").replace(
            "GRAPH",
            "FILTER(?at > \"2000-01-01T00:00:00Z\"^^<http://www.w3.org/2001/XMLSchema#dateTime>)
             ?r ad4m:author ?who . GRAPH",
        ),
    );
    // A count with a filter is not the count of a list.
    declined(
        &store,
        &link_count(&ch, "COUNT(*)", "").replace(" .\n", " . FILTER(?msg != <si://x>)\n"),
    );
}

#[test]
fn a_link_scope_follows_every_write() {
    let store = SparqlStore::new(None).unwrap();
    let signer = TestSigner::generate();
    let ch = channel(0);
    let count = |local: bool| {
        LinkScope {
            local,
            source: &ch,
            predicate: IN_CHANNEL,
        }
        .count(&store.store)
        .unwrap()
    };
    let first = channel_link(&signer, &ch, "si://m/1", T0);
    let second = local(channel_link(&signer, &ch, "si://m/2", T0 + 1));
    let unadmitted = forged(&signer, &ch, IN_CHANNEL, "si://m/3", T0 + 2);
    for link in [&first, &second, &unadmitted, &first] {
        store.add_link(link).unwrap();
    }
    assert_eq!((count(false), count(true)), (1, 1));
    let newest = channel_page(&ch, "", "DESC", "LIMIT 5");
    assert_eq!(answered(&store, &newest).len(), 2);

    // The same link with another status moves to the other scope.
    let mut shared = second.clone();
    shared.status = Some(LinkStatus::Shared);
    store.add_link(&shared).unwrap();
    assert_eq!((count(false), count(true)), (2, 0));

    // Installing the type rules builds the link scopes again, from the links.
    store.set_type_rules(rules()).unwrap();
    assert_eq!((count(false), count(true)), (2, 0));

    store.remove_link(&first).unwrap();
    assert_eq!((count(false), count(true)), (1, 0));
    assert_eq!(answered(&store, &newest).len(), 1);

    store.clear().unwrap();
    assert_eq!((count(false), count(true)), (0, 0));
    assert_eq!(answered(&store, &newest).len(), 0);
}

#[test]
fn a_time_not_in_the_executor_form_sends_its_scope_to_oxigraph() {
    let store = SparqlStore::new(None).unwrap();
    let signer = TestSigner::generate();
    let ch = channel(0);
    store
        .add_link(&channel_link(&signer, &ch, "si://m/1", T0))
        .unwrap();
    // A time below one millisecond: it verifies (the signature covers the milliseconds), but
    // the key does not hold it.
    let mut fine = channel_link(&signer, &ch, "si://m/2", T0);
    fine.timestamp = fine.timestamp.replace(".000Z", ".000123Z");
    assert!(fine.compute_proof_valid());
    store.add_link(&fine).unwrap();
    let newest = channel_page(&ch, "", "DESC", "LIMIT 5");
    assert_eq!(declined(&store, &newest).len(), 2);
    store.remove_link(&fine).unwrap();
    assert_eq!(answered(&store, &newest).len(), 1);
}

#[test]
fn a_page_whose_filter_passes_the_scan_limit_goes_to_oxigraph() {
    let store = SparqlStore::new(None).unwrap();
    let signer = TestSigner::generate();
    let ch = channel(0);
    let links: Vec<LinkExpression> = (0..MAX_SCAN + 10)
        .map(|i| channel_link(&signer, &ch, &format!("si://m/{i}"), T0 + i as u64))
        .collect();
    for link in &links {
        store.add_link(link).unwrap();
    }
    // Only the oldest link passes.
    let oldest = "FILTER(?msg = <si://m/0>)";
    assert_eq!(
        declined(&store, &channel_page(&ch, oldest, "DESC", "LIMIT 1")).len(),
        1
    );
    assert_eq!(
        answered(&store, &channel_page(&ch, oldest, "ASC", "LIMIT 1")).len(),
        1
    );
}

/// Write `members` messages under one channel and as many notes into `store`, five links for
/// each pair, in diffs of 5,000 links.
fn write_bench_store(store: &SparqlStore, members: u64) {
    let signer = TestSigner::generate();
    let ch = channel(0);
    let mut batch = Vec::new();
    for i in 0..members {
        let id = format!("si://m/{i:07}");
        let note = format!("si://n/{i:07}");
        let t = T0 + i / 2;
        batch.push(flag_link(&signer, &id, t));
        batch.push(channel_link(&signer, &ch, &id, t));
        batch.push(signed(
            &signer,
            &id,
            BODY,
            &format!("literal:string:{i}"),
            t,
        ));
        batch.push(signed(&signer, &note, TYPE, "si://Note", t));
        batch.push(signed(
            &signer,
            &note,
            BODY,
            &format!("literal:string:n{i}"),
            t,
        ));
        if batch.len() >= 5_000 {
            store.apply_diff(&[], &batch, false).unwrap();
            batch.clear();
        }
    }
    store.apply_diff(&[], &batch, false).unwrap();
}

/// The median time of `runs` runs of `query` through `querySparql`'s entry point, and its rows.
fn timed_rows(store: &SparqlStore, query: &str, runs: usize) -> (std::time::Duration, String) {
    let mut samples = Vec::new();
    let mut rows = String::new();
    for _ in 0..runs {
        let start = std::time::Instant::now();
        rows = store
            .query_client(&EvalStop::none(), query, None)
            .unwrap_or_else(|e| panic!("{query}\nfailed: {e}"));
        samples.push(start.elapsed());
    }
    samples.sort();
    (samples[samples.len() / 2], rows)
}

/// Raw SPARQL over `BENCH_MEMBERS` messages (100,000 when it is not set) and as many notes in
/// a compacted RocksDB store: from the index (median of 7), then by Oxigraph
/// (`BENCH_SPARQL_RUNS` runs, 1 when it is not set; 0 leaves it out). The rows must be equal.
///
/// `BENCH_MEMBERS=1000000 cargo test --release --lib ordered::tests::bench -- --ignored --nocapture --test-threads=1`
#[test]
#[ignore]
fn bench_raw_sparql_at_scale() {
    let setting = |name: &str, default: u64| {
        std::env::var(name)
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(default)
    };
    let members = setting("BENCH_MEMBERS", 100_000);
    let sparql_runs = setting("BENCH_SPARQL_RUNS", 1) as usize;
    let dir = tempfile::tempdir().unwrap();
    let store = SparqlStore::new(Some(dir.path().join("store").to_str().unwrap())).unwrap();
    store.set_type_rules(rules()).unwrap();
    write_bench_store(&store, members);
    store.flush().unwrap();
    store.raw_store().optimize().unwrap();
    let ch = channel(0);
    let body = format!("OPTIONAL {{ ?msg <{BODY}> ?body }}");
    let queries = [
        ("newest 20 of the class", members_query(None, 0)),
        ("newest 20 under the parent", members_query(Some(&ch), 0)),
        (
            "20 under the parent at offset 500",
            members_query(Some(&ch), 500),
        ),
        (
            "newest 20 links of the source",
            channel_page(&ch, "", "DESC", "LIMIT 20"),
        ),
        (
            "newest 20 links of the source with an optional body",
            channel_page(&ch, &body, "DESC", "LIMIT 20"),
        ),
        ("count of the class", member_count(None)),
        ("count under the parent", member_count(Some(&ch))),
        (
            "count of the links of the source",
            link_count(&ch, "COUNT(*)", ""),
        ),
    ];
    for (name, query) in queries {
        let query = format!("{PREFIXES}{query}");
        let before = ANSWERED.with(|n| n.get());
        let (fast, fast_rows) = timed_rows(&store, &query, 7);
        assert_eq!(ANSWERED.with(|n| n.get()) - before, 7, "{name}");
        let rows: Vec<Value> = serde_json::from_str(&fast_rows).unwrap();
        assert!(!rows.is_empty(), "{name}");
        if sparql_runs == 0 {
            eprintln!("{members} members, {name}: index {fast:?}");
            continue;
        }
        INDEX_OFF.with(|off| off.set(true));
        let (slow, slow_rows) = timed_rows(&store, &query, sparql_runs);
        INDEX_OFF.with(|off| off.set(false));
        assert_eq!(fast_rows, slow_rows, "{name}");
        eprintln!("{members} members, {name}: index {fast:?}, Oxigraph {slow:?}");
    }
}

/// The newest 20 members, `offset` rows down.
fn members_query(parent: Option<&str>, offset: usize) -> String {
    members(parent, "DESC", &format!("LIMIT 20 OFFSET {offset}"))
}
