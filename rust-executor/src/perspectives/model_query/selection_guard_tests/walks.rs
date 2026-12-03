//! #1120 on transitive paths: a property path has no link per hop to check, so
//! a guarded walk is done one step at a time (`query::guarded_reach`).

use super::super::sparql_builder::verified_link_exists;
use super::super::types::ModelQueryResult;
use super::{add, forged, ids, opted_in, run, sg_link, signed};
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::datasets::View;
use crate::perspectives::sparql_store::SparqlStore;
use crate::types::LinkStatus;
use serde_json::{json, Value};

/// A transitive `$` projection walks the relation to any depth. A forged link
/// on the path must not add what lies behind it to the count or the list.
///
/// `g/1 -reply-> r/1` is genuine, `r/1 -reply-> r/2` is forged, and
/// `r/2 -reply-> r/3` is genuine. Only `r/1` is reachable over verified links.
#[tokio::test]
async fn selection_a_forged_link_in_a_transitive_projection_is_not_counted() {
    let store = SparqlStore::new(None).unwrap();
    let admin = TestSigner::generate();
    add(
        &store,
        [
            signed(&admin, "sg://g/1", "ad4m://type", "sg://Grant", 1),
            signed(&admin, "sg://g/1", "sg://reply", "sg://r/1", 2),
            forged(&admin, "sg://r/1", "sg://reply", "sg://r/2", 3),
            signed(&admin, "sg://r/2", "sg://reply", "sg://r/3", 4),
        ],
    );
    let query = json!({
        "projections": {
            "$n": { "from": "replies", "count": true, "transitive": true },
            "$all": { "from": "replies", "transitive": true, "order": { "id": "ASC" } },
        }
    });

    let got = run(&store, query.clone()).await;
    assert_eq!(got.instances[0]["$n"], json!(1), "{}", got.instances[0]);
    assert_eq!(
        got.instances[0]["$all"],
        json!(["sg://r/1"]),
        "{}",
        got.instances[0]
    );

    let got = run(&store, opted_in(query)).await;
    assert_eq!(got.instances[0]["$n"], json!(3), "the opt-in walks it");
    assert_eq!(
        got.instances[0]["$all"],
        json!(["sg://r/1", "sg://r/2", "sg://r/3"])
    );
}

/// A transitive `parent` scope (`Traverse` with `transitive: true`) walks a
/// property path, which has no link per hop to check. The executor walks it
/// one guarded step at a time instead, so a forged link in the chain must not
/// bring in what lies behind it, in either direction, as rows or as a count.
///
/// `root -> a` and `b -> c` are genuine, `a -> b` is forged. `c` has an id
/// that cannot be written as `<…>` (a legacy Flux form), which takes the
/// string-matching fallback.
#[tokio::test]
async fn selection_a_forged_link_does_not_extend_a_transitive_scope() {
    let store = SparqlStore::new(None).unwrap();
    let admin = TestSigner::generate();
    let c = "literal://string:legacyc";
    add(
        &store,
        [
            signed(&admin, "sg://g/a", "ad4m://type", "sg://Grant", 1),
            signed(&admin, "sg://g/b", "ad4m://type", "sg://Grant", 2),
            signed(&admin, c, "ad4m://type", "sg://Grant", 3),
            signed(&admin, "sg://root", "sg://reply", "sg://g/a", 4),
            forged(&admin, "sg://g/a", "sg://reply", "sg://g/b", 5),
            signed(&admin, "sg://g/b", "sg://reply", c, 6),
        ],
    );
    let walk = |anchor: &str, direction: &str| {
        json!({ "parent": {
            "ids": [anchor], "predicate": "sg://reply",
            "transitive": true, "direction": direction } })
    };
    let sorted = |r: &ModelQueryResult| {
        let mut v = ids(r);
        v.sort();
        v
    };

    for (anchor, direction, expected, expected_opted_in) in [
        (
            "sg://root",
            "out",
            vec!["sg://g/a"],
            vec!["literal://string:legacyc", "sg://g/a", "sg://g/b"],
        ),
        (c, "in", vec!["sg://g/b"], vec!["sg://g/a", "sg://g/b"]),
    ] {
        for limit in [json!(null), json!(10)] {
            let mut query = walk(anchor, direction);
            query["limit"] = limit;
            let got = run(&store, query.clone()).await;
            assert_eq!(sorted(&got), expected, "{query}");
            assert_eq!(
                got.total_count.unwrap(),
                expected.len(),
                "{query}: totalCount"
            );
            let got = run(&store, opted_in(query.clone())).await;
            assert_eq!(sorted(&got), expected_opted_in, "{query} with the opt-in");
        }
        let mut count = walk(anchor, direction);
        count["limit"] = json!(0);
        assert_eq!(
            run(&store, count.clone()).await.total_count.unwrap(),
            expected.len(),
            "{count}"
        );
    }
}

/// A guarded walk over a cycle stops, and reads what the opt-in reads.
///
/// `guarded_reach` expands each node once (its `discovered` set). Without that,
/// `g/a -> g/b -> g/a` puts the same two nodes back on the frontier forever.
/// The other cycle fixtures read through the opt-in, which emits a property
/// path and never reaches the walk, so this one signs every link and reads with
/// the default. `guarded_reach` is synchronous and would never yield to a tokio
/// timeout, so the queries run on their own thread and the test waits for them
/// with a deadline.
///
/// Killing mutation: queue every reached node (`if true` for
/// `if discovered.insert(..)`). The walk then never returns and the deadline
/// fails the test.
#[test]
fn selection_a_guarded_walk_over_a_signed_cycle_terminates() {
    let store = SparqlStore::new(None).unwrap();
    let admin = TestSigner::generate();
    add(
        &store,
        [
            signed(&admin, "sg://g/a", "ad4m://type", "sg://Grant", 1),
            signed(&admin, "sg://g/b", "ad4m://type", "sg://Grant", 2),
            signed(&admin, "sg://g/a", "sg://reply", "sg://g/b", 3),
            signed(&admin, "sg://g/b", "sg://reply", "sg://g/a", 4),
        ],
    );
    let queries = vec![
        json!({ "parent": { "ids": ["sg://g/a"], "predicate": "sg://reply",
            "transitive": true, "direction": "out" } }),
        json!({ "parent": { "ids": ["sg://g/a"], "predicate": "sg://reply",
            "transitive": true, "direction": "in" } }),
        json!({ "projections": {
            "$n": { "from": "replies", "count": true, "transitive": true },
            "$all": { "from": "replies", "transitive": true, "order": { "id": "ASC" } },
        } }),
    ];

    let (tx, rx) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let rt = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        let answers: Vec<(Value, Value)> = rt.block_on(async {
            let mut out = Vec::new();
            for q in queries {
                let default = run(&store, q.clone()).await;
                let opted = run(&store, opted_in(q.clone())).await;
                out.push((
                    json!({ "q": q, "instances": default.instances, "total": default.total_count }),
                    json!({ "q": q, "instances": opted.instances, "total": opted.total_count }),
                ));
            }
            out
        });
        let _ = tx.send(answers);
    });
    let answers = rx
        .recv_timeout(std::time::Duration::from_secs(60))
        .expect("the guarded walk over a signed cycle did not terminate within 60 s");

    for (default, opted) in &answers {
        assert_eq!(default, opted, "the default reads what the opt-in reads");
    }
    let ids = |v: &Value| -> Vec<String> {
        let mut ids: Vec<String> = v["instances"]
            .as_array()
            .unwrap()
            .iter()
            .map(|i| i["id"].as_str().unwrap().to_string())
            .collect();
        ids.sort();
        ids
    };
    // A scope lists the instances under its anchor, never the anchor itself;
    // a projection counts what each start reaches, and as with `+` a start on
    // a cycle reaches itself.
    assert_eq!(ids(&answers[0].0), ["sg://g/b"], "out");
    assert_eq!(ids(&answers[1].0), ["sg://g/b"], "in");
    assert_eq!(ids(&answers[2].0), ["sg://g/a", "sg://g/b"], "projection");
    for inst in answers[2].0["instances"].as_array().unwrap() {
        assert_eq!(inst["$n"], json!(2), "{inst}");
        assert_eq!(inst["$all"], json!(["sg://g/a", "sg://g/b"]), "{inst}");
    }
}

/// The cost of the guard on selection. `test_perf_large_dataset_paginated_query`
/// reads through the opt-in, because its fixtures do not verify, so it never
/// runs the guard. This is its query over signed links: 3 channels of 1000
/// messages, one channel's page of 50 by timestamp, a `where` on the channel
/// and a count. Timed with the default (every selection triple guarded) and
/// with `includeUnverified` (the pre-#1120 selection SPARQL), on one store.
#[tokio::test]
async fn test_perf_guarded_selection_paginated_query() {
    let store = SparqlStore::new(None).unwrap();
    let admin = TestSigner::generate();
    for ch in 0..3u32 {
        let channel = format!("sg://channel-{ch}");
        for i in 0..1000u32 {
            let msg = format!("sg://msg-{ch}-{i}");
            let second = (i % 50) + 1;
            add(
                &store,
                [
                    signed(&admin, &msg, "ad4m://type", "sg://Grant", second),
                    signed(&admin, &msg, "sg://member", &channel, second),
                    signed(
                        &admin,
                        &msg,
                        "sg://name",
                        &format!("literal:string:m{i}"),
                        second,
                    ),
                ],
            );
        }
    }
    let by_time = json!({
        "where": { "members": "sg://channel-1" },
        "limit": 50,
        "order": { "timestamp": "DESC" },
    });
    let mut by_name = by_time.clone();
    by_name["order"] = json!({ "name": "ASC" });
    let mut timings = Vec::new();
    for q in [
        by_time.clone(),
        opted_in(by_time),
        by_name.clone(),
        opted_in(by_name),
    ] {
        let start = std::time::Instant::now();
        let got = run(&store, q.clone()).await;
        let elapsed = start.elapsed();
        assert_eq!(got.instances.len(), 50, "{q}");
        assert_eq!(got.total_count.unwrap(), 1000, "{q}");
        timings.push(elapsed);
    }
    eprintln!(
        "guarded selection over 3000 signed instances (1000 matching), page of 50: \
         by timestamp default {:?} / includeUnverified {:?}, by name default {:?} / includeUnverified {:?}",
        timings[0], timings[1], timings[2], timings[3]
    );
    assert!(timings[0].as_secs() < 5, "{:?}", timings[0]);
    assert!(timings[2].as_secs() < 5, "{:?}", timings[2]);
}

/// The guard a `Local` read adds to a pattern (`LinkGuard::exists`) binds the reifier
/// before it checks it. Its checks used to sit beside the `rdf:reifies` pattern in one
/// `FILTER EXISTS`, which Oxigraph evaluated as a Cartesian product with every
/// reifier that passed: a full scan per hydrated relation on a large neighbourhood.
/// Nested, it is a lookup per row. Same rows as the join form either way.
///
/// Holds a time budget, so it runs in the nightly; the rows are checked on PRs by
/// `exists_guard_keeps_the_join_rows`.
#[tokio::test]
async fn test_perf_exists_guard_binds_the_reifier() {
    let store = SparqlStore::new(None).unwrap();
    seed_members(&store, 3000);
    let start = std::time::Instant::now();
    let got = member_rows(&store, &exists_guarded_members());
    let elapsed = start.elapsed();
    eprintln!("exists guard over 3000 rows, 9002 signed links: {elapsed:?}");
    assert_eq!(
        got.len(),
        3000,
        "the Shared and the forged link are dropped"
    );
    assert_eq!(got, member_rows(&store, JOINED_MEMBERS));
    assert!(elapsed.as_millis() < 1000, "{elapsed:?}");
}

/// `count` `Local` members of one channel, with a `Shared` member and a forged one that
/// a `Local` read must not give.
fn seed_members(store: &SparqlStore, count: u32) {
    let admin = TestSigner::generate();
    let local = |msg: &str, predicate: &str, target: &str, second: u32| {
        sg_link(&admin, msg, predicate, target, second, LinkStatus::Local)
    };
    for i in 0..count {
        let msg = format!("sg://m-{i}");
        let second = (i % 50) + 1;
        add(
            store,
            [
                local(&msg, "ad4m://type", "sg://Grant", second),
                local(&msg, "sg://member", "sg://channel", second),
                local(&msg, "sg://name", &format!("literal:string:m{i}"), second),
            ],
        );
    }
    let mut unverified = forged(&admin, "sg://forged", "sg://member", "sg://channel", 1);
    unverified.status = Some(LinkStatus::Local);
    add(
        store,
        [
            signed(&admin, "sg://shared", "sg://member", "sg://channel", 1),
            unverified,
        ],
    );
}

/// The `sg://member` subjects whose link passes the guard of a `Local` read.
fn exists_guarded_members() -> String {
    let guard = verified_link_exists("?s", "sg://member", "?o", Some(&LinkStatus::Local), None);
    assert!(!guard.is_empty(), "the dataset does not enforce `Local`");
    format!("SELECT ?s WHERE {{ ?s <sg://member> ?o .{guard} }}")
}

/// The same subjects by the join form: a `Local` reifier of the link.
const JOINED_MEMBERS: &str = "SELECT DISTINCT ?s WHERE { ?s <sg://member> ?o . \
     ?_r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?s <sg://member> ?o )>> . \
     ?_r <ad4m://ontology/status> \"Local\" . }";

/// The rows `query` gives on the admitted view of `store`, sorted.
fn member_rows(store: &SparqlStore, query: &str) -> Vec<String> {
    let mut rows: Vec<String> = serde_json::from_str::<Vec<Value>>(
        &store
            .viewing(View::Admitted)
            .query_arbitrary(&crate::perspectives::sparql_store::EvalStop::none(), query)
            .unwrap(),
    )
    .unwrap()
    .iter()
    .map(|r| r.to_string())
    .collect();
    rows.sort();
    rows
}

/// The nested guard of `test_perf_exists_guard_binds_the_reifier`, with no time budget:
/// the dataset drops the forged link, the guard drops the `Shared` one, and the rows are
/// the join form's.
#[tokio::test]
async fn exists_guard_keeps_the_join_rows() {
    let store = SparqlStore::new(None).unwrap();
    seed_members(&store, 3);
    let got = member_rows(&store, &exists_guarded_members());
    assert_eq!(
        got,
        [
            "{\"s\":\"sg://m-0\"}",
            "{\"s\":\"sg://m-1\"}",
            "{\"s\":\"sg://m-2\"}"
        ]
    );
    assert_eq!(got, member_rows(&store, JOINED_MEMBERS));
}
