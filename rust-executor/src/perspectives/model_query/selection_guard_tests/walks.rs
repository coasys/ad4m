//! Transitive paths read the query's dataset, so a forged link on a path never extends it.

use super::super::types::ModelQueryResult;
use super::{add, forged, ids, run, signed};
use crate::agent::signatures::TestSigner;
use crate::perspectives::sparql_store::SparqlStore;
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
            "$all": { "from": "replies", "transitive": true, "order": [["id", "ASC"]] },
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

    let got = run(&store.with_unadmitted(), query).await;
    assert_eq!(
        got.instances[0]["$n"],
        json!(3),
        "the unadmitted handle walks it"
    );
    assert_eq!(
        got.instances[0]["$all"],
        json!(["sg://r/1", "sg://r/2", "sg://r/3"])
    );
}

/// A transitive `parent` scope (`Traverse` with `transitive: true`) walks a
/// property path over the dataset, so a forged link in the chain must not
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

    for (anchor, direction, expected, expected_unadmitted) in [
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
            let got = run(&store.with_unadmitted(), query.clone()).await;
            assert_eq!(
                sorted(&got),
                expected_unadmitted,
                "{query} with the unadmitted handle"
            );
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

/// A walk over a cycle stops, and reads what the unadmitted handle reads. The queries run on their own
/// thread and the test waits for them with a deadline, so a walk that never returns fails.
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
            "$all": { "from": "replies", "transitive": true, "order": [["id", "ASC"]] },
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
                let all = run(&store.with_unadmitted(), q.clone()).await;
                out.push((
                    json!({ "q": q, "instances": default.instances, "total": default.total_count }),
                    json!({ "q": q, "instances": all.instances, "total": all.total_count }),
                ));
            }
            out
        });
        let _ = tx.send(answers);
    });
    let answers = rx
        .recv_timeout(std::time::Duration::from_secs(60))
        .expect("the guarded walk over a signed cycle did not terminate within 60 s");

    for (default, all) in &answers {
        assert_eq!(
            default, all,
            "the default reads what the unadmitted handle reads"
        );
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

/// The cost of selection over signed links: 3 channels of 1000 messages, one channel's page of
/// 50 by timestamp, a `where` on the channel and a count. Timed with the default dataset (the
/// admitted links) and with the unadmitted links in it too, on one store.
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
        "order": [["timestamp", "DESC"]],
    });
    let mut by_name = by_time.clone();
    by_name["order"] = json!([["name", "ASC"]]);
    let mut timings = Vec::new();
    let all = store.with_unadmitted();
    for (dataset, q) in [
        (&store, by_time.clone()),
        (&all, by_time),
        (&store, by_name.clone()),
        (&all, by_name),
    ] {
        let start = web_time::Instant::now();
        let got = run(dataset, q.clone()).await;
        let elapsed = start.elapsed();
        assert_eq!(got.instances.len(), 50, "{q}");
        assert_eq!(got.total_count.unwrap(), 1000, "{q}");
        timings.push(elapsed);
    }
    eprintln!(
        "guarded selection over 3000 signed instances (1000 matching), page of 50: \
         by timestamp default {:?} / unadmitted {:?}, by name default {:?} / unadmitted {:?}",
        timings[0], timings[1], timings[2], timings[3]
    );
    assert!(timings[0].as_secs() < 5, "{:?}", timings[0]);
    assert!(timings[2].as_secs() < 5, "{:?}", timings[2]);
}
