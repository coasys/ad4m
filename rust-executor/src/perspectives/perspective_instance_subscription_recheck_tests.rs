//! Subscription re-checks after a write (PERF-16).
//!
//! A perspective's background loops run under one `join!` on one task
//! (`start_background_tasks`), and `check_subscribed_queries` re-runs every
//! affected subscription. These tests pin that a pass leaves that task free
//! while the store works, that independent re-checks run side by side, and
//! that each result lands on the subscription that asked for it.
//!
//! The fixture's query is slow on purpose: a filtered self-join over `n`
//! links, so one evaluation takes a measurable time.

use super::*;
use crate::agent::signatures::TestSigner;
use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
use crate::types::{Link, LinkExpression, LinkStatus};
use std::sync::atomic::AtomicBool;
use std::time::{Duration, Instant};

const SLOW_PREDICATE: &str = "ns://slow";
const SLOW_QUERY: &str = "SELECT (COUNT(*) AS ?c) WHERE { \
     ?a <ns://slow> ?x . ?b <ns://slow> ?y . FILTER(STR(?x) < STR(?y)) }";
const FAST_QUERY: &str = "SELECT ?s ?o WHERE { ?s <ns://title> ?o . }";

fn add_links(p: &PerspectiveInstance, predicate: &str, range: std::ops::Range<usize>) {
    let signer = TestSigner::generate();
    for i in range {
        let data = Link {
            source: format!("ns://node/{i}"),
            predicate: Some(predicate.to_string()),
            target: format!("literal:string:v{i:06}"),
        };
        let mut link = LinkExpression::from(signer.sign(data));
        link.status = Some(LinkStatus::Shared);
        p.sparql_store.add_link(&link).expect("add link");
    }
}

/// The median time of one evaluation of `SLOW_QUERY`.
fn slow_query_time(p: &PerspectiveInstance) -> Duration {
    let mut runs: Vec<Duration> = (0..3)
        .map(|_| {
            let started = Instant::now();
            p.sparql_query(SLOW_QUERY.into()).expect("slow query");
            started.elapsed()
        })
        .collect();
    runs.sort();
    runs[1]
}

/// Add slow-query links until one evaluation takes at least `at_least`
/// (bounded, so a very fast machine still finishes). Returns the link count
/// and the time of one evaluation.
fn grow_until_slow(p: &PerspectiveInstance, at_least: Duration) -> (usize, Duration) {
    let mut n = 0;
    let mut next = 400;
    loop {
        add_links(p, SLOW_PREDICATE, n..next);
        n = next;
        let one = slow_query_time(p);
        if one >= at_least || n >= 12_800 {
            return (n, one);
        }
        next = n * 2;
    }
}

async fn subscribe(p: &PerspectiveInstance, query: &str, count: usize) -> Vec<String> {
    let mut ids = Vec::with_capacity(count);
    for _ in 0..count {
        let (id, _, _) = p
            .subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                query.into(),
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
                None,
            )
            .await
            .expect("subscribe");
        ids.push(id);
    }
    ids
}

/// Run one pass while a sibling future on the same task ticks every 2 ms,
/// as the perspective's other loops do beside `subscribed_queries_loop`.
/// Returns the pass time and the longest the sibling went without running.
async fn pass_with_sibling(p: &PerspectiveInstance) -> (Duration, Duration) {
    let done = AtomicBool::new(false);
    // The sibling is polled first, so it is waiting on its timer when the
    // pass starts.
    let sibling = async {
        let mut last = Instant::now();
        let mut longest = Duration::ZERO;
        loop {
            sleep(Duration::from_millis(2)).await;
            longest = longest.max(last.elapsed());
            last = Instant::now();
            if done.load(Ordering::Acquire) {
                return longest;
            }
        }
    };
    let pass = async {
        let started = Instant::now();
        p.check_subscribed_queries(ChangedPredicates::CheckAll)
            .await;
        done.store(true, Ordering::Release);
        started.elapsed()
    };
    let (longest, elapsed) = tokio::join!(sibling, pass);
    (elapsed, longest)
}

async fn assert_updated(p: &PerspectiveInstance, ids: &[String], query: &str) {
    let expected = p.sparql_query(query.into()).expect("query");
    let queries = p.subscribed_queries.lock().await;
    for id in ids {
        assert_eq!(queries[id].last_result, expected, "subscription {id}");
        assert_eq!(queries[id].revision, 1, "subscription {id}");
    }
}

/// A query that no other subscription of a test shares: a pass runs
/// identical queries once, so side-by-side runs need distinct ones.
fn distinct_query(i: usize) -> String {
    FAST_QUERY.replace("?o", &format!("?o{i}"))
}

/// On dev the pass ran the store queries on the task itself: the sibling
/// stood still for the whole pass (every query, one after another). A
/// re-check is held where it starts, on its own thread; the sibling must
/// tick while it is held.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_recheck_pass_leaves_its_task_free_while_the_store_works() {
    let (p, _, _) = setup_perspective_no_llm(&[]).await;
    add_links(&p, "ns://title", 0..1);
    let ids = subscribe(&p, FAST_QUERY, 1).await;
    add_links(&p, "ns://title", 1..2);

    let gate = subscriptions::evaluations::Gate::install(&p.uuid);
    const TICKS: usize = 3;
    let pass = p.check_subscribed_queries(ChangedPredicates::CheckAll);
    // On the pass's task, as the perspective's other loops are. It opens the
    // gate once it has run TICKS times while the re-check is held.
    let sibling = async {
        gate.arrivals(1).await;
        for _ in 0..TICKS {
            sleep(Duration::from_millis(2)).await;
        }
        gate.open();
    };
    tokio::join!(pass, sibling);

    assert!(
        !gate.gave_up(),
        "the re-check was held for the whole limit: the sibling did not run while it waited"
    );
    assert_updated(&p, &ids, FAST_QUERY).await;
}

/// On dev a pass took the sum of its queries' times. Each re-check is held
/// where it starts until all of them have started: they are in progress at
/// the same time, or the gate never fills.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn independent_rechecks_run_side_by_side() {
    // Re-checks run on the subscription share (`SUB_RUN_SLOTS`), half the
    // pool: more than that cannot be in progress at once.
    let width = (subscriptions::recheck_concurrency() / 2).clamp(1, 4);
    let (p, _, _) = setup_perspective_no_llm(&[]).await;
    add_links(&p, "ns://title", 0..1);
    let mut ids = Vec::new();
    let mut queries = Vec::new();
    for i in 0..width {
        let query = distinct_query(i);
        ids.extend(subscribe(&p, &query, 1).await);
        queries.push(query);
    }
    add_links(&p, "ns://title", 1..2);

    let gate = subscriptions::evaluations::Gate::install(&p.uuid);
    let pass = p.check_subscribed_queries(ChangedPredicates::CheckAll);
    let opener = async {
        gate.arrivals(width).await;
        gate.open();
    };
    tokio::join!(pass, opener);

    assert!(
        !gate.gave_up(),
        "{width} re-checks did not all run at the same time"
    );
    for (id, query) in ids.iter().zip(&queries) {
        let expected = p.sparql_query(query.clone()).expect("query");
        let subscribed = p.subscribed_queries.lock().await;
        assert_eq!(subscribed[id].last_result, expected, "subscription {id}");
        assert_eq!(subscribed[id].revision, 1, "subscription {id}");
    }
}

/// Re-checks finish in any order; each result still lands on its own
/// subscription, and a later pass carries the newer result.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn each_result_lands_on_its_own_subscription_and_passes_stay_in_order() {
    let (p, _, _) = setup_perspective_no_llm(&[]).await;
    let (n, _) = grow_until_slow(&p, Duration::from_millis(30));
    // The slow subscriptions are registered first, the fast ones finish first.
    let slow = subscribe(&p, SLOW_QUERY, 3).await;
    let fast = subscribe(&p, FAST_QUERY, 3).await;
    add_links(&p, SLOW_PREDICATE, n..n + 1);
    add_links(&p, "ns://title", 0..1);

    p.check_subscribed_queries(ChangedPredicates::CheckAll)
        .await;
    assert_updated(&p, &slow, SLOW_QUERY).await;
    assert_updated(&p, &fast, FAST_QUERY).await;

    add_links(&p, SLOW_PREDICATE, n + 1..n + 2);
    add_links(&p, "ns://title", 1..2);
    p.check_subscribed_queries(ChangedPredicates::CheckAll)
        .await;
    let queries = p.subscribed_queries.lock().await;
    for (ids, query) in [(&slow, SLOW_QUERY), (&fast, FAST_QUERY)] {
        let newest = p.sparql_query(query.into()).expect("query");
        for id in ids {
            assert_eq!(queries[id].last_result, newest, "subscription {id}");
            assert_eq!(queries[id].revision, 2, "subscription {id}");
        }
    }
}

/// A pass collects ids and query inputs, then admits each eval on the
/// shared slots: a re-check can still be queued when the client disposes
/// its subscription and registers the id again. The queued result is the
/// dead registration's — committing it to the replacement would publish
/// one query's output as a revision of another's.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_recheck_queued_over_an_id_since_reused_commits_nothing_to_the_replacement() {
    const OLD: &str = "SELECT ?s ?o WHERE { ?s <ns://old> ?o }";
    const NEW: &str = "SELECT ?s ?o WHERE { ?s <ns://new> ?o }";
    let (p, _, _) = setup_perspective_no_llm(&[]).await;
    p.subscribe_and_query(
        &crate::perspectives::sparql_store::EvalStop::none(),
        OLD.into(),
        "s".into(),
        "c".into(),
        None,
        None,
    )
    .await
    .expect("subscribe");
    add_links(&p, "ns://old", 0..1); // the queued re-check's result differs

    let gate = subscriptions::evaluations::Gate::install(&p.uuid);
    let pass = tokio::spawn({
        let p = p.clone();
        async move {
            p.check_subscribed_queries(ChangedPredicates::CheckAll)
                .await
        }
    });
    gate.arrivals(1).await; // the re-check collected "s" and is held

    // The client disposes and re-registers the id while the eval waits.
    assert!(p.dispose_query_subscription("s", "c").await);
    let replacement_first = p.sparql_query(NEW.into()).expect("query");
    p.open_subscription(
        "s".into(),
        SubscribedQuery::new(NEW.into(), "c".into(), None, None),
        {
            let first = replacement_first.clone();
            async move { Ok(first) }
        },
    )
    .await
    .expect("re-register");
    let mut rx = get_global_pubsub().await.subscribe_events();
    gate.open();
    pass.await.unwrap();

    assert_eq!(
        p.subscription_state("s", "c").await,
        Some((0, replacement_first)),
        "the dead re-check wrote its result over the replacement"
    );
    while let Ok(event) = rx.try_recv() {
        assert!(
            event.topic != Topic::PerspectiveQuerySubscription
                || event.payload["subscriptionId"] != "s",
            "the dead re-check published on the replacement: {event:?}"
        );
    }
}

/// After a pass commits its results the updates deliver — under a fresh
/// look at the registry: a dispose and re-open of the id in between means
/// the update was the dead registration's, and publishing it would deliver
/// the dead query's revision to the replacement.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_recheck_update_of_a_since_replaced_registration_is_not_delivered() {
    const OLD: &str = "SELECT ?s ?p ?o WHERE { ?s <ns://old> ?o }";
    const NEW: &str = "SELECT ?s ?p ?o WHERE { ?s <ns://new> ?o }";
    let (p, _, _) = setup_perspective_no_llm(&[]).await;
    p.subscribe_and_query(
        &crate::perspectives::sparql_store::EvalStop::none(),
        OLD.into(),
        "s".into(),
        "c".into(),
        None,
        None,
    )
    .await
    .expect("subscribe");
    add_links(&p, "ns://old", 0..1); // the re-check's result differs

    // The pass commits, then holds where it delivers.
    let gate = subscriptions::evaluations::gate(&p.uuid, "delivery");
    let pass = tokio::spawn({
        let p = p.clone();
        async move {
            p.check_subscribed_queries(ChangedPredicates::CheckAll)
                .await
        }
    });
    gate.arrivals(1).await; // "s" committed revision 1 and waits to deliver

    // The client disposes and re-registers the id before delivery.
    assert!(p.dispose_query_subscription("s", "c").await);
    let replacement_first = p.sparql_query(NEW.into()).expect("query");
    p.open_subscription(
        "s".into(),
        SubscribedQuery::new(NEW.into(), "c".into(), None, None),
        {
            let first = replacement_first.clone();
            async move { Ok(first) }
        },
    )
    .await
    .expect("re-register");
    let mut rx = get_global_pubsub().await.subscribe_events();
    gate.open();
    pass.await.unwrap();
    assert!(!gate.gave_up(), "the pass waited out the hold");

    // A sentinel on the same channel: a write the replacement re-runs for,
    // whose row the dead registration's update does not carry.
    add_links(&p, "ns://new", 1..2);
    p.check_subscribed_queries(ChangedPredicates::CheckAll)
        .await;
    let first_update_for_s = tokio::time::timeout(Duration::from_secs(5), async {
        loop {
            let event = match rx.recv().await {
                Ok(event) => event,
                Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => continue,
                Err(e) => panic!("pubsub receiver closed: {e}"),
            };
            if event.topic == Topic::PerspectiveQuerySubscription
                && event.payload["subscriptionId"] == "s"
            {
                return event;
            }
        }
    })
    .await
    .expect("the replacement's own update never arrived");
    assert!(
        first_update_for_s.payload.to_string().contains("v000001"),
        "the dead registration's update was delivered: {first_update_for_s:?}"
    );
}

/// Pass time and the longest stall of a sibling on the same task, for 1, 10
/// and 50 subscriptions. Prints a table; run with `--ignored --nocapture`.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
#[ignore = "benchmark: prints timings"]
async fn bench_recheck_pass() {
    let (p, _, _) = setup_perspective_no_llm(&[]).await;
    let (mut n, one) = grow_until_slow(&p, Duration::from_millis(40));
    println!("one query: {one:?} over {n} links");
    println!("| subscriptions | pass | longest sibling stall |");
    println!("|---|---|---|");
    let mut ids: Vec<String> = Vec::new();
    for count in [1usize, 10, 50] {
        let more = subscribe(&p, SLOW_QUERY, count - ids.len()).await;
        ids.extend(more);
        add_links(&p, SLOW_PREDICATE, n..n + 1);
        n += 1;
        let (elapsed, longest) = pass_with_sibling(&p).await;
        println!("| {count} | {elapsed:?} | {longest:?} |");
    }
}
