//! The watch loop is woken by link writes, not a poll timer: with no store
//! change a tick runs no store query (configs, transcript and cursor come from
//! the previous read), and a new turn still wakes it and is queued once.

use super::config::{processor_node, write_processor, AutoProcessorConfig};
use super::events::{next_event_matching, subscribe, AutoProcessorStep, EventReceiver};
use super::watcher::{PendingTurn, WatcherState};
use crate::perspectives::interpretation::{
    ensure_interpretation_overlay_classes, gather_transcript_sparql, mint_interpretation_run,
    InterpretationRunCursor, InterpretationRunMeta, BODY_AUTHOR_TIMESTAMP_SCOPE_QUERY,
};
use crate::perspectives::interpretation_test_support::{seed_message, setup_perspective_no_llm};
use crate::perspectives::model_query::types::ModelShape;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use std::time::Duration;

/// How many times this perspective's store read a transcript: the scope
/// query, or a read of what it gained from added links (`delta_read`).
fn transcript_queries(p: &PerspectiveInstance) -> usize {
    p.sparql_store
        .queries_run()
        .iter()
        .filter(|q| is_transcript_read(q))
        .count()
}

/// Every transcript read selects `?speaker`; no config or cursor read does.
fn is_transcript_read(query: &str) -> bool {
    query.contains("?speaker")
}

/// The rows every transcript read of this store returned so far.
fn transcript_rows(p: &PerspectiveInstance) -> usize {
    p.sparql_store
        .query_rows_run()
        .iter()
        .filter(|(q, _)| is_transcript_read(q))
        .map(|(_, rows)| rows)
        .sum()
}

/// Every store read: SPARQL queries and link index scans.
fn all_queries(p: &PerspectiveInstance) -> usize {
    p.sparql_store.queries_run().len() + p.sparql_store.link_scans_run()
}

fn config(
    processor_id: &str,
    debounce_ms: i64,
    source_window_ms: Option<i64>,
) -> AutoProcessorConfig {
    AutoProcessorConfig {
        processor_id: processor_id.into(),
        source_scope_query: BODY_AUTHOR_TIMESTAMP_SCOPE_QUERY.into(),
        interpretation_classes: vec!["ns://Task".into()],
        debounce_ms,
        batch_min: 1,
        batch_max: 32,
        claim_ttl_ms: 60_000,
        source_window_ms,
        ..Default::default()
    }
}

/// Retire `ids` for `processor_id` the way a won pass does: a run whose
/// `sources` name them, stamped `ran_at`.
async fn mint_run(
    p: &mut PerspectiveInstance,
    ctx: &crate::agent::AgentContext,
    run_id: &str,
    processor_id: &str,
    ids: Vec<String>,
    ran_at: i64,
) {
    ensure_interpretation_overlay_classes(p, ctx)
        .await
        .expect("overlay classes");
    mint_interpretation_run(
        p,
        &InterpretationRunMeta {
            run_id: run_id.into(),
            model: "m".into(),
            prompt_version: "p".into(),
            ran_at: ran_at.to_string(),
            debug_prompt: None,
            debug_response: None,
        },
        Some(&InterpretationRunCursor {
            processor: processor_node(processor_id),
            sources: ids,
        }),
        None,
        ctx,
    )
    .await
    .expect("mint run");
}

async fn turn_ids(p: &PerspectiveInstance) -> Vec<PendingTurn> {
    gather_transcript_sparql(p, BODY_AUTHOR_TIMESTAMP_SCOPE_QUERY)
        .await
        .expect("gather")
        .iter()
        .map(PendingTurn::from_transcript)
        .collect()
}

fn pending_texts(watcher: &WatcherState, processor_id: &str) -> Vec<String> {
    watcher
        .pending_for(processor_id)
        .map(|e| e.items.iter().map(|t| t.text.clone()).collect())
        .unwrap_or_default()
}

/// The staging symptom: most perspectives declare no processor, yet every tick
/// asked the store whether the class is registered. After the first tick, a
/// perspective whose links did not change is not queried again.
#[tokio::test]
async fn a_tick_without_link_changes_queries_nothing_when_no_processor_is_declared() {
    let (p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();

    assert!(!p
        .run_auto_processor_tick(&mut watcher, now_ms, &ctx)
        .await
        .polls_at_base_rate());
    let after_first = all_queries(&p);
    for i in 1..=5 {
        assert!(!p
            .run_auto_processor_tick(&mut watcher, now_ms + i * 60_000, &ctx)
            .await
            .polls_at_base_rate());
    }
    assert_eq!(
        all_queries(&p),
        after_first,
        "no link changed, so no tick after the first may query the store"
    );
}

/// With a processor declared and a turn waiting out its debounce (the loop's
/// base-rate case), unchanged links mean no transcript, cursor or config
/// query. A new turn is read on the next tick, and queued once.
#[tokio::test]
async fn a_tick_rereads_the_transcript_only_after_a_link_change() {
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "first",
        "ns://body",
    )
    .await;
    // Longer than the test: the batch never drains, so no pass runs.
    write_processor(&mut p, &config("gated", 600_000, None), Some(false), &ctx)
        .await
        .expect("write_processor");

    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    assert!(p
        .run_auto_processor_tick(&mut watcher, now_ms, &ctx)
        .await
        .polls_at_base_rate());
    assert_eq!(
        transcript_queries(&p),
        1,
        "the first tick reads the transcript"
    );
    let after_first = all_queries(&p);

    for i in 1..=10 {
        assert!(
            p.run_auto_processor_tick(&mut watcher, now_ms + i * 500, &ctx)
                .await
                .polls_at_base_rate(),
            "the turn is still waiting"
        );
    }
    assert_eq!(
        all_queries(&p),
        after_first,
        "ten ticks without a link change ran store queries"
    );
    assert_eq!(pending_texts(&watcher, "gated"), vec!["first"]);

    seed_message(
        &mut p,
        &ctx,
        "msg://2",
        "did:key:alice",
        "second",
        "ns://body",
    )
    .await;
    p.run_auto_processor_tick(&mut watcher, now_ms + 6_000, &ctx)
        .await;
    assert_eq!(transcript_queries(&p), 2, "a link change reads it again");
    p.run_auto_processor_tick(&mut watcher, now_ms + 6_500, &ctx)
        .await;
    assert_eq!(transcript_queries(&p), 2, "once");
    assert_eq!(
        pending_texts(&watcher, "gated"),
        vec!["first", "second"],
        "each turn is queued once"
    );
}

/// Reusing the last read must keep what a fresh read gives: only turns no
/// run has consumed are queued, and both windows (turn timestamp and the
/// run's `ran_at`) are applied at the tick's own `now_ms`, so a run that ages
/// out of the window frees its turns without any link changing. Consumed
/// turns are kept without their text, so freeing one reads the transcript
/// once more.
#[tokio::test]
async fn reused_reads_queue_only_new_turns_and_follow_the_window() {
    const WINDOW: i64 = 60_000;
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(&mut p, &ctx, "msg://1", "did:key:alice", "old", "ns://body").await;
    write_processor(
        &mut p,
        &config("windowed", 600_000, Some(WINDOW)),
        Some(false),
        &ctx,
    )
    .await
    .expect("write_processor");

    let now_ms = chrono::Utc::now().timestamp_millis();
    let old = turn_ids(&p).await;
    assert_eq!(old.len(), 1);
    // A run that consumed "old", stamped half a window ago.
    mint_run(
        &mut p,
        &ctx,
        "run-old",
        "windowed",
        vec![old[0].id.clone()],
        now_ms - WINDOW / 2,
    )
    .await;

    let mut watcher = WatcherState::new();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert!(
        pending_texts(&watcher, "windowed").is_empty(),
        "a consumed turn is not queued"
    );

    seed_message(&mut p, &ctx, "msg://2", "did:key:alice", "new", "ns://body").await;
    p.run_auto_processor_tick(&mut watcher, now_ms + 1, &ctx)
        .await;
    assert_eq!(
        pending_texts(&watcher, "windowed"),
        vec!["new"],
        "only the turn added since the run is queued"
    );
    let reads = all_queries(&p);

    // No link changes from here on. Past `ran_at + WINDOW` the run no longer
    // counts, while "old" (stamped now) is still inside the window: it is
    // queued again, as a fresh read would queue it. The kept read holds no
    // text for a consumed turn, so this costs one transcript read.
    let transcript_reads = transcript_queries(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + WINDOW / 2 + 1_000, &ctx)
        .await;
    assert_eq!(pending_texts(&watcher, "windowed"), vec!["new", "old"]);
    assert_eq!(
        transcript_queries(&p),
        transcript_reads + 1,
        "a consumed turn coming back is read again, once"
    );
    assert_eq!(all_queries(&p), reads + 1, "and nothing else is read");
    let reads = all_queries(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + WINDOW / 2 + 1_500, &ctx)
        .await;
    assert_eq!(all_queries(&p), reads, "the next tick reuses that read");

    // A run that consumed both turns, and a watcher that starts after it:
    // nothing to queue. Past `ran_at + WINDOW` the run no longer counts, but
    // both turns are older than the window by then, so the reused read
    // queues neither.
    let both: Vec<String> = turn_ids(&p).await.into_iter().map(|t| t.id).collect();
    assert_eq!(both.len(), 2);
    // `turn_ids` runs the scope query too; count the ticks' reads from here.
    let transcript_reads = transcript_queries(&p);
    mint_run(&mut p, &ctx, "run-both", "windowed", both, now_ms + 5_000).await;
    let mut late = WatcherState::new();
    p.run_auto_processor_tick(&mut late, now_ms + 5_000, &ctx)
        .await;
    assert!(pending_texts(&late, "windowed").is_empty());
    let late_reads = all_queries(&p);
    p.run_auto_processor_tick(&mut late, now_ms + 5_000 + WINDOW + 1, &ctx)
        .await;
    assert!(
        pending_texts(&late, "windowed").is_empty(),
        "turns older than the window are not queued from a reused read"
    );
    assert_eq!(
        all_queries(&p),
        late_reads,
        "the late watcher reads once, then reuses it"
    );

    assert_eq!(
        transcript_queries(&p),
        transcript_reads + 1,
        "only the late watcher's first tick (after the new run) read the transcript again"
    );
}

/// A perspective with one turn, "first", that `processor_id` (debounce 50 ms)
/// has already consumed, and its watch loop running: the loop has nothing to
/// do until a link changes. Returns once the loop's first pass has read the
/// transcript, with the transcript reads before that pass.
async fn a_watch_loop_with_its_turn_consumed(
    processor_id: &str,
) -> (
    PerspectiveInstance,
    Vec<ModelShape>,
    crate::agent::AgentContext,
    tokio::task::JoinHandle<()>,
    usize,
) {
    let (mut p, shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "first",
        "ns://body",
    )
    .await;
    write_processor(&mut p, &config(processor_id, 50, None), Some(false), &ctx)
        .await
        .expect("write_processor");
    let first = turn_ids(&p).await;
    let now_ms = chrono::Utc::now().timestamp_millis();
    mint_run(
        &mut p,
        &ctx,
        "run-1",
        processor_id,
        vec![first[0].id.clone()],
        now_ms,
    )
    .await;
    let before = transcript_queries(&p);

    let looping = p.clone();
    let loop_ctx = ctx.clone();
    let handle = tokio::spawn(async move { looping.auto_processor_watch_loop(loop_ctx).await });

    let deadline = tokio::time::Instant::now() + Duration::from_secs(5);
    while transcript_queries(&p) == before {
        assert!(
            tokio::time::Instant::now() < deadline,
            "the loop's first pass never read the transcript"
        );
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
    (p, shapes, ctx, handle, before)
}

/// A new turn on `p`, as a write that wakes its loop: the loop reads it and
/// queues it alone (the batch holds no turn it consumed before), and teardown
/// then ends the loop promptly. `rx` was subscribed before the write.
async fn a_new_turn_wakes_the_loop_and_is_queued_alone(
    p: &mut PerspectiveInstance,
    ctx: &crate::agent::AgentContext,
    rx: &mut EventReceiver,
    processor_id: &str,
    wait: Duration,
    handle: tokio::task::JoinHandle<()>,
) {
    let uuid = p.uuid.clone();
    seed_message(p, ctx, "msg://2", "did:key:alice", "second", "ns://body").await;
    let second = turn_ids(p)
        .await
        .into_iter()
        .find(|t| t.text == "second")
        .expect("second turn");
    let ready = next_event_matching(rx, wait, |e| {
        e.perspective_uuid == uuid
            && e.processor_id == processor_id
            && e.step == AutoProcessorStep::BatchReady
    })
    .await
    .unwrap_or_else(|| panic!("the new turn did not wake the loop within {wait:?}"));
    assert_eq!(
        ready.item_ids,
        vec![second.id.clone()],
        "the batch is the new turn alone"
    );

    p.teardown_background_tasks().await;
    tokio::time::timeout(Duration::from_secs(2), handle)
        .await
        .expect("teardown ends the loop promptly")
        .expect("loop task");
}

/// The loop itself: after its first pass it sleeps while no link changes
/// (the poll it replaced re-read the transcript at 0.5 s, 1.5 s, 3.5 s, …),
/// wakes for a new turn, queues it once, and ends promptly on teardown.
/// Counts reads over a 3 s window, so it runs in the nightly;
/// `a_new_turn_wakes_the_idle_watch_loop` checks the wakeup on PRs.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn the_watch_loop_sleeps_until_a_link_changes() {
    let (mut p, _shapes, ctx, handle, before) = a_watch_loop_with_its_turn_consumed("looped").await;
    let mut rx = subscribe().await;

    tokio::time::sleep(Duration::from_secs(3)).await;
    assert_eq!(
        transcript_queries(&p),
        before + 1,
        "no link changed, yet the idle loop read the transcript again"
    );

    a_new_turn_wakes_the_loop_and_is_queued_alone(
        &mut p,
        &ctx,
        &mut rx,
        "looped",
        Duration::from_secs(3),
        handle,
    )
    .await;
}

/// An idle loop (its turn consumed, no write since its first pass) wakes for
/// a new turn, queues that turn alone, and ends on teardown. With no write
/// the loop waits `AUTO_PROCESSOR_IDLE_FALLBACK_MS` (60 s), so a batch within
/// 20 s is the write's wakeup.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_new_turn_wakes_the_idle_watch_loop() {
    let (mut p, _shapes, ctx, handle, _) = a_watch_loop_with_its_turn_consumed("woken").await;
    let mut rx = subscribe().await;
    a_new_turn_wakes_the_loop_and_is_queued_alone(
        &mut p,
        &ctx,
        &mut rx,
        "woken",
        Duration::from_secs(20),
        handle,
    )
    .await;
}

/// Writes that add no turn (reactions, other agents' outputs, claims, a peer
/// syncing) wake an idle loop, but they must not make it read more often than
/// the idle back-off it replaced: a write-woken tick waits out the back-off
/// (doubling from the base tick up to 4 s) since the last read that found the
/// store changed. Here an unrelated link lands every 100 ms for 3 s; the
/// reads must be at least the first back-off step (1 s) apart.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn unrelated_writes_do_not_make_an_idle_loop_read_more_often_than_the_back_off() {
    use crate::types::{Link, LinkStatus};

    let (mut p, _shapes, ctx, handle, _) = a_watch_loop_with_its_turn_consumed("busy").await;
    let mut reads = vec![tokio::time::Instant::now()];
    let mut seen = transcript_queries(&p);

    let start = tokio::time::Instant::now();
    let mut i = 0;
    while start.elapsed() < Duration::from_secs(3) {
        p.add_link(
            Link {
                source: "note://reactions".into(),
                predicate: Some("ns://reaction".into()),
                target: format!("literal:string:r{i}"),
            },
            LinkStatus::Local,
            None,
            &ctx,
        )
        .await
        .expect("unrelated link");
        i += 1;
        tokio::time::sleep(Duration::from_millis(100)).await;
        let now = transcript_queries(&p);
        if now > seen {
            reads.extend(std::iter::repeat_n(tokio::time::Instant::now(), now - seen));
            seen = now;
        }
    }

    let gaps: Vec<u128> = reads
        .windows(2)
        .map(|w| (w[1] - w[0]).as_millis())
        .collect();
    println!(
        "{} transcript reads in ~3 s of unrelated writes, gaps {gaps:?} ms",
        reads.len()
    );
    assert!(
        reads.len() <= 3,
        "{} transcript reads in ~3 s of unrelated writes (gaps {gaps:?} ms); \
         the back-off allows at most 3",
        reads.len()
    );
    assert!(
        gaps.iter().all(|g| *g >= 800),
        "reads closer than the first back-off step: gaps {gaps:?} ms"
    );

    p.teardown_background_tasks().await;
    tokio::time::timeout(Duration::from_secs(2), handle)
        .await
        .expect("teardown ends the loop promptly")
        .expect("loop task");
}

/// The kept transcript holds text only for turns that may still be queued: a
/// consumed turn is kept as its id and timestamp.
#[tokio::test]
async fn a_kept_transcript_holds_no_text_for_consumed_turns() {
    use super::watcher::CachedTurn;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "done",
        "ns://body",
    )
    .await;
    seed_message(
        &mut p,
        &ctx,
        "msg://2",
        "did:key:alice",
        "open",
        "ns://body",
    )
    .await;
    let cfg = config("lean", 600_000, None);
    write_processor(&mut p, &cfg, Some(false), &ctx)
        .await
        .expect("write_processor");
    let turns = turn_ids(&p).await;
    let done = turns.iter().find(|t| t.text == "done").expect("done turn");
    let now_ms = chrono::Utc::now().timestamp_millis();
    mint_run(
        &mut p,
        &ctx,
        "run-done",
        "lean",
        vec![done.id.clone()],
        now_ms,
    )
    .await;

    let mut watcher = WatcherState::new();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    let (kept_at, kept) = watcher
        .reads
        .transcript(&cfg)
        .expect("the tick kept its read");
    assert_eq!(kept_at, p.sparql_store.write_generation());
    assert_eq!(kept.len(), 2);
    for turn in kept.iter() {
        match turn {
            CachedTurn::Consumed { id, .. } => assert_eq!(id, &done.id),
            CachedTurn::Full(t) => assert_eq!(t.text, "open"),
        }
    }
    assert!(kept
        .iter()
        .any(|t| matches!(t, CachedTurn::Consumed { .. })));
    assert_eq!(pending_texts(&watcher, "lean"), vec!["open"]);
}

/// Hand `watcher` a kept read of `n` pending turns, as if the store had
/// answered them at the current generation, and tick twice over it: the
/// first tick queues them (every id is new), the second re-records them as
/// the loop does at every tick (every id is a duplicate). Returns the id
/// comparisons the queue's duplicate check made in each tick.
async fn id_comparisons_in_two_ticks_over(n: usize) -> (u64, u64) {
    use super::watcher::id_comparisons;

    let (p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    let cfg = config("many", 600_000, None);
    let generation = p.sparql_store.write_generation();
    let mut watcher = WatcherState::new();
    watcher.reads.set_configs(generation, vec![cfg.clone()]);
    watcher
        .reads
        .set_processed(&cfg.processor_id, generation, Vec::new());
    let turns = (0..n)
        .map(|i| PendingTurn {
            id: format!("{i:016x}"),
            speaker: "did:key:alice".into(),
            text: format!("turn {i}"),
            timestamp: format!("2026-11-17T10:00:00.{i:06}Z"),
        })
        .collect();
    watcher
        .reads
        .set_transcript(&cfg, generation, turns, |_, _| true)
        .expect("kept transcript");

    let now_ms = chrono::Utc::now().timestamp_millis();
    let before = id_comparisons();
    assert!(p
        .run_auto_processor_tick(&mut watcher, now_ms, &ctx)
        .await
        .polls_at_base_rate());
    let first = id_comparisons() - before;
    let before = id_comparisons();
    assert!(p
        .run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await
        .polls_at_base_rate());
    let second = id_comparisons() - before;
    assert_eq!(
        watcher.pending_for("many").map(|e| e.items.len()),
        Some(n),
        "every turn is queued once"
    );
    (first, second)
}

/// A tick records every queueable turn of the kept transcript again, so the
/// cost of recording one must not grow with the queue: over 50k pending
/// turns (a large space with no model) the duplicate check scanned the
/// queue, and a tick made N²/2 id comparisons. Counted, not timed, and
/// counted as comparisons of queued ids, not as calls: the second tick finds
/// every id already queued, so it must compare at least one id per turn (the
/// check goes through the queue's id set), and at most two (a lookup, not a
/// scan). At 5k and at 50k alike.
#[tokio::test]
async fn a_tick_over_50k_kept_turns_records_them_in_linear_time() {
    for n in [5_000usize, 50_000] {
        let (first, second) = id_comparisons_in_two_ticks_over(n).await;
        let n = n as u64;
        println!(
            "{n} pending turns: {first} id comparisons queueing them, {second} re-recording them"
        );
        assert!(
            first <= n,
            "{first} id comparisons to queue {n} new turns; a lookup of a new id compares next to none"
        );
        assert!(
            (n..=2 * n).contains(&second),
            "{second} id comparisons to re-record {n} queued turns; \
             the duplicate check must look each up in the queue's id set, \
             about one comparison per turn"
        );
    }
}

/// Josh's profile, part 3: on an executor with no model a processor's turns
/// stay pending forever, and a pending tick polled at the base rate (0.5 s)
/// forever, in every loop of the space. With no model a tick drains nothing,
/// keeps the turns queued, and reports `NoModel`, which backs the loop off to
/// the idle delay. Once a model is there, the next tick drains the batch.
#[tokio::test]
async fn with_no_model_pending_turns_back_off_to_the_idle_delay() {
    use super::watcher::test_hooks::{PassHooks, HOOKS};
    use super::watcher::{
        next_tick_delay_ms, TickOutcome, AUTO_PROCESSOR_IDLE_TICK_MAX_MS, AUTO_PROCESSOR_TICK_MS,
    };

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "first",
        "ns://body",
    )
    .await;
    write_processor(&mut p, &config("modelless", 50, None), Some(false), &ctx)
        .await
        .expect("write_processor");

    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    let no_model = PassHooks {
        no_model: std::sync::Arc::new(std::sync::atomic::AtomicBool::new(true)),
        ..Default::default()
    };
    HOOKS
        .scope(no_model, async {
            let mut floor = AUTO_PROCESSOR_TICK_MS;
            // Past the debounce from the second tick on: a batch is ready.
            for i in 0..6 {
                let outcome = p
                    .run_auto_processor_tick(&mut watcher, now_ms + i * 500, &ctx)
                    .await;
                assert_eq!(outcome, TickOutcome::NoModel, "tick {i}");
                floor = next_tick_delay_ms(floor, outcome.polls_at_base_rate());
            }
            assert_eq!(
                floor, AUTO_PROCESSOR_IDLE_TICK_MAX_MS,
                "with no model the loop backs off to the idle delay"
            );
        })
        .await;
    assert_eq!(
        pending_texts(&watcher, "modelless"),
        vec!["first"],
        "nothing is drained without a model; the turn stays queued"
    );

    // A model is there (the hooks' default): the batch drains at once.
    let outcome = p
        .run_auto_processor_tick(&mut watcher, now_ms + 3_000, &ctx)
        .await;
    assert_eq!(outcome, TickOutcome::Pending);
    assert!(
        pending_texts(&watcher, "modelless").is_empty(),
        "the first tick with a model drains the waiting batch"
    );
}

/// The loop itself, with no model and a turn pending: after the tick that
/// finds no model it waits for a write or the idle fallback, instead of
/// ticking every 0.5 s. Counted by how often a tick asked for a model.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn with_no_model_the_watch_loop_stops_polling() {
    use super::watcher::test_hooks::{PassHooks, HOOKS};
    use std::sync::atomic::Ordering;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "first",
        "ns://body",
    )
    .await;
    write_processor(&mut p, &config("modelless", 50, None), Some(false), &ctx)
        .await
        .expect("write_processor");

    let hooks = PassHooks {
        no_model: std::sync::Arc::new(std::sync::atomic::AtomicBool::new(true)),
        ..Default::default()
    };
    let checks = hooks.model_checks.clone();
    let looping = p.clone();
    let loop_ctx = ctx.clone();
    let handle = tokio::spawn(HOOKS.scope(hooks, async move {
        looping.auto_processor_watch_loop(loop_ctx).await
    }));

    let deadline = tokio::time::Instant::now() + Duration::from_secs(5);
    while checks.load(Ordering::Relaxed) == 0 {
        assert!(
            tokio::time::Instant::now() < deadline,
            "the loop's first tick never asked for a model"
        );
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
    tokio::time::sleep(Duration::from_secs(3)).await;
    let ticks = checks.load(Ordering::Relaxed);
    println!("{ticks} ticks in ~3 s with a turn pending and no model");
    assert_eq!(
        ticks, 1,
        "with no model and no write the loop ticked {ticks} times in ~3 s; \
         polling at 0.5 s would be about 6"
    );

    p.teardown_background_tasks().await;
    tokio::time::timeout(Duration::from_secs(2), handle)
        .await
        .expect("teardown ends the loop promptly")
        .expect("loop task");
}

/// A body link signed by `signer` at `at`, as a peer's link arrives.
fn body_link(
    signer: &crate::agent::signatures::TestSigner,
    msg: &str,
    text: &str,
    at: chrono::DateTime<chrono::Utc>,
) -> crate::types::LinkExpression {
    let data = crate::types::Link {
        source: msg.into(),
        predicate: Some("ns://body".into()),
        target: format!("literal:string:{text}"),
    }
    .normalize();
    let signed = signer.sign_at(data, at);
    crate::types::LinkExpression {
        author: signed.author,
        timestamp: signed.timestamp,
        data: signed.data,
        proof: signed.proof,
        status: Some(crate::types::LinkStatus::Local),
    }
}

/// The ids of the kept transcript, and of a fresh read of the same query:
/// a read brought up to date from added links must hold the same turns.
async fn kept_and_fresh_ids(
    p: &PerspectiveInstance,
    watcher: &WatcherState,
    cfg: &AutoProcessorConfig,
) -> (Vec<String>, Vec<String>) {
    let (_, kept) = watcher.reads.transcript(cfg).expect("a kept read");
    let mut kept: Vec<String> = kept.iter().map(|t| t.id().to_string()).collect();
    let mut fresh: Vec<String> = gather_transcript_sparql(p, &cfg.source_scope_query)
        .await
        .expect("fresh read")
        .iter()
        .map(|t| PendingTurn::from_transcript(t).id)
        .collect();
    kept.sort();
    kept.dedup();
    fresh.sort();
    fresh.dedup();
    (kept, fresh)
}

/// Josh's profile, part 2: in a busy conversation every write moves the
/// store's generation, so with turns pending each tick read all N turns
/// again. After the first read, a tick reads only what the links added since
/// can add: a new message is one row, an unrelated link none.
#[tokio::test]
async fn a_write_after_the_first_read_reads_only_the_new_turns() {
    const N: usize = 200;
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    for i in 0..N {
        seed_message(
            &mut p,
            &ctx,
            &format!("msg://{i}"),
            "did:key:alice",
            &format!("turn {i}"),
            "ns://body",
        )
        .await;
    }
    let cfg = config("delta", 600_000, None);
    write_processor(&mut p, &cfg, Some(false), &ctx)
        .await
        .expect("write_processor");

    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    let rows = transcript_rows(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert_eq!(
        transcript_rows(&p) - rows,
        N,
        "the first tick reads every turn"
    );

    seed_message(
        &mut p,
        &ctx,
        "msg://new",
        "did:key:alice",
        "new",
        "ns://body",
    )
    .await;
    let rows = transcript_rows(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await;
    assert_eq!(
        transcript_rows(&p) - rows,
        1,
        "a tick after a new message reads that message, not all {} turns",
        N + 1
    );
    let pending = pending_texts(&watcher, "delta");
    assert_eq!(pending.len(), N + 1);
    assert_eq!(pending.last().map(String::as_str), Some("new"));

    p.add_link(
        crate::types::Link {
            source: "note://reactions".into(),
            predicate: Some("ns://reaction".into()),
            target: "literal:string:r".into(),
        },
        crate::types::LinkStatus::Local,
        None,
        &ctx,
    )
    .await
    .expect("unrelated link");
    let rows = transcript_rows(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + 1_000, &ctx)
        .await;
    assert_eq!(
        transcript_rows(&p) - rows,
        0,
        "an unrelated link adds no row"
    );

    let (kept, fresh) = kept_and_fresh_ids(&p, &watcher, &cfg).await;
    assert_eq!(kept, fresh, "the merged read holds what a full read holds");
}

/// A turn that arrives late, stamped before every turn already read (a peer's
/// link syncing in), is read from what was added, not missed for being old.
#[tokio::test]
async fn a_late_turn_with_an_older_timestamp_is_read_from_the_links_added() {
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    for i in 0..20 {
        seed_message(
            &mut p,
            &ctx,
            &format!("msg://{i}"),
            "did:key:alice",
            &format!("turn {i}"),
            "ns://body",
        )
        .await;
    }
    let cfg = config("late", 600_000, None);
    write_processor(&mut p, &cfg, Some(false), &ctx)
        .await
        .expect("write_processor");
    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;

    let signer = crate::agent::signatures::TestSigner::generate();
    let yesterday = chrono::Utc::now() - chrono::Duration::days(1);
    p.sparql_store
        .add_link(&body_link(&signer, "msg://late", "late", yesterday))
        .expect("a peer's link");
    let rows = transcript_rows(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await;
    assert_eq!(transcript_rows(&p) - rows, 1, "only the late turn is read");
    assert_eq!(
        pending_texts(&watcher, "late").last().map(String::as_str),
        Some("late"),
        "the late turn is queued"
    );
    let (kept, fresh) = kept_and_fresh_ids(&p, &watcher, &cfg).await;
    assert_eq!(kept, fresh);
}

/// WE's scope query (a channel's messages, directly or in a thread, flagged
/// as input): an old message enters the scope when its thread link lands
/// after its body. The row is read from the added link, though no new turn
/// link was written.
#[tokio::test]
async fn a_link_that_brings_an_old_message_into_scope_is_read_from_the_links_added() {
    const SCOPE: &str = r#"SELECT ?speaker ?text ?timestamp WHERE {
  { <ns://chan> <ns://child> ?m . }
  UNION
  { <ns://chan> <ns://child> ?line . ?line <ns://thread> ?m . }
  ?m <ns://flag> <ns://text-block> .
  ?m <ns://source> ?source .
  FILTER(?source IN ("input", "typed"))
  ?m <ns://body> ?text .
  ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?m <ns://body> ?text )>> .
  ?r <ad4m://ontology/author> ?speaker .
  ?r <ad4m://ontology/timestamp> ?timestamp .
}
ORDER BY ?timestamp"#;
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    let link = |s: &str, pr: &str, t: &str| crate::types::Link {
        source: s.into(),
        predicate: Some(pr.into()),
        target: t.into(),
    };
    let mut links = vec![
        link("ns://chan", "ns://child", "msg://1"),
        link("ns://chan", "ns://child", "line://1"),
    ];
    for m in ["msg://1", "msg://2"] {
        links.push(link(m, "ns://flag", "ns://text-block"));
        links.push(link(m, "ns://source", "literal:string:input"));
        links.push(link(m, "ns://body", &format!("literal:string:{m}")));
    }
    for l in links {
        p.add_link(l, crate::types::LinkStatus::Local, None, &ctx)
            .await
            .expect("link");
    }
    let cfg = AutoProcessorConfig {
        source_scope_query: SCOPE.into(),
        ..config("we", 600_000, None)
    };
    write_processor(&mut p, &cfg, Some(false), &ctx)
        .await
        .expect("write_processor");
    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert_eq!(pending_texts(&watcher, "we"), vec!["msg://1"]);

    p.add_link(
        link("line://1", "ns://thread", "msg://2"),
        crate::types::LinkStatus::Local,
        None,
        &ctx,
    )
    .await
    .expect("thread link");
    let reads = transcript_queries(&p);
    let rows = transcript_rows(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await;
    assert_eq!(pending_texts(&watcher, "we"), vec!["msg://1", "msg://2"]);
    assert_eq!(transcript_queries(&p) - reads, 1);
    assert_eq!(
        transcript_rows(&p) - rows,
        1,
        "only the message it brought in"
    );
    assert!(
        p.sparql_store
            .queries_run()
            .last()
            .is_some_and(|q| q.contains("VALUES")),
        "a read of what the thread link added, not the scope query"
    );
    let (kept, fresh) = kept_and_fresh_ids(&p, &watcher, &cfg).await;
    assert_eq!(kept, fresh);
}

/// A removal (a deleted message, or the old half of an edit) may take rows
/// away, which a read of what was added cannot see: the tick reads the whole
/// transcript again, and the kept read no longer holds the removed turn.
#[tokio::test]
async fn a_removal_reads_the_whole_transcript_again() {
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    let signer = crate::agent::signatures::TestSigner::generate();
    let start = chrono::Utc::now() - chrono::Duration::minutes(10);
    let links: Vec<_> = (0..10)
        .map(|i| {
            body_link(
                &signer,
                &format!("msg://{i}"),
                &format!("turn {i}"),
                start + chrono::Duration::seconds(i),
            )
        })
        .collect();
    for l in &links {
        p.sparql_store.add_link(l).expect("link");
    }
    let cfg = config("removal", 600_000, None);
    write_processor(&mut p, &cfg, Some(false), &ctx)
        .await
        .expect("write_processor");
    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;

    p.sparql_store.remove_link(&links[3]).expect("remove");
    let rows = transcript_rows(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await;
    assert_eq!(transcript_rows(&p) - rows, 9, "a full read");
    let (kept, fresh) = kept_and_fresh_ids(&p, &watcher, &cfg).await;
    assert_eq!(kept, fresh);
    assert_eq!(kept.len(), 9);

    // Added links after that are read from the log again.
    p.sparql_store
        .add_link(&body_link(
            &signer,
            "msg://10",
            "turn 10",
            chrono::Utc::now(),
        ))
        .expect("link");
    let rows = transcript_rows(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + 1_000, &ctx)
        .await;
    assert_eq!(transcript_rows(&p) - rows, 1);
}

/// A long run of writes that are not additions (removals, here of a link the
/// store does not hold) keeps the store's write log bounded, and the tick
/// after them reads the whole transcript.
#[tokio::test]
async fn a_long_run_of_removals_keeps_the_write_log_bounded_and_the_next_tick_reads_in_full() {
    use crate::perspectives::write_log::WRITE_LOG_MAX_ENTRIES;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    let signer = crate::agent::signatures::TestSigner::generate();
    let start = chrono::Utc::now() - chrono::Duration::minutes(10);
    for i in 0..10 {
        p.sparql_store
            .add_link(&body_link(
                &signer,
                &format!("msg://{i}"),
                &format!("turn {i}"),
                start + chrono::Duration::seconds(i),
            ))
            .expect("link");
    }
    let cfg = config("bounded", 600_000, None);
    write_processor(&mut p, &cfg, Some(false), &ctx)
        .await
        .expect("write_processor");
    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;

    let ghost = body_link(&signer, "msg://ghost", "never stored", start);
    for _ in 0..3 * WRITE_LOG_MAX_ENTRIES {
        p.sparql_store.remove_link(&ghost).expect("remove");
    }
    assert!(
        p.sparql_store.write_log_entries() <= WRITE_LOG_MAX_ENTRIES,
        "{} log entries after {} removals",
        p.sparql_store.write_log_entries(),
        3 * WRITE_LOG_MAX_ENTRIES
    );
    let rows = transcript_rows(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await;
    assert_eq!(transcript_rows(&p) - rows, 10, "the tick reads in full");
}

/// Josh's open question 1 and Lal's P2-2: a loop waiting after a `NoModel`
/// tick also waits on the AI service's readiness watch, so a model
/// configured while turns wait is used at once, not after the 60 s
/// fallback or the next write.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_model_becoming_ready_wakes_a_loop_waiting_for_one() {
    use super::watcher::test_hooks::{PassHooks, HOOKS};
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Arc;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "first",
        "ns://body",
    )
    .await;
    write_processor(&mut p, &config("awaiting", 50, None), Some(false), &ctx)
        .await
        .expect("write_processor");

    let no_model = Arc::new(AtomicBool::new(true));
    let readiness = Arc::new(tokio::sync::watch::Sender::new(0u64));
    let hooks = PassHooks {
        no_model: no_model.clone(),
        model_readiness: Some(readiness.clone()),
        ..Default::default()
    };
    let checks = hooks.model_checks.clone();
    let uuid = p.uuid.clone();
    let mut rx = subscribe().await;
    let looping = p.clone();
    let loop_ctx = ctx.clone();
    let handle = tokio::spawn(HOOKS.scope(hooks, async move {
        looping.auto_processor_watch_loop(loop_ctx).await
    }));

    let deadline = tokio::time::Instant::now() + Duration::from_secs(5);
    while checks.load(Ordering::Relaxed) == 0 {
        assert!(
            tokio::time::Instant::now() < deadline,
            "the loop's first tick never asked for a model"
        );
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
    // Let the loop settle into its idle wait.
    tokio::time::sleep(Duration::from_millis(700)).await;
    assert_eq!(checks.load(Ordering::Relaxed), 1);

    // A model is configured. No link is written.
    no_model.store(false, Ordering::Relaxed);
    let configured = tokio::time::Instant::now();
    readiness.send_modify(|g| *g += 1);
    next_event_matching(&mut rx, Duration::from_millis(1_500), |e| {
        e.perspective_uuid == uuid
            && e.processor_id == "awaiting"
            && e.step == AutoProcessorStep::BatchReady
    })
    .await
    .expect("the waiting batch drains within 1.5 s of the model, not 60 s");
    println!(
        "batch ready {:?} after the model was configured",
        configured.elapsed()
    );

    p.teardown_background_tasks().await;
    tokio::time::timeout(Duration::from_secs(2), handle)
        .await
        .expect("teardown ends the loop promptly")
        .expect("loop task");
}

/// Lal's P2-3: a turn that arrives late, stamped before the turns already
/// read, must sit where a fresh read of the scope query (`ORDER BY
/// ?timestamp`) puts it, so turns are queued, and batched, in the same order.
/// The turns are held back (deferred) until all four are read, so the queue
/// is built from the transcript's order alone: watcher A reads three turns,
/// then merges the late one; watcher B reads all four at once.
#[tokio::test]
async fn a_late_older_turn_is_merged_where_a_fresh_read_puts_it() {
    use super::watcher::turn_id;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    let signer = crate::agent::signatures::TestSigner::generate();
    let start = chrono::Utc::now() - chrono::Duration::minutes(10);
    let links: Vec<_> = (0..4)
        .map(|i| {
            body_link(
                &signer,
                &format!("msg://{i}"),
                &format!("turn {i}"),
                start + chrono::Duration::seconds(i),
            )
        })
        .collect();
    let ids: Vec<String> = links
        .iter()
        .enumerate()
        .map(|(i, l)| turn_id(&l.author, &format!("turn {i}"), &l.timestamp))
        .collect();
    // Turns 1 to 3 first; turn 0, the oldest, arrives late.
    for l in &links[1..] {
        p.sparql_store.add_link(l).expect("link");
    }
    let cfg = config("ordered", 600_000, None);
    write_processor(&mut p, &cfg, Some(false), &ctx)
        .await
        .expect("write_processor");

    let now_ms = chrono::Utc::now().timestamp_millis();
    let mut merged = WatcherState::new();
    merged.defer_turns("ordered", &ids, now_ms, 10_000);
    p.run_auto_processor_tick(&mut merged, now_ms, &ctx).await;

    p.sparql_store.add_link(&links[0]).expect("the late turn");
    p.run_auto_processor_tick(&mut merged, now_ms + 500, &ctx)
        .await;
    assert!(
        p.sparql_store
            .queries_run()
            .last()
            .is_some_and(|q| q.contains("VALUES")),
        "the late turn was merged from a read of what was added"
    );

    let mut fresh = WatcherState::new();
    fresh.defer_turns("ordered", &ids, now_ms, 10_000);
    p.run_auto_processor_tick(&mut fresh, now_ms + 500, &ctx)
        .await;

    let order = |w: &WatcherState| -> Vec<String> {
        let (_, turns) = w.reads.transcript(&cfg).expect("a kept read");
        turns.iter().map(|t| t.id().to_string()).collect()
    };
    assert_eq!(order(&merged), ids, "the merged read is in timestamp order");
    assert_eq!(order(&merged), order(&fresh));

    // The deferral ends: both queue the four turns in transcript order.
    for w in [&mut merged, &mut fresh] {
        p.run_auto_processor_tick(w, now_ms + 20_000, &ctx).await;
    }
    let queued = |w: &WatcherState| -> Vec<String> {
        w.pending_for("ordered")
            .map(|e| e.items.iter().map(|t| t.id.clone()).collect())
            .unwrap_or_default()
    };
    assert_eq!(queued(&merged), ids);
    assert_eq!(queued(&merged), queued(&fresh));
    let drain = AutoProcessorConfig {
        debounce_ms: 0,
        batch_max: 2,
        ..cfg.clone()
    };
    let batch_ids = |b: Option<Vec<PendingTurn>>| -> Vec<String> {
        b.expect("a batch").into_iter().map(|t| t.id).collect()
    };
    assert_eq!(
        batch_ids(merged.drain_ready_batch(&drain, now_ms + 20_500)),
        batch_ids(fresh.drain_ready_batch(&drain, now_ms + 20_500)),
        "the first FIFO batch is the fresh read's"
    );
}

async fn one_turn(processor_id: &str) -> (PerspectiveInstance, crate::agent::AgentContext, i64) {
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    write_processor(
        &mut p,
        &config(processor_id, 600_000, None),
        Some(false),
        &ctx,
    )
    .await
    .expect("write_processor");
    (p, ctx, chrono::Utc::now().timestamp_millis())
}

async fn wait_until(mut ready: impl FnMut() -> bool, limit: Duration) -> bool {
    let start = std::time::Instant::now();
    while start.elapsed() < limit {
        if ready() {
            return true;
        }
        tokio::time::sleep(Duration::from_millis(10)).await;
    }
    ready()
}

/// The transcript read must not run on the Tokio worker. A current-thread
/// runtime sleeps 30ms while that read is held; the sleep ends inside the
/// hold, and the read's thread is not the runtime's.
///
/// To reproduce the pre-fix failure, run prepare on the calling worker.
/// In `prepare_reads`, call `prepare_inner` directly under `EvalStop::none()`
/// and do not `spawn_blocking`. The 30 ms timer then fires only after the
/// hold releases, and `query_thread` is the runtime thread.
#[tokio::test(flavor = "current_thread")]
async fn prepare_read_does_not_block_the_runtime_timer() {
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::Stage;

    let runtime_thread = std::thread::current().id();
    let (p, ctx, now_ms) = one_turn("timer").await;
    let _guard = probe::install(
        Park::Only(Stage::Source),
        Hold::UntilRelease {
            limit: Duration::from_secs(5),
        },
        None,
        None,
    );
    let mut watcher = WatcherState::new();
    let tick = tokio::spawn(async move {
        p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
        (p, watcher)
    });
    assert!(
        wait_until(|| probe::hold_start().is_some(), Duration::from_secs(2)).await,
        "the transcript read did not start"
    );
    tokio::time::sleep(Duration::from_millis(30)).await;
    assert!(
        probe::hold_end().is_none(),
        "the hold ended before the runtime timer was checked"
    );
    assert_ne!(
        probe::query_thread(),
        Some(runtime_thread),
        "the transcript read ran on the runtime thread"
    );
    probe::set_pass();
    tokio::time::timeout(Duration::from_secs(5), tick)
        .await
        .expect("the tick ends")
        .expect("tick task");
}

/// Four prepares at once share two read slots. One tick holds one slot for
/// the whole read, so the overlap is the number of ticks, not the number of
/// queries inside a tick.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn at_most_two_prepare_reads_run_at_once() {
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::read_slot_count;

    let mut ready = Vec::new();
    for i in 0..4 {
        let (p, ctx, now_ms) = one_turn(&format!("cap-{i}")).await;
        let context = if i % 2 == 0 {
            ctx
        } else {
            crate::agent::AgentContext::managed(format!("did:key:z{i}"))
        };
        ready.push((p, context, now_ms));
    }
    let _guard = probe::install(
        Park::All,
        Hold::UntilRelease {
            limit: Duration::from_secs(8),
        },
        None,
        None,
    );
    let mut tasks = Vec::new();
    for (p, ctx, now_ms) in ready {
        tasks.push(tokio::spawn(async move {
            let mut watcher = WatcherState::new();
            p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
        }));
    }
    let cap = read_slot_count();
    assert!(
        wait_until(|| probe::current() == cap, Duration::from_secs(8)).await,
        "the read slots did not fill: current {} peak {} entered {} cap {cap}",
        probe::current(),
        probe::peak(),
        probe::entered()
    );
    assert!(
        probe::peak() <= cap,
        "peak {} passed the read cap {cap}",
        probe::peak()
    );
    drop(_guard);
    for task in tasks {
        tokio::time::timeout(Duration::from_secs(10), task)
            .await
            .expect("tick ends")
            .expect("tick task");
    }
    assert!(
        probe::peak() <= cap,
        "peak {} passed the read cap {cap} after the ticks ended",
        probe::peak()
    );
}

/// Aborting a tick cancels the read it is inside. The slot stays taken until
/// that read leaves `query_internal`, so another tick cannot start one.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn aborting_a_prepare_cancels_the_read_and_holds_the_slot() {
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::{available_permits, read_slot_count};
    use crate::perspectives::sparql_store::eval_count;

    let cap = read_slot_count();
    let mut ready = Vec::new();
    for i in 0..cap {
        ready.push(one_turn(&format!("abort-{i}")).await);
    }
    let (extra_p, extra_ctx, extra_now) = one_turn("abort-extra").await;
    let baseline = eval_count::running();
    let _guard = probe::install(
        Park::All,
        Hold::UntilRelease {
            limit: Duration::from_secs(8),
        },
        None,
        None,
    );
    let mut tasks = Vec::new();
    for (p, ctx, now_ms) in ready {
        tasks.push(tokio::spawn(async move {
            let mut watcher = WatcherState::new();
            p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
        }));
    }
    assert!(
        wait_until(|| probe::current() == cap, Duration::from_secs(5)).await,
        "the read slots did not fill: current {} cap {cap}",
        probe::current()
    );
    let entered = probe::entered();
    let extra = tokio::spawn(async move {
        let mut watcher = WatcherState::new();
        extra_p
            .run_auto_processor_tick(&mut watcher, extra_now, &extra_ctx)
            .await;
    });
    tasks.remove(0).abort();
    assert!(
        wait_until(probe::stopping, Duration::from_secs(2)).await,
        "aborting the tick did not stop the read it was inside"
    );
    assert!(
        probe::stopping_while_running(),
        "the stop was recorded after the eval had already ended"
    );
    tokio::time::sleep(Duration::from_millis(100)).await;
    assert_eq!(
        probe::entered(),
        entered,
        "a tick started a read while the aborted one still held the slot"
    );
    assert_eq!(available_permits(), 0, "the aborted read released its slot");
    probe::set_pass();
    tokio::time::timeout(Duration::from_secs(10), extra)
        .await
        .expect("extra tick ends")
        .expect("extra tick");
    for task in tasks {
        tokio::time::timeout(Duration::from_secs(10), task)
            .await
            .expect("tick ends")
            .expect("tick task");
    }
    assert!(
        wait_until(|| eval_count::running() == baseline, Duration::from_secs(3)).await,
        "the aborted read did not leave query_internal"
    );
    assert_eq!(eval_count::running(), baseline);
    assert!(
        probe::entered() > entered,
        "the extra tick never entered a read"
    );
}

async fn deadline_then_queues(stage: super::read_offload::Stage, processor_id: &str) {
    use super::read_offload::probe::{self, Hold, Park};
    use super::watcher::TickOutcome;
    use crate::perspectives::sparql_store::eval_count;

    let (p, ctx, now_ms) = one_turn(processor_id).await;
    let baseline = eval_count::running();
    let _guard = probe::install(
        Park::Only(stage),
        Hold::Timed(Duration::from_millis(500)),
        None,
        Some((stage, Duration::from_millis(80))),
    );
    let mut watcher = WatcherState::new();
    let outcome = p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert!(
        probe::saw_stop() && probe::stop_was_deadline(),
        "stage {stage:?} did not stop on its deadline (saw {} deadline {})",
        probe::saw_stop(),
        probe::stop_was_deadline()
    );
    assert_eq!(eval_count::running(), baseline);
    assert!(
        pending_texts(&watcher, processor_id).is_empty(),
        "a stopped read queued a turn"
    );
    match stage {
        super::read_offload::Stage::Config => {
            assert!(watcher
                .reads
                .configs(p.sparql_store.write_generation())
                .is_none());
            assert_eq!(outcome, TickOutcome::Idle);
        }
        super::read_offload::Stage::Cursor => {
            assert!(watcher
                .reads
                .processed(processor_id, p.sparql_store.write_generation())
                .is_none());
        }
        super::read_offload::Stage::Source => {
            assert!(watcher
                .reads
                .transcript(&config(processor_id, 600_000, None))
                .is_none());
        }
    }
    drop(_guard);
    p.run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await;
    assert_eq!(pending_texts(&watcher, processor_id), vec!["hello"]);
}

#[tokio::test]
async fn a_config_read_deadline_does_not_keep_a_partial_config() {
    deadline_then_queues(super::read_offload::Stage::Config, "deadline-config").await;
}

#[tokio::test]
async fn a_cursor_read_deadline_does_not_keep_a_partial_cursor() {
    deadline_then_queues(super::read_offload::Stage::Cursor, "deadline-cursor").await;
}

#[tokio::test]
async fn a_source_read_deadline_does_not_keep_a_partial_transcript() {
    deadline_then_queues(super::read_offload::Stage::Source, "deadline-source").await;
}

/// Restores the previous global query deadline, including an unset config.
struct QueryDeadline {
    prev: Option<crate::config::Ad4mConfig>,
}

impl QueryDeadline {
    fn secs(secs: u64) -> Self {
        let mut slot = crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner());
        let prev = slot.clone();
        let mut config = prev.clone().unwrap_or_default();
        config.query_deadline_secs = Some(secs);
        *slot = Some(config);
        Self { prev }
    }
}

impl Drop for QueryDeadline {
    fn drop(&mut self) {
        let mut slot = crate::config::GLOBAL_AD4M_CONFIG
            .lock()
            .unwrap_or_else(|e| e.into_inner());
        *slot = self.prev.clone();
    }
}

/// A tick waiting for a read slot must still queue its turn once a slot
/// frees. The deadline starts when the stage opens, after the permit.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_queued_prepare_does_not_spend_its_deadline_waiting_for_a_slot() {
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::{available_permits, read_slot_count};

    let _deadline = QueryDeadline::secs(1);
    let cap = read_slot_count();
    let mut holders = Vec::new();
    for i in 0..cap {
        holders.push(one_turn(&format!("queue-hold-{i}")).await);
    }
    let (victim_p, victim_ctx, victim_now) = one_turn("queue-victim").await;
    let _guard = probe::install(
        Park::All,
        Hold::UntilRelease {
            limit: Duration::from_secs(8),
        },
        None,
        None,
    );
    let mut tasks = Vec::new();
    for (p, ctx, now_ms) in holders {
        tasks.push(tokio::spawn(async move {
            let mut watcher = WatcherState::new();
            p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
        }));
    }
    assert!(
        wait_until(
            || probe::current() == cap && available_permits() == 0,
            Duration::from_secs(5)
        )
        .await,
        "the read slots did not fill: current {} permits {}",
        probe::current(),
        available_permits()
    );
    let victim = tokio::spawn(async move {
        let mut watcher = WatcherState::new();
        victim_p
            .run_auto_processor_tick(&mut watcher, victim_now, &victim_ctx)
            .await;
        watcher
    });
    // Longer than the 1s deadline, so a gate armed before the permit fires
    // while this tick is still queued.
    tokio::time::sleep(Duration::from_secs(3)).await;
    probe::set_pass();
    let watcher = tokio::time::timeout(Duration::from_secs(5), victim)
        .await
        .expect("victim tick ends")
        .expect("victim task");
    assert_eq!(pending_texts(&watcher, "queue-victim"), vec!["hello"]);
    for task in tasks {
        let _ = tokio::time::timeout(Duration::from_secs(5), task).await;
    }
}

/// Time spent on an earlier stage does not come out of a later stage's
/// deadline. Each stage's budget starts when that stage opens.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn earlier_stage_reads_do_not_spend_a_later_stage_deadline() {
    use super::read_offload::probe::{self, Hold};

    let _deadline = QueryDeadline::secs(2);
    let (p, ctx, now_ms) = one_turn("stage-budget").await;
    let _guard =
        probe::install_holding_each_stage_once(Hold::Timed(Duration::from_millis(1500)), None);
    let mut watcher = WatcherState::new();
    tokio::time::timeout(
        Duration::from_secs(8),
        p.run_auto_processor_tick(&mut watcher, now_ms, &ctx),
    )
    .await
    .expect("tick ends");
    assert_eq!(pending_texts(&watcher, "stage-budget"), vec!["hello"]);
}

/// A tick dropped while it waits for a shape must give the read slot back.
/// The class has a type link and no stored shape. A hard-wired class in
/// that state reads as empty at once, so the test sets
/// `force_shape_sync_wait` and the tick takes the shape wait. The predicate
/// is `rdf:type`: `rdf://type` is not the type IRI and the class scan misses it.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_dropped_tick_releases_its_read_slot_while_the_shape_wait_sleeps() {
    use super::read_offload::available_permits;
    use crate::types::{Link, LinkStatus};
    use std::sync::atomic::Ordering;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    p.force_shape_sync_wait.store(true, Ordering::SeqCst);
    p.add_links(
        vec![Link {
            source: "ad4m://AutoProcessor".into(),
            predicate: Some("rdf:type".into()),
            target: "ad4m://SubjectClass".into(),
        }],
        LinkStatus::Shared,
        None,
        &ctx,
    )
    .await
    .expect("register the class without a shape");
    let before = available_permits();
    let sleeps = crate::perspectives::perspective_instance::shape_wait_sleeps();
    let tick = tokio::spawn(async move {
        let mut watcher = WatcherState::new();
        let now_ms = chrono::Utc::now().timestamp_millis();
        p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    });
    assert!(
        wait_until(
            || crate::perspectives::perspective_instance::shape_wait_sleeps() > sleeps,
            Duration::from_secs(5),
        )
        .await,
        "the tick did not enter the shape wait"
    );
    tick.abort();
    assert!(
        wait_until(|| available_permits() == before, Duration::from_secs(1)).await,
        "the dropped tick kept its read slot while the shape wait slept"
    );
}

/// Teardown that lands after the reads, and before a drain, ends the tick
/// idle. The recorded turn stays queued.
#[tokio::test]
async fn a_teardown_after_the_reads_does_not_drain() {
    use super::watcher::TickOutcome;
    use std::sync::atomic::Ordering;

    let (p, ctx, now_ms) = one_turn("teardown-before").await;
    p.is_teardown.store(true, Ordering::Release);
    let mut watcher = WatcherState::new();
    let outcome = p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert_eq!(outcome, TickOutcome::Idle);
    assert_eq!(pending_texts(&watcher, "teardown-before"), vec!["hello"]);
}

/// Teardown during the model check, after the reads returned, ends the tick
/// idle. The batch is ready and stays queued.
#[tokio::test]
async fn a_teardown_during_the_model_check_does_not_drain() {
    use super::watcher::test_hooks::{PassHooks, HOOKS};
    use super::watcher::TickOutcome;
    use std::sync::atomic::Ordering;
    use std::sync::Arc;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    write_processor(
        &mut p,
        &config("teardown-model", 50, None),
        Some(false),
        &ctx,
    )
    .await
    .expect("write_processor");
    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    let first = p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert_eq!(first, TickOutcome::Pending);
    assert_eq!(pending_texts(&watcher, "teardown-model"), vec!["hello"]);

    let flag = p.is_teardown.clone();
    let hooks = PassHooks {
        on_model_check: Some(Arc::new(move || {
            flag.store(true, Ordering::Release);
        })),
        ..Default::default()
    };
    let outcome = HOOKS
        .scope(
            hooks,
            p.run_auto_processor_tick(&mut watcher, now_ms + 3_000, &ctx),
        )
        .await;
    assert_eq!(outcome, TickOutcome::Idle);
    assert_eq!(pending_texts(&watcher, "teardown-model"), vec!["hello"]);
}

/// Teardown during the model check, when the executor has no model, is
/// still idle. The tick must not report `NoModel` for a perspective that
/// is going away.
#[tokio::test]
async fn a_teardown_during_a_model_miss_is_idle() {
    use super::watcher::test_hooks::{PassHooks, HOOKS};
    use super::watcher::TickOutcome;
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Arc;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    write_processor(
        &mut p,
        &config("teardown-nomodel", 0, None),
        Some(false),
        &ctx,
    )
    .await
    .expect("write_processor");
    let flag = p.is_teardown.clone();
    let hooks = PassHooks {
        no_model: Arc::new(AtomicBool::new(true)),
        on_model_check: Some(Arc::new(move || {
            flag.store(true, Ordering::Release);
        })),
        ..Default::default()
    };
    let mut watcher = WatcherState::new();
    let now_ms = unix_now_ms();
    let outcome = HOOKS
        .scope(hooks, p.run_auto_processor_tick(&mut watcher, now_ms, &ctx))
        .await;
    assert_eq!(
        outcome,
        TickOutcome::Idle,
        "teardown during a model miss returned {outcome:?}"
    );
}

/// A read that fails after teardown, with a turn still queued, ends idle.
/// `Finished(Pending)` must not skip the teardown check.
#[tokio::test]
async fn a_teardown_during_a_failed_read_is_idle() {
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::Stage;
    use super::watcher::TickOutcome;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    write_processor(
        &mut p,
        &config("teardown-fail", 600_000, None),
        Some(false),
        &ctx,
    )
    .await
    .expect("write_processor");
    let mut watcher = WatcherState::new();
    let now_ms = unix_now_ms();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert_eq!(pending_texts(&watcher, "teardown-fail"), vec!["hello"]);
    // A new link misses the transcript cache, so this tick reads the source
    // and the probe can stop that read.
    seed_message(
        &mut p,
        &ctx,
        "msg://2",
        "did:key:alice",
        "again",
        "ns://body",
    )
    .await;

    p.is_teardown
        .store(true, std::sync::atomic::Ordering::Release);
    let _guard = probe::install(
        Park::Only(Stage::Source),
        Hold::Timed(Duration::from_millis(200)),
        None,
        Some((Stage::Source, Duration::from_millis(40))),
    );
    let outcome = p
        .run_auto_processor_tick(&mut watcher, now_ms + 1_000, &ctx)
        .await;
    assert_eq!(
        outcome,
        TickOutcome::Idle,
        "a failed read after teardown returned {outcome:?}"
    );
    assert_eq!(pending_texts(&watcher, "teardown-fail"), vec!["hello"]);
}

/// A successful read of an empty queue is idle, including when no model is
/// configured. It is not `NoModel`: nothing is waiting on an LLM.
#[tokio::test]
async fn an_empty_queue_is_idle_without_a_model() {
    use super::watcher::test_hooks::{PassHooks, HOOKS};
    use super::watcher::TickOutcome;
    use std::sync::atomic::AtomicBool;
    use std::sync::Arc;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    write_processor(&mut p, &config("empty-idle", 0, None), Some(false), &ctx)
        .await
        .expect("write_processor");
    let now_ms = unix_now_ms();
    let hello = turn_ids(&p)
        .await
        .into_iter()
        .find(|turn| turn.text == "hello")
        .expect("hello turn");
    mint_run(
        &mut p,
        &ctx,
        "already",
        "empty-idle",
        vec![hello.id],
        now_ms,
    )
    .await;
    let hooks = PassHooks {
        no_model: Arc::new(AtomicBool::new(true)),
        ..Default::default()
    };
    let mut watcher = WatcherState::new();
    let outcome = HOOKS
        .scope(hooks, p.run_auto_processor_tick(&mut watcher, now_ms, &ctx))
        .await;
    assert_eq!(
        outcome,
        TickOutcome::Idle,
        "nothing queued reported {outcome:?}"
    );
    assert!(
        !watcher.waiting_for_model,
        "an empty queue was marked as waiting for a model"
    );
}

/// A processor whose read failed still has a queue. A sibling whose read
/// succeeded and queued nothing must not turn that into `NoModel`.
#[tokio::test]
async fn a_failed_read_with_a_queue_stays_pending_without_a_model() {
    use super::read_offload::probe::{self, Hold};
    use super::read_offload::Stage;
    use super::watcher::test_hooks::{PassHooks, HOOKS};
    use super::watcher::TickOutcome;
    use std::sync::atomic::AtomicBool;
    use std::sync::Arc;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    write_processor(
        &mut p,
        &config("a-queued", 600_000, None),
        Some(false),
        &ctx,
    )
    .await
    .expect("write_processor");
    let mut empty = config("b-empty", 600_000, None);
    empty.source_scope_query = r#"SELECT ?speaker ?text ?timestamp WHERE {
  ?m <ns://nobody> ?text .
  ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?m <ns://nobody> ?text )>> .
  ?r <ad4m://ontology/author> ?speaker .
  ?r <ad4m://ontology/timestamp> ?timestamp .
}"#
    .into();
    write_processor(&mut p, &empty, Some(false), &ctx)
        .await
        .expect("write empty processor");
    let mut watcher = WatcherState::new();
    let now_ms = unix_now_ms();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert_eq!(pending_texts(&watcher, "a-queued"), vec!["hello"]);
    assert!(pending_texts(&watcher, "b-empty").is_empty());
    // A new link misses both transcripts, so this tick reads each source.
    seed_message(
        &mut p,
        &ctx,
        "msg://2",
        "did:key:alice",
        "again",
        "ns://body",
    )
    .await;

    let hooks = PassHooks {
        no_model: Arc::new(AtomicBool::new(true)),
        ..Default::default()
    };
    // `a-queued` sorts first, so it is the held source read and it fails.
    // `b-empty` is the next source read: it succeeds and queues nothing.
    let _guard = probe::install_holding_each_stage_once(
        Hold::Timed(Duration::from_millis(200)),
        Some((Stage::Source, Duration::from_millis(40))),
    );
    let outcome = HOOKS
        .scope(
            hooks,
            p.run_auto_processor_tick(&mut watcher, now_ms + 1_000, &ctx),
        )
        .await;
    assert_eq!(
        outcome,
        TickOutcome::Pending,
        "a queued turn behind a failed read reported {outcome:?}"
    );
    assert_eq!(pending_texts(&watcher, "a-queued"), vec!["hello"]);
}

/// A source deadline while recording one processor skips that processor.
/// A sibling that already prepared still drains. The parent's cancel is
/// what ends the whole tick.
#[tokio::test]
async fn a_source_deadline_while_recording_does_not_block_a_sibling() {
    use super::read_offload::probe;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    for id in ["sib-a", "sib-b"] {
        write_processor(&mut p, &config(id, 0, None), Some(false), &ctx)
            .await
            .expect("write_processor");
    }
    let mut rx = subscribe().await;
    // Loop 1 is sib-a (it prepares). Loop 2 is sib-b: its stage stop fires
    // as a deadline before it records, and the parent stays open.
    let _expire = probe::ExpireRecordGuard::on_loop(2);
    let mut watcher = WatcherState::new();
    p.run_auto_processor_tick(&mut watcher, unix_now_ms(), &ctx)
        .await;
    let events = drain_events(&mut rx);
    let batch_ready = |id: &str| {
        events
            .iter()
            .any(|event| event.processor_id == id && event.step == AutoProcessorStep::BatchReady)
    };
    assert!(
        batch_ready("sib-a"),
        "the processor that prepared did not drain: {events:?}"
    );
    assert!(
        !batch_ready("sib-b"),
        "the processor whose recording stopped still drained: {events:?}"
    );
}

/// A backoff defers from the clock when the pass backs off. The tick's
/// start time can already be older than `claim_ttl_ms`.
#[tokio::test]
async fn a_backoff_defers_from_the_pass_clock() {
    use super::claim::{batch_key, write_claim};

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    let mut cfg = config("defer-clock", 0, None);
    cfg.claim_ttl_ms = 1_000;
    write_processor(&mut p, &cfg, Some(false), &ctx)
        .await
        .expect("write_processor");
    let hello = turn_ids(&p)
        .await
        .into_iter()
        .find(|turn| turn.text == "hello")
        .expect("hello turn");
    let real_now = unix_now_ms();
    write_claim(
        &mut p,
        "defer-clock",
        &batch_key(&[hello.id.clone()]),
        "aaa:peer",
        real_now + 60_000,
        &ctx,
    )
    .await
    .expect("peer claim");
    let mut rx = subscribe().await;
    let mut watcher = WatcherState::new();
    // Older than the claim TTL, so `now_ms + claim_ttl_ms` is already past.
    p.run_auto_processor_tick(&mut watcher, real_now - 5_000, &ctx)
        .await;
    let events = drain_events(&mut rx);
    let backed_off = events.iter().any(|event| {
        event.processor_id == "defer-clock" && event.step == AutoProcessorStep::BackedOff
    });
    assert!(backed_off, "the live peer did not win: {events:?}");
    assert!(
        watcher.is_deferred("defer-clock", &hello.id, unix_now_ms()),
        "the backoff deferral already expired with the tick clock"
    );
}

/// The prepare stop and the inline flag are bound for one poll. A yield
/// on the same thread must not publish them to the next task.
#[tokio::test(flavor = "current_thread")]
async fn a_yield_does_not_publish_the_prepare_stop() {
    use crate::perspectives::sparql_store::{
        prepare_locals, queries_inline, read_stopped, BoundStop, EvalStop,
    };
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::Arc;

    let stop = EvalStop::cancelled();
    let saw = Arc::new(AtomicBool::new(false));
    let flag = saw.clone();
    let watcher = tokio::spawn(async move {
        if read_stopped() || queries_inline() {
            flag.store(true, Ordering::Release);
        }
    });
    prepare_locals(async {
        let _bound = BoundStop::bind(&stop);
        tokio::task::yield_now().await;
        assert!(read_stopped(), "the stage lost its stop after it resumed");
        assert!(
            queries_inline(),
            "the prepare lost its inline flag after it resumed"
        );
    })
    .await;
    watcher.await.expect("watcher");
    assert!(
        !saw.load(Ordering::Acquire),
        "a yielded prepare left its stop or inline flag on the thread"
    );
}

/// Teardown during the first awaited pass must not drain the next config.
/// A check before the loop has already passed.
#[tokio::test]
async fn a_teardown_during_the_first_pass_does_not_drain_the_next() {
    use super::watcher::test_hooks::{PassHooks, HOOKS};
    use super::watcher::TickOutcome;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::Arc;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    for id in ["teardown-a", "teardown-b"] {
        write_processor(&mut p, &config(id, 0, None), Some(false), &ctx)
            .await
            .expect("write_processor");
    }
    let started = Arc::new(AtomicUsize::new(0));
    let flag = p.is_teardown.clone();
    let count = started.clone();
    let hooks = PassHooks {
        on_pass_start: Some(Arc::new(move || {
            count.fetch_add(1, Ordering::SeqCst);
            flag.store(true, Ordering::Release);
        })),
        ..Default::default()
    };
    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    let outcome = HOOKS
        .scope(hooks, p.run_auto_processor_tick(&mut watcher, now_ms, &ctx))
        .await;
    assert_eq!(
        started.load(Ordering::SeqCst),
        1,
        "the second ready processor started a pass"
    );
    assert_eq!(outcome, TickOutcome::Idle);
    assert!(
        pending_texts(&watcher, "teardown-a").is_empty(),
        "the first pass did not drain"
    );
    assert_eq!(pending_texts(&watcher, "teardown-b"), vec!["hello"]);
}

/// Cancelling the prepare after the job has taken the watcher must not drop
/// that watcher. The lease is held outside the cancelled future, and the job
/// writes the watcher back into it.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_cancel_after_the_job_starts_keeps_a_watcher_held_outside() {
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::PrepareLease;
    use super::read_offload::Stage;
    use super::watcher::PendingTurn;

    let (p, _ctx, now_ms) = one_turn("outside").await;
    let mut watcher = WatcherState::new();
    watcher.record_item(
        "outside",
        PendingTurn {
            id: "kept-outside".into(),
            speaker: "s".into(),
            text: "outside-watcher".into(),
            timestamp: now_ms.to_string(),
        },
        now_ms,
    );
    let lease = PrepareLease::from_watcher(watcher);
    let held = lease.clone();
    let _guard = probe::install(
        Park::Only(Stage::Source),
        Hold::UntilRelease {
            limit: Duration::from_secs(8),
        },
        None,
        None,
    );
    let tick =
        tokio::spawn(async move { super::read_offload::prepare_leased(&p, &lease, now_ms).await });
    assert!(
        wait_until(|| probe::hold_start().is_some(), Duration::from_secs(3)).await,
        "the transcript read did not start"
    );
    tick.abort();
    probe::set_pass();
    let saw = wait_until(
        || {
            held.clone_watcher().is_some_and(|watcher| {
                pending_texts(&watcher, "outside")
                    .iter()
                    .any(|text| text == "outside-watcher")
            })
        },
        Duration::from_secs(3),
    )
    .await;
    assert!(
        saw,
        "the job did not write the watcher back into the lease held outside the cancelled future"
    );
}

/// A panic in the read is a failed tick. The watcher comes back, and the next
/// tick still queues the turn.
#[tokio::test]
async fn a_panicked_prepare_is_a_pending_tick() {
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::Stage;
    use super::watcher::TickOutcome;

    let (p, ctx, now_ms) = one_turn("panic").await;
    let generation = p.sparql_store.write_generation();
    let _guard = probe::install(
        Park::Only(Stage::Source),
        Hold::Timed(Duration::from_millis(50)),
        Some(Stage::Source),
        None,
    );
    let mut watcher = WatcherState::new();
    let outcome = p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert_eq!(outcome, TickOutcome::Pending);
    assert!(
        watcher.reads.configs(generation).is_some(),
        "the panic lost the watcher"
    );
    drop(_guard);
    p.run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await;
    assert_eq!(pending_texts(&watcher, "panic"), vec!["hello"]);
}

/// A link written while the transcript query is parked is not in the
/// generation captured before that query. The next tick reads again.
#[tokio::test]
async fn a_write_during_the_read_is_read_again_on_the_next_tick() {
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::Stage;

    let (p, ctx, now_ms) = one_turn("during").await;
    let writer = p.clone();
    let _guard = probe::install(
        Park::Only(Stage::Source),
        Hold::UntilRelease {
            limit: Duration::from_secs(5),
        },
        None,
        None,
    );
    let tick = tokio::spawn(async move {
        let mut watcher = WatcherState::new();
        p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
        (p, watcher, ctx)
    });
    assert!(
        wait_until(|| probe::hold_start().is_some(), Duration::from_secs(3)).await,
        "the transcript read did not start"
    );
    let signer = crate::agent::signatures::TestSigner::generate();
    writer
        .sparql_store
        .add_link(&body_link(&signer, "msg://2", "second", chrono::Utc::now()))
        .expect("write during the read");
    probe::set_pass();
    let (p, mut watcher, ctx) = tokio::time::timeout(Duration::from_secs(5), tick)
        .await
        .expect("tick ends")
        .expect("tick task");
    drop(_guard);
    let after_hold = transcript_queries(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await;
    assert!(
        transcript_queries(&p) > after_hold,
        "the next tick reused a transcript tagged with the generation from before the write"
    );
    let texts = pending_texts(&watcher, "during");
    assert!(texts.contains(&"hello".to_string()));
    assert!(texts.contains(&"second".to_string()));
}

/// `OPTIONAL` is not a monotone delta. The tick reads the whole scope query,
/// and the kept turns are the fresh read's turns.
#[tokio::test]
async fn an_optional_scope_is_read_in_full_and_matches_a_fresh_read() {
    const SCOPE: &str = r#"SELECT ?speaker ?text ?timestamp WHERE {
  ?m <ns://body> ?text .
  ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?m <ns://body> ?text )>> .
  ?r <ad4m://ontology/author> ?speaker .
  ?r <ad4m://ontology/timestamp> ?timestamp .
  OPTIONAL { ?m <ns://flag> ?flag }
}
ORDER BY ?timestamp"#;
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(&mut p, &ctx, "msg://1", "did:key:alice", "one", "ns://body").await;
    let cfg = AutoProcessorConfig {
        source_scope_query: SCOPE.into(),
        ..config("optional", 600_000, None)
    };
    write_processor(&mut p, &cfg, Some(false), &ctx)
        .await
        .expect("write_processor");
    let mut watcher = WatcherState::new();
    let now_ms = chrono::Utc::now().timestamp_millis();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    seed_message(&mut p, &ctx, "msg://2", "did:key:alice", "two", "ns://body").await;
    let before = transcript_queries(&p);
    p.run_auto_processor_tick(&mut watcher, now_ms + 500, &ctx)
        .await;
    assert_eq!(transcript_queries(&p) - before, 1);
    let last = p
        .sparql_store
        .queries_run()
        .iter()
        .rev()
        .find(|query| is_transcript_read(query))
        .expect("a transcript read")
        .clone();
    assert!(last.contains("OPTIONAL"), "the full scope query ran");
    assert!(
        !last.contains("VALUES"),
        "OPTIONAL was answered with a delta"
    );
    let (kept, fresh) = kept_and_fresh_ids(&p, &watcher, &cfg).await;
    assert_eq!(kept, fresh);
    assert_eq!(pending_texts(&watcher, "optional"), vec!["one", "two"]);
}

fn drain_events(rx: &mut EventReceiver) -> Vec<super::events::AutoProcessorEvent> {
    let mut out = Vec::new();
    while let Ok(json) = rx.try_recv() {
        if let Ok(event) = serde_json::from_str(&json) {
            out.push(event);
        }
    }
    out
}

fn unix_now_ms() -> i64 {
    crate::rt::time::SystemTime::now()
        .duration_since(crate::rt::time::UNIX_EPOCH)
        .unwrap_or_default()
        .as_millis() as i64
}

/// A cursor that stops is not a successful prepare. The sibling that did
/// prepare can drain. The failed one keeps its queue, including a turn a
/// peer run would have retired, until a later tick reads the cursor.
#[tokio::test]
async fn a_stopped_cursor_does_not_drain_while_a_sibling_does() {
    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    for id in ["fresh", "stale"] {
        write_processor(&mut p, &config(id, 5_000, None), Some(false), &ctx)
            .await
            .expect("write_processor");
    }
    let mut watcher = WatcherState::new();
    let now_ms = unix_now_ms();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert_eq!(pending_texts(&watcher, "stale"), vec!["hello"]);
    assert_eq!(pending_texts(&watcher, "fresh"), vec!["hello"]);

    let hello = turn_ids(&p)
        .await
        .into_iter()
        .find(|turn| turn.text == "hello")
        .expect("hello turn");
    mint_run(&mut p, &ctx, "run-stale", "stale", vec![hello.id], now_ms).await;

    let mut rx = subscribe().await;
    // The cursor query names this processor. A class-wide config read can
    // mention the same node, so the needle is the cursor's triple.
    let _cancel = super::read_offload::probe::cancel_on_query(
        "<ad4m://interp/processor> <ad4m://autoprocessor/stale>",
    );
    p.run_auto_processor_tick(&mut watcher, now_ms + 5_000, &ctx)
        .await;
    let events = drain_events(&mut rx);
    let batch_ready = |id: &str| {
        events
            .iter()
            .any(|event| event.processor_id == id && event.step == AutoProcessorStep::BatchReady)
    };
    assert_eq!(
        pending_texts(&watcher, "stale"),
        vec!["hello"],
        "a stopped cursor drained a turn the peer run had retired"
    );
    assert!(
        !batch_ready("stale"),
        "a stopped cursor emitted BatchReady: {events:?}"
    );
    assert!(
        pending_texts(&watcher, "fresh").is_empty(),
        "the sibling that prepared did not drain"
    );
    assert!(
        batch_ready("fresh"),
        "the sibling that prepared emitted no BatchReady: {events:?}"
    );
}

/// A source read that stops must not drain turns queued on an earlier tick,
/// and must not record the turn written while that read was failing.
#[tokio::test]
async fn a_stopped_source_does_not_drain_the_queued_turn() {
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::Stage;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    write_processor(
        &mut p,
        &config("source-gap", 5_000, None),
        Some(false),
        &ctx,
    )
    .await
    .expect("write_processor");
    let mut watcher = WatcherState::new();
    let now_ms = unix_now_ms();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    assert_eq!(pending_texts(&watcher, "source-gap"), vec!["hello"]);

    seed_message(
        &mut p,
        &ctx,
        "msg://2",
        "did:key:alice",
        "again",
        "ns://body",
    )
    .await;
    let mut rx = subscribe().await;
    let _guard = probe::install(
        Park::Only(Stage::Source),
        Hold::Timed(Duration::from_millis(500)),
        None,
        Some((Stage::Source, Duration::from_millis(80))),
    );
    p.run_auto_processor_tick(&mut watcher, now_ms + 5_000, &ctx)
        .await;
    assert_eq!(
        pending_texts(&watcher, "source-gap"),
        vec!["hello"],
        "a stopped source read drained the turn queued before it"
    );
    let events = drain_events(&mut rx);
    assert!(
        !events
            .iter()
            .any(|event| event.step == AutoProcessorStep::BatchReady),
        "a stopped source read emitted BatchReady: {events:?}"
    );
}

/// The tick clock is the one passed into the tick. A claim written with a
/// short expiry must be judged when `try_claim` runs, after a slow source
/// read, not against that earlier clock. `aaa:peer` sorts before this agent.
#[tokio::test]
async fn a_stale_tick_clock_does_not_keep_an_expired_claim() {
    use super::claim::{batch_key, write_claim};
    use super::read_offload::probe::{self, Hold, Park};
    use super::read_offload::Stage;

    let (mut p, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    seed_message(
        &mut p,
        &ctx,
        "msg://1",
        "did:key:alice",
        "hello",
        "ns://body",
    )
    .await;
    write_processor(&mut p, &config("claim-clock", 0, None), Some(false), &ctx)
        .await
        .expect("write_processor");
    let hello = turn_ids(&p)
        .await
        .into_iter()
        .find(|turn| turn.text == "hello")
        .expect("hello turn");
    let now_ms = unix_now_ms();
    write_claim(
        &mut p,
        "claim-clock",
        &batch_key(&[hello.id]),
        "aaa:peer",
        now_ms + 400,
        &ctx,
    )
    .await
    .expect("peer claim");
    let _guard = probe::install(
        Park::Only(Stage::Source),
        Hold::Timed(Duration::from_millis(900)),
        None,
        None,
    );
    let mut rx = subscribe().await;
    let mut watcher = WatcherState::new();
    p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
    let events = drain_events(&mut rx);
    let steps: Vec<_> = events
        .iter()
        .filter(|event| event.processor_id == "claim-clock")
        .map(|event| (event.step.clone(), event.detail.clone()))
        .collect();
    let backed_off = steps.iter().any(|(step, detail)| {
        *step == AutoProcessorStep::BackedOff && detail.as_deref() == Some("aaa:peer")
    });
    let claimed = steps
        .iter()
        .any(|(step, _)| *step == AutoProcessorStep::Claimed);
    assert!(
        claimed && !backed_off,
        "an expired peer still won on the tick clock: {steps:?}"
    );
}

/// A prepare that has taken a read slot but is still queued on a full
/// blocking pool must give the slot back when the tick is dropped. The pool
/// thread stays occupied until after the check, so the closure cannot have
/// run and dropped the permit itself.
#[tokio::test]
async fn dropping_a_queued_prepare_releases_its_read_slot() {
    use super::read_offload::available_permits;

    let (p, ctx, now_ms) = one_turn("queued-permit").await;
    let before = available_permits();
    assert!(before >= 1, "the read semaphore has no permits");
    let (done_tx, done_rx) = tokio::sync::oneshot::channel();
    std::thread::spawn(move || {
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            queued_prepare_on_full_pool(p, ctx, now_ms, before)
        }));
        let _ = done_tx.send(result);
    });
    let result = tokio::time::timeout(Duration::from_secs(20), done_rx)
        .await
        .expect("the queued-prepare thread did not finish")
        .expect("the queued-prepare thread dropped its reply");
    match result {
        Ok(message) if message.is_empty() => {}
        Ok(message) => panic!("{message}"),
        Err(_) => panic!("the queued-prepare thread panicked"),
    }
}

fn queued_prepare_on_full_pool(
    p: PerspectiveInstance,
    ctx: crate::agent::AgentContext,
    now_ms: i64,
    before: usize,
) -> String {
    use super::read_offload::available_permits;
    use super::read_offload::probe::{self, Hold, Park};
    use std::sync::mpsc;

    let rt = tokio::runtime::Builder::new_multi_thread()
        .worker_threads(2)
        .max_blocking_threads(1)
        .enable_all()
        .thread_name("queued-permit")
        .build()
        .expect("runtime");
    let (release_tx, release_rx) = mpsc::channel::<()>();
    let verdict = rt.block_on(async move {
        struct Release(Option<mpsc::Sender<()>>);
        impl Drop for Release {
            fn drop(&mut self) {
                probe::set_pass();
                if let Some(tx) = self.0.take() {
                    let _ = tx.send(());
                }
            }
        }
        let release = Release(Some(release_tx));
        let _guard = probe::install(
            Park::All,
            Hold::UntilRelease {
                limit: Duration::from_secs(5),
            },
            None,
            None,
        );
        let (started_tx, started_rx) = tokio::sync::oneshot::channel();
        tokio::task::spawn_blocking(move || {
            let _ = started_tx.send(());
            let _ = release_rx.recv();
        });
        if started_rx.await.is_err() {
            return "the blocking thread did not start".to_string();
        }
        let tick = tokio::spawn(async move {
            let mut watcher = WatcherState::new();
            p.run_auto_processor_tick(&mut watcher, now_ms, &ctx).await;
        });
        let queued = wait_until(
            || {
                available_permits() + 1 == before && probe::current() == 0 && probe::entered() == 0
            },
            Duration::from_secs(3),
        )
        .await;
        if !queued {
            drop(release);
            let _ = tokio::time::timeout(Duration::from_secs(5), tick).await;
            return format!(
                "the prepare did not sit queued with its slot: permits {} (before {before}) current {} entered {}",
                available_permits(),
                probe::current(),
                probe::entered()
            );
        }
        tick.abort();
        let _ = tokio::time::timeout(Duration::from_secs(2), tick).await;
        let permits = available_permits();
        // The queued closure may still hold the permit. Let it run and finish
        // before this runtime drops, or shutdown waits on the blocking thread.
        drop(release);
        let _ = wait_until(|| available_permits() == before, Duration::from_secs(5)).await;
        if permits != before {
            return format!(
                "dropping a prepare that was still queued kept the read slot: permits {permits} before {before}"
            );
        }
        String::new()
    });
    verdict
}
