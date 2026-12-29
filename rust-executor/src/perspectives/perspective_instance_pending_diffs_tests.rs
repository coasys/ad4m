//! The pending-diffs commit queue (`pending_diffs_loop`) against a scripted
//! link language, on tokio's paused clock.
//!
//! The fake language rejects every commit while it is "down" (a dead link
//! server), and while up refuses any diff that adds a link to `REFUSED`.
//! `fail_next` makes the next commits fail as if the server were briefly down.
//! Accepted links are recorded in order as `+target` / `-target`.

use super::*;
use crate::db::{link_identity, Ad4mDb};
use crate::types::{DecoratedNeighbourhoodExpression, ExpressionProof, Link, PerspectiveState};
use std::sync::atomic::AtomicUsize;

/// The fake language refuses, whenever it is up, any diff that adds a link
/// to this target.
const REFUSED: &str = "refused";

/// A diff that adds a link to this target times out (`slow_timeouts`).
const SLOW: &str = "slow";

#[derive(Default)]
struct FakeLanguage {
    attempts: AtomicUsize,
    down: AtomicBool,
    /// Fail this many of the next commits, whatever they carry.
    fail_next: AtomicUsize,
    /// Fail the commit attempt with this number (the first is 1); 0 fails none.
    fail_attempt: AtomicUsize,
    /// Time out this many of the next commits that add a link to `SLOW`.
    slow_timeouts: AtomicUsize,
    /// Serialized size of each accepted commit, in order.
    bytes: std::sync::Mutex<Vec<usize>>,
    committed: std::sync::Mutex<Vec<String>>,
    /// Links per accepted commit, in order.
    batches: std::sync::Mutex<Vec<usize>>,
    /// The links a peer holds after applying every accepted diff the way a
    /// receiver does (`persist_link_diff`): removals, then additions, a removal
    /// matching the exact link expression.
    held: std::sync::Mutex<Vec<LinkExpression>>,
}

impl FakeLanguage {
    fn commit(&self, diff: PerspectiveDiff) -> Result<Option<String>, AnyError> {
        let attempt = self.attempts.fetch_add(1, Ordering::SeqCst) + 1;
        if self.down.load(Ordering::SeqCst)
            || self.fail_attempt.load(Ordering::SeqCst) == attempt
            || self
                .fail_next
                .fetch_update(Ordering::SeqCst, Ordering::SeqCst, |n| n.checked_sub(1))
                .is_ok()
        {
            return Err(anyhow!("link server unreachable"));
        }
        if diff.additions.iter().any(|l| l.data.target == SLOW)
            && self
                .slow_timeouts
                .fetch_update(Ordering::SeqCst, Ordering::SeqCst, |n| n.checked_sub(1))
                .is_ok()
        {
            return Err(anyhow!(
                "httpFetch POST https://link.example/rooms/r/commit timed out after 10000 ms"
            ));
        }
        if diff.additions.iter().any(|l| l.data.target == REFUSED) {
            return Err(anyhow!("link server refused the diff"));
        }
        self.batches
            .lock()
            .unwrap()
            .push(diff.additions.len() + diff.removals.len());
        self.bytes
            .lock()
            .unwrap()
            .push(serde_json::to_string(&diff).unwrap().len());
        let mut committed = self.committed.lock().unwrap();
        committed.extend(diff.additions.iter().map(|l| format!("+{}", l.data.target)));
        committed.extend(diff.removals.iter().map(|l| format!("-{}", l.data.target)));
        let mut held = self.held.lock().unwrap();
        for removal in &diff.removals {
            held.retain(|l| link_identity(l) != link_identity(removal));
        }
        for addition in diff.additions {
            if !held
                .iter()
                .any(|l| link_identity(l) == link_identity(&addition))
            {
                held.push(addition);
            }
        }
        Ok(None)
    }

    fn committed(&self) -> Vec<String> {
        self.committed.lock().unwrap().clone()
    }

    fn attempts(&self) -> usize {
        self.attempts.load(Ordering::SeqCst)
    }

    /// Targets of the links a peer holds, sorted.
    fn held_targets(&self) -> Vec<String> {
        let mut targets: Vec<String> = self
            .held
            .lock()
            .unwrap()
            .iter()
            .map(|l| l.data.target.clone())
            .collect();
        targets.sort();
        targets
    }
}

/// The timestamp of the links of `link`: later than the start of any instance, so the first
/// fallback pass asks about them.
const WRITTEN_AFTER_START: &str = "2099-01-01T00:00:00.000Z";

/// A link written before the instance started: the first fallback pass does not ask about it.
const WRITTEN_BEFORE_START: &str = "2026-10-16T00:00:00.000Z";

fn link(author: &str, target: &str) -> LinkExpression {
    LinkExpression {
        author: author.to_string(),
        timestamp: WRITTEN_AFTER_START.to_string(),
        data: Link {
            source: "ad4m://self".to_string(),
            predicate: Some("ad4m://has".to_string()),
            target: target.to_string(),
        },
        proof: ExpressionProof::default(),
        status: None,
    }
}

fn add(target: &str) -> PerspectiveDiff {
    PerspectiveDiff {
        additions: vec![link("did:key:alice", target)],
        removals: vec![],
    }
}

fn remove(target: &str) -> PerspectiveDiff {
    PerspectiveDiff {
        additions: vec![],
        removals: vec![link("did:key:alice", target)],
    }
}

/// A neighbourhood perspective whose link language is `fake`.
async fn neighbourhood_perspective(fake: &Arc<FakeLanguage>) -> PerspectiveInstance {
    Ad4mDb::init_global_instance(":memory:").unwrap();
    let perspective = PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            name: Some("pending diffs".to_string()),
            shared_url: Some("neighbourhood://test".to_string()),
            neighbourhood: Some(DecoratedNeighbourhoodExpression::default()),
            state: PerspectiveState::Synced,
            owners: None,
        },
        None,
    );
    // The agent that writes the test's links is the executor's own.
    perspective
        .persisted
        .update(|h| h.owners = Some(vec!["did:key:alice".to_string()]))
        .await;
    let fake = fake.clone();
    *perspective.link_language.write().await = Some(Language::with_test_commit(
        "fake-link-language".to_string(),
        Arc::new(move |diff| fake.commit(diff)),
    ));
    perspective
}

fn enqueue(perspective: &PerspectiveInstance, diff: &PerspectiveDiff) {
    Ad4mDb::with_global_instance(|db| db.add_pending_diff(&perspective.uuid, diff)).unwrap();
}

/// Store `target`'s link as Shared, as a write through `commit` leaves it.
fn store_shared(perspective: &PerspectiveInstance, target: &str) {
    perspective
        .sparql_store
        .add_link(&LinkExpression {
            status: Some(LinkStatus::Shared),
            ..link("did:key:alice", target)
        })
        .unwrap();
}

/// `fake`'s commit, with a render that answers `remote`.
fn rendering_language(fake: &Arc<FakeLanguage>, remote: Vec<LinkExpression>) -> Language {
    let fake = fake.clone();
    Language::with_test_commit(
        "fake-link-language".to_string(),
        Arc::new(move |diff| fake.commit(diff)),
    )
    .with_test_render(Arc::new(move || {
        Ok(Some(Perspective {
            links: remote.clone(),
        }))
    }))
}

/// The remote a `missing_language` answers for.
#[derive(Default)]
struct MissingRemote {
    /// The links the remote holds.
    held: std::sync::Mutex<Vec<LinkExpression>>,
    /// The targets of each batch `missing` was asked, in order.
    asks: std::sync::Mutex<Vec<Vec<String>>>,
    /// The ask (0-based) that answers null: the language does not know the remote.
    null_at: Option<usize>,
    /// After the ask with this index, the remote gains this link (another
    /// member's commit lands between the scan and the fence).
    gains: std::sync::Mutex<Option<(usize, LinkExpression)>>,
}

impl MissingRemote {
    fn holding(held: Vec<LinkExpression>) -> Arc<Self> {
        Arc::new(MissingRemote {
            held: std::sync::Mutex::new(held),
            ..Default::default()
        })
    }

    fn missing(&self, links: &[LinkExpression]) -> Option<Vec<LinkExpression>> {
        let mut asks = self.asks.lock().unwrap();
        let ask = asks.len();
        asks.push(links.iter().map(|l| l.data.target.clone()).collect());
        if self.null_at == Some(ask) {
            return None;
        }
        let mut held = self.held.lock().unwrap();
        let answer = links
            .iter()
            .filter(|l| !held.iter().any(|h| link_identity(h) == link_identity(l)))
            .cloned()
            .collect();
        let mut gains = self.gains.lock().unwrap();
        if gains.as_ref().is_some_and(|(after, _)| *after == ask) {
            held.push(gains.take().unwrap().1);
        }
        Some(answer)
    }

    fn ask_sizes(&self) -> Vec<usize> {
        self.asks.lock().unwrap().iter().map(Vec::len).collect()
    }

    fn asked(&self, target: &str) -> bool {
        self.asks
            .lock()
            .unwrap()
            .iter()
            .any(|ask| ask.iter().any(|t| t == target))
    }
}

/// `fake`'s commit, with `perspectiveSyncMissing` answered by `remote` and a
/// `render` that fails the test: a language that answers `missing` is never
/// asked for the whole room.
fn missing_language(fake: &Arc<FakeLanguage>, remote: &Arc<MissingRemote>) -> Language {
    let fake = fake.clone();
    let remote = remote.clone();
    Language::with_test_commit(
        "fake-link-language".to_string(),
        Arc::new(move |diff| fake.commit(diff)),
    )
    .with_test_render(Arc::new(|| {
        panic!("render() called on a language that answers perspectiveSyncMissing")
    }))
    .with_test_missing(Arc::new(move |links| Ok(remote.missing(links))))
}

/// Diffs still waiting to be committed.
fn pending(perspective: &PerspectiveInstance) -> usize {
    Ad4mDb::with_global_instance(|db| db.get_pending_diffs(&perspective.uuid, None))
        .unwrap()
        .1
        .len()
}

/// Targets of the diffs taken out of the queue and kept (parked), read
/// through the export, which lists every row with its `is_pending` flag.
fn parked_targets(perspective: &PerspectiveInstance) -> Vec<String> {
    let export = Ad4mDb::with_global_instance(|db| db.export_all_to_json()).unwrap();
    export["perspective_diffs"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["perspective"] == perspective.uuid.as_str() && d["is_pending"] == false)
        .flat_map(|d| d["additions"].as_array().unwrap().clone())
        .map(|l| l["data"]["target"].as_str().unwrap().to_string())
        .collect()
}

fn start_loop(perspective: &PerspectiveInstance) -> tokio::task::JoinHandle<()> {
    let perspective = perspective.clone();
    tokio::spawn(async move { perspective.pending_diffs_loop().await })
}

/// Advance the paused clock in 100 ms steps until `done`, at most `limit`.
/// Returns the simulated time it took.
async fn run_until(limit: Duration, mut done: impl FnMut() -> bool) -> Option<Duration> {
    let start = tokio::time::Instant::now();
    while start.elapsed() < limit {
        if done() {
            return Some(start.elapsed());
        }
        tokio::time::sleep(Duration::from_millis(100)).await;
    }
    done().then(|| start.elapsed())
}

fn targets(prefix: &str, n: usize) -> Vec<String> {
    (0..n).map(|i| format!("{}{}", prefix, i)).collect()
}

#[tokio::test(start_paused = true)]
async fn a_large_queue_drains_once_the_language_recovers() {
    let fake = Arc::new(FakeLanguage::default());
    fake.down.store(true, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    let good = targets("link", 600);
    for t in &good {
        enqueue(&perspective, &add(t));
    }

    let task = start_loop(&perspective);
    // A minute of outage: nothing gets through, nothing is lost.
    tokio::time::sleep(Duration::from_secs(60)).await;
    assert!(fake.committed().is_empty());
    assert_eq!(pending(&perspective), 600);

    fake.down.store(false, Ordering::SeqCst);
    let drained = run_until(Duration::from_secs(120), || pending(&perspective) == 0).await;
    task.abort();

    assert!(
        drained.is_some(),
        "600 queued diffs must drain within 120 s of the language recovering; \
         {} still pending after {} attempts",
        pending(&perspective),
        fake.attempts()
    );
    let mut committed = fake.committed();
    committed.sort();
    let mut expected: Vec<String> = good.iter().map(|t| format!("+{}", t)).collect();
    expected.sort();
    assert_eq!(
        committed, expected,
        "every accepted diff reaches the language once"
    );
}

/// A burst of single-link commits through `commit()`, spawned as
/// `spawn_commit_and_handle_error` does, while the loop drains: every link
/// reaches the language exactly once and nothing stays queued.
#[tokio::test(start_paused = true)]
async fn a_burst_through_commit_reaches_the_language_exactly_once() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let task = start_loop(&perspective);

    let burst = targets("burst", 1500);
    let mut commits = Vec::new();
    for (i, t) in burst.iter().enumerate() {
        let p = perspective.clone();
        let diff = add(t);
        commits.push(tokio::spawn(async move { p.commit(&diff).await }));
        // About one link per millisecond, as a client adding links in a loop.
        if i % 2 == 1 {
            tokio::time::sleep(Duration::from_millis(1)).await;
        }
    }
    for c in commits {
        c.await.unwrap().unwrap();
    }
    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    task.abort();

    assert!(drained.is_some(), "{} still pending", pending(&perspective));
    let mut committed = fake.committed();
    committed.sort();
    let mut expected: Vec<String> = burst.iter().map(|t| format!("+{}", t)).collect();
    expected.sort();
    assert_eq!(
        committed.len(),
        expected.len(),
        "links reaching the language (batches: {:?})",
        fake.batches.lock().unwrap()
    );
    assert_eq!(committed, expected, "every link reaches the language once");
}

#[tokio::test(start_paused = true)]
async fn a_failing_language_is_retried_with_backoff() {
    let fake = Arc::new(FakeLanguage::default());
    fake.down.store(true, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    for t in targets("link", 10) {
        enqueue(&perspective, &add(&t));
    }

    let task = start_loop(&perspective);
    tokio::time::sleep(Duration::from_secs(600)).await;
    task.abort();

    let attempts = fake.attempts();
    // 100 ms doubling to a 30 s cap: about 9 attempts in the first minute,
    // then 2 a minute (28 in all). Each attempt makes 3 calls: the batch,
    // its oldest diff alone, the rest. Retrying every 100 ms would be
    // ~18,000 calls; without the cap the wait grows to 51.2 s and gives
    // about 60.
    assert!(
        (75..=180).contains(&attempts),
        "10 simulated minutes against a dead language made {} commit attempts",
        attempts
    );
    assert_eq!(pending(&perspective), 10, "an outage loses nothing");
}

/// The queue of commits a link language did not accept lives in the
/// executor's database, not in the language: a restart (a new instance over
/// the same database, with a new language instance) sends them, oldest
/// first, and does not send again a diff the language accepted before it.
#[tokio::test(start_paused = true)]
async fn a_restart_sends_the_diffs_the_language_did_not_accept() {
    let before = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&before).await;
    perspective.set_immediate_commits(10).await;
    perspective.commit(&add("accepted")).await.unwrap();
    before.down.store(true, Ordering::SeqCst);
    for t in ["first", "second", "third"] {
        perspective.commit(&add(t)).await.unwrap();
    }
    assert_eq!(before.committed(), vec!["+accepted"]);
    assert_eq!(
        queued_targets(&perspective),
        vec!["first", "second", "third"]
    );

    // The restart: nothing of the old instance or its language survives
    // but the database.
    let handle = perspective.persisted.snapshot();
    drop(perspective);
    let after = Arc::new(FakeLanguage::default());
    let restarted = PerspectiveInstance::new(handle, None);
    let language = after.clone();
    *restarted.link_language.write().await = Some(Language::with_test_commit(
        "fake-link-language".to_string(),
        Arc::new(move |diff| language.commit(diff)),
    ));
    let task = start_loop(&restarted);
    let drained = run_until(Duration::from_secs(30), || pending(&restarted) == 0).await;
    task.abort();

    assert!(drained.is_some(), "{} still pending", pending(&restarted));
    assert_eq!(
        after.committed(),
        vec!["+first", "+second", "+third"],
        "the restarted executor sends what was not accepted, in order, and only that"
    );
}

/// The status's outbound figures follow the queue: a failed commit queues its diff and
/// records the error; the drain empties the queue, parks the refused diff and records the
/// accepted commit in place of the error.
#[tokio::test(start_paused = true)]
async fn the_status_counts_follow_commits_and_refusals() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    perspective.set_immediate_commits(10).await;
    let empty = perspective
        .status(&crate::perspectives::sparql_store::EvalStop::none())
        .await
        .unwrap()
        .outbound;
    assert_eq!(empty, status::OutboundStatus::default());

    fake.down.store(true, Ordering::SeqCst);
    perspective.commit(&add("first")).await.unwrap();
    perspective.commit(&add(REFUSED)).await.unwrap();
    let failing = perspective
        .status(&crate::perspectives::sparql_store::EvalStop::none())
        .await
        .unwrap()
        .outbound;
    assert_eq!((failing.queued_diffs, failing.parked_diffs), (2, 0));
    assert!(failing.queued_bytes > 0);
    assert_eq!(failing.last_commit_at, None);
    assert!(
        failing
            .last_commit_error
            .as_deref()
            .is_some_and(|e| e.contains("link server unreachable")),
        "{failing:?}"
    );

    enqueue(&perspective, &add("after"));
    fake.down.store(false, Ordering::SeqCst);
    let task = start_loop(&perspective);
    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    task.abort();
    assert!(drained.is_some(), "{} still pending", pending(&perspective));

    let drained = perspective
        .status(&crate::perspectives::sparql_store::EvalStop::none())
        .await
        .unwrap()
        .outbound;
    assert_eq!(
        (
            drained.queued_diffs,
            drained.queued_bytes,
            drained.parked_diffs
        ),
        (0, 0, 1),
        "the refused diff is parked, the others went"
    );
    assert!(drained.last_commit_at.is_some());
    assert_eq!(
        drained.last_commit_error, None,
        "an accepted commit clears the error"
    );
}

/// A success resets the backoff: a second outage starts again from 100 ms
/// instead of the 30 s the first one reached.
#[tokio::test(start_paused = true)]
async fn the_backoff_starts_again_after_a_success() {
    let fake = Arc::new(FakeLanguage::default());
    fake.down.store(true, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    enqueue(&perspective, &add("first"));
    let task = start_loop(&perspective);

    tokio::time::sleep(Duration::from_secs(600)).await;
    fake.down.store(false, Ordering::SeqCst);
    run_until(Duration::from_secs(60), || pending(&perspective) == 0)
        .await
        .expect("the queue drains once the language is back");

    fake.down.store(true, Ordering::SeqCst);
    enqueue(&perspective, &add("second"));
    let before = fake.attempts();
    tokio::time::sleep(Duration::from_secs(10)).await;
    task.abort();

    let attempts = fake.attempts() - before;
    assert!(
        attempts >= 4,
        "a second outage got {} attempts in its first 10 s: the backoff did not reset",
        attempts
    );
}

/// A diff the language refuses while it accepts the others is parked (kept,
/// out of the queue), and the diffs queued before and after it still reach
/// the language, in order.
#[tokio::test(start_paused = true)]
async fn a_refused_diff_does_not_block_the_diffs_behind_it() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    enqueue(&perspective, &add("before"));
    enqueue(&perspective, &add(REFUSED));
    enqueue(&perspective, &add("after"));
    let task = start_loop(&perspective);

    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    // A later write is no longer queued behind the refused diff.
    perspective.commit(&add("later")).await.unwrap();
    task.abort();

    assert!(
        drained.is_some(),
        "{} diffs still pending after {} commit attempts",
        pending(&perspective),
        fake.attempts()
    );
    assert_eq!(fake.committed(), vec!["+before", "+after", "+later"]);
    assert_eq!(pending(&perspective), 0);
    assert_eq!(parked_targets(&perspective), vec![REFUSED]);
}

/// A diff that times out is not refused: it is never parked, even when the
/// diff after it goes through. It stays at the front of the queue and goes
/// before the diffs behind it once the server answers (#2251).
#[tokio::test(start_paused = true)]
async fn a_diff_that_times_out_is_not_parked() {
    for slow_bytes in [None, Some(MAX_COMMIT_BYTES * 9 / 10)] {
        let fake = Arc::new(FakeLanguage::default());
        fake.slow_timeouts.store(4, Ordering::SeqCst);
        let perspective = neighbourhood_perspective(&fake).await;
        let slow = match slow_bytes {
            None => add(SLOW),
            Some(bytes) => padded(SLOW, "pad", bytes),
        };
        let after = match slow_bytes {
            None => add("after"),
            Some(_) => padded("after", "after-pad", MAX_COMMIT_BYTES / 5),
        };
        enqueue(&perspective, &slow);
        enqueue(&perspective, &after);
        let task = start_loop(&perspective);

        let drained = run_until(Duration::from_secs(120), || pending(&perspective) == 0).await;
        task.abort();

        assert!(drained.is_some(), "{:?}: diffs still pending", slow_bytes);
        assert_eq!(
            parked_targets(&perspective),
            Vec::<String>::new(),
            "{:?}: a timeout parked a diff",
            slow_bytes
        );
        let committed = fake.committed();
        assert_eq!(committed.first().map(String::as_str), Some("+slow"));
        assert_eq!(
            committed.len(),
            slow.additions.len() + after.additions.len(),
            "{:?}",
            slow_bytes
        );
    }
}

/// The host's two no-answer errors are transport failures, also under the context
/// a send adds; an answer that refuses the diff is not.
#[test]
fn only_a_missing_answer_is_a_transport_failure() {
    let sent = |message: &str| anyhow!(message.to_string()).context("2 links of pending diff 1");
    let post = "httpFetch POST https://link.example/rooms/r/commit";
    assert!(is_transport_failure(&sent(&format!(
        "{post} timed out after 10000 ms"
    ))));
    assert!(is_transport_failure(&sent(&format!(
        "{post} failed: error sending request"
    ))));
    assert!(!is_transport_failure(&sent("commit failed: 403 forbidden")));
    assert!(!is_transport_failure(&sent("link server refused the diff")));
}

/// Padding for a large test link: a thousandth of the cap, so a link is about
/// `MAX_COMMIT_BYTES / 1_000` serialized and a few thousand of them make
/// several commits at any cap.
fn link_pad() -> String {
    "p".repeat(MAX_COMMIT_BYTES / 1_000)
}

/// A diff that adds `first` and padding links named `prefix`-..., about `bytes`
/// in all, serialized.
fn padded(first: &str, prefix: &str, bytes: usize) -> PerspectiveDiff {
    let pad = link_pad();
    let mut additions = vec![link("did:key:alice", first)];
    additions.extend(
        targets(&format!("{}-{}-", prefix, pad), bytes / (pad.len() + 200))
            .iter()
            .map(|t| link("did:key:alice", t)),
    );
    PerspectiveDiff {
        additions,
        removals: vec![],
    }
}

/// A refused diff that the size cap selects alone, because it is above the cap
/// (it goes in batches) or does not fit with the next one, is parked like any
/// refused diff: the diffs behind it still reach the language.
#[tokio::test(start_paused = true)]
async fn a_refused_diff_selected_alone_does_not_block_the_diffs_behind_it() {
    for refused_bytes in [MAX_COMMIT_BYTES * 6 / 5, MAX_COMMIT_BYTES * 9 / 10] {
        let fake = Arc::new(FakeLanguage::default());
        let perspective = neighbourhood_perspective(&fake).await;
        let refused = padded(REFUSED, "pad", refused_bytes);
        let after = padded("after", "after-pad", MAX_COMMIT_BYTES / 5);
        assert_eq!(
            serde_json::to_string(&refused).unwrap().len() > MAX_COMMIT_BYTES,
            refused_bytes > MAX_COMMIT_BYTES
        );
        enqueue(&perspective, &refused);
        enqueue(&perspective, &after);
        let (_, selected) = Ad4mDb::with_global_instance(|db| {
            db.get_pending_diffs_by_size(&perspective.uuid, MAX_COMMIT_BYTES, None)
        })
        .unwrap();
        assert_eq!(selected.len(), 1, "{} bytes: selected alone", refused_bytes);
        let task = start_loop(&perspective);

        let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
        task.abort();

        assert!(
            drained.is_some(),
            "{} bytes: {} diffs still pending after {} commit attempts",
            refused_bytes,
            pending(&perspective),
            fake.attempts()
        );
        let sent: Vec<String> = after
            .additions
            .iter()
            .map(|l| format!("+{}", l.data.target))
            .collect();
        assert_eq!(fake.committed(), sent, "{} bytes", refused_bytes);
        let parked = parked_targets(&perspective);
        assert_eq!(parked.first().map(String::as_str), Some(REFUSED));
        assert_eq!(
            parked.len(),
            refused.additions.len(),
            "the whole refused diff is kept"
        );
    }
}

/// A slice of a row above the cap that fails once is sent again before the next
/// row: a transient failure parks nothing, and the row's links all arrive, in
/// order, before the next row's.
#[tokio::test(start_paused = true)]
async fn a_slice_that_fails_once_is_sent_again_before_the_next_row() {
    let fake = Arc::new(FakeLanguage::default());
    // The second slice of the large row fails once.
    fake.fail_attempt.store(2, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    let large = padded("large", "pad", MAX_COMMIT_BYTES * 12 / 5);
    enqueue(&perspective, &large);
    enqueue(&perspective, &add("small"));
    let task = start_loop(&perspective);

    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    task.abort();

    assert!(drained.is_some(), "{} still pending", pending(&perspective));
    assert_eq!(parked_targets(&perspective), Vec::<String>::new());
    let expected: Vec<String> = large
        .additions
        .iter()
        .map(|l| format!("+{}", l.data.target))
        .chain(["+small".to_string()])
        .collect();
    assert_eq!(fake.committed(), expected);
}

/// A diff above the cap through `commit()`, with the queue empty, reaches the
/// language only in commits of at most `MAX_COMMIT_BYTES` (a larger link
/// alone), all its links in order, before a diff committed after it.
#[tokio::test(start_paused = true)]
async fn a_commit_above_the_cap_reaches_the_language_in_batches_within_it() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let mut large = padded("large", "pad", MAX_COMMIT_BYTES * 12 / 5);
    large.additions.insert(
        1,
        link("did:key:alice", &"x".repeat(MAX_COMMIT_BYTES * 3 / 2)),
    );
    assert!(serde_json::to_string(&large).unwrap().len() > MAX_COMMIT_BYTES);

    perspective.commit(&large).await.unwrap();
    perspective.commit(&add("after")).await.unwrap();
    let task = start_loop(&perspective);
    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    task.abort();

    assert!(drained.is_some(), "{} still pending", pending(&perspective));
    let bytes = fake.bytes.lock().unwrap().clone();
    let batches = fake.batches.lock().unwrap().clone();
    assert!(batches.len() > 2, "split into commits: {:?}", batches);
    for (size, links) in bytes.iter().zip(&batches) {
        assert!(
            *size <= MAX_COMMIT_BYTES || *links == 1,
            "a commit of {} links has {} bytes",
            links,
            size
        );
    }
    let expected: Vec<String> = large
        .additions
        .iter()
        .map(|l| format!("+{}", l.data.target))
        .chain(["+after".to_string()])
        .collect();
    assert_eq!(fake.committed(), expected);
}

/// A slice the language accepts is not taken for refused when the write that
/// keeps the rest of its row fails: nothing is parked, and the row goes again
/// before the next row.
#[tokio::test(start_paused = true)]
async fn a_failed_write_after_an_accepted_slice_parks_nothing() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let large = padded("large", "pad", MAX_COMMIT_BYTES * 12 / 5);
    enqueue(&perspective, &large);
    enqueue(&perspective, &add("small"));
    let sql = |sql: &str| Ad4mDb::with_global_instance(|db| db.execute_batch(sql)).unwrap();
    sql(
        "CREATE TEMP TRIGGER fail_write BEFORE UPDATE OF additions ON perspective_diff \
         BEGIN SELECT RAISE(ABORT, 'disk I/O error'); END;",
    );

    assert!(perspective.commit_pending_diffs().await.is_err());
    sql("DROP TRIGGER temp.fail_write;");
    while pending(&perspective) > 0 {
        perspective.commit_pending_diffs().await.unwrap();
    }

    assert_eq!(parked_targets(&perspective), Vec::<String>::new());
    assert_eq!(fake.committed().last().map(String::as_str), Some("+small"));
    let mut expected: Vec<String> = large
        .additions
        .iter()
        .map(|l| l.data.target.clone())
        .chain(["small".to_string()])
        .collect();
    expected.sort();
    assert_eq!(fake.held_targets(), expected);
}

/// A row selected alone that fails twice while the language accepts the next
/// row is parked before the next row leaves the queue. When the park fails, the
/// next row stays queued and goes again after the older row: the older row's
/// removal of a link does not undo the next row's addition of it.
#[tokio::test(start_paused = true)]
async fn a_failed_park_keeps_the_accepted_next_row_queued() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let older = PerspectiveDiff {
        removals: vec![link("did:key:alice", "x")],
        ..padded("old", "pad", MAX_COMMIT_BYTES * 9 / 10)
    };
    let next = padded("x", "next-pad", MAX_COMMIT_BYTES / 5);
    enqueue(&perspective, &older);
    enqueue(&perspective, &next);
    let (_, ids) =
        Ad4mDb::with_global_instance(|db| db.get_pending_diffs(&perspective.uuid, None)).unwrap();
    // Both sends of the older row fail; the language accepts the next row.
    fake.fail_next.store(2, Ordering::SeqCst);
    let sql = |sql: &str| Ad4mDb::with_global_instance(|db| db.execute_batch(sql)).unwrap();
    sql(
        "CREATE TEMP TRIGGER fail_park BEFORE UPDATE OF is_pending ON perspective_diff \
         BEGIN SELECT RAISE(ABORT, 'disk I/O error'); END;",
    );

    assert!(perspective.commit_pending_diffs().await.is_err());
    assert_eq!(fake.attempts(), 3);
    let next_row =
        Ad4mDb::with_global_instance(|db| db.get_pending_diffs_among(&perspective.uuid, &ids[1..]))
            .unwrap();
    assert_eq!(next_row, next, "the next row is still queued, unchanged");
    sql("DROP TRIGGER temp.fail_park;");
    while pending(&perspective) > 0 {
        perspective.commit_pending_diffs().await.unwrap();
    }

    assert!(
        fake.held_targets().contains(&"x".to_string()),
        "the next row's addition stands"
    );
}

/// One queued diff above `MAX_COMMIT_BYTES` (a share of thousands of links)
/// goes in commits of at most the cap, removals first, then additions, each
/// link once. A batch that fails is the only one sent again: the batches
/// committed before it are not.
#[tokio::test(start_paused = true)]
async fn one_large_queued_diff_goes_in_bounded_batches_and_a_failure_resends_only_its_batch() {
    let fake = Arc::new(FakeLanguage::default());
    // The second batch fails once.
    fake.fail_attempt.store(2, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    let pad = link_pad();
    let added = targets(&format!("add-{}-", pad), 2_500);
    let removed = targets(&format!("rm-{}-", pad), 500);
    let diff = PerspectiveDiff {
        additions: added.iter().map(|t| link("did:key:alice", t)).collect(),
        removals: removed.iter().map(|t| link("did:key:alice", t)).collect(),
    };
    assert!(serde_json::to_string(&diff).unwrap().len() > 3 * MAX_COMMIT_BYTES);
    enqueue(&perspective, &diff);

    let task = start_loop(&perspective);
    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    task.abort();

    assert!(drained.is_some(), "{} still pending", pending(&perspective));
    let bytes = fake.bytes.lock().unwrap().clone();
    assert!(bytes.len() >= 4, "batches: {:?}", bytes);
    assert!(
        bytes.iter().all(|b| *b <= MAX_COMMIT_BYTES),
        "a batch above the cap: {:?}",
        bytes
    );
    assert_eq!(fake.attempts(), bytes.len() + 1, "one failed attempt");
    let expected: Vec<String> = removed
        .iter()
        .map(|t| format!("-{}", t))
        .chain(added.iter().map(|t| format!("+{}", t)))
        .collect();
    // The fake records each commit's additions, then its removals; a receiver
    // applies a commit's removals first.
    let committed = fake.committed();
    let mut sent = Vec::new();
    let mut at = 0;
    for count in fake.batches.lock().unwrap().iter() {
        let batch = &committed[at..at + count];
        sent.extend(batch.iter().filter(|op| op.starts_with('-')).cloned());
        sent.extend(batch.iter().filter(|op| op.starts_with('+')).cloned());
        at += count;
    }
    assert_eq!(sent, expected, "every link once, removals first, in order");
}

/// Queue `diffs` as one burst, run the commit loop until the queue drains, and
/// return what a peer holds afterwards.
async fn commit_burst(diffs: &[PerspectiveDiff], peer_holds: &[&str]) -> Arc<FakeLanguage> {
    let fake = Arc::new(FakeLanguage::default());
    fake.held
        .lock()
        .unwrap()
        .extend(peer_holds.iter().map(|t| link("did:key:alice", t)));
    let perspective = neighbourhood_perspective(&fake).await;
    for diff in diffs {
        enqueue(&perspective, diff);
    }
    let task = start_loop(&perspective);
    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    task.abort();
    assert!(
        drained.is_some(),
        "{} diffs still pending",
        pending(&perspective)
    );
    fake
}

/// A link added and then removed in one burst must not reach peers: the batch
/// is one diff, and a receiver applies its removals before its additions.
#[tokio::test(start_paused = true)]
async fn a_link_added_then_removed_in_one_burst_does_not_reach_peers() {
    let fake = commit_burst(&[add("x"), add("other"), remove("x")], &[]).await;

    assert_eq!(
        fake.batches.lock().unwrap().len(),
        1,
        "one commit per batch"
    );
    assert!(
        !fake.committed().contains(&"+x".to_string()),
        "the batch adds x: {:?}",
        fake.committed()
    );
    assert_eq!(fake.held_targets(), vec!["other"]);
}

/// A peer that held x before the burst drops it too: the removal is kept.
#[tokio::test(start_paused = true)]
async fn a_link_added_then_removed_is_removed_from_a_peer_that_held_it() {
    let fake = commit_burst(&[add("x"), remove("x")], &["x"]).await;

    assert_eq!(fake.held_targets(), Vec::<String>::new());
}

/// A removal matches the exact expression, author and timestamp included: a
/// removal of the same triple by another author, or with another timestamp,
/// does not cancel the earlier addition, and both reach peers.
#[tokio::test(start_paused = true)]
async fn a_removal_of_another_expression_of_the_triple_keeps_the_addition() {
    let other_author = PerspectiveDiff {
        additions: vec![],
        removals: vec![link("did:key:bob", "x")],
    };
    let mut later = link("did:key:alice", "x");
    later.timestamp = "2099-01-01T00:00:01.000Z".to_string();
    let other_timestamp = PerspectiveDiff {
        additions: vec![],
        removals: vec![later],
    };
    for removal in [other_author, other_timestamp] {
        let fake = commit_burst(&[add("x"), removal.clone()], &[]).await;

        assert_eq!(
            fake.committed(),
            vec!["+x", "-x"],
            "removal {:?}",
            removal.removals
        );
        assert_eq!(fake.held_targets(), vec!["x"]);
    }
}

/// A client adds a Shared link with an empty predicate through
/// `add_link_expression`, which queues it as `Some("")`, then removes it
/// through `remove_link` with the link as read back from the store, which
/// queues the store's `None`. Both writes wait in one pending batch. They are
/// one link, so the batch removes it without adding it, and a peer that held
/// it ends without it.
#[tokio::test(start_paused = true)]
async fn a_link_added_with_an_empty_predicate_and_removed_does_not_reach_peers() {
    // `add_link_expression` and `remove_link` read the global agent service.
    crate::agent::AgentService::init_global_test_instance();
    let fake = Arc::new(FakeLanguage::default());
    let mut perspective = neighbourhood_perspective(&fake).await;
    // No immediate commits: every write is queued, and the loop is not
    // running yet, so both land in one batch.
    perspective.set_immediate_commits(0).await;

    let mut added = link("did:key:alice", "x");
    added.data.predicate = Some(String::new());
    // A peer already holds x, so only a sent removal takes it away: a merge
    // that dropped both writes would leave x with the peer.
    fake.held.lock().unwrap().push(added.clone());
    perspective
        .add_link_expression(added, LinkStatus::Shared, None)
        .await
        .unwrap();
    run_until(Duration::from_secs(5), || pending(&perspective) == 1)
        .await
        .expect("the addition is queued");

    let read_back: Vec<LinkExpression> = perspective
        .sparql_store
        .get_links_by_source(
            &crate::perspectives::sparql_store::EvalStop::none(),
            "ad4m://self",
        )
        .unwrap()
        .into_iter()
        .map(LinkExpression::from)
        .filter(|l| l.data.target == "x")
        .collect();
    assert_eq!(read_back.len(), 1, "the store holds x: {:?}", read_back);
    let read_back = read_back.into_iter().next().unwrap();
    perspective.remove_link(read_back, None).await.unwrap();
    run_until(Duration::from_secs(5), || pending(&perspective) == 2)
        .await
        .expect("the removal is queued");

    // The two queued rows spell the predicate differently: the addition as
    // the client sent it, the removal as the store reads it back.
    let export = Ad4mDb::with_global_instance(|db| db.export_all_to_json()).unwrap();
    let rows: Vec<_> = export["perspective_diffs"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["perspective"] == perspective.uuid.as_str() && d["is_pending"] == true)
        .collect();
    let predicates = |key: &str| -> Vec<serde_json::Value> {
        rows.iter()
            .flat_map(|d| d[key].as_array().unwrap().clone())
            .map(|l| l["data"]["predicate"].clone())
            .collect()
    };
    assert_eq!(predicates("additions"), vec![serde_json::json!("")]);
    assert_eq!(predicates("removals"), vec![serde_json::Value::Null]);

    let task = start_loop(&perspective);
    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    task.abort();

    assert!(
        drained.is_some(),
        "{} diffs still pending",
        pending(&perspective)
    );
    assert_eq!(
        fake.batches.lock().unwrap().len(),
        1,
        "one commit per batch"
    );
    assert_eq!(
        fake.committed(),
        vec!["-x"],
        "the batch removes x and does not add it"
    );
    assert_eq!(fake.held_targets(), Vec::<String>::new());
}

/// A link removed and then added again in one burst stays with peers, whether
/// they held it before or not.
#[tokio::test(start_paused = true)]
async fn a_link_removed_then_added_in_one_burst_stays_with_peers() {
    for peer_holds in [&[][..], &["x"][..]] {
        let fake = commit_burst(&[remove("x"), add("other"), add("x")], peer_holds).await;

        assert_eq!(
            fake.held_targets(),
            vec!["other", "x"],
            "peer held {:?} before",
            peer_holds
        );
    }
}

/// The oldest diff adds x and is refused; a later diff removes x. The batch's
/// merge cancels x, so the rest is merged from its own rows: it still removes x,
/// and adds the links after it.
#[tokio::test(start_paused = true)]
async fn a_parked_diff_does_not_change_what_the_rest_of_its_batch_sends() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    enqueue(
        &perspective,
        &PerspectiveDiff {
            additions: vec![link("did:key:alice", REFUSED), link("did:key:alice", "x")],
            removals: vec![],
        },
    );
    enqueue(&perspective, &remove("x"));
    enqueue(&perspective, &add("after"));
    let task = start_loop(&perspective);

    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    task.abort();

    assert!(
        drained.is_some(),
        "{} diffs still pending",
        pending(&perspective)
    );
    assert_eq!(fake.committed(), vec!["+after", "-x"]);
    assert_eq!(parked_targets(&perspective), vec![REFUSED, "x"]);
}

/// A queued diff's links are Shared in the store before the commit loop sends
/// them. The fallback sync leaves them to the queue: sending them too would
/// commit the same links twice.
#[tokio::test(start_paused = true)]
async fn the_fallback_sync_leaves_a_queued_diff_to_the_queue() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    enqueue(&perspective, &add("queued"));
    store_shared(&perspective, "queued");
    store_shared(&perspective, "missing");
    *perspective.link_language.write().await = Some(rendering_language(&fake, vec![]));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(fake.committed(), vec!["+missing"]);
    assert_eq!(pending(&perspective), 1);
}

/// The store reads a link without a predicate back as `None`; a language may
/// render the same link with `""`. They are one link, so the fallback sync
/// does not send it again.
#[tokio::test(start_paused = true)]
async fn the_fallback_sync_matches_an_empty_predicate_to_none() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let without = |predicate: Option<&str>| LinkExpression {
        data: Link {
            predicate: predicate.map(str::to_string),
            ..link("did:key:alice", "plain").data
        },
        ..link("did:key:alice", "plain")
    };
    perspective
        .sparql_store
        .add_link(&LinkExpression {
            status: Some(LinkStatus::Shared),
            ..without(None)
        })
        .unwrap();
    *perspective.link_language.write().await =
        Some(rendering_language(&fake, vec![without(Some(""))]));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert!(fake.committed().is_empty(), "{:?}", fake.committed());
}

/// Two links that differ only in a nonempty predicate are two links: the
/// fallback sync sends the one the remote lacks.
#[tokio::test(start_paused = true)]
async fn the_fallback_sync_tells_two_predicates_apart() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let with = |predicate: &str| LinkExpression {
        data: Link {
            predicate: Some(predicate.to_string()),
            ..link("did:key:alice", "plain").data
        },
        ..link("did:key:alice", "plain")
    };
    perspective
        .sparql_store
        .add_link(&LinkExpression {
            status: Some(LinkStatus::Shared),
            ..with("ad4m://other")
        })
        .unwrap();
    *perspective.link_language.write().await =
        Some(rendering_language(&fake, vec![with("ad4m://has")]));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(fake.committed(), vec!["+plain"]);
}

/// The fallback sync sends the Shared links the remote lacks, but never the
/// links of a parked diff: they stay Shared in the store, and sending them
/// would put them behind the diffs that went through after them. The parked
/// diff failed only transiently, so the language would take it again.
#[tokio::test(start_paused = true)]
async fn the_fallback_sync_does_not_send_a_parked_diff_again() {
    let fake = Arc::new(FakeLanguage::default());
    fake.fail_next.store(2, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    enqueue(&perspective, &add("a"));
    enqueue(&perspective, &add("b"));
    let task = start_loop(&perspective);
    run_until(Duration::from_secs(60), || pending(&perspective) == 0)
        .await
        .expect("the queue drains");
    task.abort();
    assert_eq!(parked_targets(&perspective), vec!["a"]);

    for target in ["a", "b", "missing"] {
        store_shared(&perspective, target);
    }
    *perspective.link_language.write().await =
        Some(rendering_language(&fake, vec![link("did:key:alice", "b")]));

    assert!(perspective.ensure_public_links_are_shared().await);
    assert_eq!(fake.committed(), vec!["+b", "+missing"]);
}

/// A fallback sync that starts while the commit loop is parking a diff waits
/// for the park: it must not read the parked rows before the park lands and
/// then send the parked link after the diffs that went through behind it.
///
/// The test seam's commit is synchronous, so the rest of the batch blocks a
/// worker thread on a std channel once the language has taken it; the
/// multi-thread runtime keeps the others free.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn the_fallback_sync_waits_for_a_park_in_flight() {
    let fake = Arc::new(FakeLanguage::default());
    // The batch and the oldest diff alone fail; the rest goes through.
    fake.fail_next.store(2, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    enqueue(&perspective, &add("a"));
    enqueue(&perspective, &add("b"));
    for target in ["a", "b"] {
        store_shared(&perspective, target);
    }

    let (entered_tx, entered_rx) = std::sync::mpsc::channel::<()>();
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let entered_tx = std::sync::Mutex::new(entered_tx);
    let release_rx = std::sync::Mutex::new(release_rx);
    let rest_sent = AtomicBool::new(false);
    let in_language = fake.clone();
    *perspective.link_language.write().await = Some(
        Language::with_test_commit(
            "fake-link-language".to_string(),
            Arc::new(move |diff| {
                let result = in_language.commit(diff);
                // Hold the commit loop between the language taking the rest
                // of the batch and the park.
                if result.is_ok() && !rest_sent.swap(true, Ordering::SeqCst) {
                    entered_tx.lock().unwrap().send(()).unwrap();
                    release_rx
                        .lock()
                        .unwrap()
                        .recv_timeout(Duration::from_secs(30))
                        .map_err(|_| anyhow!("never released"))?;
                }
                result
            }),
        )
        .with_test_render(Arc::new(|| {
            Ok(Some(Perspective {
                links: vec![link("did:key:alice", "b")],
            }))
        })),
    );

    let commit_loop = {
        let p = perspective.clone();
        tokio::spawn(async move { p.commit_pending_diffs().await })
    };
    tokio::task::spawn_blocking(move || entered_rx.recv_timeout(Duration::from_secs(10)))
        .await
        .unwrap()
        .expect("the rest of the batch reaches the language");

    let fallback = {
        let p = perspective.clone();
        tokio::spawn(async move { p.ensure_public_links_are_shared().await })
    };
    // Time for a fallback that does not wait for the park to run to its end.
    tokio::time::sleep(Duration::from_millis(500)).await;
    release_tx.send(()).unwrap();
    commit_loop.await.unwrap().unwrap();
    assert!(fallback.await.unwrap());

    assert_eq!(parked_targets(&perspective), vec!["a"]);
    assert_eq!(fake.committed(), vec!["+b"]);
}

/// A fallback sync that starts while a pending batch is on its way to the
/// language waits for it, and then sees its links in the render: the same
/// links are not sent twice.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn the_fallback_sync_waits_for_a_pending_batch_in_flight() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    enqueue(&perspective, &add("a"));
    store_shared(&perspective, "a");

    let (entered_tx, entered_rx) = std::sync::mpsc::channel::<()>();
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let entered_tx = std::sync::Mutex::new(entered_tx);
    let release_rx = std::sync::Mutex::new(release_rx);
    let first = AtomicBool::new(true);
    let in_language = fake.clone();
    let rendered = fake.clone();
    *perspective.link_language.write().await = Some(
        Language::with_test_commit(
            "fake-link-language".to_string(),
            Arc::new(move |diff| {
                // Hold the commit loop's first send before the language takes it.
                if first.swap(false, Ordering::SeqCst) {
                    entered_tx.lock().unwrap().send(()).unwrap();
                    release_rx
                        .lock()
                        .unwrap()
                        .recv_timeout(Duration::from_secs(30))
                        .map_err(|_| anyhow!("never released"))?;
                }
                in_language.commit(diff)
            }),
        )
        // The remote holds what the language accepted so far.
        .with_test_render(Arc::new(move || {
            Ok(Some(Perspective {
                links: rendered
                    .committed()
                    .iter()
                    .filter_map(|c| c.strip_prefix('+'))
                    .map(|target| link("did:key:alice", target))
                    .collect(),
            }))
        })),
    );

    let commit_loop = {
        let p = perspective.clone();
        tokio::spawn(async move { p.commit_pending_diffs().await })
    };
    tokio::task::spawn_blocking(move || entered_rx.recv_timeout(Duration::from_secs(10)))
        .await
        .unwrap()
        .expect("the pending batch is on its way to the language");

    let fallback = {
        let p = perspective.clone();
        tokio::spawn(async move { p.ensure_public_links_are_shared().await })
    };
    // Time for a fallback that does not wait for the batch to send its links.
    tokio::time::sleep(Duration::from_millis(500)).await;
    release_tx.send(()).unwrap();
    commit_loop.await.unwrap().unwrap();
    assert!(fallback.await.unwrap());

    assert_eq!(fake.committed(), vec!["+a"]);
}

/// Two healthy diffs; the batch and the oldest alone fail on a transient
/// outage, and the newer one goes through once it is over. The oldest was
/// never refused for good, so it must be kept (parked), not deleted.
#[tokio::test(start_paused = true)]
async fn a_transient_failure_of_the_oldest_diff_parks_it_instead_of_deleting_it() {
    let fake = Arc::new(FakeLanguage::default());
    fake.fail_next.store(2, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    enqueue(&perspective, &add("a"));
    enqueue(&perspective, &add("b"));
    let task = start_loop(&perspective);

    let drained = run_until(Duration::from_secs(60), || pending(&perspective) == 0).await;
    task.abort();

    assert!(
        drained.is_some(),
        "{} diffs still pending",
        pending(&perspective)
    );
    assert_eq!(fake.committed(), vec!["+b"]);
    assert_eq!(parked_targets(&perspective), vec!["a"]);
}

/// A slow link-language commit must not block `set_immediate_commits`, and
/// the burst limit still holds: with one immediate commit allowed and that one
/// in flight, a second commit goes to the pending queue, not to the language.
///
/// The test seam's commit is synchronous, so the slow commit blocks a worker
/// thread on a std channel; the multi-thread runtime keeps the others free.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_slow_commit_does_not_block_set_immediate_commits() {
    use std::sync::mpsc;

    Ad4mDb::init_global_instance(":memory:").unwrap();
    let perspective = PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            name: Some("slow commit".to_string()),
            shared_url: Some("neighbourhood://test".to_string()),
            neighbourhood: Some(DecoratedNeighbourhoodExpression::default()),
            state: PerspectiveState::Synced,
            owners: None,
        },
        None,
    );
    let (entered_tx, entered_rx) = mpsc::channel::<()>();
    let (release_tx, release_rx) = mpsc::channel::<()>();
    let entered_tx = std::sync::Mutex::new(entered_tx);
    let release_rx = std::sync::Mutex::new(release_rx);
    let calls = Arc::new(AtomicUsize::new(0));
    let calls_in_language = calls.clone();
    *perspective.link_language.write().await = Some(Language::with_test_commit(
        "slow-link-language".to_string(),
        Arc::new(move |_diff| {
            calls_in_language.fetch_add(1, Ordering::SeqCst);
            entered_tx.lock().unwrap().send(()).unwrap();
            release_rx
                .lock()
                .unwrap()
                .recv_timeout(Duration::from_secs(30))
                .map_err(|_| anyhow!("never released"))?;
            Ok(None)
        }),
    ));
    perspective.set_immediate_commits(1).await;

    let slow = {
        let p = perspective.clone();
        tokio::spawn(async move { p.commit(&add("slow")).await })
    };
    tokio::task::spawn_blocking(move || entered_rx.recv_timeout(Duration::from_secs(10)))
        .await
        .unwrap()
        .expect("the first commit reaches the language");

    // A second commit waits for the first to be sent or queued (see
    // a_slow_failed_commit_stays_ahead_of_later_diffs); callers spawn commits.
    let second = {
        let p = perspective.clone();
        tokio::spawn(async move { p.commit(&add("second")).await })
    };
    let reset = tokio::time::timeout(
        Duration::from_secs(2),
        perspective.set_immediate_commits(IMMEDIATE_COMMITS_COUNT),
    )
    .await;
    // Undo the reset so the second commit still finds the burst limit at 0.
    perspective.set_immediate_commits(0).await;

    release_tx.send(()).unwrap();
    slow.await.unwrap().unwrap();
    second.await.unwrap().unwrap();

    reset.expect("set_immediate_commits waited for the slow language call");
    assert_eq!(
        calls.load(Ordering::SeqCst),
        1,
        "the second commit found the burst limit at 0 and skipped the language"
    );
    assert_eq!(pending(&perspective), 1, "the second commit was queued");
}

/// A link language whose first commit blocks until `release` and then fails
/// (a link server that times out), and which records every later commit as
/// `-target` / `+target`, each diff's removals first, as a receiver applies them.
fn slow_then_failing_language(
    release: std::sync::mpsc::Receiver<()>,
) -> (
    Language,
    std::sync::mpsc::Receiver<()>,
    Arc<std::sync::Mutex<Vec<String>>>,
) {
    let (entered_tx, entered_rx) = std::sync::mpsc::channel::<()>();
    let entered_tx = std::sync::Mutex::new(entered_tx);
    let release = std::sync::Mutex::new(release);
    let first_call = AtomicBool::new(true);
    let seen = Arc::new(std::sync::Mutex::new(Vec::new()));
    let seen_in_language = seen.clone();
    let language = Language::with_test_commit(
        "slow-then-failing-link-language".to_string(),
        Arc::new(move |diff| {
            if first_call.swap(false, Ordering::SeqCst) {
                entered_tx.lock().unwrap().send(()).unwrap();
                let _ = release
                    .lock()
                    .unwrap()
                    .recv_timeout(Duration::from_secs(30));
                return Err(anyhow!("link server timed out"));
            }
            let mut seen = seen_in_language.lock().unwrap();
            seen.extend(diff.removals.iter().map(|l| format!("-{}", l.data.target)));
            seen.extend(diff.additions.iter().map(|l| format!("+{}", l.data.target)));
            Ok(None)
        }),
    );
    (language, entered_rx, seen)
}

fn slow_commit_perspective() -> PerspectiveInstance {
    Ad4mDb::init_global_instance(":memory:").unwrap();
    PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            name: Some("slow failing commit".to_string()),
            shared_url: Some("neighbourhood://test".to_string()),
            neighbourhood: Some(DecoratedNeighbourhoodExpression::default()),
            state: PerspectiveState::Synced,
            owners: None,
        },
        None,
    )
}

fn queued_targets(perspective: &PerspectiveInstance) -> Vec<String> {
    let (queued, _) =
        Ad4mDb::with_global_instance(|db| db.get_pending_diffs(&perspective.uuid, None)).unwrap();
    queued
        .additions
        .iter()
        .map(|l| l.data.target.clone())
        .collect()
}

/// An immediate commit that is slow and then fails is queued ahead of a diff
/// committed while it was in flight, whether that diff found the burst limit
/// at 0 (budget 1) or had a slot of its own (budget 2): the later diff never
/// reaches the language first.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_slow_failed_commit_stays_ahead_of_later_diffs() {
    for budget in [1, 2] {
        let perspective = slow_commit_perspective();
        let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
        let (language, entered_rx, seen) = slow_then_failing_language(release_rx);
        *perspective.link_language.write().await = Some(language);
        perspective.set_immediate_commits(budget).await;

        let first = {
            let p = perspective.clone();
            tokio::spawn(async move { p.commit(&add("first")).await })
        };
        tokio::task::spawn_blocking(move || entered_rx.recv_timeout(Duration::from_secs(10)))
            .await
            .unwrap()
            .expect("the first commit reaches the language");
        let second = {
            let p = perspective.clone();
            tokio::spawn(async move { p.commit(&add("second")).await })
        };
        tokio::time::sleep(Duration::from_millis(500)).await;
        release_tx.send(()).unwrap();
        first.await.unwrap().unwrap();
        second.await.unwrap().unwrap();

        assert!(
            seen.lock().unwrap().is_empty(),
            "budget {}: the later diff reached the language before the failed one",
            budget
        );
        assert_eq!(
            queued_targets(&perspective),
            vec!["first", "second"],
            "budget {}: pending queue order",
            budget
        );
    }
}

/// End to end through the pending loop: a link added by a slow immediate
/// commit that fails, then removed while that call is in flight, ends removed
/// for a receiver: the last thing it applies to x is -x. A removal sent before
/// the addition, or both in one diff (removals applied first), leave peers x.
#[tokio::test(flavor = "multi_thread", worker_threads = 4)]
async fn a_removal_does_not_overtake_a_slow_failed_addition() {
    let perspective = slow_commit_perspective();
    let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
    let (language, entered_rx, seen) = slow_then_failing_language(release_rx);
    *perspective.link_language.write().await = Some(language);
    perspective.set_immediate_commits(1).await;
    let task = start_loop(&perspective);

    let add_x = {
        let p = perspective.clone();
        tokio::spawn(async move { p.commit(&add("x")).await })
    };
    tokio::task::spawn_blocking(move || entered_rx.recv_timeout(Duration::from_secs(10)))
        .await
        .unwrap()
        .expect("the addition reaches the language");
    let remove_x = {
        let p = perspective.clone();
        let diff = PerspectiveDiff {
            additions: vec![],
            removals: vec![link("did:key:alice", "x")],
        };
        tokio::spawn(async move { p.commit(&diff).await })
    };
    // Longer than the loop's 1 s of inactivity: with the removal queued
    // first, the loop sends it alone before the addition fails.
    tokio::time::sleep(Duration::from_millis(1500)).await;
    release_tx.send(()).unwrap();
    add_x.await.unwrap().unwrap();
    remove_x.await.unwrap().unwrap();
    run_until(Duration::from_secs(10), || pending(&perspective) == 0)
        .await
        .expect("the queue drains");
    task.abort();

    let seen = seen.lock().unwrap();
    assert_eq!(
        seen.iter()
            .rev()
            .find(|op| op.ends_with('x'))
            .map(String::as_str),
        Some("-x"),
        "applied in order: {:?}",
        *seen
    );
}

/// Store `count` Shared links, targets `{prefix}0..`, and return them.
fn store_many_shared(
    perspective: &PerspectiveInstance,
    prefix: &str,
    count: usize,
) -> Vec<LinkExpression> {
    (0..count)
        .map(|i| {
            let target = format!("{prefix}{i}");
            store_shared(perspective, &target);
            link("did:key:alice", &target)
        })
        .collect()
}

/// The staging case (2026-11-10): the link language's mirror held about 500
/// of the perspective's 12,803 shared links, while the server held them all.
/// Pushing the other 12,303 would only send duplicates (or, from an empty
/// mirror, the whole room again), so the fallback sync commits nothing and
/// reports failure: its backoff tries again later.
#[tokio::test(start_paused = true)]
async fn the_fallback_sync_does_not_push_most_of_the_shared_set_again() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "l", 12_803);
    *perspective.link_language.write().await =
        Some(rendering_language(&fake, shared[..500].to_vec()));

    assert!(!perspective.ensure_public_links_are_shared().await);

    assert_eq!(fake.attempts(), 0, "nothing is committed");
}

/// A catch-up of more than 20 links that is still a minority of the shared
/// set goes through as before.
#[tokio::test(start_paused = true)]
async fn the_fallback_sync_still_sends_a_minority_of_the_shared_set() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "l", 100);
    *perspective.link_language.write().await =
        Some(rendering_language(&fake, shared[..70].to_vec()));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(fake.committed().len(), 30);
}

/// A perspective as `publish` leaves it: state
/// `NeighbourhoodCreationInitiated`, no link language yet (the perspective's
/// own task attaches it), and `fake` as the language that will attach.
async fn published_perspective(fake: &Arc<FakeLanguage>) -> PerspectiveInstance {
    let perspective = neighbourhood_perspective(fake).await;
    *perspective.link_language.write().await = None;
    perspective
        .persisted
        .update(|h| {
            h.state = PerspectiveState::NeighbourhoodCreationInitiated;
            h.owners = Some(vec!["did:key:alice".to_string()]);
        })
        .await;
    perspective
}

/// A language without `PerspectiveSync`: the sync loop writes `Synced` once
/// and stops. The attach sets the language before it leaves
/// `NeighbourhoodCreationInitiated`; a loop turn in between would have its
/// one write held back and never write it again. The loop waits for the
/// attach's wake instead.
#[tokio::test(start_paused = true)]
async fn the_sync_loop_waits_for_the_attach_to_leave_the_creation_state() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = published_perspective(&fake).await;
    crate::perspectives::register_perspective(perspective.uuid.clone(), perspective.clone());
    let remote = MissingRemote::holding(vec![]);
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));
    let looping = perspective.clone();
    let task = tokio::spawn(async move { looping.nh_sync_loop().await });
    tokio::time::sleep(Duration::from_secs(10)).await;
    assert_eq!(
        perspective.persisted.load().state,
        PerspectiveState::NeighbourhoodCreationInitiated
    );

    perspective
        .write_perspective_state(PerspectiveState::LinkLanguageInstalledButNotSynced)
        .await
        .unwrap();
    perspective.wakes.sync.notify_one();
    tokio::time::timeout(Duration::from_secs(1), task)
        .await
        .expect("the loop stops after its one write")
        .unwrap();
    assert_eq!(
        perspective.persisted.load().state,
        PerspectiveState::Synced,
        "the loop's Synced lands once the attach left the creation state"
    );
    crate::perspectives::unregister_perspective(&perspective.uuid);
}

/// The targets of each queued row, one list per row, oldest first.
fn queued_rows(perspective: &PerspectiveInstance) -> Vec<Vec<String>> {
    let (_, ids) =
        Ad4mDb::with_global_instance(|db| db.get_pending_diffs(&perspective.uuid, None)).unwrap();
    ids.iter()
        .map(|id| {
            let row = Ad4mDb::with_global_instance(|db| {
                db.get_pending_diffs_among(&perspective.uuid, &[*id])
            })
            .unwrap();
            assert!(
                serde_json::to_string(&row).unwrap().len() <= MAX_COMMIT_BYTES,
                "a queued row is above the cap"
            );
            row.additions
                .iter()
                .map(|l| l.data.target.clone())
                .collect()
        })
        .collect()
}

/// The links made before the neighbourhood existed were never sent, and the
/// new room is empty: asking it which links it lacks is wasted work. When the
/// link language attaches after a publish, `attach_link_language` queues every
/// shared link once, in rows of at most `MAX_COMMIT_BYTES`, asks the language
/// nothing and sends nothing itself. The pending-diffs loop sends them.
#[tokio::test(start_paused = true)]
async fn the_attach_after_a_publish_queues_the_shared_set_for_the_loop() {
    let prefix = format!("{}-", link_pad());
    let fake = Arc::new(FakeLanguage::default());
    let perspective = published_perspective(&fake).await;
    let mut shared: Vec<String> = store_many_shared(&perspective, &prefix, 3_000)
        .into_iter()
        .map(|l| l.data.target)
        .collect();
    shared.sort();
    let remote = MissingRemote::holding(vec![]);

    perspective
        .attach_link_language(
            &DecoratedNeighbourhoodExpression::default(),
            missing_language(&fake, &remote),
        )
        .await;

    assert!(
        remote.ask_sizes().is_empty(),
        "the language is asked nothing"
    );
    assert_eq!(fake.attempts(), 0, "the attach sends nothing itself");
    let rows = queued_rows(&perspective);
    assert!(rows.len() >= 3, "{} rows", rows.len());
    let mut queued: Vec<String> = rows.into_iter().flatten().collect();
    queued.sort();
    assert_eq!(queued, shared, "each shared link is queued once");

    let task = start_loop(&perspective);
    run_until(Duration::from_secs(60), || pending(&perspective) == 0)
        .await
        .expect("the loop sends the queued links");
    task.abort();
    let mut committed = fake.committed();
    committed.sort();
    let expected: Vec<String> = shared.iter().map(|t| format!("+{t}")).collect();
    assert_eq!(committed, expected, "each link is sent once");
    assert!(fake
        .bytes
        .lock()
        .unwrap()
        .iter()
        .all(|b| *b <= MAX_COMMIT_BYTES));
    assert!(
        remote.ask_sizes().is_empty(),
        "the loop asks nothing either"
    );
}

/// The state decides whether the attach queues the shared links: a perspective
/// in `NeighbourhoodCreationInitiated` (published here, links not queued yet)
/// queues them; any other (it joined, or the links were queued before) queues
/// none.
#[tokio::test(start_paused = true)]
async fn the_attach_queues_the_shared_set_only_in_the_creation_state() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = published_perspective(&fake).await;
    store_many_shared(&perspective, "owed-", 5);
    let remote = MissingRemote::holding(vec![]);
    let nh = DecoratedNeighbourhoodExpression::default();
    let set_state = |state: PerspectiveState| perspective.persisted.update(|h| h.state = state);

    set_state(PerspectiveState::NeighbourhoodJoinInitiated).await;
    perspective
        .attach_link_language(&nh, missing_language(&fake, &remote))
        .await;
    assert!(
        queued_rows(&perspective).is_empty(),
        "a join queues nothing"
    );

    set_state(PerspectiveState::NeighbourhoodCreationInitiated).await;
    perspective
        .attach_link_language(&nh, missing_language(&fake, &remote))
        .await;
    let queued: usize = queued_rows(&perspective).iter().map(Vec::len).sum();
    assert_eq!(queued, 5, "a publish queues the shared set");
}

/// While a queue write fails, the attach retries and the state stays
/// `NeighbourhoodCreationInitiated`, also against a state another writer sets
/// (the sync loop, or the link language's own `Synced`): after this state, a
/// fallback pass refuses most of the shared set (`fallback_push_refused`) and
/// a restart queues nothing, so links not queued here are never sent. The
/// retry queues each shared link once, then the state moves on.
#[tokio::test(start_paused = true)]
async fn a_failed_queue_write_in_the_attach_is_retried_before_the_state_moves_on() {
    let prefix = format!("{}-", link_pad());
    let fake = Arc::new(FakeLanguage::default());
    let perspective = published_perspective(&fake).await;
    let mut shared: Vec<String> = store_many_shared(&perspective, &prefix, 3_000)
        .into_iter()
        .map(|l| l.data.target)
        .collect();
    shared.sort();
    let remote = MissingRemote::holding(vec![]);
    // The state change goes through the registered instance.
    crate::perspectives::register_perspective(perspective.uuid.clone(), perspective.clone());
    let sql = |sql: &str| Ad4mDb::with_global_instance(|db| db.execute_batch(sql)).unwrap();
    // RAISE(FAIL) keeps the trigger's own insert, so the write fails once.
    sql("CREATE TEMP TABLE failed_writes (n INTEGER); \
         CREATE TEMP TRIGGER fail_second_queue_write BEFORE INSERT ON perspective_diff \
         WHEN (SELECT count(*) FROM perspective_diff) = 1 \
         AND NOT EXISTS (SELECT 1 FROM failed_writes) \
         BEGIN INSERT INTO failed_writes VALUES (1); \
         SELECT RAISE(FAIL, 'disk I/O error'); END;");

    let nh = DecoratedNeighbourhoodExpression::default();
    let attach = perspective.attach_link_language(&nh, missing_language(&fake, &remote));
    // An attempt writes its rows with no await between them: one row queued
    // is the state between the failed attempt and the retry.
    let while_failed = async {
        run_until(Duration::from_secs(60), || pending(&perspective) == 1)
            .await
            .expect("the second queue write fails");
        // The pending-diffs loop and the fallback sync send only through the
        // language: without it, no row leaves before the retry, which would
        // queue that row's links again.
        assert!(
            !perspective.has_link_language().await,
            "no sender has the language while the queueing retries"
        );
        for state in [
            PerspectiveState::Synced,
            PerspectiveState::LinkLanguageInstalledButNotSynced,
        ] {
            perspective.update_perspective_state(state).await.unwrap();
            assert_eq!(
                perspective.persisted.load().state,
                PerspectiveState::NeighbourhoodCreationInitiated,
                "the state waits for the shared links to be queued"
            );
        }
    };
    tokio::join!(attach, while_failed);
    let state = perspective.persisted.load().state.clone();
    assert_eq!(state, PerspectiveState::LinkLanguageInstalledButNotSynced);
    // Once the links are queued, other writers move the state again.
    perspective
        .update_perspective_state(PerspectiveState::Synced)
        .await
        .unwrap();
    assert_eq!(perspective.persisted.load().state, PerspectiveState::Synced);
    crate::perspectives::unregister_perspective(&perspective.uuid);

    let rows = queued_rows(&perspective);
    assert!(rows.len() >= 3, "{} rows", rows.len());
    let mut queued: Vec<String> = rows.into_iter().flatten().collect();
    queued.sort();
    assert_eq!(queued, shared, "each shared link is queued once");
    assert!(
        remote.ask_sizes().is_empty(),
        "the language is asked nothing"
    );
    assert_eq!(fake.attempts(), 0, "the attach sends nothing itself");
}

/// A fallback pass that sends 3,000 large links (several batches), half the
/// shared set, and whose first commit, while in flight, sees the user remove a
/// link of a later batch: the store drops it and its removal is queued, as
/// `remove_link` does. The later batch does not send it: the link server keeps
/// no tombstone, so the addition after the removal would bring it back for
/// every member.
#[tokio::test(start_paused = true)]
async fn a_link_removed_during_a_fallback_push_is_not_sent_by_a_later_batch() {
    let prefix = format!("{}-", link_pad());
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let held = store_many_shared(&perspective, "held-", 3_000);
    let missing = store_many_shared(&perspective, &prefix, 3_000);
    let removed = Arc::new(std::sync::Mutex::new(None::<LinkExpression>));
    let store = perspective.sparql_store.clone();
    let uuid = perspective.uuid.clone();
    let fake_in = fake.clone();
    let removed_in = removed.clone();
    *perspective.link_language.write().await = Some(
        Language::with_test_commit(
            "fake-link-language".to_string(),
            Arc::new(move |diff: PerspectiveDiff| {
                let mut removed = removed_in.lock().unwrap();
                if removed.is_none() {
                    let in_first: HashSet<_> = diff.additions.iter().map(link_identity).collect();
                    let later = missing
                        .iter()
                        .find(|l| !in_first.contains(&link_identity(l)))
                        .expect("the push has more than one batch")
                        .clone();
                    store.remove_link(&later).unwrap();
                    let removal = PerspectiveDiff {
                        additions: vec![],
                        removals: vec![later.clone()],
                    };
                    Ad4mDb::with_global_instance(|db| db.add_pending_diff(&uuid, &removal))
                        .unwrap();
                    *removed = Some(later);
                }
                fake_in.commit(diff)
            }),
        )
        .with_test_render(Arc::new(move || {
            Ok(Some(Perspective {
                links: held.clone(),
            }))
        })),
    );

    assert!(perspective.ensure_public_links_are_shared().await);

    let removed = removed.lock().unwrap().clone().expect("a link was removed");
    assert!(fake.attempts() >= 3, "{}", fake.attempts());
    assert!(
        !fake
            .committed()
            .contains(&format!("+{}", removed.data.target)),
        "a later batch sent the removed link"
    );
    assert_eq!(fake.committed().len(), 2_999);
}

/// A link removed while the attach after a publish queues the shared set stays
/// removed. A removal (`remove_link`) writes the store under `persist_lock`,
/// then queues its removal; when that lands between the store check and the
/// queue write of `queue_unsent_shared_links`, the removal is queued before
/// the addition, the queue keeps the newest operation, and the link comes back
/// for every member. The step between the check and the write removes the link
/// at once when it can, else as soon as it can.
#[tokio::test(start_paused = true)]
async fn a_link_removed_while_the_publish_queues_the_shared_set_stays_removed() {
    fn remove(perspective: &PerspectiveInstance, link: &LinkExpression) {
        perspective.sparql_store.remove_link(link).unwrap();
        enqueue(
            perspective,
            &PerspectiveDiff::from_removals(vec![link.clone()]),
        );
    }

    let fake = Arc::new(FakeLanguage::default());
    let perspective = published_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "shared-", 3);
    let removing = Arc::new(std::sync::Mutex::new(None));
    let (p, removed, removing_in) = (perspective.clone(), shared[1].clone(), removing.clone());
    crate::perspectives::fallback_sync::test_hooks::between_check_and_queue(move || {
        if let Ok(_persisting) = p.persist_lock.try_lock() {
            remove(&p, &removed);
        } else {
            let p = p.clone();
            *removing_in.lock().unwrap() = Some(std::thread::spawn(move || {
                let _persisting = p.persist_lock.lock().unwrap();
                remove(&p, &removed);
            }));
        }
    });

    perspective
        .attach_link_language(
            &DecoratedNeighbourhoodExpression::default(),
            rendering_language(&fake, vec![]),
        )
        .await;
    if let Some(removal) = removing.lock().unwrap().take() {
        removal.join().unwrap();
    }

    let mut queued = queued_targets(&perspective);
    queued.sort();
    assert_eq!(
        queued,
        vec![shared[0].data.target.clone(), shared[2].data.target.clone()],
        "the removed link is queued to be sent again"
    );
}

/// Staging.8 on a neighbourhood published before it: the link language is
/// the old clone, whose `render()` answers its short mirror and is never null.
/// The fallback loop refuses on every pass, backs off to 5 minutes, and
/// neither commits nor queues anything, however long it runs.
#[tokio::test(start_paused = true)]
async fn the_fallback_loop_never_pushes_from_an_old_languages_short_mirror() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "l", 2_000);
    let renders = Arc::new(AtomicUsize::new(0));
    let (f, r, mirror) = (fake.clone(), renders.clone(), shared[..100].to_vec());
    *perspective.link_language.write().await = Some(
        Language::with_test_commit(
            "fake-link-language".to_string(),
            Arc::new(move |diff| f.commit(diff)),
        )
        .with_test_render(Arc::new(move || {
            r.fetch_add(1, Ordering::SeqCst);
            Ok(Some(Perspective {
                links: mirror.clone(),
            }))
        })),
    );

    let looping = perspective.clone();
    let task = tokio::spawn(async move { looping.fallback_sync_loop().await });
    tokio::time::sleep(Duration::from_secs(20 * 60)).await;
    perspective.is_teardown.store(true, Ordering::Release);
    task.await.unwrap();

    assert_eq!(fake.attempts(), 0, "nothing is committed");
    assert_eq!(pending(&perspective), 0, "nothing is queued");
    // Passes at 0, 60, 180, 420, 720 and 1020 s: the backoff doubles to 5 minutes.
    assert_eq!(renders.load(Ordering::SeqCst), 6);
    assert_eq!(
        *perspective.fallback_sync_interval.lock().await,
        Duration::from_secs(300)
    );
}

/// While the queue holds diffs, the fallback loop does not ask the language
/// what the room lacks: the queue sends those links, and a pass would hold
/// `share_links_mutex`, which each commit of the queue needs. The first pass
/// after the queue is empty sends the link no diff holds.
#[tokio::test(start_paused = true)]
async fn the_fallback_loop_waits_until_the_queue_is_empty() {
    let fake = Arc::new(FakeLanguage::default());
    fake.down.store(true, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    store_shared(&perspective, "queued");
    store_shared(&perspective, "missing");
    enqueue(&perspective, &add("queued"));
    let renders = Arc::new(AtomicUsize::new(0));
    let (f, r, rendered) = (fake.clone(), renders.clone(), fake.clone());
    *perspective.link_language.write().await = Some(
        Language::with_test_commit(
            "fake-link-language".to_string(),
            Arc::new(move |diff| f.commit(diff)),
        )
        // The remote holds what the language accepted so far.
        .with_test_render(Arc::new(move || {
            r.fetch_add(1, Ordering::SeqCst);
            Ok(Some(Perspective {
                links: rendered
                    .committed()
                    .iter()
                    .filter_map(|c| c.strip_prefix('+'))
                    .map(|target| link("did:key:alice", target))
                    .collect(),
            }))
        })),
    );

    let looping = perspective.clone();
    let fallback = tokio::spawn(async move { looping.fallback_sync_loop().await });
    tokio::time::sleep(Duration::from_secs(10 * 60)).await;
    assert_eq!(renders.load(Ordering::SeqCst), 0, "no pass while queued");

    fake.down.store(false, Ordering::SeqCst);
    let queue = start_loop(&perspective);
    run_until(Duration::from_secs(120), || {
        fake.committed().contains(&"+missing".to_string())
    })
    .await
    .expect("the first pass after the queue drains sends the missing link");
    perspective.is_teardown.store(true, Ordering::Release);
    queue.await.unwrap();
    fallback.await.unwrap();

    assert_eq!(fake.committed(), vec!["+queued", "+missing"]);
}

/// The attach after a publish queues the shared links no queued or parked
/// diff holds: a link already waiting in the queue (a commit made before the
/// link language attached) is not queued twice, so the queue sends it once.
#[tokio::test(start_paused = true)]
async fn the_attach_after_a_publish_does_not_queue_a_queued_link_again() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = published_perspective(&fake).await;
    store_many_shared(&perspective, "l", 30);
    store_shared(&perspective, "queued");
    enqueue(&perspective, &add("queued"));

    perspective
        .attach_link_language(
            &DecoratedNeighbourhoodExpression::default(),
            rendering_language(&fake, vec![]),
        )
        .await;

    let queued: Vec<String> = queued_rows(&perspective).into_iter().flatten().collect();
    assert_eq!(queued.len(), 31, "{queued:?}");
    assert_eq!(queued.iter().filter(|t| *t == "queued").count(), 1);
}

/// An executor that was offline wrote most of its shared set while away:
/// those commits failed and wait in the queue. The fallback leaves queued
/// links to the queue, so it neither refuses nor sends them, and the queue
/// delivers all of them.
#[tokio::test(start_paused = true)]
async fn an_offline_backlog_larger_than_half_the_shared_set_goes_through_the_queue() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let on_server = store_many_shared(&perspective, "s", 20);
    for target in targets("offline", 80) {
        store_shared(&perspective, &target);
        enqueue(&perspective, &add(&target));
    }
    *perspective.link_language.write().await = Some(rendering_language(&fake, on_server));

    assert!(
        perspective.ensure_public_links_are_shared().await,
        "not refused"
    );
    assert_eq!(
        fake.attempts(),
        0,
        "the fallback leaves the backlog to the queue"
    );

    let task = start_loop(&perspective);
    run_until(Duration::from_secs(600), || pending(&perspective) == 0)
        .await
        .expect("the queue drains the backlog");
    task.abort();
    assert_eq!(fake.committed().len(), 80);
}

/// #1991: a language that answers `perspectiveSyncMissing` is asked which of
/// the shared links it lacks, in batches of at most `MISSING_BATCH`, never for
/// the whole room (`missing_language`'s `render` panics). The answers of all
/// batches are combined, and a second ask of just the candidates (the fence)
/// precedes the commit.
#[tokio::test(start_paused = true)]
async fn the_fallback_sync_asks_what_is_missing_in_batches() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "l", 1_203);
    let lacking = ["l7", "l600", "l1202"];
    let remote = MissingRemote::holding(
        shared
            .iter()
            .filter(|l| !lacking.contains(&l.data.target.as_str()))
            .cloned()
            .collect(),
    );
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(remote.ask_sizes(), vec![500, 500, 203, 3]);
    let mut committed = fake.committed();
    committed.sort();
    assert_eq!(committed, vec!["+l1202", "+l600", "+l7"]);
    assert_eq!(fake.attempts(), 1, "one commit");
}

/// A null answer to any ask, a batch of the scan or the fence, means the
/// language does not know the remote: the pass commits nothing and fails.
#[tokio::test(start_paused = true)]
async fn a_null_missing_answer_commits_nothing() {
    for null_at in 0..4 {
        let fake = Arc::new(FakeLanguage::default());
        let perspective = neighbourhood_perspective(&fake).await;
        let shared = store_many_shared(&perspective, "l", 1_203);
        let remote = Arc::new(MissingRemote {
            held: std::sync::Mutex::new(shared[3..].to_vec()),
            null_at: Some(null_at),
            ..Default::default()
        });
        *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

        assert!(
            !perspective.ensure_public_links_are_shared().await,
            "null at ask {null_at}"
        );
        assert_eq!(
            fake.attempts(),
            0,
            "null at ask {null_at}: nothing committed"
        );
        assert_eq!(
            remote.ask_sizes().len(),
            null_at + 1,
            "no ask after the null"
        );
    }
}

/// The refusal counts the candidates of all batches together: 12,303 of
/// 12,803 missing is refused, though no single batch of 500 is most of the
/// shared set. A refused pass does not ask the fence either.
#[tokio::test(start_paused = true)]
async fn the_fallback_sync_refuses_most_of_the_shared_set_over_all_batches() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "l", 12_803);
    let remote = MissingRemote::holding(shared[..500].to_vec());
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(!perspective.ensure_public_links_are_shared().await);

    assert_eq!(fake.attempts(), 0, "nothing is committed");
    assert_eq!(remote.ask_sizes().len(), 26, "the scan only, no fence");
}

/// A minority of the shared set across batches still goes through.
#[tokio::test(start_paused = true)]
async fn the_fallback_sync_sends_a_minority_found_over_several_batches() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "l", 1_100);
    let remote = MissingRemote::holding(shared[..700].to_vec());
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(remote.ask_sizes(), vec![500, 500, 100, 400]);
    assert_eq!(fake.committed().len(), 400);
}

/// The fence: a candidate the remote gains between the scan and the second
/// ask (another member's copy, or our own commit applied meanwhile) is not
/// committed again.
#[tokio::test(start_paused = true)]
async fn a_link_the_remote_gains_before_the_fence_is_not_committed() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "l", 10);
    let remote = MissingRemote::holding(shared[3..].to_vec());
    *remote.gains.lock().unwrap() = Some((0, shared[1].clone()));
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(remote.ask_sizes(), vec![10, 3]);
    let mut committed = fake.committed();
    committed.sort();
    assert_eq!(committed, vec!["+l0", "+l2"]);
}

/// A fence that finds nothing left commits nothing.
#[tokio::test(start_paused = true)]
async fn a_fence_that_finds_nothing_missing_commits_nothing() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "l", 10);
    let remote = MissingRemote::holding(shared[1..].to_vec());
    *remote.gains.lock().unwrap() = Some((0, shared[0].clone()));
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(remote.ask_sizes(), vec![10, 1]);
    assert_eq!(fake.attempts(), 0);
}

/// The store and the queue can change while the language is asked, up to the
/// last ask (the fence). A link removed meanwhile is not sent: the link server
/// keeps no tombstone, so a commit would bring it back for every member. A
/// link a commit queued meanwhile is left to the queue.
#[tokio::test(start_paused = true)]
async fn links_removed_or_queued_during_the_fence_are_not_committed() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let shared = store_many_shared(&perspective, "l", 10);
    let remote = MissingRemote::holding(shared[3..].to_vec());
    let store = perspective.sparql_store.clone();
    let uuid = perspective.uuid.clone();
    let removed = shared[0].clone();
    let fake_in = fake.clone();
    let remote_in = remote.clone();
    let asks = Arc::new(AtomicUsize::new(0));
    *perspective.link_language.write().await = Some(
        Language::with_test_commit(
            "fake-link-language".to_string(),
            Arc::new(move |diff| fake_in.commit(diff)),
        )
        .with_test_missing(Arc::new(move |links| {
            // During the fence, the user removes l0 and a commit queues l1.
            if asks.fetch_add(1, Ordering::SeqCst) == 1 {
                store.remove_link(&removed).unwrap();
                Ad4mDb::with_global_instance(|db| db.add_pending_diff(&uuid, &add("l1"))).unwrap();
            }
            Ok(remote_in.missing(links))
        })),
    );

    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(
        remote.ask_sizes(),
        vec![10, 3],
        "l0 and l1 are still asked in the fence"
    );
    assert_eq!(fake.committed(), vec!["+l2"]);
}

/// Queued and parked links belong to the queue: they are never asked about
/// and never sent by the fallback.
#[tokio::test(start_paused = true)]
async fn the_missing_ask_leaves_queued_and_parked_links_to_the_queue() {
    let fake = Arc::new(FakeLanguage::default());
    fake.fail_next.store(2, Ordering::SeqCst);
    let perspective = neighbourhood_perspective(&fake).await;
    enqueue(&perspective, &add("a"));
    enqueue(&perspective, &add("b"));
    let task = start_loop(&perspective);
    run_until(Duration::from_secs(60), || pending(&perspective) == 0)
        .await
        .expect("the queue drains");
    task.abort();
    assert_eq!(parked_targets(&perspective), vec!["a"]);
    enqueue(&perspective, &add("queued"));

    for target in ["a", "b", "queued", "missing"] {
        store_shared(&perspective, target);
    }
    let remote = MissingRemote::holding(vec![link("did:key:alice", "b")]);
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert!(!remote.asked("a"), "the parked link is not asked about");
    assert!(
        !remote.asked("queued"),
        "the queued link is not asked about"
    );
    assert_eq!(fake.committed(), vec!["+b", "+missing"]);
    assert_eq!(pending(&perspective), 1);
}

/// A queued diff that names a stored link with `""` for its predicate holds
/// that link (the store reads it back as none), so it is not asked about.
/// The stored link is asked as stored; a remote that holds it with `""`
/// holds it.
#[tokio::test(start_paused = true)]
async fn the_missing_ask_matches_an_empty_predicate_to_none() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let with_predicate = |target: &str, predicate: Option<&str>| LinkExpression {
        data: Link {
            predicate: predicate.map(str::to_string),
            ..link("did:key:alice", target).data
        },
        ..link("did:key:alice", target)
    };
    for target in ["queued", "plain"] {
        perspective
            .sparql_store
            .add_link(&LinkExpression {
                status: Some(LinkStatus::Shared),
                ..with_predicate(target, None)
            })
            .unwrap();
    }
    enqueue(
        &perspective,
        &PerspectiveDiff {
            additions: vec![with_predicate("queued", Some(""))],
            removals: vec![],
        },
    );
    let remote = MissingRemote::holding(vec![with_predicate("plain", Some(""))]);
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert!(!remote.asked("queued"));
    assert!(remote.asked("plain"));
    assert_eq!(fake.attempts(), 0, "{:?}", fake.committed());
}

/// The links the fallback asks about are the store's copies, read back from
/// SPARQL. server-link-language's `missing` keys a link by its exact strings
/// (`hashLink`: source, predicate or null, target, author, timestamp), with no
/// normalising. So the copies must keep those strings exactly, or a link the
/// room holds reads as missing on every pass. The remote here keys links the
/// same way and holds the links as they were written: a fractional-second
/// timestamp with an offset, literal and unicode targets, and no predicate.
#[tokio::test(start_paused = true)]
async fn the_store_copy_of_a_link_matches_the_remote_s_exact_strings() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    let written: Vec<LinkExpression> = [
        (
            "2099-11-28T01:02:03.456789123+00:00",
            "literal://string:caf%C3%A9%20%E2%98%95",
            Some("ad4m://has"),
        ),
        ("2099-11-28T01:02:03Z", "literal://number:1.50", None),
        (
            "2099-11-28T01:02:03.4+10:00",
            "ad4m://café ☕",
            Some("flux://has_message"),
        ),
    ]
    .into_iter()
    .map(|(timestamp, target, predicate)| LinkExpression {
        timestamp: timestamp.to_string(),
        data: Link {
            source: "ad4m://self".to_string(),
            predicate: predicate.map(str::to_string),
            target: target.to_string(),
        },
        ..link("did:key:alice", target)
    })
    .collect();
    for link in &written {
        perspective
            .sparql_store
            .add_link(&LinkExpression {
                status: Some(LinkStatus::Shared),
                ..link.clone()
            })
            .unwrap();
    }
    let key = |l: &LinkExpression| {
        serde_json::json!({
            "source": l.data.source,
            "predicate": l.data.predicate,
            "target": l.data.target,
            "author": l.author,
            "timestamp": l.timestamp,
        })
        .to_string()
    };
    let held: HashSet<String> = written.iter().map(key).collect();
    let asked = Arc::new(std::sync::Mutex::new(Vec::new()));
    let asked_in = asked.clone();
    let fake_in = fake.clone();
    *perspective.link_language.write().await = Some(
        Language::with_test_commit(
            "fake-link-language".to_string(),
            Arc::new(move |diff| fake_in.commit(diff)),
        )
        .with_test_missing(Arc::new(move |links| {
            asked_in.lock().unwrap().extend(links.iter().map(key));
            Ok(Some(
                links
                    .iter()
                    .filter(|l| !held.contains(&key(l)))
                    .cloned()
                    .collect(),
            ))
        })),
    );

    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(asked.lock().unwrap().len(), 3, "every copy is asked about");
    assert_eq!(fake.attempts(), 0, "{:?}", fake.committed());
}

/// Store a Shared link of `author` to `target`, written at `timestamp`.
fn store_shared_written(
    perspective: &PerspectiveInstance,
    author: &str,
    target: &str,
    timestamp: chrono::DateTime<chrono::Utc>,
) {
    perspective
        .sparql_store
        .add_link(&LinkExpression {
            timestamp: timestamp.to_rfc3339_opts(chrono::SecondsFormat::Millis, true),
            status: Some(LinkStatus::Shared),
            ..link(author, target)
        })
        .unwrap();
}

/// Store a Shared link of `author` to `target`, written before the instance started.
fn store_shared_before_start(perspective: &PerspectiveInstance, target: &str) {
    perspective
        .sparql_store
        .add_link(&LinkExpression {
            timestamp: WRITTEN_BEFORE_START.to_string(),
            status: Some(LinkStatus::Shared),
            ..link("did:key:alice", target)
        })
        .unwrap();
}

/// The pending-diffs table owns the writes from before the instance started, so the first pass
/// asks only about the links written since the instance was created. The ask costs the writes
/// since the start, not the neighbourhood.
#[tokio::test(start_paused = true)]
async fn the_first_fallback_pass_asks_only_links_written_since_the_instance_started() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    for i in 0..50 {
        store_shared_before_start(&perspective, &format!("old{i}"));
    }
    for i in 0..3 {
        store_shared_written(
            &perspective,
            "did:key:alice",
            &format!("new{i}"),
            chrono::Utc::now(),
        );
    }
    let remote = MissingRemote::holding(vec![]);
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(perspective.ensure_public_links_are_shared().await);

    let mut asks = remote.asks.lock().unwrap().clone();
    asks.iter_mut().for_each(|ask| ask.sort());
    assert_eq!(
        asks,
        vec![
            vec!["new0".to_string(), "new1".to_string(), "new2".to_string()],
            vec!["new0".to_string(), "new1".to_string(), "new2".to_string()],
        ],
        "the first pass asks about the new links only, not the 50 older ones"
    );
}

/// The next pass asks only about the links written since the last pass started.
#[tokio::test(start_paused = true)]
async fn the_second_fallback_pass_asks_only_links_written_since_the_first_started() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    for i in 0..50 {
        store_shared_before_start(&perspective, &format!("old{i}"));
    }
    let remote = MissingRemote::holding(vec![]);
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(perspective.ensure_public_links_are_shared().await);
    assert!(
        remote.asks.lock().unwrap().is_empty(),
        "the first pass asks nothing"
    );

    for i in 0..3 {
        store_shared_written(
            &perspective,
            "did:key:alice",
            &format!("new{i}"),
            chrono::Utc::now(),
        );
    }
    let asks_before = remote.asks.lock().unwrap().len();
    assert!(perspective.ensure_public_links_are_shared().await);

    let mut asks = remote.asks.lock().unwrap()[asks_before..].to_vec();
    asks.iter_mut().for_each(|ask| ask.sort());
    assert_eq!(
        asks,
        vec![
            vec!["new0".to_string(), "new1".to_string(), "new2".to_string()],
            vec!["new0".to_string(), "new1".to_string(), "new2".to_string()],
        ],
        "the second pass asks only about the new links, whatever the neighbourhood holds"
    );
}

/// A link another agent wrote is the room's, not this executor's commit's: it
/// is not asked about, in the first pass or after.
#[tokio::test(start_paused = true)]
async fn the_fallback_pass_does_not_ask_about_links_other_agents_wrote() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    store_shared(&perspective, "mine");
    store_shared_written(&perspective, "did:key:bob", "theirs", chrono::Utc::now());
    let remote = MissingRemote::holding(vec![link("did:key:alice", "mine")]);
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(perspective.ensure_public_links_are_shared().await);

    assert!(remote.asked("mine"));
    assert!(!remote.asked("theirs"));
    assert_eq!(fake.attempts(), 0, "{:?}", fake.committed());
}

/// A pass that fails does not move the watermark: the next one asks again
/// about the links the failed one covered.
#[tokio::test(start_paused = true)]
async fn a_failed_fallback_pass_does_not_move_the_watermark() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    store_many_shared(&perspective, "recent", 5);
    let remote = Arc::new(MissingRemote {
        null_at: Some(0),
        ..Default::default()
    });
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));

    assert!(!perspective.ensure_public_links_are_shared().await);
    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(
        remote.ask_sizes(),
        vec![5, 5, 5],
        "the null answer, then the whole set again"
    );
}

/// An import brings links with timestamps older than the watermark: the next
/// pass asks about all the local links again.
#[tokio::test(start_paused = true)]
async fn a_forgotten_watermark_asks_about_every_local_link_again() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    for i in 0..4 {
        store_shared_before_start(&perspective, &format!("old{i}"));
    }
    let remote = MissingRemote::holding(vec![]);
    *perspective.link_language.write().await = Some(missing_language(&fake, &remote));
    assert!(perspective.ensure_public_links_are_shared().await);
    assert!(
        remote.asks.lock().unwrap().is_empty(),
        "the links are older than the start"
    );
    let asks_before = remote.asks.lock().unwrap().len();

    perspective.forget_fallback_watermark();
    assert!(perspective.ensure_public_links_are_shared().await);

    assert_eq!(remote.ask_sizes()[asks_before..], [4, 4]);
}

/// A language without `perspectiveSyncMissing` is compared with its render,
/// every Shared link, whatever the watermark.
#[tokio::test(start_paused = true)]
async fn a_language_without_missing_is_compared_with_its_whole_render_every_pass() {
    let fake = Arc::new(FakeLanguage::default());
    let perspective = neighbourhood_perspective(&fake).await;
    store_shared(&perspective, "kept");
    *perspective.link_language.write().await = Some(rendering_language(
        &fake,
        vec![link("did:key:alice", "kept")],
    ));
    assert!(perspective.ensure_public_links_are_shared().await);
    assert!(fake.committed().is_empty());

    // A link with an old timestamp, and one by another agent, both missing from the render.
    store_shared_before_start(&perspective, "old-missing");
    store_shared_written(&perspective, "did:key:bob", "theirs", chrono::Utc::now());
    assert!(perspective.ensure_public_links_are_shared().await);

    let mut committed = fake.committed();
    committed.sort();
    assert_eq!(committed, vec!["+old-missing", "+theirs"]);
}
