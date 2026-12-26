//! A perspective with nothing to do wakes none of its background loops.
//!
//! Each test runs one loop of `start_background_tasks` inside a future that
//! counts its polls. A parked loop is polled again only when something wakes
//! it, so the count stays put while the clock runs on; a loop on a timer is
//! polled once per tick. Each test then does the work the loop waits for and
//! checks that the loop wakes and does it.

use super::*;
use crate::db::Ad4mDb;
use crate::types::{ExpressionProof, Link, PerspectiveState};
use std::future::Future;
use std::pin::Pin;
use std::sync::atomic::AtomicUsize;
use std::task::{Context, Poll};

/// Counts the polls of the future it wraps.
struct Counted<F> {
    inner: Pin<Box<F>>,
    polls: Arc<AtomicUsize>,
}

impl<F: Future> Future for Counted<F> {
    type Output = F::Output;

    fn poll(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<Self::Output> {
        self.polls.fetch_add(1, Ordering::SeqCst);
        self.inner.as_mut().poll(cx)
    }
}

/// Spawns `fut` and returns its task and poll counter.
fn spawn_counted<F>(fut: F) -> (tokio::task::JoinHandle<()>, Arc<AtomicUsize>)
where
    F: Future<Output = ()> + Send + 'static,
{
    let polls = Arc::new(AtomicUsize::new(0));
    let counted = Counted {
        inner: Box::pin(fut),
        polls: polls.clone(),
    };
    (tokio::spawn(counted), polls)
}

/// How long the idle tests let the paused clock run.
const IDLE: Duration = Duration::from_secs(600);

/// The polls of `polls` once the loop has settled, then after `IDLE` more of
/// the (paused) clock.
async fn polls_over_idle(polls: &AtomicUsize) -> (usize, usize) {
    tokio::time::sleep(Duration::from_secs(10)).await;
    let settled = polls.load(Ordering::SeqCst);
    tokio::time::sleep(IDLE).await;
    (settled, polls.load(Ordering::SeqCst))
}

fn local_perspective() -> PerspectiveInstance {
    Ad4mDb::init_global_instance(":memory:").unwrap();
    PerspectiveInstance::new(
        PerspectiveHandle {
            uuid: Uuid::new_v4().to_string(),
            name: Some("idle".to_string()),
            shared_url: None,
            neighbourhood: None,
            state: PerspectiveState::Private,
            owners: None,
        },
        None,
    )
}

fn diff(target: &str) -> PerspectiveDiff {
    PerspectiveDiff {
        additions: vec![LinkExpression {
            author: "did:key:alice".to_string(),
            timestamp: "2026-10-16T00:00:00.000Z".to_string(),
            data: Link {
                source: "ad4m://self".to_string(),
                predicate: Some("ad4m://has".to_string()),
                target: target.to_string(),
            },
            proof: ExpressionProof::default(),
            status: None,
        }],
        removals: vec![],
    }
}

/// A language that records the targets of the links it is sent.
fn recording_language(sent: &Arc<std::sync::Mutex<Vec<String>>>) -> Language {
    let sent = sent.clone();
    Language::with_test_commit(
        "fake-link-language".to_string(),
        Arc::new(move |diff| {
            let mut sent = sent.lock().unwrap();
            sent.extend(diff.additions.iter().map(|l| l.data.target.clone()));
            Ok(None)
        }),
    )
}

async fn wait_until(limit: Duration, mut done: impl FnMut() -> bool) -> bool {
    let start = tokio::time::Instant::now();
    while start.elapsed() < limit {
        if done() {
            return true;
        }
        tokio::time::sleep(Duration::from_millis(100)).await;
    }
    done()
}

#[tokio::test(start_paused = true)]
async fn pending_diffs_loop_with_an_empty_queue_is_not_woken_and_wakes_for_a_diff() {
    let perspective = local_perspective();
    let sent = Arc::new(std::sync::Mutex::new(Vec::new()));
    *perspective.link_language.write().await = Some(recording_language(&sent));
    let looping = perspective.clone();
    let (task, polls) = spawn_counted(async move { looping.pending_diffs_loop().await });

    let (settled, after) = polls_over_idle(&polls).await;
    assert_eq!(after, settled, "an empty queue wakes the loop");

    Ad4mDb::with_global_instance(|db| db.add_pending_diff(&perspective.uuid, &diff("queued")))
        .unwrap();
    perspective.wakes.pending_diffs.notify_one();
    assert!(
        wait_until(Duration::from_secs(30), || !sent.lock().unwrap().is_empty()).await,
        "a queued diff reaches the link language"
    );
    assert_eq!(*sent.lock().unwrap(), vec!["queued".to_string()]);
    task.abort();
}

#[tokio::test(start_paused = true)]
async fn pending_diffs_loop_without_a_link_language_waits_for_one() {
    let perspective = local_perspective();
    Ad4mDb::with_global_instance(|db| db.add_pending_diff(&perspective.uuid, &diff("early")))
        .unwrap();
    let looping = perspective.clone();
    let (task, polls) = spawn_counted(async move { looping.pending_diffs_loop().await });

    let (settled, after) = polls_over_idle(&polls).await;
    assert_eq!(
        after, settled,
        "a queue with no language to send to wakes the loop"
    );

    // What `attach_link_language` does after it sets the language.
    let sent = Arc::new(std::sync::Mutex::new(Vec::new()));
    *perspective.link_language.write().await = Some(recording_language(&sent));
    perspective.wakes.pending_diffs.notify_one();
    assert!(
        wait_until(Duration::from_secs(30), || !sent.lock().unwrap().is_empty()).await,
        "the queued diff is sent once the language attaches"
    );
    task.abort();
}

#[tokio::test(start_paused = true)]
async fn nh_sync_loop_of_a_perspective_without_a_link_language_is_not_woken() {
    let perspective = local_perspective();
    let looping = perspective.clone();
    let (task, polls) = spawn_counted(async move { looping.nh_sync_loop().await });

    let (settled, after) = polls_over_idle(&polls).await;
    assert_eq!(after, settled, "the sync loop of a local perspective wakes");
    task.abort();
}

#[tokio::test(start_paused = true)]
async fn fallback_sync_loop_of_a_perspective_without_a_neighbourhood_is_not_woken() {
    let perspective = local_perspective();
    let looping = perspective.clone();
    let (task, polls) = spawn_counted(async move { looping.fallback_sync_loop().await });

    let (settled, after) = polls_over_idle(&polls).await;
    assert_eq!(
        after, settled,
        "the fallback sync loop of a local perspective wakes"
    );
    task.abort();
}

#[tokio::test(start_paused = true)]
async fn auto_processor_supervisor_of_a_perspective_without_a_processor_is_not_woken() {
    let (perspective, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let looping = perspective.clone();
    let (task, polls) = spawn_counted(async move { looping.auto_processor_supervisor().await });

    let (settled, after) = polls_over_idle(&polls).await;
    assert_eq!(
        after, settled,
        "the supervisor of a perspective with no processor wakes"
    );
    task.abort();
}

#[tokio::test(start_paused = true)]
async fn auto_processor_supervisor_in_multi_user_mode_is_not_woken_without_a_processor() {
    let _multi_user = crate::test_utils::MultiUserMode::on();
    let (perspective, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let looping = perspective.clone();
    let (task, polls) = spawn_counted(async move { looping.auto_processor_supervisor().await });

    let (settled, after) = polls_over_idle(&polls).await;
    assert_eq!(
        after, settled,
        "the user supervisor of a perspective with no processor wakes"
    );
    task.abort();
}

#[tokio::test(start_paused = true)]
async fn auto_processor_supervisor_starts_when_the_processor_class_arrives() {
    let (mut perspective, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let looping = perspective.clone();
    let (task, polls) = spawn_counted(async move { looping.auto_processor_supervisor().await });
    let (settled, after) = polls_over_idle(&polls).await;
    assert_eq!(after, settled);

    crate::perspectives::auto_processor::config::ensure_auto_processor_class(
        &mut perspective,
        &ctx,
    )
    .await
    .expect("register the class");
    tokio::time::sleep(IDLE).await;
    assert!(
        polls.load(Ordering::SeqCst) > after,
        "the watch loop runs once a processor can exist"
    );
    task.abort();
}

/// Real clock: the subscription loop's check runs on blocking threads.
#[tokio::test]
async fn subscribed_queries_loop_is_not_woken_when_idle_and_wakes_for_a_write() {
    let (mut perspective, _, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let query = "SELECT ?s ?o WHERE { ?s <ns://title> ?o . }";
    let (id, _, _) = perspective
        .subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            query.into(),
            Uuid::new_v4().to_string(),
            "c".into(),
            None,
        )
        .await
        .expect("subscribe");
    let looping = perspective.clone();
    let (task, polls) = spawn_counted(async move { looping.subscribed_queries_loop().await });

    tokio::time::sleep(Duration::from_millis(300)).await;
    let settled = polls.load(Ordering::SeqCst);
    tokio::time::sleep(Duration::from_millis(1500)).await;
    assert_eq!(
        polls.load(Ordering::SeqCst),
        settled,
        "an idle perspective wakes its subscription loop"
    );

    perspective
        .add_link(
            Link {
                source: "ns://a".into(),
                predicate: Some("ns://title".into()),
                target: "literal://string:hello".into(),
            },
            LinkStatus::Local,
            None,
            &ctx,
        )
        .await
        .expect("add_link");
    let expected = perspective.sparql_query(query.into()).expect("query");
    let deadline = std::time::Instant::now() + Duration::from_secs(10);
    loop {
        let result = perspective.subscribed_queries.lock().await[&id]
            .last_result
            .clone();
        if result == expected {
            break;
        }
        assert!(
            std::time::Instant::now() < deadline,
            "the live query did not update after a write"
        );
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
    task.abort();
}
