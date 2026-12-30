//! How many re-runs of live queries go at once, and on which thread.

use futures::future::BoxFuture;
use std::sync::{Arc, LazyLock};
use tokio::sync::Semaphore;

/// Test hook: how many evaluations re-check passes ran, per perspective, and a
/// gate that holds each of them where it starts.
#[cfg(test)]
pub(in crate::perspectives) mod evaluations {
    use std::collections::HashMap;
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
    use std::sync::{Arc, Condvar, LazyLock, Mutex};
    use std::time::Duration;

    static EVALUATIONS: LazyLock<Mutex<HashMap<String, usize>>> = LazyLock::new(Default::default);
    static GATES: LazyLock<Mutex<HashMap<String, Arc<Gate>>>> = LazyLock::new(Default::default);

    /// How long a held evaluation waits for its gate to open before it goes on
    /// (the gate then reports it): a test that never opens it still ends.
    const HOLD_LIMIT: Duration = Duration::from_secs(30);

    /// Holds every evaluation of one perspective, on the thread that runs it,
    /// until `open` is called. A test learns that evaluations are in progress
    /// at the same time from `arrivals`, with no clock.
    #[derive(Default)]
    pub(in crate::perspectives) struct Gate {
        arrived: AtomicUsize,
        gave_up: AtomicBool,
        opened: Mutex<bool>,
        opened_changed: Condvar,
        arrival: tokio::sync::Notify,
    }

    impl Gate {
        /// Hold the evaluations of `perspective_uuid` until the gate opens.
        pub(in crate::perspectives) fn install(perspective_uuid: &str) -> Arc<Gate> {
            let gate = Arc::new(Gate::default());
            GATES
                .lock()
                .unwrap()
                .insert(perspective_uuid.to_string(), gate.clone());
            gate
        }

        fn hold(&self) {
            self.arrived.fetch_add(1, Ordering::AcqRel);
            self.arrival.notify_waiters();
            let opened = self.opened.lock().unwrap();
            let (_opened, timeout) = self
                .opened_changed
                .wait_timeout_while(opened, HOLD_LIMIT, |opened| !*opened)
                .unwrap();
            if timeout.timed_out() {
                self.gave_up.store(true, Ordering::Release);
            }
        }

        /// Resolve once `n` evaluations are held at once.
        pub(in crate::perspectives) async fn arrivals(&self, n: usize) {
            loop {
                let arrival = self.arrival.notified();
                tokio::pin!(arrival);
                arrival.as_mut().enable();
                if self.arrived.load(Ordering::Acquire) >= n {
                    return;
                }
                arrival.await;
            }
        }

        pub(in crate::perspectives) fn open(&self) {
            *self.opened.lock().unwrap() = true;
            self.opened_changed.notify_all();
        }

        /// Whether a held evaluation waited out `HOLD_LIMIT` with the gate shut.
        pub(in crate::perspectives) fn gave_up(&self) -> bool {
            self.gave_up.load(Ordering::Acquire)
        }
    }

    pub(in crate::perspectives) fn note(perspective_uuid: &str) {
        *EVALUATIONS
            .lock()
            .unwrap()
            .entry(perspective_uuid.to_string())
            .or_default() += 1;
        let gate = GATES.lock().unwrap().get(perspective_uuid).cloned();
        if let Some(gate) = gate {
            gate.hold();
        }
    }

    pub(in crate::perspectives) fn count(perspective_uuid: &str) -> usize {
        EVALUATIONS
            .lock()
            .unwrap()
            .get(perspective_uuid)
            .copied()
            .unwrap_or(0)
    }
}

/// The most subscription re-checks that run at once in the executor.
const MAX_CONCURRENT_RECHECKS: usize = 8;

/// How many re-checks run at once across all perspectives: one per core,
/// at most [`MAX_CONCURRENT_RECHECKS`]. A perspective can hold many
/// subscriptions, each perspective runs its own passes, and each running
/// re-check holds a thread of the blocking pool the executor shares.
pub(in crate::perspectives::perspective_instance) fn recheck_concurrency() -> usize {
    std::thread::available_parallelism()
        .map_or(1, |n| n.get())
        .min(MAX_CONCURRENT_RECHECKS)
}

/// The executor's re-check slots, shared by every perspective's passes.
pub(in crate::perspectives::perspective_instance) static RECHECK_SLOTS: LazyLock<Arc<Semaphore>> =
    LazyLock::new(|| Arc::new(Semaphore::new(recheck_concurrency())));

/// The share of the pool's slots subscription-driven runs — a model
/// subscription's first run and every re-check (`RunLane::Subscription`),
/// and a SPARQL live query's first eval and every re-check
/// ([`run_rechecks`]) — may hold at once: half of [`RECHECK_SLOTS`], at
/// least one. Interactive `modelQuery` calls wait on `RECHECK_SLOTS`
/// alone, so a burst of subscription opens or a re-check pass can fill at
/// most this many of the pool: the reads a client is waiting on keep the
/// other half instead of queueing behind live queries. On a one-core
/// executor the share is the whole pool — an interactive read can wait
/// behind a live query there.
pub(in crate::perspectives::perspective_instance) static SUB_RUN_SLOTS: LazyLock<Arc<Semaphore>> =
    LazyLock::new(|| Arc::new(Semaphore::new((recheck_concurrency() / 2).max(1))));

/// Run one pass's subscription re-checks off the async workers, each
/// holding a permit of `share` and one of `pool` while it runs — the two
/// slots a subscription-driven model run holds (`RunLane`), which cap
/// subscription work at the share without letting it run beside a full
/// interactive pool — and return their outputs in the order they finish.
///
/// A re-check reads the SPARQL store synchronously: a raw SPARQL
/// subscription through `query_terms`, a model subscription in parts
/// of its model query. Each re-check runs on a blocking-pool thread
/// that drives its future with `Handle::block_on`, so the store work never
/// holds an async worker, nor the task that runs the perspective's
/// background loops (`start_background_tasks` joins them on one task).
/// A re-check is spawned only once it holds both permits — `share` first,
/// `pool` second, the order a subscription model run takes them in — so all
/// passes of all perspectives together run at most `share`'s permits of
/// re-checks; one that panics is logged and yields nothing.
#[cfg(not(target_arch = "wasm32"))]
pub(in crate::perspectives::perspective_instance) async fn run_rechecks<T: Send + 'static>(
    checks: Vec<BoxFuture<'static, T>>,
    share: &Arc<Semaphore>,
    pool: &Arc<Semaphore>,
) -> Vec<T> {
    let runtime = tokio::runtime::Handle::current();
    let mut running = tokio::task::JoinSet::new();
    let mut outputs = Vec::with_capacity(checks.len());
    for check in checks {
        let share_permit = share
            .clone()
            .acquire_owned()
            .await
            .expect("the re-check share semaphore is never closed");
        let permit = pool
            .clone()
            .acquire_owned()
            .await
            .expect("the re-check semaphore is never closed");
        running.spawn_blocking(blocking_check(
            runtime.clone(),
            vec![share_permit, permit],
            check,
        ));
    }
    while let Some(joined) = running.join_next().await {
        match joined {
            Ok(output) => outputs.push(output),
            Err(e) => log::error!("❌ 🔗 subscription re-check failed: {}", e),
        }
    }
    outputs
}

/// The web executor's (wasm32) `run_rechecks`: one thread and no blocking pool, so the
/// re-checks run here, one after another, each holding a permit of `share` and one of
/// `pool` while it runs (the slots are shared with every other perspective's passes, as
/// on native).
#[cfg(target_arch = "wasm32")]
pub(in crate::perspectives::perspective_instance) async fn run_rechecks<T: Send + 'static>(
    checks: Vec<BoxFuture<'static, T>>,
    share: &Arc<Semaphore>,
    pool: &Arc<Semaphore>,
) -> Vec<T> {
    let mut outputs = Vec::with_capacity(checks.len());
    for check in checks {
        // `acquire` fails only on a closed semaphore, and these are never closed.
        let _share = share.acquire().await;
        let _permit = pool.acquire().await;
        outputs.push(check.await);
    }
    outputs
}

/// One check as the closure a blocking-pool thread runs: it drives `check` on
/// `runtime` and holds `permits` until the check ends.
#[cfg(not(target_arch = "wasm32"))]
pub(in crate::perspectives::perspective_instance) fn blocking_check<T: Send + 'static>(
    runtime: tokio::runtime::Handle,
    permits: Vec<tokio::sync::OwnedSemaphorePermit>,
    check: BoxFuture<'static, T>,
) -> impl FnOnce() -> T + Send + 'static {
    move || {
        let _permits = permits;
        runtime.block_on(check)
    }
}

#[cfg(test)]
mod tests {
    use super::{run_rechecks, RECHECK_SLOTS, SUB_RUN_SLOTS};
    use std::time::Duration;

    /// A pass never runs more re-checks at once than its semaphore has
    /// permits, and every re-check's output comes back.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_pass_runs_at_most_its_limit_of_rechecks_at_once() {
        use std::sync::atomic::{AtomicUsize, Ordering};
        use std::sync::Arc;

        let running = Arc::new(AtomicUsize::new(0));
        let peak = Arc::new(AtomicUsize::new(0));
        let checks = (0..20usize)
            .map(|i| {
                let (running, peak) = (running.clone(), peak.clone());
                Box::pin(async move {
                    let now = running.fetch_add(1, Ordering::SeqCst) + 1;
                    peak.fetch_max(now, Ordering::SeqCst);
                    tokio::time::sleep(Duration::from_millis(20)).await;
                    running.fetch_sub(1, Ordering::SeqCst);
                    i
                }) as futures::future::BoxFuture<'static, usize>
            })
            .collect();

        let slots = Arc::new(tokio::sync::Semaphore::new(3));
        let pool = Arc::new(tokio::sync::Semaphore::new(20));
        let mut outputs = run_rechecks(checks, &slots, &pool).await;

        outputs.sort();
        assert_eq!(outputs, (0..20).collect::<Vec<_>>());
        assert_eq!(peak.load(Ordering::SeqCst), 3);
    }

    /// Two passes running at once share one semaphore: together they never
    /// run more re-checks than it has permits.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn passes_together_run_at_most_the_semaphore_s_permits_of_rechecks() {
        use std::sync::atomic::{AtomicUsize, Ordering};
        use std::sync::Arc;

        let running = Arc::new(AtomicUsize::new(0));
        let peak = Arc::new(AtomicUsize::new(0));
        let pass = |first: usize| {
            (first..first + 10)
                .map(|i| {
                    let (running, peak) = (running.clone(), peak.clone());
                    Box::pin(async move {
                        let now = running.fetch_add(1, Ordering::SeqCst) + 1;
                        peak.fetch_max(now, Ordering::SeqCst);
                        tokio::time::sleep(Duration::from_millis(20)).await;
                        running.fetch_sub(1, Ordering::SeqCst);
                        i
                    }) as futures::future::BoxFuture<'static, usize>
                })
                .collect::<Vec<_>>()
        };

        let slots = Arc::new(tokio::sync::Semaphore::new(3));
        let pool = Arc::new(tokio::sync::Semaphore::new(20));
        let (a, b) = tokio::join!(
            run_rechecks(pass(0), &slots, &pool),
            run_rechecks(pass(10), &slots, &pool)
        );

        let mut outputs = [a, b].concat();
        outputs.sort();
        assert_eq!(outputs, (0..20).collect::<Vec<_>>());
        assert_eq!(peak.load(Ordering::SeqCst), 3);
    }

    /// A re-check runs on a blocking-pool thread, not on an async worker.
    #[tokio::test]
    async fn a_recheck_runs_off_the_async_workers() {
        let caller = std::thread::current().id();
        let check = Box::pin(async { std::thread::current().id() })
            as futures::future::BoxFuture<'static, std::thread::ThreadId>;

        let ran_on = run_rechecks(vec![check], &SUB_RUN_SLOTS, &RECHECK_SLOTS).await;

        assert_eq!(ran_on.len(), 1);
        assert_ne!(ran_on[0], caller);
    }

    /// A re-check that panics yields nothing; the rest of the pass is kept.
    #[tokio::test]
    async fn a_panicking_recheck_drops_only_its_own_output() {
        let checks: Vec<futures::future::BoxFuture<'static, u8>> = vec![
            Box::pin(async { 1 }),
            Box::pin(async { panic!("re-check failed") }),
            Box::pin(async { 3 }),
        ];

        let slots = std::sync::Arc::new(tokio::sync::Semaphore::new(2));
        let pool = std::sync::Arc::new(tokio::sync::Semaphore::new(3));
        let mut outputs = run_rechecks(checks, &slots, &pool).await;

        outputs.sort();
        assert_eq!(outputs, vec![1, 3]);
    }

    /// A check takes its share permit first, then a pool permit, and holds
    /// both while it runs — the two slots a subscription model run holds, so
    /// subscription work cannot run beside a full interactive pool.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_recheck_holds_its_share_and_a_pool_slot_while_it_runs() {
        use std::sync::Arc;

        let share = Arc::new(tokio::sync::Semaphore::new(1));
        let pool = Arc::new(tokio::sync::Semaphore::new(1));
        let (inside_tx, inside_rx) = tokio::sync::oneshot::channel::<()>();
        let (release_tx, release_rx) = tokio::sync::oneshot::channel::<()>();
        let running = run_rechecks(
            vec![Box::pin(async move {
                inside_tx.send(()).unwrap();
                release_rx.await.unwrap();
                1usize
            }) as futures::future::BoxFuture<'static, usize>],
            &share,
            &pool,
        );

        let driver = async {
            inside_rx.await.unwrap();
            assert_eq!(
                share.available_permits(),
                0,
                "the running check holds its share permit"
            );
            assert_eq!(
                pool.available_permits(),
                0,
                "the running check holds its pool permit"
            );
            // A second check of the same pass queues on the share alone.
            let queued = tokio::spawn({
                let share = share.clone();
                async move {
                    let _ = share.acquire().await.unwrap();
                }
            });
            tokio::task::yield_now().await;
            assert!(!queued.is_finished(), "the share is what bounds a pass");
            queued.abort();
            release_tx.send(()).unwrap();
        };
        let (outputs, ()) = tokio::join!(running, driver);
        assert_eq!(outputs, vec![1]);
        assert_eq!(share.available_permits(), 1);
        assert_eq!(pool.available_permits(), 1);
    }
}
