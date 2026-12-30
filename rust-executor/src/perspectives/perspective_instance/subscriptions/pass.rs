//! The wake of live queries on a write, and the loop that runs the due ones.

use std::collections::HashMap;
use std::sync::atomic::Ordering;
use std::time::Duration;

use anyhow::Error as AnyError;
use futures::future::{self, BoxFuture};
use sparql_reads::ReadSet;

use super::registry::{open_reads, Due, Held, SubscribedQuery, Target};
use super::{change, run_rechecks, Update, RECHECK_SLOTS, SUB_RUN_SLOTS};
use crate::perspectives::model_query::{take_produced_by_flow, ModelQueryInput};
use crate::perspectives::perspective_instance::runner::RunLane;
use crate::perspectives::perspective_instance::PerspectiveInstance;
use crate::perspectives::sparql_store::reads::{read_set, Written};
use crate::perspectives::sparql_store::{is_stop_error, query_deadline, EvalGate, EvalStop};
use crate::rt::time::{sleep_until, TimerInstant as Instant};
use crate::types::{DecoratedLinkExpression, DecoratedPerspectiveDiff, LinkExpression};

/// What a run of a live query gave: its result, and what it read.
pub(super) type Ran = (Held, ReadSet);

/// The due queries that one run serves: their ids with the generation each was
/// taken at, what to run, as whom, and whether on the dataset that adds the
/// links that are not admitted.
type Group = (Vec<(String, u64)>, Target, Option<String>, bool);

impl PerspectiveInstance {
    /// Wake the live queries that read a link of `diff`, which the store has
    /// committed.
    pub(in crate::perspectives::perspective_instance) fn wake_subscriptions(
        &self,
        diff: &DecoratedPerspectiveDiff,
    ) {
        if self.registry().len() == 0 {
            return;
        }
        let written = |link: &DecoratedLinkExpression, removal: bool| Written {
            left: removal && link.proof.valid == Some(true),
            ..Written::new(&LinkExpression::from(link.clone()), &self.sparql_store)
        };
        let additions = diff.additions.iter().map(|link| written(link, false));
        let removals = diff.removals.iter().map(|link| written(link, true));
        let writes: Vec<Written> = additions.chain(removals).collect();
        let woke = self
            .registry()
            .wake(&writes, &self.sparql_store, Instant::now());
        if woke {
            self.wakes.subscriptions.notify_one();
        }
    }

    /// Run every live query again: the links changed with no diff to match, as
    /// by an import.
    pub(in crate::perspectives::perspective_instance) fn wake_all_subscriptions(&self) {
        self.wake_where(|_, _| true);
    }

    /// Run again every live query that reads through the shapes, which changed.
    /// A dataset copy holds links alone.
    pub(in crate::perspectives::perspective_instance) fn wake_shape_subscriptions(&self) {
        self.wake_where(|_, query| !matches!(query.target, Target::Copy { .. }));
    }

    /// Run again the live queries that follow `includeUnverifiedByDefault`, which
    /// changed: their dataset is another one.
    pub(in crate::perspectives::perspective_instance) fn wake_default_followers(&self) {
        self.wake_where(|_, query| query.include_unverified.is_none());
    }

    pub(super) fn wake_where(&self, which: impl Fn(&str, &SubscribedQuery) -> bool) {
        let woke = self.registry().wake_where(which, Instant::now());
        if woke {
            self.wakes.subscriptions.notify_one();
        }
    }

    /// Run `target` as this handle reads the store.
    pub(super) async fn evaluate(
        &self,
        stop: &EvalStop,
        target: &Target,
        shape_wait: Duration,
    ) -> Result<Ran, AnyError> {
        Ok(match target {
            Target::Rows(query) => (
                Held::Text(self.sparql_query_stopped(stop, query)?),
                read_set(&[query.as_ref()]),
            ),
            Target::Graph(query) => (
                Held::Triples(self.sparql_store.query_graph(stop, query)?),
                read_set(&[query.as_ref()]),
            ),
            // Not run: the reply reads the stores as it sends them.
            Target::Copy { query, .. } => (Held::Copy, read_set(&[query.as_ref()])),
            Target::Model { classes, query } => {
                let (rows, queries) = self
                    .run_model_query_reading(
                        stop,
                        classes,
                        query,
                        shape_wait,
                        RunLane::Subscription,
                    )
                    .await?;
                let reads = if reads_flows(query) {
                    // A flow filter asks more than the store answers.
                    open_reads()
                } else {
                    read_set(&queries)
                };
                (Held::Text(rows), reads)
            }
        })
    }

    /// A new subscription's first run. A model query runs through the runner on
    /// the subscription lane; any other query runs like a re-check: a
    /// synchronous store read on a blocking thread holding a slot of the
    /// subscription share and one of the run pool, not on the caller's worker.
    /// `stop` covers the wait for both slots too, so an open whose deadline
    /// ends while it is queued ends with the stop.
    pub(super) async fn first_run(&self, stop: &EvalStop, target: Target) -> Result<Ran, AnyError> {
        if target.is_model() {
            return self
                .evaluate(
                    stop,
                    &target,
                    crate::perspectives::perspective_instance::MODEL_QUERY_SHAPE_WAIT,
                )
                .await;
        }
        let run = {
            let perspective = self.clone();
            let stop = stop.clone();
            Box::pin(async move { perspective.evaluate(&stop, &target, Duration::ZERO).await })
                as BoxFuture<'static, Result<Ran, AnyError>>
        };
        let eval = run_rechecks(vec![run], &SUB_RUN_SLOTS, &RECHECK_SLOTS);
        stop.race("query", eval)
            .await?
            .pop()
            .unwrap_or_else(|| Err(anyhow::anyhow!("subscription first run never ran")))
    }

    /// Run the live queries due at `now` and send what changed.
    pub(in crate::perspectives::perspective_instance) async fn run_due_subscriptions(
        &self,
        now: Instant,
    ) {
        let due = self.registry().take_due(now);
        if due.is_empty() {
            return;
        }
        let mut updates = Vec::new();
        // Identical queries on one view have identical results, so each runs
        // once and its result goes to every subscription holding it.
        let default = self.sparql_store.include_unverified_by_default();
        let mut groups: Vec<Group> = Vec::new();
        let mut keys: HashMap<(Option<String>, bool, String), usize> = HashMap::new();
        for job in due {
            #[cfg(test)]
            reruns::note(&job.id);
            if job.writes.is_some() {
                updates.extend(self.send_writes(job));
                continue;
            }
            let widened = job.include_unverified.unwrap_or(default);
            let key = (job.viewer.clone(), widened, job.target.evaluation_key());
            let ids = (job.id, job.generation);
            match keys.get(&key) {
                Some(&i) => groups[i].0.push(ids),
                None => {
                    keys.insert(key, groups.len());
                    groups.push((vec![ids], job.target, job.viewer, widened));
                }
            }
        }

        self.metrics
            .subscription_rechecks
            .fetch_add(groups.len() as u64, Ordering::Relaxed);
        type Outcome = (Vec<(String, u64)>, Option<Ran>);
        // SPARQL runs take a re-check slot here; the model runner takes one itself.
        let mut sparql: Vec<BoxFuture<'static, Outcome>> = Vec::new();
        let mut model: Vec<BoxFuture<'static, Outcome>> = Vec::new();
        for (ids, target, viewer, widened) in groups {
            let perspective = self.viewed_as(viewer.as_deref()).admitting(Some(widened));
            let is_model = target.is_model();
            let run = Box::pin(async move {
                #[cfg(test)]
                if !target.is_model() {
                    super::evaluations::note(&perspective.uuid);
                }
                // A run has its own deadline: one slow query is skipped, it does
                // not end the subscription or hold back the others. No shape wait,
                // for the same reason: a class still missing fails at once and the
                // query runs again when its shape arrives.
                let gate = EvalGate::request(query_deadline(), None);
                let stop = if target.is_model() {
                    EvalStop::none()
                } else {
                    gate.stop()
                };
                match perspective.evaluate(&stop, &target, Duration::ZERO).await {
                    Ok(ran) => (ids, Some(ran)),
                    Err(e) => {
                        // A deadline is expected under load.
                        if is_stop_error(&e) {
                            log::debug!("🔗 live query stopped (subscriptions {ids:?}): {e}");
                        } else {
                            log::warn!("⚠️ 🔗 live query failed (subscriptions {ids:?}): {e}");
                        }
                        (ids, None)
                    }
                }
            });
            if is_model {
                model.push(run);
            } else {
                sparql.push(run);
            }
        }

        // No lock is held while the runs go. Passes run one after another, so
        // the results compared below are the newest.
        let (sparql, model) = future::join(
            run_rechecks(sparql, &SUB_RUN_SLOTS, &RECHECK_SLOTS),
            future::join_all(model),
        )
        .await;
        {
            let mut registry = self.registry();
            for (ids, ran) in sparql.into_iter().chain(model) {
                for (id, generation) in ids {
                    if registry.get(&id).map(|q| q.generation) != Some(generation) {
                        continue;
                    }
                    match &ran {
                        Some((held, reads)) => {
                            registry.ran(&id, reads, &self.sparql_store, Instant::now());
                            if let Some(query) = registry.get_mut(&id) {
                                updates.extend(change(&id, query, held.clone()));
                            }
                        }
                        None => registry.failed(&id),
                    }
                }
            }
        }
        for update in updates {
            self.send_delta_update(update).await;
        }
    }

    /// Send a dataset copy the writes since it was last sent.
    fn send_writes(&self, job: Due) -> Option<Update> {
        let (Target::Copy { local, .. }, Some(writes)) = (&job.target, &job.writes) else {
            return None;
        };
        let mut registry = self.registry();
        let query = registry
            .get_mut(&job.id)
            .filter(|q| q.generation == job.generation)?;
        let view = query.view(
            &self.sparql_store,
            self.sparql_store.include_unverified_by_default(),
        );
        match super::copy::delta(&view, *local, writes) {
            Ok(delta) => Some(Update::next(&job.id, query, delta)),
            Err(e) => {
                log::warn!("⚠️ 🔗 dataset copy {}: {e}", job.id);
                registry.failed(&job.id);
                None
            }
        }
    }

    /// Sleep until a live query is due, run the due ones, and again.
    pub(in crate::perspectives::perspective_instance) async fn subscribed_queries_loop(&self) {
        while !self.is_teardown.load(Ordering::Acquire) {
            let next = self.registry().next_due();
            let woken = self.wakes.subscriptions.notified();
            match next {
                Some(at) => tokio::select! {
                    _ = sleep_until(at) => {}
                    _ = woken => {}
                },
                None => woken.await,
            }
            self.run_due_subscriptions(Instant::now()).await;
        }
    }

    /// Run every live query, woken or not: for a test that writes to the store
    /// directly.
    #[cfg(test)]
    pub(in crate::perspectives::perspective_instance) async fn check_all_subscribed_queries(&self) {
        self.wake_all_subscriptions();
        self.check_subscribed_queries().await;
    }

    /// Run every live query a write has woken, without the wait of the debounce.
    #[cfg(test)]
    pub(in crate::perspectives::perspective_instance) async fn check_subscribed_queries(&self) {
        self.run_due_subscriptions(Instant::now() + Duration::from_secs(3600))
            .await;
    }
}

fn reads_flows(query: &ModelQueryInput) -> bool {
    take_produced_by_flow(&mut query.clone()).map_or(true, |filter| filter.is_some())
}

/// Test hook: how often each subscription ran again after a write.
#[cfg(test)]
pub(in crate::perspectives::perspective_instance) mod reruns {
    use std::collections::HashMap;
    use std::sync::{LazyLock, Mutex};

    static RERUNS: LazyLock<Mutex<HashMap<String, usize>>> = LazyLock::new(Default::default);

    pub(super) fn note(subscription_id: &str) {
        *RERUNS
            .lock()
            .unwrap()
            .entry(subscription_id.to_string())
            .or_default() += 1;
    }

    pub(in crate::perspectives::perspective_instance) fn count(subscription_id: &str) -> usize {
        RERUNS
            .lock()
            .unwrap()
            .get(subscription_id)
            .copied()
            .unwrap_or(0)
    }
}
