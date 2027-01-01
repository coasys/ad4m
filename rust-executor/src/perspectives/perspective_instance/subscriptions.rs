//! Live query subscriptions on `PerspectiveInstance`: delta updates, resync
//! and disposal. A subscription belongs to the RPC connection that opened it.
//!
//! A child module of `perspective_instance` so it can reach the private
//! subscription registry without widening its visibility.

use anyhow::Error as AnyError;
use futures::future::BoxFuture;
use serde_json::{json, Map, Value};
use std::collections::HashMap;
use std::sync::{Arc, LazyLock};
use tokio::sync::Semaphore;

use super::{PerspectiveInstance, SubscribedQuery};
use crate::agent::{did_for_context, AgentContext};
use crate::events::{Audience, Event, Topic};
#[cfg(test)]
use crate::pubsub::get_global_pubsub;

/// A subscribe call named an id that a subscription on the perspective already has.
#[derive(Debug)]
pub struct SubscriptionIdTaken(pub String);

impl std::fmt::Display for SubscriptionIdTaken {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "Subscription id {} is already in use on this perspective",
            self.0
        )
    }
}

impl std::error::Error for SubscriptionIdTaken {}

/// The identity of one registration in `subscribed_queries`, fresh for
/// each `SubscribedQuery`. The id is the client's, and a dispose frees it
/// for re-use while a previous open or a re-check that collected the
/// entry is still in flight — a model open can wait on a run slot
/// (`RECHECK_SLOTS`) after registering. A path that resolves the entry again after such a wait —
/// an open's completion or cancellation cleanup (`open_subscription`), a
/// re-check's commit (`check_subscribed_queries`) — compares this token,
/// never the id alone.
#[derive(Clone)]
pub(super) struct Registration(Arc<()>);

impl Registration {
    pub(super) fn new() -> Self {
        Self(Arc::new(()))
    }

    /// Whether `other` is this same registration.
    pub(super) fn is(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.0, &other.0)
    }
}

/// The identity as it appears in a log line: the token's address.
impl std::fmt::Debug for Registration {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "registration@{:p}", Arc::as_ptr(&self.0))
    }
}

/// Remove `id` from `queries` only when its entry is still `registration`.
/// Cleanup that runs after its id was disposed and registered again must
/// not take the replacement with it.
fn remove_registration(
    queries: &mut HashMap<String, SubscribedQuery>,
    id: &str,
    registration: &Registration,
) {
    if queries
        .get(id)
        .is_some_and(|q| q.registration.is(registration))
    {
        // The registration ends: a first eval still queued for a run slot
        // ends with it, instead of taking a permit for a query nobody holds.
        if let Some(stop) = queries.get_mut(id).and_then(|q| q.open_stop.take()) {
            stop.cancel();
        }
        queries.remove(id);
    }
}

impl PerspectiveInstance {
    /// Resync after a revision gap (`perspective.resyncSubscription`): the
    /// subscription's current revision and the result it describes, read
    /// together under the registry lock. `None` unless `connection_id`
    /// opened `subscription_id`.
    pub async fn subscription_state(
        &self,
        subscription_id: &str,
        connection_id: &str,
    ) -> Option<(u64, String)> {
        let queries = self.subscribed_queries.lock().await;
        let query = queries
            .get(subscription_id)
            .filter(|q| q.connection == connection_id)?;
        Some((query.revision, query.last_result.clone()))
    }

    /// Register `query` under `id`, the client's, then compute its first
    /// result with `first_result`. Registering first means a write that lands
    /// meanwhile is still checked, and reported. Until the first result is
    /// stored, `last_result` is empty, so an update published before then
    /// carries the whole `result`. Returns the id, and the revision and result
    /// the subscribe reply carries: revision 0 and the first result, or the
    /// newer revision a check already published. An `id` already registered on
    /// this perspective, by any connection, fails with [`SubscriptionIdTaken`]
    /// and registers nothing.
    ///
    /// The first result can be a wait (a model open queues for a run slot),
    /// and the client may dispose the id and register it again meanwhile.
    /// Completion and cancellation cleanup then act on this registration —
    /// never on whatever entry the id holds by then.
    pub(super) async fn open_subscription(
        &self,
        id: String,
        query: SubscribedQuery,
        first_result: impl std::future::Future<Output = Result<String, AnyError>>,
    ) -> Result<(String, u64, String), AnyError> {
        let registration = query.registration.clone();
        {
            let mut queries = self.subscribed_queries.lock().await;
            if queries.contains_key(&id) {
                return Err(SubscriptionIdTaken(id).into());
            }
            log::debug!(
                "🔗 subscription {} created for connection {} [{}]",
                id,
                query.connection,
                self.uuid
            );
            queries.insert(id.clone(), query);
        }
        // A call the client cancels (`request.cancel`, or its connection closing) drops this
        // future while the first result computes. Take the subscription out again then, or it
        // stays registered and re-runs on every change for a query nobody holds (#1595).
        let mut unregister = UnregisterOnDrop {
            queries: self.subscribed_queries.clone(),
            id: Some(id.clone()),
            registration: registration.clone(),
        };
        let first = first_result.await;
        // Disarm only with the lock held: a call dropped while it waits for the lock gets no
        // reply either, so nobody would ever hold its subscription.
        let mut queries = self.subscribed_queries.lock().await;
        unregister.id = None;
        let result = match first {
            Ok(result) => result,
            Err(e) => {
                remove_registration(&mut queries, &id, &registration);
                return Err(e);
            }
        };
        Ok(match queries.get_mut(&id) {
            Some(q) if q.registration.is(&registration) && q.revision > 0 => {
                (id, q.revision, q.last_result.clone())
            }
            Some(q) if q.registration.is(&registration) => {
                // A model trigger was built before this result existed;
                // point it at the nodes of the first result, so an edit to
                // an instance in it re-runs the query (#1237).
                if let Some(params) = q.model_query_params.as_mut() {
                    params.trigger = params.trigger.with_result(&result);
                }
                q.last_result = result.clone();
                (id, 0, result)
            }
            // Disposed and the id registered again while the first result
            // computed: the entry is the replacement's. The dead open's reply
            // carries its own result and leaves the replacement's state alone.
            _ => (id, 0, result),
        })
    }

    /// One `query-subscription-update` event:
    /// `{ perspectiveUuid, uuid, subscriptionId, revision, ... }`
    /// (`QuerySubscriptionUpdate`) plus the change (see [`result_delta`]).
    ///
    /// It goes to the socket of the RPC connection that opened the query
    /// (`Event::for_connection`), and there only if that socket's session is
    /// in the audience and may query the perspective. The audience is the
    /// subscriber (`SubscribedQuery::subscriber`, `None` for the main agent)
    /// while it is one of the perspective's owners
    /// ([`super::super::event_recipients`], read here): the query ran as the
    /// subscriber, so a co-owner does not get its results, and an agent that
    /// lost the perspective gets nothing more.
    ///
    /// Sync — the broadcast's `send` needs no runtime, so
    /// `check_subscribed_queries` builds and publishes it inside the
    /// registry lock (a dispose in between would otherwise see the update
    /// delivered to the id's new registration).
    pub(super) fn delta_update_event(
        &self,
        subscription_id: String,
        connection_id: String,
        subscriber: Option<String>,
        revision: u64,
        mut payload: Map<String, Value>,
    ) -> Event {
        payload.insert("perspectiveUuid".into(), json!(self.uuid));
        payload.insert("uuid".into(), json!(self.uuid));
        payload.insert("subscriptionId".into(), json!(subscription_id));
        payload.insert("revision".into(), json!(revision));
        let main = || did_for_context(&AgentContext::main_agent()).ok();
        let subscriber = subscriber.or_else(main);
        let audience = super::super::event_recipients(&self.persisted.snapshot())
            .into_iter()
            .filter(|owner| Some(owner) == subscriber.as_ref())
            .collect();
        Event::new(
            Topic::PerspectiveQuerySubscription,
            Audience::Dids(audience),
            Value::Object(payload),
        )
        .for_connection(connection_id)
    }

    /// Publish [`Self::delta_update_event`] — the event tests drive
    /// directly (the production publish is inside the registry lock, so the
    /// registration is checked once more at delivery).
    #[cfg(test)]
    pub(crate) async fn send_delta_update(
        &self,
        subscription_id: String,
        connection_id: String,
        subscriber: Option<String>,
        revision: u64,
        payload: Map<String, Value>,
    ) {
        get_global_pubsub()
            .await
            .publish_event(self.delta_update_event(
                subscription_id,
                connection_id,
                subscriber,
                revision,
                payload,
            ));
    }

    /// The subscriber of each live subscription (a managed agent's DID; `None` for the main
    /// agent), for the gauges of `GET /metrics`.
    pub(crate) async fn subscription_subscribers(&self) -> Vec<Option<String>> {
        self.subscribed_queries
            .lock()
            .await
            .values()
            .map(|q| q.subscriber.clone())
            .collect()
    }

    /// End one subscription that `connection_id` opened. `false` when there
    /// is no such subscription.
    pub async fn dispose_query_subscription(
        &self,
        subscription_id: &str,
        connection_id: &str,
    ) -> bool {
        self.dispose_where(|id, q| id == subscription_id && q.connection == connection_id)
            .await
            > 0
    }

    /// End every subscription `connection_id` opened (its socket closed).
    pub async fn dispose_connection_subscriptions(&self, connection_id: &str) -> usize {
        self.dispose_where(|_, q| q.connection == connection_id)
            .await
    }

    /// End the subscription the call that ran under `stop` opened — its own
    /// registration only. A subscribe call cancelled as its open completed
    /// disposes here (`perspectives_ws::subscribed`): its id may have been
    /// disposed and registered again meanwhile, and the replacement is not
    /// the dead call's to remove.
    pub async fn dispose_opened_subscription(
        &self,
        stop: &crate::perspectives::sparql_store::EvalStop,
        subscription_id: &str,
        connection_id: &str,
    ) -> bool {
        self.dispose_where(|id, q| {
            id == subscription_id
                && q.connection == connection_id
                && q.open_stop.as_ref().is_some_and(|s| s.is(stop))
        })
        .await
            > 0
    }

    async fn dispose_where(&self, matches: impl Fn(&str, &SubscribedQuery) -> bool) -> usize {
        let removed = {
            let mut queries = self.subscribed_queries.lock().await;
            let before = queries.len();
            queries.retain(|id, q| {
                let keep = !matches(id, q);
                if !keep {
                    // The registration ends: a first eval still queued for a
                    // run slot ends with it, instead of taking a permit for a
                    // query nobody holds.
                    if let Some(stop) = q.open_stop.take() {
                        stop.cancel();
                    }
                }
                keep
            });
            before - queries.len()
        };
        if removed > 0 {
            log::debug!("🔗 {} subscription(s) dropped [{}]", removed, self.uuid);
        }
        removed
    }
}

/// Parse a stored result string as JSON; a string that is not JSON stays a
/// JSON string.
pub(crate) fn result_json(result: &str) -> Value {
    serde_json::from_str(result).unwrap_or_else(|_| Value::String(result.to_string()))
}

/// The change from `old` to `new`.
///
/// - Model results (`{ instances, totalCount }`): `ids` (the new order, which
///   also defines membership), `upsert` (instances that are new or differ) and,
///   when the query asked for it, `totalCount`.
/// - Query results (a JSON array of rows): a row has no id, so rows are a
///   multiset: `added` and `removed` rows, or `result` when applying them
///   would not give the new row order.
/// - Anything else: `result`, which replaces the old result.
pub(crate) fn result_delta(old: &str, new: &str, is_model: bool) -> Map<String, Value> {
    let (old, new) = (result_json(old), result_json(new));
    let delta = if is_model {
        model_delta(&old, &new)
    } else {
        rows_delta(&old, &new)
    };
    delta.unwrap_or_else(|| Map::from_iter([("result".into(), new)]))
}

fn model_delta(old: &Value, new: &Value) -> Option<Map<String, Value>> {
    let instances = |v: &Value| -> Option<Vec<(String, Value)>> {
        v.get("instances")?
            .as_array()?
            .iter()
            .map(|i| Some((i.get("id")?.as_str()?.to_string(), i.clone())))
            .collect()
    };
    let old: HashMap<String, Value> = instances(old)?.into_iter().collect();
    let (ids, upsert): (Vec<String>, Vec<Option<Value>>) = instances(new)?
        .into_iter()
        .map(|(id, v)| {
            let changed = old.get(&id) != Some(&v);
            (id, changed.then_some(v))
        })
        .unzip();
    let mut delta = Map::from_iter([
        ("ids".into(), json!(ids)),
        (
            "upsert".into(),
            json!(upsert.into_iter().flatten().collect::<Vec<_>>()),
        ),
    ]);
    // Present only when the subscription asked for it (`count: true`).
    if let Some(total) = new.get("totalCount") {
        delta.insert("totalCount".into(), total.clone());
    }
    Some(delta)
}

fn rows_delta(old: &Value, new: &Value) -> Option<Map<String, Value>> {
    let (old, new) = (old.as_array()?, new.as_array()?);
    // Count each old row once by its serialised form; new rows consume counts.
    let mut unmatched: HashMap<String, (usize, &Value)> = HashMap::new();
    for row in old {
        unmatched.entry(row.to_string()).or_insert((0, row)).0 += 1;
    }
    let mut added = vec![];
    for row in new {
        match unmatched.get_mut(&row.to_string()) {
            Some((n, _)) if *n > 0 => *n -= 1,
            _ => added.push(row),
        }
    }
    let removed: Vec<&Value> = unmatched
        .into_values()
        .flat_map(|(n, row)| std::iter::repeat_n(row, n))
        .collect();
    // The client drops the first match of each removed row, then appends the
    // added rows. When that does not give `new` in order (an `ORDER BY`
    // put a row mid-list), send the whole result instead.
    let mut expected: Vec<&Value> = old.iter().collect();
    for row in &removed {
        if let Some(i) = expected.iter().position(|v| v == row) {
            expected.remove(i);
        }
    }
    expected.extend(added.iter().copied());
    if !expected.into_iter().eq(new.iter()) {
        return None;
    }
    Some(Map::from_iter([
        ("added".into(), json!(added)),
        ("removed".into(), json!(removed)),
    ]))
}

/// Removes the `registration` entry of `id` from `queries` when dropped,
/// unless `id` was taken first: what `open_subscription` leaves behind when
/// its caller drops it before the first result is in. The registration is
/// checked, not only the id: the client may have disposed the id and
/// registered it again while this open was still waiting — the replacement
/// is not this open's to remove.
struct UnregisterOnDrop {
    queries: std::sync::Arc<tokio::sync::Mutex<HashMap<String, SubscribedQuery>>>,
    id: Option<String>,
    registration: Registration,
}

#[cfg(not(target_arch = "wasm32"))]
impl Drop for UnregisterOnDrop {
    fn drop(&mut self) {
        let Some(id) = self.id.take() else { return };
        let registration = self.registration.clone();
        // Drop cannot await the lock: take it if free, else remove from a task.
        if let Ok(mut queries) = self.queries.try_lock() {
            remove_registration(&mut queries, &id, &registration);
            return;
        }
        let queries = self.queries.clone();
        if let Ok(runtime) = tokio::runtime::Handle::try_current() {
            runtime.spawn(async move {
                let mut queries = queries.lock().await;
                remove_registration(&mut queries, &id, &registration);
            });
        }
    }
}

/// The web executor's (wasm32) drop: the same, with the task on `crate::rt` (there is no
/// tokio runtime to ask for).
#[cfg(target_arch = "wasm32")]
impl Drop for UnregisterOnDrop {
    fn drop(&mut self) {
        let Some(id) = self.id.take() else { return };
        let registration = self.registration.clone();
        if let Ok(mut queries) = self.queries.try_lock() {
            remove_registration(&mut queries, &id, &registration);
            return;
        }
        let queries = self.queries.clone();
        crate::rt::spawn(async move {
            let mut queries = queries.lock().await;
            remove_registration(&mut queries, &id, &registration);
        });
    }
}

/// What one re-check of a subscription evaluates. Subscriptions with the same
/// key get the same result, whoever subscribed: a re-check pass runs each key
/// once and hands its result to all of them (`check_subscribed_queries`).
pub(super) fn evaluation_key(
    query: &str,
    model: Option<&super::ModelSubscriptionParams>,
) -> String {
    match model {
        Some(params) => format!("model\0{:?}\0{}", params.classes, params.query_json),
        None => format!("sparql\0{query}"),
    }
}

/// Test hook: how many evaluations re-check passes ran, per perspective, and a
/// gate that holds each of them where it starts.
#[cfg(test)]
pub(super) mod evaluations {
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

    /// A gate for a hold point that is not an eval — a pass's delivery
    /// phase, `refresh_abstract_subscriptions`'s commit — keyed
    /// `uuid:what`, beside the perspective's eval gate.
    pub(in crate::perspectives) fn gate(perspective_uuid: &str, what: &str) -> Arc<Gate> {
        Gate::install(&format!("{perspective_uuid}:{what}"))
    }

    /// `note` for a non-eval hold point (see [`gate`]).
    pub(in crate::perspectives) fn note_at(perspective_uuid: &str, what: &str) {
        note(&format!("{perspective_uuid}:{what}"))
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
pub(super) fn recheck_concurrency() -> usize {
    std::thread::available_parallelism()
        .map_or(1, |n| n.get())
        .min(MAX_CONCURRENT_RECHECKS)
}

/// The executor's re-check slots, shared by every perspective's passes.
pub(super) static RECHECK_SLOTS: LazyLock<Arc<Semaphore>> =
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
pub(super) static SUB_RUN_SLOTS: LazyLock<Arc<Semaphore>> =
    LazyLock::new(|| Arc::new(Semaphore::new((recheck_concurrency() / 2).max(1))));

/// Run one pass's subscription re-checks off the async workers, each
/// holding a permit of `share` and one of `pool` while it runs — the two
/// slots a subscription-driven model run holds (`RunLane`), which cap
/// subscription work at the share without letting it run beside a full
/// interactive pool — and return their outputs in the order they finish.
///
/// A re-check reads the SPARQL store synchronously: a raw SPARQL
/// subscription through `query_arbitrary`, a model subscription in parts
/// of `execute_model_query`. Each re-check runs on a blocking-pool thread
/// that drives its future with `Handle::block_on`, so the store work never
/// holds an async worker, nor the task that runs the perspective's
/// background loops (`start_background_tasks` joins them on one task).
/// A re-check is spawned only once it holds both permits — `share` first,
/// `pool` second, the order a subscription model run takes them in — so all
/// passes of all perspectives together run at most `share`'s permits of
/// re-checks; one that panics is logged and yields nothing.
#[cfg(not(target_arch = "wasm32"))]
pub(super) async fn run_rechecks<T: Send + 'static>(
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
pub(super) async fn run_rechecks<T: Send + 'static>(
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
pub(super) fn blocking_check<T: Send + 'static>(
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
    use super::super::ChangedPredicates;
    use super::result_delta;
    use crate::agent::AgentContext;
    use crate::events::Topic;
    use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
    use crate::pubsub::get_global_pubsub;
    use crate::types::{Link, LinkStatus};
    use serde_json::{json, Value};
    use std::time::Duration;

    // ── Delta updates ───────────────────────────────────────────────────

    #[test]
    fn model_delta_sends_the_new_order_and_changed_instances() {
        let old = json!({ "instances": [
            { "id": "a", "title": "A" }, { "id": "b", "title": "B" }, { "id": "c", "title": "C" }
        ], "totalCount": 3 });
        let new = json!({ "instances": [
            { "id": "c", "title": "C" }, { "id": "b", "title": "B2" }, { "id": "d", "title": "D" }
        ], "totalCount": 3 });
        let d = Value::Object(result_delta(&old.to_string(), &new.to_string(), true));
        assert_eq!(
            d,
            json!({
                "ids": ["c", "b", "d"],
                "upsert": [{ "id": "b", "title": "B2" }, { "id": "d", "title": "D" }],
                "totalCount": 3
            })
        );
    }

    #[test]
    fn query_delta_is_a_row_multiset() {
        let old = json!([{ "s": "x" }, { "s": "x" }, { "s": "y" }]);
        let new = json!([{ "s": "x" }, { "s": "z" }]);
        let d = result_delta(&old.to_string(), &new.to_string(), false);
        assert_eq!(d["added"], json!([{ "s": "z" }]));
        let mut removed = d["removed"].as_array().unwrap().clone();
        removed.sort_by_key(|r| r.to_string());
        assert_eq!(removed, vec![json!({ "s": "x" }), json!({ "s": "y" })]);
    }

    #[test]
    fn ordered_insertion_mid_list_sends_the_whole_result() {
        let old = json!([{ "s": "a" }, { "s": "c" }]);
        let new = json!([{ "s": "a" }, { "s": "b" }, { "s": "c" }]);
        let d = Value::Object(result_delta(&old.to_string(), &new.to_string(), false));
        assert_eq!(d, json!({ "result": new }));
    }

    #[test]
    fn appended_rows_stay_a_delta() {
        let old = json!([{ "s": "a" }, { "s": "b" }, { "s": "c" }]);
        let new = json!([{ "s": "a" }, { "s": "c" }, { "s": "d" }]);
        let d = Value::Object(result_delta(&old.to_string(), &new.to_string(), false));
        assert_eq!(
            d,
            json!({ "added": [{ "s": "d" }], "removed": [{ "s": "b" }] })
        );
    }

    #[test]
    fn unkeyable_results_are_replaced() {
        let d = Value::Object(result_delta("true", "false", false));
        assert_eq!(d, json!({ "result": false }));
        let d = Value::Object(result_delta("[]", "not json", true));
        assert_eq!(d, json!({ "result": "not json" }));
    }

    const TODO_SDNA: &str = r#"{
      "target_class": "test://Todo",
      "constructor_actions": [
        {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"test://Todo"}
      ],
      "properties": [
        {"path":"test://title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
         "setter":[{"action":"setSingleTarget","source":"this","predicate":"test://title","target":"value"}]}
      ]
    }"#;

    async fn add(p: &mut super::PerspectiveInstance, source: &str, predicate: &str, target: &str) {
        p.add_link(
            Link {
                source: source.into(),
                predicate: Some(predicate.into()),
                target: target.into(),
            },
            // These subscriptions have no viewer: they read the shared links.
            LinkStatus::Shared,
            None,
            &AgentContext::main_agent(),
        )
        .await
        .unwrap();
    }

    /// Updates published for `id` after one subscription check: each payload,
    /// with the event's routing key (`Event::connection`) as `connectionId`.
    async fn updates_after_check(p: &super::PerspectiveInstance, id: &str) -> Vec<Value> {
        let mut rx = get_global_pubsub().await.subscribe_events();
        p.check_subscribed_queries(ChangedPredicates::CheckAll)
            .await;
        let mut out = vec![];
        let deadline = tokio::time::Instant::now() + Duration::from_millis(300);
        while let Ok(Ok(event)) = tokio::time::timeout_at(deadline, rx.recv()).await {
            if event.topic != Topic::PerspectiveQuerySubscription
                || event.payload["subscriptionId"] != id
            {
                continue;
            }
            let mut v = event.payload.clone();
            v["connectionId"] = json!(event.connection);
            out.push(v);
        }
        out
    }

    #[tokio::test]
    async fn model_subscription_sends_keyed_changes_with_revisions() {
        let (mut p, _, _) = setup_perspective_no_llm(&[("Todo", TODO_SDNA)]).await;
        let query = "{}".to_string();
        let (id, _, initial) = p
            .model_subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                "Todo".into(),
                query.clone(),
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
                None,
            )
            .await
            .unwrap();
        let initial: Value = serde_json::from_str(&initial).unwrap();
        assert_eq!(initial["instances"], json!([]));
        assert!(initial.get("totalCount").is_none(), "{initial}");

        add(
            &mut p,
            "test://t1",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "test://Todo",
        )
        .await;
        add(&mut p, "test://t1", "test://title", "literal://string:one").await;
        let updates = updates_after_check(&p, &id).await;
        assert_eq!(updates.len(), 1, "{updates:?}");
        let u = &updates[0];
        assert_eq!(u["revision"], json!(1));
        assert_eq!(u["connectionId"], json!("c"), "addressed to its connection");
        assert_eq!(u["upsert"][0]["id"], json!("test://t1"));
        assert_eq!(u["ids"], json!(["test://t1"]));
        assert!(u.get("result").is_none(), "no whole result on a delta");
        let typed: crate::types::QuerySubscriptionUpdate =
            serde_json::from_value(u.clone()).expect("the event_specs payload type");
        assert_eq!(typed.perspective_uuid, p.uuid, "events.watch scopes by it");
        assert_eq!(typed.revision, 1);

        // Nothing changed: no update, revision stays.
        assert!(updates_after_check(&p, &id).await.is_empty());

        add(
            &mut p,
            "test://t2",
            "http://www.w3.org/1999/02/22-rdf-syntax-ns#type",
            "test://Todo",
        )
        .await;
        add(&mut p, "test://t2", "test://title", "literal://string:two").await;
        let u = &updates_after_check(&p, &id).await[0];
        assert_eq!(u["revision"], json!(2));
        assert_eq!(
            u["upsert"].as_array().unwrap().len(),
            1,
            "t1 is unchanged: {u}"
        );
        assert_eq!(u["upsert"][0]["id"], json!("test://t2"));
        assert!(
            u.get("totalCount").is_none(),
            "no totalCount unless the subscription asked for it: {u}"
        );
    }

    #[tokio::test]
    async fn resync_state_matches_the_last_update() {
        let (mut p, _, _) = setup_perspective_no_llm(&[]).await;
        let q = "SELECT ?s ?o WHERE { ?s <test://p> ?o }".to_string();
        let (id, _, _) = p
            .subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                q.clone(),
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
                None,
            )
            .await
            .unwrap();
        let (revision, result) = p.subscription_state(&id, "c").await.unwrap();
        assert_eq!((revision, super::result_json(&result)), (0, json!([])));

        add(&mut p, "test://a", "test://p", "test://b").await;
        let updates = updates_after_check(&p, &id).await;
        assert_eq!(updates[0]["revision"], json!(1));
        let (revision, result) = p.subscription_state(&id, "c").await.unwrap();
        assert_eq!(revision, 1, "the revision of the last update sent");
        let rows = super::result_json(&result);
        assert_eq!(rows.as_array().unwrap().len(), 1);
        assert_eq!(
            json!(updates[0]["added"]),
            rows,
            "the result the update led to"
        );
    }

    #[tokio::test]
    async fn a_subscription_takes_the_id_its_caller_gives() {
        let (p, _, _) = setup_perspective_no_llm(&[("Todo", TODO_SDNA)]).await;
        let q = "SELECT ?s ?o WHERE { ?s <test://p> ?o }".to_string();
        let (id, revision, _) = p
            .subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                q.clone(),
                "client-minted".into(),
                "c".into(),
                None,
                None,
            )
            .await
            .unwrap();
        assert_eq!((id.as_str(), revision), ("client-minted", 0));
        assert!(p.subscription_state("client-minted", "c").await.is_some());

        let (id, _, _) = p
            .model_subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                "Todo".into(),
                "{}".into(),
                "client-minted-model".into(),
                "c".into(),
                None,
                None,
            )
            .await
            .unwrap();
        assert_eq!(id, "client-minted-model");
        assert!(p
            .subscription_state("client-minted-model", "c")
            .await
            .is_some());
    }

    #[tokio::test]
    async fn an_id_already_registered_is_refused_and_registers_nothing() {
        let (p, _, _) = setup_perspective_no_llm(&[("Todo", TODO_SDNA)]).await;
        let held = "SELECT ?s ?o WHERE { ?s <test://p> ?o }".to_string();
        p.subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            held.clone(),
            "taken".into(),
            "c".into(),
            None,
            None,
        )
        .await
        .unwrap();
        // Any connection's id counts, whichever kind of live query asks for it.
        for connection in ["c", "other"] {
            let err = p
                .subscribe_and_query(
                    &crate::perspectives::sparql_store::EvalStop::none(),
                    "SELECT ?s WHERE { ?s <test://q> ?o }".into(),
                    "taken".into(),
                    connection.into(),
                    None,
                    None,
                )
                .await
                .expect_err("the id is taken");
            assert!(
                err.downcast_ref::<super::SubscriptionIdTaken>().is_some(),
                "{err}"
            );
            let err = p
                .model_subscribe_and_query(
                    &crate::perspectives::sparql_store::EvalStop::none(),
                    "Todo".into(),
                    "{}".into(),
                    "taken".into(),
                    connection.into(),
                    None,
                    None,
                )
                .await
                .expect_err("the id is taken");
            assert!(
                err.downcast_ref::<super::SubscriptionIdTaken>().is_some(),
                "{err}"
            );
        }
        let queries = p.subscribed_queries.lock().await;
        assert_eq!(queries.len(), 1, "nothing else registered");
        let kept = &queries["taken"];
        assert_eq!(
            (kept.query.as_str(), kept.connection.as_str()),
            (held.as_str(), "c")
        );
        assert!(
            kept.model_query_params.is_none(),
            "the first one is untouched"
        );
    }

    #[tokio::test]
    async fn a_dispose_after_the_open_completed_ends_it() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let q = "SELECT ?s ?o WHERE { ?s <test://p> ?o }".to_string();
        p.subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            q.clone(),
            "mine".into(),
            "c".into(),
            None,
            None,
        )
        .await
        .unwrap();
        // The client gave up on the call after the executor answered: it releases the
        // id it minted, without the reply.
        assert!(p.dispose_query_subscription("mine", "c").await);
        assert!(p.subscribed_queries.lock().await.is_empty());
        // The id is free again.
        p.subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            q,
            "mine".into(),
            "c".into(),
            None,
            None,
        )
        .await
        .unwrap();
    }

    #[tokio::test]
    async fn a_write_while_the_first_result_is_computed_is_reported() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let q = "SELECT ?s ?o WHERE { ?s <test://p> ?o }".to_string();
        let query = super::SubscribedQuery::new(q.clone(), "c".into(), None, None);
        // The first result is read, then a write and its check land before
        // the subscribe completes.
        let stale = p.sparql_query(q).unwrap();
        let mut writer = p.clone();
        let first_result = async move {
            add(&mut writer, "test://a", "test://p", "test://b").await;
            writer
                .check_subscribed_queries(ChangedPredicates::CheckAll)
                .await;
            Ok(stale)
        };
        let (id, revision, result) = p
            .open_subscription("s".into(), query, first_result)
            .await
            .unwrap();
        assert_eq!(revision, 1, "the reply carries the write");
        assert_eq!(super::result_json(&result).as_array().unwrap().len(), 1);
        assert_eq!(p.subscription_state(&id, "c").await.unwrap().0, 1);
    }

    #[tokio::test]
    async fn each_subscriber_gets_its_own_subscription_from_revision_zero() {
        let (mut p, _, _) = setup_perspective_no_llm(&[]).await;
        let q = "SELECT ?s ?o WHERE { ?s <test://p> ?o }".to_string();
        let (first, _, _) = p
            .subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                q.clone(),
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
                None,
            )
            .await
            .unwrap();
        add(&mut p, "test://a", "test://p", "test://b").await;
        assert_eq!(
            updates_after_check(&p, &first).await[0]["revision"],
            json!(1)
        );

        let (second, _, _) = p
            .subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                q,
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
                None,
            )
            .await
            .unwrap();
        assert_ne!(first, second, "not shared");
        assert_eq!(p.subscription_state(&second, "c").await.unwrap().0, 0);
    }

    #[tokio::test]
    async fn a_prolog_live_query_is_refused_and_not_registered() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let err = p
            .subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                r#"triple(X, _, "test://b")."#.into(),
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
                None,
            )
            .await
            .expect_err("a Prolog live query is refused");
        assert_eq!(err.to_string(), super::super::PROLOG_LIVE_QUERY_UNSUPPORTED);
        assert!(p.subscribed_queries.lock().await.is_empty());
    }

    #[tokio::test]
    async fn a_subscribe_dropped_before_its_first_result_is_not_left_registered() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let query = super::SubscribedQuery::new(
            "SELECT ?s ?o WHERE { ?s <test://p> ?o }".into(),
            "c".into(),
            None,
            None,
        );
        // The client cancels (or its connection closes) while the first
        // result is still being computed: the call future is dropped (#1595).
        let never = std::future::pending::<Result<String, anyhow::Error>>();
        let opening = p.open_subscription("s".into(), query, never);
        assert!(
            tokio::time::timeout(std::time::Duration::from_millis(50), opening)
                .await
                .is_err(),
            "still computing when dropped"
        );
        tokio::task::yield_now().await;
        assert!(p.subscribed_queries.lock().await.is_empty());
    }

    #[tokio::test]
    async fn a_subscribe_dropped_while_it_stores_its_first_result_is_not_left_registered() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let query = super::SubscribedQuery::new(
            "SELECT ?s ?o WHERE { ?s <test://p> ?o }".into(),
            "c".into(),
            None,
            None,
        );
        let (computed, first_result) = tokio::sync::oneshot::channel();
        let mut opening =
            Box::pin(p.open_subscription(
                "s".into(),
                query,
                async move { first_result.await.unwrap() },
            ));
        let short = std::time::Duration::from_millis(20);
        assert!(tokio::time::timeout(short, opening.as_mut()).await.is_err());
        // A check of the live queries holds the registry as the first result comes in,
        // and the client cancels while the call waits for it.
        let held = p.subscribed_queries.lock().await;
        computed.send(Ok("[]".to_string())).unwrap();
        assert!(
            tokio::time::timeout(short, opening.as_mut()).await.is_err(),
            "waiting for the registry"
        );
        drop(opening);
        drop(held);
        tokio::time::sleep(short).await;
        assert!(p.subscribed_queries.lock().await.is_empty());
    }

    /// An open still waiting on its first result (a model open queues for
    /// a run slot after registering) can see its id disposed and registered
    /// again before it completes. Its completion then acts on the
    /// registration, not the id: the replacement's stored result and
    /// revision are not the dead open's to write.
    #[tokio::test]
    async fn a_completion_over_a_reused_id_writes_nothing_to_the_replacement() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let (computed, first_result) =
            tokio::sync::oneshot::channel::<Result<String, anyhow::Error>>();
        let mut opening = Box::pin(p.open_subscription(
            "s".into(),
            super::SubscribedQuery::new(
                "SELECT ?s ?o WHERE { ?s <test://old> ?o }".into(),
                "c".into(),
                None,
                None,
            ),
            async move { first_result.await.unwrap() },
        ));
        let short = std::time::Duration::from_millis(20);
        assert!(tokio::time::timeout(short, opening.as_mut()).await.is_err());

        // The client gives up on the call, disposes the id and subscribes
        // the same id again — a new registration on the same connection.
        assert!(p.dispose_query_subscription("s", "c").await);
        p.open_subscription(
            "s".into(),
            super::SubscribedQuery::new(
                "SELECT ?s ?o WHERE { ?s <test://new> ?o }".into(),
                "c".into(),
                None,
                None,
            ),
            async { Ok("[]".to_string()) },
        )
        .await
        .unwrap();

        computed.send(Ok("old result".to_string())).unwrap();
        let (id, revision, result) = opening.await.unwrap();
        assert_eq!(
            (id.as_str(), revision, result.as_str()),
            ("s", 0, "old result")
        );
        assert_eq!(
            p.subscription_state("s", "c").await.unwrap(),
            (0, "[]".to_string()),
            "the old open's result overwrites the replacement's"
        );
    }

    /// The same wait, with the replacement already at a later revision when
    /// the dead open completes: the reply is the open's own first result,
    /// not the replacement's state.
    #[tokio::test]
    async fn a_completion_over_a_reused_id_returns_nothing_of_the_replacement() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let (computed, first_result) =
            tokio::sync::oneshot::channel::<Result<String, anyhow::Error>>();
        let mut opening = Box::pin(p.open_subscription(
            "s".into(),
            super::SubscribedQuery::new(
                "SELECT ?s ?o WHERE { ?s <test://old> ?o }".into(),
                "c".into(),
                None,
                None,
            ),
            async move { first_result.await.unwrap() },
        ));
        let short = std::time::Duration::from_millis(20);
        assert!(tokio::time::timeout(short, opening.as_mut()).await.is_err());

        assert!(p.dispose_query_subscription("s", "c").await);
        p.open_subscription(
            "s".into(),
            super::SubscribedQuery::new(
                "SELECT ?s ?o WHERE { ?s <test://new> ?o }".into(),
                "c".into(),
                None,
                None,
            ),
            async { Ok("[]".to_string()) },
        )
        .await
        .unwrap();
        // The replacement already moved on while the old open was out.
        let mut writer = p.clone();
        add(&mut writer, "test://i", "test://new", "literal://string:v").await;
        let updates = updates_after_check(&p, "s").await;
        assert_eq!(updates[0]["revision"], json!(1));
        let replacements = p.subscription_state("s", "c").await.unwrap();
        assert_eq!(replacements.0, 1);

        computed.send(Ok("old result".to_string())).unwrap();
        let (id, revision, result) = opening.await.unwrap();
        assert_eq!(
            (id.as_str(), revision, result.as_str()),
            ("s", 0, "old result"),
            "the dead open's reply carries its own result, not the replacement's"
        );
        assert_eq!(
            p.subscription_state("s", "c").await.unwrap(),
            replacements,
            "the replacement's state is untouched"
        );
    }

    /// The removal half of the same rule: an open that ends after its id
    /// was registered again — its first result failed, or the call was
    /// dropped — removes its own registration only.
    #[tokio::test]
    async fn cleanup_of_an_open_over_a_reused_id_leaves_the_replacement() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let short = std::time::Duration::from_millis(20);
        let old_query = || {
            super::SubscribedQuery::new(
                "SELECT ?s ?o WHERE { ?s <test://old> ?o }".into(),
                "c".into(),
                None,
                None,
            )
        };
        let replacement = || {
            super::SubscribedQuery::new(
                "SELECT ?s ?o WHERE { ?s <test://new> ?o }".into(),
                "c".into(),
                None,
                None,
            )
        };

        // The failure path: the first result errors after the id was
        // registered again.
        let (computed, first_result) =
            tokio::sync::oneshot::channel::<Result<String, anyhow::Error>>();
        let mut opening = Box::pin(p.open_subscription("s".into(), old_query(), async move {
            first_result.await.unwrap()
        }));
        assert!(tokio::time::timeout(short, opening.as_mut()).await.is_err());
        assert!(p.dispose_query_subscription("s", "c").await);
        p.open_subscription("s".into(), replacement(), async { Ok("[]".to_string()) })
            .await
            .unwrap();
        computed
            .send(Err(anyhow::anyhow!("the eval's deadline passed")))
            .unwrap();
        assert!(opening.await.is_err());
        assert!(
            p.subscription_state("s", "c").await.is_some(),
            "the failed open removed the replacement"
        );

        // The cancellation path: the call is dropped after the id was
        // registered again.
        assert!(p.dispose_query_subscription("s", "c").await);
        let (_keep, first_result) =
            tokio::sync::oneshot::channel::<Result<String, anyhow::Error>>();
        let mut opening = Box::pin(p.open_subscription("s".into(), old_query(), async move {
            first_result.await.unwrap()
        }));
        assert!(tokio::time::timeout(short, opening.as_mut()).await.is_err());
        assert!(p.dispose_query_subscription("s", "c").await);
        p.open_subscription("s".into(), replacement(), async { Ok("[]".to_string()) })
            .await
            .unwrap();
        drop(opening);
        tokio::task::yield_now().await;
        assert!(
            p.subscription_state("s", "c").await.is_some(),
            "the dropped open removed the replacement"
        );
    }

    // ── Re-check passes ─────────────────────────────────────────────────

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
        let mut outputs = super::run_rechecks(checks, &slots, &pool).await;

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
            super::run_rechecks(pass(0), &slots, &pool),
            super::run_rechecks(pass(10), &slots, &pool)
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

        let ran_on =
            super::run_rechecks(vec![check], &super::SUB_RUN_SLOTS, &super::RECHECK_SLOTS).await;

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
        let mut outputs = super::run_rechecks(checks, &slots, &pool).await;

        outputs.sort();
        assert_eq!(outputs, vec![1, 3]);
    }

    /// A dispose ends an open still queued for a run slot: the registration
    /// keeps the open's stop (`SubscribedQuery::open_stop`) and the dispose
    /// fires it, so the first run ends with the registration instead of
    /// taking a slot for a subscription that is gone.
    #[tokio::test(flavor = "multi_thread", worker_threads = 2)]
    async fn a_dispose_ends_an_open_queued_for_a_run_slot() {
        let (p, _, _) = setup_perspective_no_llm(&[("Todo", TODO_SDNA)]).await;
        // The run pool is full: the open's first run queues on it.
        let held = super::super::hold_all_but(0);
        let gate =
            crate::perspectives::sparql_store::EvalGate::request(Duration::from_secs(60), None);
        let opening = tokio::spawn({
            let p = p.clone();
            let stop = gate.stop();
            async move {
                p.model_subscribe_and_query(
                    &stop,
                    "Todo".into(),
                    "{}".to_string(),
                    "s".into(),
                    "c".into(),
                    None,
                    None,
                )
                .await
            }
        });
        // Registered, then queued on the pool.
        let deadline = tokio::time::Instant::now() + Duration::from_secs(5);
        while !p.subscribed_queries.lock().await.contains_key("s") {
            assert!(tokio::time::Instant::now() < deadline, "never registered");
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
        assert!(p.dispose_query_subscription("s", "c").await);
        let err = tokio::time::timeout(Duration::from_secs(5), opening)
            .await
            .expect("the queued open still waits for a slot — the dispose did not end it")
            .unwrap()
            .expect_err("the queued open ends with the dispose");
        assert!(
            crate::perspectives::sparql_store::is_stop_error(&err),
            "the open's stop fired: {err}"
        );
        drop(held);
        drop(gate);
        assert!(p.subscribed_queries.lock().await.is_empty());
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
        let running = super::run_rechecks(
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
            // Until it has ended, the released permit can still go to it.
            let _ = queued.await;
            release_tx.send(()).unwrap();
        };
        let (outputs, ()) = tokio::join!(running, driver);
        assert_eq!(outputs, vec![1]);
        assert_eq!(share.available_permits(), 1);
        assert_eq!(pool.available_permits(), 1);
    }

    /// A SPARQL subscription's first eval needs a pool slot as well as its
    /// share: with every `RECHECK_SLOTS` permit held, the open stays queued
    /// holding only its share — it does not run beside the full pool.
    #[tokio::test]
    async fn a_sparql_subscription_queued_for_the_pool_holds_only_its_share() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let held = super::super::hold_all_but(0);
        let open = super::SUB_RUN_SLOTS.available_permits();
        let opening = tokio::spawn({
            let p = p.clone();
            async move {
                p.subscribe_and_query(
                    &crate::perspectives::sparql_store::EvalStop::none(),
                    "SELECT ?s WHERE { ?s ?p ?o }".to_string(),
                    "s1".into(),
                    "c".into(),
                    None,
                    None,
                )
                .await
            }
        });
        // The eval takes its share permit, then waits on the pool.
        let deadline = tokio::time::Instant::now() + Duration::from_secs(5);
        while super::SUB_RUN_SLOTS.available_permits() == open {
            assert!(
                tokio::time::Instant::now() < deadline,
                "the first eval never took its share"
            );
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
        assert!(
            !opening.is_finished(),
            "with no pool slot free the eval must not run"
        );
        drop(held);
        let (id, _, _) = opening.await.unwrap().unwrap();
        assert_eq!(id, "s1");
        assert!(!p.subscribed_queries.lock().await.is_empty());
    }

    /// The subscribe deadline covers the wait for the share: an open queued
    /// behind a full share ends with the stop, and its entry is gone.
    #[tokio::test]
    async fn a_subscribe_stopped_while_it_queues_for_its_share_ends() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let held = super::SUB_RUN_SLOTS
            .clone()
            .acquire_many_owned(super::SUB_RUN_SLOTS.available_permits() as u32)
            .await
            .unwrap();
        let gate =
            crate::perspectives::sparql_store::EvalGate::request(Duration::from_millis(100), None);
        let err = p
            .subscribe_and_query(
                &gate.stop(),
                "SELECT ?s WHERE { ?s ?p ?o }".to_string(),
                "s2".into(),
                "c".into(),
                None,
                None,
            )
            .await
            .unwrap_err();
        assert!(
            crate::perspectives::sparql_store::is_stop_error(&err),
            "a queued open ends with the stop, not a later result: {err}"
        );
        drop(held);
        assert!(
            p.subscribed_queries.lock().await.is_empty(),
            "a stopped open leaves no subscription registered"
        );
    }
}
