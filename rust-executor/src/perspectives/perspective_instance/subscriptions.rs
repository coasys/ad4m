//! Live query subscriptions on `PerspectiveInstance`: open, replace, resync,
//! delta updates and disposal. A subscription belongs to the RPC connection
//! that opened it.
//!
//! A write wakes the queries that read it ([`registry`]), and one loop runs the
//! due ones ([`pass`]).

mod copy;
mod delta;
#[cfg(test)]
mod graph_tests;
#[cfg(test)]
mod live_bench;
#[cfg(test)]
mod model_tests;
pub(super) mod pass;
mod recheck;
pub(super) mod registry;

use delta::{result_delta, result_json, triples_delta};
#[cfg(test)]
pub(super) use pass::reruns;
#[cfg(not(target_arch = "wasm32"))]
pub(super) use recheck::blocking_check;
#[cfg(test)]
pub(in crate::perspectives) use recheck::evaluations;
#[cfg(test)]
pub(super) use recheck::recheck_concurrency;
pub(super) use recheck::{run_rechecks, RECHECK_SLOTS, SUB_RUN_SLOTS};

use anyhow::Error as AnyError;
use serde_json::{json, Map, Value};
use std::future::Future;
use std::sync::{Arc, Mutex, MutexGuard};

use registry::{Held, Parts, Registry, SubscribedQuery, Target};

use super::{
    is_sparql_query, PerspectiveInstance, MODEL_QUERY_SHAPE_WAIT, PROLOG_LIVE_QUERY_UNSUPPORTED,
};
use crate::agent::{did_for_context, AgentContext};
use crate::events::{Audience, Event, Topic};
use crate::perspectives::model_query::{ModelQueryInput, QueryClasses};
use crate::perspectives::sparql_store::{EvalStop, SparqlStore};
use crate::pubsub::get_global_pubsub;

/// The most rows or triples one reply of a live query carries.
pub(crate) const PART_ITEMS: usize = 5_000;
/// The most bytes of rows or triples one reply carries; a larger one goes alone.
const PART_BYTES: usize = 4 * 1024 * 1024;

/// A subscribe call named an id that another connection's subscription on the
/// perspective has.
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

/// What a subscribe or resync call replies.
#[derive(Debug)]
pub struct Subscribed {
    pub revision: u64,
    /// The result at `revision`, or its first part. `None` when the call
    /// replaced the query of a subscription: the change is an update.
    pub result: Option<Value>,
    /// Where the next part of `result` starts.
    pub next: Option<u64>,
}

/// One `query-subscription-update` to send.
pub(crate) struct Update {
    pub(super) id: String,
    pub(super) connection: String,
    pub(super) subscriber: Option<String>,
    pub(super) revision: u64,
    /// The change (see [`delta`]).
    pub(super) delta: Map<String, Value>,
}

impl Update {
    /// An update made by hand, for a test of who receives it.
    #[cfg(test)]
    pub(crate) fn for_test(
        id: String,
        connection: String,
        subscriber: Option<String>,
        delta: Map<String, Value>,
    ) -> Self {
        Update {
            id,
            connection,
            subscriber,
            revision: 1,
            delta,
        }
    }

    /// The next update of `query`, which carries `delta`.
    fn next(id: &str, query: &mut SubscribedQuery, delta: Map<String, Value>) -> Self {
        query.revision += 1;
        Update {
            id: id.to_string(),
            connection: query.connection.clone(),
            subscriber: query.subscriber.clone(),
            revision: query.revision,
            delta,
        }
    }
}

/// Store `held` as the result of `query` and give the update that tells its
/// subscriber, `None` when it is the result the subscriber has.
fn change(id: &str, query: &mut SubscribedQuery, held: Held) -> Option<Update> {
    // There is no old copy to compare with. A revision is skipped, so the
    // subscriber reads the copy again, as after an update it missed.
    if held == Held::Copy {
        query.held = held;
        query.revision += 1;
        return Some(Update::next(id, query, Map::new()));
    }
    if query.held == held {
        return None;
    }
    let delta = match (&query.held, &held) {
        (Held::Text(old), Held::Text(new)) => result_delta(old, new, query.target.is_model()),
        (Held::Triples(old), Held::Triples(new)) => {
            triples_delta(new.difference(old), old.difference(new))
        }
        _ => Map::from_iter([("result".into(), held_json(&held))]),
    };
    query.held = held;
    Some(Update::next(id, query, delta))
}

fn held_json(held: &Held) -> Value {
    match held {
        Held::Nothing => Value::Null,
        Held::Text(text) => result_json(text),
        Held::Triples(triples) => Value::Array(triples.iter().map(|t| result_json(t)).collect()),
        Held::Copy => Value::Array(Vec::new()),
    }
}

/// The next part of `parts`, and whether more follows it.
fn next_part(parts: &mut Parts) -> Result<(Vec<Value>, bool), AnyError> {
    let mut part = Vec::new();
    let mut bytes = 0;
    while part.len() < PART_ITEMS {
        match parts.items.peek() {
            None => break,
            Some(Ok(item)) => {
                bytes += item.to_string().len();
                if bytes > PART_BYTES && !part.is_empty() {
                    break;
                }
            }
            Some(Err(_)) => {}
        }
        part.extend(parts.items.next().transpose()?);
    }
    parts.sent += part.len() as u64;
    Ok((part, parts.items.peek().is_some()))
}

/// The reply that carries the result of `query` as it is now: all of it, or the
/// first part, with the rest kept for the calls that ask for it. A model result
/// is a page its query bounds, and goes whole. A dataset copy is read from
/// `store`.
fn reply(query: &mut SubscribedQuery, store: &SparqlStore) -> Result<Subscribed, AnyError> {
    query.parts = None;
    let items = match &query.target {
        Target::Copy { local, .. } => copy::items(
            &query.view(store, store.include_unverified_by_default()),
            *local,
        ),
        target => match held_json(&query.held) {
            Value::Array(items) if !target.is_model() => Box::new(items.into_iter().map(Ok)),
            whole => {
                return Ok(Subscribed {
                    revision: query.revision,
                    result: Some(whole),
                    next: None,
                })
            }
        },
    };
    let mut parts = Parts {
        revision: query.revision,
        sent: 0,
        items: items.peekable(),
    };
    let (part, more) = next_part(&mut parts)?;
    let next = more.then_some(parts.sent);
    query.parts = more.then_some(parts);
    Ok(Subscribed {
        revision: query.revision,
        result: Some(Value::Array(part)),
        next,
    })
}

/// What the SPARQL `query` of a live query evaluates.
fn sparql_target(query: &str) -> Target {
    let text: Arc<str> = Arc::from(query);
    match crate::types::prefixes::sparql_parser().parse_query(query) {
        Ok(parsed @ spargebra::Query::Construct { .. }) => match copy::dataset_copy(&parsed) {
            Some(local) => Target::Copy { query: text, local },
            None => Target::Graph(text),
        },
        Ok(spargebra::Query::Describe { .. }) => Target::Graph(text),
        // A text that does not parse fails when it runs.
        _ => Target::Rows(text),
    }
}

impl PerspectiveInstance {
    pub(super) fn registry(&self) -> MutexGuard<'_, Registry> {
        self.subscriptions.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Subscribe to a SPARQL query under `subscription_id` (the client's) for
    /// the RPC connection `connection_id`, as `subscriber` (a managed agent's
    /// DID, `None` for the main agent). A `SELECT` or `ASK` replies and updates
    /// rows, a `CONSTRUCT` or `DESCRIBE` the triples of its result graph. See
    /// [`Self::subscribe`]. A query that is not SPARQL fails with
    /// [`PROLOG_LIVE_QUERY_UNSUPPORTED`]. `include_unverified` is the subscriber's
    /// choice ([`Self::admitting`]): `None` follows `includeUnverifiedByDefault` on
    /// every run, so a change of the setting reaches it.
    pub async fn subscribe_and_query(
        &self,
        stop: &EvalStop,
        query: String,
        subscription_id: String,
        connection_id: String,
        subscriber: Option<String>,
        include_unverified: Option<bool>,
    ) -> Result<Subscribed, AnyError> {
        if !is_sparql_query(&query) {
            return Err(anyhow::anyhow!(PROLOG_LIVE_QUERY_UNSUPPORTED));
        }
        let target = sparql_target(&query);
        self.subscribe(
            stop,
            target,
            subscription_id,
            connection_id,
            subscriber,
            include_unverified,
        )
        .await
    }

    /// [`Self::subscribe_and_query`] of a model query: `classes` is one class or
    /// a union, and its updates are keyed by instance id.
    #[allow(clippy::too_many_arguments)] // the subscription's identity, its query and its dataset
    pub async fn model_subscribe_and_query(
        &self,
        stop: &EvalStop,
        classes: QueryClasses,
        query: ModelQueryInput,
        subscription_id: String,
        connection_id: String,
        subscriber: Option<String>,
        include_unverified: Option<bool>,
    ) -> Result<Subscribed, AnyError> {
        let target = Target::Model {
            classes,
            query: Arc::new(query),
        };
        self.subscribe(
            stop,
            target,
            subscription_id,
            connection_id,
            subscriber,
            include_unverified,
        )
        .await
    }

    /// Open a subscription under `id`, or, when `connection` already holds
    /// `id`, replace its query and send the difference as an update. An `id`
    /// another connection holds fails with [`SubscriptionIdTaken`].
    async fn subscribe(
        &self,
        stop: &EvalStop,
        target: Target,
        id: String,
        connection: String,
        subscriber: Option<String>,
        include_unverified: Option<bool>,
    ) -> Result<Subscribed, AnyError> {
        let mut query = SubscribedQuery::new(
            target.clone(),
            connection,
            subscriber,
            self.viewer().map(str::to_string),
        );
        query.include_unverified = include_unverified;
        let view = self.admitting(include_unverified);
        let replacement = {
            let mut registry = self.registry();
            match registry.get_mut(&id) {
                Some(held) if held.connection == query.connection => {
                    held.replacement += 1;
                    Some(held.replacement)
                }
                Some(_) => return Err(SubscriptionIdTaken(id).into()),
                None => None,
            }
        };
        match replacement {
            Some(ticket) => view.replace(stop, id, query, ticket).await,
            None => {
                let first = view.first_run(stop, target);
                self.open(id, query, first).await
            }
        }
    }

    /// Register `query` under `id`, then compute its first result. Registering
    /// first means a write that lands meanwhile still wakes it. Until the first
    /// result is stored, an update published before then carries the whole
    /// `result`. The reply carries revision 0 and the first result, or the newer
    /// revision a pass already published.
    async fn open(
        &self,
        id: String,
        query: SubscribedQuery,
        first: impl Future<Output = Result<pass::Ran, AnyError>>,
    ) -> Result<Subscribed, AnyError> {
        {
            let mut registry = self.registry();
            if registry.get(&id).is_some() {
                return Err(SubscriptionIdTaken(id).into());
            }
            log::debug!(
                "🔗 subscription {} created for connection {} [{}]",
                id,
                query.connection,
                self.uuid
            );
            registry.insert(id.clone(), query);
        }
        // A call the client cancels (`request.cancel`, or its connection closing) drops this
        // future while the first result computes. Take the subscription out again then, or it
        // stays registered and re-runs on every change for a query nobody holds (#1595).
        let mut unregister = UnregisterOnDrop {
            registry: self.subscriptions.clone(),
            id: Some(id.clone()),
        };
        let first = first.await;
        let mut registry = self.registry();
        unregister.id = None;
        let (held, reads) = match first {
            Ok(ran) => ran,
            Err(e) => {
                registry.remove(&id);
                return Err(e);
            }
        };
        if registry.get(&id).is_some_and(|q| q.revision == 0) {
            registry.set_reads(&id, &reads);
        }
        match registry.get_mut(&id) {
            Some(query) => {
                if query.revision == 0 {
                    query.held = held;
                }
                let reply = reply(query, &self.sparql_store);
                if reply.is_err() {
                    registry.remove(&id);
                }
                reply
            }
            // Disposed while the first result computed.
            None => Ok(Subscribed {
                revision: 0,
                result: Some(held_json(&held)),
                next: None,
            }),
        }
    }

    /// Give the subscription `id` the query of `new`, and send the difference
    /// between the two results. A query that fails leaves the old one in place.
    async fn replace(
        &self,
        stop: &EvalStop,
        id: String,
        new: SubscribedQuery,
        ticket: u64,
    ) -> Result<Subscribed, AnyError> {
        let writes = self.sparql_store.write_generation();
        let (held, reads) = self
            .evaluate(stop, &new.target, MODEL_QUERY_SHAPE_WAIT)
            .await?;
        let (update, revision, missed) = {
            let mut registry = self.registry();
            let Some(query) = registry
                .get_mut(&id)
                .filter(|q| q.connection == new.connection)
            else {
                return Err(anyhow::anyhow!(
                    "subscription {id} ended while its query was replaced"
                ));
            };
            // A later replacement is under way: it decides.
            if query.replacement != ticket {
                return Ok(Subscribed {
                    revision: query.revision,
                    result: None,
                    next: None,
                });
            }
            let mut replaced = new;
            replaced.revision = query.revision;
            replaced.generation = query.generation + 1;
            replaced.replacement = query.replacement;
            replaced.held = std::mem::replace(&mut query.held, Held::Nothing);
            *query = replaced;
            let update = change(&id, query, held);
            let revision = query.revision;
            registry.set_reads(&id, &reads);
            let missed = self.sparql_store.write_generation() != writes;
            (update, revision, missed)
        };
        // A write that landed while the new query ran is not in its result.
        if missed {
            self.wake_where(|other, _| other == id);
        }
        if let Some(update) = update {
            self.send_delta_update(update).await;
        }
        Ok(Subscribed {
            revision,
            result: None,
            next: None,
        })
    }

    /// The revision and result of the subscription `id`, whoever holds it.
    #[cfg(test)]
    pub(in crate::perspectives) fn held_result(&self, id: &str) -> Option<(u64, Value)> {
        self.registry()
            .get(id)
            .map(|q| (q.revision, held_json(&q.held)))
    }

    /// `perspective.resyncSubscription`: without `offset`, the subscription's
    /// current revision and the result it describes, read together; with
    /// `offset`, the part of a result sent in parts that starts there. `None`
    /// unless `connection_id` opened `subscription_id`.
    pub async fn subscription_state(
        &self,
        subscription_id: &str,
        connection_id: &str,
        offset: Option<u64>,
    ) -> Result<Option<Subscribed>, AnyError> {
        let mut registry = self.registry();
        let Some(query) = registry
            .get_mut(subscription_id)
            .filter(|q| q.connection == connection_id)
        else {
            return Ok(None);
        };
        let Some(offset) = offset else {
            return Ok(Some(reply(query, &self.sparql_store)?));
        };
        // Parts are read in order, each once.
        let Some(mut parts) = query.parts.take_if(|p| p.sent == offset) else {
            return Err(anyhow::anyhow!(
                "subscription {subscription_id} has no part at offset {offset}"
            ));
        };
        let (part, more) = next_part(&mut parts)?;
        let reply = Subscribed {
            revision: parts.revision,
            result: Some(Value::Array(part)),
            next: more.then_some(parts.sent),
        };
        query.parts = more.then_some(parts);
        Ok(Some(reply))
    }

    /// Publish one `query-subscription-update` event:
    /// `{ perspectiveUuid, uuid, subscriptionId, revision, ... }`
    /// (`QuerySubscriptionUpdate`) plus the change (see [`delta`]).
    ///
    /// It goes to the socket of the RPC connection that opened the query
    /// (`Event::for_connection`), and there only if that socket's session is
    /// in the audience and may query the perspective. The audience is the
    /// subscriber (`SubscribedQuery::subscriber`, `None` for the main agent)
    /// while it is one of the perspective's owners
    /// ([`super::super::event_recipients`], read here): the query ran as the
    /// subscriber, so a co-owner does not get its results, and an agent that
    /// lost the perspective gets nothing more.
    pub(crate) async fn send_delta_update(&self, update: Update) {
        let mut payload = update.delta;
        payload.insert("perspectiveUuid".into(), json!(self.uuid));
        payload.insert("uuid".into(), json!(self.uuid));
        payload.insert("subscriptionId".into(), json!(update.id));
        payload.insert("revision".into(), json!(update.revision));
        let main = || did_for_context(&AgentContext::main_agent()).ok();
        let subscriber = update.subscriber.or_else(main);
        let audience = super::super::event_recipients(&self.persisted.snapshot())
            .into_iter()
            .filter(|owner| Some(owner) == subscriber.as_ref())
            .collect();
        let event = Event::new(
            Topic::PerspectiveQuerySubscription,
            Audience::Dids(audience),
            Value::Object(payload),
        )
        .for_connection(update.connection);
        get_global_pubsub().await.publish_event(event);
    }

    /// How many live queries the perspective holds, and the bytes of their results.
    pub(super) fn subscription_footprint(&self) -> (usize, usize) {
        let registry = self.registry();
        let bytes = registry.values().map(|q| q.held.bytes()).sum();
        (registry.len(), bytes)
    }

    /// The subscriber of each live subscription (a managed agent's DID; `None` for the main
    /// agent), for the gauges of `GET /metrics`.
    pub(crate) async fn subscription_subscribers(&self) -> Vec<Option<String>> {
        self.registry()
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
        self.dispose_where(|id, q| id == subscription_id && q.connection == connection_id) > 0
    }

    /// End every subscription `connection_id` opened (its socket closed).
    pub async fn dispose_connection_subscriptions(&self, connection_id: &str) -> usize {
        self.dispose_where(|_, q| q.connection == connection_id)
    }

    fn dispose_where(&self, matches: impl Fn(&str, &SubscribedQuery) -> bool) -> usize {
        let removed = self.registry().retain(|id, q| !matches(id, q));
        if removed > 0 {
            log::debug!("🔗 {} subscription(s) dropped [{}]", removed, self.uuid);
        }
        removed
    }
}

/// Removes subscription `id` from the registry when dropped, unless `id` was taken
/// first: what `open` leaves behind when its caller drops it before the first
/// result is in.
struct UnregisterOnDrop {
    registry: Arc<Mutex<Registry>>,
    id: Option<String>,
}

impl Drop for UnregisterOnDrop {
    fn drop(&mut self) {
        if let Some(id) = self.id.take() {
            self.registry
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .remove(&id);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::registry::{Held, SubscribedQuery, Target};
    use crate::agent::AgentContext;
    use crate::events::Topic;
    use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
    use crate::perspectives::sparql_store::EvalStop;
    use crate::pubsub::get_global_pubsub;
    use crate::types::{Link, LinkStatus};
    use serde_json::{json, Value};
    use std::time::Duration;

    /// The revision and result of `id`, as `perspective.resyncSubscription` reads them.
    async fn state(p: &super::PerspectiveInstance, id: &str) -> (u64, Value) {
        let state = p
            .subscription_state(id, "c", None)
            .await
            .unwrap()
            .expect("subscribed");
        (state.revision, state.result.expect("result"))
    }

    async fn subscribe(p: &super::PerspectiveInstance, id: &str, query: &str) -> super::Subscribed {
        p.subscribe_and_query(
            &EvalStop::none(),
            query.into(),
            id.into(),
            "c".into(),
            None,
            None,
        )
        .await
        .unwrap()
    }

    const ROWS: &str = "SELECT ?s ?o WHERE { ?s <test://p> ?o }";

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

    /// Updates published for `id` after the woken queries run: each payload,
    /// with the event's routing key (`Event::connection`) as `connectionId`.
    async fn updates_after_check(p: &super::PerspectiveInstance, id: &str) -> Vec<Value> {
        let mut rx = get_global_pubsub().await.subscribe_events();
        p.check_subscribed_queries().await;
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
        let query = crate::perspectives::model_query::ModelQueryInput::default();
        let id = uuid::Uuid::new_v4().to_string();
        let initial = p
            .model_subscribe_and_query(
                &EvalStop::none(),
                "Todo".into(),
                query.clone(),
                id.clone(),
                "c".into(),
                None,
                None,
            )
            .await
            .unwrap()
            .result
            .unwrap();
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
        let id = "s";
        subscribe(&p, id, ROWS).await;
        assert_eq!(state(&p, id).await, (0, json!([])));

        add(&mut p, "test://a", "test://p", "test://b").await;
        let updates = updates_after_check(&p, id).await;
        assert_eq!(updates[0]["revision"], json!(1));
        let (revision, rows) = state(&p, id).await;
        assert_eq!(revision, 1, "the revision of the last update sent");
        assert_eq!(rows.as_array().unwrap().len(), 1);
        assert_eq!(updates[0]["added"], rows, "the result the update led to");
    }

    #[tokio::test]
    async fn a_subscription_takes_the_id_its_caller_gives() {
        let (p, _, _) = setup_perspective_no_llm(&[("Todo", TODO_SDNA)]).await;
        assert_eq!(subscribe(&p, "client-minted", ROWS).await.revision, 0);
        assert_eq!(state(&p, "client-minted").await.0, 0);

        p.model_subscribe_and_query(
            &EvalStop::none(),
            "Todo".into(),
            Default::default(),
            "client-minted-model".into(),
            "c".into(),
            None,
            None,
        )
        .await
        .unwrap();
        assert_eq!(state(&p, "client-minted-model").await.0, 0);
    }

    #[tokio::test]
    async fn another_connections_id_is_refused_and_registers_nothing() {
        let (mut p, _, _) = setup_perspective_no_llm(&[("Todo", TODO_SDNA)]).await;
        subscribe(&p, "taken", ROWS).await;
        // Whichever kind of live query asks for it.
        let err = p
            .subscribe_and_query(
                &EvalStop::none(),
                "SELECT ?s WHERE { ?s <test://q> ?o }".into(),
                "taken".into(),
                "other".into(),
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
                &EvalStop::none(),
                "Todo".into(),
                Default::default(),
                "taken".into(),
                "other".into(),
                None,
                None,
            )
            .await
            .expect_err("the id is taken");
        assert!(
            err.downcast_ref::<super::SubscriptionIdTaken>().is_some(),
            "{err}"
        );
        assert_eq!(p.registry().len(), 1, "nothing else registered");
        // The first one is untouched: it still reads its own query.
        add(&mut p, "test://a", "test://p", "test://b").await;
        let updates = updates_after_check(&p, "taken").await;
        assert_eq!(updates[0]["added"][0]["o"]["value"], json!("test://b"));
    }

    #[tokio::test]
    async fn a_dispose_after_the_open_completed_ends_it() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        subscribe(&p, "mine", ROWS).await;
        // The client gave up on the call after the executor answered: it releases the
        // id it minted, without the reply.
        assert!(p.dispose_query_subscription("mine", "c").await);
        assert_eq!(p.registry().len(), 0);
        // The id is free again.
        subscribe(&p, "mine", ROWS).await;
    }

    #[tokio::test]
    async fn a_write_while_the_first_result_is_computed_is_reported() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let target = Target::Rows(ROWS.into());
        let query = SubscribedQuery::new(target, "c".into(), None, None);
        // The first result is read, then a write and its run land before
        // the subscribe completes.
        let stale = Held::Text(p.sparql_query(ROWS.into()).unwrap());
        let mut writer = p.clone();
        let first = async {
            add(&mut writer, "test://a", "test://p", "test://b").await;
            writer.check_subscribed_queries().await;
            Ok((
                stale,
                crate::perspectives::sparql_store::reads::read_set(&[ROWS]),
            ))
        };
        let reply = p.open("s".into(), query, first).await.unwrap();
        assert_eq!(reply.revision, 1, "the reply carries the write");
        assert_eq!(reply.result.unwrap().as_array().unwrap().len(), 1);
        assert_eq!(state(&p, "s").await.0, 1);
    }

    #[tokio::test]
    async fn each_subscriber_gets_its_own_subscription_from_revision_zero() {
        let (mut p, _, _) = setup_perspective_no_llm(&[]).await;
        subscribe(&p, "first", ROWS).await;
        add(&mut p, "test://a", "test://p", "test://b").await;
        assert_eq!(
            updates_after_check(&p, "first").await[0]["revision"],
            json!(1)
        );

        assert_eq!(
            subscribe(&p, "second", ROWS).await.revision,
            0,
            "not shared"
        );
        assert_eq!(state(&p, "second").await.0, 0);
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
        assert_eq!(p.registry().len(), 0);
    }

    #[tokio::test]
    async fn a_subscribe_dropped_before_its_first_result_is_not_left_registered() {
        let (p, _, _) = setup_perspective_no_llm(&[]).await;
        let query = SubscribedQuery::new(Target::Rows(ROWS.into()), "c".into(), None, None);
        // The client cancels (or its connection closes) while the first
        // result is still being computed: the call future is dropped.
        let never = std::future::pending();
        let mut opening = Box::pin(p.open("s".into(), query, never));
        assert!(futures::poll!(opening.as_mut()).is_pending());
        assert_eq!(p.registry().len(), 1, "registered while it computes");
        drop(opening);
        assert_eq!(p.registry().len(), 0);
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
        assert_eq!(opening.await.unwrap().unwrap().revision, 0);
        assert_eq!(p.registry().len(), 1);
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
        assert_eq!(
            p.registry().len(),
            0,
            "a stopped open leaves no subscription registered"
        );
    }
}
