//! Subscribers of the same query never interfere.
//!
//! Every `subscribe_and_query` / `model_subscribe_and_query` call opens its own
//! subscription, tied to the connection that made it. These tests prove the
//! invariant that matters to apps: one subscriber disposing must not stop
//! updates for another subscriber of the same query.
//!
//! The background `subscribed_queries_loop` is not running in these tests, so
//! `check_subscribed_queries` is driven directly after the matching link is
//! written. Updates are observed as the typed `query-subscription-update` events
//! the WS layer forwards to clients.

use super::*;
use crate::perspectives::interpretation_test_support::{setup_perspective_no_llm, TASK_SDNA};
use crate::pubsub::get_global_pubsub;
use serde_json::Value;
use tokio::sync::broadcast;

/// The payload of the next update for `subscription_id` on `rx` (see
/// [`next_update_event_for`]).
async fn next_update_for(
    rx: &mut broadcast::Receiver<Arc<Event>>,
    perspective_uuid: &str,
    subscription_id: &str,
) -> Value {
    next_update_event_for(rx, perspective_uuid, subscription_id)
        .await
        .payload
        .clone()
}

/// Wait for an update for `subscription_id` on `rx`, ignoring other events and
/// updates for other perspectives (the channel is global).
async fn next_update_event_for(
    rx: &mut broadcast::Receiver<Arc<Event>>,
    perspective_uuid: &str,
    subscription_id: &str,
) -> Arc<Event> {
    let deadline = Duration::from_secs(10);
    let wait = async {
        loop {
            let event = match rx.recv().await {
                Ok(event) => event,
                // Other tests' events share the channel; a lag skips some of theirs too.
                Err(broadcast::error::RecvError::Lagged(_)) => continue,
                Err(e) => panic!("pubsub receiver closed: {e}"),
            };
            if event.topic != Topic::PerspectiveQuerySubscription {
                continue;
            }
            let update = &event.payload;
            if update["perspectiveUuid"] == perspective_uuid
                && update["subscriptionId"] == subscription_id
            {
                return event;
            }
        }
    };
    tokio::time::timeout(deadline, wait)
        .await
        .unwrap_or_else(|_| {
            panic!(
                "no update for subscription {} within {:?}",
                subscription_id, deadline
            )
        })
}

async fn is_registered(perspective: &PerspectiveInstance, id: &str) -> bool {
    perspective.subscribed_queries.lock().await.contains_key(id)
}

#[tokio::test(flavor = "multi_thread")]
async fn a_model_subscriber_keeps_its_updates_when_another_disposes() {
    let (mut perspective, _shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
    let query_json = r#"{"where":{"owner":"alice"}}"#;

    let (id1, _, _) = perspective
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            "Task".into(),
            query_json.into(),
            uuid::Uuid::new_v4().to_string(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("first model subscribe");
    let (id2, _, _) = perspective
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            "Task".into(),
            query_json.into(),
            uuid::Uuid::new_v4().to_string(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("second model subscribe");
    assert_ne!(id1, id2, "each subscriber gets its own subscription");

    let mut rx = get_global_pubsub().await.subscribe_events();

    assert!(perspective.dispose_query_subscription(&id1, "c").await);
    assert!(!is_registered(&perspective, &id1).await);
    assert!(
        is_registered(&perspective, &id2).await,
        "one subscriber's dispose must leave the other's subscription"
    );

    // A matching Task lands; the remaining subscriber still gets the update.
    perspective
        .create_subject_raw(
            SubjectClassOption {
                class_name: Some("Task".to_string()),
                query: None,
            },
            "ad4m://task/kept".to_string(),
            Some(serde_json::json!({ "title": "ship it", "owner": "alice" })),
            None,
            &ctx,
        )
        .await
        .expect("create_subject(Task)");
    perspective
        .check_subscribed_queries(ChangedPredicates::CheckAll)
        .await;

    let update = next_update_for(&mut rx, &perspective.uuid, &id2).await;
    assert!(
        update.to_string().contains("ad4m://task/kept"),
        "the update must carry the new Task, got: {update}"
    );

    assert!(perspective.dispose_query_subscription(&id2, "c").await);
    assert!(!is_registered(&perspective, &id2).await);
    assert!(
        !perspective.dispose_query_subscription(&id2, "c").await,
        "disposing an unknown id reports false"
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_query_subscriber_keeps_its_updates_when_another_connection_disposes() {
    let (mut perspective, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    let query = "SELECT ?s ?o WHERE { ?s <ns://title> ?o . }".to_string();

    let (id1, _, _) = perspective
        .subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            query.clone(),
            uuid::Uuid::new_v4().to_string(),
            "a".into(),
            None,
            None,
        )
        .await
        .expect("first subscribe");
    let (id2, _, _) = perspective
        .subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            query.clone(),
            uuid::Uuid::new_v4().to_string(),
            "b".into(),
            None,
            None,
        )
        .await
        .expect("second subscribe");
    assert_ne!(id1, id2, "each subscriber gets its own subscription");

    let mut rx = get_global_pubsub().await.subscribe_events();

    // A connection can end only its own subscriptions.
    assert!(!perspective.dispose_query_subscription(&id2, "a").await);
    assert!(perspective.dispose_query_subscription(&id1, "a").await);
    assert!(is_registered(&perspective, &id2).await);

    perspective
        .add_link(
            Link {
                source: "ns://thing/1".into(),
                predicate: Some("ns://title".into()),
                target: "literal://string:hello".into(),
            },
            LinkStatus::Local,
            None,
            &ctx,
        )
        .await
        .expect("add_link");
    perspective
        .check_subscribed_queries(ChangedPredicates::Specific(
            HashSet::from(["ns://title".to_string()]).into(),
        ))
        .await;

    let event = next_update_event_for(&mut rx, &perspective.uuid, &id2).await;
    let update = &event.payload;
    assert!(
        update.to_string().contains("ns://thing/1"),
        "the update must carry the new link, got: {update}"
    );
    assert_eq!(
        event.connection.as_deref(),
        Some("b"),
        "addressed to its own connection"
    );
}

/// A re-run's update goes to its subscriber only. Two managed agents owning one perspective
/// subscribe the same query: each gets its own subscription id, and the re-run after a
/// matching link sends each id to its own subscriber (`Audience::Dids([subscriber])`), not
/// to the main agent (who does not own the perspective) or the other owner.
#[tokio::test(flavor = "multi_thread")]
async fn a_rerun_update_reaches_only_its_subscriber() {
    let (mut perspective, _shapes, ctx) = setup_perspective_no_llm(&[]).await;
    let u = "did:key:subscriber-u".to_string();
    let v = "did:key:subscriber-v".to_string();
    perspective
        .persisted
        .update(|h| h.owners = Some(vec![u.clone(), v.clone()]))
        .await;
    let query = "SELECT ?s ?o WHERE { ?s <ns://audience-title> ?o . }".to_string();

    let (id_u, _, _) = perspective
        .subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            query.clone(),
            uuid::Uuid::new_v4().to_string(),
            "u-connection".into(),
            Some(u.clone()),
            None,
        )
        .await
        .expect("U subscribes");
    let (id_v, _, _) = perspective
        .subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            query.clone(),
            uuid::Uuid::new_v4().to_string(),
            "v-connection".into(),
            Some(v.clone()),
            None,
        )
        .await
        .expect("V subscribes");
    assert_ne!(id_u, id_v, "two agents' subscriptions are not shared");

    let mut rx = get_global_pubsub().await.subscribe_events();
    perspective
        .add_link(
            Link {
                source: "ns://thing/audience".into(),
                predicate: Some("ns://audience-title".into()),
                target: "literal://string:hello".into(),
            },
            LinkStatus::Local,
            None,
            &ctx,
        )
        .await
        .expect("add_link");
    perspective
        .check_subscribed_queries(ChangedPredicates::Specific(
            HashSet::from(["ns://audience-title".to_string()]).into(),
        ))
        .await;

    let mut got = std::collections::BTreeMap::new();
    tokio::time::timeout(Duration::from_secs(10), async {
        while got.len() < 2 {
            let event = match rx.recv().await {
                Ok(event) => event,
                Err(broadcast::error::RecvError::Lagged(_)) => continue,
                Err(e) => panic!("pubsub receiver closed: {e}"),
            };
            if event.topic != Topic::PerspectiveQuerySubscription {
                continue;
            }
            let update: crate::types::QuerySubscriptionUpdate =
                serde_json::from_value(event.payload.clone()).expect("subscription update JSON");
            if update.uuid == perspective.uuid {
                assert_eq!(update.revision, 1);
                let added = serde_json::to_string(&update.added).unwrap();
                assert!(added.contains("ns://thing/audience"), "{added}");
                let route = (event.audience.clone(), event.connection.clone());
                got.insert(update.subscription_id, route);
            }
        }
    })
    .await
    .unwrap_or_else(|_| panic!("both updates expected, got {got:?}"));
    let route =
        |did: String, connection: &str| (Audience::Dids(vec![did]), Some(connection.into()));
    assert_eq!(
        got.get(&id_u),
        Some(&route(u, "u-connection")),
        "U's update"
    );
    assert_eq!(
        got.get(&id_v),
        Some(&route(v, "v-connection")),
        "V's update"
    );
}

/// A live query is its subscriber's view: the first result and every re-run read the shared
/// links and the subscriber's own `Local` ones. A private write re-runs the subscriptions of its
/// author only, so the other owner's query is neither run again nor told.
#[tokio::test(flavor = "multi_thread")]
async fn a_live_query_reads_its_subscribers_local_links_and_no_ones_else() {
    use crate::api::tests::local_links_isolation_tests::MEMO_SHACL;
    use crate::types::Link;

    let _multi_user = crate::test_utils::MultiUserMode::on();
    let (main_view, _shapes, _main) = setup_perspective_no_llm(&[("Memo", MEMO_SHACL)]).await;
    // Managed users write below: a handle of no viewer, which files each link under its signer.
    let mut perspective = main_view.viewed_as(None);
    let alice = crate::test_utils::create_test_user("live-alice@example.org");
    let bob = crate::test_utils::create_test_user("live-bob@example.org");
    perspective
        .persisted
        .update(|h| h.owners = Some(vec![alice.clone(), bob.clone()]))
        .await;
    let alice_ctx = AgentContext::Managed { did: alice.clone() };
    let link = |predicate: &str, target: &str| Link {
        source: "ns://memo/1".into(),
        predicate: Some(predicate.into()),
        target: target.into(),
    };
    let rdf_type = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
    perspective
        .add_link(
            link(rdf_type, "ns://Memo"),
            LinkStatus::Shared,
            None,
            &alice_ctx,
        )
        .await
        .expect("the Shared class link");
    // A Memo has no required property: it is read for the agent that sees a property of it.
    perspective
        .add_link(
            link("ns://memo_title", "literal://string:shared-title"),
            LinkStatus::Shared,
            None,
            &alice_ctx,
        )
        .await
        .expect("the Shared title");
    // A Local note of Alice, before anyone subscribes.
    perspective
        .add_link(
            link("ns://memo_note", "literal://string:first-note"),
            LinkStatus::Local,
            None,
            &alice_ctx,
        )
        .await
        .expect("the first Local link");

    let mut subscriptions = Vec::new();
    let mut first = Vec::new();
    for did in [&alice, &bob] {
        let (id, _, initial) = perspective
            .viewed_as(Some(did))
            .model_subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                "Memo".into(),
                "{}".into(),
                uuid::Uuid::new_v4().to_string(),
                format!("{did}-connection"),
                Some(did.clone()),
                None,
            )
            .await
            .expect("model subscribe");
        subscriptions.push(id);
        first.push(initial);
    }
    assert!(
        first[0].contains("first-note"),
        "Alice's first result: {}",
        first[0]
    );
    assert!(
        first[1].contains("ns://memo/1"),
        "Bob's first result: {}",
        first[1]
    );
    assert!(
        !first[1].contains("first-note"),
        "Bob's first result: {}",
        first[1]
    );

    let mut rx = get_global_pubsub().await.subscribe_events();
    // Alice's private write re-runs her subscription only.
    perspective
        .add_link(
            link("ns://memo_note", "literal://string:second-note"),
            LinkStatus::Local,
            None,
            &alice_ctx,
        )
        .await
        .expect("the second Local link");
    perspective
        .check_subscribed_queries_with(
            ChangedPredicates::NoneRecorded,
            HashMap::from([(
                alice.clone(),
                ChangedPredicates::Specific(HashSet::from(["ns://memo_note".to_string()]).into()),
            )]),
        )
        .await;
    let update = next_update_for(&mut rx, &perspective.uuid, &subscriptions[0]).await;
    assert!(
        update.to_string().contains("second-note"),
        "Alice's re-run carries her new note: {update}"
    );

    // A Shared write re-runs both: the sentinel on the channel Bob's updates come on.
    perspective
        .add_link(
            link("ns://memo_title", "literal://string:sentinel-title"),
            LinkStatus::Shared,
            None,
            &alice_ctx,
        )
        .await
        .expect("the Shared write");
    perspective
        .check_subscribed_queries_with(
            ChangedPredicates::Specific(HashSet::from(["ns://memo_title".to_string()]).into()),
            HashMap::new(),
        )
        .await;
    let bobs = next_update_for(&mut rx, &perspective.uuid, &subscriptions[1]).await;
    assert!(bobs.to_string().contains("sentinel-title"), "{bobs}");
    assert!(
        !bobs.to_string().contains("-note"),
        "Bob's first update is the Shared write, with no note of Alice's: {bobs}"
    );
}

/// A class sharing `Task`'s flag predicate (with its own value) and declaring
/// a predicate `Task` does not: `ns://body`.
const NOTE_SDNA: &str = r#"{
  "target_class":"ns://Note",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://type","target":"ns://note"}],
  "properties":[
    {"path":"ns://type","name":"type","has_value":"ns://note","min_count":1,"max_count":1},
    {"path":"ns://body","name":"body","min_count":0,"max_count":1,"resolve_language":"literal","setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://body","target":"value"}]}
  ]
}"#;

/// One subscription over two classes (#1238) re-runs on a write to a predicate
/// only one of them declares, for each of the two. With the trigger set of
/// only one class, the other class's edit would be skipped as disjoint.
#[tokio::test(flavor = "multi_thread")]
async fn union_model_subscription_reruns_on_an_edit_to_either_class() {
    let (mut perspective, _shapes, ctx) =
        setup_perspective_no_llm(&[("Task", TASK_SDNA), ("Note", NOTE_SDNA)]).await;
    let classes =
        crate::perspectives::model_query::QueryClasses::union(vec!["Task".into(), "Note".into()]);
    let (id, _, initial) = perspective
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            classes,
            r#"{"count":true}"#.into(),
            uuid::Uuid::new_v4().to_string(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("union model subscribe");
    assert!(initial.contains("\"totalCount\":0"), "{initial}");

    let mut rx = get_global_pubsub().await.subscribe_events();

    for (class, base, props, changed, expected) in [
        (
            "Task",
            "ad4m://task/union-sub",
            serde_json::json!({ "title": "ship it", "owner": "alice" }),
            "ns://owner",
            "\"__subjectClass\":\"Task\"",
        ),
        (
            "Note",
            "ad4m://note/union-sub",
            serde_json::json!({ "body": "remember" }),
            "ns://body",
            "\"__subjectClass\":\"Note\"",
        ),
    ] {
        perspective
            .create_subject_raw(
                SubjectClassOption {
                    class_name: Some(class.to_string()),
                    query: None,
                },
                base.to_string(),
                Some(props),
                None,
                &ctx,
            )
            .await
            .unwrap_or_else(|e| panic!("create_subject({class}): {e}"));
        // Only a link on the predicate one class declares is reported as
        // written, so the trigger must hold that class's rules.
        let mut writes = subscription_triggers::Writes::new();
        writes.record(base, changed, "literal://string:edited");
        perspective
            .check_subscribed_queries(ChangedPredicates::Specific(writes))
            .await;
        let update = next_update_for(&mut rx, &perspective.uuid, &id)
            .await
            .to_string();
        assert!(
            update.contains(base) && update.contains(expected),
            "a {changed} write must re-run the union subscription, got: {update}"
        );
    }
}

/// A diff whose changed predicates are outside every requested class's trigger
/// set does not re-run a union subscription. The Task is written for real, so
/// the query's result *has* changed: a re-run would push it. Reporting only
/// a link on `ns://unrelated` must therefore produce no push, which an empty
/// ("re-run on every write") trigger set would.
#[tokio::test(flavor = "multi_thread")]
async fn union_model_subscription_ignores_a_write_outside_its_classes() {
    let (mut perspective, _shapes, ctx) =
        setup_perspective_no_llm(&[("Task", TASK_SDNA), ("Note", NOTE_SDNA)]).await;
    let classes =
        crate::perspectives::model_query::QueryClasses::union(vec!["Task".into(), "Note".into()]);
    let (id, _, _) = perspective
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            classes,
            "{}".into(),
            uuid::Uuid::new_v4().to_string(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("union model subscribe");

    let mut rx = get_global_pubsub().await.subscribe_events();

    perspective
        .create_subject_raw(
            SubjectClassOption {
                class_name: Some("Task".to_string()),
                query: None,
            },
            "ad4m://task/unrelated-diff".to_string(),
            Some(serde_json::json!({ "title": "quiet", "owner": "bob" })),
            None,
            &ctx,
        )
        .await
        .expect("create_subject(Task)");
    perspective
        .check_subscribed_queries(ChangedPredicates::Specific({
            let mut writes = subscription_triggers::Writes::new();
            writes.record(
                "ad4m://task/unrelated-diff",
                "ns://unrelated",
                "literal://string:x",
            );
            writes
        }))
        .await;

    let quiet = tokio::time::timeout(
        Duration::from_millis(1500),
        next_update_for(&mut rx, &perspective.uuid, &id),
    )
    .await;
    assert!(
        quiet.is_err(),
        "a write outside both classes' trigger sets must not re-run the subscription"
    );
}

/// The same classes in another order, or named twice, are one union (#1311):
/// each subscriber still gets its own subscription (no sharing), and both
/// answer the same result.
#[tokio::test(flavor = "multi_thread")]
async fn union_model_subscriptions_answer_the_same_regardless_of_class_order() {
    use crate::perspectives::model_query::QueryClasses;
    let (perspective, _shapes, _ctx) =
        setup_perspective_no_llm(&[("Task", TASK_SDNA), ("Note", NOTE_SDNA)]).await;
    let query_json = "{}";
    let (a, _, result_a) = perspective
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            QueryClasses::union(vec!["Task".into(), "Note".into()]),
            query_json.into(),
            uuid::Uuid::new_v4().to_string(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("first union subscribe");
    let (b, _, result_b) = perspective
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            QueryClasses::union(vec!["Note".into(), "Task".into(), "Note".into()]),
            query_json.into(),
            uuid::Uuid::new_v4().to_string(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("second union subscribe");
    assert_ne!(a, b, "each subscriber gets its own subscription");
    assert_eq!(result_a, result_b, "equal unions answer the same");
}

/// A model subscription re-runs one query on every matching write. With a
/// cursor it would re-run the same page forever, so `after` is refused before
/// anything is registered, while `"after": null` reads as no cursor.
#[tokio::test(flavor = "multi_thread")]
async fn a_model_subscription_refuses_a_cursor() {
    let (perspective, _shapes, _ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
    for query_json in [
        r#"{"limit":5,"after":""}"#,
        r#"{"limit":5,"after":"c1"}"#,
        r#"{"after":""}"#,
    ] {
        let err = perspective
            .model_subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                "Task".into(),
                query_json.into(),
                uuid::Uuid::new_v4().to_string(),
                "c".into(),
                None,
                None,
            )
            .await
            .expect_err(query_json);
        assert_eq!(err.to_string(), MODEL_SUBSCRIPTION_CURSOR_UNSUPPORTED);
    }
    assert!(
        perspective.subscribed_queries.lock().await.is_empty(),
        "a refused subscription registers nothing"
    );
    perspective
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            "Task".into(),
            r#"{"limit":5,"after":null}"#.into(),
            uuid::Uuid::new_v4().to_string(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("a null cursor is no cursor");
}

/// A client that gives up on a slow subscribe and tries again leaves the earlier
/// subscriptions behind when the executor finished them anyway (staging, 2026-11-10: one
/// socket held 62 copies of one mention query over 76k links). Copies of one query keep
/// their own ids, revisions and updates, but a re-check pass evaluates the query once
/// for all of them, not once per copy.
#[tokio::test(flavor = "multi_thread")]
async fn identical_subscriptions_share_one_evaluation_per_pass() {
    let (mut perspective, _shapes, ctx) = setup_perspective_no_llm(&[("Task", TASK_SDNA)]).await;
    let query_json = r#"{"where":{"owner":"alice"}}"#;
    let other_json = r#"{"where":{"owner":"bob"}}"#;

    let mut copies = vec![];
    for connection in ["c", "c", "c", "d"] {
        let (id, _, _) = perspective
            .model_subscribe_and_query(
                &crate::perspectives::sparql_store::EvalStop::none(),
                "Task".into(),
                query_json.into(),
                uuid::Uuid::new_v4().to_string(),
                connection.into(),
                None,
                None,
            )
            .await
            .expect("model subscribe");
        copies.push((id, connection));
    }
    let (other, _, _) = perspective
        .model_subscribe_and_query(
            &crate::perspectives::sparql_store::EvalStop::none(),
            "Task".into(),
            other_json.into(),
            uuid::Uuid::new_v4().to_string(),
            "c".into(),
            None,
            None,
        )
        .await
        .expect("model subscribe to another query");
    let ids: HashSet<&String> = copies.iter().map(|(id, _)| id).collect();
    assert_eq!(
        ids.len(),
        4,
        "each subscribe still gets its own subscription"
    );

    let mut rx = get_global_pubsub().await.subscribe_events();
    perspective
        .create_subject_raw(
            SubjectClassOption {
                class_name: Some("Task".to_string()),
                query: None,
            },
            "ad4m://task/shared".to_string(),
            Some(serde_json::json!({ "title": "once", "owner": "alice" })),
            None,
            &ctx,
        )
        .await
        .expect("create_subject(Task)");

    let before = subscriptions::evaluations::count(&perspective.uuid);
    perspective
        .check_subscribed_queries(ChangedPredicates::CheckAll)
        .await;
    assert_eq!(
        subscriptions::evaluations::count(&perspective.uuid) - before,
        2,
        "one evaluation for the four copies, one for the other query"
    );

    // Updates for all copies come in any order: collect them by id.
    let mut got: HashMap<String, Arc<Event>> = HashMap::new();
    tokio::time::timeout(Duration::from_secs(10), async {
        while got.len() < copies.len() {
            let event = match rx.recv().await {
                Ok(event) => event,
                Err(broadcast::error::RecvError::Lagged(_)) => continue,
                Err(e) => panic!("pubsub receiver closed: {e}"),
            };
            if event.topic != Topic::PerspectiveQuerySubscription
                || event.payload["perspectiveUuid"] != perspective.uuid
            {
                continue;
            }
            if let Some(id) = event.payload["subscriptionId"].as_str() {
                got.insert(id.to_string(), event.clone());
            }
        }
    })
    .await
    .unwrap_or_else(|_| panic!("updates for {:?} only", got.keys()));
    for (id, connection) in &copies {
        let event = &got[id];
        assert!(
            event.payload.to_string().contains("ad4m://task/shared"),
            "every copy gets the new Task, got: {}",
            event.payload
        );
        assert_eq!(event.payload["revision"], 1);
        assert_eq!(event.connection.as_deref(), Some(*connection));
    }
    assert!(is_registered(&perspective, &other).await);
}
