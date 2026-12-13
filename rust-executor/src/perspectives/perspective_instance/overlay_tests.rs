//! Per-owner overlay behavior over real base and overlay stores.

use super::*;
use crate::agent::signatures::TestSigner;
use crate::events::Audience;
use crate::perspectives::sparql_store::{reifier_of, EvalStop};
use crate::pubsub::get_global_pubsub;

const ALICE: &str = "did:test:overlay-alice";
const BOB: &str = "did:test:overlay-bob";
const MESSAGE_SDNA: &str = r#"{
  "target_class": "overlay-test://Message",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"rdf://type","target":"overlay-test://Message"}
  ],
  "properties": [
    {"path":"overlay-test://title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"overlay-test://title","target":"value"}]}
  ]
}"#;

const GETTER_MESSAGE_SDNA: &str = r#"{
  "target_class": "overlay-test://GetterMessage",
  "properties": [
    {"path":"overlay-test://title","name":"computedTitle","datatype":"xsd:string",
     "getter":"SELECT ?value WHERE { <Base> <overlay-test://title> ?value }"}
  ]
}"#;

async fn empty_perspective() -> PerspectiveInstance {
    let (perspective, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    perspective
        .persisted
        .update(|handle| {
            handle.owners = Some(vec![ALICE.to_string(), BOB.to_string()]);
        })
        .await;
    perspective
}

async fn perspective() -> PerspectiveInstance {
    let mut perspective = empty_perspective().await;
    perspective
        .register_shape_json(MESSAGE_SDNA, &AgentContext::main_agent())
        .await
        .unwrap();
    perspective
}

fn signed(
    signer: &crate::agent::signatures::TestSigner,
    source: &str,
    predicate: &str,
    target: &str,
    status: LinkStatus,
) -> LinkExpression {
    let mut link = LinkExpression::from(signer.sign(Link {
        source: source.to_string(),
        predicate: Some(predicate.to_string()),
        target: target.to_string(),
    }));
    link.status = Some(status);
    link
}

fn additions(links: Vec<LinkExpression>) -> PerspectiveDiff {
    PerspectiveDiff::from_additions(links)
}

fn decorated(link: &LinkExpression) -> DecoratedLinkExpression {
    DecoratedLinkExpression::from((link.clone(), link.status.clone().expect("test link status")))
}

async fn type_base(p: &PerspectiveInstance, signer: &crate::agent::signatures::TestSigner) {
    p.sparql_store
        .add_link(&signed(
            signer,
            "overlay-test://message/1",
            "rdf://type",
            "overlay-test://Message",
            LinkStatus::Shared,
        ))
        .unwrap();
}

async fn titles(p: &PerspectiveInstance, signer: &crate::agent::signatures::TestSigner) {
    for (owner, title) in [
        (ALICE, "literal://string:Alice"),
        (BOB, "literal://string:Bob"),
    ] {
        p.apply_overlay_diff(
            owner,
            additions(vec![signed(
                signer,
                "overlay-test://message/1",
                "overlay-test://title",
                title,
                LinkStatus::Local,
            )]),
            false,
        )
        .await
        .unwrap();
    }
}

const JOIN: &str = r#"SELECT ?title WHERE {
    ?message <rdf://type> <overlay-test://Message> .
    ?message <overlay-test://title> ?title .
}"#;

#[tokio::test]
async fn owner_overlays_join_and_isolate_every_caller_read_path() {
    let mut p = perspective().await;
    p.register_shape_json(GETTER_MESSAGE_SDNA, &AgentContext::main_agent())
        .await
        .unwrap();
    let signer = TestSigner::generate();
    type_base(&p, &signer).await;
    let base_links = p.get_links(&LinkQuery::default()).await.unwrap().len();
    let base_added = p
        .metrics
        .links_added
        .load(std::sync::atomic::Ordering::Relaxed);
    let base_removed = p
        .metrics
        .links_removed
        .load(std::sync::atomic::Ordering::Relaxed);
    titles(&p, &signer).await;
    assert_eq!(p.overlay_link_write_totals(), (2, 0));

    let alice = p.scoped_view(Some(ALICE));
    let bob = p.scoped_view(Some(BOB));
    let alice_sparql = alice.sparql_query_stopped(&EvalStop::none(), JOIN).unwrap();
    let bob_sparql = bob.sparql_query_stopped(&EvalStop::none(), JOIN).unwrap();
    assert!(alice_sparql.contains("Alice") && !alice_sparql.contains("Bob"));
    assert!(bob_sparql.contains("Bob") && !bob_sparql.contains("Alice"));
    assert!(
        p.sparql_query_stopped(&EvalStop::none(), JOIN)
            .unwrap()
            .contains("[]"),
        "the unscoped base cannot satisfy the cross-store join"
    );

    let query = r#"{"includeUnverified": true}"#;
    let alice_model = alice.model_query("Message", query).await.unwrap();
    let bob_model = bob.model_query("Message", query).await.unwrap();
    assert!(alice_model.contains("Alice") && !alice_model.contains("Bob"));
    assert!(bob_model.contains("Bob") && !bob_model.contains("Alice"));

    for (view, private, other) in [(&alice, "Alice", "Bob"), (&bob, "Bob", "Alice")] {
        let links = view.get_links(&LinkQuery::default()).await.unwrap();
        assert_eq!(
            links.len(),
            base_links + 1,
            "base={base_links}, links={links:#?}"
        );
        assert!(links.iter().any(|link| link.data.target.contains(private)));
        assert!(!links.iter().any(|link| link.data.target.contains(other)));
        let first = view
            .get_links_shown(&LinkQuery {
                limit: Some(1),
                ..Default::default()
            })
            .await
            .unwrap();
        assert_eq!(first.len(), 1, "top-N reads over both stores");
        let classes = view
            .subject_classes_of(&["overlay-test://message/1".to_string()])
            .unwrap();
        assert!(classes["overlay-test://message/1"].contains(&"Message".to_string()));
        let getters = view
            .evaluate_getters_stopped(
                &EvalStop::none(),
                "GetterMessage",
                &["overlay-test://message/1".to_string()],
                None,
            )
            .unwrap();
        assert!(
            getters.contains(private) && !getters.contains(other),
            "computed getter scope for {private}: {getters}"
        );
        assert_eq!(
            view.sparql_store
                .link_counts(&EvalStop::none())
                .await
                .unwrap(),
            (base_links as u64 + 1, base_links as u64)
        );
        let status = view.status(&EvalStop::none()).await.unwrap();
        assert_eq!(status.store.links_added, base_added + 1, "{private}");
        assert_eq!(status.store.links_removed, base_removed, "{private}");
        assert!(status.last_activity_at.is_some(), "{private}");
    }

    // An overlay never becomes another registered perspective. Executor-wide
    // write metrics aggregate both independent stores by the one base UUID.
    crate::perspectives::register_perspective(p.uuid.clone(), p.clone());
    let metrics = crate::metrics::snapshot().await;
    let row = metrics
        .perspectives
        .iter()
        .find(|row| row.uuid == p.uuid)
        .unwrap();
    assert_eq!(row.links_added, base_added + 2);
    assert_eq!(row.links_removed, base_removed);
    assert_eq!(
        crate::perspectives::all_perspectives()
            .iter()
            .filter(|candidate| candidate.uuid == p.uuid)
            .count(),
        1
    );
    crate::perspectives::unregister_perspective(&p.uuid);
}

async fn recheck_overlay_writes(p: &PerspectiveInstance) {
    let _revision = p.overlay_revision_lock.lock().await;
    let changes = std::mem::take(&mut *p.overlay_changed_predicates.lock().await);
    p.check_subscription_changes(ChangedPredicates::NoneRecorded, changes)
        .await;
}

async fn recheck_base_write(p: &PerspectiveInstance, link: LinkExpression) {
    let (completion, done) = tokio::sync::oneshot::channel();
    p.record_write(
        DecoratedPerspectiveDiff::from_additions(vec![decorated(&link)]),
        Some(completion),
    );
    done.await.unwrap();
    let _revision = p.overlay_revision_lock.lock().await;
    let base = std::mem::replace(
        &mut *p.changed_predicates.lock().await,
        ChangedPredicates::NoneRecorded,
    );
    let overlays = std::mem::take(&mut *p.overlay_changed_predicates.lock().await);
    p.check_subscription_changes(base, overlays).await;
}

#[tokio::test]
async fn overlay_changes_reach_only_their_owner_and_base_changes_reach_both() {
    let p = perspective().await;
    let signer = TestSigner::generate();
    type_base(&p, &signer).await;
    const WATCH: &str = "SELECT ?source ?target WHERE { ?source <overlay-test://title> ?target }";
    let mut subscriptions = Vec::new();
    for (owner, id, connection) in [(ALICE, "watch-a", "conn-a"), (BOB, "watch-b", "conn-b")] {
        let (_, revision, _) = p
            .scoped_view(Some(owner))
            .subscribe_and_query(
                &EvalStop::none(),
                WATCH.to_string(),
                id.to_string(),
                connection.to_string(),
                Some(owner.to_string()),
            )
            .await
            .unwrap();
        assert_eq!(revision, 0);
        subscriptions.push((owner, id, connection));
    }
    let mut events = get_global_pubsub().await.subscribe_events();

    let private = signed(
        &signer,
        "overlay-test://message/1",
        "overlay-test://title",
        "literal://string:Alice-private",
        LinkStatus::Local,
    );
    p.apply_overlay_diff(ALICE, additions(vec![private]), false)
        .await
        .unwrap();
    let event = loop {
        let event = events.recv().await.unwrap();
        if event.topic == Topic::LinkAdded {
            break event;
        }
    };
    assert_eq!(event.audience, Audience::Dids(vec![ALICE.to_string()]));
    recheck_overlay_writes(&p).await;

    let queries = p.subscribed_queries.lock().await;
    assert_eq!(queries["watch-a"].revision, 1);
    assert!(queries["watch-a"].last_result.contains("Alice-private"));
    assert_eq!(queries["watch-b"].revision, 0);
    assert!(!queries["watch-b"].last_result.contains("Alice-private"));
    drop(queries);

    // The same pubsub channel carries the base sentinel next. Once both
    // subscriptions have consumed it, its ordered position proves neither
    // owner could have received the other's earlier private write.
    let sentinel = signed(
        &signer,
        "overlay-test://message/1",
        "overlay-test://title",
        "literal://string:Shared-sentinel",
        LinkStatus::Shared,
    );
    p.sparql_store.add_link(&sentinel).unwrap();
    recheck_base_write(&p, sentinel).await;
    let queries = p.subscribed_queries.lock().await;
    assert_eq!(queries["watch-a"].revision, 2);
    assert_eq!(queries["watch-b"].revision, 1);
    assert!(queries["watch-a"].last_result.contains("Alice-private"));
    assert!(queries["watch-a"].last_result.contains("Shared-sentinel"));
    assert!(queries["watch-b"].last_result.contains("Shared-sentinel"));
    assert!(!queries["watch-b"].last_result.contains("Alice-private"));
    drop(queries);

    let bob_private = signed(
        &signer,
        "overlay-test://message/1",
        "overlay-test://title",
        "literal://string:Bob-private",
        LinkStatus::Local,
    );
    p.apply_overlay_diff(BOB, additions(vec![bob_private]), false)
        .await
        .unwrap();
    recheck_overlay_writes(&p).await;
    let queries = p.subscribed_queries.lock().await;
    assert_eq!(queries["watch-a"].revision, 2);
    assert!(!queries["watch-a"].last_result.contains("Bob-private"));
    assert_eq!(queries["watch-b"].revision, 2);
    assert!(queries["watch-b"].last_result.contains("Bob-private"));
    assert!(!queries["watch-b"].last_result.contains("Alice-private"));
    drop(queries);

    for (_, id, connection) in subscriptions {
        p.dispose_query_subscription(id, connection).await;
    }
}

#[tokio::test]
async fn model_subscriptions_join_only_the_subscribers_overlay() {
    let p = perspective().await;
    let signer = TestSigner::generate();
    type_base(&p, &signer).await;
    for (owner, id, connection) in [(ALICE, "model-a", "model-ca"), (BOB, "model-b", "model-cb")] {
        let (_, revision, _) = p
            .scoped_view(Some(owner))
            .model_subscribe_and_query(
                &EvalStop::none(),
                "Message".into(),
                r#"{"includeUnverified": true}"#.into(),
                id.to_string(),
                connection.to_string(),
                Some(owner.to_string()),
            )
            .await
            .unwrap();
        assert_eq!(revision, 0);
    }
    titles(&p, &signer).await;
    recheck_overlay_writes(&p).await;
    let queries = p.subscribed_queries.lock().await;
    assert!(queries["model-a"].last_result.contains("Alice"));
    assert!(!queries["model-a"].last_result.contains("Bob"));
    assert!(queries["model-b"].last_result.contains("Bob"));
    assert!(!queries["model-b"].last_result.contains("Alice"));
    drop(queries);
    for (id, connection) in [("model-a", "model-ca"), ("model-b", "model-cb")] {
        p.dispose_query_subscription(id, connection).await;
    }
}

#[tokio::test]
async fn abstract_subscriptions_refresh_from_their_subscribers_overlay() {
    const TEXT: &str = r#"{
      "target_class":"abstract-test://TextContent",
      "abstract":true,
      "properties":[{"path":"abstract-test://text","name":"text","max_count":1}]
    }"#;
    const CHAT: &str = r#"{
      "target_class":"abstract-test://Chat",
      "constructor_actions":[{"action":"addLink","source":"this","predicate":"abstract-test://kind","target":"abstract-test://chat"}],
      "properties":[
        {"path":"abstract-test://kind","name":"kind","has_value":"abstract-test://chat","min_count":1,"max_count":1},
        {"path":"abstract-test://message","name":"text","max_count":1}
      ]
    }"#;
    const MESSAGE: &str = r#"{
      "target_class":"abstract-test://PrivateMessage",
      "constructor_actions":[{"action":"addLink","source":"this","predicate":"abstract-test://entryType","target":"abstract-test://privateMessage"}],
      "properties":[
        {"path":"abstract-test://entryType","name":"type","has_value":"abstract-test://privateMessage","min_count":1,"max_count":1},
        {"path":"abstract-test://body","name":"body","max_count":1,"alias":{"TextContent":"text"}}
      ]
    }"#;
    let mut p = empty_perspective().await;
    for shape in [TEXT, CHAT] {
        p.register_shape_json(shape, &AgentContext::main_agent())
            .await
            .unwrap();
    }
    for (owner, id, connection) in [
        (ALICE, "abstract-a", "abstract-ca"),
        (BOB, "abstract-b", "abstract-cb"),
    ] {
        p.scoped_view(Some(owner))
            .model_subscribe_and_query(
                &EvalStop::none(),
                "TextContent".into(),
                r#"{"includeUnverified":true}"#.into(),
                id.into(),
                connection.into(),
                Some(owner.into()),
            )
            .await
            .unwrap();
    }

    let signer = TestSigner::generate();
    let original_shape =
        crate::perspectives::shacl_parser::parse_shacl_to_links(MESSAGE, "PrivateMessage")
            .unwrap()
            .into_iter()
            .map(|link| {
                let mut link = LinkExpression::from(signer.sign(link));
                link.status = Some(LinkStatus::Local);
                link
            })
            .collect::<Vec<_>>();
    let mut private = original_shape.clone();
    for (predicate, target) in [
        (
            "abstract-test://entryType",
            "abstract-test://privateMessage",
        ),
        ("abstract-test://body", "literal://string:Early-private"),
    ] {
        private.push(signed(
            &signer,
            "abstract-test://record/early",
            predicate,
            target,
            LinkStatus::Local,
        ));
    }
    p.apply_overlay_diff(ALICE, additions(private), false)
        .await
        .unwrap();
    recheck_overlay_writes(&p).await;
    {
        let queries = p.subscribed_queries.lock().await;
        assert!(queries["abstract-a"].last_result.contains("Early-private"));
        assert!(!queries["abstract-b"].last_result.contains("Early-private"));
    }

    for (predicate, target) in [
        (
            "abstract-test://entryType",
            "abstract-test://privateMessage",
        ),
        ("abstract-test://body", "literal://string:Late-private"),
    ] {
        let late = signed(
            &signer,
            "abstract-test://record/late",
            predicate,
            target,
            LinkStatus::Local,
        );
        p.apply_overlay_diff(ALICE, additions(vec![late]), false)
            .await
            .unwrap();
    }
    recheck_overlay_writes(&p).await;
    let queries = p.subscribed_queries.lock().await;
    assert!(queries["abstract-a"].last_result.contains("Late-private"));
    assert!(!queries["abstract-a"].last_result.contains("Bob"));
    assert!(!queries["abstract-b"].last_result.contains("Late-private"));
    drop(queries);

    // A later shape revision must not compare equal to the generation of the
    // first scoped refresh. Move the alias, then use only the new predicate.
    let moved = MESSAGE
        .replace("abstract-test://body", "abstract-test://content")
        .replace("\"name\":\"body\"", "\"name\":\"content\"");
    let shape_links = |sdna: &str| {
        crate::perspectives::shacl_parser::parse_shacl_to_links(sdna, "PrivateMessage")
            .unwrap()
            .into_iter()
            .map(|link| {
                let mut link = LinkExpression::from(signer.sign(link));
                link.status = Some(LinkStatus::Local);
                link
            })
            .collect::<Vec<_>>()
    };
    p.apply_overlay_diff(
        ALICE,
        PerspectiveDiff {
            additions: shape_links(&moved),
            removals: original_shape,
        },
        false,
    )
    .await
    .unwrap();
    recheck_overlay_writes(&p).await;
    let latest = vec![
        signed(
            &signer,
            "abstract-test://record/latest",
            "abstract-test://entryType",
            "abstract-test://privateMessage",
            LinkStatus::Local,
        ),
        signed(
            &signer,
            "abstract-test://record/latest",
            "abstract-test://content",
            "literal://string:Moved-private",
            LinkStatus::Local,
        ),
    ];
    p.apply_overlay_diff(ALICE, additions(latest), false)
        .await
        .unwrap();
    recheck_overlay_writes(&p).await;
    let scoped = p.scoped_view(Some(ALICE));
    let generation = scoped.shapes_generation();
    let direct = scoped
        .model_query("TextContent", r#"{"includeUnverified":true}"#)
        .await
        .unwrap();
    assert!(direct.contains("Moved-private"), "{direct}");
    {
        let queries = p.subscribed_queries.lock().await;
        let abstract_read = queries["abstract-a"]
            .model_query_params
            .as_ref()
            .unwrap()
            .abstract_read;
        assert_eq!(abstract_read, Some(generation));
        assert!(queries["abstract-a"].last_result.contains("Moved-private"));
        assert!(!queries["abstract-b"].last_result.contains("Moved-private"));
    }

    for (id, connection) in [("abstract-a", "abstract-ca"), ("abstract-b", "abstract-cb")] {
        p.dispose_query_subscription(id, connection).await;
    }
}

#[tokio::test]
async fn main_agent_overlay_writes_wake_none_scoped_subscriptions() {
    let p = perspective().await;
    let main = did_for_context(&AgentContext::main_agent()).unwrap();
    p.persisted
        .update(|handle| {
            handle
                .owners
                .get_or_insert_with(Vec::new)
                .push(main.clone());
        })
        .await;
    const WATCH: &str = "SELECT ?source ?target WHERE { ?source <overlay-test://title> ?target }";
    let (_, revision, _) = p
        .scoped_view(None)
        .subscribe_and_query(
            &EvalStop::none(),
            WATCH.to_string(),
            "watch-main".into(),
            "conn-main".into(),
            None,
        )
        .await
        .unwrap();
    assert_eq!(revision, 0);

    let signer = TestSigner::generate();
    p.apply_overlay_diff(
        &main,
        additions(vec![signed(
            &signer,
            "overlay-test://message/1",
            "overlay-test://title",
            "literal://string:Main-private",
            LinkStatus::Local,
        )]),
        false,
    )
    .await
    .unwrap();
    recheck_overlay_writes(&p).await;

    let queries = p.subscribed_queries.lock().await;
    assert_eq!(queries["watch-main"].revision, 1);
    assert!(queries["watch-main"].last_result.contains("Main-private"));
    drop(queries);
    p.dispose_query_subscription("watch-main", "conn-main")
        .await;
}

#[tokio::test]
async fn rekey_moves_an_overlay_and_its_pending_subscription_changes() {
    const NEW: &str = "did:test:overlay-new-main";
    const WATCH: &str = "SELECT ?source ?target WHERE { ?source <overlay-test://title> ?target }";
    let p = empty_perspective().await;
    crate::perspectives::register_perspective(p.uuid.clone(), p.clone());
    let mut events = get_global_pubsub().await.subscribe_events();
    p.scoped_view(Some(ALICE))
        .subscribe_and_query(
            &EvalStop::none(),
            WATCH.into(),
            "watch-rekey".into(),
            "conn-rekey".into(),
            Some(ALICE.into()),
        )
        .await
        .unwrap();
    let signer = TestSigner::generate();
    let private = signed(
        &signer,
        "overlay-test://message/1",
        "overlay-test://title",
        "literal://string:Before-rekey",
        LinkStatus::Local,
    );
    p.apply_overlay_diff(ALICE, additions(vec![private]), false)
        .await
        .unwrap();
    let revision = p.lock_overlay_revision().await;
    p.move_overlay_owner_locked(ALICE, NEW).await.unwrap();
    crate::perspectives::update_perspective_with_revision_locked(&p.uuid, |handle| {
        handle.owners = Some(vec![NEW.to_string(), BOB.to_string()]);
    })
    .await
    .unwrap();
    drop(revision);

    assert!(!p.has_overlay(ALICE));
    assert!(p.has_overlay(NEW));
    assert!(
        p.ensure_overlay(ALICE).is_err(),
        "the retired DID is rejected even before its handle owner changes"
    );
    let pending = p.overlay_changed_predicates.lock().await;
    assert!(!pending.contains_key(ALICE));
    assert!(pending.contains_key(NEW));
    drop(pending);
    let links = p
        .scoped_view(Some(NEW))
        .get_links(&LinkQuery::default())
        .await
        .unwrap();
    assert!(links
        .iter()
        .any(|link| link.data.target.contains("Before-rekey")));
    recheck_overlay_writes(&p).await;
    let queries = p.subscribed_queries.lock().await;
    assert_eq!(queries["watch-rekey"].subscriber.as_deref(), Some(NEW));
    assert!(queries["watch-rekey"].last_result.contains("Before-rekey"));
    drop(queries);
    let delivered = tokio::time::timeout(Duration::from_secs(5), async {
        loop {
            let event = events.recv().await.unwrap();
            if event.topic == Topic::PerspectiveQuerySubscription
                && event.payload["subscriptionId"] == "watch-rekey"
            {
                break event;
            }
        }
    })
    .await
    .expect("the new-owner live query event is delivered");
    assert_eq!(delivered.audience, Audience::Dids(vec![NEW.to_string()]));
    p.dispose_query_subscription("watch-rekey", "conn-rekey")
        .await;
    crate::perspectives::unregister_perspective(&p.uuid);
}

#[tokio::test]
async fn notification_triggers_read_only_their_owners_overlay() {
    let p = perspective().await;
    let signer = TestSigner::generate();
    type_base(&p, &signer).await;
    titles(&p, &signer).await;
    for owner in [ALICE, BOB] {
        crate::db_backend::db_backend()
            .add_notification(
                crate::types::NotificationInput {
                    description: "owner overlay".into(),
                    app_name: "overlay-test".into(),
                    app_url: "http://overlay.test".into(),
                    app_icon_path: "".into(),
                    trigger: JOIN.into(),
                    perspective_ids: vec![p.uuid.clone()],
                    webhook_url: "http://overlay.test/hook".into(),
                    webhook_auth: "not-used".into(),
                },
                owner,
                true,
            )
            .unwrap();
    }
    let matches = p.calc_notification_trigger_matches().await.unwrap();
    assert_eq!(matches.len(), 2);
    for (notification, rows) in matches {
        let row = serde_json::to_string(&rows).unwrap();
        match notification.owner_did.as_str() {
            ALICE => {
                assert!(row.contains("Alice") && !row.contains("Bob"), "{row}");
            }
            BOB => {
                assert!(row.contains("Bob") && !row.contains("Alice"), "{row}");
            }
            other => panic!("unexpected notification owner {other}"),
        }
    }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn a_stale_owner_update_cannot_delete_a_readded_overlay() {
    let p = empty_perspective().await;
    crate::perspectives::register_perspective(p.uuid.clone(), p.clone());
    p.ensure_overlay(ALICE).unwrap();

    let barrier = std::sync::Arc::new(std::sync::Barrier::new(2));
    let hook_barrier = barrier.clone();
    let (reached_tx, reached_rx) = tokio::sync::oneshot::channel();
    let reached = std::sync::Mutex::new(Some(reached_tx));
    let hook: crate::perspectives::RoutingCacheWriteHook = std::sync::Arc::new(move || {
        if let Some(reached) = reached.lock().unwrap().take() {
            reached.send(()).unwrap();
        }
        hook_barrier.wait();
    });
    let removing = p.clone();
    let remove = tokio::spawn(crate::perspectives::AFTER_OVERLAY_RECONCILE.scope(
        hook,
        async move {
            crate::perspectives::update_perspective_with(&removing.uuid, |handle| {
                handle.owners = Some(vec![BOB.to_string()]);
            })
            .await
            .unwrap();
        },
    ));
    reached_rx.await.unwrap();

    let fenced = p.persist_lock.try_lock().is_err();
    let removed = !p.has_overlay(ALICE);
    let readding = p.clone();
    let (started_tx, started_rx) = tokio::sync::oneshot::channel();
    let readd = tokio::spawn(async move {
        started_tx.send(()).unwrap();
        crate::perspectives::update_perspective_with(&readding.uuid, |handle| {
            handle.owners = Some(vec![ALICE.to_string(), BOB.to_string()]);
        })
        .await
        .unwrap();
        readding.ensure_overlay(ALICE).unwrap();
    });
    started_rx.await.unwrap();
    // The hook and this wait are the two barrier parties. In the serialized
    // order, reconciliation finishes before the re-add can enter the writer.
    barrier.wait();
    assert!(fenced && removed);
    remove.await.unwrap();
    readd.await.unwrap();

    assert!(p.has_overlay(ALICE));
    crate::perspectives::unregister_perspective(&p.uuid);
}

#[cfg(target_os = "linux")]
#[tokio::test]
async fn overlays_reopen_leave_with_their_owner_and_die_with_the_base() {
    let data = super::overlays::TestDataPath::new();
    let directory = data.path();
    let p = perspective().await;
    let signer = TestSigner::generate();
    type_base(&p, &signer).await;
    titles(&p, &signer).await;
    let handle = p.persisted.snapshot();
    drop(p);
    // record_write already spawned a clone which can finish only when this
    // task yields. Reopening must wait for the real shutdown evidence: every
    // descriptor of base and overlays has closed, not merely for drop(p).
    tokio::time::timeout(Duration::from_secs(10), async {
        loop {
            let open = std::fs::read_dir("/proc/self/fd")
                .unwrap()
                .flatten()
                .filter_map(|entry| std::fs::read_link(entry.path()).ok())
                .any(|target| target.to_string_lossy().contains(&handle.uuid));
            if !open {
                break;
            }
            crate::rt::time::sleep(Duration::from_millis(1)).await;
        }
    })
    .await
    .expect("base and overlay stores close before reopening");
    assert!(crate::perspectives::get_perspective(&handle.uuid).is_none());

    let reopened = PerspectiveInstance::new(handle.clone(), None);
    let alice_join = reopened
        .scoped_view(Some(ALICE))
        .sparql_query_stopped(&EvalStop::none(), JOIN)
        .unwrap();
    assert!(alice_join.contains("Alice"), "{alice_join}");
    assert!(reopened
        .scoped_view(Some(BOB))
        .sparql_query_stopped(&EvalStop::none(), JOIN)
        .unwrap()
        .contains("Bob"));
    crate::perspectives::register_perspective(handle.uuid.clone(), reopened.clone());

    crate::perspectives::update_perspective_with(&handle.uuid, |handle| {
        handle.owners = Some(vec![ALICE.to_string()]);
    })
    .await
    .unwrap();
    assert!(reopened.has_overlay(ALICE));
    assert!(!reopened.has_overlay(BOB));
    assert!(reopened.ensure_overlay(BOB).is_err());
    assert!(!reopened.has_overlay(BOB));
    let records = crate::db_backend::db_backend()
        .get_perspective_overlays(&handle.uuid)
        .unwrap();
    assert_eq!(records.len(), 1);
    assert_eq!(records[0].owner_did, ALICE);

    crate::perspectives::remove_perspective(&handle.uuid).await;
    assert!(crate::db_backend::db_backend()
        .get_perspective_overlays(&handle.uuid)
        .unwrap()
        .is_empty());
    assert!(!directory.join("perspectives").join(&handle.uuid).exists());
}

#[tokio::test]
async fn duplicate_links_use_overlay_status_once_and_cursor_pages_do_not_shorten() {
    let p = empty_perspective().await;
    let signer = TestSigner::generate();
    let duplicate = signed(
        &signer,
        "overlay-test://duplicate",
        "overlay-test://title",
        "literal://string:same",
        LinkStatus::Shared,
    );
    p.sparql_store.add_link(&duplicate).unwrap();
    let mut local = duplicate.clone();
    local.status = Some(LinkStatus::Local);
    p.apply_overlay_diff(ALICE, additions(vec![local]), false)
        .await
        .unwrap();

    let alice = p.scoped_view(Some(ALICE));
    let bob = p.scoped_view(Some(BOB));
    let in_alice = alice.sparql_store.get_all_links(&EvalStop::none()).unwrap();
    let in_bob = bob.sparql_store.get_all_links(&EvalStop::none()).unwrap();
    assert_eq!(in_alice.len(), 1);
    assert_eq!(in_alice[0].status, Some(LinkStatus::Local));
    assert_eq!(in_bob.len(), 1);
    assert_eq!(in_bob[0].status, Some(LinkStatus::Shared));
    assert_eq!(
        alice
            .sparql_store
            .get_links_by_source(&EvalStop::none(), "overlay-test://duplicate")
            .unwrap()
            .len(),
        1
    );
    assert_eq!(
        alice
            .sparql_store
            .link_counts(&EvalStop::none())
            .await
            .unwrap(),
        (1, 0)
    );
    assert_eq!(
        bob.sparql_store
            .link_counts(&EvalStop::none())
            .await
            .unwrap(),
        (1, 1)
    );
    assert_eq!(
        alice.sparql_store.quad_count(),
        bob.sparql_store.quad_count()
    );

    let status = r#"SELECT ?reifier ?status WHERE {
        ?reifier <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies>
            <<( <overlay-test://duplicate> <overlay-test://title> ?target )>> .
        FILTER(STR(?target) = "literal://string:same")
        ?reifier <ad4m://ontology/status> ?status .
    }"#;
    let alice_status = alice
        .sparql_query_stopped(&EvalStop::none(), status)
        .unwrap();
    let status_rows: Vec<serde_json::Value> = serde_json::from_str(&alice_status).unwrap();
    assert_eq!(status_rows.len(), 1, "{alice_status}");
    assert_eq!(status_rows[0]["status"], "Local", "{alice_status}");
    assert!(
        status_rows[0]["reifier"]
            .as_str()
            .is_some_and(|reifier| reifier.starts_with("link-overlay:")),
        "{alice_status}"
    );

    let first = alice
        .sparql_store
        .links_by_authors(&[duplicate.author.clone()], None, 1)
        .unwrap();
    assert_eq!(first.len(), 1);
    assert_eq!(first[0].status, Some(LinkStatus::Local));
    let after = reifier_of(&first[0]);
    let second = alice
        .sparql_store
        .links_by_authors(&[duplicate.author.clone()], Some(&after), 1)
        .unwrap();
    assert!(second.is_empty());
    assert_eq!(
        alice
            .sparql_store
            .neighbours("overlay-test://duplicate", None, 10)
            .unwrap(),
        bob.sparql_store
            .neighbours("overlay-test://duplicate", None, 10)
            .unwrap()
    );
}

#[tokio::test]
async fn metadata_import_restarts_without_checkpoint_records() {
    use crate::db::Ad4mDb;
    let _data = super::overlays::TestDataPath::new();
    let handle = empty_perspective().await.persisted.snapshot();
    let source = Ad4mDb::new(":memory:").unwrap();
    source.add_perspective(&handle).unwrap();
    source
        .put_perspective_overlay(&crate::db::PerspectiveOverlay {
            perspective_uuid: handle.uuid.clone(),
            owner_did: ALICE.into(),
        })
        .unwrap();
    let mut json = source.export_all_to_json().unwrap();
    assert!(json.get("perspective_overlays").is_none());
    json["perspective_overlays"] =
        serde_json::json!([{"perspective_uuid":handle.uuid,"owner_did":ALICE}]);
    let fresh = super::overlays::TestDataPath::new();
    let path = fresh.path().join("db.sqlite");
    let path = path.to_str().unwrap();
    Ad4mDb::new(path)
        .unwrap()
        .import_from_json(json, None)
        .unwrap();
    Ad4mDb::init_global_instance(path).unwrap();
    let restored = Ad4mDb::global_instance()
        .lock()
        .unwrap()
        .as_ref()
        .unwrap()
        ._get_perspective(&handle.uuid)
        .unwrap()
        .unwrap();
    assert!(!PerspectiveInstance::new(restored, None).has_overlay(ALICE));
    Ad4mDb::init_global_instance(":memory:").unwrap();
}

#[tokio::test]
async fn repeated_small_overlay_pages() {
    let p = empty_perspective().await;
    let overlay = p.ensure_overlay(ALICE).unwrap();
    let signer = TestSigner::generate();
    let mut author = String::new();
    for i in 0..100 {
        let l = signed(
            &signer,
            &format!("overlay-test://item/{i}"),
            "overlay-test://title",
            "literal://string:test",
            LinkStatus::Shared,
        );
        author = l.author.clone();
        if i % 2 == 0 {
            overlay.add_link(&l).unwrap();
        } else {
            p.sparql_store.add_link(&l).unwrap();
        }
    }
    let view = p.scoped_view(Some(ALICE));
    let start = std::time::Instant::now();
    let mut after: Option<String> = None;
    for _ in 0..20 {
        let page = view
            .sparql_store
            .links_by_authors(std::slice::from_ref(&author), after.as_deref(), 5)
            .unwrap();
        assert_eq!(page.len(), 5);
        for l in page {
            let key = reifier_of(&l);
            assert!(after.as_ref().is_none_or(|a| a < &key));
            after = Some(key);
        }
    }
    eprintln!("20 pages x 5: {:?}", start.elapsed());
}

#[tokio::test]
async fn clean_snapshot_restore_is_owner_scoped() {
    use crate::perspective_snapshot::*;
    let live = super::overlays::TestDataPath::new();
    let p = empty_perspective().await;
    let handle = p.persisted.snapshot();
    let l = signed(
        &TestSigner::generate(),
        "overlay-test://private",
        "overlay-test://title",
        "literal://string:secret",
        LinkStatus::Local,
    );
    p.ensure_overlay(ALICE).unwrap().add_link(&l).unwrap();
    let (mut stores, owners) = p.overlay_checkpoint_stores();
    stores.push((p.uuid.clone(), p.sparql_store.clone()));
    let dir = checkpoint_stores(&stores, &live.path().join("stage")).unwrap();
    write_overlay_registry(&dir, &p.uuid, &owners).unwrap();
    let data = create_snapshot(&dir).unwrap();
    let clean = super::overlays::TestDataPath::new();
    restore_snapshot(clean.path(), &data).unwrap();
    let restored = PerspectiveInstance::new(handle, None);
    for (owner, count) in [(ALICE, 1), (BOB, 0)] {
        assert_eq!(
            restored
                .scoped_view(Some(owner))
                .sparql_store
                .get_links_by_source(&EvalStop::none(), "overlay-test://private")
                .unwrap()
                .len(),
            count
        );
    }
}

/// A handle update (e.g. a rename) waits for an in-flight rekey overlay move: it
/// shares the overlay revision lock, so its owner reconciliation can never run
/// between the move and rekey's owner change and delete the moved overlay.
#[tokio::test]
async fn a_handle_update_waits_for_the_overlay_revision_lock() {
    let p = empty_perspective().await;
    crate::perspectives::register_perspective(p.uuid.clone(), p.clone());
    let revision = p.lock_overlay_revision().await;
    let uuid = p.uuid.clone();
    let rename = tokio::spawn(async move {
        crate::perspectives::update_perspective_with(&uuid, |h| {
            h.name = Some("renamed-during-rekey".into())
        })
        .await
    });
    tokio::time::sleep(std::time::Duration::from_millis(100)).await;
    assert!(!rename.is_finished(), "rename ran inside the rekey barrier");
    assert_ne!(
        p.persisted.snapshot().name.as_deref(),
        Some("renamed-during-rekey")
    );
    drop(revision);
    let handle = rename.await.unwrap().unwrap();
    crate::perspectives::unregister_perspective(&p.uuid);
    assert_eq!(handle.name.as_deref(), Some("renamed-during-rekey"));
}

/// CodeRabbit (abstract cache identity): generations are process-unique, so
/// the base cache and an owner's cache never report the same number — a
/// subscription that resolved against the base is always stale in a scope.
#[tokio::test]
async fn base_and_owner_abstract_generations_never_collide() {
    let p = perspective().await;
    p.ensure_overlay(ALICE).unwrap();
    let base = p.shapes_generation();
    let owner = p.scoped_view(Some(ALICE)).shapes_generation();
    assert_ne!(base, owner);
    p.scoped_view(Some(ALICE)).forget_derived_shapes();
    assert_ne!(
        p.shapes_generation(),
        p.scoped_view(Some(ALICE)).shapes_generation()
    );
}

/// CodeRabbit (stale owner cache): a base shape change moves every owner's
/// abstract generation too, so owner views resolve again.
#[tokio::test]
async fn base_shape_change_invalidates_owner_abstract_caches() {
    let p = perspective().await;
    p.ensure_overlay(ALICE).unwrap();
    let retained = p.scoped_view(Some(ALICE));
    let before = retained.shapes_generation();
    p.clear_shape_cache();
    let fresh = p.scoped_view(Some(ALICE));
    assert!(std::sync::Arc::ptr_eq(
        &fresh.shape_cache,
        &retained.shape_cache
    ));
    let after = fresh.shapes_generation();
    assert_ne!(before, after);
    // An owner-only change leaves the base alone.
    let base = p.shapes_generation();
    p.scoped_view(Some(ALICE)).clear_shape_cache();
    assert_eq!(p.shapes_generation(), base);
}

/// CodeRabbit (runner key): a rejoined owner gets a new abstract cache whose
/// generation differs from the removed one's, so a run key built against the
/// new overlay never equals one built against the retired overlay.
#[tokio::test]
async fn rejoined_owner_gets_a_new_shapes_generation() {
    let p = perspective().await;
    p.ensure_overlay(ALICE).unwrap();
    let first = p.scoped_view(Some(ALICE)).shapes_generation();
    p.remove_overlays().await;
    p.ensure_overlay(ALICE).unwrap();
    assert_ne!(first, p.scoped_view(Some(ALICE)).shapes_generation());
}
