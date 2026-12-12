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
    let p = perspective().await;
    let signer = TestSigner::generate();
    type_base(&p, &signer).await;
    let base_links = p.get_links(&LinkQuery::default()).await.unwrap().len();
    titles(&p, &signer).await;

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
        assert_eq!(links.len(), base_links + 2, "base={base_links}, links={links:#?}");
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
                "Message",
                &["overlay-test://message/1".to_string()],
                None,
            )
            .unwrap();
        assert!(getters.contains(private) && !getters.contains(other));
        assert_eq!(
            view.sparql_store
                .link_counts(&EvalStop::none())
                .await
                .unwrap(),
            (base_links as u64 + 1, base_links as u64)
        );
    }

    // An overlay never becomes another registered perspective.
    crate::perspectives::register_perspective(p.uuid.clone(), p.clone());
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

#[cfg(target_os = "linux")]
#[tokio::test]
async fn overlays_reopen_leave_with_their_owner_and_die_with_the_base() {
    let directory = tempfile::tempdir().unwrap();
    crate::perspectives::set_app_data_path(directory.path().to_string_lossy().to_string());
    let p = perspective().await;
    let signer = TestSigner::generate();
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
    assert!(!directory
        .path()
        .join("perspectives")
        .join(&handle.uuid)
        .exists());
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

    let status = r#"SELECT ?status WHERE {
        ?reifier <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies>
            <<( <overlay-test://duplicate> <overlay-test://title> "same" )>> .
        ?reifier <ad4m://ontology/status> ?status .
    }"#;
    let alice_status = alice
        .sparql_query_stopped(&EvalStop::none(), status)
        .unwrap();
    assert!(
        alice_status.contains("Local") && !alice_status.contains("Shared"),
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
