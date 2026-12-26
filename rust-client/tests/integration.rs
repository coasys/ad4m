//! Real-executor integration coverage for the A4 client surface: `Model`
//! CRUD + subscriptions, batches, reconnect resync, and `FlowInstance`.
//!
//! The spawn/connect harness lives in `tests/common/`. The suite skips
//! (prints and passes) when no binary exists — unless
//! `AD4M_REQUIRE_EXECUTOR=1`, which makes a missing binary fail; a dangling
//! `EXECUTOR_PATH` fails too (F11). Build one with `cargo build --release -p
//! ad4m-executor` to run it.

mod common;

use ad4m_client::flow::{FlowApi, FlowInstance, FlowState, FlowTransition, ShaclFlow};
use ad4m_client::instances::MutateOp;
use ad4m_client::model::{CreateOptions, Model, ModelQuery};
use ad4m_client::perspective_proxy::PerspectiveProxy;
use ad4m_client::seed;
use ad4m_client::subject_proxy::SubjectProxy;
use ad4m_client::types::LinkInput;
use ad4m_client::ws_rpc::RpcCallError;
use serde_json::{json, Map, Value};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;
use tokio::net::{TcpListener, TcpStream};

use common::{connect, start_executor};

/// A TCP relay in front of the executor that the test can take offline:
/// `set_online(false)` cuts every relayed connection and refuses new ones
/// (accepted, then closed before the WebSocket handshake), so a client
/// behind it stays disconnected, retrying, for as long as the test wants,
/// while other clients reach the executor directly.
struct Relay {
    url: String,
    online: Arc<AtomicBool>,
    conns: Arc<Mutex<Vec<tokio::task::JoinHandle<()>>>>,
    accept: tokio::task::JoinHandle<()>,
}

impl Relay {
    async fn start(upstream_port: u16) -> Self {
        let listener = TcpListener::bind("127.0.0.1:0").await.unwrap();
        let port = listener.local_addr().unwrap().port();
        let online = Arc::new(AtomicBool::new(true));
        let conns: Arc<Mutex<Vec<tokio::task::JoinHandle<()>>>> = Arc::default();
        let (on, cs) = (online.clone(), conns.clone());
        let accept = tokio::spawn(async move {
            while let Ok((mut down, _)) = listener.accept().await {
                if !on.load(Ordering::SeqCst) {
                    drop(down);
                    continue;
                }
                let relay = tokio::spawn(async move {
                    if let Ok(mut up) = TcpStream::connect(("127.0.0.1", upstream_port)).await {
                        let _ = tokio::io::copy_bidirectional(&mut down, &mut up).await;
                    }
                });
                cs.lock().unwrap().push(relay);
            }
        });
        Self {
            url: format!("http://127.0.0.1:{port}"),
            online,
            conns,
            accept,
        }
    }

    fn set_online(&self, online: bool) {
        self.online.store(online, Ordering::SeqCst);
        if !online {
            for relay in self.conns.lock().unwrap().drain(..) {
                relay.abort();
            }
        }
    }
}

impl Drop for Relay {
    fn drop(&mut self) {
        self.accept.abort();
        self.set_online(false);
    }
}

/// Poll `cond` every 100 ms until it holds; panic with `what` after `secs`.
async fn wait_until(secs: u64, what: &str, mut cond: impl FnMut() -> bool) {
    let deadline = std::time::Instant::now() + Duration::from_secs(secs);
    while !cond() {
        assert!(std::time::Instant::now() < deadline, "{what}");
        tokio::time::sleep(Duration::from_millis(100)).await;
    }
}

/// The test class: one required single-valued `title`, one optional
/// `http://www.w3.org/2001/XMLSchema#boolean` `done`, one `hasMany` collection `tags` — the smallest
/// shape `perspective.registerShapes` accepts that can prove a collection edit
/// rides the collection RPCs, modelled on the hardwired
/// `flow_instance.json`.
const NOTE_SDNA: &str = r#"{
  "target_class": "ad4m://IntegrationNote",
  "properties": [
    {"path": "ad4m://note/title", "name": "title", "identity": true, "min_count": 1, "max_count": 1, "default_value": "placeholder"},
    {"path": "ad4m://note/done", "name": "done", "datatype": "http://www.w3.org/2001/XMLSchema#boolean", "min_count": 0, "max_count": 1},
    {"path": "ad4m://note/tag", "name": "tags", "node_kind": "IRI", "relation_kind": "hasMany", "collection": true}
  ]
}"#;

fn props(entries: &[(&str, Value)]) -> Map<String, Value> {
    entries
        .iter()
        .map(|(k, v)| (k.to_string(), v.clone()))
        .collect()
}

async fn next_result(
    sub: &mut ad4m_client::model::ModelSubscription,
    what: &str,
) -> ad4m_client::model::ModelResult {
    tokio::time::timeout(Duration::from_secs(30), sub.next())
        .await
        .unwrap_or_else(|_| panic!("timed out waiting for subscription result: {what}"))
        .expect("subscription ended")
}

/// Read results until one satisfies `want`, under one 30 s deadline for the
/// whole wait — results that do not match (an update still unread from
/// before a re-open, say) are skipped, not failed on.
async fn next_result_where(
    sub: &mut ad4m_client::model::ModelSubscription,
    what: &str,
    want: impl Fn(&ad4m_client::model::ModelResult) -> bool,
) -> ad4m_client::model::ModelResult {
    tokio::time::timeout(Duration::from_secs(30), async {
        loop {
            let result = sub.next().await.expect("subscription ended");
            if want(&result) {
                return result;
            }
        }
    })
    .await
    .unwrap_or_else(|_| panic!("timed out waiting for subscription result: {what}"))
}

#[tokio::test]
async fn model_batch_subscription_reconnect_and_flow() {
    let Some(executor) = start_executor() else {
        return; // require_binary() printed the skip
    };
    // The client under test reaches the executor through a relay the test
    // can take down; the independent writer below connects directly.
    let relay = Relay::start(executor.port).await;
    let client = connect(&relay.url, "").await;
    // Fresh data dir → mint the agent (`agent.generate` is a long call).
    let status = client
        .agent
        .generate("passphrase".to_string())
        .await
        .unwrap();
    assert!(status.is_unlocked);

    // A perspective and the model class.
    let handle = client
        .perspectives
        .add("a4-integration".to_string())
        .await
        .unwrap();
    let uuid = handle.uuid.clone();
    client
        .ws()
        .call::<Value>(
            "perspective.registerShapes",
            json!({
                "uuid": uuid,
                "shapes": [serde_json::from_str::<Value>(NOTE_SDNA).unwrap()],
            }),
        )
        .await
        .unwrap();
    let model = Model::new(client.ws(), uuid.clone(), "IntegrationNote");

    // ── create + get + query ────────────────────────────────────────────
    let created = model
        .create(
            props(&[("title", json!("first")), ("done", json!(false))]),
            CreateOptions::default(),
        )
        .await
        .unwrap();
    let got = model.get(&created, None).await.unwrap().unwrap();
    assert_eq!(got["title"], json!("first"));
    // Declared `http://www.w3.org/2001/XMLSchema#boolean`: a stored `false` hydrates as a bool, not "false".
    assert_eq!(got["done"], json!(false));
    assert!(got["done"].is_boolean());
    let all = model.find_all(&ModelQuery::default()).await.unwrap();
    assert_eq!(all.len(), 1);
    assert_eq!(all[0]["title"], json!("first"));
    assert_eq!(all[0]["done"], json!(false));

    // ── subscribe: initial result, then a live update ───────────────────
    let mut sub = model.subscribe(&ModelQuery::default()).await.unwrap();
    let initial = next_result(&mut sub, "initial").await;
    assert_eq!(initial.instances.len(), 1);

    model
        .create(
            props(&[("title", json!("second"))]),
            CreateOptions::default(),
        )
        .await
        .unwrap();
    let updated = next_result(&mut sub, "second create").await;
    assert_eq!(updated.instances.len(), 2);

    // ── update + dirty save ──────────────────────────────────────────────
    model
        .update(&created, props(&[("done", json!(true))]), None)
        .await
        .unwrap();
    let updated = next_result(&mut sub, "update").await;
    let row = updated
        .instances
        .iter()
        .find(|i| i["id"] == json!(created))
        .unwrap();
    // The `true` round trip comes back as a bool too — both polarities of
    // the declared boolean property stay typed end to end.
    assert_eq!(row["done"], json!(true));
    assert!(row["done"].is_boolean());

    // ── dirty save on a collection (R6): an update's `set` refuses
    // collections (`CollectionNotSettable`), so `Instance::save` diffs the
    // array against the snapshot and sends item edits (`add`/`remove`) — proven by the writes landing at all. ────────────
    let row = model.get(&created, None).await.unwrap().unwrap();
    let mut inst = model.instance(created.clone(), row.as_object().unwrap().clone());
    inst.set("title", json!("first-edited"));
    inst.set("tags", json!(["tag://a", "tag://b"]));
    inst.save(None).await.unwrap();
    let row = model.get(&created, None).await.unwrap().unwrap();
    assert_eq!(row["title"], json!("first-edited"));
    let mut tags: Vec<String> = row["tags"]
        .as_array()
        .expect("tags hydrates as an array")
        .iter()
        .map(|v| v.as_str().unwrap().to_string())
        .collect();
    tags.sort();
    assert_eq!(tags, ["tag://a", "tag://b"]);

    // A pure reorder is not even dirty — a collection is a set, so this
    // save is a no-op, not a rejected update.
    let mut inst = model.instance(created.clone(), row.as_object().unwrap().clone());
    inst.set("tags", json!(["tag://b", "tag://a"]));
    assert!(!inst.is_dirty());
    inst.save(None).await.unwrap();

    // Removal diffs item by item too: `tag://a` leaves the collection.
    let mut inst = model.instance(created.clone(), row.as_object().unwrap().clone());
    inst.set("tags", json!(["tag://b"]));
    inst.save(None).await.unwrap();
    let row = model.get(&created, None).await.unwrap().unwrap();
    assert_eq!(row["tags"], json!(["tag://b"]));

    // ── batch: two collection saves into one batch commit the LAST saved
    // value (N5). The second save's diff runs against the first save's
    // staged state, which the executor reads batch-aware. Both directions:
    // add then remove, remove then add. ─────────────────────────────────
    let tags_of = |row: &Value| -> Vec<String> {
        let mut tags: Vec<String> = row["tags"]
            .as_array()
            .map(|a| a.iter().map(|v| v.as_str().unwrap().to_string()).collect())
            .unwrap_or_default();
        tags.sort();
        tags
    };
    let mut inst = model.instance(created.clone(), row.as_object().unwrap().clone());
    inst.set("tags", json!([]));
    inst.save(None).await.unwrap();
    let row = model.get(&created, None).await.unwrap().unwrap();
    assert!(tags_of(&row).is_empty(), "start: no tags, got {row}");

    // [] -> save [a] into B -> save [] into B -> commit B -> []
    let batch = model.batch().await.unwrap();
    let mut inst = model.instance(created.clone(), row.as_object().unwrap().clone());
    inst.set("tags", json!(["tag://a"]));
    inst.save(Some(batch.id().to_string())).await.unwrap();
    inst.set("tags", json!([]));
    inst.save(Some(batch.id().to_string())).await.unwrap();
    batch.commit().await.unwrap();
    let row = model.get(&created, None).await.unwrap().unwrap();
    assert!(
        tags_of(&row).is_empty(),
        "add then remove in one batch must commit [], got {:?}",
        tags_of(&row)
    );

    // [a] committed -> save [] into B -> save [a] into B -> commit B -> [a]
    let mut inst = model.instance(created.clone(), row.as_object().unwrap().clone());
    inst.set("tags", json!(["tag://a"]));
    inst.save(None).await.unwrap();
    let row = model.get(&created, None).await.unwrap().unwrap();
    assert_eq!(tags_of(&row), ["tag://a"]);
    let batch = model.batch().await.unwrap();
    let mut inst = model.instance(created.clone(), row.as_object().unwrap().clone());
    inst.set("tags", json!([]));
    inst.save(Some(batch.id().to_string())).await.unwrap();
    inst.set("tags", json!(["tag://a"]));
    inst.save(Some(batch.id().to_string())).await.unwrap();
    batch.commit().await.unwrap();
    let row = model.get(&created, None).await.unwrap().unwrap();
    assert_eq!(
        tags_of(&row),
        ["tag://a"],
        "remove then add in one batch must commit [a]"
    );

    // ── batch: writes invisible until commit ─────────────────────────────
    let batch = model.batch().await.unwrap();
    model
        .create(
            props(&[("title", json!("batched"))]),
            CreateOptions {
                batch_id: Some(batch.id().to_string()),
                ..Default::default()
            },
        )
        .await
        .unwrap();
    // The batch write is not in the live graph yet.
    let during = model.find_all(&ModelQuery::default()).await.unwrap();
    assert_eq!(during.len(), 2);
    batch.commit().await.unwrap();
    let after = model.find_all(&ModelQuery::default()).await.unwrap();
    assert_eq!(after.len(), 3);
    let _ = next_result(&mut sub, "commit").await;

    // ── batch: a failed `perspective.mutate` stages nothing in the caller's
    // batch (it works in a private fork), so the batch still holds the good
    // write an earlier call staged. Discarding the batch drops that write: it
    // never lands, and a second discard of the same batch is refused (`false`
    // from the executor, an error here). ───────────────────────────────────
    let batch = model.batch().await.unwrap();
    let in_batch = || CreateOptions {
        batch_id: Some(batch.id().to_string()),
        ..Default::default()
    };
    model
        .create(props(&[("title", json!("staged"))]), in_batch())
        .await
        .unwrap();
    // `nope` is not a property of the class: the shape refuses this write.
    assert!(model
        .create(props(&[("nope", json!(1))]), in_batch())
        .await
        .is_err());
    batch.discard().await.unwrap();
    let after = model.find_all(&ModelQuery::default()).await.unwrap();
    assert_eq!(
        after.len(),
        3,
        "a discarded batch must leave nothing behind"
    );
    assert!(after.iter().all(|r| r["title"] != json!("staged")));
    assert!(
        batch.discard().await.is_err(),
        "discarding a batch the executor no longer holds must fail"
    );

    // ── outage: another client writes while this one is offline. The
    // relay holds the client disconnected; a second client, connected
    // straight to the executor, creates a row; only then does the relay
    // come back. The client's re-opened subscription must deliver that
    // row: nothing pushed it while the client was away, so only the
    // re-open's fresh result can carry it. ────────────────────────────────
    let before_outage = sub.id().await;
    assert!(before_outage.is_some());
    relay.set_online(false);
    wait_until(30, "client never noticed the outage", || {
        !client.ws().is_connected()
    })
    .await;

    let writer = connect(&executor.url, "").await;
    Model::new(writer.ws(), uuid.clone(), "IntegrationNote")
        .create(
            props(&[("title", json!("written-while-offline"))]),
            CreateOptions::default(),
        )
        .await
        .unwrap();
    assert!(
        !client.ws().is_connected(),
        "the client must still be offline when the other client's row lands"
    );
    writer.ws().close().await;

    relay.set_online(true);
    wait_until(60, "client did not reconnect after the outage", || {
        client.ws().is_connected()
    })
    .await;
    let deadline = std::time::Instant::now() + Duration::from_secs(30);
    loop {
        match sub.id().await {
            Some(id) if Some(&id) != before_outage.as_ref() => break,
            _ => {
                assert!(
                    std::time::Instant::now() < deadline,
                    "subscription did not re-open after the outage"
                );
                tokio::time::sleep(Duration::from_millis(100)).await;
            }
        }
    }
    // An update still unread from before the outage can come out of the
    // stream ahead of the re-open's snapshot: read on until the snapshot
    // with the offline row arrives.
    next_result_where(
        &mut sub,
        "the re-opened subscription's result with the row written during the outage",
        |r| {
            r.instances.len() == 4
                && r.instances
                    .iter()
                    .any(|i| i["title"] == json!("written-while-offline"))
        },
    )
    .await;

    // ── reconnect: write through the gap. `call` waits for a socket, so
    // the create lands once the client reconnects; the re-opened
    // subscription's fresh full result (now 5 rows) is not deduped — the
    // subscriber sees the resync, not a silent gap. The executor-side id
    // also changes: a re-open mints a new subscription. ───────────────────
    let old_sub_id = sub.id().await;
    assert!(old_sub_id.is_some());
    client.ws().disconnect_for_testing().await;

    let ws2 = client.ws().clone();
    let uuid2 = uuid.clone();
    let write = tokio::spawn(async move {
        Model::new(&ws2, uuid2, "IntegrationNote")
            .create(
                props(&[("title", json!("fourth"))]),
                CreateOptions::default(),
            )
            .await
    });

    // Wait for the socket to come back.
    let deadline = std::time::Instant::now() + Duration::from_secs(60);
    while !client.ws().is_connected() {
        assert!(
            std::time::Instant::now() < deadline,
            "client did not reconnect"
        );
        tokio::time::sleep(Duration::from_millis(100)).await;
    }
    write.await.unwrap().unwrap();

    // The re-opened subscription has a NEW executor-side id.
    let deadline = std::time::Instant::now() + Duration::from_secs(30);
    loop {
        match sub.id().await {
            Some(id) if Some(&id) != old_sub_id.as_ref() => break,
            _ => {
                assert!(
                    std::time::Instant::now() < deadline,
                    "subscription did not re-open after reconnect"
                );
                tokio::time::sleep(Duration::from_millis(100)).await;
            }
        }
    }
    next_result_where(&mut sub, "post-reconnect result with 5 rows", |r| {
        r.instances.len() == 5
    })
    .await;
    sub.dispose().await;

    // ── flow: register, start, propose, fire ─────────────────────────────
    let api = FlowApi::new(client.ws(), uuid.clone());
    let mut flow = ShaclFlow::new("Delivery", "coasys://a4test/");
    flow.states = vec![
        FlowState {
            name: "Ordered".into(),
            value: 0.0,
            ..Default::default()
        },
        FlowState {
            name: "Shipped".into(),
            value: 1.0,
            ..Default::default()
        },
    ];
    flow.transitions = vec![FlowTransition {
        action_name: "Ship".into(),
        from_state: "Ordered".into(),
        to_state: "Shipped".into(),
        actions: vec![],
    }];
    api.add_flow("Delivery", &flow).await.unwrap();

    let instance = FlowInstance::start(&api, "Delivery", "ad4m://note-1")
        .await
        .unwrap();
    assert_eq!(instance.current_state_name(), Some("Ordered"));
    assert_eq!(instance.available_transitions().len(), 1);

    // {n:1} quorum — the proposal fires the transition at once.
    let outcome = instance
        .propose_transition("Shipped", None, None)
        .await
        .unwrap();
    assert!(outcome.recorded_vote);
    assert_eq!(outcome.derived_state, "Shipped");
    assert!(!outcome.outcomes.is_empty(), "the n:1 proposal must fire");

    let states = api
        .flow_states(Some(&[instance.uri().to_string()]))
        .await
        .unwrap();
    assert_eq!(states[0].current_state.as_deref(), Some("Shipped"));

    // findAll sees the run.
    let runs = FlowInstance::find_all(&api, None).await.unwrap();
    assert_eq!(runs.len(), 1);
    assert_eq!(runs[0].subject(), "ad4m://note-1");

    client.ws().close().await;
    drop(executor);
}

/// On the embedder seed: the executor offers one move, and a move it did not
/// offer is refused and writes nothing.
#[tokio::test]
async fn a_move_the_executor_did_not_offer_changes_nothing() {
    let Some(executor) = start_executor() else {
        return; // require_binary() printed the skip
    };
    let client = connect(&executor.url, "").await;
    client
        .agent
        .generate("passphrase".to_string())
        .await
        .unwrap();
    let seeded = seed::seed(&client).await.unwrap();
    let flows = FlowApi::new(client.ws(), seeded.uuid.clone());
    let perspective = PerspectiveProxy::new(client.ws().clone(), seeded.uuid.clone());

    // The shape and the flow are readable as RDF.
    let graph = perspective.get_shacl().await.unwrap();
    let named = |value: &str| {
        graph
            .iter()
            .any(|t| t["subject"]["value"] == value || t["object"]["value"] == value)
    };
    assert!(named(seed::TASK_CLASS), "{graph:?}");
    assert!(named("test://seed/SeedTaskFlow"), "{graph:?}");

    let offered = flows.flow_actions(Some(&seeded.tasks[0])).await.unwrap();
    let moves: Vec<_> = offered
        .iter()
        .map(|a| (a.action.as_str(), a.to_state.as_str(), a.refusal.is_none()))
        .collect();
    assert_eq!(moves, [("start", "Doing", true)]);
    assert!(flows
        .flow_actions(Some(&seeded.tasks[1]))
        .await
        .unwrap()
        .is_empty());

    let links = || async {
        let links = perspective
            .get(None, None, None, None, None, None)
            .await
            .unwrap();
        let mut links: Vec<String> = links
            .iter()
            .map(|l| serde_json::to_string(l).unwrap())
            .collect();
        links.sort();
        links
    };
    let before = links().await;
    let refused = flows
        .propose_flow_transition(&seeded.flow_instance, "Done", None, None)
        .await
        .unwrap_err();
    let refused = refused.downcast_ref::<RpcCallError>().expect("a refusal");
    assert_eq!(refused.code, 409, "{refused:?}");
    assert_eq!(
        refused.data.as_ref().unwrap()["kind"],
        "not-reachable",
        "{refused:?}"
    );
    assert_eq!(links().await, before);

    // The offered move is accepted.
    let moved = flows
        .propose_flow_transition(&seeded.flow_instance, &offered[0].to_state, None, None)
        .await
        .unwrap();
    assert_eq!(moved.derived_state, "Doing");
    client.ws().close().await;
}

/// `create_subject` and `SubjectProxy` write what the class's shape declares.
#[tokio::test]
async fn a_subject_is_created_and_written_by_its_shape() {
    let Some(executor) = start_executor() else {
        return; // require_binary() printed the skip
    };
    let client = connect(&executor.url, "").await;
    client
        .agent
        .generate("passphrase".to_string())
        .await
        .unwrap();
    let seeded = seed::seed(&client).await.unwrap();
    let perspective = PerspectiveProxy::new(client.ws().clone(), seeded.uuid.clone());
    let base = "test://seed/task-3";
    let title = || async {
        perspective
            .get_single_target(base.into(), "test://seed/title".into())
            .await
            .unwrap()
    };

    perspective
        .create_subject(seed::TASK_CLASS, base)
        .await
        .unwrap();
    assert_eq!(title().await, "literal:string:");

    SubjectProxy::new(&perspective, seed::TASK_CLASS.into(), base.into())
        .set_property("title", "Filed")
        .await
        .unwrap();
    assert_eq!(title().await, "literal:string:Filed");
    client.ws().close().await;
}

/// The next result of a live query that `want` accepts, under one deadline.
async fn next_where(
    sub: &mut ad4m_client::query_subscription::QuerySubscription,
    what: &str,
    want: impl Fn(&Value) -> bool,
) -> Value {
    tokio::time::timeout(Duration::from_secs(30), async {
        loop {
            let result = sub.next().await.expect("subscription ended");
            if want(&result) {
                return result;
            }
        }
    })
    .await
    .unwrap_or_else(|_| panic!("timed out waiting for subscription result: {what}"))
}

/// A second agent signs a link, it is committed to the perspective of the first,
/// and it reaches the live `CONSTRUCT` and `SELECT` of the first. A new query on
/// the subscription changes what it holds, and a result larger than one part
/// arrives whole.
#[tokio::test]
async fn a_second_agents_write_reaches_a_live_construct() {
    let (Some(mine), Some(theirs)) = (start_executor(), start_executor()) else {
        return; // require_binary() printed the skip
    };
    let me = connect(&mine.url, "").await;
    let other = connect(&theirs.url, "").await;
    for client in [&me, &other] {
        client
            .agent
            .generate("passphrase".to_string())
            .await
            .unwrap();
    }
    let uuid = me.perspectives.add("live".into()).await.unwrap().uuid;
    let their_uuid = other.perspectives.add("live".into()).await.unwrap().uuid;
    let perspective = PerspectiveProxy::new(me.ws().clone(), uuid.clone());

    let titles = |subject: &str| {
        format!(
            "CONSTRUCT {{ <{subject}> <test://title> ?t }} WHERE {{ <{subject}> <test://title> ?t }}"
        )
    };
    let mut graph = perspective.subscribe(&titles("test://note")).await.unwrap();
    let mut rows = perspective
        .subscribe("SELECT ?t WHERE { <test://note> <test://title> ?t }")
        .await
        .unwrap();
    assert_eq!(
        next_where(&mut graph, "first graph", |_| true).await,
        json!([])
    );
    assert_eq!(
        next_where(&mut rows, "first rows", |_| true).await,
        json!([])
    );

    let link = |source: String, predicate: &str, target: &str| LinkInput {
        source,
        predicate: Some(predicate.into()),
        target: target.into(),
    };
    let signed = other
        .perspectives
        .add_link(
            their_uuid,
            link("test://note".into(), "test://title", "test://hello"),
        )
        .await
        .unwrap();
    assert_ne!(
        Some(signed.author.clone()),
        me.agent.status().await.unwrap().did
    );
    let import = MutateOp::AddLinkExpression {
        link: signed,
        status: None,
    };
    // The verdict is the executor's judgement of the proof, which the typed link does not carry.
    let committed: Value = me
        .ws()
        .call(
            "perspective.mutate",
            json!({ "uuid": uuid, "ops": [import] }),
        )
        .await
        .unwrap();
    assert_eq!(
        committed["links"][0]["verdict"]["kind"],
        json!("valid"),
        "{committed}"
    );

    let iri = |value: &str| json!({ "type": "uri", "value": value });
    let hello = json!({
        "subject": iri("test://note"),
        "predicate": iri("test://title"),
        "object": iri("test://hello"),
    });
    let count = |result: &Value| result.as_array().map_or(0, Vec::len);
    let got = next_where(&mut graph, "the second agent's triple", |g| count(g) > 0).await;
    assert_eq!(got, json!([hello]));
    next_where(&mut rows, "the second agent's row", |r| count(r) == 1).await;

    // A new query on the same subscription: only the difference is sent.
    perspective
        .add_link(
            "test://other".into(),
            "test://bye".into(),
            Some("test://title".into()),
            None,
        )
        .await
        .unwrap();
    let id = graph.id().await;
    graph.replace(&titles("test://other")).await.unwrap();
    assert_eq!(graph.id().await, id);
    let got = next_where(&mut graph, "the replaced query", |g| {
        count(g) == 1 && g[0]["subject"] == iri("test://other")
    })
    .await;
    assert_eq!(got[0]["object"], iri("test://bye"));

    // More triples than one part holds.
    let additions = (0..5_100)
        .map(|i| MutateOp::AddLink {
            link: link(format!("test://n{i}"), "test://many", "test://x"),
            status: None,
        })
        .collect();
    me.perspectives
        .mutate(&uuid, additions, None, None)
        .await
        .unwrap();
    let mut many = perspective
        .subscribe("CONSTRUCT { ?s <test://many> ?o } WHERE { ?s <test://many> ?o }")
        .await
        .unwrap();
    let all = next_where(&mut many, "every part", |_| true).await;
    let all = all.as_array().unwrap();
    let distinct: std::collections::HashSet<String> = all.iter().map(Value::to_string).collect();
    assert_eq!((all.len(), distinct.len()), (5_100, 5_100));

    graph.dispose().await;
    rows.dispose().await;
    many.dispose().await;
}
