//! WS-RPC handlers of the executor protocol (batches, shape and agent
//! reads), driven through the real `HandlerMap` so each test
//! also proves the method is registered.

use std::sync::Arc;

use serde_json::{json, Value};

use crate::api::ws_handler::{build_handler_map, WsRpcError};
use crate::types::RequestContext;

pub(crate) fn admin_ctx() -> Arc<RequestContext> {
    Arc::new(RequestContext::operator_for_test())
}

/// A context that holds no capability at all.
pub(crate) fn no_cap_ctx() -> Arc<RequestContext> {
    Arc::new(RequestContext::app_for_test(vec![]))
}

pub(crate) async fn call(
    method: &str,
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, WsRpcError> {
    build_handler_map().dispatch(method, params, ctx).await
}

// ── Perspective fixture ─────────────────────────────────────────────────────

/// Unregisters the fixture perspective when the test ends (also on panic).
pub(crate) struct Registered(pub String);
impl Drop for Registered {
    fn drop(&mut self) {
        crate::perspectives::unregister_perspective(&self.0);
    }
}

/// A perspective with `classes` registered in the global registry, so the
/// handlers find it by uuid.
pub(crate) async fn registered_perspective(classes: &[(&str, &str)]) -> Registered {
    let (perspective, _shapes, _ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(classes).await;
    let uuid = perspective.persisted.load().uuid.clone();
    crate::perspectives::register_perspective(uuid.clone(), perspective);
    Registered(uuid)
}

// ── perspective.discardBatch ────────────────────────────────────────────

#[tokio::test]
async fn discard_batch_drops_an_open_batch_once() {
    let p = registered_perspective(&[]).await;
    let batch_id = call(
        "perspective.createBatch",
        json!({ "uuid": p.0 }),
        admin_ctx(),
    )
    .await
    .unwrap();
    let params = json!({ "uuid": p.0, "batchId": batch_id });

    assert_eq!(
        call("perspective.discardBatch", params.clone(), admin_ctx())
            .await
            .unwrap(),
        json!(true)
    );
    assert_eq!(
        call("perspective.discardBatch", params.clone(), admin_ctx())
            .await
            .unwrap(),
        json!(false),
        "a second discard is a no-op"
    );
    let err = call("perspective.commitBatch", params, admin_ctx())
        .await
        .expect_err("a discarded batch cannot be committed");
    assert!(err.message.contains("No batch found"), "{}", err.message);
}

#[tokio::test]
async fn discard_batch_leaves_other_batches_committable() {
    let p = registered_perspective(&[]).await;
    let a = call(
        "perspective.createBatch",
        json!({ "uuid": p.0 }),
        admin_ctx(),
    )
    .await
    .unwrap();
    let b = call(
        "perspective.createBatch",
        json!({ "uuid": p.0 }),
        admin_ctx(),
    )
    .await
    .unwrap();
    call(
        "perspective.discardBatch",
        json!({ "uuid": p.0, "batchId": a }),
        admin_ctx(),
    )
    .await
    .unwrap();
    call(
        "perspective.commitBatch",
        json!({ "uuid": p.0, "batchId": b }),
        admin_ctx(),
    )
    .await
    .expect("the other batch stays open");
}

#[tokio::test]
async fn discard_batch_checks_the_update_capability() {
    let p = registered_perspective(&[]).await;
    let err = call(
        "perspective.discardBatch",
        json!({ "uuid": p.0, "batchId": "x" }),
        no_cap_ctx(),
    )
    .await
    .expect_err("no capability");
    assert_eq!(err.code, 403);
}

// ── perspective.registerShapes / perspective.shapes ───────────────────────────────────

pub(crate) const TODO_SDNA: &str = r#"{
  "target_class": "test://Todo",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"test://Todo"}
  ],
  "properties": [
    {"path":"test://title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"test://title","target":"value"}]}
  ]
}"#;

pub(crate) const NOTE_SDNA: &str = r#"{
  "target_class": "test://Note",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"test://Note"}
  ],
  "properties": [
    {"path":"test://body","name":"body","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"test://body","target":"value"}]}
  ]
}"#;

fn shape_names(reply: &Value) -> Vec<String> {
    let mut names: Vec<String> = reply
        .as_array()
        .expect("array")
        .iter()
        .map(|e| e["name"].as_str().unwrap().to_string())
        .collect();
    names.sort();
    names
}

#[tokio::test]
async fn shapes_without_names_returns_every_class() {
    let p = registered_perspective(&[("Todo", TODO_SDNA), ("Note", NOTE_SDNA)]).await;
    let all = call("perspective.shapes", json!({ "uuid": p.0 }), admin_ctx())
        .await
        .unwrap();
    assert_eq!(shape_names(&all), vec!["Note", "Todo"]);
    let with_null = call(
        "perspective.shapes",
        json!({ "uuid": p.0, "names": null }),
        admin_ctx(),
    )
    .await
    .unwrap();
    assert_eq!(with_null, all, "names: null is the same as no filter");
}

#[tokio::test]
async fn shapes_names_filters_the_reply() {
    let p = registered_perspective(&[("Todo", TODO_SDNA), ("Note", NOTE_SDNA)]).await;
    let all = call("perspective.shapes", json!({ "uuid": p.0 }), admin_ctx())
        .await
        .unwrap();
    let only_todo = call(
        "perspective.shapes",
        json!({ "uuid": p.0, "names": ["Todo", "Unknown"] }),
        admin_ctx(),
    )
    .await
    .unwrap();
    assert_eq!(shape_names(&only_todo), vec!["Todo"]);
    let todo_in_all = all
        .as_array()
        .unwrap()
        .iter()
        .find(|e| e["name"] == "Todo")
        .unwrap();
    assert_eq!(
        &only_todo[0], todo_in_all,
        "same entry as the unfiltered read"
    );

    let none = call(
        "perspective.shapes",
        json!({ "uuid": p.0, "names": [] }),
        admin_ctx(),
    )
    .await
    .unwrap();
    assert_eq!(none, json!([]));
}

const TAG_SDNA: &str = r#"{
  "target_class": "test://Tag",
  "constructor_actions": [
    {"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"test://Tag"}
  ],
  "properties": [
    {"path":"test://label","name":"label","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true,
     "setter":[{"action":"setSingleTarget","source":"this","predicate":"test://label","target":"value"}]}
  ]
}"#;

/// The reply is sorted by class name, whatever order the names are asked in.
#[tokio::test]
async fn shapes_reply_is_sorted_by_name() {
    let p = registered_perspective(&[("Todo", TODO_SDNA), ("Note", NOTE_SDNA), ("Tag", TAG_SDNA)])
        .await;
    let filtered = call(
        "perspective.shapes",
        json!({ "uuid": p.0, "names": ["Todo", "Note"] }),
        admin_ctx(),
    )
    .await
    .unwrap();
    let names: Vec<&str> = filtered
        .as_array()
        .unwrap()
        .iter()
        .map(|e| e["name"].as_str().unwrap())
        .collect();
    assert_eq!(names, vec!["Note", "Todo"]);
}

#[tokio::test]
async fn shapes_rejects_malformed_names() {
    let p = registered_perspective(&[]).await;
    for bad in [json!("Todo"), json!([1]), json!({ "a": 1 })] {
        let err = call(
            "perspective.shapes",
            json!({ "uuid": p.0, "names": bad }),
            admin_ctx(),
        )
        .await
        .expect_err("malformed names");
        assert_eq!(err.code, 400);
    }
}

/// Over the wire: a registered shape reads back through `perspective.shapes`
/// as the shape `registerShapes` was given, and registering it again writes
/// nothing.
#[tokio::test]
async fn register_shapes_then_shapes_round_trips() {
    let p = registered_perspective(&[]).await;
    let todo: Value = serde_json::from_str(TODO_SDNA).unwrap();
    let first = call(
        "perspective.registerShapes",
        json!({ "uuid": p.0, "shapes": [todo.clone()] }),
        admin_ctx(),
    )
    .await
    .unwrap();
    assert_eq!(first["written"], json!(["test://Todo"]));
    assert_eq!(first["unchanged"], json!([]));

    let shapes = call("perspective.shapes", json!({ "uuid": p.0 }), admin_ctx())
        .await
        .unwrap();
    assert_eq!(shape_names(&shapes), vec!["Todo"]);
    let stored = &shapes[0]["shape"];
    assert_eq!(stored["target_class"], todo["target_class"]);
    assert_eq!(
        stored["constructor_actions"], todo["constructor_actions"],
        "{stored}"
    );
    assert_eq!(
        stored["properties"][0]["setter"],
        todo["properties"][0]["setter"]
    );

    let again = call(
        "perspective.registerShapes",
        json!({ "uuid": p.0, "shapes": [todo] }),
        admin_ctx(),
    )
    .await
    .unwrap();
    assert_eq!(again["written"], json!([]));
    assert_eq!(again["unchanged"], json!(["test://Todo"]));
    assert_eq!(again["generation"], first["generation"]);
}

#[tokio::test]
async fn register_shapes_refuses_an_encoder_refusal_with_400() {
    let p = registered_perspective(&[]).await;
    let err = call(
        "perspective.registerShapes",
        json!({ "uuid": p.0, "shapes": [{ "target_class": "test://X", "properties": [
            { "path": "test://a", "name": "a" },
            { "path": "test://b", "name": "a" }
        ] }] }),
        admin_ctx(),
    )
    .await
    .expect_err("duplicate property name");
    assert_eq!(err.code, 400);
    assert!(err.message.contains("twice"), "{}", err.message);
}

// ── agent.byDIDs ────────────────────────────────────

fn init_agent() -> String {
    crate::test_utils::setup_wallet();
    crate::perspectives::interpretation_test_support::ensure_db_init();
    crate::agent::AgentService::init_global_test_instance();
    crate::agent::did()
}

#[tokio::test]
async fn agents_by_dids_aligns_with_input_and_matches_by_did() {
    let me = init_agent();
    let single = call("agent.byDid", json!({ "did": me }), admin_ctx())
        .await
        .unwrap();
    // The test agent's own DID resolves to its profile (`{did, ...}`), not
    // `null`; asserting that keeps the comparison below from passing on two
    // `null`s if the fixture changes. Each entry must equal the single reply.
    assert!(
        single.is_object() && single["did"] == json!(me),
        "the executor's own agent resolves: {single}"
    );

    let many = call(
        "agent.byDIDs",
        json!({ "dids": [me, "did:key:unknown", me] }),
        admin_ctx(),
    )
    .await
    .unwrap();
    assert_eq!(many, json!([single, null, single]));

    let empty = call("agent.byDIDs", json!({ "dids": [] }), admin_ctx())
        .await
        .unwrap();
    assert_eq!(empty, json!([]));
}

#[tokio::test]
async fn agents_by_dids_checks_params_and_capability() {
    init_agent();
    let err = call("agent.byDIDs", json!({}), admin_ctx())
        .await
        .expect_err("dids is required");
    assert_eq!(err.code, 400);
    let err = call("agent.byDIDs", json!({ "dids": [] }), no_cap_ctx())
        .await
        .expect_err("no capability");
    assert_eq!(err.code, 403);
}

// ── perspective.flowFired ───────────────────────────

#[tokio::test]
async fn flow_fired_rejects_more_than_the_cap() {
    use crate::api::perspectives_ws::MAX_FLOW_FIRED_INSTANCES;
    init_agent();
    let p = registered_perspective(&[("Todo", TODO_SDNA)]).await;
    let at_cap: Vec<String> = (0..MAX_FLOW_FIRED_INSTANCES)
        .map(|i| format!("test://run-{i}"))
        .collect();
    let reply = call(
        "perspective.flowFired",
        json!({ "uuid": p.0, "instances": at_cap }),
        admin_ctx(),
    )
    .await
    .expect("the cap itself is allowed");
    assert_eq!(reply.as_array().unwrap().len(), MAX_FLOW_FIRED_INSTANCES);

    // Duplicates count toward the cap: it bounds the reply, not the reads.
    let over: Vec<&str> = vec!["test://same"; MAX_FLOW_FIRED_INSTANCES + 1];
    let err = call(
        "perspective.flowFired",
        json!({ "uuid": p.0, "instances": over }),
        admin_ctx(),
    )
    .await
    .expect_err("over the cap");
    assert_eq!(err.code, 400);
    assert!(err.message.contains("the limit is"), "{}", err.message);
}

#[tokio::test]
async fn agents_by_dids_rejects_more_than_the_cap() {
    use crate::api::agent_ws::MAX_AGENTS_BY_DIDS;
    init_agent();
    let at_cap: Vec<String> = (0..MAX_AGENTS_BY_DIDS)
        .map(|i| format!("did:key:unknown-{i}"))
        .collect();
    let reply = call("agent.byDIDs", json!({ "dids": at_cap }), admin_ctx())
        .await
        .expect("the cap itself is allowed");
    assert_eq!(reply.as_array().unwrap().len(), MAX_AGENTS_BY_DIDS);

    // Duplicates count toward the cap: it bounds the reply, not the lookups.
    let over: Vec<&str> = vec!["did:key:same"; MAX_AGENTS_BY_DIDS + 1];
    let err = call("agent.byDIDs", json!({ "dids": over }), admin_ctx())
        .await
        .expect_err("over the cap");
    assert_eq!(err.code, 400);
}

#[tokio::test]
async fn expressions_get_many_rejects_more_than_the_cap() {
    use crate::api::expressions_ws::MAX_EXPRESSIONS_GET_MANY;
    init_agent();
    // URLs that do not parse resolve to `null` without a language lookup.
    let at_cap: Vec<String> = (0..MAX_EXPRESSIONS_GET_MANY)
        .map(|i| format!("not-an-expression-url-{i}"))
        .collect();
    let reply = call("expression.getMany", json!({ "urls": at_cap }), admin_ctx())
        .await
        .expect("the cap itself is allowed");
    assert_eq!(reply.as_array().unwrap().len(), MAX_EXPRESSIONS_GET_MANY);

    // Duplicates count toward the cap: it bounds the reply, not the lookups.
    let over: Vec<&str> = vec!["not-an-expression-url"; MAX_EXPRESSIONS_GET_MANY + 1];
    let err = call("expression.getMany", json!({ "urls": over }), admin_ctx())
        .await
        .expect_err("over the cap");
    assert_eq!(err.code, 400);
    assert!(err.message.contains("the limit is"), "{}", err.message);
}

#[tokio::test]
async fn shapes_links_param_adds_the_shape_node_links() {
    let p = registered_perspective(&[("Todo", TODO_SDNA)]).await;
    let plain = call("perspective.shapes", json!({ "uuid": p.0 }), admin_ctx())
        .await
        .unwrap();
    assert!(plain[0].get("links").is_none(), "no links unasked");
    let explicit_false = call(
        "perspective.shapes",
        json!({ "uuid": p.0, "links": false }),
        admin_ctx(),
    )
    .await
    .unwrap();
    assert_eq!(explicit_false, plain);

    let with = call(
        "perspective.shapes",
        json!({ "uuid": p.0, "names": ["Todo"], "links": true }),
        admin_ctx(),
    )
    .await
    .unwrap();
    let mut without_links = with[0].clone();
    let links = without_links
        .as_object_mut()
        .unwrap()
        .remove("links")
        .expect("links asked for");
    assert_eq!(without_links, plain[0], "the rest of the entry is the same");
    let node_shape = plain[0]["shape"]["node_shape_uri"].as_str().unwrap();
    assert!(
        links
            .as_array()
            .unwrap()
            .iter()
            .any(|l| l["data"]["source"] == node_shape),
        "a link of the node shape {node_shape}: {links}"
    );
    assert!(
        links[0]["proof"].is_object(),
        "LinkExpressions, as perspective.get answers"
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn flows_rpc_answers_the_flow_in_the_sdk_form() {
    use crate::perspectives::shacl_parser::parse_flow_to_links;
    use crate::types::{Link, LinkStatus};

    let (mut perspective, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let flow = json!({
        "name": "Todo",
        "namespace": "todo://",
        "states": [{ "name": "ready", "value": 0.0 }, { "name": "done", "value": 1.0 }],
        "transitions": [
            { "action_name": "Finish", "from_state": "ready", "to_state": "done", "actions": [] }
        ],
    })
    .to_string();
    let mut links = parse_flow_to_links(&flow, "Todo").unwrap();
    links.push(Link {
        source: ad4m_literal::Literal::from_string("Todo".into())
            .to_url()
            .unwrap(),
        predicate: Some("ad4m://flow_uri".into()),
        target: "todo://TodoFlow".into(),
    });
    for link in links {
        perspective
            .add_link(link, LinkStatus::Local, None, &ctx)
            .await
            .unwrap();
    }
    let uuid = perspective.persisted.load().uuid.clone();
    crate::perspectives::register_perspective(uuid.clone(), perspective);
    let p = Registered(uuid);

    let all = call("perspective.flows", json!({ "uuid": p.0 }), admin_ctx())
        .await
        .unwrap();
    let named = call(
        "perspective.flows",
        json!({ "uuid": p.0, "names": ["Todo", "Unknown"] }),
        admin_ctx(),
    )
    .await
    .unwrap();
    assert_eq!(all, named);
    assert_eq!(all[0]["name"], "Todo");
    assert_eq!(all[0]["flow"]["transitions"][0]["actionName"], "Finish");
    assert_eq!(all[0]["flow"]["states"][1]["name"], "done");
    let none = call(
        "perspective.flows",
        json!({ "uuid": p.0, "names": ["Unknown"] }),
        admin_ctx(),
    )
    .await
    .unwrap();
    assert_eq!(none, json!([]));
    let err = call("perspective.flows", json!({ "uuid": p.0 }), no_cap_ctx())
        .await
        .expect_err("no capability");
    assert_eq!(err.code, 403);
}
