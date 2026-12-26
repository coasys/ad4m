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
  "properties": [
    {"path":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","name":"rdfType","default_value":"test://Todo","max_count":1,"writable":false},
    {"path":"test://title","name":"title","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true}
  ]
}"#;

pub(crate) const NOTE_SDNA: &str = r#"{
  "target_class": "test://Note",
  "properties": [
    {"path":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","name":"rdfType","default_value":"test://Note","max_count":1,"writable":false},
    {"path":"test://body","name":"body","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true}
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
  "properties": [
    {"path":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","name":"rdfType","default_value":"test://Tag","max_count":1,"writable":false},
    {"path":"test://label","name":"label","datatype":"xsd:string","min_count":1,"max_count":1,"writable":true}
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

// ── perspective.getShacl ────────────────────────────────────────────────

/// A class whose flag value is one particular instance.
const PINNED_SDNA: &str = r#"{
  "target_class": "test://Pinned",
  "properties": [
    {"path":"test://pins","name":"pins","has_value":"test://todo1","max_count":1}
  ]
}"#;

/// The graph holds the shapes, the flows and the lenses with their parts, and
/// no instance data, also not the instance a shape names as a value.
#[tokio::test]
async fn get_shacl_returns_shapes_and_flows_as_triples() {
    let p = registered_perspective(&[("Todo", TODO_SDNA), ("Pinned", PINNED_SDNA)]).await;
    let add = |source: &str, predicate: &str, target: &str| {
        call(
            "perspective.mutate",
            json!({ "uuid": p.0, "ops": [{ "op": "addLink", "link": { "source": source, "predicate": predicate, "target": target } }] }),
            admin_ctx(),
        )
    };
    let rdf_type = "http://www.w3.org/1999/02/22-rdf-syntax-ns#type";
    add("test://flow", rdf_type, "ad4m://Flow").await.unwrap();
    add("test://flow", "ad4m://hasState", "test://open")
        .await
        .unwrap();
    add("test://open", "ad4m://stateName", "literal:string:open")
        .await
        .unwrap();
    add("test://flow", "ad4m://hasTransition", "test://close")
        .await
        .unwrap();
    add("test://close", "ad4m://actionName", "literal:string:Close")
        .await
        .unwrap();
    let view = "https://hexafield.github.io/ns/view#";
    add("test://lens", rdf_type, &format!("{view}Lens"))
        .await
        .unwrap();
    add("test://lens", &format!("{view}column"), "test://column")
        .await
        .unwrap();
    add("test://column", &format!("{view}order"), "literal:number:1")
        .await
        .unwrap();
    add("test://todo1", rdf_type, "test://Todo").await.unwrap();
    // A part that is no IRI is named, not read: pasted into the next query it
    // would fail the call, or widen the query to the whole perspective.
    for bad in ["test://a b", "test://x> } ?s ?p ?o . VALUES ?z { <test://z"] {
        add("test://lens", &format!("{view}column"), bad)
            .await
            .unwrap();
    }
    add("test://todo1", "test://title", "literal:string:secret")
        .await
        .unwrap();

    let graph = call("perspective.getShacl", json!({ "uuid": p.0 }), admin_ctx())
        .await
        .unwrap();
    let graph = graph.as_array().expect("triples");
    let has = |s: &str, p: &str| {
        graph
            .iter()
            .any(|t| t["subject"]["value"] == s && t["predicate"]["value"] == p)
    };
    assert!(has("test://Todo", "ad4m://shape"), "{graph:?}");
    assert!(
        graph.iter().any(
            |t| t["predicate"]["value"] == "http://www.w3.org/ns/shacl#path"
                && t["object"] == json!({ "type": "uri", "value": "test://title" })
        ),
        "the property shape is part of the graph: {graph:?}"
    );
    assert!(has("test://open", "ad4m://stateName"), "{graph:?}");
    assert!(has("test://close", "ad4m://actionName"), "{graph:?}");
    assert!(
        has("test://column", &format!("{view}order")),
        "the lens and its part: {graph:?}"
    );
    assert!(
        graph.iter().any(|t| t["object"]["value"] == "test://todo1"),
        "the flag value is named: {graph:?}"
    );
    assert!(
        graph
            .iter()
            .all(|t| t["subject"]["value"] != "test://todo1"),
        "instance data is not part of the graph: {graph:?}"
    );

    let err = call(
        "perspective.getShacl",
        json!({ "uuid": p.0, "names": [] }),
        admin_ctx(),
    )
    .await
    .expect_err("unknown params");
    assert_eq!(err.code, 400);
    let err = call("perspective.getShacl", json!({ "uuid": p.0 }), no_cap_ctx())
        .await
        .expect_err("no capability");
    assert_eq!(err.code, 403);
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
    let rdf_type = stored["properties"]
        .as_array()
        .expect("properties")
        .iter()
        .find(|p| p["name"] == "rdfType")
        .expect("rdfType");
    assert_eq!(
        rdf_type["default_value"], todo["properties"][0]["default_value"],
        "{stored}"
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
