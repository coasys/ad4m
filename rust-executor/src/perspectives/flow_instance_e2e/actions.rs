//! `perspective.flowActions`, and the rule behind it: a move the executor did
//! not offer changes nothing. Each test drives the real WS-RPC handlers; the
//! acceptance runs again through the MCP tools.

use super::super::flow_evaluator_e2e::seed_fixture;
use super::manual_path::fork_flow;
use super::*;
use crate::agent::capabilities::ListenerReach;
use crate::api::ws_handler::build_handler_map;
use crate::mcp::server::McpContext;
use crate::mcp::tools::flows::{FlowActionsParams, FlowProposeParams};
use crate::mcp::tools::Ad4mMcpHandler;
use crate::types::RequestContext;
use rmcp::handler::server::wrapper::Parameters;
use serde_json::{json, Value};
use std::sync::Arc;

/// The fixture's perspective, registered so RPC and MCP find it by uuid.
struct Registered(String);

impl Registered {
    fn new(f: &Fixture) -> Self {
        let uuid = f.perspective.uuid.clone();
        crate::perspectives::register_perspective(uuid.clone(), f.perspective.clone());
        Registered(uuid)
    }
}

impl Drop for Registered {
    fn drop(&mut self) {
        crate::perspectives::unregister_perspective(&self.0);
    }
}

async fn rpc(p: &Registered, method: &str, mut params: Value) -> Result<Value, (u16, Value)> {
    params["uuid"] = json!(p.0);
    let ctx = Arc::new(RequestContext::operator_for_test());
    build_handler_map()
        .dispatch(method, params, ctx)
        .await
        .map_err(|e| (e.code, e.data.unwrap_or(Value::Null)))
}

fn mcp() -> Ad4mMcpHandler {
    Ad4mMcpHandler::new(
        McpContext::new(Some("test-admin".into()), ListenerReach::Loopback, false)
            .with_token("test-admin"),
    )
}

/// Every link of the perspective, in a stable order.
async fn store(f: &Fixture) -> Vec<String> {
    let mut links: Vec<String> = f
        .perspective
        .get_links(&LinkQuery::default())
        .await
        .expect("get_links")
        .iter()
        .map(|l| serde_json::to_string(l).expect("a link serialises"))
        .collect();
    links.sort();
    links
}

#[tokio::test(flavor = "multi_thread")]
async fn lists_the_open_move_and_a_move_it_did_not_offer_changes_nothing() {
    let f = seed_satisfied_fixture(None).await;
    let p = Registered::new(&f);

    let offered = rpc(&p, "perspective.flowActions", json!({}))
        .await
        .expect("flowActions");
    assert_eq!(
        offered,
        json!([{
            "instance": f.instance_uri,
            "flow": f.flow_uri,
            "subject": f.instances().await[0].subject,
            "action": offered[0]["action"],
            "fromState": "identified",
            "toState": "scoped",
            "terminal": true,
            "refusal": null,
        }])
    );

    let before = store(&f).await;
    let (code, data) = rpc(
        &p,
        "perspective.proposeFlowTransition",
        json!({ "instanceUri": f.instance_uri, "toState": "identified" }),
    )
    .await
    .expect_err("a move that was not offered is refused");
    assert_eq!((code, &data["kind"]), (409, &json!("not-reachable")));

    let reply = mcp()
        .flow_propose(Parameters(FlowProposeParams {
            perspective_id: p.0.clone(),
            instance_uri: f.instance_uri.clone(),
            to_state: "identified".into(),
            rationale: None,
            outputs: None,
        }))
        .await;
    assert!(
        reply.starts_with("Error proposing transition (not-reachable): "),
        "{reply}"
    );
    assert_eq!(store(&f).await, before, "a refused move writes nothing");

    // MCP lists what the RPC lists.
    let listed = mcp()
        .flow_actions(Parameters(FlowActionsParams {
            perspective_id: p.0.clone(),
            base: Some(f.instances().await[0].subject.clone()),
        }))
        .await;
    let listed: Value = serde_json::from_str(&listed).expect("JSON");
    assert_eq!(listed["actions"], offered);

    let elsewhere = rpc(
        &p,
        "perspective.flowActions",
        json!({ "base": "ad4m://task/other" }),
    )
    .await
    .expect("flowActions");
    assert_eq!(elsewhere, json!([]));
    let listed = mcp()
        .flow_actions(Parameters(FlowActionsParams {
            perspective_id: p.0.clone(),
            base: Some("ad4m://task/other".into()),
        }))
        .await;
    let listed: Value = serde_json::from_str(&listed).expect("JSON");
    assert_eq!(listed["actions"], json!([]));

    // The offered move is taken, and the state it led to has no way out.
    rpc(
        &p,
        "perspective.proposeFlowTransition",
        json!({ "instanceUri": f.instance_uri, "toState": "scoped" }),
    )
    .await
    .expect("the offered move is accepted");
    let after = rpc(&p, "perspective.flowActions", json!({}))
        .await
        .expect("flowActions");
    assert_eq!(after, json!([]), "only moves out of the current state");
}

#[tokio::test(flavor = "multi_thread")]
async fn an_unmet_guard_is_listed_as_the_refusal_propose_gives() {
    // `scoped` requires a Task, and this fixture has none.
    let f = seed_fixture(None).await;
    let p = Registered::new(&f);
    let offered = rpc(&p, "perspective.flowActions", json!({}))
        .await
        .expect("flowActions");
    assert_eq!(
        offered[0]["refusal"],
        json!({ "kind": "guard-unmet", "to": "scoped" })
    );

    let before = store(&f).await;
    let (_, data) = rpc(
        &p,
        "perspective.proposeFlowTransition",
        json!({ "instanceUri": f.instance_uri, "toState": "scoped" }),
    )
    .await
    .expect_err("refused");
    assert_eq!(data, offered[0]["refusal"]);
    assert_eq!(store(&f).await, before);
}

#[tokio::test(flavor = "multi_thread")]
async fn a_contested_instance_offers_no_open_move() {
    let mut f = seed_flow(fork_flow(), "start").await;
    f.seed_task(TASK, "Fork the road").await;
    propose(&mut f, "left-1", "start", "left").await;
    propose(&mut f, "right-1", "start", "right").await;
    consensus_pass(&mut f).await;
    let p = Registered::new(&f);

    let offered = rpc(&p, "perspective.flowActions", json!({}))
        .await
        .expect("flowActions");
    let offered = offered.as_array().expect("a list");
    assert!(!offered.is_empty());
    for action in offered {
        assert_eq!(action["refusal"]["kind"], "contested", "{action}");
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn unknown_params_are_refused() {
    let f = seed_satisfied_fixture(None).await;
    let p = Registered::new(&f);
    let (code, _) = rpc(&p, "perspective.flowActions", json!({ "baes": "x" }))
        .await
        .expect_err("a misspelled filter must not list every instance");
    assert_eq!(code, 400);
}
