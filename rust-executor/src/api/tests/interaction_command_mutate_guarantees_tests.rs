//! Entry-point regressions for shared mutation guarantees.
use super::*;

async fn scalar_tags(stages: Vec<Value>) {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][3]["datatype"] = json!("xsd:string");
    shape["properties"][3]["adder"] = shape["properties"][1]["setter"].clone();
    shape["properties"][3]["remover"] = shape["properties"][1]["setter"].clone();
    let p = mount_thing_perspective(&shape.to_string()).await;
    let mut ops = vec![
        json!({"op":"create","class":"MountThing","id":"test://temporary","values":{"title":"a"}}),
    ];
    for stage in stages {
        let mut op = json!({"op":"update","class":"MountThing","id":"test://temporary"});
        op.as_object_mut()
            .unwrap()
            .extend(stage.as_object().unwrap().clone());
        ops.push(op);
    }
    let result = rpc("perspective.mutate", json!({"uuid":p.0,"ops":ops}))
        .await
        .unwrap();
    assert_eq!(result["ids"][0], format!("{lang}://t1"));
    let served = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    for write in &served.as_array().unwrap()[1..] {
        assert_eq!(
            write["params"]["tags"],
            json!(["test://temporary"]),
            "{served}"
        );
    }
}

#[tokio::test]
async fn scalar_collection_set_preserves_alias_text() {
    scalar_tags(vec![json!({"set":{"tags":["test://temporary"]}})]).await;
}

#[tokio::test]
async fn scalar_collection_add_preserves_alias_text() {
    scalar_tags(vec![json!({"add":{"tags":["test://temporary"]}})]).await;
}

#[tokio::test]
async fn scalar_collection_remove_preserves_alias_text() {
    scalar_tags(vec![json!({"remove":{"tags":["test://temporary"]}})]).await;
}

#[tokio::test]
async fn fixed_endpoint_does_not_make_required_membership_fresh() {
    let (lang, p, id) = m1b_collection_fixture(true).await;
    interact(
        &format!("{lang}://project"),
        "outsideChange",
        json!({"address":"t1","data":{"children":["test://sole","test://second"]}}),
    )
    .await
    .unwrap();
    let mut perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    perspective
        .add_link(
            crate::types::Link {
                source: id.clone(),
                predicate: Some("mounttest://child".into()),
                target: "test://second".into(),
            },
            crate::types::LinkStatus::Local,
            None,
            &crate::agent::AgentContext::main_agent(),
        )
        .await
        .unwrap();
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][4]["min_count"] = json!(1);
    shape["properties"][4]["remover"] = json!([{"action": "interact","source":format!("{lang}://project"),"predicate":"removeChildren","target":"{\"id\":\"t1\"}"}]);
    perspective
        .register_shape_json(
            &shape.to_string(),
            &crate::agent::AgentContext::main_agent(),
        )
        .await
        .unwrap();
    perspective
        .hold_interaction_purposes(&shape.to_string())
        .await;
    let result = rpc(
        "perspective.mutate",
        json!({"uuid":p.0,"ops":[
            {"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]}},
            {"op":"update","class":"MountThing","id":id,"remove":{"children":["test://second"]}}
        ]}),
    )
    .await;
    let served = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    assert_eq!(
        served.as_array().unwrap().len(),
        2,
        "only the seeded create and first removal may run: {result:?}, {served}"
    );
    let error = result.unwrap_err();
    assert!(error.1.contains("not safe to repeat"), "{error:?}");
    assert!(error.1.contains("authoritative membership"), "{error:?}");
    let snapshot = crate::languages::LanguageController::global_instance()
        .mount_snapshot(&lang, &crate::agent::AgentContext::main_agent())
        .await
        .unwrap();
    assert_eq!(
        snapshot.entries[0].data["children"],
        json!(["test://second"])
    );
}

#[tokio::test]
async fn alias_preflight_registers_the_first_hardwired_class() {
    let p = mount_thing_perspective(r#"{
        "target_class":"test://Ordinary",
        "constructor_actions":[{"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"test://Ordinary"}],
        "properties":[{"name":"type","path":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","has_value":"test://Ordinary","min_count":1,"max_count":1}]
    }"#).await;
    let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    assert!(perspective.get_shape("ad4m://FlowInstance").is_err());
    let result = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[
        {"op":"create","class":"test://Ordinary","id":"test://ordinary"},
        {"op":"create","class":"ad4m://FlowInstance","id":"test://flow","values":{"flowUri":"test://definition","subject":"test://ordinary"}}
    ]})).await.unwrap();
    assert_eq!(result["ids"], json!(["test://ordinary", "test://flow"]));
    assert!(perspective.get_shape("ad4m://FlowInstance").is_ok());
    let links = perspective
        .get_links(&crate::types::LinkQuery {
            source: Some("test://flow".into()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert!(
        links.iter().any(
            |link| link.data.predicate.as_deref() == Some("ad4m://flow/base")
                && link.data.target == "test://ordinary"
        ),
        "{links:?}"
    );
}

pub(super) fn tool_handler() -> crate::mcp::tools::Ad4mMcpHandler {
    crate::mcp::tools::Ad4mMcpHandler::new(
        crate::mcp::server::McpContext::new(
            Some("test-admin".into()),
            crate::agent::capabilities::ListenerReach::Loopback,
            false,
        )
        .with_token("test-admin"),
    )
}

#[tokio::test]
async fn mcp_required_collection_cannot_lose_its_last_member() {
    let (lang, p, id) = m1b_collection_fixture(true).await;
    let result = tool_handler().instance_remove_from_collection(rmcp::handler::server::wrapper::Parameters(
        serde_json::from_value(json!({"perspective_id":p.0,"class_name":"MountThing","base_uri":id,"collection":"children","item_uri":"test://sole"})).unwrap()
    )).await;
    let result: Value = serde_json::from_str(&result).unwrap();
    assert!(result["error"].is_string(), "{result}");
    assert_eq!(
        interaction_count(&lang).await,
        1,
        "the forbidden remover ran"
    );
}

#[tokio::test]
async fn harness_required_collection_cannot_lose_its_last_member() {
    let (lang, p, id) = m1b_collection_fixture(true).await;
    let result = tool_handler().call_tool_by_name("instance_remove_from_collection", json!({"perspective_id":p.0,"class_name":"MountThing","base_uri":id,"collection":"children","item_uri":"test://sole"})).await.unwrap();
    let result: Value = serde_json::from_str(&result).unwrap();
    assert!(result["error"].is_string(), "{result}");
    assert_eq!(
        interaction_count(&lang).await,
        1,
        "the forbidden remover ran"
    );
}

async fn create_tool(harness: bool, args: Value) -> Value {
    let handler = tool_handler();
    let text = if harness {
        handler
            .call_tool_by_name("instance_create", args)
            .await
            .unwrap()
    } else {
        handler
            .instance_create(rmcp::handler::server::wrapper::Parameters(
                serde_json::from_value(args).unwrap(),
            ))
            .await
    };
    serde_json::from_str(&text).unwrap()
}

async fn parent_preflight(harness: bool) {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][4]["adder"] = json!([
        {"action": "interact","source":"this","predicate":"update","target":"{}"},
        {"action":"addLink","source":"this","predicate":"mounttest://child","target":"value"}
    ]);
    let p = mount_thing_perspective(&shape.to_string()).await;
    mirror_flag(&p, &format!("{lang}://parent")).await;
    let result = create_tool(harness, json!({"perspective_id":p.0,"class_name":"MountThing","properties":{"title":"child"},"parent":format!("{lang}://parent")})).await;
    assert!(result["error"].is_string(), "{result}");
    assert_eq!(
        interaction_count(&lang).await,
        0,
        "constructor must wait for parent preflight: {result}"
    );
}

#[tokio::test]
async fn mcp_create_preflights_parent() {
    parent_preflight(false).await;
}
#[tokio::test]
async fn harness_create_preflights_parent() {
    parent_preflight(true).await;
}

async fn create_partial_effects(harness: bool, throw_in_constructor: bool) {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    if throw_in_constructor {
        shape["constructor_actions"][0]["target"] = json!("{\"failAfterWrite\":true}");
    } else {
        shape["properties"][4]["adder"] = json!([{ "action": "interact", "source":"this", "predicate":"update", "target":"{\"fail\":\"parent failure\"}" }]);
    }
    let p = mount_thing_perspective(&shape.to_string()).await;
    interact(
        &format!("{lang}://class/MountThing"),
        "create",
        json!({"title":"parent"}),
    )
    .await
    .unwrap();
    let parent = format!("{lang}://t1");
    mirror_flag(&p, &parent).await;
    let result = create_tool(harness, json!({"perspective_id":p.0,"class_name":"MountThing","properties":{"title":"child"},"parent":parent})).await;
    let error = result["error"].as_str().unwrap();
    assert!(error.contains("not safe to repeat"), "{result}");
    assert!(
        error.contains("No staged graph writes were published"),
        "{result}"
    );
    assert!(!error.contains("nothing was created"), "{result}");
    if !throw_in_constructor {
        assert!(
            error.contains(&format!("{lang}://t2")),
            "lost minted id: {result}"
        );
    }
    let snapshot = crate::languages::LanguageController::global_instance()
        .mount_snapshot(&lang, &crate::agent::AgentContext::main_agent())
        .await
        .unwrap();
    assert_eq!(
        snapshot.entries.len(),
        2,
        "external create persists after failure"
    );
    let links = crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .get_links(&crate::types::LinkQuery {
            source: Some(parent),
            predicate: Some("mounttest://child".into()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert!(links.is_empty(), "failed parent writes must not publish");
}

#[tokio::test]
async fn mcp_create_reports_minted_partial_effects() {
    create_partial_effects(false, false).await;
}
#[tokio::test]
async fn harness_create_reports_minted_partial_effects() {
    create_partial_effects(true, false).await;
}
#[tokio::test]
async fn mcp_constructor_that_writes_then_throws_reports_partial_effects() {
    create_partial_effects(false, true).await;
}
#[tokio::test]
async fn harness_constructor_that_writes_then_throws_reports_partial_effects() {
    create_partial_effects(true, true).await;
}
