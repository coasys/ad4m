//! Review regressions against the real mutation handler and socket dispatcher.
use super::*;

fn graph_shape() -> Value {
    json!({
        "target_class":"test://Card",
        "constructor_actions":[{"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"test://Card"}],
        "properties":[
            {"name":"type","path":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","has_value":"test://Card","min_count":1,"max_count":1},
            {"name":"featured","path":"test://featured","node_kind":"IRI","relation_kind":"hasOne","max_count":1,"writable":true,
             "setter":[{"action":"setSingleTarget","source":"this","predicate":"test://featured","target":"value"}]}
        ]
    })
}

#[tokio::test]
async fn blank_create_ids_do_not_replace_relation_clears() {
    let p = mount_thing_perspective(&graph_shape().to_string()).await;
    for blank in ["", "   "] {
        let parent = format!("test://parent{}", blank.len());
        rpc(
            "perspective.mutate",
            json!({"uuid":p.0,"ops":[
                {"op":"create","class":"Card","id":parent,"values":{"featured":"test://old"}}
            ]}),
        )
        .await
        .unwrap();
        let result = rpc(
            "perspective.mutate",
            json!({"uuid":p.0,"ops":[
                {"op":"create","class":"Card","id":blank},
                {"op":"update","class":"Card","id":parent,"set":{"featured":""}}
            ]}),
        )
        .await
        .unwrap();
        assert!(!result["ids"][0].as_str().unwrap().trim().is_empty());
        let links = crate::perspectives::get_perspective(&p.0)
            .unwrap()
            .get_links(&crate::types::LinkQuery {
                source: Some(parent),
                predicate: Some("test://featured".into()),
                ..Default::default()
            })
            .await
            .unwrap();
        assert!(links.is_empty(), "clear became a reference: {links:?}");
    }
}

#[tokio::test]
async fn parented_create_resolves_class_casing() {
    let p = mount_thing_perspective(&graph_shape().to_string()).await;
    let result = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[
        {"op":"create","class":"card","id":"test://child","parent":{"id":"test://parent","predicate":"test://child"}}
    ]})).await.unwrap();
    assert_eq!(result["ids"], json!(["test://child"]));
    let links = crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .get_links(&crate::types::LinkQuery {
            source: Some("test://parent".into()),
            predicate: Some("test://child".into()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(links.len(), 1);
    assert_eq!(links[0].data.target, "test://child");
}

#[tokio::test]
async fn required_collection_accepts_interaction_set_with_link_remove() {
    let (lang, p, id) = m1b_collection_fixture(true).await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][4]["min_count"] = json!(1);
    shape["properties"][4]["setter"] = shape["properties"][1]["setter"].clone();
    crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .register_shape_json(
            &shape.to_string(),
            &crate::agent::AgentContext::main_agent(),
        )
        .await
        .unwrap();
    crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .hold_interaction_purposes(&shape.to_string())
        .await;
    // Without a replacement, removing the last member still fails before any call.
    let refused = rpc(
        "perspective.mutate",
        json!({"uuid":p.0,"ops":[
            {"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]}}
        ]}),
    )
    .await
    .unwrap_err();
    assert!(refused.1.contains("missingRequired"), "{refused:?}");
    assert_eq!(interaction_count(&lang).await, 1);
    rpc("perspective.mutate", json!({"uuid":p.0,"ops":[
        {"op":"update","class":"MountThing","id":id,"set":{"children":["test://replacement"]},"remove":{"children":["test://sole"]}}
    ]})).await.unwrap();
    let snapshot = crate::languages::LanguageController::global_instance()
        .mount_snapshot(&lang, &crate::agent::AgentContext::main_agent())
        .await
        .unwrap();
    assert_eq!(
        snapshot.entries[0].data["children"],
        json!(["test://replacement"])
    );
    assert_eq!(interaction_count(&lang).await, 2);
}

#[tokio::test]
async fn changed_collection_action_cannot_silently_drop_members() {
    let (lang, p, id) = m1b_collection_fixture(false).await;
    let shape = mount_thing_shape(&lang).await;
    let mut other = crate::perspectives::get_perspective(&p.0).unwrap();
    let perspective = other.clone();
    *perspective.read_gap_hook.lock().unwrap() = Some(Box::new(move || {
        Box::pin(async move {
            other
                .register_shape_json(&shape, &crate::agent::AgentContext::main_agent())
                .await
                .unwrap();
            other.hold_interaction_purposes(&shape).await;
        })
    }));
    let result = rpc(
        "perspective.mutate",
        json!({"uuid":p.0,"ops":[
            {"op":"update","class":"MountThing","id":id,"add":{"children":["test://new"]}}
        ]}),
    )
    .await;
    assert!(
        result.is_err(),
        "changed interaction command silently succeeded: {result:?}"
    );
    assert_eq!(interaction_count(&lang).await, 1);
    let snapshot = crate::languages::LanguageController::global_instance()
        .mount_snapshot(&lang, &crate::agent::AgentContext::main_agent())
        .await
        .unwrap();
    assert_eq!(snapshot.entries[0].data["children"], json!(["test://sole"]));
}

#[tokio::test]
async fn multiple_constructor_interactions_are_refused_before_minting() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    let second = shape["constructor_actions"][0].clone();
    shape["constructor_actions"]
        .as_array_mut()
        .unwrap()
        .push(second);
    let p = mount_thing_perspective(&shape.to_string()).await;
    let result = rpc("perspective.mutate", create_params(&p.0)).await;
    assert!(
        result.is_err(),
        "two constructors returned success: {result:?}"
    );
    assert_eq!(interaction_count(&lang).await, 0);
    assert!(crate::languages::LanguageController::global_instance()
        .mount_snapshot(&lang, &crate::agent::AgentContext::main_agent())
        .await
        .unwrap()
        .entries
        .is_empty());
}

async fn gate_script(lang: &str, script: &str) -> String {
    crate::languages::LanguageController::global_instance()
        .call_language(
            lang,
            script,
            crate::agent::AgentContext::main_agent(),
            crate::languages::language_runtime::CallKind::Concurrent,
        )
        .await
        .unwrap()
}

#[tokio::test]
async fn cancel_during_constructor_keeps_the_minted_result() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["constructor_actions"][0]["target"] = json!(r#"{"waitForRelease":true}"#);
    let p = mount_thing_perspective(&shape.to_string()).await;
    let (tx, mut replies) = tokio::sync::mpsc::unbounded_channel();
    let conn = crate::api::ws_rpc::Connection::new(Arc::new(build_handler_map()), admin_ctx(), tx);
    conn.handle_text(
        &json!({"id":"create","type":"perspective.mutate","params":create_params(&p.0)})
            .to_string(),
    )
    .await;
    tokio::time::timeout(std::time::Duration::from_secs(10), async {
        while gate_script(&lang, "Boolean(globalThis.__mountCreateResume)").await != "true" {
            tokio::time::sleep(std::time::Duration::from_millis(10)).await;
        }
    })
    .await
    .expect("constructor reached its gate");
    conn.handle_text(
        &json!({"id":"cancel","type":"request.cancel","params":{"targetId":"create"}}).to_string(),
    )
    .await;
    let first: Value = serde_json::from_str(&replies.recv().await.unwrap()).unwrap();
    assert_eq!(first["id"], "cancel");
    // Release only after the cancel reply: the constructor was still in flight at cancellation.
    gate_script(
        &lang,
        "(() => { globalThis.__mountCreateResume(); return true; })()",
    )
    .await;
    let reply: Value = serde_json::from_str(
        &tokio::time::timeout(std::time::Duration::from_secs(10), replies.recv())
            .await
            .unwrap()
            .unwrap(),
    )
    .unwrap();
    assert_eq!(
        reply["result"]["ids"],
        json!([format!("{lang}://t1")]),
        "{reply}"
    );
    assert_eq!(interaction_count(&lang).await, 1);
}

#[tokio::test]
async fn cancel_before_dispatch_does_not_mint() {
    let lang = load_mount_test_language().await;
    let p = mount_thing_perspective(&mount_thing_shape(&lang).await).await;
    let (tx, mut replies) = tokio::sync::mpsc::unbounded_channel();
    let conn = crate::api::ws_rpc::Connection::new(Arc::new(build_handler_map()), admin_ctx(), tx);
    // Neither handle_text call yields to the spawned handler on this current-thread test.
    conn.handle_text(
        &json!({"id":"create","type":"perspective.mutate","params":create_params(&p.0)})
            .to_string(),
    )
    .await;
    conn.handle_text(
        &json!({"id":"cancel","type":"request.cancel","params":{"targetId":"create"}}).to_string(),
    )
    .await;
    let mut reply = Value::Null;
    for _ in 0..2 {
        let value: Value = serde_json::from_str(&replies.recv().await.unwrap()).unwrap();
        if value["id"] == "create" {
            reply = value;
        }
    }
    assert_eq!(reply["error"]["code"], 499, "{reply}");
    assert_eq!(interaction_count(&lang).await, 0);
}
