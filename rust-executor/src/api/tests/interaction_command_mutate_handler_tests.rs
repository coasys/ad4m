//! Review regressions through the public mutation handler.
use super::*;
use crate::languages::mount_tests::load_counting_resolve_language;

async fn admission_before_resolution(abstract_update: bool, caller_batch: bool) {
    let lang = load_mount_test_language().await;
    let resolver = load_counting_resolve_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    let id = format!("{lang}://t1");
    let link_setter = json!([{"action":"setSingleTarget","source":"this","predicate":"test://resolved","target":"value"}]);
    if !abstract_update {
        shape["constructor_actions"] = json!([{"action":"addLink","source":"this","predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"mounttest://MountThing"}]);
        shape["properties"][2]["setter"] = link_setter.clone();
        shape["properties"][2]["resolve_language"] = json!(resolver);
    }
    let p = mount_thing_perspective(&shape.to_string()).await;
    if abstract_update {
        interact(
            &format!("{lang}://class/MountThing"),
            "create",
            json!({"title":"old"}),
        )
        .await
        .unwrap();
        mirror_flag(&p, &id).await;
        let mut other = shape.clone();
        other["target_class"] = json!("test://Other");
        other["properties"][0]["has_value"] = json!("test://Other");
        other["properties"][1]["setter"] = link_setter;
        other["properties"][1]["resolve_language"] = json!(resolver);
        let mut perspective = crate::perspectives::get_perspective(&p.0).unwrap();
        perspective
            .register_shape_json(
                &other.to_string(),
                &crate::agent::AgentContext::main_agent(),
            )
            .await
            .unwrap();
        perspective
            .hold_interaction_purposes(&other.to_string())
            .await;
        rpc("perspective.addLink", json!({"uuid":p.0,"link":{"source":id,"predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"test://Other"}})).await.unwrap();
    }
    let op = if abstract_update {
        json!({"op":"update","class":"ad4m://TextContent","id":id,"set":{"text":"new"}})
    } else {
        json!({"op":"create","class":"MountThing","id":id,"values":{"title":"new","done":"resolve me"}})
    };
    let mut params = json!({"uuid":p.0,"ops":[op]});
    let ctx = if caller_batch {
        let batch = crate::perspectives::get_perspective(&p.0)
            .unwrap()
            .create_batch()
            .await;
        params["batch"] = json!(batch);
        admin_ctx()
    } else {
        Arc::new(RequestContext::app_for_test(vec![
            perspective_update_capability(vec!["*".into()]),
        ]))
    };
    let before = interaction_count(&lang).await;
    let err = rpc_as(ctx, "perspective.mutate", params).await.unwrap_err();
    assert!(
        err.1.contains(if caller_batch {
            "cannot run inside a batch"
        } else {
            "expression:update"
        }),
        "{err:?}"
    );
    assert_eq!(
        interact(&format!("{resolver}://project"), "count", json!({}))
            .await
            .unwrap(),
        json!(0),
        "refused write created an expression"
    );
    assert_eq!(interaction_count(&lang).await, before);
}

#[tokio::test]
async fn create_checks_grant_before_resolving() {
    admission_before_resolution(false, false).await;
}
#[tokio::test]
async fn create_checks_batch_before_resolving() {
    admission_before_resolution(false, true).await;
}
#[tokio::test]
async fn abstract_update_checks_grant_before_resolving() {
    admission_before_resolution(true, false).await;
}
#[tokio::test]
async fn abstract_update_checks_batch_before_resolving() {
    admission_before_resolution(true, true).await;
}

#[tokio::test]
async fn destructors_keep_distinct_params_and_deduplicate_identical_interactions() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    let action = |component: &str| json!({"action": "interact","source":"this","predicate":"update","target":json!({"component":component}).to_string()});
    shape["destructor_actions"] = json!([action("a")]);
    let p = mount_thing_perspective(&shape.to_string()).await;
    let id = rpc("perspective.mutate", create_params(&p.0))
        .await
        .unwrap()["ids"][0]
        .as_str()
        .unwrap()
        .to_string();
    mirror_flag(&p, &id).await;
    shape["target_class"] = json!("test://Other");
    shape["properties"][0]["has_value"] = json!("test://Other");
    shape["destructor_actions"] = json!([action("a"), action("b")]);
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
    rpc(
        "perspective.addLink",
        json!({"uuid":p.0,"link":{"source":id,"predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type","target":"test://Other"}}),
    )
    .await
    .unwrap();
    rpc(
        "perspective.mutate",
        json!({"uuid":p.0,"ops":[{"op":"delete","class":"ad4m://TextContent","id":id}]}),
    )
    .await
    .unwrap();
    let served = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    let params: Vec<_> = served
        .as_array()
        .unwrap()
        .iter()
        .filter(|c| c["name"] == "update")
        .map(|c| c["params"].clone())
        .collect();
    assert_eq!(
        params,
        vec![json!({"component":"a"}), json!({"component":"b"})]
    );
}

#[tokio::test]
async fn empty_constructor_address_is_not_an_instance_id() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["constructor_actions"][0]["target"] = json!(r#"{"emptyAddress":true}"#);
    let p = mount_thing_perspective(&shape.to_string()).await;
    let err = build_handler_map()
        .dispatch("perspective.mutate", create_params(&p.0), admin_ctx())
        .await
        .unwrap_err();
    assert!(err.message.contains("empty address"), "{err:?}");
    let data = err.data.unwrap();
    assert_eq!(data["kind"], "partialEffects");
    assert_eq!(data["mintedIds"], json!([]));
    assert_eq!(interaction_count(&lang).await, 1);
}

#[tokio::test]
async fn later_constructor_failure_preserves_the_first_minted_id() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["target_class"] = json!("test://Failing");
    shape["constructor_actions"][0]["target"] = json!(r#"{"fail":"second constructor"}"#);
    let p = mount_thing_perspective(&mount_thing_shape(&lang).await).await;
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
    let err = build_handler_map()
        .dispatch(
            "perspective.mutate",
            json!({"uuid":p.0,"ops":[
                {"op":"create","class":"MountThing","values":{"title":"first"}},
                {"op":"create","class":"Failing","values":{"title":"second"}}
            ]}),
            admin_ctx(),
        )
        .await
        .unwrap_err();
    let data = err.data.unwrap();
    assert_eq!(data["kind"], "partialEffects");
    assert_eq!(data["mintedIds"], json!([format!("{lang}://t1")]));
    assert_eq!(interaction_count(&lang).await, 2);
}

#[tokio::test]
async fn dynamic_create_uses_minted_id_for_response_and_parent() {
    let lang = load_mount_test_language().await;
    let p = mount_thing_perspective(&mount_thing_shape(&lang).await).await;
    let result = super::mutate_guarantees::tool_handler().handle_dynamic_tool("mountthing_create",
        Some(json!({"perspective_id":p.0,"expression_address":"test://proposed","parent":"test://parent","title":"created"}).as_object().unwrap().clone())
    ).await.unwrap();
    let result = serde_json::to_value(result).unwrap();
    let text = result["content"][0]["text"].as_str().unwrap();
    let answer: Value = serde_json::from_str(text).expect(text);
    let minted = format!("{lang}://t1");
    assert_eq!(answer["expression_address"], minted);
    assert_eq!(answer["added_to_parent"], true);
    let links = crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .get_links(&crate::types::LinkQuery {
            source: Some("test://parent".into()),
            predicate: Some("ad4m://has_child".into()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(links.len(), 1);
    assert_eq!(links[0].data.target, minted);
}
