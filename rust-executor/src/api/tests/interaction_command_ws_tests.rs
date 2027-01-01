//! `perspective.mutate` on a class whose constructor is an `interact`
//! answers the URL the language minted, in `ids` (design §3.3). The interaction
//! runs as the writer and needs `expression:update`.

use std::sync::Arc;

use serde_json::{json, Value};

use crate::agent::capabilities::{perspective_update_capability, EXPRESSION_UPDATE_CAPABILITY};
use crate::api::tests::support::{admin_ctx, Registered};
use crate::api::ws_handler::build_handler_map;
use crate::languages::mount_tests::{interact, load_mount_test_language, mount_thing_shape};
use crate::types::RequestContext;

/// A registered perspective with `shape` as the SDNA of `MountThing`
/// (`registerShapes` names it after its target class `mounttest://MountThing`).
async fn mount_thing_perspective(shape: &str) -> Registered {
    let (mut p, _shapes, ctx) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    p.register_shape_json(shape, &ctx).await.unwrap();
    p.hold_interaction_purposes(shape).await;
    let uuid = p.persisted.load().uuid.clone();
    crate::perspectives::register_perspective(uuid.clone(), p);
    Registered(uuid)
}

async fn rpc(method: &str, params: Value) -> Result<Value, (u16, String)> {
    rpc_as(admin_ctx(), method, params).await
}

async fn rpc_as(
    ctx: Arc<RequestContext>,
    method: &str,
    params: Value,
) -> Result<Value, (u16, String)> {
    build_handler_map()
        .dispatch(method, params, ctx)
        .await
        .map_err(|e| (e.code, e.message))
}

fn create_params(uuid: &str) -> Value {
    json!({
        "uuid": uuid,
        "ops": [{"op": "create", "class": "MountThing", "id": "ignored://id", "values": {"title": "a"}}],
    })
}

/// How many interactions the mount-test language has served.
async fn interaction_count(lang: &str) -> usize {
    interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap()
        .as_array()
        .unwrap()
        .len()
}

#[tokio::test]
async fn mutate_returns_the_url_for_an_interaction_constructor() {
    let lang = load_mount_test_language().await;
    let shape = mount_thing_shape(&lang).await;
    let p = mount_thing_perspective(&shape).await;

    let mut params = create_params(&p.0);
    params["ops"][0]["values"] =
        json!({"title":"a", "tags":["one","two"], "children":["test://kid"]});
    let result = rpc("perspective.mutate", params).await.unwrap();
    assert_eq!(result["ids"], json!([format!("{lang}://t1")]));
    let served = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    assert_eq!(
        served[0]["params"],
        json!({"title":"a", "tags":["one","two"], "children":["test://kid"]})
    );
    assert_eq!(served.as_array().unwrap().len(), 1);
}

#[tokio::test]
async fn mutate_needs_expression_update_for_an_interaction() {
    let lang = load_mount_test_language().await;
    let shape = mount_thing_shape(&lang).await;
    let p = mount_thing_perspective(&shape).await;
    let update = perspective_update_capability(vec!["*".to_string()]);

    // A main-agent app with only the perspective capability: refused
    // before the language is invoked.
    let before = interaction_count(&lang).await;
    let app = Arc::new(RequestContext::app_for_test(vec![update.clone()]));
    let err = rpc_as(app, "perspective.mutate", create_params(&p.0))
        .await
        .unwrap_err();
    assert!(err.1.contains("expression:update"), "{err:?}");
    assert_eq!(
        interaction_count(&lang).await,
        before,
        "the language was invoked"
    );

    // The same app with `expression:update` too: the interaction runs.
    let app = Arc::new(RequestContext::app_for_test(vec![
        update,
        EXPRESSION_UPDATE_CAPABILITY.clone(),
    ]));
    let result = rpc_as(app, "perspective.mutate", create_params(&p.0))
        .await
        .unwrap();
    assert!(result["ids"][0]
        .as_str()
        .is_some_and(|url| url.starts_with(&format!("{lang}://"))));
}

#[tokio::test]
async fn mutate_runs_a_managed_users_interaction_as_that_user() {
    let lang = load_mount_test_language().await;
    let shape = mount_thing_shape(&lang).await;
    let p = mount_thing_perspective(&shape).await;
    let alice = "did:key:z6MkAliceInteractionCommandUser";
    crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .persisted
        .update(|h| h.add_owner(alice))
        .await;

    // Alice owns the perspective and holds every capability an interaction needs:
    // the interaction runs, as Alice.
    let user = Arc::new(RequestContext::user_for_test(
        alice,
        vec![
            perspective_update_capability(vec!["*".to_string()]),
            EXPRESSION_UPDATE_CAPABILITY.clone(),
        ],
    ));
    let result = rpc_as(user, "perspective.mutate", create_params(&p.0))
        .await
        .unwrap();
    assert!(result["ids"][0]
        .as_str()
        .is_some_and(|url| url.starts_with(&format!("{lang}://"))));
    let agents = interact(&format!("{lang}://project"), "agents", json!({}))
        .await
        .unwrap();
    let last_create = agents
        .as_array()
        .unwrap()
        .iter()
        .rev()
        .find(|a| a["what"] == "create")
        .cloned();
    assert_eq!(
        last_create,
        Some(json!({ "what": "create", "agent": alice }))
    );
}

#[tokio::test]
async fn mutate_preserves_a_malformed_constructor_results_address() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["constructor_actions"][0]["target"] = json!(r#"{"malformed":true}"#);
    let p = mount_thing_perspective(&shape.to_string()).await;
    let result = rpc("perspective.mutate", create_params(&p.0))
        .await
        .unwrap();
    assert_eq!(result["ids"], json!([format!("{lang}://t1")]));
    assert_eq!(interaction_count(&lang).await, 1);
}

#[tokio::test]
async fn mutate_reports_a_malformed_constructor_result_without_an_address() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["constructor_actions"][0]["source"] = json!(format!("{lang}://project"));
    shape["constructor_actions"][0]["predicate"] = json!("calls");
    let p = mount_thing_perspective(&shape.to_string()).await;
    let err = rpc("perspective.mutate", create_params(&p.0))
        .await
        .unwrap_err();
    assert!(
        err.1
            .contains("the interaction succeeded but its result was malformed"),
        "{err:?}"
    );
    assert!(err.1.contains("names no address"), "{err:?}");
}

/// The delta applier is not part of interaction commands yet. Seed the mirrored flag as
/// a mount would, so validated updates/deletes and row reads find the record.
async fn mirror_flag(p: &Registered, id: &str) {
    mirror_flag_for(p, id, None).await;
}
async fn mirror_flag_for(p: &Registered, id: &str, viewer: Option<&str>) {
    crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .viewed_as(viewer)
        .add_link(
            crate::types::Link {
                source: id.to_string(),
                predicate: Some("http://www.w3.org/1999/02/22-rdf-syntax-ns#type".into()),
                target: "mounttest://MountThing".into(),
            },
            crate::types::LinkStatus::Local,
            None,
            &crate::agent::AgentContext::main_agent(),
        )
        .await
        .unwrap();
}

#[tokio::test]
async fn mutate_rows_read_the_minted_id() {
    let lang = load_mount_test_language().await;
    let p = mount_thing_perspective(&mount_thing_shape(&lang).await).await;
    let minted = format!("{lang}://t1");
    mirror_flag(&p, &minted).await;
    let mut params = create_params(&p.0);
    params["returns"] = json!({"kind": "rows"});
    let result = rpc("perspective.mutate", params).await.unwrap();
    assert_eq!(result["ids"], json!([minted]));
    assert_eq!(result["rows"][0]["id"], minted);
}

#[tokio::test]
async fn mutate_interactions_are_refused_in_a_callers_batch_before_any_interaction() {
    let lang = load_mount_test_language().await;
    let p = mount_thing_perspective(&mount_thing_shape(&lang).await).await;
    let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    let batch = perspective.create_batch().await;
    let mut params = create_params(&p.0);
    params["batch"] = json!(batch);
    let err = rpc("perspective.mutate", params).await.unwrap_err();
    assert!(err.1.contains("cannot run inside a batch"), "{err:?}");
    assert_eq!(interaction_count(&lang).await, 0);
    perspective.discard_batch(&batch).await;
}

#[tokio::test]
async fn mutate_set_add_remove_and_delete_interact_as_the_writer() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][2]["datatype"] = json!("xsd:boolean");
    let update = shape["properties"][1]["setter"].clone();
    shape["properties"][4]["adder"] = update.clone();
    shape["properties"][4]["remover"] = update;
    let p = mount_thing_perspective(&shape.to_string()).await;
    let id = format!("{lang}://t1");
    // Arrange the language record independently of the create path under test.
    interact(
        &format!("{lang}://class/MountThing"),
        "create",
        json!({"title":"a"}),
    )
    .await
    .unwrap();
    let alice = "did:key:z6MkAliceInteractionCommandUser";
    mirror_flag_for(&p, &id, Some(alice)).await;
    crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .persisted
        .update(|h| h.add_owner(alice))
        .await;
    let user = Arc::new(RequestContext::user_for_test(
        alice,
        vec![
            perspective_update_capability(vec!["*".into()]),
            EXPRESSION_UPDATE_CAPABILITY.clone(),
        ],
    ));
    let denied = Arc::new(RequestContext::user_for_test(
        alice,
        vec![perspective_update_capability(vec!["*".into()])],
    ));
    let ops = [
        json!({"op":"update","class":"MountThing","id":id,"set":{"title":"b","done":true}}),
        json!({"op":"update","class":"MountThing","id":id,"add":{"children":["test://k1","test://k2"]}}),
        json!({"op":"update","class":"ad4m://Container","id":id,"remove":{"children":["test://k1","test://k2"]}}),
        json!({"op":"update","class":"ad4m://TextContent","id":id,"set":{"text":"c"}}),
        json!({"op":"delete","class":"MountThing","id":id}),
    ];
    for op in ops {
        let params = json!({"uuid":p.0,"ops":[op]});
        let before = interaction_count(&lang).await;
        let err = rpc_as(denied.clone(), "perspective.mutate", params.clone())
            .await
            .unwrap_err();
        assert!(err.1.contains("expression:update"), "{err:?}");
        assert_eq!(interaction_count(&lang).await, before);
        let result = rpc_as(user.clone(), "perspective.mutate", params)
            .await
            .unwrap();
        assert_eq!(result["ids"], json!([id]));
    }
    let served = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    assert_eq!(served.as_array().unwrap().len(), 6);
    assert_eq!(served[1]["params"], json!({"title":"b","done":true}));
    assert_eq!(
        served[2]["params"],
        json!({"children":["test://k1","test://k2"]})
    );
    assert_eq!(
        served[3]["params"],
        json!({"children":["test://k1","test://k2"]})
    );
    assert_eq!(served[4]["params"], json!({"title":"c"}));
    assert_eq!(served[5]["name"], "delete");
    let agents = interact(&format!("{lang}://project"), "agents", json!({}))
        .await
        .unwrap();
    let writes: Vec<_> = agents
        .as_array()
        .unwrap()
        .iter()
        .filter(|v| v["what"] == "update" || v["what"] == "delete")
        .collect();
    assert_eq!(writes.len(), 5);
    assert!(writes.iter().all(|v| v["agent"] == alice), "{writes:?}");
}

#[tokio::test]
async fn mutate_link_constructor_dispatches_initial_collection_interactions() {
    let lang = load_mount_test_language().await;
    interact(
        &format!("{lang}://class/MountThing"),
        "create",
        json!({"title":"a"}),
    )
    .await
    .unwrap();
    let id = format!("{lang}://t1");
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["constructor_actions"] = json!([{
        "action":"addLink", "source":"this", "predicate":"http://www.w3.org/1999/02/22-rdf-syntax-ns#type", "target":"mounttest://MountThing", "local":true,
    }]);
    shape["properties"][4]["adder"] = shape["properties"][1]["setter"].clone();
    let p = mount_thing_perspective(&shape.to_string()).await;
    // Every call is on "this": hold the language for the class by hand.
    crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .hold_purpose("calls", &lang, vec!["mounttest://MountThing".to_string()])
        .await;
    let result = rpc(
        "perspective.mutate",
        json!({"uuid":p.0,"ops":[{
            "op":"create", "class":"MountThing", "id":id,
            "values":{"title":"b","tags":["one","two"],"children":["test://kid1","test://kid2"]},
        }]}),
    )
    .await
    .unwrap();
    assert_eq!(result["ids"], json!([id]));
    let served = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    assert_eq!(
        served[1]["params"],
        json!({"title":"b","tags":["one","two"]})
    );
    assert_eq!(
        served[2]["params"],
        json!({"children":["test://kid1","test://kid2"]})
    );
    assert_eq!(served.as_array().unwrap().len(), 3);
    let links = crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .get_links(&crate::types::LinkQuery {
            source: Some(id),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(
        links.len(),
        1,
        "interaction-backed collections must not write membership links"
    );
}

#[tokio::test]
async fn the_shared_validated_create_returns_the_interaction_minted_id() {
    let lang = load_mount_test_language().await;
    let p = mount_thing_perspective(&mount_thing_shape(&lang).await).await;
    let mut perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    let created = crate::perspectives::instances::create(
        &mut perspective,
        &crate::agent::AgentContext::main_agent(),
        crate::perspectives::instances::InstanceCreate {
            class_name: "MountThing".into(),
            properties: Some(json!({"title":"a"}).as_object().unwrap().clone()),
            ..Default::default()
        },
    )
    .await
    .unwrap();
    assert_eq!(created.base_uri, format!("{lang}://t1"));
    assert_eq!(interaction_count(&lang).await, 1);
}

#[tokio::test]
async fn m1b_conflict_after_an_interaction_is_not_safe_to_repeat() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][2]["setter"] = json!([{
        "action":"setSingleTarget", "source":"this", "predicate":"mounttest://done", "target":"value"
    }]);
    let p = mount_thing_perspective(&shape.to_string()).await;
    let perspective = crate::perspectives::get_perspective(&p.0).unwrap();
    let mut other = perspective.clone();
    let minted = format!("{lang}://t1");
    let conflicting = minted.clone();
    *perspective.mutate_gap_hook.lock().unwrap() = Some(Box::new(move || {
        Box::pin(async move {
            other
                .add_link(
                    crate::types::Link {
                        source: conflicting,
                        predicate: Some("mounttest://done".into()),
                        target: "test://concurrent".into(),
                    },
                    crate::types::LinkStatus::Local,
                    None,
                    &crate::agent::AgentContext::main_agent(),
                )
                .await
                .unwrap();
        })
    }));
    // The first op stages a replacing graph write and invokes a setter on a
    // separately seeded language record; the second mints an id before commit.
    interact(
        &format!("{lang}://class/MountThing"),
        "create",
        json!({"title":"a"}),
    )
    .await
    .unwrap();
    mirror_flag(&p, &minted).await;
    let err = build_handler_map().dispatch("perspective.mutate", json!({"uuid":p.0,"ops":[
        {"op":"update","class":"MountThing","id":minted,"set":{"title":"changed","done":"test://ours"}},
        {"op":"create","class":"MountThing","values":{"title":"new"}}
    ]}), admin_ctx()).await.unwrap_err();
    assert_eq!(interaction_count(&lang).await, 3);
    assert!(
        !err.message.to_lowercase().contains("send the call again"),
        "{err:?}"
    );
    assert!(err.message.contains("not safe to repeat"), "{err:?}");
    let data = err.data.unwrap();
    assert_eq!(data["kind"], "partialEffects");
    assert!(data["mintedIds"]
        .as_array()
        .unwrap()
        .contains(&json!(format!("{lang}://t2"))));
}

async fn m1b_alias_result(later: Value) -> (String, Value, Value, Registered) {
    let lang = load_mount_test_language().await;
    let p = mount_thing_perspective(&mount_thing_shape(&lang).await).await;
    let result = rpc(
        "perspective.mutate",
        json!({"uuid":p.0,"ops":[
            {"op":"create","class":"MountThing","id":"test://temporary","values":{"title":"first"}},
            later
        ]}),
    )
    .await
    .unwrap();
    let served = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    (lang, result, served, p)
}

#[tokio::test]
async fn m1b_alias_updates_the_minted_record() {
    let (lang, result, served, _p) = m1b_alias_result(json!({"op":"update","class":"MountThing","id":"test://temporary","set":{"title":"changed"}})).await;
    assert_eq!(
        result["ids"],
        json!([format!("{lang}://t1"), format!("{lang}://t1")])
    );
    assert_eq!(served[1]["address"], "t1");
    assert_eq!(served[1]["params"]["title"], "changed");
}

#[tokio::test]
async fn m1b_alias_deletes_the_minted_record() {
    let (lang, result, served, _p) =
        m1b_alias_result(json!({"op":"delete","class":"MountThing","id":"test://temporary"})).await;
    assert_eq!(result["ids"][1], format!("{lang}://t1"));
    assert_eq!(served[1]["address"], "t1");
    assert_eq!(served[1]["name"], "delete");
}

#[tokio::test]
async fn m1b_alias_rewrites_parent_references() {
    let (lang, _result, _served, p) = m1b_alias_result(json!({"op":"create","class":"MountThing","values":{"title":"child"},"parent":{"id":"test://temporary","relation":"children"}})).await;
    let links = crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .get_links(&crate::types::LinkQuery {
            source: Some(format!("{lang}://t1")),
            predicate: Some("mounttest://child".into()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(links.len(), 1);
    assert_eq!(links[0].data.target, format!("{lang}://t2"));
}

#[tokio::test]
async fn m1b_alias_rewrites_relation_values_but_not_text() {
    let (lang, _result, served, _p) = m1b_alias_result(json!({"op":"create","class":"MountThing","values":{"title":"test://temporary","children":["test://temporary"]}})).await;
    assert_eq!(
        served[1]["params"]["children"],
        json!([format!("{lang}://t1")])
    );
    assert_eq!(served[1]["params"]["title"], "test://temporary");
}

async fn m1b_collection_fixture(required: bool) -> (String, Registered, String) {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][4]["adder"] = shape["properties"][1]["setter"].clone();
    shape["properties"][4]["remover"] = shape["properties"][1]["setter"].clone();
    if required {
        shape["properties"][4]["min_count"] = json!(1);
    }
    let p = mount_thing_perspective(&shape.to_string()).await;
    interact(
        &format!("{lang}://class/MountThing"),
        "create",
        json!({"title":"a","children":["test://sole"]}),
    )
    .await
    .unwrap();
    let id = format!("{lang}://t1");
    mirror_flag(&p, &id).await;
    crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .add_link(
            crate::types::Link {
                source: id.clone(),
                predicate: Some("mounttest://child".into()),
                target: "test://sole".into(),
            },
            crate::types::LinkStatus::Local,
            None,
            &crate::agent::AgentContext::main_agent(),
        )
        .await
        .unwrap();
    (lang, p, id)
}

/// Exercise preflight against the unsigned links the mount engine actually writes.
async fn m2b_mounted_collection() -> (String, Registered, String) {
    let lang = load_mount_test_language().await;
    let (perspective, _, _) =
        crate::perspectives::interpretation_test_support::setup_perspective_no_llm(&[]).await;
    let mut perspective = perspective.viewed_as(Some(&crate::agent::did()));
    perspective
        .set_include_unverified_by_default(true)
        .await
        .unwrap();
    perspective.mount(&lang).await.unwrap();
    let uuid = perspective.persisted.load().uuid.clone();
    crate::perspectives::register_perspective(uuid.clone(), perspective.clone());
    let p = Registered(uuid);
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][4]["min_count"] = json!(1);
    shape["properties"][4]["setter"] = shape["properties"][1]["setter"].clone();
    shape["properties"][4]["adder"] = shape["properties"][1]["setter"].clone();
    shape["properties"][4]["remover"] = shape["properties"][1]["setter"].clone();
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
    interact(
        &format!("{lang}://project"),
        "outsideChange",
        json!({"address":"required", "data":{"title":"mounted", "children":["test://sole"]}}),
    )
    .await
    .unwrap();
    perspective.sync_mount(&lang).await.unwrap();
    let id = format!("{lang}://required");
    let links = perspective
        .with_unadmitted()
        .get_links(&crate::types::LinkQuery {
            source: Some(id.clone()),
            predicate: Some("mounttest://child".into()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(links.len(), 1);
    assert_ne!(links[0].proof.valid, Some(true));
    (lang, p, id)
}

#[tokio::test]
async fn m2b_mount_required_collection_allows_replacement() {
    let (lang, p, id) = m2b_mounted_collection().await;
    let result = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]},"add":{"children":["test://replacement"]}}],"returns":{"kind":"rows"}})).await.unwrap();
    let calls = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    assert_eq!(calls.as_array().unwrap().len(), 2);
    assert_eq!(
        calls[1]["params"]["children"],
        json!(["test://replacement"])
    );
    assert_eq!(result["rows"][0]["children"], json!(["test://replacement"]));
}

#[tokio::test]
async fn m2b_mount_required_collection_refuses_emptying_before_call() {
    let (lang, p, id) = m2b_mounted_collection().await;
    // The same language author and URL without the private mount mark must not count.
    crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .add_link_expression(
            crate::types::LinkExpression {
                author: lang.clone(),
                timestamp: chrono::Utc::now().to_rfc3339(),
                data: crate::types::Link {
                    source: id.clone(),
                    predicate: Some("mounttest://child".into()),
                    target: "test://forged".into(),
                },
                proof: crate::types::ExpressionProof::default(),
                status: Some(crate::types::LinkStatus::Local),
            },
            crate::types::LinkStatus::Local,
            None,
        )
        .await
        .unwrap();
    let err = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]}}]})).await.unwrap_err();
    assert_eq!(err.0, 422, "{err:?}");
    assert!(err.1.contains("missingRequired"), "{err:?}");
    assert_eq!(interaction_count(&lang).await, 0);
}

#[tokio::test]
async fn m2b_mount_required_collection_set_does_not_conflict_with_its_delta() {
    let (lang, p, id) = m2b_mounted_collection().await;
    let result = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"set":{"children":["test://sole","test://replacement"]},"remove":{"children":["test://sole"]},"add":{"children":["test://replacement"]}}],"returns":{"kind":"rows"}})).await.unwrap();
    assert_eq!(interaction_count(&lang).await, 3);
    assert_eq!(result["rows"][0]["children"], json!(["test://replacement"]));
}

#[tokio::test]
async fn m1b_invalid_add_precedes_any_setter_interaction() {
    let (lang, p, id) = m1b_collection_fixture(false).await;
    let err = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"set":{"title":"changed"},"add":{"unknownCollection":["test://kid"]}}]})).await.unwrap_err();
    assert!(err.1.contains("unknownCollection"), "{err:?}");
    assert_eq!(
        interaction_count(&lang).await,
        1,
        "invalid op invoked the language"
    );
}

#[tokio::test]
async fn m1b_invalid_adder_precedes_any_remover_interaction() {
    let (lang, p, id) = m1b_collection_fixture(false).await;
    let err = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]},"add":{"children":["not an IRI"]}}]})).await.unwrap_err();
    assert!(err.1.contains("children"), "{err:?}");
    assert_eq!(
        interaction_count(&lang).await,
        1,
        "invalid op invoked the language"
    );
}

#[tokio::test]
async fn m1b_required_interaction_collection_cannot_lose_its_last_member() {
    let (lang, p, id) = m1b_collection_fixture(true).await;
    let err = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]}}]})).await.unwrap_err();
    assert!(err.1.contains("missingRequired"), "{err:?}");
    assert_eq!(interaction_count(&lang).await, 1);
}

#[tokio::test]
async fn m1b_required_interaction_collection_allows_replacement() {
    let (lang, p, id) = m1b_collection_fixture(true).await;
    rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]},"add":{"children":["test://replacement"]}}]})).await.unwrap();
    let served = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    assert_eq!(served.as_array().unwrap().len(), 3);
    assert_eq!(
        served[2]["params"]["children"],
        json!(["test://replacement"])
    );
}

#[tokio::test]
async fn m1b_invalid_parent_precedes_constructor_interaction() {
    let lang = load_mount_test_language().await;
    let p = mount_thing_perspective(&mount_thing_shape(&lang).await).await;
    let err = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"create","class":"MountThing","values":{"title":"child"},"parent":{"id":"test://missing","relation":"unknown","model":"MountThing"}}]})).await.unwrap_err();
    assert!(err.1.contains("unknown"), "{err:?}");
    assert_eq!(interaction_count(&lang).await, 0);
}

#[tokio::test]
async fn m1b_malformed_adder_precedes_remover_interaction() {
    let (lang, p, id) = m1b_collection_fixture(false).await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][4]["remover"] = shape["properties"][1]["setter"].clone();
    shape["properties"][4]["adder"] = json!([
        {"action": "interact","source":"this","predicate":"update","target":"{}"},
        {"action":"addLink","source":"this","predicate":"mounttest://child","target":"value"}
    ]);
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
    let err = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]},"add":{"children":["test://replacement"]}}]})).await.unwrap_err();
    assert!(err.1.contains("mixes interaction and link"), "{err:?}");
    assert_eq!(interaction_count(&lang).await, 1);
}

#[tokio::test]
async fn m1b_required_interaction_collection_refuses_an_unmirrored_record() {
    let lang = load_mount_test_language().await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][4]["min_count"] = json!(1);
    shape["properties"][4]["adder"] = shape["properties"][1]["setter"].clone();
    shape["properties"][4]["remover"] = shape["properties"][1]["setter"].clone();
    let p = mount_thing_perspective(&shape.to_string()).await;
    let err = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[
        {"op":"create","class":"MountThing","id":"test://temporary","values":{"title":"new","children":["test://sole"]}},
        {"op":"update","class":"MountThing","id":"test://temporary","remove":{"children":["test://sole"]},"add":{"children":["test://replacement"]}}
    ]})).await.unwrap_err();
    assert!(err.1.contains("authoritative membership"), "{err:?}");
    assert!(err.1.contains("not safe to repeat"), "{err:?}");
    assert_eq!(interaction_count(&lang).await, 1);
}

#[tokio::test]
async fn m1b_alias_rewrites_incremental_collection_members() {
    let (lang, _result, _served, p) = m1b_alias_result(json!({"op":"update","class":"MountThing","id":"test://temporary","add":{"children":["test://temporary"]}})).await;
    let links = crate::perspectives::get_perspective(&p.0)
        .unwrap()
        .get_links(&crate::types::LinkQuery {
            source: Some(format!("{lang}://t1")),
            predicate: Some("mounttest://child".into()),
            ..Default::default()
        })
        .await
        .unwrap();
    assert_eq!(links.len(), 1);
    assert_eq!(links[0].data.target, format!("{lang}://t1"));
}

#[tokio::test]
async fn m1b_invalid_removal_target_precedes_any_setter_interaction() {
    let (lang, p, id) = m1b_collection_fixture(false).await;
    let err = rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"set":{"title":"changed"},"remove":{"children":["not an IRI"]}}]})).await.unwrap_err();
    assert!(err.1.contains("children"), "{err:?}");
    assert_eq!(interaction_count(&lang).await, 1);
}

#[tokio::test]
async fn m1b_invalid_interaction_source_precedes_remover_interaction() {
    let (lang, p, id) = m1b_collection_fixture(false).await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][4]["remover"] = shape["properties"][1]["setter"].clone();
    shape["properties"][4]["adder"] = json!([
        {"action": "interact","source":"not-an-expression","predicate":"update","target":"{}"}
    ]);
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
    rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]},"add":{"children":["test://replacement"]}}]})).await.unwrap_err();
    assert_eq!(interaction_count(&lang).await, 1);
}

#[tokio::test]
async fn m1b_required_collection_allows_interaction_add_after_link_remove() {
    let (lang, p, id) = m1b_collection_fixture(true).await;
    let mut shape: Value = serde_json::from_str(&mount_thing_shape(&lang).await).unwrap();
    shape["properties"][4]["min_count"] = json!(1);
    shape["properties"][4]["adder"] = shape["properties"][1]["setter"].clone();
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
    rpc("perspective.mutate", json!({"uuid":p.0,"ops":[{"op":"update","class":"MountThing","id":id,"remove":{"children":["test://sole"]},"add":{"children":["test://replacement"]}}]})).await.unwrap();
    let served = interact(&format!("{lang}://project"), "calls", json!({}))
        .await
        .unwrap();
    assert_eq!(served.as_array().unwrap().len(), 2);
    assert_eq!(
        served[1]["params"]["children"],
        json!(["test://replacement"])
    );
}

#[path = "interaction_command_mutate_guarantees_tests.rs"]
mod mutate_guarantees;

#[path = "interaction_command_mutate_handler_tests.rs"]
mod mutate_handler;

#[path = "interaction_command_ws_dispatch_tests.rs"]
mod ws_dispatch;
