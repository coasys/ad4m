//! A class with a `Local` property cannot be interpreted. A call without `classes` leaves such
//! a class out and runs over the others; a call that names it is refused.

use serde_json::{json, Value};

use crate::api::tests::support::{admin_ctx, registered_perspective, Registered};
use crate::api::ws_handler::build_handler_map;
use crate::perspectives::interpretation_test_support::{llama_model, task_reply, TASK_SDNA};

/// `scratch` is a Local property.
const PRIVATE_NOTE_SDNA: &str = r#"{
  "target_class":"ns://PrivateNote",
  "constructor_actions":[{"action":"addLink","source":"this","predicate":"ns://type","target":"ns://private_note"}],
  "properties":[
    {"path":"ns://type","name":"type","has_value":"ns://private_note","min_count":1,"max_count":1},
    {"path":"ns://scratch","name":"scratch","local":true,"min_count":0,"max_count":1,"resolve_language":"literal","setter":[{"action":"setSingleTarget","source":"this","predicate":"ns://scratch","target":"value"}]}
  ]
}"#;

const REFUSAL: &str = "interpretation refuses class `PrivateNote`: its property `scratch` is Local";

const METHODS: [&str; 2] = [
    "perspective.runInterpretation",
    "perspective.runInterpretationWithHarness",
];

async fn perspective() -> Registered {
    registered_perspective(&[("Task", TASK_SDNA), ("PrivateNote", PRIVATE_NOTE_SDNA)]).await
}

async fn run(method: &str, uuid: &str, classes: Option<Value>) -> Result<Value, String> {
    let mut params = json!({
        "uuid": uuid,
        "transcript": [{ "speaker": "alice", "text": "Please ship the parser." }],
        "basePrefix": "soa://ext/",
    });
    if method == "perspective.runInterpretationWithHarness" {
        params["maxToolCalls"] = json!(2);
    }
    if let Some(classes) = classes {
        params["classes"] = classes;
    }
    build_handler_map()
        .dispatch(method, params, admin_ctx())
        .await
        .map_err(|e| e.message)
}

/// Without `classes`, the pass offers the model the shared class and not the Local one.
#[tokio::test(flavor = "multi_thread")]
async fn a_run_without_classes_leaves_out_a_class_with_a_local_property() {
    let p = perspective().await;
    let mut upstream = mockito::Server::new_async().await;
    let completion = upstream
        .mock("POST", "/v1/chat/completions")
        .match_request(|request| {
            let body = request.utf8_lossy_body().expect("body");
            body.contains("Task") && !body.contains("PrivateNote")
        })
        .with_body(task_reply("Ship the parser"))
        .expect_at_least(2)
        .create_async()
        .await;
    llama_model(&upstream.url(), 32_000).await;

    for method in METHODS {
        let reply = run(method, &p.0, None)
            .await
            .unwrap_or_else(|e| panic!("{method} without `classes`: {e}"));
        // The harness takes its records from tool calls, and this model makes none.
        if method == "perspective.runInterpretation" {
            let bases: Vec<String> = serde_json::from_value(reply).expect("bases");
            assert_eq!(bases.len(), 1, "one Task is created: {bases:?}");
        }
    }
    completion.assert_async().await;
}

/// Naming the Local class is refused before the model is asked, also beside a shared class.
#[tokio::test(flavor = "multi_thread")]
async fn a_run_naming_a_class_with_a_local_property_is_refused() {
    let p = perspective().await;
    let mut upstream = mockito::Server::new_async().await;
    let completion = upstream
        .mock("POST", "/v1/chat/completions")
        .with_body(task_reply("Ship the parser"))
        .expect(0)
        .create_async()
        .await;
    llama_model(&upstream.url(), 32_000).await;

    for method in METHODS {
        for classes in [json!(["PrivateNote"]), json!(["Task", "PrivateNote"])] {
            let message = run(method, &p.0, Some(classes))
                .await
                .expect_err("a named Local class is refused");
            assert!(message.contains(REFUSAL), "{method}: {message}");
        }
    }
    completion.assert_async().await;
}
