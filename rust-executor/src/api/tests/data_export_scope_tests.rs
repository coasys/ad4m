//! `data.exportPrepare` and `data.exportChunk` stay inside the perspectives the caller's token
//! may read: an app with READ on one perspective exports that one, never the rest of its
//! agent's, and cannot read an export a wider session prepared.

use base64::{engine::general_purpose::STANDARD, Engine};
use serde_json::{json, Value};

use super::multi_user::{expect_code, Executor, RegisteredPerspective, Session};
use crate::agent::capabilities::{perspective_query_capability, AuthInfo, ListenerReach};
use crate::hosting::transfer;
use crate::types::RequestContext;

fn app_reading(pointers: Vec<String>) -> Session {
    let token = crate::test_utils::granted_token(AuthInfo {
        app_name: "export-scope-test".to_string(),
        app_desc: "reads some perspectives".to_string(),
        capabilities: Some(vec![perspective_query_capability(pointers)]),
        ..Default::default()
    });
    std::sync::Arc::new(
        RequestContext::open(&token, &None, ListenerReach::Network).expect("the token opens"),
    )
}

/// Reads the whole prepared export and answers the perspective uuids the file holds.
async fn read_export(executor: &Executor, prepared: &Value, session: &Session) -> Vec<String> {
    let id = prepared["exportId"].as_str().unwrap();
    let mut bytes = Vec::new();
    for index in 0..prepared["chunks"].as_u64().unwrap() {
        let chunk = executor
            .call(
                "data.exportChunk",
                json!({ "exportId": id, "index": index }),
                session,
            )
            .await
            .expect("a chunk");
        bytes.extend(STANDARD.decode(chunk["data"].as_str().unwrap()).unwrap());
    }
    let file = transfer::decode(&bytes, transfer::MAX_IMPORT_BYTES).expect("the export decodes");
    file.perspectives.iter().map(|p| p.uuid.clone()).collect()
}

#[tokio::test]
async fn an_app_with_read_on_one_perspective_exports_only_that_one() {
    let executor = Executor::start().await;
    let a = RegisteredPerspective::private(None);
    let b = RegisteredPerspective::private(None);
    let reads_a = app_reading(vec![a.uuid.clone()]);

    // Naming a perspective the token does not cover is refused as not yours.
    expect_code(
        executor
            .call(
                "data.exportPrepare",
                json!({ "perspectives": [b.uuid] }),
                &reads_a,
            )
            .await,
        404,
        "export of B by a token that reads A",
    );

    // The default (all) narrows to what the token reads.
    let prepared = executor
        .call("data.exportPrepare", json!({}), &reads_a)
        .await
        .expect("export of A");
    assert_eq!(
        read_export(&executor, &prepared, &reads_a).await,
        vec![a.uuid.clone()]
    );

    // An export a wider session prepared is not readable through the narrower token.
    let operator = executor.admin();
    let wide = executor
        .call("data.exportPrepare", json!({}), &operator)
        .await
        .expect("the operator's export");
    expect_code(
        executor
            .call(
                "data.exportChunk",
                json!({ "exportId": wide["exportId"], "index": 0 }),
                &reads_a,
            )
            .await,
        404,
        "a narrower token reading a wider export",
    );
    let everything = read_export(&executor, &wide, &operator).await;
    assert!(everything.contains(&a.uuid) && everything.contains(&b.uuid));
}
