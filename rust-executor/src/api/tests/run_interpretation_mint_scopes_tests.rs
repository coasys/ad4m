//! `perspective.runInterpretation` with `mintScopes`: every record the pass creates is linked
//! under every scope, in the commit that writes the record, and a scope that is not `Raw` is
//! refused before the model runs.

use std::collections::BTreeSet;

use serde_json::{json, Value};

use crate::api::tests::support::{admin_ctx, registered_perspective};
use crate::api::ws_handler::build_handler_map;
use crate::perspectives::interpretation_test_support::{llama_model, task_reply, TASK_SDNA};
use crate::types::{LinkQuery, LinkStatus};

async fn run(params: Value) -> Result<Value, (u16, String)> {
    build_handler_map()
        .dispatch("perspective.runInterpretation", params, admin_ctx())
        .await
        .map_err(|e| (e.code, e.message))
}

async fn targets(uuid: &str, source: &str, predicate: &str) -> BTreeSet<String> {
    let perspective = crate::perspectives::get_perspective(uuid).expect("perspective");
    let links = perspective
        .get_links(&LinkQuery {
            source: Some(source.into()),
            predicate: Some(predicate.into()),
            ..Default::default()
        })
        .await
        .expect("get_links");
    for link in &links {
        assert_eq!(link.status, Some(LinkStatus::Shared), "a scope link syncs");
    }
    links.into_iter().map(|l| l.data.target).collect()
}

fn request(uuid: &str, mint_scopes: Value) -> Value {
    json!({
        "uuid": uuid,
        "transcript": [{ "speaker": "alice", "text": "Please ship the parser." }],
        "basePrefix": "soa://ext/",
        "classes": ["Task"],
        "mintScopes": mint_scopes,
    })
}

/// A run with two `Raw` scopes links the created base under both.
#[tokio::test]
async fn a_run_with_two_scopes_links_the_created_base_under_both() {
    let p = registered_perspective(&[("Task", TASK_SDNA)]).await;
    let mut upstream = mockito::Server::new_async().await;
    let completion = upstream
        .mock("POST", "/v1/chat/completions")
        .with_body(task_reply("Ship the parser"))
        .expect_at_least(1)
        .create_async()
        .await;
    llama_model(&upstream.url(), 32_000).await;

    let reply = run(request(
        &p.0,
        json!([
            { "id": "soa://project/42", "predicate": "soa://contains" },
            { "id": "soa://inbox", "predicate": "soa://holds" },
        ]),
    ))
    .await
    .expect("runInterpretation");
    completion.assert_async().await;

    let bases: BTreeSet<String> = serde_json::from_value(reply).expect("bases");
    assert_eq!(bases.len(), 1, "one created base: {bases:?}");
    assert_eq!(
        targets(&p.0, "soa://project/42", "soa://contains").await,
        bases,
        "the base is under the first scope"
    );
    assert_eq!(
        targets(&p.0, "soa://inbox", "soa://holds").await,
        bases,
        "the base is under the second scope"
    );
}

/// A scope that is not `Raw` is refused with 400 naming its index, before the model is asked,
/// and nothing is written.
#[tokio::test]
async fn a_non_raw_scope_is_refused_before_the_model_runs() {
    let p = registered_perspective(&[("Task", TASK_SDNA)]).await;
    let mut upstream = mockito::Server::new_async().await;
    let completion = upstream
        .mock("POST", "/v1/chat/completions")
        .with_body(task_reply("Ship the parser"))
        .expect(0)
        .create_async()
        .await;
    llama_model(&upstream.url(), 32_000).await;

    let (code, message) = run(request(
        &p.0,
        json!([
            { "id": "soa://project/42", "predicate": "soa://contains" },
            { "model": "Project", "id": "soa://project/43" },
        ]),
    ))
    .await
    .expect_err("a Model scope is refused");
    assert_eq!(code, 400, "{message}");
    assert!(
        message.contains("mintScopes[1] must be a `Raw` scope"),
        "the error names the index: {message}"
    );
    completion.assert_async().await;
    assert!(
        targets(&p.0, "soa://project/42", "soa://contains")
            .await
            .is_empty(),
        "no link is written when a scope is refused"
    );
}

/// `addAutoProcessor` refuses a scope that is not `Raw` with 400 naming its index, and stores
/// no processor.
#[tokio::test]
async fn add_auto_processor_refuses_a_non_raw_scope_and_stores_nothing() {
    let p = registered_perspective(&[("Task", TASK_SDNA)]).await;
    let (code, message) = {
        let err = build_handler_map()
            .dispatch(
                "perspective.addAutoProcessor",
                json!({
                    "uuid": p.0,
                    "processorId": "proc",
                    "sourceScopeQuery": "SELECT * {}",
                    "interpretationClasses": ["Task"],
                    "debounceMs": 0,
                    "batchMax": 1,
                    "claimTtlMs": 1000,
                    "mintScopes": [
                        { "id": "soa://project/42", "predicate": "soa://contains" },
                        { "model": "Project", "id": "soa://project/43" },
                    ],
                }),
                admin_ctx(),
            )
            .await
            .expect_err("a Model scope is refused");
        (err.code, err.message)
    };
    assert_eq!(code, 400, "{message}");
    assert!(
        message.contains("mintScopes[1] must be a `Raw` scope"),
        "the error names the index: {message}"
    );
    let perspective = crate::perspectives::get_perspective(&p.0).expect("perspective");
    let stored = crate::perspectives::auto_processor::config::load_processors(&perspective)
        .await
        .expect("load_processors");
    assert!(stored.is_empty(), "no processor is stored: {stored:?}");
}
