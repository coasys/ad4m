//! `perspective.mutate` is the one way to write links: its link ops, and that
//! no other link-write method is registered.

use serde_json::{json, Value};

use super::protocol_tests::{admin_ctx, call, registered_perspective};
use crate::agent::signatures::TestSigner;
use crate::agent::AgentService;
use crate::billing::test_seam;
use crate::pubsub::get_global_pubsub;
use crate::perspectives::instances::{self, MutateOp};
use crate::types::Link;

fn link(source: &str, target: &str) -> Value {
    json!({ "source": source, "predicate": "test://p", "target": target })
}

async fn mutate(uuid: &str, ops: Value) -> Value {
    call(
        "perspective.mutate",
        json!({ "uuid": uuid, "ops": ops }),
        admin_ctx(),
    )
    .await
    .expect("mutate")
}

/// Every link of the perspective, as `(target, author, timestamp)`, sorted.
async fn stored(uuid: &str) -> Vec<(String, String, String)> {
    let links = call(
        "perspective.queryLinks",
        json!({ "uuid": uuid, "query": { "predicate": "test://p" } }),
        admin_ctx(),
    )
    .await
    .expect("queryLinks");
    let mut out: Vec<_> = links
        .as_array()
        .expect("links")
        .iter()
        .map(identity)
        .collect();
    out.sort();
    out
}

fn identity(link: &Value) -> (String, String, String) {
    let field = |v: &Value| v.as_str().unwrap_or_default().to_string();
    (
        field(&link["data"]["target"]),
        field(&link["author"]),
        field(&link["timestamp"]),
    )
}

#[tokio::test]
async fn link_ops_add_update_and_remove() {
    let p = registered_perspective(&[]).await;

    let added = mutate(
        &p.0,
        json!([
            { "op": "addLink", "link": link("test://s", "test://a") },
            { "op": "addLink", "link": link("test://s", "test://b"), "status": "local" },
        ]),
    )
    .await;
    assert_eq!(added["ids"], json!(["test://s", "test://s"]));
    assert_eq!(added["links"][1]["status"], json!("LOCAL"));
    // The reply names the links as they are stored.
    let mut replied = vec![identity(&added["links"][0]), identity(&added["links"][1])];
    replied.sort();
    assert_eq!(stored(&p.0).await, replied);

    let updated = mutate(
        &p.0,
        json!([
            { "op": "updateLink", "oldLink": added["links"][0], "newLink": link("test://s", "test://c") },
            { "op": "removeLink", "link": added["links"][1] },
        ]),
    )
    .await;
    assert_eq!(stored(&p.0).await, vec![identity(&updated["links"][0])]);
    assert_eq!(updated["links"][0]["data"]["target"], json!("test://c"));
}

/// A link signed elsewhere is stored as it was signed, not signed again.
#[tokio::test]
async fn add_link_expression_keeps_author_and_proof() {
    let p = registered_perspective(&[]).await;
    let signer = TestSigner::generate();
    let expression = signer.sign(Link {
        source: "test://s".into(),
        predicate: Some("test://p".into()),
        target: "test://imported".into(),
    });
    let signature = expression.proof.signature.clone();
    let timestamp = expression.timestamp.clone();
    let reply = mutate(
        &p.0,
        json!([{ "op": "addLinkExpression", "link": expression }]),
    )
    .await;
    assert_eq!(
        stored(&p.0).await,
        vec![("test://imported".to_string(), signer.did.clone(), timestamp)]
    );
    assert_eq!(reply["links"][0]["proof"]["signature"], json!(signature));
    assert_eq!(reply["links"][0]["verdict"]["kind"], json!("valid"));
}

#[tokio::test]
async fn a_refused_link_op_writes_nothing() {
    let p = registered_perspective(&[]).await;
    let absent = json!({
        "author": "did:test:nobody",
        "timestamp": "2026-01-01T00:00:00.000Z",
        "data": link("test://s", "test://absent"),
        "proof": {},
    });
    let err = call(
        "perspective.mutate",
        json!({ "uuid": p.0, "ops": [
            { "op": "addLink", "link": link("test://s", "test://a") },
            { "op": "removeLink", "link": absent },
        ] }),
        admin_ctx(),
    )
    .await
    .expect_err("the link to remove is not there");
    assert!(err.message.contains("Link not found"), "{}", err.message);
    assert_eq!(err.data.unwrap()["opIndex"], json!(1));
    assert_eq!(stored(&p.0).await, vec![]);
}

/// A call that only adds links is one write, not one per link: the agent is billed
/// once for all of them, and a refused link still names its op.
#[tokio::test]
async fn a_call_of_additions_is_one_write() {
    let p = registered_perspective(&[]).await;
    let email = crate::test_utils::managed_user("bulk-writer");
    let agent = AgentService::managed_agent_for_email(&email).expect("managed agent");
    let mut perspective = crate::perspectives::get_perspective(&p.0).expect("perspective");
    let add = |target: &str| -> MutateOp {
        serde_json::from_value(json!({ "op": "addLink", "link": link("test://s", target) }))
            .expect("op")
    };

    test_seam::reset();
    test_seam::force_result(test_seam::ForcedResult::Success);
    let ops = vec![add("test://a"), add("test://b"), add("test://c")];
    let done = instances::mutate(&mut perspective, &agent, ops, None)
        .await
        .unwrap_or_else(|_| panic!("mutate"));
    assert_eq!(done.len(), 3);
    assert_eq!(test_seam::call_count(), 1, "{:?}", test_seam::calls());
    test_seam::reset();
    assert_eq!(stored(&p.0).await.len(), 3);

    let err = call(
        "perspective.mutate",
        json!({ "uuid": p.0, "ops": [
            { "op": "addLink", "link": link("test://s", "test://d") },
            { "op": "addLink", "link": link("", "test://e") },
        ] }),
        admin_ctx(),
    )
    .await
    .expect_err("a link without a source");
    assert_eq!(err.data.unwrap()["opIndex"], json!(1));
    assert_eq!(stored(&p.0).await.len(), 3);
}

/// Calls that remove different links along one source and predicate do not refuse
/// each other, however they interleave.
#[tokio::test(flavor = "multi_thread", worker_threads = 8)]
async fn concurrent_removals_of_different_links_all_succeed() {
    let p = registered_perspective(&[]).await;
    let ops: Vec<Value> = (0..64)
        .map(|i| json!({ "op": "addLink", "link": link("test://s", &format!("test://{i}")) }))
        .collect();
    let added = mutate(&p.0, json!(ops)).await;

    let removals = added["links"].as_array().expect("links").iter().map(|l| {
        let (uuid, l) = (p.0.clone(), l.clone());
        tokio::spawn(async move {
            call(
                "perspective.mutate",
                json!({ "uuid": uuid, "ops": [{ "op": "removeLink", "link": l }] }),
                admin_ctx(),
            )
            .await
        })
    });
    for removal in removals.collect::<Vec<_>>() {
        removal.await.expect("task").expect("removeLink");
    }
    assert_eq!(stored(&p.0).await, vec![]);
}

/// A call that adds a link it signs and one signed elsewhere writes both in one store
/// transaction: when the store refuses one, nothing of the call is stored or published.
#[tokio::test]
async fn a_refused_supplied_link_leaves_nothing_of_the_call() {
    let p = registered_perspective(&[]).await;
    let reserved = TestSigner::generate().sign(Link {
        source: "test://s".into(),
        predicate: Some("ad4m://ontology/status".into()),
        target: "test://x".into(),
    });
    let mut events = get_global_pubsub().await.subscribe_events();
    call(
        "perspective.mutate",
        json!({ "uuid": p.0, "ops": [
            { "op": "addLink", "link": link("test://s", "test://own") },
            { "op": "addLinkExpression", "link": reserved },
        ] }),
        admin_ctx(),
    )
    .await
    .expect_err("the store refuses a link in its metadata vocabulary");
    assert_eq!(stored(&p.0).await, vec![]);

    // The events of this perspective up to a later write: none for the refused call.
    mutate(
        &p.0,
        json!([{ "op": "addLink", "link": link("test://s", "test://sentinel") }]),
    )
    .await;
    let wait = async {
        loop {
            let event = match events.recv().await {
                Ok(event) => event,
                Err(tokio::sync::broadcast::error::RecvError::Lagged(_)) => continue,
                Err(e) => panic!("the event channel closed: {e}"),
            };
            if event.perspective.as_deref() != Some(p.0.as_str()) {
                continue;
            }
            let payload = event.payload.to_string();
            assert!(!payload.contains("test://own"), "{payload}");
            if payload.contains("test://sentinel") {
                return;
            }
        }
    };
    tokio::time::timeout(std::time::Duration::from_secs(10), wait)
        .await
        .expect("the later write is published");
}

/// Each link result is the link its op wrote: a removal reports the link it removed, and an
/// addition of the same triple in the same call reports the link the commit stored.
#[tokio::test]
async fn a_removal_and_an_addition_of_one_triple_report_their_own_links() {
    let p = registered_perspective(&[]).await;
    let first = mutate(
        &p.0,
        json!([{ "op": "addLink", "link": link("test://s", "test://a") }]),
    )
    .await;
    let old = first["links"][0].clone();
    let reply = mutate(
        &p.0,
        json!([
            { "op": "removeLink", "link": old },
            { "op": "addLink", "link": link("test://s", "test://a") },
        ]),
    )
    .await;
    let (removed, added) = (&reply["links"][0], &reply["links"][1]);
    assert_eq!(identity(removed), identity(&old));
    assert_eq!(removed["proof"]["signature"], old["proof"]["signature"]);
    assert_eq!(stored(&p.0).await, vec![identity(added)]);
    assert_ne!(added["proof"]["signature"], old["proof"]["signature"]);
}

/// One link is replaced once: two replacements of it fail in one call, and only one of two
/// calls at once succeeds.
#[tokio::test(flavor = "multi_thread", worker_threads = 8)]
async fn a_link_is_replaced_once() {
    let p = registered_perspective(&[]).await;
    let added = mutate(
        &p.0,
        json!([{ "op": "addLink", "link": link("test://s", "test://a") }]),
    )
    .await;
    let old = added["links"][0].clone();
    let update = |target: &str| {
        json!({ "op": "updateLink", "oldLink": old, "newLink": link("test://s", target) })
    };
    call(
        "perspective.mutate",
        json!({ "uuid": p.0, "ops": [update("test://b"), update("test://c")] }),
        admin_ctx(),
    )
    .await
    .expect_err("the second replacement finds nothing to replace");
    assert_eq!(stored(&p.0).await, vec![identity(&old)]);

    let calls = ["test://d", "test://e"].map(|target| {
        let (uuid, ops) = (p.0.clone(), json!([update(target)]));
        tokio::spawn(async move {
            call(
                "perspective.mutate",
                json!({ "uuid": uuid, "ops": ops }),
                admin_ctx(),
            )
            .await
        })
    });
    let mut succeeded = 0;
    for call in calls {
        succeeded += usize::from(call.await.expect("task").is_ok());
    }
    assert_eq!(succeeded, 1);
    assert_eq!(stored(&p.0).await.len(), 1);
}

#[test]
fn mutate_is_the_only_link_write_method() {
    let map = crate::api::ws_handler::build_handler_map();
    let registered = map.guards();
    for method in [
        "perspective.addLink",
        "perspective.addLinks",
        "perspective.addLinkExpression",
        "perspective.updateLink",
        "perspective.removeLink",
        "perspective.removeLinks",
        "perspective.linkMutations",
    ] {
        assert!(
            !registered.iter().any(|(name, _)| *name == method),
            "{method} is still registered"
        );
    }
}
