//! `perspective.modelQuery` on the web executor through `boot`/`dispatch`, as
//! We's record reads issue them: a registered shape, matching links, and the
//! query must return the instance (a browser-only run of
//! perspectives/model_query over the same SparqlStore). An instance this
//! executor writes (`perspective.addLink`) counts and is found. One whose links
//! arrive already signed (`perspective.addLinkExpression`, the path a
//! neighbourhood sync takes) is checked as a peer's against the signer's log,
//! resolved as native resolves it (`verdict_identity.rs`): booted without a
//! trusted store every signer is `NoLog`, and an anchored link by one is
//! `invalid:notListed` — the model read does not see it.
#![cfg(target_arch = "wasm32")]

use rust_executor::agent::{create_signed_expression_anchored, AgentContext};
use rust_executor::types::Link;
use rust_executor::web::boot::{boot, dispatch};
use serde_json::{json, Value};
use wasm_bindgen_test::wasm_bindgen_test;

async fn frame(method: &str, params: Value) -> Value {
    let frame = json!({ "id": 1, "type": method, "params": params }).to_string();
    serde_json::from_str(&dispatch(frame).await).expect("a JSON reply frame")
}

async fn call(method: &str, params: Value) -> Value {
    let reply = frame(method, params).await;
    match reply.get("result") {
        Some(result) => result.clone(),
        None => panic!("{method} failed: {reply}"),
    }
}

#[wasm_bindgen_test]
async fn model_query_finds_registered_instances() {
    boot("{}").expect("boot");
    call("agent.generate", json!({ "passphrase": "p" })).await;
    let handle = call("perspective.create", json!({ "name": "p" })).await;
    let uuid = handle["uuid"]
        .as_str()
        .expect("a perspective uuid")
        .to_string();

    // A TextBlock-shaped class, as We registers it: a flag the instance must
    // carry and a couple of plain properties.
    call(
        "perspective.registerShapes",
        json!({
            "uuid": uuid,
            "shapes": [{
                "node_shape_uri": "we://TextBlockShape",
                "target_class": "we://TextBlock",
                "properties": [
                    { "path": "we://flag", "name": "flag", "datatype": "xsd://string", "conformance_conditions": [{ "type": "flag", "predicate": "we://flag", "value": "we://text_block" }] },
                    { "path": "we://text", "name": "text", "datatype": "xsd://string" },
                ],
            }],
        }),
    )
    .await;

    let listed = call("perspective.shapes", json!({ "uuid": uuid })).await;
    assert_eq!(listed.as_array().map(Vec::len), Some(1), "{listed}");

    // Written by this executor: signed in the write call, so they count.
    for (predicate, target) in [
        ("we://flag", "we://text_block"),
        ("we://text", "literal:string:hello"),
    ] {
        call(
            "perspective.addLink",
            json!({ "uuid": uuid, "link": { "source": "ad4m://obj/m1", "predicate": predicate, "target": target } }),
        )
        .await;
    }
    // Signed over an anchor and handed in, as a synced link arrives: checked
    // as a peer's — `invalid` where the signer has no log to name.
    for link in [
        Link {
            source: "ad4m://obj/m2".into(),
            predicate: Some("we://flag".into()),
            target: "we://text_block".into(),
        },
        Link {
            source: "ad4m://obj/m2".into(),
            predicate: Some("we://text".into()),
            target: "literal:string:synced".into(),
        },
    ] {
        let signed = create_signed_expression_anchored(link, &AgentContext::main_agent(), Some(0))
            .expect("sign the link");
        call(
            "perspective.addLinkExpression",
            json!({ "uuid": uuid, "link": serde_json::to_value(signed).expect("serialize") }),
        )
        .await;
    }

    // Both are in the store — the raw path sees them (`invalid` links only
    // with `includeUnverified`).
    let links = call(
        "perspective.queryLinks",
        json!({ "uuid": uuid, "source": "ad4m://obj/m1" }),
    )
    .await;
    assert_eq!(links.as_array().map(Vec::len), Some(2), "m1: {links}");
    let links = call(
        "perspective.queryLinks",
        json!({ "uuid": uuid, "source": "ad4m://obj/m2", "includeUnverified": true }),
    )
    .await;
    assert_eq!(links.as_array().map(Vec::len), Some(2), "m2: {links}");

    // The model read sees the counted instance only.
    let found = call(
        "perspective.modelQuery",
        json!({ "uuid": uuid, "class_name": "we://TextBlock", "query_json": "{\"deepQuery\":true}" }),
    )
    .await;
    let found: Value =
        serde_json::from_str(found.as_str().expect("modelQuery answers a string")).expect("parses");
    let instances = found["instances"].as_array().cloned().unwrap_or_default();
    assert_eq!(instances.len(), 1, "{found}");
    assert!(
        found.to_string().contains("ad4m://obj/m1") && !found.to_string().contains("ad4m://obj/m2"),
        "only the executor's own instance counts: {found}"
    );
}
