//! An anchored link counts on the web executor: the interim policy of
//! `web/stubs/AGENTS.md` (`LinkVerdict::counts` counts every shown verdict on
//! wasm32, `invalid` never). A `did:scid`-bound signer, as on staging, signs
//! its links with an anchor no tab can check — `cantCheck` — and its links
//! must still hydrate the models a UI reads: `perspective.modelQuery`, a
//! client-authored `proofValid "true"` SPARQL filter, and a
//! `perspective.subscribe` live query. The `verdict` marks them "unverified".
//! A forged link never counts.
#![cfg(target_arch = "wasm32")]

use std::time::Duration;

use futures::channel::mpsc;
use futures::StreamExt;
use rust_executor::agent::{create_signed_expression_anchored, AgentContext};
use rust_executor::rt;
use rust_executor::types::Link;
use rust_executor::web::boot::{boot, dispatch};
use rust_executor::web::session::connect;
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

fn link(source: &str, predicate: &str, target: &str) -> Link {
    Link {
        source: source.into(),
        predicate: Some(predicate.into()),
        target: target.into(),
    }
}

/// Signs `link` with an anchor, as a `did:scid`-bound peer signs, and hands it
/// in already signed — the path a neighbourhood sync's links take. Returns the
/// verdict the executor gave it (`{"kind":"cantCheck"}`: the tab holds no log).
async fn add_anchored(uuid: &str, link: Link) -> Value {
    let signed = create_signed_expression_anchored(link, &AgentContext::main_agent(), Some(1))
        .expect("sign with an anchor");
    let signed = serde_json::to_value(signed).expect("serialize");
    let added = call(
        "perspective.addLinkExpression",
        json!({ "uuid": uuid, "link": signed }),
    )
    .await;
    added.get("verdict").cloned().unwrap_or(Value::Null)
}

/// The next socket frame `matches` accepts, or a panic after `timeout` of
/// unmatched frames.
async fn next_frame(
    rx: &mut mpsc::UnboundedReceiver<String>,
    what: &str,
    matches: impl Fn(&Value) -> bool,
) -> Value {
    let deadline = rt::time::TimerInstant::now() + Duration::from_secs(15);
    loop {
        let text = rt::time::timeout(Duration::from_secs(15), rx.next())
            .await
            .unwrap_or_else(|_| panic!("{what} never arrived"))
            .expect("the connection's frame stream ended");
        let frame: Value = serde_json::from_str(&text).expect("a JSON frame");
        if matches(&frame) {
            return frame;
        }
        assert!(
            rt::time::TimerInstant::now() < deadline,
            "{what} never arrived"
        );
    }
}

#[wasm_bindgen_test]
async fn a_cant_check_link_counts_and_stays_marked() {
    boot("{}").expect("boot");
    call("agent.generate", json!({ "passphrase": "p" })).await;
    let uuid = call("perspective.create", json!({ "name": "counts" })).await["uuid"]
        .as_str()
        .expect("a perspective uuid")
        .to_string();

    // A TextBlock-shaped class, as We registers it.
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

    // m1's links, anchored: `cantCheck`, permanently — no log can be read.
    assert_eq!(
        add_anchored(&uuid, link("ad4m://obj/m1", "we://flag", "we://text_block"),).await,
        json!({ "kind": "cantCheck" })
    );
    assert_eq!(
        add_anchored(
            &uuid,
            link("ad4m://obj/m1", "we://text", "literal:string:hello"),
        )
        .await,
        json!({ "kind": "cantCheck" })
    );

    // A link tampered with after signing: `invalid:badSignature` — never counts.
    let signed = create_signed_expression_anchored(
        link("ad4m://obj/forged", "we://flag", "we://text_block"),
        &AgentContext::main_agent(),
        Some(1),
    )
    .expect("sign the link to forge");
    let mut forged = serde_json::to_value(signed).expect("serialize");
    forged["data"]["target"] = json!("we://other");
    let added = call(
        "perspective.addLinkExpression",
        json!({ "uuid": uuid, "link": forged }),
    )
    .await;
    assert_eq!(
        added.get("verdict"),
        Some(&json!({ "kind": "invalid", "reason": "badSignature" })),
        "{added}"
    );

    // The model read counts the cantCheck links — one instance — and the
    // invalid link is not a second one.
    let found = call(
        "perspective.modelQuery",
        json!({ "uuid": uuid, "class_name": "we://TextBlock", "query_json": "{}" }),
    )
    .await;
    let found: Value =
        serde_json::from_str(found.as_str().expect("modelQuery answers a string")).expect("parses");
    let instances = found["instances"].as_array().expect("instances");
    assert_eq!(instances.len(), 1, "{found}");
    assert_eq!(instances[0]["id"], json!("ad4m://obj/m1"), "{found}");

    // A client-authored `proofValid "true"` SPARQL filter — the shape We's own
    // queries carry — reads the cantCheck links and not the forged one.
    let rows = call(
        "perspective.querySparql",
        json!({
            "uuid": uuid,
            "query": "SELECT ?s ?p ?t WHERE { \
                ?s ?p ?t . \
                ?r <http://www.w3.org/1999/02/22-rdf-syntax-ns#reifies> <<( ?s ?p ?t )>> . \
                ?r <ad4m://ontology/proofValid> \"true\" . }",
        }),
    )
    .await;
    let rows: Vec<Value> =
        serde_json::from_str(rows.as_str().expect("querySparql answers a string")).expect("parses");
    assert!(
        rows.iter()
            .any(|row| row["s"].as_str() == Some("ad4m://obj/m1")),
        "a counted cantCheck link passes proofValid \"true\": {rows:?}"
    );
    assert!(
        !rows
            .iter()
            .any(|row| row["s"].as_str() == Some("ad4m://obj/forged")),
        "an invalid link never passes proofValid \"true\": {rows:?}"
    );

    // `links` gives each returned link its verdict: what a UI marks
    // "unverified" — `proof.valid` only says the link counted.
    let found = call(
        "perspective.modelQuery",
        json!({
            "uuid": uuid,
            "class_name": "we://TextBlock",
            "query_json": serde_json::to_string(&json!({ "links": ["flag"] })).unwrap(),
        }),
    )
    .await;
    let found: Value =
        serde_json::from_str(found.as_str().expect("modelQuery answers a string")).expect("parses");
    let flag_link = &found["instances"][0]["__links"]["flag"][0];
    assert_eq!(
        flag_link["verdict"],
        json!({ "kind": "cantCheck" }),
        "{found}"
    );
    assert_eq!(flag_link["proof"]["valid"], json!(true), "{found}");

    // The live read We's feed uses: `perspective.subscribe` on a real
    // connection. Its first result counts the cantCheck instance, and a write
    // pushes an update to the socket that opened it.
    let (tx, mut rx) = mpsc::unbounded::<String>();
    let socket = connect(
        move |frame| {
            let _ = tx.unbounded_send(frame);
        },
        || {},
    )
    .expect("connect");
    assert!(socket.send(
        json!({
            "id": "sub-call",
            "type": "perspective.subscribe",
            "params": {
                "uuid": uuid,
                "subscriptionId": "sub-1",
                "model": { "className": "we://TextBlock", "queryJson": "{}" },
            },
        })
        .to_string()
    ));
    let reply = next_frame(&mut rx, "the subscribe reply", |f| f["id"] == "sub-call").await;
    let result = &reply["result"]["result"];
    let ids: Vec<&str> = result["instances"]
        .as_array()
        .expect("the subscription's instances")
        .iter()
        .filter_map(|i| i["id"].as_str())
        .collect();
    assert_eq!(ids, ["ad4m://obj/m1"], "{reply}");

    add_anchored(&uuid, link("ad4m://obj/m2", "we://flag", "we://text_block")).await;
    let update = next_frame(&mut rx, "the subscription update", |f| {
        f["type"] == "query-subscription-update" && f["subscriptionId"] == "sub-1"
    })
    .await;
    let ids = update["ids"]
        .as_array()
        .expect("the update's ids")
        .iter()
        .filter_map(Value::as_str)
        .collect::<Vec<_>>();
    assert!(
        ids.contains(&"ad4m://obj/m2"),
        "the live update carries the new cantCheck instance: {update}"
    );
    socket.close();
}
