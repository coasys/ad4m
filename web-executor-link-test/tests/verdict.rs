//! The link verdicts of the web executor, through its public entry points (`boot`,
//! `web::session::connect`), as a page sees them. The signature is checked for real on wasm32, and
//! the signer's log is resolved as native resolves it — `identity::prepare_link_signers`
//! asks the agent language's `identityKeyOwner` and `judge` reads the key map. Booted
//! without a seed's `identityStore` there is no store to trust, so no log speaks for
//! anyone: every signer resolves to `NoLog` (the agent language is never asked). A seed
//! that trusts a store is `verdict_identity.rs`.
#![cfg(target_arch = "wasm32")]

use rust_executor::agent::{create_signed_expression_anchored, AgentContext};
use rust_executor::types::Link;
use rust_executor::web::boot::boot;
use rust_executor::web::session::connect;
use serde_json::{json, Value};
use wasm_bindgen_test::wasm_bindgen_test;

/// One call on a fresh operator connection (no token), as a page's socket makes it.
async fn call(method: &str, params: Value) -> Value {
    let frame = json!({ "id": 1, "type": method, "params": params }).to_string();
    let (tx, rx) = futures::channel::oneshot::channel::<String>();
    let tx = std::cell::RefCell::new(Some(tx));
    let socket = connect(
        "",
        move |frame| {
            if let Some(tx) = tx.borrow_mut().take() {
                let _ = tx.send(frame);
            }
        },
        |_session_ended| {},
    )
    .expect("connect");
    assert!(socket.send(frame), "the connection is open");
    let reply = rx.await.expect("a reply frame");
    drop(socket);
    let reply: Value = serde_json::from_str(&reply).expect("a JSON reply frame");
    match reply.get("result") {
        Some(result) => result.clone(),
        None => panic!("{method} failed: {reply}"),
    }
}

fn verdict(link: &Value) -> Value {
    link.get("verdict").cloned().unwrap_or(Value::Null)
}

/// Adds `link` as a link expression and returns the verdict the executor gave it.
async fn add_expression(uuid: &str, link: Value) -> Value {
    let added = call(
        "perspective.addLinkExpression",
        json!({ "uuid": uuid, "link": link }),
    )
    .await;
    verdict(&added)
}

#[wasm_bindgen_test]
async fn links_get_the_verdict_their_signature_earns() {
    boot("{}").expect("boot");
    call("agent.generate", json!({ "passphrase": "p" })).await;
    let uuid = call("perspective.create", json!({ "name": "verdicts" })).await["uuid"]
        .as_str()
        .expect("a perspective uuid")
        .to_string();

    // A link the agent signs: valid.
    let own = call(
        "perspective.addLink",
        json!({ "uuid": uuid, "link": { "source": "s", "predicate": "p", "target": "t-own" } }),
    )
    .await;
    let read = call(
        "perspective.queryLinks",
        json!({ "uuid": uuid, "target": "t-own" }),
    )
    .await;
    assert_eq!(verdict(&read[0]), json!({ "kind": "valid" }), "{read}");

    let bad = json!({ "kind": "invalid", "reason": "badSignature" });

    // The agent's link, re-targeted after signing: the signature no longer holds.
    let mut tampered = own.clone();
    tampered["data"]["target"] = json!("t-tampered");
    tampered.as_object_mut().unwrap().remove("verdict");
    assert_eq!(add_expression(&uuid, tampered).await, bad);

    // The agent's signature under another author.
    let mut swapped = own.clone();
    swapped["data"]["target"] = json!("t-swapped");
    swapped["author"] = json!("did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK");
    assert_eq!(add_expression(&uuid, swapped).await, bad);

    // A good unanchored link handed in already signed is checked as a peer's, whoever
    // signed it. Without a trusted store the key index is never asked (`NoLog`), and a
    // `NoLog` signer judges an unanchored link `valid`, as on native — the old stub's
    // `cantCheck` was never a native answer for it.
    let link = Link {
        source: "s".into(),
        predicate: Some("p".into()),
        target: "t-handed-in".into(),
    };
    let handed_in = create_signed_expression_anchored(link, &AgentContext::main_agent(), None)
        .expect("sign without an anchor");
    let handed_in = serde_json::to_value(handed_in).expect("serialize");
    assert_eq!(
        add_expression(&uuid, handed_in).await,
        json!({ "kind": "valid" })
    );

    // The same link signed over an anchor claims a log: `NoLog` answers `invalid`, as
    // on native.
    let link = Link {
        source: "s".into(),
        predicate: Some("p".into()),
        target: "t-anchored".into(),
    };
    let anchored = create_signed_expression_anchored(link, &AgentContext::main_agent(), Some(1))
        .expect("sign with an anchor");
    let anchored = serde_json::to_value(anchored).expect("serialize");
    assert_eq!(
        add_expression(&uuid, anchored).await,
        json!({ "kind": "invalid", "reason": "notListed" })
    );
}
