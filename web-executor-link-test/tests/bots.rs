//! The web executor runs no bots: no `bot.*` method is registered, and no link is a bot's.
#![cfg(target_arch = "wasm32")]

use rust_executor::web::boot::{boot, dispatch};
use serde_json::{json, Value};
use wasm_bindgen_test::wasm_bindgen_test;

async fn reply(method: &str, params: Value) -> Value {
    let frame = json!({ "id": 1, "type": method, "params": params }).to_string();
    serde_json::from_str(&dispatch(frame).await).expect("a JSON reply frame")
}

#[wasm_bindgen_test]
async fn no_bot_method_answers_and_no_link_is_by_a_bot() {
    boot("{}").expect("boot");
    for method in ["bot.createAgent", "bot.list", "bot.setGrant"] {
        let answer = reply(method, json!({})).await;
        assert_eq!(answer["error"]["code"], json!(404), "{method}: {answer}");
    }

    reply("agent.generate", json!({ "passphrase": "p" })).await;
    let created = reply("perspective.create", json!({ "name": "bots" })).await;
    let uuid = &created["result"]["uuid"];
    let added = reply(
        "perspective.addLink",
        json!({ "uuid": uuid, "link": { "source": "s", "predicate": "p", "target": "t" } }),
    )
    .await;
    assert_eq!(
        added["result"]["verdict"],
        json!({ "kind": "valid" }),
        "{added}"
    );
    assert!(added["result"].get("byBot").is_none(), "{added}");
}
