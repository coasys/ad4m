//! The `expression.*` RPCs of the web executor through `boot`/`dispatch`, as
//! a page calls them: `expression.get`, `expression.getRaw`,
//! `expression.getMany` and `expression.create` run on a language the host
//! registered — the reads a join needs (the 404 "Unknown type: expression.get"
//! they used to answer). `expression.interact`/`interactions` answer 501: the
//! host's export table has no interaction dispatch.
//! And a method the SDK knows that the executor does not serve answers 501
//! ("not supported in the web executor", api/unsupported_wasm.rs), where a
//! name outside the SDK still answers 404.
#![cfg(target_arch = "wasm32")]

use std::collections::HashSet;

use rust_executor::language_host as host;
use rust_executor::languages::capability::Capability;
use rust_executor::web::boot::{boot, dispatch};
use serde_json::{json, Value};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

const LANG: &str = "QmWebExpressionLanguage";

/// One call's reply: `result` or the error frame as it reaches the page.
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

/// The fixture host: `expressionGet` answers an expression naming the URL's
/// address, `expressionCreate` names the content it stored.
fn fixture_host() -> js_sys::Function {
    let closure = Closure::wrap(Box::new(
        |_language: String, export: String, args_json: String| -> js_sys::Promise {
            js_sys::Promise::new(&mut move |resolve, reject| {
                let export = export.clone();
                let args_json = args_json.clone();
                wasm_bindgen_futures::spawn_local(async move {
                    let args: Vec<Value> = serde_json::from_str(&args_json).unwrap_or_default();
                    let answer = match export.as_str() {
                        "expressionGet" => Ok(json!({
                            "author": "did:example:fixture",
                            "timestamp": "2026-12-06T00:00:00Z",
                            "data": { "address": args.first().cloned().unwrap_or(Value::Null) },
                            "proof": { "signature": "fixture" },
                        })
                        .to_string()),
                        "expressionCreate" => Ok(json!("created-1").to_string()),
                        other => Err(format!("the fixture has no export {other}")),
                    };
                    match answer {
                        Ok(text) => {
                            // The host's reply envelope (`language-host.ts`:
                            // `{ok, undefined}`); the fixture never answers
                            // `undefined`.
                            let text = format!("{{\"ok\":{text},\"undefined\":false}}");
                            let _ = resolve.call1(&JsValue::NULL, &JsValue::from_str(&text));
                        }
                        Err(message) => {
                            let _ = reject.call1(&JsValue::NULL, &JsValue::from_str(&message));
                        }
                    }
                });
            })
        },
    )
        as Box<dyn Fn(String, String, String) -> js_sys::Promise>);
    closure.into_js_value().unchecked_into()
}

#[wasm_bindgen_test]
async fn expression_calls_reach_the_registered_language() {
    boot("{}").expect("boot");
    host::register_language_host(fixture_host()).expect("the host registers");
    host::register_language(
        LANG,
        HashSet::from([Capability::ExpressionGet, Capability::ExpressionCreate]),
    );

    // The read that used to answer 404: the URL's address names the
    // language, the rendered expression's data is the stored JSON.
    let rendered = call(
        "expression.get",
        json!({ "url": format!("{LANG}://message-1") }),
    )
    .await;
    assert_eq!(
        rendered["data"],
        json!("{\"address\":\"message-1\"}"),
        "{rendered}"
    );
    assert_eq!(rendered["author"], "did:example:fixture");

    let raw = call(
        "expression.getRaw",
        json!({ "url": format!("{LANG}://message-1") }),
    )
    .await;
    // `getRaw` answers the stored expression as a JSON-encoded string.
    let raw: Value = serde_json::from_str(raw.as_str().expect("the raw answer is a string"))
        .expect("the raw answer parses");
    assert_eq!(raw["data"], json!({ "address": "message-1" }), "{raw}");

    let many = call(
        "expression.getMany",
        json!({ "urls": [format!("{LANG}://a"), format!("{LANG}://b")] }),
    )
    .await;
    assert_eq!(many[0]["data"], json!("{\"address\":\"a\"}"), "{many}");
    assert_eq!(many[1]["data"], json!("{\"address\":\"b\"}"), "{many}");

    // An URL whose language is not loaded answers null, as native does.
    let missing = call("expression.get", json!({ "url": "QmNotLoaded://x" })).await;
    assert_eq!(missing, Value::Null, "{missing}");

    // `expression.create` answers the expression's URL.
    let url = call(
        "expression.create",
        json!({ "languageAddress": LANG, "content": "{\"body\":\"hi\"}" }),
    )
    .await;
    assert_eq!(url, json!(format!("{LANG}://created-1")), "{url}");

    // Interactions are not served (the host has no interaction dispatch):
    // both answer 501, as every other SDK method the web executor lacks.
    for (method, params) in [
        (
            "expression.interact",
            json!({ "url": format!("{LANG}://message-1"), "interactionCall": { "name": "vote", "parametersStringified": "{}" } }),
        ),
        (
            "expression.interactions",
            json!({ "url": format!("{LANG}://message-1") }),
        ),
    ] {
        let reply = frame(method, params).await;
        assert_eq!(reply["error"]["code"], 501, "{method}: {reply}");
    }

    // The SDK-known methods the web executor cannot serve answer 501 —
    // the answer a caller can tell from "this method does not exist".
    for method in [
        "identity.resolve",
        "language.publish",
        "runtime.info",
        "ai.localStatus",
        "sfu.status",
        "user.redeemCode",
    ] {
        let reply = frame(method, json!({})).await;
        assert_eq!(reply["error"]["code"], 501, "{method}: {reply}");
        assert!(
            reply["error"]["message"]
                .as_str()
                .unwrap_or_default()
                .contains("not supported in the web executor"),
            "{method}: {reply}"
        );
    }

    // A name the SDK never had still answers 404.
    let reply = frame("no.such.method", json!({})).await;
    assert_eq!(reply["error"]["code"], 404, "{reply}");
}
