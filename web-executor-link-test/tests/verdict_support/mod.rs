//! The helpers the verdict tests share: a test host answering the agent language's identity
//! calls, signing keys, foreign links, store-signed heads and the agent language's replies.
#![allow(dead_code)]

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

use ad4m_hash_chain::{encode_ed25519_multikey, encode_proof_value};
use ad4m_identity_core::build::{cosign, incept_human, revoke};
use ad4m_identity_core::{
    commitment, derive_scid, did_of, event_hash, fold, signing_bytes,
    x25519_multikey_of, x25519_secret_of_ed25519, DeviceKey, Event, HeadStatement, KeyLife,
    LINK_DOMAIN,
};
use ed25519_dalek::SigningKey;
use rust_executor::identity::types::SignedHead;
use rust_executor::types::Link;
use rust_executor::web::boot::dispatch;
use serde::Serialize;
use serde_json::{json, Value};
use sha2::{Digest, Sha256};
use wasm_bindgen::prelude::*;

/// The address the seed pins as `agentLanguage`; the test host answers its
/// `identityLog` and `identityKeyOwner` calls under it.
pub const AGENT_LANGUAGE: &str = "agent-language-under-test";

/// A timestamp in the millis form `hash_data_and_timestamp` re-formats to, so
/// the signed bytes and the verified bytes are the same string.
pub const TIMESTAMP: &str = "2026-12-07T00:00:00.000Z";

/// What the test host answers for an `export:arg0` key. `Json` resolves the
/// `{ok, undefined}` envelope of `web-executor/js/language-host.ts`;
/// `Undefined` resolves it with `undefined: true` (the answer an
/// `identityLog`/`identityKeyOwner` that ends on `undefined` gives — judged
/// `Refused` by the backend, never `null`); `Throw` rejects the call as a
/// language error does.
#[derive(Clone)]
pub enum Answer {
    Json(Value),
    Undefined,
    Throw(String),
}

pub type Answers = Rc<RefCell<HashMap<String, Answer>>>;

/// The host function `register_language_host` takes: `(language, export,
/// args)` → a Promise of the envelope text. The Rc keeps the answers table
/// alive past `Closure::forget`.
pub fn serve_answers(answers: Answers) -> js_sys::Function {
    let closure = Closure::<dyn Fn(JsValue, JsValue, JsValue) -> JsValue>::new(
        move |_language: JsValue, export: JsValue, args: JsValue| {
            let export = export.as_string().unwrap_or_default();
            let args: Vec<Value> =
                serde_json::from_str(&args.as_string().unwrap_or_default()).unwrap_or_default();
            let key = format!("{export}:{}", args[0].as_str().unwrap_or_default());
            match answers.borrow().get(&key) {
                Some(Answer::Json(ok)) => {
                    let reply = json!({ "ok": ok, "undefined": false }).to_string();
                    js_sys::Promise::resolve(&JsValue::from_str(&reply)).into()
                }
                Some(Answer::Undefined) => {
                    js_sys::Promise::resolve(&JsValue::from_str(r#"{"ok":null,"undefined":true}"#))
                        .into()
                }
                Some(Answer::Throw(message)) => {
                    js_sys::Promise::reject(&JsValue::from_str(message)).into()
                }
                None => panic!("the test host has no answer for {key}"),
            }
        },
    );
    let function = closure.as_ref().unchecked_ref::<js_sys::Function>().clone();
    closure.forget();
    function
}

pub fn key(byte: u8) -> SigningKey {
    SigningKey::from_bytes(&[byte; 32])
}

pub fn multikey(key: &SigningKey) -> String {
    encode_ed25519_multikey(key.verifying_key().as_bytes())
}

/// What an anchored link signs under `coasys:link` (the executor's
/// `agent::signatures::AnchoredLink`: `{data, timestamp, anchor}` — JCS sorts
/// the members, so the same fields give the same bytes).
#[derive(Serialize)]
pub struct AnchoredLink<'a> {
    pub data: &'a Link,
    pub timestamp: &'a str,
    pub anchor: u64,
}

/// The bytes an unanchored link signs (`agent::signatures::hash_data_and_timestamp`:
/// sha256 of the serialized data followed by the millis timestamp string).
pub fn unanchored_signing_bytes(data: &Link) -> Vec<u8> {
    let mut hasher = Sha256::new();
    hasher.update(serde_json::to_vec(data).expect("serialize the link"));
    hasher.update(TIMESTAMP.as_bytes());
    hasher.finalize().to_vec()
}

/// A link expression signed by `key`, a `did:key` that is not the agent's.
pub fn foreign_link(key: &SigningKey, target: &str, anchor: Option<u64>) -> Value {
    let multikey = multikey(key);
    let data = Link {
        source: "s".into(),
        predicate: Some("p".into()),
        target: target.into(),
    }
    .normalize();
    let bytes = match anchor {
        Some(anchor) => signing_bytes(
            LINK_DOMAIN,
            &AnchoredLink {
                data: &data,
                timestamp: TIMESTAMP,
                anchor,
            },
        )
        .expect("anchored signing bytes"),
        None => unanchored_signing_bytes(&data),
    };
    let mut proof = json!({
        "key": format!("did:key:{multikey}#{multikey}"),
        "signature": hex::encode(ed25519_dalek::Signer::sign(key, &bytes).to_bytes()),
    });
    if let Some(anchor) = anchor {
        proof["anchor"] = json!(anchor);
    }
    json!({
        "author": format!("did:key:{multikey}"),
        "timestamp": TIMESTAMP,
        "data": serde_json::to_value(&data).expect("link to JSON"),
        "proof": proof,
    })
}

/// A real KEL: `m0`'s human incept listing device `d1`, then — when `revoked`
/// — the master's `revoke` of `d1` at seq 1. The events are the ones
/// `identityLog` answers; `fold` re-verifies them in the cache.
pub fn kel(store: &SigningKey, master_seed: u8, device_seed: u8, revoked: bool) -> Log {
    let master = key(master_seed);
    let next_master = key(master_seed + 1);
    let device_key = key(device_seed);
    let device = DeviceKey {
        id: "d1".into(),
        sign: multikey(&device_key),
        enc: x25519_multikey_of(&x25519_secret_of_ed25519(&device_key)),
        life: KeyLife::Standing,
    };
    let next = commitment(
        &multikey(&next_master),
        "a-next-salt-0123", // 16 bytes, as spec rule K13 wants
    );
    let mut e0 = incept_human(&master, next, vec![device]).expect("incept");
    cosign(&mut e0, "d1", &device_key).expect("cosign");
    let scid = derive_scid(&e0).expect("scid");
    if revoked {
        let chain = fold(std::slice::from_ref(&e0)).expect("the incept folds");
        let e1 = revoke(&chain, &master, &["d1".to_string()], None).expect("revoke");
        let hash = event_hash(&e1).expect("event hash");
        Log {
            did: did_of(&scid),
            events: vec![e0, e1],
            head: store_head(store, &scid, 1, &hash),
        }
    } else {
        let hash = event_hash(&e0).expect("event hash");
        Log {
            did: did_of(&scid),
            events: vec![e0],
            head: store_head(store, &scid, 0, &hash),
        }
    }
}

/// A `SignedHead` of `scid` at `seq`/`hash` signed by the store key the seed
/// trusts — what `identityLog`/`identityKeyOwner` answers carry and
/// `head::verify_head` checks against `identityStore.keys`.
pub fn store_head(store: &SigningKey, scid: &str, seq: u64, hash: &str) -> SignedHead {
    let store_did = format!("did:key:{}", multikey(store));
    let statement = HeadStatement {
        scid,
        seq,
        hash,
        time: 1_760_000_000,
        store: &store_did,
    };
    let sig =
        ed25519_dalek::Signer::sign(store, &statement.signing_bytes().expect("head statement"));
    SignedHead {
        scid: scid.into(),
        seq,
        hash: hash.into(),
        time: 1_760_000_000,
        store: store_did,
        sig: encode_proof_value(&sig.to_bytes()),
    }
}
/// A key log as the agent language answers it: its events and the store's head.
pub struct Log {
    pub did: String,
    pub events: Vec<Event>,
    pub head: SignedHead,
}

/// The `LogPage` the agent language's `identityLog` answers.
pub fn log_page(log: &Log) -> Value {
    json!({
        "events": log.events.iter().map(|event| serde_json::to_value(event).expect("event to JSON")).collect::<Vec<_>>(),
        "appendedAt": log.events.iter().map(|_| 1_760_000_000).collect::<Vec<u64>>(),
        "head": serde_json::to_value(&log.head).expect("head to JSON"),
        "vouched": false,
    })
}

/// The `KeyIndexEntry` its `identityKeyOwner` answers for the device key `key_id`.
pub fn key_index_entry(log: &Log, key_id: &str, added: u64, revoked: Option<u64>) -> Value {
    json!({
        "did": log.did,
        "keyId": key_id,
        "added": added,
        "revoked": revoked,
        "paused": false,
        "head": serde_json::to_value(&log.head).expect("head to JSON"),
    })
}

pub async fn call(method: &str, params: Value) -> Value {
    let frame = json!({ "id": 1, "type": method, "params": params }).to_string();
    let reply: Value = serde_json::from_str(&dispatch(frame).await).expect("a JSON reply frame");
    match reply.get("result") {
        Some(result) => result.clone(),
        None => panic!("{method} failed: {reply}"),
    }
}
