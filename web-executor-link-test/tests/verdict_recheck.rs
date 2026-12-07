//! A persisted verdict is not final for a listed signer: when the log the agent
//! language answers changes, the re-check judges the link again and the durable
//! link row takes the new verdict — what a restart reads back. Through the public
//! entries (`boot`, `dispatch`, `language_host::register_*`, `perspectives::
//! recheck_links`), with a test host standing in for the page's host.
//!
//! The signer's log first answers with a store-signed head below the key's `add`
//! (the key is listed, but past the trusted head — `Unknown`, never a breaker);
//! the link is `cantCheck` and its row persists `cantCheck@<VERIFIER_VERSION>`.
//! The next answer signs the head that covers the `add` and the `revoke`: the
//! re-check's lookup refreshes the log (an `Unknown` signer's lookup is not
//! freshness-gated), the link is judged `invalid:revoked`, and the row carries
//! `invalid:revoked@<VERIFIER_VERSION>` — the mirror the re-check would otherwise
//! never write.
#![cfg(target_arch = "wasm32")]

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

use ad4m_hash_chain::{encode_ed25519_multikey, encode_proof_value};
use ad4m_identity_core::build::{add_unsigned, cosign, incept_human, revoke};
use ad4m_identity_core::link::offer_commit;
use ad4m_identity_core::{
    commitment, derive_scid, did_of, event_hash, signing_bytes, x25519_multikey_of,
    x25519_secret_of_ed25519, DeviceKey, Event, HeadStatement, KeyLife, LINK_DOMAIN,
};
use ed25519_dalek::SigningKey;
use rust_executor::identity::types::SignedHead;
use rust_executor::language_host::{register_language_exports, register_language_host};
use rust_executor::perspectives::{recheck_links, Recheck};
use rust_executor::types::Link;
use rust_executor::web::boot::{boot, dispatch};
use serde::Serialize;
use serde_json::{json, Value};
use sha2::{Digest, Sha256};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

const AGENT_LANGUAGE: &str = "agent-language-under-test";
const TIMESTAMP: &str = "2026-12-07T00:00:00.000Z";

#[derive(Clone)]
#[allow(dead_code)]
enum Answer {
    Json(Value),
    Undefined,
    Throw(String),
}

type Answers = Rc<RefCell<HashMap<String, Answer>>>;

fn serve_answers(answers: Answers) -> js_sys::Function {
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

fn key(byte: u8) -> SigningKey {
    SigningKey::from_bytes(&[byte; 32])
}

fn multikey(key: &SigningKey) -> String {
    encode_ed25519_multikey(key.verifying_key().as_bytes())
}

#[derive(Serialize)]
struct AnchoredLink<'a> {
    data: &'a Link,
    timestamp: &'a str,
    anchor: u64,
}

fn unanchored_signing_bytes(data: &Link) -> Vec<u8> {
    let mut hasher = Sha256::new();
    hasher.update(serde_json::to_vec(data).expect("serialize the link"));
    hasher.update(TIMESTAMP.as_bytes());
    hasher.finalize().to_vec()
}

fn foreign_link(key: &SigningKey, target: &str, anchor: Option<u64>) -> Value {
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

fn store_head(store: &SigningKey, scid: &str, seq: u64, hash: &str) -> SignedHead {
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

struct Log {
    did: String,
    events: Vec<Event>,
    head: SignedHead,
}

/// `m0`'s human incept listing a decoy device `d1`; the `add` of the signing
/// device `d2` at seq 1, then the master's `revoke` of `d2` at seq 2, with the
/// store's head at `head_seq`. `d2`'s add sits at seq 1 so a head at `0` lists
/// it past the trusted head: `d1` in the incept would be listed at `0` already.
fn kel(store: &SigningKey, head_seq: u64) -> Log {
    let master = key(20);
    let next_master = key(21);
    let decoy_key = key(70);
    let device_key = key(71);
    let decoy = DeviceKey {
        id: "d1".into(),
        sign: multikey(&decoy_key),
        enc: x25519_multikey_of(&x25519_secret_of_ed25519(&decoy_key)),
        life: KeyLife::Standing,
    };
    let next = commitment(&multikey(&next_master), "a-next-salt-0123");
    let mut e0 = incept_human(&master, next, vec![decoy]).expect("incept");
    cosign(&mut e0, "d1", &decoy_key).expect("cosign");
    let scid = derive_scid(&e0).expect("scid");
    let chain = ad4m_identity_core::fold(std::slice::from_ref(&e0)).expect("the incept folds");
    let device = DeviceKey {
        id: "d2".into(),
        sign: multikey(&device_key),
        enc: x25519_multikey_of(&x25519_secret_of_ed25519(&device_key)),
        life: KeyLife::Standing,
    };
    let mut e1 = add_unsigned(
        &chain,
        device,
        &offer_commit(&[7u8; 32]),
        &encode_proof_value(&[9u8; 64]),
    )
    .expect("add");
    cosign(&mut e1, "m0", &master).expect("the master signs the add");
    let chain = ad4m_identity_core::fold(&[e0.clone(), e1.clone()]).expect("the add folds");
    let e2 = revoke(&chain, &master, &["d2".to_string()], None).expect("revoke");
    let events = vec![e0, e1, e2];
    let hash = event_hash(&events[head_seq as usize]).expect("event hash");
    Log {
        did: did_of(&scid),
        events,
        head: store_head(store, &scid, head_seq, &hash),
    }
}

fn log_page(log: &Log) -> Value {
    json!({
        "events": log.events.iter().map(|event| serde_json::to_value(event).expect("event to JSON")).collect::<Vec<_>>(),
        "appendedAt": log.events.iter().map(|_| 1_760_000_000).collect::<Vec<u64>>(),
        "head": serde_json::to_value(&log.head).expect("head to JSON"),
        "vouched": false,
    })
}

fn key_index_entry(log: &Log, key_id: &str, added: u64, revoked: Option<u64>) -> Value {
    json!({
        "did": log.did,
        "keyId": key_id,
        "added": added,
        "revoked": revoked,
        "paused": false,
        "head": serde_json::to_value(&log.head).expect("head to JSON"),
    })
}

async fn call(method: &str, params: Value) -> Value {
    let frame = json!({ "id": 1, "type": method, "params": params }).to_string();
    let reply: Value = serde_json::from_str(&dispatch(frame).await).expect("a JSON reply frame");
    match reply.get("result") {
        Some(result) => result.clone(),
        None => panic!("{method} failed: {reply}"),
    }
}

#[wasm_bindgen_test]
async fn a_rechecked_verdict_reaches_the_durable_row() {
    let answers: Answers = Rc::new(RefCell::new(HashMap::new()));
    register_language_host(serve_answers(answers.clone())).expect("a host call");
    register_language_exports(
        AGENT_LANGUAGE,
        vec!["identityKeyOwner".into(), "identityLog".into()],
    )
    .expect("the agent language's identity exports dispatch");

    let store = key(50);
    let config = json!({
        "seed": {
            "agentLanguage": AGENT_LANGUAGE,
            "identityStore": {
                "url": "https://identity-store.test",
                "keys": [multikey(&store)],
            },
        },
    });
    boot(&config.to_string()).expect("boot");
    call("agent.generate", json!({ "passphrase": "p" })).await;
    let uuid = call("perspective.create", json!({ "name": "verdict-recheck" })).await["uuid"]
        .as_str()
        .expect("a perspective uuid")
        .to_string();

    // ── Listed past the trusted head ───────────────────────────────────────
    //
    // The index names the log and the log holds the key's `add`, but the
    // store-signed head covers only the incept: the signer stays `Unknown`
    // (`note_pending`, not a failed index read — no breaker), the anchored link
    // is `cantCheck`, and its row persists `cantCheck@2`.
    let stale = kel(&store, 0);
    let revoked = kel(&store, 2);
    let device = key(71);
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{}", multikey(&device)),
        Answer::Json(key_index_entry(&stale, "d2", 1, None)),
    );
    answers.borrow_mut().insert(
        format!("identityLog:{}", stale.did),
        Answer::Json(log_page(&stale)),
    );

    let added = call(
        "perspective.addLinkExpression",
        json!({ "uuid": uuid, "link": foreign_link(&device, "t-recheck", Some(2)) }),
    )
    .await;
    assert_eq!(
        added.get("verdict").cloned().unwrap_or(Value::Null),
        json!({ "kind": "cantCheck" }),
        "listed past the trusted head"
    );
    let rows = rust_executor::db_backend::db_backend()
        .get_link_rows(&uuid)
        .expect("read rows");
    assert_eq!(
        rows.iter()
            .map(|row| row.verdict.as_deref())
            .collect::<Vec<_>>(),
        vec![Some("cantCheck@2")],
        "the write's verdict persisted"
    );

    // ── The head reaches the revoke ────────────────────────────────────────
    //
    // The store's head now covers seq 2, where `d2` is revoked. The re-check's
    // lookup refreshes the log (an `Unknown` signer's lookup reads the store
    // once, unfreshened), the link is judged `invalid:revoked`, and the row
    // carries it — a restart reads `invalid:revoked@2` back, not the `cantCheck`
    // the row would still hold without the mirror.
    answers.borrow_mut().insert(
        format!("identityLog:{}", revoked.did),
        Answer::Json(log_page(&revoked)),
    );
    assert!(
        recheck_links(&Recheck::CantCheck).await,
        "the re-check ran in every perspective"
    );

    let links = call(
        "perspective.queryLinks",
        json!({ "uuid": uuid, "target": "t-recheck", "includeUnverified": true }),
    )
    .await;
    assert_eq!(
        links[0].get("verdict").cloned().unwrap_or(Value::Null),
        json!({ "kind": "invalid", "reason": "revoked" }),
        "the store's verdict"
    );
    let rows = rust_executor::db_backend::db_backend()
        .get_link_rows(&uuid)
        .expect("read rows");
    assert_eq!(
        rows.iter()
            .map(|row| row.verdict.as_deref())
            .collect::<Vec<_>>(),
        vec![Some("invalid:revoked@2")],
        "the re-check's verdict persisted"
    );
}
