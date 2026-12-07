//! The link verdicts of the web executor when the agent language serves the
//! identity interface, through the public entries (`boot`, `dispatch`,
//! `language_host::register_*`). The signer's key log is resolved exactly as
//! native resolves it: `identityKeyOwner` on the host channel, then
//! `identityLog`, the store's head signature checked against the seed's
//! `identityStore.keys`, and `judge` reading the key map — the same functions,
//! the same verdicts.
//!
//! A test host stands in for the page's `createLanguageHost` call: a Closure
//! that answers `(language, export, args)` per a table the test fills. A key
//! the table does not know panics the call, so an unexpected lookup fails
//! loudly instead of answering a log by accident.
#![cfg(target_arch = "wasm32")]

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

use ad4m_hash_chain::{encode_ed25519_multikey, encode_proof_value};
use ad4m_identity_core::build::{cosign, incept_human, revoke};
use ad4m_identity_core::{
    commitment, derive_scid, did_of, event_hash, fold, signing_bytes, x25519_multikey_of,
    x25519_secret_of_ed25519, DeviceKey, Event, HeadStatement, KeyLife, LINK_DOMAIN,
};
use ed25519_dalek::SigningKey;
use rust_executor::identity::types::SignedHead;
use rust_executor::language_host::{register_language_exports, register_language_host};
use rust_executor::types::Link;
use rust_executor::web::boot::{boot, dispatch};
use serde::Serialize;
use serde_json::{json, Value};
use sha2::{Digest, Sha256};
use wasm_bindgen::prelude::*;
use wasm_bindgen_test::wasm_bindgen_test;

/// The address the seed pins as `agentLanguage`; the test host answers its
/// `identityLog` and `identityKeyOwner` calls under it.
const AGENT_LANGUAGE: &str = "agent-language-under-test";

/// A timestamp in the millis form `hash_data_and_timestamp` re-formats to, so
/// the signed bytes and the verified bytes are the same string.
const TIMESTAMP: &str = "2026-12-07T00:00:00.000Z";

/// What the test host answers for an `export:arg0` key. `Json` resolves the
/// `{ok, undefined}` envelope of `web-executor/js/language-host.ts`;
/// `Undefined` resolves it with `undefined: true` (the answer an
/// `identityLog`/`identityKeyOwner` that ends on `undefined` gives — judged
/// `Refused` by the backend, never `null`); `Throw` rejects the call as a
/// language error does.
#[derive(Clone)]
enum Answer {
    Json(Value),
    Undefined,
    Throw(String),
}

type Answers = Rc<RefCell<HashMap<String, Answer>>>;

/// The host function `register_language_host` takes: `(language, export,
/// args)` → a Promise of the envelope text. The Rc keeps the answers table
/// alive past `Closure::forget`.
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

/// What an anchored link signs under `coasys:link` (the executor's
/// `agent::signatures::AnchoredLink`: `{data, timestamp, anchor}` — JCS sorts
/// the members, so the same fields give the same bytes).
#[derive(Serialize)]
struct AnchoredLink<'a> {
    data: &'a Link,
    timestamp: &'a str,
    anchor: u64,
}

/// The bytes an unanchored link signs (`agent::signatures::hash_data_and_timestamp`:
/// sha256 of the serialized data followed by the millis timestamp string).
fn unanchored_signing_bytes(data: &Link) -> Vec<u8> {
    let mut hasher = Sha256::new();
    hasher.update(serde_json::to_vec(data).expect("serialize the link"));
    hasher.update(TIMESTAMP.as_bytes());
    hasher.finalize().to_vec()
}

/// A link expression signed by `key`, a `did:key` that is not the agent's.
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

/// A `SignedHead` of `scid` at `seq`/`hash` signed by the store key the seed
/// trusts — what `identityLog`/`identityKeyOwner` answers carry and
/// `head::verify_head` checks against `identityStore.keys`.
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

/// A real KEL: `m0`'s human incept listing device `d1`, then — when `revoked`
/// — the master's `revoke` of `d1` at seq 1. The events are the ones
/// `identityLog` answers; `fold` re-verifies them in the cache.
struct Log {
    did: String,
    events: Vec<Event>,
    head: SignedHead,
}

fn kel(store: &SigningKey, master_seed: u8, device_seed: u8, revoked: bool) -> Log {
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

/// The `LogPage` the agent language's `identityLog` answers.
fn log_page(log: &Log) -> Value {
    json!({
        "events": log.events.iter().map(|event| serde_json::to_value(event).expect("event to JSON")).collect::<Vec<_>>(),
        "appendedAt": log.events.iter().map(|_| 1_760_000_000).collect::<Vec<u64>>(),
        "head": serde_json::to_value(&log.head).expect("head to JSON"),
        "vouched": false,
    })
}

/// The `KeyIndexEntry` its `identityKeyOwner` answers for a device key.
fn key_index_entry(log: &Log, added: u64, revoked: Option<u64>) -> Value {
    json!({
        "did": log.did,
        "keyId": "d1",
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

/// Adds `link` as a link expression (judged as a peer's, `own == false`) and
/// returns its stored verdict and person.
async fn add_expression(uuid: &str, link: Value) -> (Value, Value) {
    let added = call(
        "perspective.addLinkExpression",
        json!({ "uuid": uuid, "link": link }),
    )
    .await;
    (
        added.get("verdict").cloned().unwrap_or(Value::Null),
        added.get("person").cloned().unwrap_or(Value::Null),
    )
}

#[wasm_bindgen_test]
async fn verdicts_follow_the_log_the_agent_language_answers() {
    let answers: Answers = Rc::new(RefCell::new(HashMap::new()));
    register_language_host(serve_answers(answers.clone())).expect("a host call");
    register_language_exports(
        AGENT_LANGUAGE,
        vec!["identityKeyOwner".into(), "identityLog".into()],
    )
    .expect("the agent language's identity exports dispatch");

    // The store key the seed trusts for `coasys:head` signatures.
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
    let uuid = call("perspective.create", json!({ "name": "verdicts-identity" })).await["uuid"]
        .as_str()
        .expect("a perspective uuid")
        .to_string();

    // ── No log: the index answers null ─────────────────────────────────────
    //
    // `identityKeyOwner` answering `null` (or `notFound`) is `KeyLookup::NoLog`:
    // an unanchored link counts as before key logs (`valid`, no person); an
    // anchored one is `invalid` — the anchor claims a log no store knows.
    let gone = key(60);
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{}", multikey(&gone)),
        Answer::Json(Value::Null),
    );

    let (verdict, person) =
        add_expression(&uuid, foreign_link(&gone, "t-nolog-unanchored", None)).await;
    assert_eq!(
        (verdict, person),
        (json!({ "kind": "valid" }), Value::Null),
        "an unanchored link by a key no log lists"
    );
    let (verdict, _) =
        add_expression(&uuid, foreign_link(&gone, "t-nolog-anchored", Some(0))).await;
    assert_eq!(
        verdict,
        json!({ "kind": "invalid", "reason": "notListed" }),
        "an anchored link by a key no log lists"
    );

    // ── Listed and standing ────────────────────────────────────────────────
    //
    // A device key in a log whose head the store key signs: its unanchored
    // link is judged at the seq that added it (`valid`, with the person the
    // log names); an anchor at or below the trusted head `valid` too; an
    // anchor past it is `cantCheck`.
    let listed = kel(&store, 10, 70, false);
    let listed_key = key(70);
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{}", multikey(&listed_key)),
        Answer::Json(key_index_entry(&listed, 0, None)),
    );
    answers.borrow_mut().insert(
        format!("identityLog:{}", listed.did),
        Answer::Json(log_page(&listed)),
    );

    let (verdict, person) = add_expression(
        &uuid,
        foreign_link(&listed_key, "t-listed-unanchored", None),
    )
    .await;
    assert_eq!(
        (verdict, person),
        (json!({ "kind": "valid" }), json!(listed.did)),
        "an unanchored link by a listed device key"
    );
    let (verdict, person) = add_expression(
        &uuid,
        foreign_link(&listed_key, "t-listed-anchored", Some(0)),
    )
    .await;
    assert_eq!(
        (verdict, person),
        (json!({ "kind": "valid" }), json!(listed.did)),
        "an anchor at the trusted head"
    );
    let (verdict, _) =
        add_expression(&uuid, foreign_link(&listed_key, "t-listed-ahead", Some(9))).await;
    assert_eq!(
        verdict,
        json!({ "kind": "cantCheck" }),
        "an anchor past the trusted head"
    );

    // ── Revoked ────────────────────────────────────────────────────────────
    //
    // `d1` revoked at seq 1 of its log: a link anchored at the revoke is
    // `invalid`; one anchored before it — and an unanchored one, judged at the
    // seq that added the key — is `flagged`: nothing orders its entry against
    // the revocation until the space's order does.
    let revoked = kel(&store, 20, 71, true);
    let revoked_key = key(71);
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{}", multikey(&revoked_key)),
        Answer::Json(key_index_entry(&revoked, 0, Some(1))),
    );
    answers.borrow_mut().insert(
        format!("identityLog:{}", revoked.did),
        Answer::Json(log_page(&revoked)),
    );

    let (verdict, _) =
        add_expression(&uuid, foreign_link(&revoked_key, "t-revoked-at", Some(1))).await;
    assert_eq!(
        verdict,
        json!({ "kind": "invalid", "reason": "revoked" }),
        "an anchor at the revocation"
    );
    let (verdict, _) = add_expression(
        &uuid,
        foreign_link(&revoked_key, "t-revoked-before", Some(0)),
    )
    .await;
    assert_eq!(
        verdict,
        json!({ "kind": "flagged" }),
        "an anchor before the revocation, entered after it"
    );
    let (verdict, _) = add_expression(
        &uuid,
        foreign_link(&revoked_key, "t-revoked-unanchored", None),
    )
    .await;
    assert_eq!(
        verdict,
        json!({ "kind": "flagged" }),
        "an unanchored link by a key a revoke ended"
    );

    // ── `undefined` is a refusal, never "no log" ───────────────────────────
    //
    // An `identityKeyOwner` that ends on `undefined` is `Undefined::Refused` on
    // the wire — an error (`index_failed` + `note_pending`), so the signer is
    // `Unknown` and held pending: `cantCheck`. Answered as `null` it would be
    // `NoLog` and this unanchored link would count — which is what the
    // `{ok, undefined}` envelope exists to prevent.
    let refused = key(61);
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{}", multikey(&refused)),
        Answer::Undefined,
    );
    let (verdict, _) = add_expression(&uuid, foreign_link(&refused, "t-undefined", None)).await;
    assert_eq!(
        verdict,
        json!({ "kind": "cantCheck" }),
        "the agent language answering undefined"
    );

    // ── Unreachable ────────────────────────────────────────────────────────
    //
    // A thrown call (the store behind the agent language down): `Unavailable`,
    // the key index's breaker opens and the signer stays `Unknown`, held
    // pending — `cantCheck`, on an unanchored link too. (After the `undefined`
    // call above the breaker is already open, so the refusal may arrive from
    // `index_down` without reaching the host; the verdict is the same either
    // way.)
    let lost = key(62);
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{}", multikey(&lost)),
        Answer::Throw("the identity store is unreachable".into()),
    );
    let (verdict, _) = add_expression(&uuid, foreign_link(&lost, "t-lost", None)).await;
    assert_eq!(
        verdict,
        json!({ "kind": "cantCheck" }),
        "the identity index unreachable"
    );
}
