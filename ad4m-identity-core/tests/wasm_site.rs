//! The wasm-bindgen exports of the private record on the site (`wasm::site`): the page's own key,
//! version 1 with a host, and a linked browser that lists it, with the store's part (its receipt)
//! signed here (wasm32 + features `wasm`, `build`, `words`).
#![cfg(all(
    target_arch = "wasm32",
    feature = "wasm",
    feature = "build",
    feature = "words"
))]

use ad4m_identity_core::build::Signer;
use ad4m_identity_core::record::sign_receipt;
use ad4m_identity_core::wasm::site::*;
use ad4m_identity_core::wasm::*;
use ed25519_dalek::SigningKey;
use serde_json::{json, Value};
use wasm_bindgen::JsValue;
use wasm_bindgen_test::wasm_bindgen_test;

const NOW: f64 = 1_800_000_000.0;

fn js(value: &Value) -> JsValue {
    js_sys::JSON::parse(&value.to_string()).unwrap()
}

fn rust(value: &JsValue) -> Value {
    serde_json::from_str(&js_sys::JSON::stringify(value).unwrap().as_string().unwrap()).unwrap()
}

fn reason(e: JsValue) -> String {
    rust(&e)["reason"].as_str().unwrap().to_string()
}

fn store() -> SigningKey {
    SigningKey::from_bytes(&[7; 32])
}

fn store_did() -> String {
    format!("did:key:{}", Signer::key(&store()))
}

/// The page adds `key` to the log `events`.
fn add_key(master: &JsValue, events: &mut Vec<Value>, key: &SigningKey, enc: &EncKeyJs) {
    let link = OwnKeyLinkJs::open(
        master.clone(),
        js(&json!(events)),
        &Signer::key(key),
        &enc.multikey(),
        NOW,
    )
    .unwrap();
    let offer = rust(&link.signed_offer().unwrap());
    assert_eq!(offer["offer"]["offerId"], json!(link.offer_id()));
    assert_eq!(offer["offer"]["deviceKey"], json!(Signer::key(key)));
    let co_sig = proof_value(&Signer::sign(key, &link.claim_bytes().unwrap())).unwrap();
    let claim = rust(&link.claim(&co_sig).unwrap());
    assert_eq!(claim["encKey"], json!(enc.multikey()));
    let forged = proof_value(&[1; 64]).unwrap();
    assert!(link.claim(&forged).is_err());
    let add = link
        .add(master.clone(), js(&json!(events)), &co_sig)
        .unwrap();
    events.push(rust(&add));
}

/// What the store keeps and answers for a write.
fn put(write: &RecordWriteJs, events: &[Value]) -> (JsValue, JsValue) {
    let chain = ad4m_identity_core::fold_json(events).unwrap();
    let sealed = serde_json::from_str(&write.body()).unwrap();
    ad4m_identity_core::record::check_sealed(&sealed, &chain).unwrap();
    let at = chain.head();
    let receipt = sign_receipt(chain.id(), &sealed, &at, NOW as u64, &store()).unwrap();
    (
        js(&json!({ "record": sealed, "receipt": receipt })),
        js(&json!({ "version": sealed.version, "receipt": receipt })),
    )
}

#[wasm_bindgen_test]
fn a_page_writes_its_hosts_and_a_linked_browser_lists_them() {
    let entropy = [3; 16];
    let created = create_log(&entropy).unwrap();
    let get = |name: &str| js_sys::Reflect::get(&created, &name.into()).unwrap();
    let (master, scid) = (get("master"), get("scid").as_string().unwrap());
    let mut events = rust(&get("events")).as_array().unwrap().clone();

    let (phone_enc, computer_enc) = (EncKeyJs::generate(), EncKeyJs::generate());
    let keys = [11, 12, 13].map(|n| SigningKey::from_bytes(&[n; 32]));
    add_key(&master, &mut events, &keys[0], &phone_enc);
    add_key(&master, &mut events, &keys[1], &EncKeyJs::generate());
    add_key(&master, &mut events, &keys[2], &computer_enc);

    let recovery = recovery_key(&entropy).unwrap();
    let did = store_did();
    let open = |enc: &EncKeyJs, marks: JsValue, recovery: Option<String>| {
        SiteRecordJs::with_key(&scid, &did, marks, enc, "Phone", recovery).unwrap()
    };
    let mut phone = open(&phone_enc, JsValue::UNDEFINED, Some(recovery));
    assert_eq!(phone.path(), format!("/v1/private/{scid}"));
    let log = js(&json!(events));
    assert!(phone
        .read(log.clone(), JsValue::NULL)
        .unwrap()
        .is_undefined());
    let changes = json!([
        { "type": "host", "keyId": "d2", "name": "Host", "kind": "community-host",
          "address": "https://host.example/" },
        { "type": "browser", "keyId": "d3", "name": "Firefox" },
    ]);
    let write = phone
        .write(
            master.clone(),
            log.clone(),
            JsValue::UNDEFINED,
            js(&changes),
            NOW,
        )
        .unwrap();
    assert!(!write.header().is_empty() && !write.started_over());
    let (stored, answer) = put(&write, &events);
    phone.written(&write, log.clone(), answer).unwrap();
    assert_eq!(rust(&phone.marks().unwrap())["seen"]["version"], json!(1));

    let mut computer = open(&computer_enc, JsValue::UNDEFINED, None);
    let listed = rust(&computer.read(log.clone(), stored.clone()).unwrap());
    let host = json!({ "keyId": "d2", "name": "Host", "kind": "community-host",
        "url": "https://host.example", "loopback": false });
    assert_eq!(listed["hosts"], json!([host]));
    assert_eq!(listed["record"]["devices"]["d1"]["name"], json!("Phone"));
    assert_eq!(listed["recoverable"], json!(true));

    let mut words = SiteRecordJs::with_words(&scid, &did, JsValue::UNDEFINED, &entropy).unwrap();
    let by_words = rust(&words.read(log.clone(), stored.clone()).unwrap());
    assert_eq!(by_words["record"], listed["record"]);

    // The marks come back from storage and refuse a store that lost the record.
    let mut later = open(&phone_enc, phone.marks().unwrap(), None);
    let lost = later.read(log.clone(), JsValue::UNDEFINED).unwrap_err();
    assert_eq!(reason(lost), "rollback");
    let bad = js(
        &json!([{ "type": "host", "keyId": "d2", "name": "x", "kind": "server",
        "address": "http://host.example" }]),
    );
    let refused = later.write(master, log, stored, bad, NOW).err().unwrap();
    assert_eq!(reason(refused), "Address");
}

#[wasm_bindgen_test]
fn the_helpers_answer() {
    assert!(record_moved(409, js(&json!({ "error": "version" }))));
    assert!(!record_moved(403, JsValue::UNDEFINED));
    let url = host_url("wss://host.example").unwrap();
    assert_eq!(url, "https://host.example");
    assert_eq!(host_url("http://host.example"), None);
}
