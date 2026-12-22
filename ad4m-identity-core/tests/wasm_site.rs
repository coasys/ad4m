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
use ad4m_identity_core::HeadStatement;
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

/// The store's page of the whole log, its head signed.
fn page_of(events: &[Value]) -> Value {
    let chain = ad4m_identity_core::fold_json(events).unwrap();
    let (head, store_did) = (chain.head(), store_did());
    let statement = HeadStatement {
        scid: chain.id(),
        seq: head.seq,
        hash: &head.hash,
        time: NOW as u64,
        store: &store_did,
    };
    let sig = Signer::sign(&store(), &statement.signing_bytes().unwrap());
    json!({
        "events": events, "appendedAt": vec![NOW as u64; events.len()], "vouched": false,
        "head": { "scid": chain.id(), "seq": head.seq, "hash": head.hash, "time": NOW as u64,
                  "store": store_did, "sig": proof_value(&sig).unwrap() },
    })
}

#[wasm_bindgen_test]
fn the_words_change_the_master_key_and_the_log_is_saved() {
    let entropy = js_sys::Uint8Array::from(&[5; 16][..]);
    let created = create_log(&[5; 16]).unwrap();
    let get = |of: &JsValue, name: &str| js_sys::Reflect::get(of, &name.into()).unwrap();
    let (old, scid) = (get(&created, "master"), get(&created, "scid"));
    let scid = scid.as_string().unwrap();
    let mut events = rust(&get(&created, "events")).as_array().unwrap().clone();
    let phone = SigningKey::from_bytes(&[21; 32]);
    add_key(&old, &mut events, &phone, &EncKeyJs::generate());

    let listed = rust(&list_devices(js(&json!(events)), JsValue::UNDEFINED).unwrap());
    let device = json!({ "keyId": "d1", "key": Signer::key(&phone), "added": 1,
        "life": "browser", "mayKeepMaster": false });
    assert_eq!(listed, json!([device]));

    assert!(WordsRotationJs::new(&js_sys::Uint8Array::new_with_length(32)).is_err());
    let words = WordsRotationJs::new(&entropy).unwrap();
    let first = ed25519_multikey(
        SigningKey::from_bytes(
            &js_sys::Uint8Array::from(get(&old, "secret"))
                .to_vec()
                .try_into()
                .unwrap(),
        )
        .verifying_key()
        .as_bytes(),
    );
    assert_eq!(words.first_key().unwrap(), first.unwrap());
    let next = words.next_key(js(&json!(events))).unwrap();
    let build = |owner: JsValue, choice: Value, refused: JsValue| {
        let log = js(&json!(events));
        words.build(JsValue::UNDEFINED, log, owner, js(&choice), NOW, refused)
    };
    let choice = json!({ "keep": [], "revoke": ["d1"] });
    let unasked = build(JsValue::UNDEFINED, choice.clone(), JsValue::UNDEFINED);
    assert!(unasked.is_err());
    let did = js(&json!({ "did": format!("did:scid:coasys:1:{scid}"), "keyId": "m1" }));
    let behind = build(did, choice.clone(), JsValue::UNDEFINED).unwrap_err();
    assert_eq!(reason(behind), "LogBehind");
    let nobody_asked = json!({ "keep": [], "revoke": [] });
    let new = build(JsValue::NULL, nobody_asked, JsValue::UNDEFINED).unwrap_err();
    assert_eq!(reason(new), "NewDevices");

    let built = build(JsValue::NULL, choice.clone(), JsValue::UNDEFINED).unwrap();
    let (master, pending) = (get(&built, "master"), rust(&get(&built, "pending")));
    let secret = js_sys::Uint8Array::from(get(&master, "secret"));
    assert_eq!(
        (get(&master, "index").as_f64(), secret.length()),
        (Some(1.0), 32)
    );
    let made: [u8; 32] = secret.to_vec().try_into().unwrap();
    assert_eq!(Signer::key(&SigningKey::from_bytes(&made)), next);
    let twice = build(JsValue::NULL, choice, js(&pending)).unwrap();
    assert_eq!(get(&get(&twice, "master"), "index").as_f64(), Some(2.0));

    let settle = |events: &[Value]| {
        let (pending, log) = (js(&pending), js(&json!(events)));
        rust(&settle_rotation(&scid, JsValue::UNDEFINED, master.clone(), pending, log).unwrap())
    };
    assert_eq!(
        settle(&events),
        json!({ "state": "send", "events": pending["events"] })
    );
    let mut lost = events.clone();
    add_key(
        &old,
        &mut lost,
        &SigningKey::from_bytes(&[22; 32]),
        &EncKeyJs::generate(),
    );
    let again = json!({ "state": "again", "current": false, "left": ["d1"] });
    assert_eq!(settle(&lost), again);
    events.extend(pending["events"].as_array().unwrap().clone());
    assert_eq!(settle(&events), json!({ "state": "done" }));
    let log = js(&json!(events));
    let old = sign_revoke(old, log.clone(), vec!["d1".into()]).unwrap_err();
    assert_eq!(reason(old), "NotMaster");
    let empty = js(&json!({ "devices": {}, "pendingRevocations": [] }));
    let sent = send_master(master, log, empty, &store_did(), NOW).unwrap();
    assert_eq!(rust(&sent), json!([]));

    let pages = js(&json!([page_of(&events)]));
    let text = key_log_file(&scid, pages, JsValue::UNDEFINED).unwrap();
    let checked = verify_key_log_file(&text, Some(scid.clone()), vec![store_did()]).unwrap();
    let checked = rust(&checked);
    assert_eq!(
        (&checked["lines"], &checked["storeTrusted"]),
        (&json!(4), &json!(true))
    );
    assert_eq!(
        (&checked["master"]["key"], &checked["keys"]),
        (&json!(next), &json!([]))
    );
    let bent = text
        .replacen("\"since\"", "\"x\"", 1)
        .replacen("[\"d1\"]", "[\"d2\"]", 1);
    let refused = rust(&verify_key_log_file(&bent, None, vec![]).unwrap_err());
    assert_eq!(
        (&refused["reason"], &refused["log"]["code"]),
        (&json!("Log"), &json!("policy"))
    );
}
