//! The wasm-bindgen exports of the master key holder (`holder`) take the steps the site takes:
//! a new master, its words, the log, a node offer, the host's claim, the `add` and a web login
//! (wasm32 + feature `wasm`).
#![cfg(all(target_arch = "wasm32", feature = "wasm"))]

use ad4m_identity_core::build::Signer;
use ad4m_identity_core::link::{self, OfferString};
use ad4m_identity_core::wasm::*;
use ad4m_identity_core::{verify_signed, x25519_multikey_of, X25519Secret, SESSION_DOMAIN};
use ed25519_dalek::SigningKey;
use rand_core::OsRng;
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

fn entropy_of(master: &JsValue) -> Vec<u8> {
    js_sys::Uint8Array::from(js_sys::Reflect::get(master, &"entropy".into()).unwrap()).to_vec()
}

#[wasm_bindgen_test]
fn a_new_master_spells_its_words_and_comes_back_from_them() {
    let master = new_master().unwrap();
    let seed = entropy_of(&master);
    assert_eq!(seed.len(), 16);
    let public = js_sys::Reflect::get(&master, &"publicKeyMultibase".into())
        .unwrap()
        .as_string()
        .unwrap();
    assert!(public.starts_with("z6Mk"));
    let words = master_words(&seed).unwrap();
    assert_eq!(words.len(), 12);
    assert_eq!(master_entropy_from_words(words).unwrap(), seed);
    assert!(master_entropy_from_words(vec!["abandon".into()]).is_err());
    assert!(master_words(&[1u8; 32]).is_err());
}

#[wasm_bindgen_test]
fn the_site_creates_a_log_links_a_host_and_signs_a_web_login() {
    let master = new_master().unwrap();
    let entropy = entropy_of(&master);
    let public = js_sys::Reflect::get(&master, &"publicKeyMultibase".into())
        .unwrap()
        .as_string()
        .unwrap();

    let created_js = create_log(&entropy).unwrap();
    let held = js_sys::Reflect::get(&created_js, &"master".into()).unwrap();
    let created = rust(&created_js);
    // The master key crosses as `{ index, secret }`, a secret of 32 bytes.
    assert_eq!(created["master"]["index"], 0);
    assert_eq!(
        created["master"]["secret"].as_object().map(|o| o.len()),
        Some(32)
    );
    let events = created["events"].clone();
    assert_eq!(events.as_array().unwrap().len(), 1);
    assert_eq!(events[0]["op"], "incept");
    assert_eq!(events[0]["add"], json!([]));
    assert_eq!(
        created["did"],
        format!("did:scid:coasys:1:{}", created["scid"].as_str().unwrap())
    );
    assert_eq!(events[0]["master"], public);
    let handle = ad4m_identity_core::wasm::KelChainJs::fold(js(&events)).unwrap();
    assert_eq!(handle.id(), created["scid"].as_str().unwrap());

    // The offer, as the host's managed agent sees it.
    // The words give the same key back for the log.
    let restored = current_master(&entropy, js(&events)).unwrap();
    assert_eq!(rust(&restored), created["master"]);
    let stranger = {
        let other = new_master().unwrap();
        let other_log = create_log(&entropy_of(&other)).unwrap();
        js_sys::Reflect::get(&other_log, &"master".into()).unwrap()
    };
    let refused = rust(
        &open_node_offer(stranger, js(&events), "https://store.example", NOW)
            .err()
            .unwrap(),
    );
    assert_eq!(refused["reason"], "NotMaster");
    let opened =
        rust(&open_node_offer(held.clone(), js(&events), "https://store.example", NOW).unwrap());
    let string = OfferString::parse(opened["offerString"].as_str().unwrap()).unwrap();
    assert_eq!(opened["signedOffer"]["offer"]["kind"], "node");
    let s: [u8; link::SECRET_LEN] = bs58::decode(&string.s)
        .into_vec()
        .unwrap()
        .try_into()
        .unwrap();
    let device = SigningKey::from_bytes(&[77; 32]);
    let enc = x25519_multikey_of(&X25519Secret::random_from_rng(OsRng));
    let claim =
        link::make_claim(&string.scid, &string.offer_id, s, &device, enc, false, None).unwrap();
    let view = serde_json::to_value(link::claim_view(&claim, NOW as u64 + 1)).unwrap();

    let checked = rust(&check_claim(js(&opened["signedOffer"]), js(&view)).unwrap());
    assert_eq!(checked["deviceKey"], device.key());
    assert_eq!(checked["canKeepMaster"], false);
    assert_eq!(checked["matchCode"].as_str().unwrap().len(), 7);

    let add = rust(
        &sign_add(
            held.clone(),
            js(&events),
            js(&opened["signedOffer"]),
            js(&view),
        )
        .unwrap(),
    );
    let mut grown = events.as_array().unwrap().clone();
    grown.push(add);
    let handle = ad4m_identity_core::wasm::KelChainJs::fold(js(&Value::Array(grown))).unwrap();
    assert_eq!(rust(&handle.head().unwrap())["seq"], 1);

    let header = sign_store_request(
        held.clone(),
        js(&events),
        "did:key:z6MkStore",
        "GET",
        "/v1/offers/x",
        &[],
        NOW,
    )
    .unwrap();
    assert!(!header.is_empty());

    // A web login by the master; a native one is refused.
    let statement = json!({
        "v": 1, "purpose": "login", "scid": created["did"], "key": public,
        "executor": "did:key:z6MkExecutor", "audience": "https://host.example",
        "challenge": "c-1", "client": { "kind": "web", "origin": "https://coasys.id" },
        "codeChallenge": "x".repeat(43), "app": { "appId": "app", "capabilities": [] },
        "issuedAt": NOW as u64,
    });
    let signed = rust(&sign_web_login(held.clone(), js(&statement)).unwrap());
    let sig = ad4m_hash_chain::decode_proof_value(signed["sig"].as_str().unwrap()).unwrap();
    assert!(verify_signed(SESSION_DOMAIN, &statement, &public, &sig));
    let mut native = statement.clone();
    native["client"] = json!({ "kind": "native" });
    let refused = rust(&sign_web_login(held, js(&native)).err().unwrap());
    assert_eq!(refused["reason"], "NotWeb");
}
