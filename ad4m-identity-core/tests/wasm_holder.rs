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

/// "Link this browser" through the exports of both pages, with the key of the computer's page
/// signing bytes only (WebCrypto's part).
#[wasm_bindgen_test]
fn a_phone_page_links_a_browser_by_its_typed_code() {
    let created = create_log(&entropy_of(&new_master().unwrap())).unwrap();
    let held = js_sys::Reflect::get(&created, &"master".into()).unwrap();
    let events = rust(&created)["events"].clone();
    let key = SigningKey::from_bytes(&[55; 32]);
    let me = key.key();
    let sign = |bytes: &[u8]| proof_value(&Signer::sign(&key, bytes)).unwrap();
    let enc = EncKeyJs::generate();
    let r = new_r();
    let mut codes = CodeChainJs::new();
    let string = device_string(
        &me,
        &enc.multikey(),
        &r,
        &codes.commit(),
        NOW + 300.0,
        None,
        "https://store.example",
    )
    .unwrap();

    let mut phone = BrowserLinkJs::open(
        held.clone(),
        js(&events),
        &device_link(&string).unwrap(),
        "https://store.example",
        "did:key:z6MkStore",
        NOW,
        None,
    )
    .unwrap();
    let requests = rust(&phone.requests().unwrap());
    assert_eq!(
        requests["signedOffer"]["offer"]["offerId"],
        phone.offer_id()
    );
    assert_eq!(phone.expires(), NOW + 180.0);

    let address = pre_inbox_address(&me, &r).unwrap();
    assert_eq!(requests["inboxPath"], format!("/v1/inbox/pre/{address}"));
    let body: Value = serde_json::from_str(requests["inboxBody"].as_str().unwrap()).unwrap();
    let payload = open_message(&enc, &address, &r, body["sealed"].as_str().unwrap()).unwrap();
    let chain = KelChainJs::fold(js(&events)).unwrap();
    let accept = rust(&check_message(payload, &me, &chain, NOW).unwrap());
    assert_eq!(accept["kind"], "claim-offer");
    let ticket = js(&accept["ticket"]);
    let co_sig = sign(&claim_bytes(ticket.clone(), &me, &enc.multikey(), false).unwrap());
    let reveal = codes.reveal_for(&phone.offer_id()).unwrap();
    let claimed = claim(ticket, &me, &enc.multikey(), false, None, &co_sig, &reveal).unwrap();
    let claimed: link::Claim = serde_json::from_value(rust(&claimed)).unwrap();
    let view = serde_json::to_value(link::claim_view(&claimed, NOW as u64 + 1)).unwrap();
    let code = match_code(&chain.id(), &phone.offer_id(), &me, &r, &reveal);

    let seen = rust(&phone.check_claim(js(&view), NOW + 1.0).unwrap());
    assert_eq!(seen["deviceKey"], me);
    assert!(seen.get("matchCode").is_none());
    let add = rust(
        &phone
            .approve(
                held.clone(),
                js(&events),
                js(&view),
                &code.to_lowercase(),
                NOW + 2.0,
            )
            .unwrap(),
    );
    let mut grown = events.as_array().unwrap().clone();
    grown.push(add);
    let grown = Value::Array(grown);
    let chain = KelChainJs::fold(js(&grown)).unwrap();
    assert_eq!(chain.device_key_id(&me).as_deref(), Some("d1"));
    // One answer per link.
    let again = phone.approve(held.clone(), js(&events), js(&view), &code, NOW + 3.0);
    assert_eq!(rust(&again.err().unwrap())["reason"], "Ended");

    let revoke = rust(&sign_revoke(held, js(&grown), vec!["d1".into()]).unwrap());
    let mut ended = grown.as_array().unwrap().clone();
    ended.push(revoke);
    let chain = KelChainJs::fold(js(&Value::Array(ended))).unwrap();
    assert_eq!(chain.device_key_id(&me), None);
}

fn vector_words() -> Vec<String> {
    "abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon about"
        .split(' ')
        .map(str::to_string)
        .collect()
}

#[wasm_bindgen_test]
fn the_master_of_the_vector_words_is_the_key_createlog_keeps() {
    let words = vector_words();
    let master = master_from_words(words.clone(), None).unwrap();
    // Master key 0 of the words' entropy is what `createLog` keeps.
    let entropy = master_entropy_from_words(words.clone()).unwrap();
    let created = create_log(&entropy).unwrap();
    assert_eq!(
        rust(&master),
        rust(&js_sys::Reflect::get(&created, &"master".into()).unwrap())
    );
    assert_eq!(rust(&master)["index"], 0);
    assert_eq!(
        rust(&master_from_words(words.clone(), Some(1.0)).unwrap())["index"],
        1
    );
}

#[wasm_bindgen_test]
fn an_index_that_is_not_a_u32_is_refused() {
    for bad in [
        1.5,
        -1.0,
        4294967296.0,
        f64::NAN,
        f64::INFINITY,
        f64::NEG_INFINITY,
    ] {
        let error = rust(&master_from_words(vector_words(), Some(bad)).unwrap_err());
        assert_eq!(error["code"], "malformed", "index {bad}");
        assert_eq!(error["reason"], "a master key has an index", "index {bad}");
        #[cfg(feature = "test-forgery")]
        assert_eq!(
            rust(&sign_key_statement(vector_words(), js(&json!({})), Some(bad)).unwrap_err())
                ["code"],
            "malformed",
            "index {bad}"
        );
    }
    // `u32::MAX` passes the index check; the derivation (hardened indexes stop below 2**31) says no.
    let top = rust(&master_from_words(vector_words(), Some(4294967295.0)).unwrap_err());
    assert_ne!(top["code"], "malformed");
}

#[cfg(feature = "test-forgery")]
#[wasm_bindgen_test]
fn the_master_of_the_vector_words_signs_a_native_statement() {
    let words = vector_words();
    let master = master_from_words(words.clone(), None).unwrap();
    let statement = json!({ "v": 1, "purpose": "login", "client": { "kind": "native" },
                            "executor": "did:key:z6MkExecutor", "challenge": "c-1",
                            "audience": "https://host.example" });
    let signed = rust(&sign_key_statement(words.clone(), js(&statement), None).unwrap());
    let key = Signer::key(&SigningKey::from_bytes(&bs58_secret(&master)));
    assert_eq!(signed["statement"]["key"], json!(key));
    let sig = ad4m_hash_chain::decode_proof_value(signed["sig"].as_str().unwrap()).unwrap();
    assert!(verify_signed(
        SESSION_DOMAIN,
        &signed["statement"],
        &key,
        &sig
    ));
    // The web login export still refuses the same statement.
    assert!(sign_web_login(master, js(&signed["statement"])).is_err());
    let other = json!({ "key": "z6MkSomeoneElse", "client": { "kind": "native" } });
    assert_eq!(
        rust(&sign_key_statement(words, js(&other), None).unwrap_err())["reason"],
        "NotMaster"
    );
}

#[cfg(feature = "test-forgery")]
fn bs58_secret(master: &JsValue) -> [u8; 32] {
    let secret = js_sys::Reflect::get(master, &"secret".into()).unwrap();
    js_sys::Uint8Array::from(secret)
        .to_vec()
        .try_into()
        .unwrap()
}

#[wasm_bindgen_test]
fn bad_words_throw_a_code_without_the_words() {
    let mut typo = vector_words();
    typo[3] = "gardan".into();
    for error in [
        master_from_words(typo.clone(), None).unwrap_err(),
        master_from_words(vector_words()[..3].to_vec(), None).unwrap_err(),
        #[cfg(feature = "test-forgery")]
        sign_key_statement(typo, js(&json!({})), None).unwrap_err(),
    ] {
        let text = js_sys::JSON::stringify(&error)
            .unwrap()
            .as_string()
            .unwrap();
        assert_eq!(rust(&error)["code"], "words");
        assert!(
            !text.contains("gardan") && !text.contains("abandon"),
            "{text}"
        );
    }
}
