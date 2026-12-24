//! `identity.status` on the web executor, through the real handler map (#2199 review): the
//! unbound answer (device key, no identity), the bound answer from a key log the agent
//! language serves (DID, key record, head), the same answer from the cache once the language
//! fails, the capability guard at the handler boundary, and the session the call acts as.
//! Every answer is checked for key material: only public multikeys, never a secret.
#![cfg(target_arch = "wasm32")]

mod verdict_support;

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;
use std::sync::Arc;

use ad4m_identity_core::build::{cosign, incept_human, Signer};
use ad4m_identity_core::{commitment, derive_scid, did_of, event_hash, DeviceKey, KeyLife};
use rust_executor::agent::capabilities::{
    Capability, ListenerReach, AGENT_AUTH_CAPABILITY, AGENT_READ_CAPABILITY,
};
use rust_executor::api::ws_handler::build_handler_map;
use rust_executor::language_host::{register_language_exports, register_language_host};
use rust_executor::types::RequestContext;
use rust_executor::web::boot::boot;
use serde_json::{json, Value};
use verdict_support::*;
use wasm_bindgen_test::wasm_bindgen_test;

/// The main agent's wallet key as an identity-core signer: the device proof on the incept.
struct Wallet(String);

impl Signer for Wallet {
    fn key(&self) -> String {
        self.0.clone()
    }
    fn sign(&self, bytes: &[u8]) -> [u8; 64] {
        rust_executor::agent::sign(bytes)
            .expect("the wallet signs")
            .try_into()
            .expect("an Ed25519 signature")
    }
}

fn ctx(token: &str, reach: ListenerReach) -> Arc<RequestContext> {
    Arc::new(RequestContext::open(token, &None, reach).expect("a session"))
}

/// The page's own connection: loopback, no admin credential, so the operator.
fn operator() -> Arc<RequestContext> {
    ctx("", ListenerReach::Loopback)
}

/// A caller with no token on a listener the network reaches.
fn anonymous() -> Arc<RequestContext> {
    ctx("", ListenerReach::Network)
}

async fn rpc(
    method: &str,
    params: Value,
    ctx: Arc<RequestContext>,
) -> Result<Value, (u16, String)> {
    build_handler_map()
        .dispatch(method, params, ctx)
        .await
        .map_err(|e| (e.code, e.message))
}

/// A token for the main agent with `caps`, through the real consent flow.
async fn grant(caps: &[Capability]) -> String {
    let info = json!({
        "appName": "status test app",
        "appDesc": "reads identity.status",
        "appDomain": "status.example",
        "capabilities": caps,
    });
    let request_id = rpc(
        "agent.requestCapability",
        json!({ "authInfo": info }),
        anonymous(),
    )
    .await
    .expect("anyone may request");
    let request_id = request_id.as_str().expect("a request id").to_string();
    let auth = json!({ "requestId": request_id, "auth": info }).to_string();
    let code = rpc(
        "agent.permitCapability",
        json!({ "auth": auth }),
        operator(),
    )
    .await
    .expect("the operator permits");
    let token = rpc(
        "agent.generateJwt",
        json!({ "requestId": request_id, "rand": code }),
        anonymous(),
    )
    .await
    .expect("the app redeems its code");
    token.as_str().expect("a token").to_string()
}

/// No secret in the answer: every string is public (a DID, a `z6Mk`/`z6LS` multikey, a
/// hash, a signature, a URL), and no member is named like a secret.
fn assert_no_key_material(status: &Value, secrets: &[String]) {
    let text = status.to_string();
    for secret in secrets {
        assert!(!text.contains(secret.as_str()), "a secret in {text}");
    }
    fn walk(value: &Value, path: &str) {
        match value {
            Value::Object(map) => {
                for (k, v) in map {
                    let lower = k.to_lowercase();
                    assert!(
                        ![
                            "secret",
                            "private",
                            "seed",
                            "mnemonic",
                            "keystore",
                            "passphrase"
                        ]
                        .iter()
                        .any(|word| lower.contains(word)),
                        "a secret-named member {path}.{k}"
                    );
                    walk(v, &format!("{path}.{k}"));
                }
            }
            Value::Array(items) => items.iter().for_each(|v| walk(v, path)),
            _ => {}
        }
    }
    walk(status, "status");
}

#[wasm_bindgen_test]
async fn identity_status_answers_unbound_bound_and_cached_and_keeps_its_guard() {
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
            "identityStore": { "url": "https://identity-store.test", "keys": [multikey(&store)] },
        },
    });
    boot(&config.to_string()).expect("boot");
    call("agent.generate", json!({ "passphrase": "p" })).await;
    let did = rust_executor::agent::did();
    let device = did.strip_prefix("did:key:").expect("a did:key").to_string();
    let wallet_secret = hex::encode(
        rust_executor::wallet::wallet_backend()
            .get_secret_key(rust_executor::wallet::KEY_NAME_MAIN)
            .expect("the main key's secret"),
    );
    let secrets = vec![wallet_secret, "\"p\"".to_string()];

    // ── Unbound: the device key, no identity ───────────────────────────────
    let unbound = rpc("identity.status", json!({}), operator())
        .await
        .expect("the operator reads identity.status");
    assert_eq!(
        unbound["deviceKey"],
        json!(device),
        "the wallet's public key"
    );
    let enc = unbound["deviceEnc"]
        .as_str()
        .expect("a deviceEnc")
        .to_string();
    assert!(enc.starts_with("z6LS"), "an X25519 multikey: {enc}");
    for absent in [
        "did",
        "keyId",
        "revoked",
        "unlinked",
        "head",
        "fork",
        "storeBehind",
        "newerFormat",
    ] {
        assert!(
            unbound[absent].is_null(),
            "unbound: {absent} is {}",
            unbound[absent]
        );
    }
    assert_eq!(
        unbound["store"],
        json!({
            "url": "https://identity-store.test",
            "trusted": true,
            "protocol": null,
            "outdated": false,
        }),
        "the seed's store"
    );
    assert_no_key_material(&unbound, &secrets);

    // ── Unauthorized: anonymous and a grant without AGENT_READ are refused ──
    let (code, message) = rpc("identity.status", json!({}), anonymous())
        .await
        .expect_err("an anonymous caller is refused");
    assert_eq!(code, 403, "{message}");
    assert!(
        !message.contains(&device),
        "a refusal names no key: {message}"
    );
    let auth_only = grant(&[AGENT_AUTH_CAPABILITY.clone()]).await;
    let (code, message) = rpc(
        "identity.status",
        json!({}),
        ctx(&auth_only, ListenerReach::Network),
    )
    .await
    .expect_err("a grant without agent read is refused");
    assert_eq!(code, 403, "{message}");

    // ── Session context: a grant acts as its agent, here the main agent ────
    let reader = grant(&[AGENT_READ_CAPABILITY.clone()]).await;
    let reader_ctx = ctx(&reader, ListenerReach::Network);
    assert_eq!(
        reader_ctx.session.acts_as_did().as_deref(),
        Some(did.as_str())
    );
    let granted = rpc("identity.status", json!({}), reader_ctx.clone())
        .await
        .expect("a grant with agent read reads identity.status");
    assert_eq!(
        granted, unbound,
        "the grant's session acts as the main agent"
    );

    // ── Bound: a log listing this device, served by the agent language ─────
    let master = key(10);
    let next = commitment(&multikey(&key(11)), "a-next-salt-0123");
    let listed = DeviceKey {
        id: "d1".into(),
        sign: device.clone(),
        enc: enc.clone(),
        life: KeyLife::Standing,
    };
    let mut e0 = incept_human(&master, next, vec![listed]).expect("incept");
    cosign(&mut e0, "d1", &Wallet(device.clone())).expect("the wallet cosigns");
    let scid = derive_scid(&e0).expect("scid");
    let hash = event_hash(&e0).expect("event hash");
    let log = Log {
        did: did_of(&scid),
        events: vec![e0],
        head: store_head(&store, &scid, 0, &hash),
    };
    answers.borrow_mut().insert(
        format!("identityLog:{}", log.did),
        Answer::Json(log_page(&log)),
    );
    answers.borrow_mut().insert(
        format!("identityKeyOwner:{device}"),
        Answer::Json(key_index_entry(&log, "d1", 0, None)),
    );
    rust_executor::db_backend::db_backend()
        .set_agent_identity(&did, &scid, 1_760_000_000)
        .expect("bind the agent to the identity");

    let bound = rpc("identity.status", json!({}), reader_ctx.clone())
        .await
        .expect("identity.status once bound");
    assert_eq!(bound["did"], json!(log.did), "the bound identity");
    assert_eq!(bound["deviceKey"], json!(device));
    assert_eq!(
        bound["keyId"],
        json!("d1"),
        "the key record listing this device"
    );
    assert!(
        bound["revoked"].is_null() && bound["unlinked"].is_null(),
        "{bound}"
    );
    assert_eq!(bound["head"]["seq"], json!(0), "{bound}");
    assert_eq!(bound["head"]["hash"], json!(hash), "the accepted head");
    assert_eq!(bound["head"]["scid"], json!(scid));
    assert_no_key_material(&bound, &secrets);

    // ── Cached: the language fails, the cache still answers ────────────────
    answers.borrow_mut().insert(
        format!("identityLog:{}", log.did),
        Answer::Throw("the store is down".into()),
    );
    let cached = rpc("identity.status", json!({}), operator())
        .await
        .expect("identity.status from the cache");
    assert_eq!(cached["did"], bound["did"], "{cached}");
    assert_eq!(cached["keyId"], bound["keyId"], "{cached}");
    assert_eq!(cached["head"], bound["head"], "{cached}");
    assert_no_key_material(&cached, &secrets);

    // The guard still holds once bound.
    let (code, _) = rpc("identity.status", json!({}), anonymous())
        .await
        .expect_err("an anonymous caller is still refused");
    assert_eq!(code, 403);
}
