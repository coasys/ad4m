//! `PUT /v1/agents/{did}` of a `did:key` under `MEMBRANE_AUD`: the record needs a membrane of
//! this store's pass, whoever's identity the pass names. A `did:scid` record needs none.

mod common;

use ad4m_identity_core::link::OfferKind;
use ad4m_identity_core::{sign_request, MembranePass, MembraneRequest};
use axum::http::StatusCode;
use identity_store::Settings;
use serde_json::json;

use common::agent::{did_key, did_key_record, key, Device, Person};
use common::vouch::VouchServer;
use common::{Reply, TestStore, T0};

const AUD: &str = "ids.example";
const NOTE_TIME: u64 = T0 - 5;

fn on(settings: Settings) -> Settings {
    Settings {
        membrane_aud: Some(AUD.into()),
        ..settings
    }
}

/// A store with the membrane on and a vouched `alice` with a phone that holds a pass.
struct World {
    t: TestStore,
    alice: Person,
    phone: Device,
    pass: MembranePass,
    pass_sig: String,
    _server: VouchServer,
}

async fn world() -> World {
    let server = VouchServer::start(NOTE_TIME).await;
    let t = TestStore::with_settings(on(TestStore::vouch_settings(&server.url())));
    server.give("t-alice", "alice@example.org");
    let mut alice = Person::new("alice");
    let body = json!({
        "events": [serde_json::to_value(&alice.events[0]).unwrap()],
        "vouch": "t-alice",
    });
    let reply = t
        .post(&format!("/v1/logs/{}/events", alice.scid()), &body)
        .await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let phone = Device::new("alice phone");
    let id = t.link(&mut alice, &phone, OfferKind::Device).await;
    let header = alice.request(&id, &phone.key, "POST", "/v1/pass", b"", t.now() + 60);
    let reply = t
        .send("POST", "/v1/pass", Some(Vec::new()), Some(header))
        .await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    World {
        pass: serde_json::from_value(reply.body["pass"].clone()).unwrap(),
        pass_sig: reply.body["sig"].as_str().unwrap().to_string(),
        t,
        alice,
        phone,
        _server: server,
    }
}

impl World {
    /// The `X-Coasys-Membrane` value of a write the phone signs for `aud`.
    fn membrane(&self, aud: &str, method: &str, path: &str, body: &[u8]) -> String {
        let req = MembraneRequest::new(aud, method, path, body, self.t.now() + 60);
        sign_request(self.pass.clone(), self.pass_sig.clone(), req, |bytes| {
            ed25519_dalek::Signer::sign(&self.phone.key, bytes).to_bytes()
        })
        .unwrap()
        .encode()
        .unwrap()
    }
}

/// `PUT` of a fresh `did:key`'s record, with `membrane` when given.
async fn put_guest(
    t: &TestStore,
    name: &str,
    membrane: Option<&dyn Fn(&str, &[u8]) -> String>,
) -> Reply {
    let guest = key(name);
    let record = did_key_record(&guest, json!({ "perspective": {} }), 1);
    let path = format!("/v1/agents/{}", did_key(&guest));
    let body = serde_json::to_vec(&record).unwrap();
    let header = membrane.map(|make| make(&path, &body));
    t.send_with(
        "PUT",
        &path,
        Some(body),
        None,
        header
            .as_deref()
            .map(|h| vec![("x-coasys-membrane", h)])
            .unwrap_or_default()
            .as_slice(),
    )
    .await
}

fn assert_refused(reply: &Reply, reason: &str) {
    assert_eq!(reply.status, StatusCode::UNAUTHORIZED, "{}", reply.body);
    assert_eq!(reply.body["error"], "membrane-required", "{}", reply.body);
    assert_eq!(reply.body["reason"], reason, "{}", reply.body);
}

#[tokio::test]
async fn a_did_key_record_without_a_membrane_is_refused_when_the_setting_is_on() {
    let w = world().await;
    let reply = put_guest(&w.t, "guest", None).await;
    assert_refused(&reply, "missing");
    let path = format!("/v1/agents/{}", did_key(&key("guest")));
    assert_eq!(w.t.get(&path).await.status, StatusCode::NOT_FOUND);
}

#[tokio::test]
async fn a_did_key_record_without_a_membrane_is_stored_when_the_setting_is_off() {
    let t = TestStore::new();
    let reply = put_guest(&t, "guest", None).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}

#[tokio::test]
async fn a_did_key_record_under_a_valid_membrane_is_stored_whoever_the_pass_names() {
    let w = world().await;
    let make = |path: &str, body: &[u8]| w.membrane(AUD, "PUT", path, body);
    let reply = put_guest(&w.t, "guest", Some(&make)).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let path = format!("/v1/agents/{}", did_key(&key("guest")));
    assert_eq!(w.t.get(&path).await.status, StatusCode::OK);
}

#[tokio::test]
async fn a_membrane_for_another_service_or_another_write_is_refused() {
    let w = world().await;
    let other_aud = |path: &str, body: &[u8]| w.membrane("link.example", "PUT", path, body);
    assert_refused(
        &put_guest(&w.t, "guest", Some(&other_aud)).await,
        "audience",
    );
    let other_path =
        |_: &str, body: &[u8]| w.membrane(AUD, "PUT", "/v1/agents/did:key:other", body);
    assert_refused(&put_guest(&w.t, "guest", Some(&other_path)).await, "path");
    let other_body = |path: &str, _: &[u8]| w.membrane(AUD, "PUT", path, b"{}");
    assert_refused(&put_guest(&w.t, "guest", Some(&other_body)).await, "body");
    let garbage = |_: &str, _: &[u8]| "not-a-header".to_string();
    assert_refused(&put_guest(&w.t, "guest", Some(&garbage)).await, "malformed");
}

#[tokio::test]
async fn a_membrane_of_a_denied_identity_is_refused() {
    let w = world().await;
    // The pass was made before the identity was denied.
    let mut settings = w.t.store.settings.clone();
    settings.deny_dids = vec![w.alice.did()];
    let World {
        t,
        phone,
        pass,
        pass_sig,
        alice,
        _server,
    } = w;
    let t = t.restarted_with(settings);
    let w = World {
        t,
        phone,
        pass,
        pass_sig,
        alice,
        _server,
    };
    let make = |path: &str, body: &[u8]| w.membrane(AUD, "PUT", path, body);
    assert_refused(&put_guest(&w.t, "guest", Some(&make)).await, "denied");
}

#[tokio::test]
async fn a_did_scid_record_needs_no_membrane_when_the_setting_is_on() {
    let t = TestStore::with_settings(on(Settings {
        pow_bits: 8,
        ..Settings::default()
    }));
    let alice = Person::new("alice");
    t.publish(&alice).await;
    let path = format!("/v1/agents/{}", alice.did());
    let record = alice.agent_record(&alice.device_key(1), json!({ "perspective": {} }), 1);
    let body = serde_json::to_vec(&record).unwrap();
    let header = alice.request(
        "d1",
        &alice.device_key(1),
        "PUT",
        &path,
        &body,
        t.now() + 60,
    );
    let reply = t.send("PUT", &path, Some(body), Some(header)).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}
