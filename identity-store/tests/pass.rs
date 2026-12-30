//! Membrane passes (`POST /v1/pass`): who gets one and what it says. The vouching service is
//! the local one of `common::vouch`.

mod common;

use ad4m_identity_core::link::OfferKind;
use ad4m_identity_core::{verify_header, Expected, MembranePass, MembraneRequest};
use axum::http::StatusCode;
use identity_store::pass::PASS_TTL_S;
use identity_store::Settings;
use serde_json::json;

use common::agent::{multikey, Device, Person};
use common::vouch::VouchServer;
use common::{Reply, TestStore, T0};

const NOTE_TIME: u64 = T0 - 5;

async fn world(settings: impl FnOnce(Settings) -> Settings) -> (TestStore, VouchServer) {
    let server = VouchServer::start(NOTE_TIME).await;
    let t = TestStore::with_settings(settings(TestStore::vouch_settings(&server.url())));
    (t, server)
}

/// A published person with a vouching note (event #0 with its token).
async fn vouched(t: &TestStore, server: &VouchServer, name: &str) -> Person {
    server.give(&format!("t-{name}"), &format!("{name}@example.org"));
    let person = Person::new(name);
    let body = json!({
        "events": [serde_json::to_value(&person.events[0]).unwrap()],
        "vouch": format!("t-{name}"),
    });
    let reply = t
        .post(&format!("/v1/logs/{}/events", person.scid()), &body)
        .await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    person
}

/// `POST /v1/pass` signed by `key_id`/`signer` of `person`.
async fn ask_pass(
    t: &TestStore,
    person: &Person,
    key_id: &str,
    signer: &ed25519_dalek::SigningKey,
) -> Reply {
    let header = person.request(key_id, signer, "POST", "/v1/pass", b"", t.now() + 60);
    t.send("POST", "/v1/pass", Some(Vec::new()), Some(header))
        .await
}

fn assert_error(reply: &Reply, status: StatusCode, error: &str) {
    assert_eq!(reply.status, status, "{}", reply.body);
    assert_eq!(reply.body["error"], error, "{}", reply.body);
}

#[tokio::test]
async fn a_vouched_device_key_gets_a_pass_the_store_key_signed_and_the_key_signs_a_write_with_it() {
    let (t, server) = world(|s| s).await;
    let mut alice = vouched(&t, &server, "alice").await;
    let phone = Device::new("alice phone");
    let id = t.link(&mut alice, &phone, OfferKind::Device).await;

    let reply = ask_pass(&t, &alice, &id, &phone.key).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let pass: MembranePass = serde_json::from_value(reply.body["pass"].clone()).unwrap();
    let pass_sig = reply.body["sig"].as_str().unwrap().to_string();
    assert_eq!(pass.did, alice.did());
    assert_eq!(pass.key.as_str(), multikey(&phone.key));
    assert_eq!(pass.exp, T0 + PASS_TTL_S);

    // The pass and a request the device key signs pass the check a service runs.
    let req = MembraneRequest::new("files.example", "POST", "/store/k", b"{}", T0 + 60);
    let header = ad4m_identity_core::sign_request(pass.clone(), pass_sig, req, |bytes| {
        ed25519_dalek::Signer::sign(&phone.key, bytes).to_bytes()
    })
    .unwrap();
    let store_keys = vec![t.store_key()];
    let checked = verify_header(
        &header.encode().unwrap(),
        &Expected {
            aud: "files.example",
            method: "POST",
            path: "/store/k",
            body: b"{}",
            now: T0,
            store_keys: &store_keys,
        },
    )
    .unwrap();
    assert_eq!(checked, pass);
}

#[tokio::test]
async fn a_bot_key_of_a_vouched_identity_gets_a_pass_where_it_gets_no_other_answer() {
    let (t, server) = world(|s| s).await;
    let mut alice = vouched(&t, &server, "alice").await;
    let bot = Device::new("alice bot");
    let id = t.link(&mut alice, &bot, OfferKind::Bot).await;
    // A bot key signs no request for its owner elsewhere.
    let path = format!("/v1/notes/{}", alice.scid());
    let header = alice.request(&id, &bot.key, "POST", &path, b"{}", t.now() + 60);
    let refused = t
        .send("POST", &path, Some(b"{}".to_vec()), Some(header))
        .await;
    assert_error(&refused, StatusCode::FORBIDDEN, "signer");

    let reply = ask_pass(&t, &alice, &id, &bot.key).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    assert_eq!(reply.body["pass"]["key"], json!(multikey(&bot.key)));
}

#[tokio::test]
async fn a_sign_in_key_gets_no_pass() {
    let (t, server) = world(|s| s).await;
    let mut alice = vouched(&t, &server, "alice").await;
    let page = Device::new("alice browser");
    let id = t.link(&mut alice, &page, OfferKind::SignIn).await;
    let reply = ask_pass(&t, &alice, &id, &page.key).await;
    assert_error(&reply, StatusCode::FORBIDDEN, "sign-in-key");
}

/// A person published by a proof of work (no vouching token, so no note), with a device key.
async fn admitted_by_proof_of_work(t: &TestStore, name: &str) -> (Person, Device, String) {
    let mut person = Person::new(name);
    t.publish(&person).await;
    assert_eq!(t.admitted_by(&person.scid()), "brake");
    let phone = Device::new(&format!("{name} phone"));
    let id = t.link(&mut person, &phone, OfferKind::Device).await;
    (person, phone, id)
}

#[tokio::test]
async fn an_identity_admitted_by_a_proof_of_work_gets_a_pass_a_service_takes() {
    let (t, _server) = world(|s| s).await;
    let (alice, phone, id) = admitted_by_proof_of_work(&t, "alice").await;
    let reply = ask_pass(&t, &alice, &id, &phone.key).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let pass: MembranePass = serde_json::from_value(reply.body["pass"].clone()).unwrap();
    assert_eq!(pass.did, alice.did());
    assert_eq!(pass.key.as_str(), multikey(&phone.key));

    let req = MembraneRequest::new("files.example", "POST", "/store/k", b"{}", T0 + 60);
    let sig = reply.body["sig"].as_str().unwrap().to_string();
    let header = ad4m_identity_core::sign_request(pass.clone(), sig, req, |bytes| {
        ed25519_dalek::Signer::sign(&phone.key, bytes).to_bytes()
    })
    .unwrap();
    let store_keys = vec![t.store_key()];
    let checked = verify_header(
        &header.encode().unwrap(),
        &Expected {
            aud: "files.example",
            method: "POST",
            path: "/store/k",
            body: b"{}",
            now: T0,
            store_keys: &store_keys,
        },
    )
    .unwrap();
    assert_eq!(checked, pass);
}

#[tokio::test]
async fn an_identity_admitted_by_a_proof_of_work_and_denied_gets_no_pass() {
    let (t, server) = world(|s| s).await;
    let (alice, phone, id) = admitted_by_proof_of_work(&t, "alice").await;
    let t = t.restarted_with(Settings {
        deny_dids: vec![alice.did()],
        ..TestStore::vouch_settings(&server.url())
    });
    let reply = ask_pass(&t, &alice, &id, &phone.key).await;
    assert_error(&reply, StatusCode::FORBIDDEN, "denied");
}

#[tokio::test]
async fn a_denied_identity_gets_no_pass() {
    let (t, server) = world(|s| s).await;
    let mut alice = vouched(&t, &server, "alice").await;
    let phone = Device::new("alice phone");
    let id = t.link(&mut alice, &phone, OfferKind::Device).await;
    let t = t.restarted_with(Settings {
        deny_dids: vec![alice.did()],
        ..TestStore::vouch_settings(&server.url())
    });
    let reply = ask_pass(&t, &alice, &id, &phone.key).await;
    assert_error(&reply, StatusCode::FORBIDDEN, "denied");
}

#[tokio::test]
async fn a_frozen_identity_gets_forked_and_no_pass() {
    let (t, server) = world(|s| s).await;
    let mut alice = vouched(&t, &server, "alice").await;
    let phone = Device::new("alice phone");
    let id = t.link(&mut alice, &phone, OfferKind::Device).await;
    // The master signs a second event at seq 1: a fork that freezes the identity.
    let mut twin = Person::new("alice");
    let other = Device::new("alice other");
    let (offer, s) = twin.offer(OfferKind::Device, None, t.now() + 300);
    let claim = other.claim(&twin.scid(), &offer.offer.offer_id, s, false);
    let competitor = twin.add_claimed(&offer.offer, &other.view(&claim, t.now()));
    let reply = t.append(&alice.scid(), &[&competitor]).await;
    assert_error(&reply, StatusCode::CONFLICT, "forked");
    let reply = ask_pass(&t, &alice, &id, &phone.key).await;
    assert_error(&reply, StatusCode::CONFLICT, "forked");
}

#[tokio::test]
async fn the_master_key_and_an_unsigned_request_get_no_pass() {
    let (t, server) = world(|s| s).await;
    let alice = vouched(&t, &server, "alice").await;
    let reply = ask_pass(&t, &alice, &alice.master_id(), &alice.current_master()).await;
    assert_error(&reply, StatusCode::FORBIDDEN, "signer");
    let reply = t.send("POST", "/v1/pass", Some(Vec::new()), None).await;
    assert_error(&reply, StatusCode::FORBIDDEN, "signer");
}

#[tokio::test]
async fn a_pass_request_spends_its_nonce_and_a_replay_is_refused() {
    let (t, server) = world(|s| s).await;
    let mut alice = vouched(&t, &server, "alice").await;
    let phone = Device::new("alice phone");
    let id = t.link(&mut alice, &phone, OfferKind::Device).await;
    let header = alice.request(&id, &phone.key, "POST", "/v1/pass", b"", t.now() + 60);
    let first = t
        .send("POST", "/v1/pass", Some(Vec::new()), Some(header.clone()))
        .await;
    assert_eq!(first.status, StatusCode::OK, "{}", first.body);
    let replay = t
        .send("POST", "/v1/pass", Some(Vec::new()), Some(header))
        .await;
    assert_error(&replay, StatusCode::FORBIDDEN, "signer");
}
