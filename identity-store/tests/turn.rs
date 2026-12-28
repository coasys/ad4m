//! `POST /v1/turn`: TURN credentials for a vouched identity, against a local vouching service
//! (`common::vouch`) that gives the notes.

mod common;

use std::time::{Duration, UNIX_EPOCH};

use ad4m_identity_core::link::OfferKind;
use ad4m_identity_core::turn::{turn_credential, TurnGrant, TURN_CREDENTIAL_LIFETIME};
use axum::http::StatusCode;
use identity_store::turn::UNVOUCHED_ASK_AGAIN;
use identity_store::vouch::Credential;
use identity_store::Settings;
use serde_json::json;

use common::agent::{Device, Person};
use common::vouch::{vouching_multikey, VouchServer};
use common::{Reply, TestStore, T0};

const SECRET: &str = "ad4m-test-turn-secret";
const URLS: [&str; 2] = [
    "turn:turn.example.org:3478?transport=udp",
    "turns:turn.example.org:443?transport=tcp",
];

fn turn_settings(vouch_url: &str) -> Settings {
    Settings {
        turn_urls: URLS.iter().map(|u| u.to_string()).collect(),
        turn_secret: Some(Credential(SECRET.into())),
        ..TestStore::vouch_settings(vouch_url)
    }
}

async fn world() -> (TestStore, VouchServer) {
    let server = VouchServer::start(T0 - 5).await;
    let t = TestStore::with_settings(turn_settings(&server.url()));
    (t, server)
}

/// A published identity with a vouching note (its log is admitted by a token).
async fn vouched(t: &TestStore, server: &VouchServer, name: &str) -> Person {
    let person = Person::new(name);
    server.give(&format!("t-{name}"), &format!("{name}@example.org"));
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

/// `POST /v1/turn` signed by `key_id`/`signer` of `person`.
async fn ask(
    t: &TestStore,
    person: &Person,
    key_id: &str,
    signer: &ed25519_dalek::SigningKey,
) -> Reply {
    let header = person.request(key_id, signer, "POST", "/v1/turn", b"", t.now() + 60);
    t.send("POST", "/v1/turn", None, Some(header)).await
}

fn grant(reply: &Reply) -> TurnGrant {
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    serde_json::from_value(reply.body.clone()).unwrap()
}

#[tokio::test]
async fn a_vouched_identity_gets_the_relay_with_a_login_the_relay_accepts() {
    let (t, server) = world().await;
    let alice = vouched(&t, &server, "alice").await;
    let got = grant(&ask(&t, &alice, "d1", &alice.device_key(1)).await);

    let (username, credential, expires_at) = turn_credential(
        SECRET.as_bytes(),
        &alice.did(),
        UNIX_EPOCH + Duration::from_secs(t.now()),
    );
    assert_eq!(expires_at, t.now() + TURN_CREDENTIAL_LIFETIME.as_secs());
    assert_eq!(got.expires_at, expires_at);
    assert_eq!(got.ice_servers.len(), 1);
    let relay = &got.ice_servers[0];
    assert_eq!(relay.urls, URLS);
    // coturn's check: the username is `<expiry>:<member>`, the credential the HMAC of it.
    assert_eq!(relay.username, format!("{expires_at}:{}", alice.did()));
    assert_eq!(relay.username, username);
    assert_eq!(relay.credential, credential);
    // The secret itself is nowhere in the answer.
    assert!(!serde_json::to_string(&got).unwrap().contains(SECRET));
}

#[tokio::test]
async fn an_identity_without_a_vouch_note_gets_an_empty_list_that_holds_for_a_while() {
    let (t, _server) = world().await;
    let bob = Person::new("bob");
    t.publish(&bob).await;
    let got = grant(&ask(&t, &bob, "d1", &bob.device_key(1)).await);
    assert!(got.ice_servers.is_empty());
    assert_eq!(got.expires_at, t.now() + UNVOUCHED_ASK_AGAIN.as_secs());
}

/// `DENY_DIDS` stops the relay too, not only the membrane pass.
#[tokio::test]
async fn a_denied_identity_gets_an_empty_list() {
    let (t, server) = world().await;
    let alice = vouched(&t, &server, "alice").await;
    let t = t.restarted_with(Settings {
        deny_dids: vec![alice.did()],
        ..turn_settings(&server.url())
    });
    let got = grant(&ask(&t, &alice, "d1", &alice.device_key(1)).await);
    assert!(got.ice_servers.is_empty());
}

/// A store that learns the vouching key from the service (no `VOUCH_KEYS`) fetches it after a
/// restart before it decides, so a vouched identity still gets its relay on the first request.
#[tokio::test]
async fn a_restarted_store_fetches_the_vouching_key_before_it_decides() {
    let (t, server) = world().await;
    let alice = vouched(&t, &server, "alice").await;
    let t = t.restarted_with(turn_settings(&server.url()));
    let got = grant(&ask(&t, &alice, "d1", &alice.device_key(1)).await);
    assert_eq!(got.ice_servers.len(), 1);
}

/// With the vouching service down, a request that needs no key still gets its answer: an
/// identity without a note gets the empty list, and an unsigned request is refused, with no
/// lookup of the key.
#[tokio::test]
async fn a_request_that_needs_no_vouching_key_does_not_wait_on_the_vouching_service() {
    let t = TestStore::with_settings(turn_settings("http://127.0.0.1:9"));
    let bob = Person::new("bob");
    t.publish(&bob).await;
    let got = grant(&ask(&t, &bob, "d1", &bob.device_key(1)).await);
    assert!(got.ice_servers.is_empty());

    let unsigned = t.send("POST", "/v1/turn", None, None).await;
    assert_eq!(unsigned.status, StatusCode::FORBIDDEN, "{}", unsigned.body);
}

/// A note that does not verify under the keys the store trusts now is no vouch.
#[tokio::test]
async fn a_note_of_a_voucher_the_store_no_longer_trusts_gets_an_empty_list() {
    let (t, server) = world().await;
    let alice = vouched(&t, &server, "alice").await;
    assert_eq!(
        grant(&ask(&t, &alice, "d1", &alice.device_key(1)).await)
            .ice_servers
            .len(),
        1
    );
    let other_key = common::agent::multikey(&common::agent::key("another voucher"));
    assert_ne!(other_key, vouching_multikey());
    let t = t.restarted_with(Settings {
        vouch_keys: vec![other_key],
        ..turn_settings(&server.url())
    });
    t.set_now(t.now() + 1);
    let got = grant(&ask(&t, &alice, "d1", &alice.device_key(1)).await);
    assert!(got.ice_servers.is_empty());
}

#[tokio::test]
async fn an_unknown_identity_is_refused() {
    let (t, _server) = world().await;
    let carol = Person::new("carol");
    let reply = ask(&t, &carol, "d1", &carol.device_key(1)).await;
    assert_eq!(reply.status, StatusCode::FORBIDDEN, "{}", reply.body);
}

#[tokio::test]
async fn a_request_without_a_signature_is_refused() {
    let (t, _server) = world().await;
    let reply = t.send("POST", "/v1/turn", None, None).await;
    assert_eq!(reply.status, StatusCode::FORBIDDEN, "{}", reply.body);
}

#[tokio::test]
async fn a_bot_key_a_sign_in_key_a_master_key_and_a_revoked_key_are_refused() {
    let (t, server) = world().await;
    let mut alice = vouched(&t, &server, "alice").await;
    let bot = Device::new("alice bot");
    let bot_id = t.link(&mut alice, &bot, OfferKind::Bot).await;
    let page = Device::new("alice browser");
    let page_id = t.link(&mut alice, &page, OfferKind::SignIn).await;
    for (id, key) in [(&bot_id, &bot.key), (&page_id, &page.key)] {
        let reply = ask(&t, &alice, id, key).await;
        assert_eq!(reply.status, StatusCode::FORBIDDEN, "{id}: {}", reply.body);
    }
    let master = alice.current_master();
    let reply = ask(&t, &alice, &alice.master_id(), &master).await;
    assert_eq!(reply.status, StatusCode::FORBIDDEN, "{}", reply.body);

    let revoke = alice.revoke(&["d1"]);
    assert_eq!(
        t.append_push(&mut alice, revoke).await.status,
        StatusCode::OK
    );
    let reply = ask(&t, &alice, "d1", &alice.device_key(1)).await;
    assert_eq!(reply.status, StatusCode::FORBIDDEN, "{}", reply.body);
}

#[tokio::test]
async fn a_replayed_request_is_refused() {
    let (t, server) = world().await;
    let alice = vouched(&t, &server, "alice").await;
    let header = alice.request(
        "d1",
        &alice.device_key(1),
        "POST",
        "/v1/turn",
        b"",
        t.now() + 60,
    );
    let first = t.send("POST", "/v1/turn", None, Some(header.clone())).await;
    assert_eq!(first.status, StatusCode::OK, "{}", first.body);
    let again = t.send("POST", "/v1/turn", None, Some(header)).await;
    assert_eq!(again.status, StatusCode::FORBIDDEN, "{}", again.body);
}

#[tokio::test]
async fn a_request_for_another_store_is_refused() {
    let (t, server) = world().await;
    let alice = vouched(&t, &server, "alice").await;
    let mut req = alice.request_body("d1", "POST", "/v1/turn", b"", t.now() + 60);
    req.store = TestStore::with_key([9; 32]).store.key.did();
    let header = Person::sign_request(req, &alice.device_key(1));
    let reply = t.send("POST", "/v1/turn", None, Some(header)).await;
    assert_eq!(reply.status, StatusCode::FORBIDDEN, "{}", reply.body);
    assert_eq!(reply.body["error"], "store", "{}", reply.body);
}

#[tokio::test]
async fn an_empty_bucket_is_429_and_a_refill_gives_the_next_token() {
    let server = VouchServer::start(T0 - 5).await;
    let t = TestStore::with_settings(Settings {
        identity_burst: 2,
        identity_refill_s: 60,
        ..turn_settings(&server.url())
    });
    let alice = vouched(&t, &server, "alice").await;
    for _ in 0..2 {
        grant(&ask(&t, &alice, "d1", &alice.device_key(1)).await);
    }
    let reply = ask(&t, &alice, "d1", &alice.device_key(1)).await;
    assert_eq!(
        reply.status,
        StatusCode::TOO_MANY_REQUESTS,
        "{}",
        reply.body
    );
    t.set_now(t.now() + 60);
    grant(&ask(&t, &alice, "d1", &alice.device_key(1)).await);
}

#[tokio::test]
async fn a_store_without_a_secret_or_without_urls_answers_404() {
    for settings in [
        Settings {
            turn_secret: None,
            ..turn_settings("http://127.0.0.1:1")
        },
        Settings {
            turn_urls: Vec::new(),
            ..turn_settings("http://127.0.0.1:1")
        },
    ] {
        let t = TestStore::with_settings(settings);
        let alice = Person::new("alice");
        t.publish(&alice).await;
        let reply = ask(&t, &alice, "d1", &alice.device_key(1)).await;
        assert_eq!(reply.status, StatusCode::NOT_FOUND, "{}", reply.body);
    }
}
