//! Pending events of key log format 2: a `guard` or a `recover` waits in the store for a delay,
//! the owner may cancel it, and the sweep appends it in one transaction (`src/pending.rs`).
#![cfg(feature = "format-2")]

mod common;

use ad4m_identity_core::build;
use ad4m_identity_core::inbox::{check_notice, InboxBody};
use ad4m_identity_core::link::OfferKind;
use ad4m_identity_core::{event_hash, Event, GuardianPolicy};
use axum::http::StatusCode;
use identity_store::Settings;
use serde_json::json;

use common::agent::{person_enc_secret, Device, Person, OLD_CREDENTIAL_MS};
use common::{Reply, TestStore, T0};

const DAY: u64 = 86_400;

fn settings() -> Settings {
    Settings {
        pow_bits: 8,
        feed_token: Some("mirror-token".into()),
        identity_burst: 100,
        ..Settings::default()
    }
}

fn store() -> TestStore {
    TestStore::with_settings(settings())
}

/// A store with alice and her guardian gina published.
async fn world() -> (TestStore, Person, Person) {
    let t = store();
    let alice = Person::new("alice");
    let gina = Person::new("gina");
    t.publish(&alice).await;
    t.publish(&gina).await;
    (t, alice, gina)
}

fn advance(t: &TestStore, seconds: u64) {
    t.set_now(t.now() + seconds);
}

async fn post_pending(t: &TestStore, scid: &str, event: &Event) -> Reply {
    t.post(
        &format!("/v1/logs/{scid}/pending"),
        &serde_json::to_value(event).unwrap(),
    )
    .await
}

/// `GET /v1/logs/{scid}/pending` signed by `key_id`/`signer`.
async fn list_by(
    t: &TestStore,
    person: &Person,
    key_id: &str,
    signer: &ed25519_dalek::SigningKey,
) -> Reply {
    let path = format!("/v1/logs/{}/pending", person.scid());
    let header = person.request(key_id, signer, "GET", &path, b"", t.now() + 60);
    t.send("GET", &path, None, Some(header)).await
}

async fn list(t: &TestStore, person: &Person) -> Reply {
    list_by(t, person, "d1", &person.device_key(1)).await
}

async fn cancel_by(
    t: &TestStore,
    person: &Person,
    id: &str,
    key_id: &str,
    signer: &ed25519_dalek::SigningKey,
) -> Reply {
    let path = format!("/v1/logs/{}/pending/{id}/cancel", person.scid());
    let header = person.request(key_id, signer, "POST", &path, b"", t.now() + 60);
    t.send("POST", &path, Some(Vec::new()), Some(header)).await
}

fn state_of(list: &Reply, id: &str) -> String {
    list.body
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["id"] == id)
        .unwrap_or_else(|| panic!("no pending event {id} in {}", list.body))["state"]
        .as_str()
        .unwrap()
        .to_string()
}

fn head_seq(t: &TestStore, person: &Person) -> u64 {
    t.store.head(&person.scid()).unwrap().unwrap().seq
}

fn waiting(t: &TestStore) -> i64 {
    let conn = t.store.db.lock().unwrap();
    conn.query_row(
        "SELECT COUNT(*) FROM pending WHERE state = 'pending'",
        [],
        |r| r.get(0),
    )
    .unwrap()
}

/// alice's guard to `policy`: accepted, held for the change delay and appended by the sweep.
async fn guarded(t: &TestStore, alice: &mut Person, policy: &GuardianPolicy) {
    let guard = alice.guard_event(policy);
    let reply = post_pending(t, &alice.scid(), &guard).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    advance(t, settings().change_delay_s);
    assert_eq!(t.store.sweep_pending().unwrap(), 1);
    alice.push(guard);
    assert_eq!(head_seq(t, alice), alice.head_seq());
}

/// A `recover` of `alice` that `gina` approves at `head` of gina's log.
fn recovery(
    alice: &Person,
    policy: &GuardianPolicy,
    gina: &Person,
    head: &ad4m_identity_core::GuardianHead,
) -> (Event, ed25519_dalek::SigningKey) {
    let vrc = alice.vrc_with(gina, OLD_CREDENTIAL_MS);
    recovery_with(alice, policy, gina, head, vrc)
}

/// [`recovery`] with the credential `vrc` of alice and gina, made while gina's key still
/// stood.
fn recovery_with(
    alice: &Person,
    policy: &GuardianPolicy,
    gina: &Person,
    head: &ad4m_identity_core::GuardianHead,
    vrc: ad4m_identity_core::vrc::Vrc,
) -> (Event, ed25519_dalek::SigningKey) {
    let (new, next) = alice.recovery_target();
    let nonce = alice.nonce_for(gina);
    let approval = alice.approval_with(gina, head, &new, &next, &nonce, vrc);
    (alice.recover_event(policy, &new, next, vec![approval]), new)
}

fn notices_of(
    t: &TestStore,
    holder: &Person,
    key_id: &str,
    secret: &ad4m_identity_core::X25519Secret,
) -> Vec<(String, String)> {
    let conn = t.store.db.lock().unwrap();
    let mut stmt = conn
        .prepare("SELECT sealed FROM inbox WHERE scid = ?1 AND key_id = ?2 ORDER BY seq")
        .unwrap();
    let sealed: Vec<String> = stmt
        .query_map([holder.scid(), key_id.to_string()], |r| r.get(0))
        .unwrap()
        .map(|r| r.unwrap())
        .collect();
    let address = holder.joined(key_id);
    sealed
        .iter()
        .map(|text| {
            let payload = ad4m_identity_core::inbox::open(secret, &address, None, text).unwrap();
            let me = holder.chain.state().keys[key_id].sign.clone();
            check_notice(&payload, &me, &[t.store.key.multikey()], t.now()).unwrap();
            let InboxBody::PendingNotice { id, state, .. } = payload.body else {
                panic!("not a notice")
            };
            (id, state)
        })
        .collect()
}

// ----- accept, hold, append -----

#[tokio::test]
async fn a_guard_is_held_for_the_change_delay_and_then_appended() {
    let (t, mut alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    let guard = alice.guard_event(&policy);
    let id = event_hash(&guard).unwrap();

    let reply = post_pending(&t, &alice.scid(), &guard).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    assert_eq!(reply.body["id"], id.as_str());
    assert_eq!(reply.body["kind"], "guard");
    assert_eq!(reply.body["state"], "pending");
    assert_eq!(reply.body["acceptedAtMs"], T0 * 1000);
    assert_eq!(
        reply.body["dueAtMs"],
        (T0 + settings().change_delay_s) * 1000
    );
    assert_eq!(reply.body["event"], serde_json::to_value(&guard).unwrap());
    // The same event again is the same pending event.
    let again = post_pending(&t, &alice.scid(), &guard).await;
    assert_eq!(again.status, StatusCode::ACCEPTED, "{}", again.body);
    assert_eq!(again.body, reply.body);
    assert_eq!(t.count("pending"), 1);

    let listed = list(&t, &alice).await;
    assert_eq!(listed.status, StatusCode::OK, "{}", listed.body);
    assert_eq!(listed.body.as_array().unwrap().len(), 1);

    // One second early: nothing is appended.
    t.set_now(T0 + settings().change_delay_s - 1);
    assert_eq!(t.store.sweep_pending().unwrap(), 0);
    assert_eq!(head_seq(&t, &alice), 0);
    assert_eq!(state_of(&list(&t, &alice).await, &id), "pending");

    // At the due time the sweep appends it.
    // The store's own sweep (the one `serve` runs) does it.
    t.set_now(T0 + settings().change_delay_s);
    t.store.sweep().unwrap();
    assert_eq!(head_seq(&t, &alice), 1);
    assert_eq!(state_of(&list(&t, &alice).await, &id), "appended");
    // The stored log is the guard's: it replays on the person's own copy.
    alice.push(guard);
    let head = t.get(&format!("/v1/heads/{}", alice.scid())).await;
    assert_eq!(head.body["hash"], json!(alice.chain.head().hash));
    // A second sweep finds nothing to do.
    assert_eq!(t.store.sweep_pending().unwrap(), 0);
}

#[tokio::test]
async fn a_guard_without_the_master_proof_is_refused() {
    let (t, alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    let hash = ad4m_identity_core::policy_hash(&policy).unwrap();
    let mut event = build::guard_unsigned(&alice.chain, &hash).unwrap();
    build::cosign(&mut event, "d1", &alice.device_key(1)).unwrap();
    let reply = post_pending(&t, &alice.scid(), &event).await;
    assert!(reply.status.is_client_error(), "{}", reply.body);
    assert_eq!(t.count("pending"), 0);
}

#[tokio::test]
async fn a_guard_or_recover_never_appends_through_the_events_route() {
    let (t, alice, gina) = world().await;
    let guard = alice.guard_event(&Person::policy(&[&gina], 1, DAY));
    let reply = t.append(&alice.scid(), &[&guard]).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert_eq!(reply.body["error"], "pending-only");
    assert_eq!(head_seq(&t, &alice), 0);
    // And a pending post takes no other event.
    let reply = post_pending(&t, &alice.scid(), &alice.revoke(&["d1"])).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert_eq!(reply.body["error"], "not-pending");
}

// ----- the delay of a recover -----

#[tokio::test]
async fn a_recover_is_held_for_its_policy_delay_cut_to_the_store_range() {
    // 60 s is below the store's minimum of one day, 90 days above its maximum of 30.
    for (name, delay_s, held_s) in [
        ("ann", 60, settings().min_recover_delay_s),
        ("bea", 3 * DAY, 3 * DAY),
        ("cat", 90 * DAY, settings().max_recover_delay_s),
    ] {
        let t = store();
        let mut person = Person::new(name);
        let gina = Person::new("gina");
        t.publish(&person).await;
        t.publish(&gina).await;
        let policy = Person::policy(&[&gina], 1, delay_s);
        guarded(&t, &mut person, &policy).await;
        let (recover, _) = recovery(&person, &policy, &gina, &gina.guardian_head());
        let reply = post_pending(&t, &person.scid(), &recover).await;
        assert_eq!(reply.status, StatusCode::ACCEPTED, "{name}: {}", reply.body);
        assert_eq!(reply.body["kind"], "recover");
        assert_eq!(reply.body["dueAtMs"], (t.now() + held_s) * 1000, "{name}");
    }
}

#[tokio::test]
async fn a_recover_is_appended_after_its_delay_and_hands_the_identity_to_the_new_master() {
    let (t, mut alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    let (recover, new) = recovery(&alice, &policy, &gina, &gina.guardian_head());
    let id = event_hash(&recover).unwrap();
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    advance(&t, DAY - 1);
    assert_eq!(t.store.sweep_pending().unwrap(), 0);
    advance(&t, 1);
    assert_eq!(t.store.sweep_pending().unwrap(), 1);
    alice.push(recover);
    assert_eq!(head_seq(&t, &alice), alice.head_seq());
    // The new master reads the list: the old keys are gone.
    let listed = list_by(&t, &alice, &alice.master_id(), &new).await;
    assert_eq!(listed.status, StatusCode::OK, "{}", listed.body);
    assert_eq!(state_of(&listed, &id), "appended");
    assert_eq!(
        list(&t, &alice).await.status,
        StatusCode::FORBIDDEN,
        "the unlinked device key signs no request"
    );
}

// ----- cancel -----

#[tokio::test]
async fn the_master_cancels_a_pending_event_and_a_device_cannot() {
    let (t, alice, gina) = world().await;
    let guard = alice.guard_event(&Person::policy(&[&gina], 1, DAY));
    let id = event_hash(&guard).unwrap();
    post_pending(&t, &alice.scid(), &guard).await;

    let refused = cancel_by(&t, &alice, &id, "d1", &alice.device_key(1)).await;
    assert_eq!(refused.status, StatusCode::FORBIDDEN, "{}", refused.body);
    assert_eq!(waiting(&t), 1);

    let cancelled = cancel_by(&t, &alice, &id, &alice.master_id(), &alice.current_master()).await;
    assert_eq!(cancelled.status, StatusCode::OK, "{}", cancelled.body);
    assert_eq!(cancelled.body["state"], "cancelled");
    assert_eq!(waiting(&t), 0);
    // The sweep at the due time appends nothing.
    advance(&t, settings().change_delay_s);
    assert_eq!(t.store.sweep_pending().unwrap(), 0);
    assert_eq!(head_seq(&t, &alice), 0);
    // A second cancel finds it no longer pending; an unknown id is not found.
    let again = cancel_by(&t, &alice, &id, &alice.master_id(), &alice.current_master()).await;
    assert_eq!(again.status, StatusCode::CONFLICT, "{}", again.body);
    assert_eq!(again.body["error"], "not-pending");
    let unknown = cancel_by(
        &t,
        &alice,
        "nosuch",
        &alice.master_id(),
        &alice.current_master(),
    )
    .await;
    assert_eq!(unknown.status, StatusCode::NOT_FOUND, "{}", unknown.body);
}

// ----- the head moves -----

#[tokio::test]
async fn a_rotate_between_accept_and_due_makes_the_event_failed() {
    let (t, mut alice, gina) = world().await;
    let guard = alice.guard_event(&Person::policy(&[&gina], 1, DAY));
    let id = event_hash(&guard).unwrap();
    post_pending(&t, &alice.scid(), &guard).await;
    // The rotate by the words appends at once, and ends the wait of the guard.
    let rotate = alice.rotate(&[]);
    let reply = t.append_push(&mut alice, rotate).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let (new_master, _) = (alice.master_id(), 0);
    let listed = list_by(&t, &alice, &new_master, &alice.current_master()).await;
    assert_eq!(listed.status, StatusCode::OK, "{}", listed.body);
    assert_eq!(state_of(&listed, &id), "failed");
    assert!(listed.body[0]["reason"]
        .as_str()
        .unwrap()
        .contains("another event"));
    advance(&t, settings().change_delay_s);
    assert_eq!(t.store.sweep_pending().unwrap(), 0);
    assert_eq!(head_seq(&t, &alice), 1);
}

#[tokio::test]
async fn any_append_before_the_due_time_fails_the_event() {
    let (t, mut alice, gina) = world().await;
    let guard = alice.guard_event(&Person::policy(&[&gina], 1, DAY));
    let id = event_hash(&guard).unwrap();
    post_pending(&t, &alice.scid(), &guard).await;
    let revoke = alice.revoke(&["d1"]);
    let reply = t.append_push(&mut alice, revoke).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let (new, signer) = (alice.master_id(), alice.current_master());
    assert_eq!(
        state_of(&list_by(&t, &alice, &new, &signer).await, &id),
        "failed"
    );
    assert_eq!(waiting(&t), 0);
}

// ----- notices -----

#[tokio::test]
async fn notices_reach_every_listed_device_and_no_ended_key() {
    let (t, mut alice, gina) = world().await;
    let phone = Device::new("alice phone");
    t.link(&mut alice, &phone, OfferKind::Device).await;
    let old = Device::new("alice old");
    t.link(&mut alice, &old, OfferKind::Device).await;
    let unlink = alice.unlink("d3");
    let reply = t.append_push(&mut alice, unlink).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);

    let guard = alice.guard_event(&Person::policy(&[&gina], 1, DAY));
    let id = event_hash(&guard).unwrap();
    post_pending(&t, &alice.scid(), &guard).await;
    let d1 = person_enc_secret(&alice, 1);
    let d2 = phone.enc_secret();
    let seen = |alice: &Person, key: &str| {
        let secret = if key == "d1" { &d1 } else { &d2 };
        notices_of(&t, alice, key, secret)
    };
    assert_eq!(
        seen(&alice, "d1"),
        vec![(id.clone(), "pending".to_string())]
    );
    assert_eq!(
        seen(&alice, "d2"),
        vec![(id.clone(), "pending".to_string())]
    );
    // The unlinked key has no inbox at all.
    let rows: i64 = t
        .store
        .db
        .lock()
        .unwrap()
        .query_row(
            "SELECT COUNT(*) FROM inbox WHERE scid = ?1 AND key_id = 'd3'",
            [alice.scid()],
            |r| r.get(0),
        )
        .unwrap();
    assert_eq!(rows, 0);

    // The append and a cancel notify again.
    advance(&t, settings().change_delay_s);
    assert_eq!(t.store.sweep_pending().unwrap(), 1);
    alice.push(guard);
    assert_eq!(
        seen(&alice, "d1"),
        vec![
            (id.clone(), "pending".to_string()),
            (id.clone(), "appended".to_string())
        ]
    );
    assert_eq!(seen(&alice, "d2").len(), 2);
}

#[tokio::test]
async fn a_cancel_and_a_failure_send_notices() {
    let (t, alice, gina) = world().await;
    let guard = alice.guard_event(&Person::policy(&[&gina], 1, DAY));
    let id = event_hash(&guard).unwrap();
    post_pending(&t, &alice.scid(), &guard).await;
    let cancelled = cancel_by(&t, &alice, &id, &alice.master_id(), &alice.current_master()).await;
    assert_eq!(cancelled.status, StatusCode::OK, "{}", cancelled.body);
    let secret = person_enc_secret(&alice, 1);
    assert_eq!(
        notices_of(&t, &alice, "d1", &secret),
        vec![
            (id.clone(), "pending".to_string()),
            (id, "cancelled".to_string())
        ]
    );
}

// ----- restart, limits, frozen log -----

#[tokio::test]
async fn a_restart_keeps_the_pending_event_and_its_times() {
    let (t, mut alice, gina) = world().await;
    let guard = alice.guard_event(&Person::policy(&[&gina], 1, DAY));
    let id = event_hash(&guard).unwrap();
    let reply = post_pending(&t, &alice.scid(), &guard).await;
    let due = reply.body["dueAtMs"].clone();
    let t = t.restarted();
    let listed = list(&t, &alice).await;
    assert_eq!(listed.status, StatusCode::OK, "{}", listed.body);
    assert_eq!(listed.body[0]["id"], id.as_str());
    assert_eq!(listed.body[0]["dueAtMs"], due);
    assert_eq!(listed.body[0]["acceptedAtMs"], T0 * 1000);
    advance(&t, settings().change_delay_s);
    assert_eq!(t.store.sweep_pending().unwrap(), 1);
    alice.push(guard);
    assert_eq!(head_seq(&t, &alice), 1);
}

#[tokio::test]
async fn an_identity_holds_at_most_the_set_number_of_pending_events() {
    let t = TestStore::with_settings(Settings {
        max_pending_per_identity: 2,
        ..settings()
    });
    let alice = Person::new("alice");
    let gina = Person::new("gina");
    t.publish(&alice).await;
    for (n, expected) in [
        (1, StatusCode::ACCEPTED),
        (2, StatusCode::ACCEPTED),
        (3, StatusCode::TOO_MANY_REQUESTS),
    ] {
        let guard = alice.guard_event(&Person::policy(&[&gina], 1, n * DAY));
        let reply = post_pending(&t, &alice.scid(), &guard).await;
        assert_eq!(reply.status, expected, "{n}: {}", reply.body);
    }
    assert_eq!(waiting(&t), 2);
}

#[tokio::test]
async fn posting_pending_events_spends_its_own_bucket() {
    let t = TestStore::with_settings(Settings {
        identity_burst: 2,
        identity_refill_s: 600,
        ..settings()
    });
    let alice = Person::new("alice");
    let gina = Person::new("gina");
    t.publish(&alice).await;
    let mut statuses = Vec::new();
    for n in 1..=3 {
        let guard = alice.guard_event(&Person::policy(&[&gina], 1, n * DAY));
        statuses.push(post_pending(&t, &alice.scid(), &guard).await.status);
    }
    assert_eq!(
        statuses,
        vec![
            StatusCode::ACCEPTED,
            StatusCode::ACCEPTED,
            StatusCode::TOO_MANY_REQUESTS
        ]
    );
    // A token comes back after the refill time.
    advance(&t, 600);
    let guard = alice.guard_event(&Person::policy(&[&gina], 1, 4 * DAY));
    let reply = post_pending(&t, &alice.scid(), &guard).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
}

#[tokio::test]
async fn a_frozen_identity_refuses_a_pending_event_and_still_takes_the_rotate() {
    let (t, mut alice, gina) = world().await;
    let phone = Device::new("alice phone");
    t.link(&mut alice, &phone, OfferKind::Device).await;
    // The master signs a second event at seq 1: a fork that freezes the identity.
    let mut twin = Person::new("alice");
    let other = Device::new("alice other");
    let (offer, s) = twin.offer(OfferKind::Device, None, t.now() + 300);
    let claim = other.claim(&twin.scid(), &offer.offer.offer_id, s, false);
    let competitor = twin.add_claimed(&offer.offer, &other.view(&claim, t.now()));
    let reply = t.append(&alice.scid(), &[&competitor]).await;
    assert_eq!(reply.body["error"], "forked", "{}", reply.body);

    let guard = alice.guard_event(&Person::policy(&[&gina], 1, DAY));
    let reply = post_pending(&t, &alice.scid(), &guard).await;
    assert_eq!(reply.status, StatusCode::CONFLICT, "{}", reply.body);
    assert_eq!(reply.body["error"], "forked");
    assert_eq!(t.count("pending"), 0);

    let rotate = alice.rotate(&[]);
    let reply = t.append_push(&mut alice, rotate).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}

// ----- the guardians' logs -----

#[tokio::test]
async fn a_recover_whose_guardian_log_the_store_lacks_is_refused() {
    let t = store();
    let mut alice = Person::new("alice");
    let gina = Person::new("gina");
    t.publish(&alice).await;
    // gina's log is not in this store.
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    let (recover, _) = recovery(&alice, &policy, &gina, &gina.guardian_head());
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert!(
        reply.body.to_string().contains("Unavailable"),
        "{}",
        reply.body
    );
    assert_eq!(waiting(&t), 0);
}

#[tokio::test]
async fn a_recover_with_an_approval_of_no_guardian_key_is_refused() {
    let (t, mut alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    let (new, next) = alice.recovery_target();
    // The approval names a key that gina's log does not list.
    let mut approval = alice.approval_at(&gina, &gina.guardian_head(), &new, &next);
    approval.key_id = "d9".into();
    let recover = alice.recover_event(&policy, &new, next, vec![approval]);
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert!(reply.status.is_client_error(), "{}", reply.body);
    assert_eq!(waiting(&t), 0);
}

#[tokio::test]
async fn the_thief_with_a_guardian_key_cannot_name_a_head_from_before_its_revoke() {
    let (t, mut alice, mut gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    // The thief holds gina's key d1 and names gina's head as it was before gina revoked it.
    let old_head = gina.guardian_head();
    let vrc = alice.vrc_with(&gina, OLD_CREDENTIAL_MS);
    let phone = Device::new("gina phone");
    t.link(&mut gina, &phone, OfferKind::Device).await;
    // The revoke carries a `since` after the credential: one without it ends the credential too.
    let revoke = gina.revoke_since(&["d1"], T0 * 1000);
    let reply = t.append_push(&mut gina, revoke).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let (recover, _) = recovery_with(&alice, &policy, &gina, &old_head, vrc);
    // The core rule alone accepts it: the key was valid at the head the approval names.
    let mut logs = std::collections::BTreeMap::new();
    logs.insert(gina.did(), gina.chain.clone());
    let mut staged = alice.chain.clone();
    staged
        .append(&ad4m_identity_core::KelPolicy, &recover)
        .unwrap();
    assert_eq!(
        ad4m_identity_core::verify_recover(&staged, &ad4m_identity_core::ChainLookup::over(&logs)),
        Ok(())
    );
    // The store refuses it.
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert!(reply.status.is_client_error(), "{}", reply.body);
    assert_eq!(waiting(&t), 0);
}

#[tokio::test]
async fn an_approval_stays_good_when_the_guardians_log_moves_on_with_the_key_valid() {
    let (t, mut alice, mut gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    let head = gina.guardian_head();
    let vrc = alice.vrc_with(&gina, OLD_CREDENTIAL_MS);
    t.link(&mut gina, &Device::new("gina phone"), OfferKind::Device)
        .await;
    assert_ne!(gina.guardian_head(), head);
    let (recover, _) = recovery_with(&alice, &policy, &gina, &head, vrc);
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
}

#[tokio::test]
async fn a_recover_whose_guardian_revoked_the_key_before_the_due_time_fails_at_the_append() {
    let (t, mut alice, mut gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    let (recover, _) = recovery(&alice, &policy, &gina, &gina.guardian_head());
    let id = event_hash(&recover).unwrap();
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    // gina finds out her key d1 is stolen and revokes it.
    t.link(&mut gina, &Device::new("gina phone"), OfferKind::Device)
        .await;
    let revoke = gina.revoke(&["d1"]);
    let reply = t.append_push(&mut gina, revoke).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    advance(&t, DAY);
    let before = head_seq(&t, &alice);
    assert_eq!(t.store.sweep_pending().unwrap(), 1);
    assert_eq!(head_seq(&t, &alice), before);
    let listed = list(&t, &alice).await;
    assert_eq!(state_of(&listed, &id), "failed");
    let row = listed
        .body
        .as_array()
        .unwrap()
        .iter()
        .find(|row| row["id"] == id.as_str())
        .unwrap();
    assert!(
        row["reason"]
            .as_str()
            .unwrap()
            .contains("GuardianKeyRevoked"),
        "{row}"
    );
}

// ----- the store signs its notices -----

#[tokio::test]
async fn a_notice_carries_the_store_key_signature_and_the_store_writer() {
    let (t, alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    let reply = post_pending(&t, &alice.scid(), &alice.guard_event(&policy)).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    let address = alice.joined("d1");
    let messages = t.store.inbox_list(&address.text(), 0).unwrap();
    assert_eq!(messages.len(), 1);
    let store_key = t.store.key.multikey();
    assert_eq!(
        messages[0].writer,
        ad4m_ldk::identity::InboxWriter::Store {
            key: store_key.clone()
        }
    );
    let payload = ad4m_identity_core::inbox::open(
        &person_enc_secret(&alice, 1),
        &address,
        None,
        &messages[0].sealed,
    )
    .unwrap();
    let me = alice.chain.state().keys["d1"].sign.clone();
    assert_eq!(payload.by.key_id, store_key);
    assert!(!payload.sig.is_empty());
    check_notice(&payload, &me, &[store_key], t.now()).unwrap();
    // A reader that trusts no store key, or another one, refuses it.
    assert!(check_notice(&payload, &me, &[], t.now()).is_err());
    let other = ad4m_hash_chain::encode_ed25519_multikey(&[9; 32]);
    assert!(check_notice(&payload, &me, &[other], t.now()).is_err());
}

// ----- a second recover -----

#[tokio::test]
async fn a_second_recover_needs_only_the_logs_of_its_own_guardians() {
    let t = store();
    let mut alice = Person::new("alice");
    let gina = Person::new("gina");
    let hank = Person::new("hank");
    for person in [&alice, &gina, &hank] {
        t.publish(person).await;
    }
    let first = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &first).await;
    // Alice and hank made their credential before the first recover ended alice's device keys.
    let with_hank = alice.vrc_with(&hank, OLD_CREDENTIAL_MS);
    let (recover, new) = recovery(&alice, &first, &gina, &gina.guardian_head());
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    advance(&t, DAY);
    assert_eq!(t.store.sweep_pending().unwrap(), 1);
    alice.push(recover);
    alice.recovered_to(new);
    // The recovered owner names hank, and the store loses gina's log.
    let second = Person::policy(&[&hank], 1, DAY);
    guarded(&t, &mut alice, &second).await;
    {
        let conn = t.store.db.lock().unwrap();
        conn.execute("DELETE FROM chain_heads WHERE chain = ?1", [gina.scid()])
            .unwrap();
    }
    let (new, next) = alice.recovery_target_of("second");
    let nonce = alice.nonce_for(&hank);
    let approval =
        alice.approval_with(&hank, &hank.guardian_head(), &new, &next, &nonce, with_hank);
    let recover = alice.recover_event(&second, &new, next, vec![approval]);
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    advance(&t, DAY);
    assert_eq!(t.store.sweep_pending().unwrap(), 1);
    alice.push(recover);
    assert_eq!(head_seq(&t, &alice), alice.head_seq());
}

// ----- export and import -----

fn exported(t: &TestStore) -> Vec<u8> {
    let mut out = Vec::new();
    identity_store::transfer::export(&t.dir.path().join("store.sqlite"), &mut out).unwrap();
    out
}

fn imported(t: &TestStore, ndjson: &[u8]) -> (identity_store::transfer::ImportSummary, String) {
    let mut errors = Vec::new();
    let summary = identity_store::transfer::import(&t.store, ndjson, &mut errors).unwrap();
    (summary, String::from_utf8(errors).unwrap())
}

fn pending_rows(t: &TestStore) -> Vec<Vec<String>> {
    let conn = t.store.db.lock().unwrap();
    let mut stmt = conn
        .prepare(
            "SELECT id, scid, kind, event, seq, accepted_at, due_at, state, reason, ended_at
             FROM pending ORDER BY scid, accepted_at, id",
        )
        .unwrap();
    let n = stmt.column_count();
    let rows = stmt
        .query_map([], |r| {
            (0..n)
                .map(|i| {
                    r.get::<_, rusqlite::types::Value>(i)
                        .map(|v| format!("{v:?}"))
                })
                .collect::<Result<Vec<_>, _>>()
        })
        .unwrap()
        .collect::<Result<Vec<_>, _>>()
        .unwrap();
    rows
}

#[tokio::test]
async fn export_and_import_keep_the_pending_events_and_their_times() {
    let (t, mut alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, 3 * DAY);
    guarded(&t, &mut alice, &policy).await;
    // One that ended (a cancelled guard) and one that waits (a recover).
    let other = Person::policy(&[&gina], 1, 5 * DAY);
    let guard = alice.guard_event(&other);
    let reply = post_pending(&t, &alice.scid(), &guard).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    let cancelled = cancel_by(
        &t,
        &alice,
        &event_hash(&guard).unwrap(),
        &alice.master_id(),
        &alice.current_master(),
    )
    .await;
    assert_eq!(cancelled.status, StatusCode::OK, "{}", cancelled.body);
    advance(&t, 7);
    let (recover, _) = recovery(&alice, &policy, &gina, &gina.guardian_head());
    let id = event_hash(&recover).unwrap();
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    let before = pending_rows(&t);
    assert_eq!(before.len(), 3, "{before:?}");
    // The clock moves on, so a row that came back with the clock of the import would differ.
    let (fresh, summary, errors) = {
        let fresh = TestStore::with_settings(settings());
        fresh.set_now(t.now() + 1_000);
        let (summary, errors) = imported(&fresh, &exported(&t));
        (fresh, summary, errors)
    };
    assert_eq!((summary.identities, summary.failed), (2, 0), "{errors}");
    assert_eq!(pending_rows(&fresh), before);
    let listed = list(&fresh, &alice).await;
    assert_eq!(listed.status, StatusCode::OK, "{}", listed.body);
    assert_eq!(state_of(&listed, &id), "pending");
    // The imported store appends it at its time, like the one it came from.
    fresh.set_now(t.now());
    advance(&fresh, 3 * DAY);
    assert_eq!(fresh.store.sweep_pending().unwrap(), 1);
    alice.push(recover);
    assert_eq!(head_seq(&fresh, &alice), alice.head_seq());
}

/// A store that holds alice (who recovered once, through gina) and gina, exported.
async fn recovered_export() -> (Person, Vec<u8>) {
    let (t, mut alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    let (recover, new) = recovery(&alice, &policy, &gina, &gina.guardian_head());
    let reply = post_pending(&t, &alice.scid(), &recover).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    advance(&t, DAY);
    assert_eq!(t.store.sweep_pending().unwrap(), 1);
    alice.push(recover);
    alice.recovered_to(new);
    (alice, exported(&t))
}

#[tokio::test]
async fn an_import_checks_every_recover_against_the_guardians_logs() {
    let (alice, file) = recovered_export().await;
    // With the guardian's line in the file, in either order, the log imports.
    let lines: Vec<&[u8]> = file
        .split(|b| *b == b'\n')
        .filter(|l| !l.is_empty())
        .collect();
    assert_eq!(lines.len(), 2);
    let first_is_alice = String::from_utf8_lossy(lines[0]).contains(&alice.scid());
    let swapped = [lines[1], lines[0]].join(&b'\n');
    for (order, bytes) in [("as exported", file.clone()), ("swapped", swapped)] {
        let fresh = store();
        let (summary, errors) = imported(&fresh, &bytes);
        assert_eq!(
            (summary.identities, summary.failed),
            (2, 0),
            "{order}: {errors}"
        );
        assert_eq!(head_seq(&fresh, &alice), alice.head_seq(), "{order}");
    }
    // Without the guardian's log the recover has no check to pass: refused.
    let alice_line = lines[usize::from(!first_is_alice)];
    let fresh = store();
    let (summary, errors) = imported(&fresh, alice_line);
    assert_eq!((summary.identities, summary.failed), (0, 1), "{errors}");
    assert!(errors.contains("GuardianLogUnavailable"), "{errors}");
    assert!(fresh.store.head(&alice.scid()).unwrap().is_none());
}

// ----- the age of a guardian's credential -----

/// A `recover` of alice approved by gina with a credential issued `issued_ms` (the change delay
/// of the store is `settings().change_delay_s`).
async fn recover_with_credential_issued(
    t: &TestStore,
    alice: &Person,
    gina: &Person,
    policy: &GuardianPolicy,
    issued_ms: u64,
) -> Reply {
    let vrc = alice.vrc_with(gina, issued_ms);
    let (recover, _) = recovery_with(alice, policy, gina, &gina.guardian_head(), vrc);
    post_pending(t, &alice.scid(), &recover).await
}

#[tokio::test]
async fn a_recover_whose_guardian_credential_is_younger_than_the_change_delay_is_refused() {
    let (t, mut alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    let now_ms = t.now() * 1000;
    let delay_ms = settings().change_delay_s * 1000;
    // One millisecond short of the change delay.
    let reply =
        recover_with_credential_issued(&t, &alice, &gina, &policy, now_ms - delay_ms + 1).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert!(
        reply.body.to_string().contains("CredentialTooYoung"),
        "{}",
        reply.body
    );
    assert_eq!(waiting(&t), 0);
    // Made just now.
    let reply = recover_with_credential_issued(&t, &alice, &gina, &policy, now_ms).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert_eq!(waiting(&t), 0);
}

#[tokio::test]
async fn a_recover_whose_guardian_credential_is_as_old_as_the_change_delay_is_accepted() {
    let (t, mut alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    let now_ms = t.now() * 1000;
    let delay_ms = settings().change_delay_s * 1000;
    let reply = recover_with_credential_issued(&t, &alice, &gina, &policy, now_ms - delay_ms).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
    assert_eq!(waiting(&t), 1);
}

#[tokio::test]
async fn a_credential_that_ages_into_the_change_delay_counts_on_the_next_try() {
    let (t, mut alice, gina) = world().await;
    let policy = Person::policy(&[&gina], 1, DAY);
    guarded(&t, &mut alice, &policy).await;
    let issued_ms = t.now() * 1000;
    let reply = recover_with_credential_issued(&t, &alice, &gina, &policy, issued_ms).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    // The test clock moves to the last second before the credential is old enough, then to it.
    advance(&t, settings().change_delay_s - 1);
    let reply = recover_with_credential_issued(&t, &alice, &gina, &policy, issued_ms).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    advance(&t, 1);
    let reply = recover_with_credential_issued(&t, &alice, &gina, &policy, issued_ms).await;
    assert_eq!(reply.status, StatusCode::ACCEPTED, "{}", reply.body);
}
