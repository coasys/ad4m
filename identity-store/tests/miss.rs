//! What a miss in the held folds costs, and the per-log budget that bounds it.
//!
//! A miss rebuilds a log's fold from `chain_entries` with the core's `fold_stored`: the store
//! verified every stored event when it appended it, so the miss verifies no signature (the test
//! replaces every stored proof's signature and the miss still folds). An append past the per-log
//! budget (`Settings::log_fold_bytes`, by `held::fold_bytes_of`: the live part of the fold within
//! it, the whole fold within twice it) is `400 log-too-large` and stores nothing, so every log
//! the store takes can be held and folds in bounded time, and revoking the keys a thief padded
//! the log with frees the budget for the owner.

mod common;

use ad4m_hash_chain::{canonical_json, encode_proof_value};
use ad4m_identity_core::build::Signer;
use ad4m_identity_core::link::OfferKind;
use ad4m_identity_core::Event;
use axum::http::StatusCode;
use identity_store::held::fold_bytes_of;
use identity_store::{Settings, DEFAULT_HELD_LOG_BYTES, DEFAULT_LOG_FOLD_BYTES};
use serde_json::{json, Value};

use common::agent::{key, Device, Person};
use common::{Reply, TestStore};

fn store_with(held_log_bytes: usize, log_fold_bytes: usize) -> TestStore {
    TestStore::with_settings(Settings {
        pow_bits: 8,
        held_log_bytes,
        log_fold_bytes,
        // A log is padded to its budget with one linked key at a time.
        identity_burst: 10_000,
        ..Settings::default()
    })
}

/// `POST /v1/notes/{scid}` signed by `d1`: `503 vouch-unavailable` once the request passes.
async fn note_by_d1(t: &TestStore, person: &Person) -> Reply {
    let path = format!("/v1/notes/{}", person.scid());
    let body = serde_json::to_vec(&json!({ "token": "a-token" })).unwrap();
    let header = person.request(
        "d1",
        &person.device_key(1),
        "POST",
        &path,
        &body,
        t.now() + 60,
    );
    t.send("POST", &path, Some(body), Some(header)).await
}

/// `GET /v1/offers/{scid}` signed by the current master.
async fn offers_by_master(t: &TestStore, person: &Person) -> Reply {
    let path = format!("/v1/offers/{}", person.scid());
    let header = person.master_request("GET", &path, b"", t.now() + 60);
    t.send("GET", &path, None, Some(header)).await
}

#[tokio::test]
async fn a_miss_verifies_no_stored_signature_and_an_append_still_verifies_its_events() {
    // A bound of one byte: nothing is held, so every request on alice's log is a miss.
    let t = store_with(1, DEFAULT_LOG_FOLD_BYTES);
    let mut alice = Person::new("alice");
    t.publish(&alice).await;
    let bot = Device::new("alice bot");
    let bot_id = t.link(&mut alice, &bot, OfferKind::Bot).await;
    let phone = Device::new("alice phone");
    let phone_id = t.link(&mut alice, &phone, OfferKind::Device).await;
    let revoke = alice.revoke(&[phone_id.as_str()]);
    let reply = t.append_push(&mut alice, revoke).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let rotate = alice.rotate(&[]);
    let reply = t.append_push(&mut alice, rotate).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let after = alice.revoke(&[bot_id.as_str()]);
    assert_eq!(alice.head_seq(), 4);

    // Every stored proof's signature replaced by one over other bytes. The proof's hash leaves
    // out `proof`, so the stored hashes and links still hold; only a signature check could tell.
    let wrong = encode_proof_value(&Signer::sign(&key("mallory"), b"not this event"));
    {
        let conn = t.store.db.lock().unwrap();
        let rows: Vec<(i64, String)> = conn
            .prepare("SELECT seq, json FROM chain_entries WHERE chain = ?1")
            .unwrap()
            .query_map([alice.scid()], |r| Ok((r.get(0)?, r.get(1)?)))
            .unwrap()
            .collect::<Result<_, _>>()
            .unwrap();
        assert_eq!(rows.len(), 5);
        for (seq, text) in rows {
            let mut event: Value = serde_json::from_str(&text).unwrap();
            for proof in event["proof"].as_array_mut().unwrap() {
                proof["proofValue"] = Value::String(wrong.clone());
            }
            conn.execute(
                "UPDATE chain_entries SET json = ?1 WHERE chain = ?2 AND seq = ?3",
                rusqlite::params![canonical_json(&event).unwrap(), alice.scid(), seq],
            )
            .unwrap();
        }
    }

    // Each request misses and folds the log once, with no signature checked: a full replay
    // would refuse the first stored proof and answer 500.
    let folds = t.store.held.folds();
    let reply = note_by_d1(&t, &alice).await;
    assert_eq!(
        reply.status,
        StatusCode::SERVICE_UNAVAILABLE,
        "{}",
        reply.body
    );
    let reply = offers_by_master(&t, &alice).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    assert_eq!(t.store.held.folds(), folds + 2);

    // A new event is still verified in full: a forged signature by the current master's id is
    // refused, and the owner's own event appends on the stored (unverified) prefix.
    let mut forged = after.clone();
    for proof in &mut forged.proof {
        proof.proof_value = wrong.clone();
    }
    let reply = t.append(&alice.scid(), &[&forged]).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert_eq!(reply.body["error"], "BadProof");
    let reply = t.append_push(&mut alice, after).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}

#[tokio::test]
async fn an_append_whose_fold_would_pass_a_small_budget_is_refused_whole_but_a_rotate_is_not() {
    // alice with a bot key and two rotations, then an `add` of a phone. The budget lies halfway
    // between the folds before and after that `add`, measured on a probe store that takes the
    // same appends (the store's own fold, as the budget check sees it).
    async fn alice_with_a_bot(t: &TestStore) -> Person {
        let mut alice = Person::new("alice");
        t.publish(&alice).await;
        let bot = Device::new("alice bot");
        t.link(&mut alice, &bot, OfferKind::Bot).await;
        alice
    }
    /// The `add` of a phone from a claimed offer (not pushed).
    async fn phone_add(t: &TestStore, alice: &mut Person) -> Event {
        let phone = Device::new("alice phone");
        let (offer, view) = t.claimed_offer(alice, &phone, OfferKind::Device).await;
        alice.add_claimed(&offer.offer, &view)
    }
    let probe = store_with(DEFAULT_HELD_LOG_BYTES, DEFAULT_LOG_FOLD_BYTES);
    let mut alice = alice_with_a_bot(&probe).await;
    let first = alice.rotate(&[]);
    alice.push(first.clone());
    let second = alice.rotate(&[]);
    alice.push(second.clone());
    let reply = probe.append(&alice.scid(), &[&first, &second]).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let before = probe.store.held.held_bytes();
    let add = phone_add(&probe, &mut alice).await;
    let reply = probe.append_push(&mut alice, add).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let after = probe.store.held.held_bytes();
    assert!(before + 400 < after, "{before} {after}");

    let t = store_with(DEFAULT_HELD_LOG_BYTES, (before + after) / 2);
    let mut alice = alice_with_a_bot(&t).await;
    let at = alice.head_seq();
    // A batch that ends past the budget stores none of its events.
    let add = phone_add(&t, &mut alice).await;
    let kept = (alice.events.clone(), alice.chain.clone(), alice.n);
    alice.push(add.clone());
    let first = alice.rotate(&[]);
    alice.push(first.clone());
    let second = alice.rotate(&[]);
    let reply = t.append(&alice.scid(), &[&add, &first, &second]).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert_eq!(reply.body["error"], "log-too-large");
    assert_eq!(t.store.head(&alice.scid()).unwrap().unwrap().seq, at);
    (alice.events, alice.chain, alice.n) = kept;
    let first = alice.rotate(&[]);
    alice.push(first.clone());
    let second = alice.rotate(&[]);
    alice.push(second.clone());
    let reply = t.append(&alice.scid(), &[&first, &second]).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let add = phone_add(&t, &mut alice).await;
    let reply = t.append(&alice.scid(), &[&add]).await;
    assert_eq!(reply.body["error"], "log-too-large");

    // The log is at its budget. The owner's `rotate` (the recovery from a stolen master) is
    // still taken, and so is a batch of rotations, which take the live part past the budget
    // (each adds an event hash and a master's slot; the master it rotates out leaves the live part
    // only its slot). The store's fold holds at least the person's: an append clones the held
    // fold, so its vectors grow from their length.
    let mut grown = 0;
    while fold_bytes_of(&alice.chain).live <= t.store.settings.log_fold_bytes {
        let rotate = alice.rotate(&[]);
        let reply = t.append_push(&mut alice, rotate).await;
        assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
        grown += 1;
        assert!(grown < 1_000, "the rotations never passed the budget");
    }
    let third = alice.rotate(&[]);
    alice.push(third.clone());
    let fourth = alice.rotate(&[]);
    alice.push(fourth.clone());
    let reply = t.append(&alice.scid(), &[&third, &fourth]).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    // Any append with another event is still measured, a `rotate` in it included.
    let add = phone_add(&t, &mut alice).await;
    alice.push(add.clone());
    let fifth = alice.rotate(&[]);
    let reply = t.append(&alice.scid(), &[&add, &fifth]).await;
    assert_eq!(reply.status, StatusCode::BAD_REQUEST, "{}", reply.body);
    assert_eq!(reply.body["error"], "log-too-large");
    assert!(detail(&reply).contains("live part"), "{}", reply.body);
}

fn detail(reply: &Reply) -> &str {
    reply.body["detail"].as_str().unwrap_or_default()
}

/// A budget small enough that some dozens of keys reach it.
const SMALL_BUDGET: usize = 64 << 10;

/// Adds bot keys until the store refuses one; answers the refusal and the ids of the keys taken.
async fn pad(t: &TestStore, person: &mut Person) -> (Reply, Vec<String>) {
    let mut taken = Vec::new();
    loop {
        // A label no earlier key of this log had: the next id.
        let id = person.chain.state().next_device_id();
        let bot = Device::new(&format!("thief bot {id}"));
        let (offer, view) = t.claimed_offer(person, &bot, OfferKind::Bot).await;
        let add = person.add_claimed(&offer.offer, &view);
        let reply = t.append_push(person, add).await;
        if reply.status != StatusCode::OK {
            return (reply, taken);
        }
        taken.push(id);
        assert!(taken.len() < 1_000, "no budget stopped the padding");
    }
}

#[tokio::test]
async fn the_owner_recovers_a_log_a_thief_padded_to_the_budget() {
    let t = store_with(DEFAULT_HELD_LOG_BYTES, SMALL_BUDGET);
    let mut alice = Person::new("alice");
    t.publish(&alice).await;
    // The thief holds the current master and adds bot keys up to the budget.
    let (refused, bots) = pad(&t, &mut alice).await;
    assert_eq!(refused.status, StatusCode::BAD_REQUEST, "{}", refused.body);
    assert_eq!(refused.body["error"], "log-too-large", "{}", refused.body);
    assert!(detail(&refused).contains("live part"), "{}", refused.body);
    assert!(bots.len() >= 4, "{}", bots.len());

    // The owner's recovery: the `rotate` is taken, then one `revoke` of the thief's bot keys,
    // which drops their records out of the live part, then a new device.
    let rotate = alice.rotate(&[]);
    let reply = t.append_push(&mut alice, rotate).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let bots: Vec<&str> = bots.iter().map(String::as_str).collect();
    let revoke = alice.revoke(&bots);
    let reply = t.append_push(&mut alice, revoke).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let bytes = fold_bytes_of(&alice.chain);
    // The thief's records left the live part and stayed in the whole fold.
    assert!(bytes.total - bytes.live > SMALL_BUDGET / 2, "{bytes:?}");
    assert!(bytes.live < SMALL_BUDGET / 2, "{bytes:?}");
    let phone = Device::new("alice phone");
    t.link(&mut alice, &phone, OfferKind::Device).await;
    // The revoked records stay in the fold, and the held folds count the whole of it.
    assert!(t.store.held.holds(&alice.scid()));
    assert!(t.store.held.held_bytes() > SMALL_BUDGET);
}

#[tokio::test]
async fn padding_and_revoking_over_and_over_stops_at_twice_the_budget() {
    let t = store_with(DEFAULT_HELD_LOG_BYTES, SMALL_BUDGET);
    let mut alice = Person::new("alice");
    t.publish(&alice).await;
    // Each round: bot keys until the live part is full, then their revocation. The revoked
    // records stay in the whole fold, which grows each round until it passes twice the budget.
    let mut rounds = 0;
    let stopped = loop {
        rounds += 1;
        assert!(rounds < 20, "the whole fold never passed twice the budget");
        let (refused, bots) = pad(&t, &mut alice).await;
        assert_eq!(refused.body["error"], "log-too-large", "{}", refused.body);
        if detail(&refused).contains("whole fold") {
            break refused;
        }
        let bots: Vec<&str> = bots.iter().map(String::as_str).collect();
        let revoke = alice.revoke(&bots);
        let reply = t.append_push(&mut alice, revoke).await;
        if reply.status != StatusCode::OK {
            break reply;
        }
    };
    assert_eq!(stopped.status, StatusCode::BAD_REQUEST, "{}", stopped.body);
    assert_eq!(stopped.body["error"], "log-too-large", "{}", stopped.body);
    assert!(detail(&stopped).contains("whole fold"), "{}", stopped.body);
    assert!(rounds >= 2, "{rounds}");
    let bytes = fold_bytes_of(&alice.chain);
    assert!(bytes.total <= 2 * SMALL_BUDGET, "{bytes:?}");
    assert!(bytes.total > SMALL_BUDGET, "{bytes:?}");

    // The log stays full: another key passes the whole-fold bound.
    let (reply, taken) = pad(&t, &mut alice).await;
    assert!(taken.is_empty(), "{taken:?}");
    assert_eq!(reply.body["error"], "log-too-large", "{}", reply.body);
    assert!(detail(&reply).contains("whole fold"), "{}", reply.body);
    // A `rotate` is still taken at the whole-fold bound, alone or in a batch of rotations, and
    // the log stays full after it.
    let rotate = alice.rotate(&[]);
    let reply = t.append_push(&mut alice, rotate).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let first = alice.rotate(&[]);
    alice.push(first.clone());
    let second = alice.rotate(&[]);
    alice.push(second.clone());
    let reply = t.append(&alice.scid(), &[&first, &second]).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    let (reply, _) = pad(&t, &mut alice).await;
    assert_eq!(reply.body["error"], "log-too-large", "{}", reply.body);
    assert!(detail(&reply).contains("whole fold"), "{}", reply.body);
}

#[test]
fn the_held_bound_must_hold_one_log_at_twice_its_budget() {
    assert_eq!(Settings::default().check(), Ok(()));
    // A log's whole fold may take twice the budget, so the bound must hold that.
    const { assert!(DEFAULT_HELD_LOG_BYTES >= 2 * DEFAULT_LOG_FOLD_BYTES) };
    let below = Settings {
        held_log_bytes: 2 * DEFAULT_LOG_FOLD_BYTES - 1,
        ..Settings::default()
    };
    assert!(below
        .check()
        .unwrap_err()
        .contains("below twice LOG_FOLD_BYTES"));
    let once = Settings {
        held_log_bytes: 1 << 20,
        log_fold_bytes: 1 << 20,
        ..Settings::default()
    };
    assert!(once.check().is_err());
    let twice = Settings {
        held_log_bytes: 2 << 20,
        log_fold_bytes: 1 << 20,
        ..Settings::default()
    };
    assert_eq!(twice.check(), Ok(()));
}
