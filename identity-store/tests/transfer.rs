//! `identity-store export` and `import`: a store built through its routes is exported,
//! imported into an empty database under the same head key, and answers every route as before.

mod common;

use ad4m_identity_core::link::OfferKind;
use axum::http::StatusCode;
use common::agent::{did_key_record, key, multikey, Device, Person};
use common::vouch::{vouching_multikey, VouchServer};
use common::{TestStore, T0};
use identity_store::held::fold_bytes_of;
use identity_store::transfer::{export, import, ImportSummary};
use identity_store::Settings;
use serde_json::{json, Value};

/// A person's `PUT /v1/agents/{did}` of `version`, signed by `d1`.
async fn put_own_record(t: &TestStore, person: &Person, version: u64) {
    let path = format!("/v1/agents/{}", person.did());
    let record = person.agent_record(&person.device_key(1), json!({ "perspective": {} }), version);
    let body = serde_json::to_vec(&record).unwrap();
    let header = person.request(
        "d1",
        &person.device_key(1),
        "PUT",
        &path,
        &body,
        t.now() + 60,
    );
    let reply = t.send("PUT", &path, Some(body), Some(header)).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}

/// A person's `PUT /v1/private/{scid}` of a record at `version`, signed by `d1`.
async fn put_own_private(t: &TestStore, person: &Person, version: u64) {
    let path = format!("/v1/private/{}", person.scid());
    let body = serde_json::to_vec(&person.sealed_record(version, None)).unwrap();
    let header = person.request(
        "d1",
        &person.device_key(1),
        "PUT",
        &path,
        &body,
        t.now() + 60,
    );
    let reply = t.send("PUT", &path, Some(body), Some(header)).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
}

/// A competing event at seq 1 of `alice`'s log, signed by the master that signs there: a fork.
async fn fork_at_one(t: &TestStore, alice: &Person, name: &str) {
    let mut twin = Person::new(name);
    let other = Device::new("alice other");
    let (offer, s) = twin.offer(OfferKind::Device, None, t.now() + 300);
    let claim = other.claim(&twin.scid(), &offer.offer.offer_id, s, false);
    let rival = twin.add_claimed(&offer.offer, &other.view(&claim, t.now()));
    let reply = t.append(&alice.scid(), &[&rival]).await;
    assert_eq!(reply.body["error"], "forked", "{}", reply.body);
}

struct Built {
    t: TestStore,
    people: Vec<Person>,
    phones: Vec<Device>,
    key_agent: String,
}

/// A store with: a plain log with an agent record and a private record; a rotation after a
/// device was revoked; a fork that freezes its identity; a fork by a retired master that does
/// not; and a `did:key` agent record.
async fn build() -> Built {
    let t = TestStore::new();
    let mut people = Vec::new();
    let mut phones = Vec::new();

    let mut plain = Person::new("plain");
    t.publish(&plain).await;
    let phone = Device::new("plain phone");
    t.link(&mut plain, &phone, OfferKind::Device).await;
    t.set_now(T0 + 100);
    put_own_record(&t, &plain, 1_800_000_000_000).await;
    put_own_private(&t, &plain, 1).await;
    people.push(plain);
    phones.push(phone);

    let mut rotated = Person::new("rotated");
    t.publish(&rotated).await;
    let phone = Device::new("rotated phone");
    t.link(&mut rotated, &phone, OfferKind::Device).await;
    t.set_now(T0 + 200);
    let revoke = rotated.revoke_since(&["d2"], (T0 + 150) * 1000);
    assert_eq!(
        t.append_push(&mut rotated, revoke).await.status,
        StatusCode::OK
    );
    t.set_now(T0 + 300);
    let rotate = rotated.rotate(&[]);
    assert_eq!(
        t.append_push(&mut rotated, rotate).await.status,
        StatusCode::OK
    );
    put_own_record(&t, &rotated, 1_800_000_100_000).await;
    people.push(rotated);
    phones.push(phone);

    let mut frozen = Person::new("frozen");
    t.publish(&frozen).await;
    let phone = Device::new("frozen phone");
    t.link(&mut frozen, &phone, OfferKind::Device).await;
    t.set_now(T0 + 400);
    fork_at_one(&t, &frozen, "frozen").await;
    people.push(frozen);
    phones.push(phone);

    let mut retired = Person::new("retired");
    t.publish(&retired).await;
    let phone = Device::new("retired phone");
    t.link(&mut retired, &phone, OfferKind::Device).await;
    let mut thief = Person::new("retired");
    thief.push(retired.events[1].clone());
    t.set_now(T0 + 500);
    let rotate = retired.rotate(&[]);
    assert_eq!(
        t.append_push(&mut retired, rotate).await.status,
        StatusCode::OK
    );
    let rival = thief.revoke(&["d2"]);
    let reply = t.append(&retired.scid(), &[&rival]).await;
    assert_eq!(reply.body["error"], "forked", "{}", reply.body);
    put_own_private(&t, &retired, 1).await;
    people.push(retired);
    phones.push(phone);

    let agent_key = key("did-key agent");
    let record = did_key_record(&agent_key, json!({ "perspective": {} }), 1_800_000_200_000);
    let path = format!("/v1/agents/{}", record.did);
    let reply = t
        .send(
            "PUT",
            &path,
            Some(serde_json::to_vec(&record).unwrap()),
            None,
        )
        .await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);

    Built {
        t,
        people,
        phones,
        key_agent: record.did,
    }
}

/// Every answer a reader can get about the built store, with the stored tables the routes
/// serve from: (name, status, body, raw body).
async fn answers(b: &Built, t: &TestStore) -> Vec<(String, u16, Value, Vec<u8>)> {
    let mut paths = vec![format!("/v1/agents/{}", b.key_agent)];
    let mut signed = Vec::new();
    for p in &b.people {
        let scid = p.scid();
        paths.push(format!("/v1/heads/{scid}"));
        paths.push(format!("/v1/logs/{scid}"));
        paths.push(format!("/v1/agents/{}", p.did()));
        signed.push(format!("/v1/private/{scid}"));
        for n in 0..3 {
            paths.push(format!("/v1/keys/{}", multikey(&p.master(n))));
        }
        for n in 1..4 {
            paths.push(format!("/v1/keys/{}", multikey(&p.device_key(n))));
        }
    }
    for phone in &b.phones {
        paths.push(format!("/v1/keys/{}", phone.sign_key()));
    }
    let mut out = Vec::new();
    for path in paths {
        let r = t.get(&path).await;
        out.push((path, r.status.as_u16(), r.body, r.raw));
    }
    for path in signed {
        let p = b.people.iter().find(|p| path.ends_with(&p.scid())).unwrap();
        let header = p.request("d1", &p.device_key(1), "GET", &path, b"", t.now() + 60);
        let r = t.send("GET", &path, None, Some(header)).await;
        out.push((path, r.status.as_u16(), r.body, r.raw));
    }
    out
}

/// The key index and fork rows of the database, which no single route lists.
fn tables(t: &TestStore) -> Vec<Vec<String>> {
    let conn = t.store.db.lock().unwrap();
    let mut out = Vec::new();
    for sql in [
        "SELECT sign, scid, key_id, added, revoked, unlinked, bot, master FROM keys ORDER BY sign",
        "SELECT chain, seq, ours, theirs, theirs_json FROM chain_forks ORDER BY chain, seq, theirs",
        "SELECT scid, signer, seq, theirs FROM fork_signers ORDER BY scid, signer",
        "SELECT scid, created_at, admitted_by, next FROM logs ORDER BY scid",
        "SELECT scid, seq, hash FROM feed ORDER BY scid, seq",
    ] {
        let mut stmt = conn.prepare(sql).unwrap();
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
        out.extend(rows);
    }
    out
}

fn exported(t: &TestStore) -> Vec<u8> {
    let mut out = Vec::new();
    export(&t.dir.path().join("store.sqlite"), &mut out).unwrap();
    out
}

fn imported(t: &TestStore, ndjson: &[u8]) -> (ImportSummary, String) {
    let mut errors = Vec::new();
    let summary = import(&t.store, ndjson, &mut errors).unwrap();
    (summary, String::from_utf8(errors).unwrap())
}

#[tokio::test]
async fn an_imported_store_answers_every_route_as_the_exported_one_did() {
    let b = build().await;
    let ndjson = exported(&b.t);
    assert_eq!(ndjson.iter().filter(|c| **c == b'\n').count(), 5);

    // The new store runs much later: nothing of the replay depends on its clock.
    let fresh = TestStore::new();
    fresh.set_now(T0 + 1_000_000);
    let (summary, errors) = imported(&fresh, &ndjson);
    assert_eq!(errors, "");
    assert_eq!(
        summary,
        ImportSummary {
            identities: 4,
            key_agents: 1,
            failed: 0
        }
    );

    // Compare at the old clock for the requests (they expire against the store's clock).
    let before = answers(&b, &b.t).await;
    fresh.set_now(b.t.now());
    let after = answers(&b, &fresh).await;
    assert_eq!(before.len(), after.len());
    for (x, y) in before.iter().zip(&after) {
        assert_eq!(x, y, "{}", x.0);
    }
    // The heads are the old store's bytes, signed again by the same key.
    assert!(before
        .iter()
        .any(|a| a.0.starts_with("/v1/heads/") && a.1 == 200));
    assert!(before
        .iter()
        .any(|a| a.0.starts_with("/v1/private/") && a.1 == 200));
    assert!(before
        .iter()
        .any(|a| a.0.starts_with("/v1/keys/") && a.1 == 200));
    assert_eq!(tables(&b.t), tables(&fresh));

    // The freeze is the same: the frozen identity takes no append but a `rotate`, the other
    // forked identity is free.
    let frozen = &b.people[2];
    let revoke = frozen.revoke(&["d2"]);
    let old = b.t.append(&frozen.scid(), &[&revoke]).await;
    let new = fresh.append(&frozen.scid(), &[&revoke]).await;
    assert_eq!(old.status, StatusCode::CONFLICT);
    assert_eq!(old.body["error"], "forked");
    assert_eq!((old.status, old.body), (new.status, new.body));
    let retired = &b.people[3];
    let revoke = retired.revoke(&["d2"]);
    assert_eq!(
        fresh.append(&retired.scid(), &[&revoke]).await.status,
        StatusCode::OK
    );
    // The import is a normal store: the frozen identity thaws with a rotate.
    let rotate = frozen.rotate(&[]);
    assert_eq!(
        fresh.append(&frozen.scid(), &[&rotate]).await.status,
        StatusCode::OK
    );
}

#[tokio::test]
async fn a_tampered_line_is_refused_and_reported_and_the_others_import() {
    let b = build().await;
    let ndjson = String::from_utf8(exported(&b.t)).unwrap();
    let mut lines: Vec<String> = ndjson.lines().map(str::to_string).collect();
    // Tamper with the `add` of the first identity: change a character of its signature.
    let broken = lines[0].replacen("\"proofValue\":\"z", "\"proofValue\":\"zz", 1);
    assert_ne!(broken, lines[0]);
    lines[0] = broken;
    let scid = b.people[0].scid();
    let fresh = TestStore::new();
    let (summary, errors) = imported(&fresh, lines.join("\n").as_bytes());
    assert_eq!(
        summary,
        ImportSummary {
            identities: 3,
            key_agents: 1,
            failed: 1
        }
    );
    assert!(errors.contains(&format!("scid {scid}")), "{errors}");
    assert_eq!(errors.lines().count(), 1, "{errors}");
    assert_eq!(
        fresh.get(&format!("/v1/heads/{scid}")).await.status,
        StatusCode::NOT_FOUND
    );
    assert_eq!(fresh.count("chain_entries"), {
        // Every other identity's events are all there.
        let total = b.t.count("chain_entries");
        total - b.people[0].events.len() as i64
    });
    let other = b.people[1].scid();
    assert_eq!(
        fresh.get(&format!("/v1/heads/{other}")).await.raw,
        b.t.get(&format!("/v1/heads/{other}")).await.raw
    );
}

#[tokio::test]
async fn an_append_time_that_goes_back_is_refused() {
    let b = build().await;
    let ndjson = String::from_utf8(exported(&b.t)).unwrap();
    let mut lines: Vec<String> = ndjson.lines().map(str::to_string).collect();
    let i = lines
        .iter()
        .position(|l| {
            serde_json::from_str::<Value>(l).unwrap()["appendedAt"]
                .as_array()
                .is_some_and(|a| a.len() > 1)
        })
        .expect("an identity with two events");
    let mut line: Value = serde_json::from_str(&lines[i]).unwrap();
    let first = line["appendedAt"][0].as_u64().unwrap();
    // Backdate the second event to before the first.
    line["appendedAt"][1] = Value::from(first - 1);
    let scid = line["scid"].as_str().unwrap().to_string();
    lines[i] = line.to_string();
    let fresh = TestStore::new();
    let (summary, errors) = imported(&fresh, lines.join("\n").as_bytes());
    assert_eq!(summary.failed, 1, "{errors}");
    assert!(errors.contains(&format!("scid {scid}")), "{errors}");
    assert!(errors.contains("appendedAt never goes back"), "{errors}");
    assert_eq!(
        fresh.get(&format!("/v1/heads/{scid}")).await.status,
        StatusCode::NOT_FOUND
    );
}

#[tokio::test]
async fn importing_twice_refuses_every_identity_and_changes_nothing() {
    let b = build().await;
    let ndjson = exported(&b.t);
    let fresh = TestStore::new();
    let (first, errors) = imported(&fresh, &ndjson);
    assert_eq!((first.failed, errors.as_str()), (0, ""));
    let before = tables(&fresh);
    let (second, errors) = imported(&fresh, &ndjson);
    assert_eq!(
        second,
        ImportSummary {
            identities: 0,
            key_agents: 0,
            failed: 5
        }
    );
    assert_eq!(errors.lines().count(), 5, "{errors}");
    assert!(errors.contains("exists"), "{errors}");
    assert_eq!(tables(&fresh), before);
    assert_eq!(
        answers(&b, &b.t).await.len(),
        answers(&b, &fresh).await.len()
    );
}

#[tokio::test]
async fn an_import_under_another_head_key_refuses_the_private_record() {
    let b = build().await;
    let ndjson = exported(&b.t);
    // The receipt of a private record is the old key's: under a new key it does not verify.
    let fresh = TestStore::with_key([9; 32]);
    let (summary, errors) = imported(&fresh, &ndjson);
    assert_eq!(summary.failed, 2, "{errors}");
    assert!(errors.contains("receipt"), "{errors}");
}

#[tokio::test]
async fn export_of_a_missing_database_fails_and_creates_nothing() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("none.sqlite");
    let mut out = Vec::new();
    assert!(export(&path, &mut out).is_err());
    assert!(!path.exists());
}

#[tokio::test]
async fn a_database_from_before_the_records_table_exports_with_no_private_records() {
    let b = build().await;
    // The schema before the private record: no `records`, `inbox`, `requests` or `buckets`.
    let db = rusqlite::Connection::open(b.t.dir.path().join("store.sqlite")).unwrap();
    db.execute_batch(
        "DROP TABLE records; DROP TABLE inbox; DROP TABLE requests; DROP TABLE buckets;",
    )
    .unwrap();
    let ndjson = exported(&b.t);
    let lines: Vec<Value> = String::from_utf8(ndjson.clone())
        .unwrap()
        .lines()
        .map(|l| serde_json::from_str(l).unwrap())
        .collect();
    assert_eq!(lines.len(), 5);
    assert!(lines
        .iter()
        .all(|l| l.get("privateRecord").is_none_or(Value::is_null)));
    let fresh = TestStore::new();
    let (summary, errors) = imported(&fresh, &ndjson);
    assert_eq!(
        (summary.identities, summary.key_agents, summary.failed),
        (4, 1, 0),
        "{errors}"
    );
}

/// The file the test store holds, exported and imported into a fresh store with `settings`.
fn moved(t: &TestStore, settings: Settings) -> (TestStore, ImportSummary, String) {
    let fresh = TestStore::with_settings(settings);
    let (summary, errors) = imported(&fresh, &exported(t));
    (fresh, summary, errors)
}

#[tokio::test]
async fn a_log_the_budget_let_grow_by_rotations_imports() {
    // A budget just above the genesis fold: the `rotate`-only appends of the live store take
    // the fold past it (they are exempt), and the import, whose batches are not those appends,
    // must take the same log.
    let mut alice = Person::new("budget");
    let settings = Settings {
        pow_bits: 8,
        feed_token: Some("mirror-token".into()),
        log_fold_bytes: fold_bytes_of(&alice.chain).live + 256,
        ..Settings::default()
    };
    let t = TestStore::with_settings(settings.clone());
    t.publish(&alice).await;
    while fold_bytes_of(&alice.chain).live <= settings.log_fold_bytes {
        let rotate = alice.rotate(&[]);
        let reply = t.append_push(&mut alice, rotate).await;
        assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
        assert!(
            alice.head_seq() < 31,
            "the rotations never passed the budget"
        );
    }
    // An append with another event is measured, so the store is over its budget now.
    let (fresh, summary, errors) = moved(&t, settings);
    assert_eq!(errors, "");
    assert_eq!(
        summary,
        ImportSummary {
            identities: 1,
            key_agents: 0,
            failed: 0
        }
    );
    let path = format!("/v1/heads/{}", alice.scid());
    assert_eq!(fresh.get(&path).await.raw, t.get(&path).await.raw);
    assert_eq!(tables(&t), tables(&fresh));
}

#[tokio::test]
async fn forks_filed_before_a_rotation_import_after_it() {
    let t = TestStore::new();
    let mut alice = Person::new("forks");
    t.publish(&alice).await;
    let phone = Device::new("forks phone");
    t.link(&mut alice, &phone, OfferKind::Device).await;
    let scid = alice.scid();

    // A rival `rotate` onto m1 at seq 1: signed by m1, which is not current, so no freeze.
    let mut twin = Person::new("forks");
    let rival_rotate = twin.rotate(&[]);
    twin.push(rival_rotate.clone());
    let reply = t.append(&scid, &[&rival_rotate]).await;
    assert_eq!(reply.body["error"], "forked", "{}", reply.body);
    // A rival `revoke` signed by m0, which is current: accepted as a fork, and it freezes.
    let rival_revoke = Person::new("forks").revoke(&["d1"]);
    let reply = t.append(&scid, &[&rival_revoke]).await;
    assert_eq!(reply.body["error"], "forked", "{}", reply.body);
    // The owner rotates the main log onto m1 at seq 2: the second fork is now by a retired
    // master, the first one freezes the identity again.
    let rotate = alice.rotate(&[]);
    assert_eq!(
        t.append_push(&mut alice, rotate).await.status,
        StatusCode::OK
    );
    let revoke = alice.revoke(&["d2"]);
    let frozen = t.append(&scid, &[&revoke]).await;
    assert_eq!(frozen.body["error"], "forked", "{}", frozen.body);
    assert_eq!(t.count("chain_forks"), 2);

    let (fresh, summary, errors) = moved(&t, t.store.settings.clone());
    assert_eq!(errors, "");
    assert_eq!((summary.identities, summary.failed), (1, 0));
    assert_eq!(fresh.count("chain_forks"), 2);
    assert_eq!(tables(&t), tables(&fresh));
    let imported_frozen = fresh.append(&scid, &[&revoke]).await;
    assert_eq!(
        (imported_frozen.status, imported_frozen.body),
        (frozen.status, frozen.body)
    );
}

#[tokio::test]
async fn a_private_record_of_a_writer_revoked_since_imports() {
    let t = TestStore::new();
    let mut alice = Person::new("distrusted");
    t.publish(&alice).await;
    let phone = Device::new("distrusted phone");
    let d2 = t.link(&mut alice, &phone, OfferKind::Device).await;
    t.set_now(T0 + 100);
    put_own_private(&t, &alice, 1).await;
    // d1 wrote it; d1 is revoked with a `since` before the receipt: the writer is distrusted.
    t.set_now(T0 + 200);
    let revoke = alice.revoke_since(&["d1"], (T0 + 50) * 1000);
    assert_eq!(
        t.append_push(&mut alice, revoke).await.status,
        StatusCode::OK
    );

    let path = format!("/v1/private/{}", alice.scid());
    let header = |t: &TestStore| alice.request(&d2, &phone.key, "GET", &path, b"", t.now() + 60);
    let before = t.send("GET", &path, None, Some(header(&t))).await;
    assert_eq!(before.status, StatusCode::OK, "{}", before.body);

    let (fresh, summary, errors) = moved(&t, t.store.settings.clone());
    assert_eq!(errors, "");
    assert_eq!((summary.identities, summary.failed), (1, 0));
    fresh.set_now(t.now());
    let after = fresh.send("GET", &path, None, Some(header(&fresh))).await;
    assert_eq!(
        (after.status, after.body, after.raw),
        (before.status, before.body, before.raw)
    );
}

/// A store that trusts the test vouching service's key from its settings, with no network call.
fn keyed_store() -> TestStore {
    TestStore::with_settings(Settings {
        pow_bits: 8,
        feed_token: Some("mirror-token".into()),
        vouch_keys: vec![vouching_multikey()],
        ..Settings::default()
    })
}

async fn vouched_export() -> (Person, Vec<u8>) {
    let server = VouchServer::start(T0 - 5).await;
    let source = TestStore::with_settings(TestStore::vouch_settings(&server.url()));
    server.give("t-alice", "alice@example.org");
    let alice = Person::new("alice");
    let body =
        json!({ "events": [serde_json::to_value(&alice.events[0]).unwrap()], "vouch": "t-alice" });
    let reply = source
        .post(&format!("/v1/logs/{}/events", alice.scid()), &body)
        .await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    (alice, exported(&source))
}

async fn vouched(t: &TestStore, alice: &Person) -> (bool, bool) {
    let reply = t.get(&format!("/v1/logs/{}", alice.scid())).await;
    assert_eq!(reply.status, StatusCode::OK, "{}", reply.body);
    (reply.body["vouched"] == true, !reply.body["note"].is_null())
}

#[tokio::test]
async fn a_vouch_note_survives_export_and_import() {
    let (alice, ndjson) = vouched_export().await;
    let fresh = keyed_store();
    let (summary, errors) = imported(&fresh, &ndjson);
    assert_eq!(errors, "");
    assert_eq!(summary.identities, 1);
    assert_eq!(vouched(&fresh, &alice).await, (true, true));
    assert_eq!(fresh.count("notes"), 1);
}

#[tokio::test]
async fn a_tampered_note_is_not_imported_and_the_log_is() {
    let (alice, ndjson) = vouched_export().await;
    let mut line: Value = serde_json::from_slice(&ndjson).unwrap();
    assert!(line["note"].is_object(), "the export carries the note");
    line["note"]["time"] = json!(T0);
    let tampered = format!("{line}\n");
    let fresh = keyed_store();
    let (summary, errors) = imported(&fresh, tampered.as_bytes());
    assert_eq!(errors, "");
    assert_eq!(summary.identities, 1);
    assert_eq!(fresh.count("notes"), 0);
    assert_eq!(vouched(&fresh, &alice).await, (false, false));

    // A store that knows no vouching key cannot verify the genuine note either.
    let (_, ndjson) = vouched_export().await;
    let bare = TestStore::new();
    let (summary, _) = imported(&bare, &ndjson);
    assert_eq!(summary.identities, 1);
    assert_eq!(bare.count("notes"), 0);
}
