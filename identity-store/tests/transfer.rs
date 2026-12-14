//! `identity-store export` and `import`: a store built through its routes is exported,
//! imported into an empty database under the same head key, and answers every route as before.

mod common;

use ad4m_identity_core::link::OfferKind;
use axum::http::StatusCode;
use common::agent::{did_key_record, key, multikey, Device, Person};
use common::{TestStore, T0};
use identity_store::transfer::{export, import, ImportSummary};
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
