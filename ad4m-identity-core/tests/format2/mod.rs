//! Fixtures of the format-2 tests (`recover.rs`, `prop_format2.rs`, `vectors_format2.rs`): people
//! with their own logs, a guardian policy, the approvals of a `recover`, and the vector files
//! `guard.json` and `recover.json`.
#![allow(dead_code)]

use ad4m_hash_chain::sha256;
use ad4m_identity_core::build;
use ad4m_identity_core::recovery::{approval_statement, sign_approval};
use ad4m_identity_core::{
    commitment, error_code, event_hash, fold_json, fold_json_with, Approval, ChainLookup,
    DeviceKey, Event, GuardianPolicy, Hash, KelChain, KelPolicy, KeyLife, Multikey,
};
use ed25519_dalek::SigningKey;
use serde_json::{json, Value};
use std::collections::BTreeMap;

pub fn sk(label: &str) -> SigningKey {
    SigningKey::from_bytes(&sha256(label.as_bytes()))
}

pub fn mk(key: &SigningKey) -> Multikey {
    ad4m_hash_chain::encode_ed25519_multikey(key.verifying_key().as_bytes())
}

/// An X25519 multikey of a label (the top bit cleared: a canonical u-coordinate).
fn enc(label: &str) -> Multikey {
    let mut key = sha256(format!("enc {label}").as_bytes());
    key[31] &= 0x7f;
    ad4m_identity_core::encode_x25519_multikey(&key)
}

/// base58btc of 16 bytes taken from the hash of `label`.
pub fn salt_of(label: &str) -> String {
    bs58::encode(&sha256(label.as_bytes())[..16]).into_string()
}

/// A master key of a person and the salt of its commitment, by number.
fn master_at(label: &str, n: u32) -> (SigningKey, String) {
    (
        sk(&format!("{label} master {n}")),
        salt_of(&format!("{label} salt {n}")),
    )
}

fn commit(key: &(SigningKey, String)) -> Hash {
    commitment(&mk(&key.0), &key.1)
}

/// One person with a log of their own: master key, committed next master key, and device keys.
#[derive(Clone)]
pub struct Person {
    pub label: String,
    pub events: Vec<Event>,
    pub chain: KelChain,
    /// The key of the master in force.
    pub master: SigningKey,
    /// The key the log's `next` commits to, with its salt.
    pub pending: (SigningKey, String),
    /// Counts the masters this person took, to derive the next ones.
    counter: u32,
    /// How many `recover` events this person had, to derive the new masters.
    recovered: u32,
}

impl Person {
    /// A log with one standing device key, `d1`. Every key derives from `label`.
    pub fn new(label: &str) -> Person {
        let master = master_at(label, 0);
        let pending = master_at(label, 1);
        let dev = DeviceKey {
            id: "d1".into(),
            sign: mk(&Person::device_key(label, 1)),
            enc: enc(&format!("{label} d1")),
            life: KeyLife::Standing,
        };
        let mut event = build::incept_human(&master.0, commit(&pending), vec![dev]).unwrap();
        build::cosign(&mut event, "d1", &Person::device_key(label, 1)).unwrap();
        let chain = ad4m_identity_core::fold(std::slice::from_ref(&event)).unwrap();
        Person {
            label: label.to_string(),
            events: vec![event],
            chain,
            master: master.0,
            pending,
            counter: 1,
            recovered: 0,
        }
    }

    pub fn device_key(label: &str, n: u32) -> SigningKey {
        sk(&format!("{label} device {n}"))
    }

    /// The signing key of this person's first device key.
    pub fn dev(&self) -> SigningKey {
        Person::device_key(&self.label, 1)
    }

    pub fn did(&self) -> String {
        self.chain.state().did.clone()
    }

    pub fn head(&self) -> ad4m_identity_core::Head {
        self.chain.head()
    }

    /// Appends `event` through the structure rules only (the raw chain), as a store does.
    pub fn push(&mut self, event: Event) {
        self.chain.append(&KelPolicy, &event).unwrap();
        self.events.push(event);
    }

    pub fn json(&self) -> Vec<Value> {
        self.events
            .iter()
            .map(|e| serde_json::to_value(e).unwrap())
            .collect()
    }

    /// Adds the next device key, signed by the master.
    pub fn add_device(&mut self) -> String {
        let id = self.chain.state().next_device_id();
        let n: u32 = id[1..].parse().unwrap();
        let key = DeviceKey {
            id: id.clone(),
            sign: mk(&Person::device_key(&self.label, n)),
            enc: enc(&format!("{} {id}", self.label)),
            life: KeyLife::Standing,
        };
        let mut event = build::add_unsigned(&self.chain, key, "offer", "z3coSig").unwrap();
        let master_id = self.chain.state().current_master().unwrap().id.clone();
        build::cosign(&mut event, &master_id, &self.master).unwrap();
        self.push(event);
        id
    }

    pub fn revoke(&mut self, ids: &[&str]) {
        let ids: Vec<String> = ids.iter().map(|s| s.to_string()).collect();
        let event = build::revoke(&self.chain, &self.master, &ids, None).unwrap();
        self.push(event);
    }

    /// A `rotate` by the committed next key (the 12 words' next master), unlinking `unlink`.
    pub fn rotate_event(&self, unlink: &[&str]) -> Event {
        let ids: Vec<String> = unlink.iter().map(|s| s.to_string()).collect();
        let next = commit(&master_at(&self.label, self.counter + 1));
        build::rotate(
            &self.chain,
            &self.pending.0,
            &self.pending.1,
            Some(next),
            &ids,
        )
        .unwrap()
    }

    pub fn rotate(&mut self, unlink: &[&str]) {
        let event = self.rotate_event(unlink);
        self.push(event);
        self.counter += 1;
        self.master = self.pending.0.clone();
        self.pending = master_at(&self.label, self.counter);
    }

    /// The policy that names `guardians` (sorted by DID) with `threshold`.
    pub fn policy(guardians: &[&Person], threshold: u32) -> GuardianPolicy {
        let mut dids: Vec<String> = guardians.iter().map(|g| g.did()).collect();
        dids.sort();
        GuardianPolicy {
            guardians: dids,
            threshold,
            delay_s: 86_400,
            salt: salt_of("policy salt"),
        }
    }

    /// A `guard` that commits to `policy`, signed by the master.
    pub fn guard_event(&self, policy: &GuardianPolicy) -> Event {
        let hash = ad4m_identity_core::policy_hash(policy).unwrap();
        build::guard(&self.chain, &self.master, &hash).unwrap()
    }

    pub fn guard(&mut self, policy: &GuardianPolicy) {
        let event = self.guard_event(policy);
        self.push(event);
    }

    /// The key and the next-key commitment the next `recover` of this person names.
    pub fn recovery_target(&self) -> (SigningKey, Hash) {
        let new = sk(&format!("{} recovered {}", self.label, self.recovered));
        let next = master_at(&format!("{} recovered", self.label), self.recovered);
        (new, commit(&next))
    }

    /// The approval of `guardian` (its `d1`) of a `recover` to `new_master` and `next` now.
    pub fn approval(&self, guardian: &Person, new_master: &Multikey, next: &Hash) -> Approval {
        let statement = approval_statement(&self.chain, new_master, next);
        sign_approval(&statement, &guardian.did(), "d1", &guardian.dev()).unwrap()
    }

    /// The approvals of all `guardians`, in ascending order of DID.
    pub fn approvals(
        &self,
        guardians: &[&Person],
        new_master: &Multikey,
        next: &Hash,
    ) -> Vec<Approval> {
        let mut list: Vec<Approval> = guardians
            .iter()
            .map(|g| self.approval(g, new_master, next))
            .collect();
        list.sort_by(|a, b| a.guardian.cmp(&b.guardian));
        list
    }

    /// The `recover` event with `policy` and `approvals`, signed by the new master.
    pub fn recover_event(&self, policy: &GuardianPolicy, approvals: Vec<Approval>) -> Event {
        let (new, next) = self.recovery_target();
        build::recover(&self.chain, policy, &new, next, approvals).unwrap()
    }

    /// The honest `recover` by `guardians`.
    pub fn honest_recover(&self, policy: &GuardianPolicy, guardians: &[&Person]) -> Event {
        let (new, next) = self.recovery_target();
        let approvals = self.approvals(guardians, &mk(&new), &next);
        self.recover_event(policy, approvals)
    }

    /// Records that the `recover` appended: the new master takes over.
    pub fn took_recover(&mut self) {
        let (new, _) = self.recovery_target();
        self.recovered += 1;
        self.master = new;
        self.counter += 1;
        self.pending = master_at(&format!("{} recovered", self.label), self.recovered - 1);
    }
}

/// The guardian logs by DID, for a [`ChainLookup`].
pub fn logs_of(people: &[&Person]) -> BTreeMap<String, KelChain> {
    people.iter().map(|p| (p.did(), p.chain.clone())).collect()
}

/// A guarded identity: the owner `ada`, three guardians, a policy of 2 of 3, and the log
/// `incept, add d2, guard`.
pub struct World {
    pub owner: Person,
    pub guardians: Vec<Person>,
    pub policy: GuardianPolicy,
}

impl World {
    pub fn new() -> World {
        let mut owner = Person::new("ada");
        let guardians: Vec<Person> = ["bo", "cy", "di"].iter().map(|l| Person::new(l)).collect();
        let refs: Vec<&Person> = guardians.iter().collect();
        let policy = Person::policy(&refs, 2);
        owner.add_device();
        owner.guard(&policy);
        World {
            owner,
            guardians,
            policy,
        }
    }

    pub fn refs(&self) -> Vec<&Person> {
        self.guardians.iter().collect()
    }

    pub fn logs(&self) -> BTreeMap<String, KelChain> {
        logs_of(&self.refs())
    }

    /// The honest `recover` of the owner by the guardians `which` (indexes).
    pub fn recover_by(&self, which: &[usize]) -> Event {
        let signers: Vec<&Person> = which.iter().map(|i| &self.guardians[*i]).collect();
        self.owner.honest_recover(&self.policy, &signers)
    }
}

/// The guardians' logs as events in JSON, by DID: what a vector file holds.
pub type Logs = BTreeMap<String, Vec<Value>>;

/// The folded guardian logs.
pub fn chains(logs: &Logs) -> BTreeMap<String, KelChain> {
    logs.iter()
        .map(|(did, events)| (did.clone(), fold_json(events).unwrap()))
        .collect()
}

/// The error of `fold_json_with` as the JSON the wasm export throws, or `null` when it folds.
pub fn outcome(events: &[Value], logs: &Logs) -> Value {
    let chains = chains(logs);
    match fold_json_with(events, &ChainLookup::new(&chains)) {
        Ok(_) => Value::Null,
        Err(e) => error_code(&e),
    }
}

/// What the `guard.json` file holds: the log `incept, add, guard`.
pub fn build_guard_vector() -> Value {
    let world = World::new();
    let chain = &world.owner.chain;
    json!({
        "description": "A format-2 log: a format-1 incept and add, then a guard (format 2) whose prev is the format-1 hash of the add. The state keeps recovery and guardSeq.",
        "events": world.owner.json(),
        "hashes": chain.hashes(),
        "policy": serde_json::to_value(&world.policy).unwrap(),
        "policyHash": ad4m_identity_core::policy_hash(&world.policy).unwrap(),
        "state": serde_json::to_value(chain.state()).unwrap(),
    })
}

/// What the `recover.json` file holds: a log with a `recover`, the guardians' logs, and the
/// forged variants every checker must refuse.
pub fn build_recover_vector() -> Value {
    let world = World::new();
    let logs: Logs = world
        .guardians
        .iter()
        .map(|g| (g.did(), g.json()))
        .collect();
    let good = world.recover_by(&[0, 2]);
    let mut accepted = world.owner.json();
    accepted.push(serde_json::to_value(&good).unwrap());
    let chain = fold_json_with(&accepted, &ChainLookup::new(&chains(&logs))).unwrap();

    // The forged variants of the same `recover`; each ends the owner's log.
    let with_last = |last: &Event| {
        let mut events = world.owner.json();
        events.push(serde_json::to_value(last).unwrap());
        events
    };
    let mut cases: Vec<(&str, Vec<Value>, Logs)> = Vec::new();

    // an approval that signs another statement (a thief's key)
    let (new, next) = world.owner.recovery_target();
    let g = &world.guardians;
    let mut approvals = world.owner.approvals(&[&g[0], &g[2]], &mk(&new), &next);
    approvals[0] = world.owner.approval(&g[0], &mk(&sk("thief")), &next);
    let forged = world.owner.recover_event(&world.policy, approvals);
    cases.push((
        "an approval that signs another statement",
        with_last(&forged),
        logs.clone(),
    ));

    // a guardian whose log is not given
    let mut missing = logs.clone();
    missing.remove(&g[0].did());
    cases.push((
        "a guardian log that is not given",
        with_last(&good),
        missing,
    ));

    // a guardian key that the guardian has revoked
    let mut revoked = g[2].clone();
    revoked.revoke(&["d1"]);
    let mut revoked_logs = logs.clone();
    revoked_logs.insert(revoked.did(), revoked.json());
    cases.push((
        "a guardian key that the guardian revoked",
        with_last(&good),
        revoked_logs,
    ));

    // fewer approvals than the threshold
    let below = world.recover_by(&[0]);
    cases.push((
        "one approval of two needed",
        with_last(&below),
        logs.clone(),
    ));

    let refused: Vec<Value> = cases
        .iter()
        .map(|(name, events, lookup)| {
            json!({
                "name": name,
                "events": events,
                "guardians": lookup,
                "error": outcome(events, lookup),
            })
        })
        .collect();

    json!({
        "description": "A format-2 log with a recover, approved by 2 of 3 guardians, then the forged variants a verifier must refuse. `guardians` holds each guardian's log by DID.",
        "events": accepted,
        "guardians": logs,
        "hashes": chain.hashes(),
        "hash": event_hash(&good).unwrap(),
        "state": serde_json::to_value(chain.state()).unwrap(),
        "refused": refused,
    })
}

/// Checks one of the two files against the core.
pub fn check_format2_vector(name: &str, file: &Value) {
    match name {
        "guard" => check_guard(file),
        "recover" => check_recover_file(file),
        other => panic!("unknown format-2 vector file {other}"),
    }
}

fn check_guard(file: &Value) {
    let events: Vec<Value> = serde_json::from_value(file["events"].clone()).unwrap();
    let chain = fold_json(&events).unwrap();
    assert_eq!(
        serde_json::to_value(chain.hashes()).unwrap(),
        file["hashes"]
    );
    assert_eq!(serde_json::to_value(chain.state()).unwrap(), file["state"]);
    let policy: GuardianPolicy = serde_json::from_value(file["policy"].clone()).unwrap();
    assert_eq!(
        json!(ad4m_identity_core::policy_hash(&policy).unwrap()),
        file["policyHash"]
    );
    assert_eq!(
        chain.state().recovery.as_ref().unwrap(),
        &ad4m_identity_core::policy_hash(&policy).unwrap()
    );
    // The first format-2 event links to the format-1 hash of the event before it.
    let guard: Event = serde_json::from_value(events[2].clone()).unwrap();
    assert_eq!(guard.format, "coasys/2");
    assert_eq!(guard.prev.as_ref(), Some(&chain.hashes()[1]));
}

fn guardian_logs(file: &Value) -> Logs {
    serde_json::from_value(file.clone()).unwrap()
}

fn check_recover_file(file: &Value) {
    let events: Vec<Value> = serde_json::from_value(file["events"].clone()).unwrap();
    let logs = guardian_logs(&file["guardians"]);
    let chain = fold_json_with(&events, &ChainLookup::new(&chains(&logs))).unwrap();
    assert_eq!(
        serde_json::to_value(chain.hashes()).unwrap(),
        file["hashes"]
    );
    assert_eq!(serde_json::to_value(chain.state()).unwrap(), file["state"]);
    // Plain `fold_json` refuses a log with a recover: nobody checked the approvals.
    assert_eq!(
        error_code(&fold_json(&events).unwrap_err())["reason"],
        "ApprovalsUnchecked"
    );
    for case in file["refused"].as_array().unwrap() {
        let events: Vec<Value> = serde_json::from_value(case["events"].clone()).unwrap();
        let logs = guardian_logs(&case["guardians"]);
        assert_eq!(outcome(&events, &logs), case["error"], "{}", case["name"]);
        assert_ne!(case["error"], Value::Null, "{}", case["name"]);
    }
}
