//! Fixtures of the format-2 tests (`recover.rs`, `prop_format2.rs`, `vectors_format2.rs`): people
//! with their own logs, a guardian policy, the approvals of a `recover`, and the vector files
//! `guard.json` and `recover.json`.
#![allow(dead_code)]

use ad4m_hash_chain::sha256;
use ad4m_identity_core::build;
use ad4m_identity_core::recovery::{approval_statement, sign_approval};
use ad4m_identity_core::vrc::{sign_terms, Vrc, VrcTerms};
use ad4m_identity_core::{
    commitment, error_code, event_hash, fold_json, fold_json_with, Approval, ChainLookup,
    DeviceKey, Event, GuardianHead, GuardianPolicy, Hash, KelChain, KelPolicy, KeyLife, Multikey,
};
use ed25519_dalek::SigningKey;
use serde_json::{json, Value};
use std::collections::BTreeMap;

/// When the credentials of the fixtures were issued, in ms.
pub const VRC_ISSUED_MS: u64 = 1_700_000_000_000;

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

    /// A `revoke` with a `since` time, signed by the master: it ends only what the keys signed
    /// after `since`.
    pub fn revoke_since(&mut self, ids: &[&str], since: u64) {
        let ids: Vec<String> = ids.iter().map(|s| s.to_string()).collect();
        let event = build::revoke(&self.chain, &self.master, &ids, Some(since)).unwrap();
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

    /// A `rotate` by the committed next key that also commits to `policy`.
    pub fn rotate_guarding_event(&self, unlink: &[&str], policy: &GuardianPolicy) -> Event {
        let ids: Vec<String> = unlink.iter().map(|s| s.to_string()).collect();
        let next = commit(&master_at(&self.label, self.counter + 1));
        let hash = ad4m_identity_core::policy_hash(policy).unwrap();
        build::rotate_guarding(
            &self.chain,
            &self.pending.0,
            &self.pending.1,
            Some(next),
            &ids,
            &hash,
        )
        .unwrap()
    }

    pub fn rotate_guarding(&mut self, unlink: &[&str], policy: &GuardianPolicy) {
        let event = self.rotate_guarding_event(unlink, policy);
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
        self.approval_at(guardian, &guardian.guardian_head(), new_master, next)
    }

    /// The approval of `guardian` (its `d1`) that names `head` of the guardian's log. It carries
    /// the guardian's credential with this person ([`Person::vrc_with`], issued at
    /// [`VRC_ISSUED_MS`]) and the nonce [`Person::nonce_for`].
    pub fn approval_at(
        &self,
        guardian: &Person,
        head: &GuardianHead,
        new_master: &Multikey,
        next: &Hash,
    ) -> Approval {
        let vrc = self.vrc_with(guardian, VRC_ISSUED_MS);
        self.approval_with(
            guardian,
            head,
            new_master,
            next,
            &self.nonce_for(guardian),
            vrc,
        )
    }

    /// The approval of `guardian` (its `d1`) that names `head`, carries `nonce` and signs over
    /// `vrc`.
    pub fn approval_with(
        &self,
        guardian: &Person,
        head: &GuardianHead,
        new_master: &Multikey,
        next: &Hash,
        nonce: &str,
        vrc: Vrc,
    ) -> Approval {
        let statement = approval_statement(
            &self.chain,
            &guardian.did(),
            head,
            new_master,
            next,
            nonce,
            &vrc,
        );
        sign_approval(&statement, "d1", vrc, &guardian.dev()).unwrap()
    }

    /// The in-person nonce this person's recovering device shows `guardian`.
    pub fn nonce_for(&self, guardian: &Person) -> String {
        salt_of(&format!("nonce {} {}", self.label, guardian.label))
    }

    /// A credential between this person and `other`, made now: both `d1` keys signed at the
    /// heads their logs hold, at `issued_ms`.
    pub fn vrc_with(&self, other: &Person, issued_ms: u64) -> Vrc {
        let (a, b) = if self.did() < other.did() {
            (self, other)
        } else {
            (other, self)
        };
        let terms = VrcTerms {
            a: a.did(),
            b: b.did(),
            context: "friends".into(),
            issued_ms,
            nonce: salt_of(&format!("vrc {} {}", a.label, b.label)),
            key_a: "d1".into(),
            key_b: "d1".into(),
            kel_a: a.chain.head().hash,
            kel_b: b.chain.head().hash,
        };
        let sig_a = sign_terms(&terms, &a.dev()).unwrap();
        let sig_b = sign_terms(&terms, &b.dev()).unwrap();
        Vrc::from_parts(&terms, sig_a, sig_b).unwrap()
    }

    /// The head of this person's log, as an approval names it.
    pub fn guardian_head(&self) -> GuardianHead {
        let head = self.chain.head();
        GuardianHead {
            seq: head.seq,
            hash: head.hash.clone(),
        }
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

    /// The `recover` event with `policy` and `approvals`, signed by the new master. It lists the
    /// nonces of the approvals, the recovering device's.
    pub fn recover_event(&self, policy: &GuardianPolicy, approvals: Vec<Approval>) -> Event {
        let nonces = approvals.iter().map(|a| a.nonce.clone()).collect();
        self.recover_event_with(policy, nonces, approvals)
    }

    /// The `recover` event with `policy`, the issued `nonces` and `approvals`.
    pub fn recover_event_with(
        &self,
        policy: &GuardianPolicy,
        nonces: Vec<String>,
        approvals: Vec<Approval>,
    ) -> Event {
        let (new, next) = self.recovery_target();
        build::recover(&self.chain, policy, &new, next, nonces, approvals).unwrap()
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
    match fold_json_with(events, &ChainLookup::over(&chains)) {
        Ok(_) => Value::Null,
        Err(e) => error_code(&e),
    }
}

/// What the `guard.json` file holds: the log `incept, add, guard`.
pub fn build_guard_vector() -> Value {
    let world = World::new();
    let chain = &world.owner.chain;
    // The 12 words rotate and name another policy in the same event: it replaces the hash at once.
    let mut rotated = world.owner.clone();
    let mut other = world.policy.clone();
    other.threshold = 3;
    rotated.rotate_guarding(&[], &other);
    json!({
        "rotateWithRecovery": {
            "description": "The same log, then a format-2 rotate by the committed next key that carries recovery: the policy hash is replaced at once. The same rotate without recovery keeps the hash.",
            "events": rotated.json(),
            "hashes": rotated.chain.hashes(),
            "policy": serde_json::to_value(&other).unwrap(),
            "policyHash": ad4m_identity_core::policy_hash(&other).unwrap(),
            "state": serde_json::to_value(rotated.chain.state()).unwrap(),
        },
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
    let chain = fold_json_with(&accepted, &ChainLookup::over(&chains(&logs))).unwrap();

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

    // a guardian key that the guardian had revoked when it approved
    let mut revoked = g[2].clone();
    // the revoke has a `since` after the credential: one without it ends the credential too
    revoked.revoke_since(&["d1"], VRC_ISSUED_MS + 1);
    let mut revoked_logs = logs.clone();
    revoked_logs.insert(revoked.did(), revoked.json());
    let late = world.owner.approvals(&[&g[0]], &mk(&new), &next);
    let mut late_approvals = late;
    late_approvals.push(world.owner.approval(&revoked, &mk(&new), &next));
    late_approvals.sort_by(|a, b| a.guardian.cmp(&b.guardian));
    let after_revoke = world.owner.recover_event(&world.policy, late_approvals);
    cases.push((
        "a guardian key that the guardian had revoked at the head the approval names",
        with_last(&after_revoke),
        revoked_logs.clone(),
    ));

    // an approval that names a head that is not in the guardian's log
    let mut wrong_head = world.owner.approvals(&[&g[0], &g[2]], &mk(&new), &next);
    let idx = wrong_head
        .iter()
        .position(|a| a.guardian == g[2].did())
        .unwrap();
    let mut other = g[2].guardian_head();
    other.hash = ad4m_identity_core::event_hash(&good).unwrap();
    wrong_head[idx] = world.owner.approval_at(&g[2], &other, &mk(&new), &next);
    let not_in_log = world.owner.recover_event(&world.policy, wrong_head);
    cases.push((
        "an approval that names a head that is not in the guardian log",
        with_last(&not_in_log),
        logs.clone(),
    ));

    // fewer approvals than the threshold
    let below = world.recover_by(&[0]);
    cases.push((
        "one approval of two needed",
        with_last(&below),
        logs.clone(),
    ));

    // a guardian key revoked after the head the approval names: the approval holds
    let mut later_logs = logs.clone();
    later_logs.insert(revoked.did(), revoked.json());
    let also_accepted = vec![json!({
        "name": "a guardian key revoked after the head the approval names",
        "events": accepted,
        "guardians": later_logs,
    })];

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
        "alsoAccepted": also_accepted,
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
    // A rotate with `recovery` replaces the hash; the file's state says which.
    let rot = &file["rotateWithRecovery"];
    let events: Vec<Value> = serde_json::from_value(rot["events"].clone()).unwrap();
    let rotated = fold_json(&events).unwrap();
    assert_eq!(
        serde_json::to_value(rotated.hashes()).unwrap(),
        rot["hashes"]
    );
    assert_eq!(serde_json::to_value(rotated.state()).unwrap(), rot["state"]);
    let policy: GuardianPolicy = serde_json::from_value(rot["policy"].clone()).unwrap();
    assert_eq!(
        rotated.state().recovery.as_ref().unwrap(),
        &ad4m_identity_core::policy_hash(&policy).unwrap()
    );
    assert_eq!(json!(rotated.state().recovery), rot["policyHash"]);
    assert_ne!(rotated.state().recovery, chain.state().recovery);
    assert_eq!(events.last().unwrap()["op"], "rotate");
    assert_eq!(events.last().unwrap()["recovery"], rot["policyHash"]);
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
    let chain = fold_json_with(&events, &ChainLookup::over(&chains(&logs))).unwrap();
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
    for case in file["alsoAccepted"].as_array().unwrap() {
        let events: Vec<Value> = serde_json::from_value(case["events"].clone()).unwrap();
        let logs = guardian_logs(&case["guardians"]);
        assert_eq!(outcome(&events, &logs), Value::Null, "{}", case["name"]);
    }
    for case in file["refused"].as_array().unwrap() {
        let events: Vec<Value> = serde_json::from_value(case["events"].clone()).unwrap();
        let logs = guardian_logs(&case["guardians"]);
        assert_eq!(outcome(&events, &logs), case["error"], "{}", case["name"]);
        assert_ne!(case["error"], Value::Null, "{}", case["name"]);
    }
}

// ---- helpers of the rule tests (`recover_rules.rs`, `recover.rs`) ------------------------------

use ad4m_identity_core::{verify_recover, ChainError, FoldError, Op};

pub fn policy_error(e: ChainError<FoldError>) -> FoldError {
    match e {
        ChainError::Policy(e) => e,
        other => panic!("not a policy error: {other:?}"),
    }
}

/// The structure rules only: the raw chain of the log, as a store appends.
pub fn structure(owner: &Person, event: &Event) -> Result<KelChain, FoldError> {
    let mut chain = owner.chain.clone();
    chain
        .append(&KelPolicy, event)
        .map(|_| chain)
        .map_err(policy_error)
}

/// The structure rules, then the approvals against the guardians' logs.
pub fn checked(
    owner: &Person,
    logs: &BTreeMap<String, KelChain>,
    event: &Event,
) -> Result<KelChain, FoldError> {
    let chain = structure(owner, event)?;
    verify_recover(&chain, &ChainLookup::over(logs))?;
    Ok(chain)
}

pub fn events_with(owner: &Person, last: &Event) -> Vec<Event> {
    let mut events = owner.events.clone();
    events.push(last.clone());
    events
}

/// `event` with its op changed by `f`, signed again by the new master (as `recover` is).
pub fn changed(owner: &Person, honest: &Event, f: impl FnOnce(&mut Op)) -> Event {
    let mut event = honest.clone();
    f(&mut event.op);
    event.proof.clear();
    let id = owner.chain.state().next_master_id();
    let (new, _) = owner.recovery_target();
    build::cosign(&mut event, &id, &new).unwrap();
    event
}

pub fn with_approvals(owner: &Person, honest: &Event, f: impl FnOnce(&mut Vec<Approval>)) -> Event {
    changed(owner, honest, |op| match op {
        Op::Recover { approvals, .. } => f(approvals),
        _ => unreachable!(),
    })
}

/// An owner `ada` that committed to `policy` (the same DID as the world's owner).
pub fn guarded_by(policy: &GuardianPolicy) -> Person {
    let mut owner = Person::new("ada");
    owner.add_device();
    owner.guard(policy);
    owner
}

/// An X25519 multikey for a device key that a test adds late.
pub fn format2_enc() -> String {
    ad4m_identity_core::encode_x25519_multikey(&{
        let mut key = ad4m_hash_chain::sha256(b"enc late");
        key[31] &= 0x7f;
        key
    })
}
