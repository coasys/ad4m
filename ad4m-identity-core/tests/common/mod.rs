//! Fixtures for the key-log tests: fixed keys, a log builder on the `build` module, the crafted
//! refusal cases, and the shared-vector builders and checkers.
#![allow(dead_code)]

use ad4m_hash_chain::{encode_ed25519_multikey, sha256, verify_proof};
use ad4m_identity_core::build::{self, Signer};
use ad4m_identity_core::domain::{LABELS, SIGNING_DOMAINS};
use ad4m_identity_core::inbox::{
    check_payload, open, payload_signing_bytes, pre_address, pre_auth_signing_bytes, seal,
    seal_info, sign_payload, sign_pre_auth, verify_pre_auth, Accept, InboxAddress, InboxBody,
    InboxPayload, PreInboxAuth,
};
use ad4m_identity_core::link::{
    check_add, check_reveal, check_secret, claim_body, claim_secret, claim_view, decode_secret,
    make_claim, match_code, match_input, offer_commit, offer_signing_bytes, sign_offer,
    verify_claim, verify_offer, Claim, ClaimView, CodeChain, DeviceString, MatchPath, Offer,
    OfferKind, OfferString, Scanned, ShownBy, SignedBy, SignedOffer, CLAIM_DOMAIN, OFFER_TTL_S,
};
use ad4m_identity_core::record::{
    attest_recovery_key, attestation_signing_bytes, check_sealed, envelope_hash,
    envelope_signing_bytes, held_master, open_record, record_aad, recovery_of, seal_record,
    sign_receipt, verify_receipt, wrap_info, DeviceEntry, DeviceKind, HolderFact, HoldsMaster,
    PendingRevocation, PrivateRecord, RecordReceipt, RevocationReason, SealedRecord, Seen, VaultId,
    Writer,
};
use ad4m_identity_core::requests::{check_post, DeviceRequestBody, PostedRequest, REQUEST_TTL_S};
use ad4m_identity_core::{
    commitment, derive_scid, did_document, encode_x25519_multikey, error_code, event_hash, fold,
    fold_json, pow, signing_bytes, verify_signed, DeviceKey, Event, FoldError, KelChain, KelPolicy,
    KeyLife, Multikey, Op, KEL_DOMAIN,
};
use ad4m_identity_core::{
    sign_pass, sign_request, verify_header, Expected, MembranePass, MembraneRequest,
};
use ad4m_identity_core::{x25519_multikey_of, X25519Secret};
use ed25519_dalek::SigningKey;
use serde_json::{json, Value};

/// A key from a label: `sha256(label)` as the Ed25519 secret.
pub fn sk(label: &str) -> SigningKey {
    SigningKey::from_bytes(&sha256(label.as_bytes()))
}

pub fn mk(key: &SigningKey) -> Multikey {
    encode_ed25519_multikey(key.verifying_key().as_bytes())
}

/// An X25519 multikey from a label: `sha256("enc <label>")` with the top bit cleared, which makes
/// it a canonical u-coordinate of the same key.
pub fn enc(label: &str) -> Multikey {
    let mut key = sha256(format!("enc {label}").as_bytes());
    key[31] &= 0x7f;
    encode_x25519_multikey(&key)
}

pub fn master(n: u32) -> SigningKey {
    sk(&format!("master {n}"))
}

/// `salt_n` as the log carries it: base58btc of 16 bytes.
pub fn salt(n: u32) -> String {
    bs58::encode(&sha256(format!("salt {n}").as_bytes())[..16]).into_string()
}

/// The commitment to master *n*.
pub fn next(n: u32) -> String {
    commitment(&mk(&master(n)), &salt(n))
}

/// The secret of device key `d<n>`.
pub fn dev(n: u32) -> SigningKey {
    sk(&format!("device {n}"))
}

pub fn device(n: u32, life: KeyLife) -> DeviceKey {
    DeviceKey {
        id: format!("d{n}"),
        sign: mk(&dev(n)),
        enc: enc(&format!("d{n}")),
        life,
    }
}

fn id_number(id: &str) -> u32 {
    id[1..].parse().unwrap()
}

/// Signs `event` as `key_id` with `key` (no checks).
pub fn sign(event: &mut Event, key_id: &str, key: &SigningKey) {
    build::cosign(event, key_id, key).unwrap();
}

/// Event #0 listing `devices`, signed by master 0 and each listed device; next = commitment to master 1.
pub fn incept_event(devices: Vec<DeviceKey>) -> Event {
    let ids: Vec<String> = devices.iter().map(|d| d.id.clone()).collect();
    let mut event = build::incept_human(&master(0), next(1), devices).unwrap();
    for id in ids {
        sign(&mut event, &id, &dev(id_number(&id)));
    }
    event
}

/// A valid log built on the `build` module, with its chain.
pub struct Log {
    pub events: Vec<Event>,
    pub chain: KelChain,
    /// The number of the current master key.
    pub n: u32,
}

impl Log {
    pub fn incept(devices: Vec<DeviceKey>) -> Log {
        let event = incept_event(devices);
        let chain = fold(std::slice::from_ref(&event)).unwrap();
        Log {
            events: vec![event],
            chain,
            n: 0,
        }
    }

    /// One standing device key `d1`.
    pub fn new() -> Log {
        Log::incept(vec![device(1, KeyLife::Standing)])
    }

    pub fn seq(&self) -> u64 {
        self.chain.head().seq
    }

    pub fn push(&mut self, event: Event) {
        self.chain.append(&KelPolicy, &event).unwrap();
        self.events.push(event);
    }

    pub fn try_push(&self, event: &Event) -> Result<(), ad4m_identity_core::ChainError<FoldError>> {
        let mut chain = self.chain.clone();
        chain.append(&KelPolicy, event).map(|_| ())
    }

    /// The `add` of the next device key with `life`, signed by the current master (not appended).
    pub fn add_event(&self, life: KeyLife) -> Event {
        let id = self.chain.state().next_device_id();
        let key = device(id_number(&id), life);
        let mut event = build::add_unsigned(&self.chain, key, "offer-1", "z3coSig").unwrap();
        let id = self.chain.state().current_master().unwrap().id.clone();
        sign(&mut event, &id, &master(self.n));
        event
    }

    /// Appends the `add` of `key`, signed by the current master.
    pub fn add_key(&mut self, key: DeviceKey) {
        let mut event = build::add_unsigned(&self.chain, key, "offer-1", "z3coSig").unwrap();
        let id = self.chain.state().current_master().unwrap().id.clone();
        sign(&mut event, &id, &master(self.n));
        self.push(event);
    }

    pub fn add(&mut self, life: KeyLife) -> String {
        let id = self.chain.state().next_device_id();
        let event = self.add_event(life);
        self.push(event);
        id
    }

    pub fn revoke(&mut self, ids: &[&str]) {
        let ids: Vec<String> = ids.iter().map(|s| s.to_string()).collect();
        let event = build::revoke(&self.chain, &master(self.n), &ids, None).unwrap();
        self.push(event);
    }

    /// A `revoke` with a `since`, signed by the current master key.
    pub fn revoke_since(&mut self, ids: &[&str], since: u64) {
        let ids: Vec<String> = ids.iter().map(|s| s.to_string()).collect();
        let event = build::revoke(&self.chain, &master(self.n), &ids, Some(since)).unwrap();
        self.push(event);
    }

    /// An `unlink` of `id` signed by the current master key.
    pub fn unlink(&mut self, id: &str) {
        let event = build::unlink(&self.chain, &master(self.n), &id.to_string()).unwrap();
        self.push(event);
    }

    /// The `rotate` to master n+1 (not appended), dropping (unlinking) the keys `unlink`;
    /// `end` commits to nothing.
    pub fn rotate_event(&self, unlink: &[&str], end: bool) -> Event {
        let n = self.n + 1;
        let ids: Vec<String> = unlink.iter().map(|s| s.to_string()).collect();
        let next_commitment = if end { None } else { Some(next(n + 1)) };
        build::rotate(&self.chain, &master(n), &salt(n), next_commitment, &ids).unwrap()
    }

    pub fn rotate(&mut self, unlink: &[&str], end: bool) {
        let event = self.rotate_event(unlink, end);
        self.push(event);
        self.n += 1;
    }

    /// The events as JSON.
    pub fn json(&self) -> Vec<Value> {
        self.events.iter().map(json).collect()
    }
}

impl Default for Log {
    fn default() -> Self {
        Log::new()
    }
}

pub fn json(event: &Event) -> Value {
    serde_json::to_value(event).unwrap()
}

/// The log of the vectors: every op, every key life.
pub fn vector_log() -> Log {
    let mut log = Log::incept(vec![
        device(1, KeyLife::Standing),
        device(2, KeyLife::Standing),
    ]);
    log.add(KeyLife::Bot); // d3, seq 1
    log.unlink("d2"); // seq 2
    log.revoke_since(&["d2"], 1_700_000_000_000); // seq 3
    log.rotate(&["d1"], false); // seq 4: m1
    log.add(KeyLife::Standing); // d4, seq 5
    log.rotate(&[], true); // seq 6: m2, end
    log
}

/// One crafted refusal: the events and the error code that `fold_json` must give.
pub struct Case {
    pub name: &'static str,
    pub rule: &'static str,
    pub events: Vec<Value>,
    pub error: Value,
}

fn policy(reason: &str) -> Value {
    json!({"code": "policy", "reason": reason})
}

fn format(name: &str) -> Value {
    json!({"code": "policy", "reason": "Format", "format": name})
}

/// The incept and one later event, as JSON, with `edit` applied to the later one.
fn with_second(log: &Log, second: &Event, edit: impl FnOnce(&mut Value)) -> Vec<Value> {
    let mut events = log.json();
    let mut value = json(second);
    edit(&mut value);
    events.push(value);
    events
}

fn incept_json(edit: impl FnOnce(&mut Value)) -> Vec<Value> {
    let mut value = json(&incept_event(vec![device(1, KeyLife::Standing)]));
    edit(&mut value);
    vec![value]
}

/// A `next` that is not a multihash: `-` is not a base58btc character.
const NOT_A_HASH: &str = "not-a-multihash";

/// Every refusal case of the format spec, one per rule.
pub fn refusal_cases() -> Vec<Case> {
    let base = Log::new();
    let add = base.add_event(KeyLife::Standing);
    let mut cases = Vec::new();
    let mut case = |name, rule, events, error| {
        cases.push(Case {
            name,
            rule,
            events,
            error,
        })
    };

    case(
        "unknown op",
        "10",
        with_second(&base, &add, |v| v["op"] = json!("merge")),
        format("UnknownOp"),
    );
    case(
        "unknown field",
        "10",
        incept_json(|v| v["name"] = json!("Alice's laptop")),
        format("UnknownField"),
    );
    case(
        "unknown device-key field",
        "10",
        with_second(&base, &add, |v| v["add"][0]["model"] = json!("phone")),
        format("UnknownField"),
    );
    case(
        "float",
        "10",
        incept_json(|v| v["seq"] = json!(1.5)),
        format("Float"),
    );
    case(
        "big integer",
        "10",
        incept_json(|v| v["seq"] = json!(9_007_199_254_740_992u64)),
        format("BigInteger"),
    );
    case(
        "group",
        "10",
        incept_json(|v| v["kind"] = json!("group")),
        format("UnsupportedKind"),
    );
    case(
        "other format",
        "10",
        incept_json(|v| v["format"] = json!("coasys/2")),
        format("Version"),
    );
    case(
        "empty proof array",
        "10",
        incept_json(|v| v["proof"] = json!([])),
        format("NotCanonical"),
    );
    case(
        "event too large",
        "10",
        with_second(&base, &add, |v| {
            v["offer"] = json!("x".repeat(ad4m_identity_core::EVENT_MAX_BYTES))
        }),
        format("TooLarge"),
    );
    case(
        "a bot key carries no scope",
        "8",
        with_second(&base, &add, |v| {
            v["add"][0]["kind"] = json!("bot");
            v["add"][0]["expires"] = json!(1_800_000_000u64)
        }),
        format("UnknownField"),
    );
    case(
        "wrong prev",
        "1",
        with_second(&base, &add, |v| {
            v["prev"] = json!(commitment("x", "y"));
        }),
        json!({"code": "prev"}),
    );
    case(
        "wrong seq",
        "1",
        with_second(&base, &add, |v| v["seq"] = json!(2)),
        json!({"code": "seq"}),
    );

    // Typed events, each signed as the rules ask but for the rule it breaks.
    let typed = |events: &[Event]| events.iter().map(json).collect::<Vec<_>>();
    let first = base.events[0].clone();

    let mut wrong_scid = add.clone();
    wrong_scid.scid = commitment("other", "log");
    wrong_scid.proof.clear();
    sign(&mut wrong_scid, "m0", &master(0));
    case(
        "other scid",
        "2",
        typed(&[first.clone(), wrong_scid]),
        json!({"code": "wrong-chain"}),
    );

    let mut forged_scid = first.clone();
    forged_scid.scid = commitment("not", "derived");
    forged_scid.proof.clear();
    sign(&mut forged_scid, "m0", &master(0));
    sign(&mut forged_scid, "d1", &dev(1));
    case(
        "scid not derived",
        "2",
        typed(&[forged_scid]),
        format("Scid"),
    );

    let mut not_incept = add.clone();
    not_incept.seq = 0;
    not_incept.prev = None;
    case(
        "first event not an incept",
        "2",
        typed(&[not_incept]),
        format("NotIncept"),
    );

    let mut d2_first =
        build::incept_unsigned(&mk(&master(0)), next(1), vec![device(2, KeyLife::Standing)])
            .unwrap();
    sign(&mut d2_first, "m0", &master(0));
    sign(&mut d2_first, "d2", &dev(2));
    case(
        "out-of-order key id",
        "6",
        typed(&[d2_first]),
        policy("KeyIdOrder"),
    );

    let mut dup = build::incept_unsigned(
        &mk(&master(0)),
        next(1),
        vec![DeviceKey {
            id: "d1".into(),
            sign: mk(&master(0)),
            enc: enc("dup"),
            life: KeyLife::Standing,
        }],
    )
    .unwrap();
    sign(&mut dup, "m0", &master(0));
    case("duplicate key", "7", typed(&[dup]), policy("DuplicateKey"));

    let mut bot_incept =
        build::incept_unsigned(&mk(&master(0)), next(1), vec![device(1, KeyLife::Bot)]).unwrap();
    sign(&mut bot_incept, "m0", &master(0));
    sign(&mut bot_incept, "d1", &dev(1));
    case(
        "bot in incept",
        "8",
        typed(&[bot_incept]),
        policy("BotInIncept"),
    );

    let mut two = build::add_unsigned(&base.chain, device(2, KeyLife::Standing), "o", "c").unwrap();
    if let Op::Add { add, .. } = &mut two.op {
        add.push(device(3, KeyLife::Standing));
    }
    sign(&mut two, "m0", &master(0));
    case(
        "add with two keys",
        "4",
        typed(&[first.clone(), two]),
        policy("AddNotOne"),
    );

    let mut x_sign = build::add_unsigned(
        &base.chain,
        DeviceKey {
            id: "d2".into(),
            sign: enc("as-sign"),
            enc: enc("d2"),
            life: KeyLife::Standing,
        },
        "o",
        "c",
    )
    .unwrap();
    sign(&mut x_sign, "m0", &master(0));
    case(
        "X25519 key as a signing key",
        "10",
        typed(&[first.clone(), x_sign]),
        policy("UnsupportedKeyType"),
    );

    let mut p256 = vec![0x80, 0x24];
    p256.extend_from_slice(&[2u8; 33]);
    let passkey = format!("z{}", bs58::encode(p256).into_string());
    let mut passkey_add = build::add_unsigned(
        &base.chain,
        DeviceKey {
            id: "d2".into(),
            sign: passkey,
            enc: enc("d2"),
            life: KeyLife::Standing,
        },
        "o",
        "c",
    )
    .unwrap();
    sign(&mut passkey_add, "m0", &master(0));
    case(
        "P-256 passkey key",
        "10",
        typed(&[first.clone(), passkey_add]),
        policy("UnsupportedKeyType"),
    );

    let mut no_cosign = first.clone();
    no_cosign.proof.truncate(1);
    case(
        "incept without the device's proof",
        "4",
        typed(&[no_cosign]),
        policy("MissingProof"),
    );

    let mut by_device =
        build::add_unsigned(&base.chain, device(2, KeyLife::Standing), "o", "c").unwrap();
    sign(&mut by_device, "d1", &dev(1));
    case(
        "add signed by a device key",
        "4",
        typed(&[first.clone(), by_device]),
        policy("MissingProof"),
    );

    let mut forged =
        build::add_unsigned(&base.chain, device(2, KeyLife::Standing), "o", "c").unwrap();
    sign(&mut forged, "m0", &dev(1));
    case(
        "add with a forged master proof",
        "3",
        typed(&[first.clone(), forged]),
        policy("BadProof"),
    );

    let mut other_domain =
        build::add_unsigned(&base.chain, device(2, KeyLife::Standing), "o", "c").unwrap();
    let mut proof = build::proof_config(&other_domain, "m0");
    proof.domain = "coasys:link".into();
    let input = ad4m_hash_chain::signing_input(&other_domain, &proof).unwrap();
    proof.proof_value = ad4m_hash_chain::encode_proof_value(&master(0).sign(&input));
    other_domain.proof.push(proof);
    case(
        "proof in another domain",
        "3",
        typed(&[first.clone(), other_domain]),
        policy("BadProof"),
    );

    let mut extra = add.clone();
    sign(&mut extra, "d1", &dev(1));
    case(
        "an extra proof by a device key",
        "4",
        typed(&[first.clone(), extra]),
        policy("BadProof"),
    );

    let unknown = build::revoke(&base.chain, &master(0), &["d9".to_string()], None).unwrap();
    case(
        "revoke of an unknown key",
        "4",
        typed(&[first.clone(), unknown]),
        policy("UnknownKey"),
    );

    let mut revoked = Log::new();
    revoked.revoke(&["d1"]);
    let again = build::revoke(&revoked.chain, &master(0), &["d1".to_string()], None).unwrap();
    let mut events = revoked.events.clone();
    events.push(again);
    case("revoke twice", "4", typed(&events), policy("RevokedKey"));

    let unlink_master = build::unlink(&base.chain, &master(0), &"m0".to_string()).unwrap();
    case(
        "unlink of a master key",
        "16",
        typed(&[first.clone(), unlink_master]),
        policy("UnknownKey"),
    );

    let mut unlinked = Log::new();
    unlinked.unlink("d1");
    let again = build::unlink(&unlinked.chain, &master(0), &"d1".to_string()).unwrap();
    let mut events = unlinked.events.clone();
    events.push(again);
    case("unlink twice", "16", typed(&events), policy("UnlinkedKey"));

    let mut events = unlinked.events.clone();
    events.push(unlinked.rotate_event(&["d1"], false));
    case(
        "rotate unlinking a key already unlinked",
        "16",
        typed(&events),
        policy("UnlinkedKey"),
    );

    let mut events = revoked.events.clone();
    events.push(revoked.rotate_event(&["d1"], false));
    case(
        "rotate unlinking a revoked key",
        "16",
        typed(&events),
        policy("RevokedKey"),
    );

    let mut by_other = Log::new();
    by_other.add(KeyLife::Standing);
    let mut unlink_by_d2 = build::unlink_unsigned(&by_other.chain, &"d1".to_string()).unwrap();
    sign(&mut unlink_by_d2, "d2", &dev(2));
    let mut events = by_other.events.clone();
    events.push(unlink_by_d2);
    case(
        "unlink signed by another device",
        "16",
        typed(&events),
        policy("MissingProof"),
    );

    let mut wrong_salt =
        build::rotate_unsigned(&base.chain, &mk(&master(1)), &salt(2), Some(next(2)), &[]).unwrap();
    sign(&mut wrong_salt, "m1", &master(1));
    case(
        "rotate with a wrong salt",
        "5",
        typed(&[first.clone(), wrong_salt]),
        policy("NextMismatch"),
    );

    // A salt that is not base58btc of 16 bytes is refused before the commitment is checked.
    let mut empty_salt =
        build::rotate_unsigned(&base.chain, &mk(&master(1)), "", Some(next(2)), &[]).unwrap();
    sign(&mut empty_salt, "m1", &master(1));
    case(
        "rotate with a salt that is not 16 bytes of base58btc",
        "5",
        typed(&[first.clone(), empty_salt]),
        format("BadSalt"),
    );

    // Each of these would fold without its check: the rest of the event is signed and valid.
    let mut bad_next = build::incept_unsigned(
        &mk(&master(0)),
        NOT_A_HASH.into(),
        vec![device(1, KeyLife::Standing)],
    )
    .unwrap();
    sign(&mut bad_next, "m0", &master(0));
    sign(&mut bad_next, "d1", &dev(1));
    case(
        "incept whose next is not a multihash",
        "2",
        typed(&[bad_next]),
        format("BadHash"),
    );

    let mut bad_rotate_next = build::rotate_unsigned(
        &base.chain,
        &mk(&master(1)),
        &salt(1),
        Some(NOT_A_HASH.into()),
        &[],
    )
    .unwrap();
    sign(&mut bad_rotate_next, "m1", &master(1));
    case(
        "rotate whose next is not a multihash",
        "5",
        typed(&[first.clone(), bad_rotate_next]),
        format("BadHash"),
    );

    let mut empty_revoke = build::revoke_unsigned(&base.chain, &[], None).unwrap();
    sign(&mut empty_revoke, "m0", &master(0));
    case(
        "revoke of no key",
        "4",
        typed(&[first.clone(), empty_revoke]),
        format("EmptyRevoke"),
    );

    let mut ended = Log::new();
    ended.rotate(&[], true);
    assert_eq!(
        build::revoke_unsigned(&ended.chain, &["d1".to_string()], None).unwrap_err(),
        build::BuildError::Ended,
        "the builder refuses to build on an ended log"
    );
    let mut late = Event {
        format: ad4m_identity_core::FORMAT.into(),
        scid: ended.chain.id().clone(),
        seq: 2,
        prev: Some(ended.chain.head().hash.clone()),
        op: Op::Revoke {
            revoke: vec!["d1".into()],
            since: None,
        },
        proof: Vec::new(),
    };
    sign(&mut late, "m1", &master(1));
    let mut events = ended.events.clone();
    events.push(late);
    case("event after the end", "9", typed(&events), policy("Ended"));

    let mut second_incept = incept_event(vec![device(1, KeyLife::Standing)]);
    second_incept.seq = 1;
    second_incept.scid = first.scid.clone();
    second_incept.prev = Some(base.chain.head().hash.clone());
    case(
        "incept after #0",
        "2",
        typed(&[first.clone(), second_incept]),
        format("InceptAfterGenesis"),
    );

    cases
}

/// One crafted refusal given as text, for what a JSON value cannot hold: the event texts and
/// the error code that parsing each with `Event::from_json_text` and folding must give.
pub struct TextCase {
    pub name: &'static str,
    pub rule: &'static str,
    pub events: Vec<String>,
    pub error: Value,
}

/// The refusal cases that only text can carry.
pub fn text_refusal_cases() -> Vec<TextCase> {
    let base = Log::new();
    let text = base.events[0].to_canonical_json().unwrap();
    let member = format!("\"next\":\"{}\"", next(1));
    assert!(text.contains(&member));
    // A parser that keeps the last member reads the signed incept; one that keeps the first
    // reads another `next`.
    let twice = text.replacen(&member, &format!("\"next\":\"{}\",{member}", next(2)), 1);
    vec![TextCase {
        name: "duplicate member name",
        rule: "10",
        events: vec![twice],
        error: format("DuplicateMember"),
    }]
}

/// Parses each text with `Event::from_json_text`, then folds: the error code of the first refusal.
pub fn fold_texts(texts: &[String]) -> Option<Value> {
    let events: Result<Vec<Event>, FoldError> =
        texts.iter().map(|t| Event::from_json_text(t)).collect();
    let err = match events {
        Ok(events) => ad4m_identity_core::fold(&events).err()?,
        Err(e) => ad4m_identity_core::ChainError::Policy(e),
    };
    Some(pinned(&error_code(&err)))
}

/// The `{code, reason, format}` part of an error code that vectors pin.
pub fn pinned(code: &Value) -> Value {
    let mut out = serde_json::Map::new();
    for key in ["code", "reason", "format"] {
        if let Some(v) = code.get(key) {
            out.insert(key.into(), v.clone());
        }
    }
    Value::Object(out)
}

pub fn hex(bytes: &[u8]) -> String {
    bytes.iter().map(|b| format!("{b:02x}")).collect()
}

fn unhex(text: &str) -> Vec<u8> {
    (0..text.len())
        .step_by(2)
        .map(|i| u8::from_str_radix(&text[i..i + 2], 16).unwrap())
        .collect()
}

pub const VECTOR_NAMES: &[&str] = &[
    "log",
    "fold",
    "proofs",
    "commitment",
    "pow",
    "domains",
    "membrane",
    "link",
    "document",
    "devices",
];

/// The fixed entropy of the words vector.
pub const WORDS_ENTROPY: [u8; 16] = [
    0x7f, 0x3a, 0x91, 0x0c, 0x5e, 0x22, 0xd4, 0x86, 0x19, 0xab, 0x40, 0xee, 0x63, 0x08, 0xc7, 0x5d,
];

/// Builds every vector file from the fixtures. Needs the `words` feature for `commitment`.
#[cfg(feature = "words")]
pub fn build_vectors() -> Vec<(&'static str, Value)> {
    vec![
        ("log", build_log()),
        ("fold", build_fold()),
        ("proofs", build_proofs()),
        ("commitment", build_commitment()),
        ("pow", build_pow()),
        ("domains", build_domains()),
        ("membrane", build_membrane()),
        ("link", build_link()),
        ("document", build_document()),
        ("devices", build_devices()),
    ]
}

fn build_log() -> Value {
    let log = vector_log();
    let state = log.chain.state();
    let mut validity = Vec::new();
    for key in ["m0", "m1", "m2", "d1", "d2", "d3", "d4"] {
        for seq in 0..=log.seq() {
            validity.push(json!({
                "key": key, "seq": seq,
                "validAt": state.key_valid_at(key, seq),
            }));
        }
    }
    json!({
        "description": "A valid log with every op and every key life; masters and salts from the test labels `master n` and `salt n`.",
        "scid": state.scid,
        "did": state.did,
        "events": log.json(),
        "hashes": log.chain.hashes(),
        "state": serde_json::to_value(state).unwrap(),
        "validity": validity,
    })
}

fn build_fold() -> Value {
    let cases: Vec<Value> = refusal_cases()
        .into_iter()
        .map(|c| {
            let got = match fold_json(&c.events) {
                Ok(_) => panic!("{} folds", c.name),
                Err(e) => pinned(&error_code(&e)),
            };
            assert_eq!(got, c.error, "{}", c.name);
            json!({"name": c.name, "rule": c.rule, "events": c.events, "error": c.error})
        })
        .collect();
    let text_cases: Vec<Value> = text_refusal_cases()
        .into_iter()
        .map(|c| {
            let got = fold_texts(&c.events).unwrap_or_else(|| panic!("{} folds", c.name));
            assert_eq!(got, c.error, "{}", c.name);
            json!({"name": c.name, "rule": c.rule, "events": c.events, "error": c.error})
        })
        .collect();
    json!({
        "description": "One invalid log per rule; `error` is the pinned part of the ChainErrorCode. In `textCases` each event is JSON text, parsed before the fold.",
        "cases": cases,
        "textCases": text_cases,
    })
}

fn build_proofs() -> Value {
    let log = vector_log();
    let state = log.chain.state();
    let mut cases = Vec::new();
    for event in &log.events {
        for proof in &event.proof {
            let key_id = proof.verification_method.rsplit('#').next().unwrap();
            let key = state.record(key_id).unwrap().sign.clone();
            let mut config = serde_json::to_value(build::proof_config(event, key_id)).unwrap();
            config.as_object_mut().unwrap().remove("proofValue");
            cases.push(json!({
                "name": format!("seq {} by {key_id}", event.seq),
                "event": json(event),
                "keyId": key_id,
                "key": key,
                "proof": proof,
                "signingInput": hex(&build::signing_input(event, key_id).unwrap()),
                "proofConfig": config,
                "configHash": hex(&sha256(ad4m_hash_chain::canonical_json(&config).unwrap().as_bytes())),
                "eventHash": event_hash(event).unwrap(),
                "result": "ok",
            }));
        }
    }
    // A tampered body, a wrong key and another domain.
    let event = &log.events[1];
    let proof = &event.proof[0];
    let mut tampered = event.clone();
    if let Op::Add { offer, .. } = &mut tampered.op {
        *offer = "offer-2".into();
    }
    cases.push(
        json!({"name": "tampered body", "event": json(&tampered), "keyId": "m0",
        "key": mk(&master(0)), "proof": proof, "result": "Signature"}),
    );
    cases.push(
        json!({"name": "wrong key", "event": json(event), "keyId": "m0",
        "key": mk(&master(1)), "proof": proof, "result": "Signature"}),
    );
    let mut linked = proof.clone();
    linked.domain = "coasys:link".into();
    cases.push(
        json!({"name": "other domain", "event": json(event), "keyId": "m0",
        "key": mk(&master(0)), "proof": linked, "result": "Domain"}),
    );
    json!({"description": "eddsa-jcs-2022 proofs of the log vector under the domain coasys:kel.", "cases": cases})
}

#[cfg(feature = "words")]
fn build_commitment() -> Value {
    use ad4m_identity_core::words;
    let w = words::from_entropy(&WORDS_ENTROPY);
    let seed = words::seed(&w);
    let masters: Vec<Value> = (0..4u32)
        .map(|n| {
            let key = words::master_key(&seed, n).unwrap();
            let (c, s) = words::next_commitment(&seed, n).unwrap();
            json!({"n": n, "path": format!("m/7133'/0'/{n}'"), "key": mk(&key),
                   "salt": s, "saltHex": hex(&words::salt(&seed, n)), "commitment": c})
        })
        .collect();
    let recovery = x25519_dalek::PublicKey::from(&words::recovery_secret(&seed));
    json!({
        "description": "BIP-39 words (empty passphrase), SLIP-0010 Ed25519 masters at m/7133'/0'/n', HKDF salts and commitments, the recovery key.",
        "entropy": hex(&WORDS_ENTROPY),
        "words": w.phrase(),
        "seed": hex(seed.as_bytes()),
        "masters": masters,
        "recoveryPublic": encode_x25519_multikey(recovery.as_bytes()),
    })
}

fn build_pow() -> Value {
    let scid = vector_log().chain.state().scid.clone();
    let cases: Vec<Value> = [8u8, 12, 16]
        .iter()
        .map(|&bits| {
            let p = pow::solve(&scid, bits);
            let nonce: [u8; 16] = bs58::decode(&p.nonce)
                .into_vec()
                .unwrap()
                .try_into()
                .unwrap();
            let hash = pow::pow_hash(&scid, &nonce);
            json!({"scid": scid, "bits": bits, "pow": p, "hash": hex(&hash),
                   "zeroBits": pow::leading_zero_bits(&hash)})
        })
        .collect();
    json!({"description": "sha256(\"coasys:pow\" ‖ scid ‖ nonce) with at least `bits` leading zero bits; the solver counts nonces from 0 as 16 big-endian bytes.", "cases": cases})
}

fn domain_value(domain: &str) -> Value {
    json!({"subject": domain, "seq": 3, "nested": {"b": [1, 2], "a": "ü"}})
}

fn build_domains() -> Value {
    let key = sk("domain signer");
    let cases: Vec<Value> = SIGNING_DOMAINS
        .iter()
        .filter(|d| d.name != KEL_DOMAIN)
        .map(|d| {
            let value = domain_value(d.name);
            let bytes = signing_bytes(d.name, &value).unwrap();
            let sig = build::sign_domain(d.name, &value, &key).unwrap();
            json!({"domain": d.name, "value": value, "key": mk(&key),
                   "signingBytes": String::from_utf8(bytes).unwrap(), "signature": hex(&sig)})
        })
        .collect();
    let refused: Vec<Value> = LABELS
        .iter()
        .map(|l| json!({"domain": l, "error": "Label"}))
        .chain([
            json!({"domain": KEL_DOMAIN, "error": "Scheme"}),
            json!({"domain": "coasys:lang-key", "error": "Unknown"}),
        ])
        .collect();
    json!({
        "description": "The domain-field scheme: Ed25519 over JCS(value + {\"domain\": d}). A signature verifies only under its own domain; labels and coasys:kel are refused.",
        "domains": SIGNING_DOMAINS.iter().map(|d| json!({"name": d.name, "owner": d.owner,
            "scheme": if d.name == KEL_DOMAIN { "data-integrity" } else { "domain-field" }})).collect::<Vec<_>>(),
        "labels": LABELS,
        "cases": cases,
        "refused": refused,
    })
}

/// Checks one vector file against the core.
pub fn check_vector_file(name: &str, file: &Value) {
    match name {
        "log" => check_log(file),
        "fold" => check_fold(file),
        "proofs" => check_proofs(file),
        "commitment" => check_commitment(file),
        "pow" => check_pow(file),
        "domains" => check_domains(file),
        "membrane" => check_membrane(file),
        "link" => check_link(file),
        "document" => check_document(file),
        "devices" => check_devices(file),
        other => panic!("unknown vector file {other}"),
    }
}

fn check_log(file: &Value) {
    let events: Vec<Value> = serde_json::from_value(file["events"].clone()).unwrap();
    let chain = fold_json(&events).unwrap();
    let typed: Vec<Event> = events
        .iter()
        .map(|v| serde_json::from_value(v.clone()).unwrap())
        .collect();
    assert_eq!(derive_scid(&typed[0]).unwrap(), file["scid"]);
    for (event, hash) in typed.iter().zip(file["hashes"].as_array().unwrap()) {
        assert_eq!(&event_hash(event).unwrap(), hash);
    }
    assert_eq!(
        serde_json::to_value(chain.hashes()).unwrap(),
        file["hashes"]
    );
    let state = chain.state();
    assert_eq!(state.did, file["did"]);
    assert_eq!(serde_json::to_value(state).unwrap(), file["state"]);
    for row in file["validity"].as_array().unwrap() {
        let key = row["key"].as_str().unwrap();
        let seq = row["seq"].as_u64().unwrap();
        assert_eq!(state.key_valid_at(key, seq), row["validAt"], "{row}");
    }
}

fn check_fold(file: &Value) {
    for case in file["cases"].as_array().unwrap() {
        let events: Vec<Value> = serde_json::from_value(case["events"].clone()).unwrap();
        let err = fold_json(&events)
            .err()
            .unwrap_or_else(|| panic!("{} folds", case["name"]));
        assert_eq!(pinned(&error_code(&err)), case["error"], "{}", case["name"]);
    }
    for case in file["textCases"].as_array().unwrap() {
        let texts: Vec<String> = serde_json::from_value(case["events"].clone()).unwrap();
        let got = fold_texts(&texts).unwrap_or_else(|| panic!("{} folds", case["name"]));
        assert_eq!(got, case["error"], "{}", case["name"]);
    }
}

fn check_proofs(file: &Value) {
    for case in file["cases"].as_array().unwrap() {
        let event: Event = serde_json::from_value(case["event"].clone()).unwrap();
        let proof: ad4m_identity_core::Proof =
            serde_json::from_value(case["proof"].clone()).unwrap();
        let key = case["key"].as_str().unwrap().to_string();
        let got = verify_proof(&event, &proof, &key, KEL_DOMAIN);
        match case["result"].as_str().unwrap() {
            "ok" => {
                got.unwrap_or_else(|e| panic!("{}: {e}", case["name"]));
                let key_id = case["keyId"].as_str().unwrap();
                assert_eq!(
                    hex(&build::signing_input(&event, key_id).unwrap()),
                    case["signingInput"]
                );
                assert_eq!(event_hash(&event).unwrap(), case["eventHash"]);
                let input = unhex(case["signingInput"].as_str().unwrap());
                assert_eq!(hex(&input[..32]), case["configHash"]);
                let config_jcs = ad4m_hash_chain::canonical_json(&case["proofConfig"]).unwrap();
                assert_eq!(hex(&sha256(config_jcs.as_bytes())), case["configHash"]);
                let mut body = case["event"].clone();
                body.as_object_mut().unwrap().remove("proof");
                let body_jcs = ad4m_hash_chain::canonical_json(&body).unwrap();
                assert_eq!(hex(&input[32..]), hex(&sha256(body_jcs.as_bytes())));
            }
            "Signature" => assert_eq!(
                got,
                Err(ad4m_hash_chain::ProofError::Signature),
                "{}",
                case["name"]
            ),
            "Domain" => assert!(
                matches!(got, Err(ad4m_hash_chain::ProofError::Domain { .. })),
                "{}",
                case["name"]
            ),
            other => panic!("unknown result {other}"),
        }
    }
}

fn check_commitment(file: &Value) {
    for m in file["masters"].as_array().unwrap() {
        assert_eq!(
            commitment(m["key"].as_str().unwrap(), m["salt"].as_str().unwrap()),
            m["commitment"]
        );
        assert_eq!(
            bs58::encode(unhex(m["saltHex"].as_str().unwrap())).into_string(),
            m["salt"]
        );
    }
    #[cfg(feature = "words")]
    {
        use ad4m_identity_core::words;
        let w = words::parse(file["words"].as_str().unwrap()).unwrap();
        let entropy: [u8; 16] = unhex(file["entropy"].as_str().unwrap()).try_into().unwrap();
        assert_eq!(words::from_entropy(&entropy).phrase(), w.phrase());
        let seed = words::seed(&w);
        assert_eq!(hex(seed.as_bytes()), file["seed"]);
        for m in file["masters"].as_array().unwrap() {
            let n = m["n"].as_u64().unwrap() as u32;
            assert_eq!(mk(&words::master_key(&seed, n).unwrap()), m["key"]);
            let (c, s) = words::next_commitment(&seed, n).unwrap();
            assert_eq!(c, m["commitment"]);
            assert_eq!(s, m["salt"]);
        }
        let recovery = x25519_dalek::PublicKey::from(&words::recovery_secret(&seed));
        assert_eq!(
            encode_x25519_multikey(recovery.as_bytes()),
            file["recoveryPublic"]
        );
    }
}

fn check_pow(file: &Value) {
    for case in file["cases"].as_array().unwrap() {
        let scid = case["scid"].as_str().unwrap();
        let bits = case["bits"].as_u64().unwrap() as u8;
        let p: pow::Pow = serde_json::from_value(case["pow"].clone()).unwrap();
        assert!(pow::check(scid, &p, bits));
        assert_eq!(pow::solve(scid, bits), p);
        let nonce: [u8; 16] = bs58::decode(&p.nonce)
            .into_vec()
            .unwrap()
            .try_into()
            .unwrap();
        let hash = pow::pow_hash(scid, &nonce);
        assert_eq!(hex(&hash), case["hash"]);
        let zeros = pow::leading_zero_bits(&hash);
        assert_eq!(zeros, case["zeroBits"].as_u64().unwrap() as u32);
        assert!(!pow::check(scid, &p, (zeros + 1) as u8));
    }
}

fn check_domains(file: &Value) {
    let names: Vec<&str> = SIGNING_DOMAINS.iter().map(|d| d.name).collect();
    let listed: Vec<&str> = file["domains"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| d["name"].as_str().unwrap())
        .collect();
    assert_eq!(names, listed);
    assert_eq!(serde_json::to_value(LABELS).unwrap(), file["labels"]);
    for case in file["cases"].as_array().unwrap() {
        let domain = case["domain"].as_str().unwrap();
        let value = &case["value"];
        let key = case["key"].as_str().unwrap();
        let sig = unhex(case["signature"].as_str().unwrap());
        assert_eq!(
            String::from_utf8(signing_bytes(domain, value).unwrap()).unwrap(),
            case["signingBytes"]
        );
        for other in &names {
            assert_eq!(
                verify_signed(other, value, key, &sig),
                *other == domain,
                "{domain} signature under {other}"
            );
        }
    }
    for refusal in file["refused"].as_array().unwrap() {
        let domain = refusal["domain"].as_str().unwrap();
        let err = signing_bytes(domain, &json!({"a": 1})).unwrap_err();
        let name = match err {
            ad4m_identity_core::DomainError::Label(_) => "Label",
            ad4m_identity_core::DomainError::Scheme(_) => "Scheme",
            ad4m_identity_core::DomainError::Unknown(_) => "Unknown",
            _ => "other",
        };
        assert_eq!(name, refusal["error"], "{domain}");
    }
}

// ----- Offers and claims -----

/// The fixed offer secret `s`.
pub fn link_secret() -> [u8; 32] {
    sha256(b"offer secret")
}

/// The fixed offer id: 16 bytes, base58btc.
pub fn link_offer_id() -> String {
    bs58::encode(&sha256(b"offer id")[..16]).into_string()
}

/// The time the link fixtures are issued at.
pub const LINK_NOW: u64 = 1_700_000_000;

/// An offer of `kind` on `log`'s identity, issued at [`LINK_NOW`], expiring 300 s later.
pub fn link_offer(log: &Log, kind: OfferKind) -> Offer {
    Offer {
        scid: log.chain.state().scid.clone(),
        offer_id: link_offer_id(),
        kind,
        commit: offer_commit(&link_secret()),
        expires: LINK_NOW + OFFER_TTL_S,
        device_key: None,
    }
}

/// The position of the current master at the head of `log`.
pub fn signed_by(log: &Log) -> SignedBy {
    let head = log.chain.head();
    SignedBy {
        key_id: log.chain.state().current_master().unwrap().id.clone(),
        kel_seq: head.seq,
        kel_hash: head.hash,
    }
}

/// The code chain of the fixed device string.
pub fn device_codes() -> CodeChain {
    CodeChain::new(sha256(b"device codes"))
}

/// `offer` signed by `log`'s current master at its head.
pub fn signed_offer(log: &Log, offer: Offer) -> SignedOffer {
    sign_offer(offer, signed_by(log), &master(log.n)).unwrap()
}

/// The claim of device key `d<n>` on the fixed offer.
pub fn link_claim(log: &Log, n: u32, can_keep_master: bool) -> Claim {
    make_claim(
        &log.chain.state().scid,
        &link_offer_id(),
        link_secret(),
        &dev(n),
        enc(&format!("d{n}")),
        can_keep_master,
        Some("Pixel 8".into()),
    )
    .unwrap()
}

fn build_link() -> Value {
    let log = Log::new();
    let scid = log.chain.state().scid.clone();
    let s = link_secret();
    let offer = signed_offer(&log, link_offer(&log, OfferKind::Device));
    let claim = link_claim(&log, 2, true);
    let view = claim_view(&claim, LINK_NOW + 10);
    let add = build::add_claimed(&log.chain, &master(0), &offer.offer, &view).unwrap();
    // A sign-in claim never says `canKeepMaster`.
    let browser_view = claim_view(&link_claim(&log, 2, false), LINK_NOW + 10);
    let browser_offer = signed_offer(&log, link_offer(&log, OfferKind::SignIn));
    let browser_add =
        build::add_claimed(&log.chain, &master(0), &browser_offer.offer, &browser_view).unwrap();
    let bot_offer = signed_offer(&log, link_offer(&log, OfferKind::Bot));
    let bot_add = build::add_claimed(&log.chain, &master(0), &bot_offer.offer, &view).unwrap();
    let offer_string = OfferString {
        store: "https://store.ad4m.dev".into(),
        scid: scid.clone(),
        offer_id: link_offer_id(),
        s: bs58::encode(s).into_string(),
    };
    let device_string = DeviceString {
        kind: ShownBy::Device,
        sign: mk(&dev(2)),
        enc: enc("d2"),
        r: bs58::encode(&sha256(b"device r")[..16]).into_string(),
        commit: device_codes().commit(),
        exp: LINK_NOW + 300,
        hint: Some("Pixel 8".into()),
        store: "https://store.ad4m.dev".into(),
    };
    let claim_bytes = signing_bytes(CLAIM_DOMAIN, &claim_body(&scid, &claim)).unwrap();
    let match_vector = |kind: ShownBy| {
        let (r, reveal) = (
            device_r(),
            device_codes().reveal_for(&link_offer_id()).unwrap(),
        );
        let scanned = MatchPath::Scanned(Scanned {
            kind,
            r: &r,
            reveal: &reveal,
        });
        let input = match_input(&scid, &link_offer_id(), &mk(&dev(2)), scanned);
        json!({
            "scid": scid,
            "offerId": link_offer_id(),
            "deviceKey": mk(&dev(2)),
            "kind": kind,
            "r": r,
            "commit": device_codes().commit(),
            "reveal": reveal,
            "input": String::from_utf8(input.to_vec()).unwrap(),
            "code": match_code(&scid, &link_offer_id(), &mk(&dev(2)), scanned),
        })
    };
    let s58 = bs58::encode(s).into_string();
    json!({
        "description": "Offers and claims: the claim carries claimSecret = base58btc(sha256(\"coasys:offer-claim\" || s)), never s; commit = multihash(sha256(\"coasys:offer\" || sha256(\"coasys:offer-claim\" || s))); the offer signature is Ed25519 over signing_bytes(\"coasys:offer\", {offer, by}); the claim co-signature over signing_bytes(\"coasys:claim\", ClaimBody); the match code is base32(sha256(JCS({scid, offerId, deviceKey, domain: \"coasys:match\"})))[0..6] in two groups of three; on the offer-string path the hashed object also holds the offer string's `s`, which the store never sees; on the device-string path the hashed object also holds the device string's `kind` (`device` or `browser`) and `r` and the claim's `reveal`, one of the 16 steps x -> sha256(\"coasys:code-step\" || x) that end at the device string's `commit`; offer and device strings are prefix + base58btc(JCS(value)).",
        "log": log.json(),
        "now": LINK_NOW,
        "commit": {"s": s58, "claimSecret": claim_secret(&s), "commit": offer_commit(&s)},
        "signedOffer": offer,
        "offerSigningBytes": String::from_utf8(offer_signing_bytes(&offer.offer, &offer.by).unwrap()).unwrap(),
        "masterKey": mk(&master(0)),
        "claim": claim,
        "claimSigningBytes": String::from_utf8(claim_bytes).unwrap(),
        "claimView": view,
        "match": {
            "scid": scid,
            "offerId": link_offer_id(),
            "deviceKey": mk(&dev(2)),
            "s": s58,
            "input": String::from_utf8(match_input(&scid, &link_offer_id(), &mk(&dev(2)), MatchPath::Offer { s: &s58 }).to_vec()).unwrap(),
            "code": match_code(&scid, &link_offer_id(), &mk(&dev(2)), MatchPath::Offer { s: &s58 }),
        },
        "matchDeviceString": match_vector(ShownBy::Device),
        "matchSignInString": match_vector(ShownBy::SignIn),
        "addClaimed": json(&add),
        "botOffer": bot_offer,
        "botAddClaimed": json(&bot_add),
        "signInOffer": browser_offer,
        "signInClaimView": browser_view,
        "signInAddClaimed": json(&browser_add),
        "offerString": {"value": offer_string, "string": offer_string.encode(), "link": offer_string.link()},
        "deviceString": {"value": device_string, "string": device_string.encode()},
    })
}

fn check_link(file: &Value) {
    let events: Vec<Value> = serde_json::from_value(file["log"].clone()).unwrap();
    let chain = fold_json(&events).unwrap();
    let now = file["now"].as_u64().unwrap();
    let s = decode_secret(file["commit"]["s"].as_str().unwrap()).unwrap();
    assert_eq!(offer_commit(&s), file["commit"]["commit"].as_str().unwrap());
    assert_eq!(
        claim_secret(&s),
        file["commit"]["claimSecret"].as_str().unwrap()
    );

    let offer: SignedOffer = serde_json::from_value(file["signedOffer"].clone()).unwrap();
    let bytes = offer_signing_bytes(&offer.offer, &offer.by).unwrap();
    assert_eq!(
        bytes,
        file["offerSigningBytes"].as_str().unwrap().as_bytes()
    );
    assert_eq!(
        chain.state().current_master().unwrap().sign,
        file["masterKey"].as_str().unwrap()
    );
    verify_offer(&offer, &chain, now).unwrap();

    let claim: Claim = serde_json::from_value(file["claim"].clone()).unwrap();
    let claim_bytes =
        signing_bytes(CLAIM_DOMAIN, &claim_body(&chain.state().scid, &claim)).unwrap();
    assert_eq!(
        claim_bytes,
        file["claimSigningBytes"].as_str().unwrap().as_bytes()
    );
    verify_claim(&chain.state().scid, &claim).unwrap();
    assert!(check_secret(&offer.offer, &claim));
    let view: ClaimView = serde_json::from_value(file["claimView"].clone()).unwrap();
    assert_eq!(view, claim_view(&claim, view.claimed_at));

    let m = &file["match"];
    let (scid, offer_id, key, offer_s) = (
        m["scid"].as_str().unwrap(),
        m["offerId"].as_str().unwrap(),
        m["deviceKey"].as_str().unwrap(),
        m["s"].as_str().unwrap(),
    );
    assert_eq!(
        match_input(scid, offer_id, key, MatchPath::Offer { s: offer_s }).as_slice(),
        m["input"].as_str().unwrap().as_bytes()
    );
    assert_eq!(
        match_code(scid, offer_id, key, MatchPath::Offer { s: offer_s }),
        m["code"].as_str().unwrap()
    );
    for vector in ["matchDeviceString", "matchSignInString"] {
        let m = &file[vector];
        let (r, reveal) = (m["r"].as_str().unwrap(), m["reveal"].as_str().unwrap());
        check_reveal(m["commit"].as_str().unwrap(), Some(reveal)).unwrap();
        let kind: ShownBy = serde_json::from_value(m["kind"].clone()).unwrap();
        let scanned = Scanned { kind, r, reveal };
        assert_eq!(
            match_input(scid, offer_id, key, MatchPath::Scanned(scanned)).as_slice(),
            m["input"].as_str().unwrap().as_bytes()
        );
        assert_eq!(
            match_code(scid, offer_id, key, MatchPath::Scanned(scanned)),
            m["code"].as_str().unwrap()
        );
    }

    for (offer_key, view_key, add_key) in [
        ("signedOffer", "claimView", "addClaimed"),
        ("botOffer", "claimView", "botAddClaimed"),
        ("signInOffer", "signInClaimView", "signInAddClaimed"),
    ] {
        let view: ClaimView = serde_json::from_value(file[view_key].clone()).unwrap();
        let offer: SignedOffer = serde_json::from_value(file[offer_key].clone()).unwrap();
        let add = Event::from_json(&file[add_key]).unwrap();
        let mut extended = chain.clone();
        extended.append(&KelPolicy, &add).unwrap();
        check_add(&offer, &view, chain.state(), &add, now).unwrap();
    }

    let string: OfferString = serde_json::from_value(file["offerString"]["value"].clone()).unwrap();
    assert_eq!(
        string.encode(),
        file["offerString"]["string"].as_str().unwrap()
    );
    assert_eq!(string.link(), file["offerString"]["link"].as_str().unwrap());
    assert_eq!(OfferString::parse(&string.encode()).unwrap(), string);
    assert_eq!(OfferString::parse_link(&string.link()).unwrap(), string);
    let device: DeviceString =
        serde_json::from_value(file["deviceString"]["value"].clone()).unwrap();
    assert_eq!(
        device.encode(),
        file["deviceString"]["string"].as_str().unwrap()
    );
    assert_eq!(DeviceString::parse(&device.encode()).unwrap(), device);
}

/// The `alsoKnownAs` of the document vector: the DID URL of a host.
pub fn document_also_known_as(did: &str) -> Vec<String> {
    vec![format!("{did}?src=store.example")]
}

/// The document of `chain` at `version` as `{version, didDocument, didDocumentMetadata}`.
fn document_case(chain: &KelChain, version: Option<u64>, aka: &[String]) -> Value {
    let (document, metadata) = did_document(chain, version, aka).unwrap();
    json!({"version": version, "didDocument": document, "didDocumentMetadata": metadata})
}

fn build_document() -> Value {
    let log = vector_log();
    let state = log.chain.state();
    let aka = document_also_known_as(&state.did);
    let documents: Vec<Value> = std::iter::once(None)
        .chain((0..=log.seq()).map(Some))
        .map(|version| document_case(&log.chain, version, &aka))
        .collect();
    let past = log.seq() + 1;
    let error = did_document(&log.chain, Some(past), &aka).unwrap_err();
    json!({
        "description": "The DID document of the log of log.json at the head (version null) and after every seq, with alsoKnownAs; a version past the head is refused.",
        "did": state.did,
        "events": log.json(),
        "alsoKnownAs": aka,
        "documents": documents,
        "refused": [{"version": past, "error": error.name()}],
    })
}

fn check_document(file: &Value) {
    let events: Vec<Value> = serde_json::from_value(file["events"].clone()).unwrap();
    let chain = fold_json(&events).unwrap();
    assert_eq!(chain.state().did, file["did"]);
    let aka: Vec<String> = serde_json::from_value(file["alsoKnownAs"].clone()).unwrap();
    for case in file["documents"].as_array().unwrap() {
        let version = case["version"].as_u64();
        assert_eq!(
            document_case(&chain, version, &aka),
            *case,
            "version {version:?}"
        );
    }
    for case in file["refused"].as_array().unwrap() {
        let err = did_document(&chain, case["version"].as_u64(), &aka).unwrap_err();
        assert_eq!(err.name(), case["error"]);
    }
}

// ----- The device inbox, the private record and the request box -----

/// A repeatable RNG: block i of the stream is `sha256(seed ‖ i as u64 big-endian)`.
pub struct TestRng {
    seed: Vec<u8>,
    block: u64,
    buf: Vec<u8>,
}

impl TestRng {
    pub fn new(seed: &str) -> TestRng {
        TestRng {
            seed: seed.as_bytes().to_vec(),
            block: 0,
            buf: Vec::new(),
        }
    }
}

impl rand_core::RngCore for TestRng {
    fn next_u32(&mut self) -> u32 {
        rand_core::impls::next_u32_via_fill(self)
    }
    fn next_u64(&mut self) -> u64 {
        rand_core::impls::next_u64_via_fill(self)
    }
    fn fill_bytes(&mut self, dest: &mut [u8]) {
        for b in dest {
            if self.buf.is_empty() {
                let mut input = self.seed.clone();
                input.extend_from_slice(&self.block.to_be_bytes());
                self.buf = sha256(&input).to_vec();
                self.block += 1;
            }
            *b = self.buf.remove(0);
        }
    }
    fn try_fill_bytes(&mut self, dest: &mut [u8]) -> Result<(), rand_core::Error> {
        self.fill_bytes(dest);
        Ok(())
    }
}

impl rand_core::CryptoRng for TestRng {}

/// The X25519 secret of a sealable device key `d<n>`: `sha256("enc secret d<n>")`.
pub fn enc_secret(n: u32) -> X25519Secret {
    X25519Secret::from(sha256(format!("enc secret d{n}").as_bytes()))
}

/// Device key `d<n>` whose `enc` has a known secret ([`enc_secret`]).
pub fn sealable_device(n: u32, life: KeyLife) -> DeviceKey {
    DeviceKey {
        id: format!("d{n}"),
        sign: mk(&dev(n)),
        enc: x25519_multikey_of(&enc_secret(n)),
        life,
    }
}

/// The log of the device vectors: `d1` and `d2` standing at #0, the bot key `d3` at seq 1, all
/// sealable.
pub fn devices_log() -> Log {
    let mut log = Log::incept(vec![
        sealable_device(1, KeyLife::Standing),
        sealable_device(2, KeyLife::Standing),
    ]);
    log.add_key(sealable_device(3, KeyLife::Bot));
    log
}

/// The secret of the recovery key in the record vectors: `sha256("recovery secret")`.
pub fn recovery_secret_fixture() -> X25519Secret {
    X25519Secret::from(sha256(b"recovery secret"))
}

/// A device string's `r`: 16 bytes, base58btc.
pub fn device_r() -> String {
    bs58::encode(&sha256(b"device r")[..16]).into_string()
}

/// The `did:key` of the store the pre-join read vector is signed for: the key `sk("store")`.
pub fn store_did() -> String {
    format!("did:key:{}", mk(&sk("store")))
}

/// A `Master` payload of master `index` for `d<to>`, signed by the current master at the head.
pub fn master_payload(log: &Log, to: u32, index: u32) -> InboxPayload {
    let body = InboxBody::Master {
        did: log.chain.state().did.clone(),
        index,
        secret: bs58::encode(master(index).to_bytes()).into_string().into(),
    };
    sign_payload(mk(&dev(to)), body, LINK_NOW, signed_by(log), &master(log.n)).unwrap()
}

/// The joined inbox of `d<n>` on `log`.
pub fn joined(log: &Log, n: u32) -> InboxAddress {
    InboxAddress::Joined {
        scid: log.chain.state().scid.clone(),
        key_id: format!("d{n}"),
    }
}

/// The vault a [`holder_fact`] that keeps a master names.
pub const VAULT: VaultId = VaultId([7; 16]);

/// The holder fact number `counter` of `d<n>` on the device vectors' log, keeping master
/// `kept` in [`VAULT`], signed by `signer` and proven by master `kept`.
pub fn holder_fact(
    log: &Log,
    n: u32,
    kept: Option<u32>,
    counter: u64,
    signer: &SigningKey,
) -> HolderFact {
    let named = kept.map(|index| (index, VAULT));
    let mut fact = HolderFact::unsigned(&log.chain.state().scid, &format!("d{n}"), named, counter);
    let bytes = fact.signing_bytes().unwrap();
    fact.sig = ad4m_hash_chain::encode_proof_value(&Signer::sign(signer, &bytes));
    if let Some(index) = kept {
        fact.prove(&master(index)).unwrap();
    }
    fact
}

/// A record that names every device of the device vectors' log; `d1` and `d2` say with their
/// holder facts what they keep.
pub fn record_fixture() -> PrivateRecord {
    let log = devices_log();
    let entry = |name: &str, kind, holds, holder_fact| DeviceEntry {
        name: name.into(),
        kind,
        place: None,
        address: None,
        runs_executor: kind == DeviceKind::DesktopApp,
        holds_master: holds,
        master_index: None,
        vault: None,
        operator: None,
        holder_fact,
    };
    PrivateRecord {
        devices: [
            (
                "d1".to_string(),
                entry(
                    "MacBook Pro",
                    DeviceKind::DesktopApp,
                    HoldsMaster::Yes,
                    Some(holder_fact(&log, 1, Some(0), 1, &dev(1))),
                ),
            ),
            (
                "d2".to_string(),
                entry(
                    "Pixel 8",
                    DeviceKind::PhoneApp,
                    HoldsMaster::Offered,
                    Some(holder_fact(&log, 2, None, 1, &dev(2))),
                ),
            ),
            (
                "d3".to_string(),
                entry("Helper", DeviceKind::Bot, HoldsMaster::No, None),
            ),
        ]
        .into_iter()
        .collect(),
        words_checked_at: Some(LINK_NOW),
        pending_revocations: vec![PendingRevocation {
            key_id: "d2".into(),
            reason: RevocationReason::AccountDeleted,
            at: LINK_NOW,
        }],
        safeguards: Default::default(),
    }
}

fn build_devices() -> Value {
    let log = devices_log();
    let state = log.chain.state();
    let r = device_r();
    let pre = pre_address(&mk(&dev(4)), &r).unwrap();
    let payload = master_payload(&log, 1, 0);
    let address = joined(&log, 1);
    let sealed = seal(
        &x25519_multikey_of(&enc_secret(1)),
        &address,
        None,
        &payload,
        &mut TestRng::new("inbox seal"),
    )
    .unwrap();
    let auth = sign_pre_auth(
        &r,
        &store_did(),
        "GET",
        &format!("/v1/inbox/pre/{pre}"),
        &bs58::encode(&sha256(b"nonce")[..16]).into_string(),
        LINK_NOW + 60,
        &dev(4),
    )
    .unwrap();
    let recovery = x25519_multikey_of(&recovery_secret_fixture());
    let record = record_fixture();
    let attested = attest_recovery_key(
        &log.chain,
        recovery.clone(),
        &Seen::default(),
        &master(log.n),
    )
    .unwrap();
    let sealed_record = seal_record(
        &log.chain,
        1,
        &record,
        Some(attested),
        &dev(1),
        &mut TestRng::new("record seal"),
    )
    .unwrap();
    let receipt = sign_receipt(
        &state.scid,
        &sealed_record,
        &log.chain.head(),
        LINK_NOW + 1,
        &sk("vector store"),
    )
    .unwrap();
    let mut hashed = serde_json::to_value(&sealed_record).unwrap();
    hashed["scid"] = json!(state.scid);
    let post = PostedRequest {
        body: DeviceRequestBody::ConfirmRevoke {
            key_ids: vec!["d2".into()],
            rotate: true,
        },
        expires: LINK_NOW + REQUEST_TTL_S,
    };
    json!({
        "description": "The device inbox, the private record and the request box. HPKE base mode (RFC 9180): DHKEM(X25519, HKDF-SHA256), HKDF-SHA256, ChaCha20-Poly1305, empty AAD; sealed = base64url(enc || ciphertext). An inbox seal's info is \"coasys:inbox\" || 0x00 || \"<scid>/<keyId>\" for a joined address, and \"coasys:inbox\" || 0x00 || \"pre:<a>\" || 0x00 || r for a pre-join address (r, the device string's secret, is never sent to the store); a record key's is \"coasys:record\" || 0x00 || scid. The record's aad is JCS({scid, version, recoveryKey, keyHash}), keyHash the sha2-256 multihash of the record key; its recoveryKey carries recoveryAttestation {keyId, n, sig}, the current master m0 over signing_bytes(\"coasys:recovery-key\", {scid, recoveryKey, keyId, n}), n the master's attestation counter; its envelope is signed by d1 over signing_bytes(\"coasys:private-record\", {scid, version, wrapped, keyHash, recoveryKey, recoveryAttestation, nonce, ciphertext, signer}); the store's receipt for it is its head key over signing_bytes(\"coasys:record-receipt\", {scid, version, envelope, seq, kelHash, time, store}), envelope the sha2-256 multihash of JCS(the signed envelope with scid and sig), seq and kelHash the head and time the store's clock (seconds) when it accepted the write. A pre-join address is base58btc(sha256(hashInput)); a pre-join read carries no r and is signed over signing_bytes(\"coasys:inbox-read\", the read without sig). The RNG is one byte stream: the blocks sha256(seed || u64be(i)), i from 0, joined end to end, with the named seed; a draw takes the next bytes where the last one stopped, not at a block start. Each HPKE seal draws 32 bytes that are the ikm of DeriveKeyPair (RFC 9180), and the ephemeral key is the pair that derives, not the draw itself. The inbox seal draws once. The record seal draws the 32-byte record key, then the 24-byte nonce, then 32 bytes for the wrap of each reader in the order of the wrapped keys sorted as strings: d1, d2, recovery. The X25519 secrets are sha256(\"enc secret d<n>\") and sha256(\"recovery secret\"). A device entry's holderFact {scid, keyId, holdsMaster, masterIndex, vault, n, sig} is that device's own key over signing_bytes(\"coasys:holder-fact\", {scid, keyId, holdsMaster, masterIndex, vault, n}), masterIndex and vault (the id of the vault that keeps the copy, base58btc of 16 bytes) left out when it keeps none, n the device's fact counter; holderFact below is d1's, which counts for master 0 on this log.",
        "log": log.json(),
        "now": LINK_NOW,
        "preAddress": {
            "sign": mk(&dev(4)),
            "r": r,
            "hashInput": address_hash_input(&mk(&dev(4)), &r),
            "address": pre,
        },
        "payload": {
            "value": payload,
            "signingBytes": String::from_utf8(payload_signing_bytes(&payload.to, &payload.body, payload.sent_at, &payload.by).unwrap().to_vec()).unwrap(),
        },
        "seal": {
            "recipientSecret": hex(&enc_secret(1).to_bytes()),
            "to": x25519_multikey_of(&enc_secret(1)),
            "address": address.text(),
            "info": hex(&seal_info(&address, None).unwrap()),
            "rngSeed": "inbox seal",
            "sealed": sealed,
        },
        "preSeal": {
            "address": InboxAddress::Pre(pre.clone()).text(),
            "r": r,
            "info": hex(&seal_info(&InboxAddress::Pre(pre.clone()), Some(&r)).unwrap()),
        },
        "preAuth": {
            "value": auth,
            "signingBytes": String::from_utf8(pre_auth_signing_bytes(&auth).unwrap()).unwrap(),
        },
        "record": {
            "value": record,
            "plaintext": ad4m_hash_chain::canonical_json(&serde_json::to_value(&record).unwrap()).unwrap(),
            "aad": String::from_utf8(record_aad(&state.scid, 1, Some(&recovery), &sealed_record.key_hash).unwrap()).unwrap(),
            "signingBytes": String::from_utf8(envelope_signing_bytes(&state.scid, &sealed_record).unwrap()).unwrap(),
            "attestationSigningBytes": String::from_utf8(attestation_signing_bytes(&state.scid, &recovery, "m0", 1).unwrap()).unwrap(),
            "wrapInfo": hex(&wrap_info(&state.scid)),
            "recoverySecret": hex(&recovery_secret_fixture().to_bytes()),
            "rngSeed": "record seal",
            "sealed": sealed_record,
            "receipt": {
                "storeKey": mk(&sk("vector store")),
                "envelopeHashInput": ad4m_hash_chain::canonical_json(&hashed).unwrap(),
                "signingBytes": String::from_utf8(receipt.signing_bytes().unwrap()).unwrap(),
                "value": receipt,
            },
        },
        "holderFact": {
            "value": record.devices["d1"].holder_fact,
            "signingBytes": String::from_utf8(record.devices["d1"].holder_fact.as_ref().unwrap().signing_bytes().unwrap()).unwrap(),
            "masterIndex": 0,
        },
        "request": {
            "value": post,
            "body": ad4m_hash_chain::canonical_json(&serde_json::to_value(&post).unwrap()).unwrap(),
        },
        // One entry per kind, as the record holds it: a browser's key is a device key of kind `browser`.
        "deviceKinds": device_kind_vectors(),
    })
}

/// Every device kind with its wire word, and a browser entry: no executor, no master key.
fn device_kind_vectors() -> Value {
    let kinds = [
        (DeviceKind::DesktopApp, "desktop-app"),
        (DeviceKind::PhoneApp, "phone-app"),
        (DeviceKind::Browser, "browser"),
        (DeviceKind::Server, "server"),
        (DeviceKind::CommunityHost, "community-host"),
        (DeviceKind::CoasysCloud, "coasys-cloud"),
        (DeviceKind::Bot, "bot"),
    ];
    let browser = DeviceEntry {
        name: "Firefox on Pixel 8".into(),
        kind: DeviceKind::Browser,
        place: None,
        address: None,
        runs_executor: false,
        holds_master: HoldsMaster::No,
        master_index: None,
        vault: None,
        operator: None,
        holder_fact: None,
    };
    json!({
        "kinds": kinds.iter().map(|(_, w)| *w).collect::<Vec<_>>(),
        "browserEntry": {
            "value": browser,
            "canonical": ad4m_hash_chain::canonical_json(&serde_json::to_value(&browser).unwrap()).unwrap(),
        },
    })
}

fn check_device_kinds(file: &Value) {
    let kinds: Vec<String> = serde_json::from_value(file["kinds"].clone()).unwrap();
    for word in &kinds {
        let kind: DeviceKind = serde_json::from_value(json!(word)).unwrap();
        assert_eq!(serde_json::to_value(kind).unwrap(), json!(word));
    }
    assert!(kinds.iter().any(|w| w == "browser"));
    let entry: DeviceEntry = serde_json::from_value(file["browserEntry"]["value"].clone()).unwrap();
    assert_eq!(entry.kind, DeviceKind::Browser);
    assert_eq!(
        ad4m_hash_chain::canonical_json(&serde_json::to_value(&entry).unwrap()).unwrap(),
        file["browserEntry"]["canonical"]
    );
}

/// The bytes a pre-join address hashes, written here apart from `pre_address`.
fn address_hash_input(sign: &str, r: &str) -> String {
    ad4m_hash_chain::canonical_json(
        &json!({"domain": "coasys:inbox-address", "sign": sign, "r": r}),
    )
    .unwrap()
}

fn check_devices(file: &Value) {
    let events: Vec<Value> = serde_json::from_value(file["log"].clone()).unwrap();
    let chain = fold_json(&events).unwrap();
    let now = file["now"].as_u64().unwrap();

    let pre = &file["preAddress"];
    let (sign, r) = (pre["sign"].as_str().unwrap(), pre["r"].as_str().unwrap());
    assert_eq!(address_hash_input(sign, r), pre["hashInput"]);
    assert_eq!(
        bs58::encode(ad4m_hash_chain::sha256(
            address_hash_input(sign, r).as_bytes()
        ))
        .into_string(),
        pre["address"]
    );
    assert_eq!(pre_address(sign, r).unwrap(), pre["address"]);

    let payload: InboxPayload = serde_json::from_value(file["payload"]["value"].clone()).unwrap();
    assert_eq!(
        payload_signing_bytes(&payload.to, &payload.body, payload.sent_at, &payload.by)
            .unwrap()
            .to_vec(),
        file["payload"]["signingBytes"].as_str().unwrap().as_bytes()
    );
    assert_eq!(
        check_payload(&payload, &payload.to, &chain, now).unwrap(),
        Accept::KeepMaster { index: 0 }
    );

    let s = &file["seal"];
    let secret: [u8; 32] = unhex(s["recipientSecret"].as_str().unwrap())
        .try_into()
        .unwrap();
    let secret = X25519Secret::from(secret);
    assert_eq!(x25519_multikey_of(&secret), s["to"]);
    let address = InboxAddress::Joined {
        scid: chain.state().scid.clone(),
        key_id: "d1".into(),
    };
    assert_eq!(address.text(), s["address"]);
    assert_eq!(hex(&seal_info(&address, None).unwrap()), s["info"]);
    let sealed = s["sealed"].as_str().unwrap();
    assert_eq!(open(&secret, &address, None, sealed).unwrap(), payload);
    let mut rng = TestRng::new(s["rngSeed"].as_str().unwrap());
    assert_eq!(
        seal(
            s["to"].as_str().unwrap(),
            &address,
            None,
            &payload,
            &mut rng
        )
        .unwrap(),
        sealed
    );

    let ps = &file["preSeal"];
    let pre_at = InboxAddress::Pre(pre["address"].as_str().unwrap().to_string());
    assert_eq!(pre_at.text(), ps["address"]);
    let mut info = b"coasys:inbox\0".to_vec();
    info.extend_from_slice(pre_at.text().as_bytes());
    info.push(0);
    info.extend_from_slice(ps["r"].as_str().unwrap().as_bytes());
    assert_eq!(hex(&info), ps["info"]);
    assert_eq!(
        hex(&seal_info(&pre_at, Some(ps["r"].as_str().unwrap())).unwrap()),
        ps["info"]
    );

    let auth: PreInboxAuth = serde_json::from_value(file["preAuth"]["value"].clone()).unwrap();
    assert!(file["preAuth"]["value"].get("r").is_none());
    assert_eq!(
        pre_auth_signing_bytes(&auth).unwrap(),
        file["preAuth"]["signingBytes"].as_str().unwrap().as_bytes()
    );
    verify_pre_auth(&auth).unwrap();
    assert_eq!(auth.store, store_did());
    let mut elsewhere = auth.clone();
    elsewhere.store = format!("did:key:{}", mk(&sk("another store")));
    assert!(verify_pre_auth(&elsewhere).is_err());

    let rec = &file["record"];
    let record: PrivateRecord = serde_json::from_value(rec["value"].clone()).unwrap();
    let scid = &chain.state().scid;
    // The plaintext a reader decrypts is the canonical JSON of the record, byte for byte.
    assert_eq!(
        ad4m_hash_chain::canonical_json(&serde_json::to_value(&record).unwrap()).unwrap(),
        rec["plaintext"].as_str().unwrap()
    );
    assert_eq!(hex(&wrap_info(scid)), rec["wrapInfo"]);
    let sealed: SealedRecord = serde_json::from_value(rec["sealed"].clone()).unwrap();
    assert_eq!(
        record_aad(
            scid,
            1,
            Some(&x25519_multikey_of(&recovery_secret_fixture())),
            &sealed.key_hash
        )
        .unwrap(),
        rec["aad"].as_str().unwrap().as_bytes()
    );
    assert_eq!(
        envelope_signing_bytes(scid, &sealed).unwrap(),
        rec["signingBytes"].as_str().unwrap().as_bytes()
    );
    let attestation = sealed.recovery_attestation.clone().unwrap();
    assert_eq!(attestation.key_id, "m0");
    assert_eq!(
        attestation_signing_bytes(
            scid,
            sealed.recovery_key.as_deref().unwrap(),
            "m0",
            attestation.n
        )
        .unwrap(),
        rec["attestationSigningBytes"].as_str().unwrap().as_bytes()
    );
    assert!(recovery_of(&sealed, &chain).is_some());
    assert_eq!(
        check_sealed(&sealed, &chain).unwrap(),
        Writer::Device("d1".into())
    );
    let recovery: [u8; 32] = unhex(rec["recoverySecret"].as_str().unwrap())
        .try_into()
        .unwrap();
    let recovery = X25519Secret::from(recovery);
    let r = &rec["receipt"];
    let receipt: RecordReceipt = serde_json::from_value(r["value"].clone()).unwrap();
    let stores = vec![r["storeKey"].as_str().unwrap().to_string()];
    assert_eq!(receipt.store, format!("did:key:{}", stores[0]));
    assert_eq!(
        receipt.envelope,
        ad4m_hash_chain::hash_bytes(r["envelopeHashInput"].as_str().unwrap().as_bytes())
    );
    assert_eq!(envelope_hash(scid, &sealed).unwrap(), receipt.envelope);
    assert_eq!(
        receipt.signing_bytes().unwrap(),
        r["signingBytes"].as_str().unwrap().as_bytes()
    );
    assert_eq!(
        verify_receipt(&sealed, &receipt, &chain, &stores).unwrap(),
        Writer::Device("d1".into())
    );
    assert_eq!(
        open_record(
            &sealed,
            &receipt,
            &chain,
            &stores,
            &mut Seen::default(),
            "d1",
            &enc_secret(1)
        )
        .unwrap(),
        record
    );
    assert_eq!(
        open_record(
            &sealed,
            &receipt,
            &chain,
            &stores,
            &mut Seen::default(),
            "recovery",
            &recovery
        )
        .unwrap(),
        record
    );
    let mut rng = TestRng::new(rec["rngSeed"].as_str().unwrap());
    assert_eq!(
        seal_record(
            &chain,
            sealed.version,
            &record,
            recovery_of(&sealed, &chain),
            &dev(1),
            &mut rng
        )
        .unwrap(),
        sealed
    );

    let h = &file["holderFact"];
    let fact: HolderFact = serde_json::from_value(h["value"].clone()).unwrap();
    assert_eq!(
        fact.signing_bytes().unwrap(),
        h["signingBytes"].as_str().unwrap().as_bytes()
    );
    assert_eq!(record.devices["d1"].holder_fact.as_ref(), Some(&fact));
    assert_eq!(
        json!(held_master(&chain, "d1", &record.devices["d1"])),
        h["masterIndex"]
    );
    assert_eq!(held_master(&chain, "d2", &record.devices["d2"]), None);

    let post: PostedRequest = serde_json::from_value(file["request"]["value"].clone()).unwrap();
    assert_eq!(
        ad4m_hash_chain::canonical_json(&serde_json::to_value(&post).unwrap()).unwrap(),
        file["request"]["body"]
    );
    check_post(&post, chain.state(), chain.head().seq, now).unwrap();
    check_device_kinds(&file["deviceKinds"]);
}

// ----- Time -----

/// A megabyte of valid base58 characters: decoding it would take minutes.
pub fn huge_base58() -> String {
    "2".repeat(1 << 20)
}

/// Runs `f` and asserts it returns in under a second. wasm32 has no clock: there it only runs `f`.
pub fn quickly<T>(f: impl FnOnce() -> T) -> T {
    #[cfg(not(target_arch = "wasm32"))]
    {
        let started = std::time::Instant::now();
        let out = f();
        assert!(started.elapsed() < std::time::Duration::from_secs(1));
        out
    }
    #[cfg(target_arch = "wasm32")]
    f()
}

const MEMBRANE_NOW: u64 = 1_800_000_000;

/// A membrane header for a write of `body` to `POST /rooms/r1/auth` at `link.example`: the pass
/// is signed by `store`, lives until `pass_exp`, names `device`; the request lives until
/// `req_exp` and is signed by `signer`.
fn membrane_header(
    store: &SigningKey,
    device: &SigningKey,
    signer: &SigningKey,
    pass_exp: u64,
    req_exp: u64,
    req: impl FnOnce(&mut MembraneRequest),
) -> String {
    let pass = MembranePass {
        did: ad4m_identity_core::did_of(&ad4m_hash_chain::hash_bytes(b"membrane identity")),
        key: mk(device),
        exp: pass_exp,
    };
    let pass_sig = sign_pass(&pass, |b| store.sign(b)).unwrap();
    let mut request = MembraneRequest::new(
        "link.example",
        "POST",
        "/rooms/r1/auth",
        b"{\"a\":1}",
        req_exp,
    );
    req(&mut request);
    sign_request(pass, pass_sig, request, |b| signer.sign(b))
        .unwrap()
        .encode()
        .unwrap()
}

fn build_membrane() -> Value {
    let store = sk("membrane store");
    let device = sk("membrane device");
    let other = sk("membrane other");
    let now = MEMBRANE_NOW;
    let ok = |req: &dyn Fn(&mut MembraneRequest)| {
        membrane_header(&store, &device, &device, now + 3600, now + 60, req)
    };
    let mut cases = vec![("a valid write", ok(&|_| {}), "/rooms/r1/auth", "POST")];
    cases.push((
        "a path with escapes names the decoded path",
        ok(&|r| r.path = "/rooms/r:1/auth".into()),
        "/rooms/r%3A1/auth",
        "POST",
    ));
    cases.push((
        "a method in another case",
        ok(&|_| {}),
        "/rooms/r1/auth",
        "post",
    ));
    cases.push(("another method", ok(&|_| {}), "/rooms/r1/auth", "PUT"));
    cases.push(("another path", ok(&|_| {}), "/rooms/r2/auth", "POST"));
    cases.push((
        "another service",
        ok(&|r| r.aud = "bootstrap.example".into()),
        "/rooms/r1/auth",
        "POST",
    ));
    cases.push((
        "another body",
        ok(&|r| r.body_hash = ad4m_hash_chain::hash_bytes(b"{\"a\":2}")),
        "/rooms/r1/auth",
        "POST",
    ));
    cases.push((
        "an expired request",
        membrane_header(&store, &device, &device, now + 3600, now, |_| {}),
        "/rooms/r1/auth",
        "POST",
    ));
    cases.push((
        "a request that lives too long",
        membrane_header(&store, &device, &device, now + 3600, now + 121, |_| {}),
        "/rooms/r1/auth",
        "POST",
    ));
    cases.push((
        "an expired pass",
        membrane_header(&store, &device, &device, now, now + 60, |_| {}),
        "/rooms/r1/auth",
        "POST",
    ));
    cases.push((
        "a pass that lives too long",
        membrane_header(&store, &device, &device, now + 3601, now + 60, |_| {}),
        "/rooms/r1/auth",
        "POST",
    ));
    cases.push((
        "a pass of another store",
        membrane_header(&other, &device, &device, now + 3600, now + 60, |_| {}),
        "/rooms/r1/auth",
        "POST",
    ));
    cases.push((
        "a request signed by another key than the pass's",
        membrane_header(&store, &device, &other, now + 3600, now + 60, |_| {}),
        "/rooms/r1/auth",
        "POST",
    ));
    cases.push((
        "text that is no header",
        "bm90IGpzb24".to_string(),
        "/rooms/r1/auth",
        "POST",
    ));
    let mut cases: Vec<Value> = cases
        .into_iter()
        .map(|(name, header, path, method)| {
            let outcome = match verify_header(
                &header,
                &Expected {
                    aud: "link.example",
                    method,
                    path,
                    body: b"{\"a\":1}",
                    now,
                    store_keys: &[mk(&store)],
                },
            ) {
                Ok(pass) => json!({ "pass": pass }),
                Err(e) => json!({ "error": e.name() }),
            };
            json!({
                "name": name, "header": header, "aud": "link.example", "method": method,
                "path": path, "body": "{\"a\":1}", "now": now,
                "storeKeys": [mk(&store)], "result": outcome,
            })
        })
        .collect();
    // A write to the bootstrap store gateway: the body is a content-addressed value, so the
    // gateway's tests drive its whole `POST /` with this header.
    let gateway_body = r#"{"key":"bafkreifzjut3te2nhyekklss27nh3k72ysco7y32koao5eei66wof36n5e","value":"hello world"}"#;
    let header = membrane_header(&store, &device, &device, now + 3600, now + 60, |r| {
        r.aud = "bootstrap.example".into();
        r.path = "/".into();
        r.body_hash = ad4m_hash_chain::hash_bytes(gateway_body.as_bytes());
    });
    let pass = match verify_header(
        &header,
        &Expected {
            aud: "bootstrap.example",
            method: "POST",
            path: "/",
            body: gateway_body.as_bytes(),
            now,
            store_keys: &[mk(&store)],
        },
    ) {
        Ok(pass) => pass,
        Err(e) => panic!("the gateway write must pass: {}", e.name()),
    };
    cases.push(json!({
        "name": "a write to the bootstrap store gateway", "header": header,
        "aud": "bootstrap.example", "method": "POST", "path": "/", "body": gateway_body,
        "now": now, "storeKeys": [mk(&store)], "result": { "pass": pass },
    }));
    // A login at the relay-login service: `POST /v1/login` with an empty body, so the service's
    // tests drive its whole route with this header.
    let header = membrane_header(&store, &device, &device, now + 3600, now + 60, |r| {
        r.aud = "relay.example".into();
        r.path = "/v1/login".into();
        r.body_hash = ad4m_hash_chain::hash_bytes(b"");
    });
    let pass = match verify_header(
        &header,
        &Expected {
            aud: "relay.example",
            method: "POST",
            path: "/v1/login",
            body: b"",
            now,
            store_keys: &[mk(&store)],
        },
    ) {
        Ok(pass) => pass,
        Err(e) => panic!("the relay login must pass: {}", e.name()),
    };
    cases.push(json!({
        "name": "a login at the relay-login service", "header": header,
        "aud": "relay.example", "method": "POST", "path": "/v1/login", "body": "",
        "now": now, "storeKeys": [mk(&store)], "result": { "pass": pass },
    }));
    json!({
        "description": "A membrane header (section 18) checked at `now` for the write `method path` with `body` to the service `aud`, against `storeKeys`: `result.pass` for a header that passes, else the name of the failed check in `result.error`.",
        "cases": cases,
    })
}

fn check_membrane(file: &Value) {
    for case in file["cases"].as_array().unwrap() {
        let keys: Vec<Multikey> = serde_json::from_value(case["storeKeys"].clone()).unwrap();
        let outcome = match verify_header(
            case["header"].as_str().unwrap(),
            &Expected {
                aud: case["aud"].as_str().unwrap(),
                method: case["method"].as_str().unwrap(),
                path: case["path"].as_str().unwrap(),
                body: case["body"].as_str().unwrap().as_bytes(),
                now: case["now"].as_u64().unwrap(),
                store_keys: &keys,
            },
        ) {
            Ok(pass) => json!({ "pass": pass }),
            Err(e) => json!({ "error": e.name() }),
        };
        assert_eq!(outcome, case["result"], "{}", case["name"]);
    }
}
