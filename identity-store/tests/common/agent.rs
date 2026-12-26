//! A test person: fixed keys from a name, a key log built with the identity core's builders,
//! and the offers, claims, signed requests and agent records that the person's apps make.
//! The store tests use it directly; `examples/test_agent.rs` serves it over JSON lines to the
//! agent language suites.
#![allow(dead_code)]

use ad4m_hash_chain::{
    canonical_json, encode_ed25519_multikey, encode_proof_value, hash_bytes, sha256,
};
use ad4m_identity_core::build::{self, Signer};
use ad4m_identity_core::inbox::{
    open, pre_address, seal, sign_payload, sign_pre_auth, InboxAddress, InboxBody, InboxPayload,
    OfferTicket, PreInboxAuth,
};
use ad4m_identity_core::link::{
    claim_view, make_claim, offer_commit, sign_offer, Claim, ClaimView, Offer, OfferKind, SignedBy,
    SignedOffer,
};
use ad4m_identity_core::record::{
    attest_guardians_key, attest_recovery_key, seal_record, DeviceEntry, DeviceKind, HoldsMaster,
    Place, PrivateRecord, Recovery, SealedRecord, Seen, Specials,
};
use ad4m_identity_core::REQUEST_DOMAIN;
use ad4m_identity_core::{
    commitment, did_of, encode_x25519_multikey, fold, signing_bytes, DeviceKey, Event, KelChain,
    KelPolicy, KeyLife, Op,
};
use ad4m_identity_core::{x25519_secret_of_ed25519, X25519Secret};
use ad4m_ldk::identity::{AgentRecord, RequestBody, SignedRequest};
use base64::Engine;
use ed25519_dalek::SigningKey;
use identity_store::request::encode_header;
use serde_json::Value;

/// The secret of the store key the store tests run with (`TestStore`).
pub const TEST_STORE_SECRET: [u8; 32] = [7; 32];

/// The `sentAt` of the person's inbox messages: the test store's clock at the start.
pub const SENT_AT: u64 = 1_800_000_000;

/// A `sealed` text the store takes and no key opens: base64url of 51 bytes, more than a seal's
/// framing.
pub const UNOPENABLE_SEALED: &str =
    "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA";

/// The `did:key` of the test store's key: the `store` a person's requests name by default.
pub fn test_store_did() -> String {
    identity_store::StoreKey::from_secret(TEST_STORE_SECRET).did()
}

/// When the credentials of the store tests were issued, in ms: thirty days before the test
/// clock starts (`T0` of `common`, 1_800_000_000 s), so they are older than the change delay of
/// any test.
pub const OLD_CREDENTIAL_MS: u64 = 1_797_408_000_000;

/// A key from a label: `sha256(label)` as the Ed25519 secret.
pub fn key(label: &str) -> SigningKey {
    SigningKey::from_bytes(&sha256(label.as_bytes()))
}

/// The signing multikey (`z6Mk…`) of `key`.
pub fn multikey(key: &SigningKey) -> String {
    encode_ed25519_multikey(key.verifying_key().as_bytes())
}

/// The X25519 multikey of `key` (its Montgomery form).
pub fn enc_of(key: &SigningKey) -> String {
    encode_x25519_multikey(&key.verifying_key().to_montgomery().to_bytes())
}

/// `did:key` of `key`.
pub fn did_key(key: &SigningKey) -> String {
    format!("did:key:{}", multikey(key))
}

/// A device that is not yet in any log: its key, and the claims it makes.
pub struct Device {
    pub key: SigningKey,
}

impl Device {
    pub fn new(label: &str) -> Device {
        Device {
            key: key(&format!("device {label}")),
        }
    }

    pub fn sign_key(&self) -> String {
        multikey(&self.key)
    }

    /// A claim on `offer_id` of `scid` with the offer's secret `s`.
    pub fn claim(&self, scid: &str, offer_id: &str, s: [u8; 32], can_keep_master: bool) -> Claim {
        make_claim(
            scid,
            offer_id,
            s,
            &self.key,
            enc_of(&self.key),
            can_keep_master,
            Some("Test device".into()),
        )
        .unwrap()
    }

    /// What the holder reads of this device's claim.
    pub fn view(&self, claim: &Claim, at: u64) -> ClaimView {
        claim_view(claim, at)
    }

    /// The X25519 secret of the device's `enc` (the Montgomery form of its key).
    pub fn enc_secret(&self) -> X25519Secret {
        x25519_secret_of_ed25519(&self.key)
    }

    /// The `r` of the device's string: 16 bytes from its key.
    pub fn r(&self) -> String {
        bs58::encode(&sha256(format!("r {}", self.sign_key()).as_bytes())[..16]).into_string()
    }

    /// The pre-join address of the device's string.
    pub fn pre_address(&self) -> String {
        pre_address(&self.sign_key(), &self.r()).unwrap()
    }

    /// A pre-join read of `method path` at the store whose `did:key` is `store`, by this device,
    /// expiring at `expires`.
    pub fn pre_auth_value(
        &self,
        store: &str,
        method: &str,
        path: &str,
        expires: u64,
    ) -> PreInboxAuth {
        self.try_pre_auth_value(store, method, path, expires)
            .unwrap()
    }

    /// [`Device::pre_auth_value`], an error text for a value that cannot be signed.
    pub fn try_pre_auth_value(
        &self,
        store: &str,
        method: &str,
        path: &str,
        expires: u64,
    ) -> Result<PreInboxAuth, String> {
        let nonce = bs58::encode(rand::random::<[u8; 16]>()).into_string();
        sign_pre_auth(&self.r(), store, method, path, &nonce, expires, &self.key)
            .map_err(|e| e.to_string())
    }

    /// The `X-Coasys-Inbox` header of a pre-join read of `method path` at the test store,
    /// expiring at `expires`.
    pub fn pre_auth(&self, method: &str, path: &str, expires: u64) -> String {
        self.pre_auth_at(&test_store_did(), method, path, expires)
    }

    /// The `X-Coasys-Inbox` header of a pre-join read of `method path` at the store whose
    /// `did:key` is `store`, expiring at `expires`.
    pub fn pre_auth_at(&self, store: &str, method: &str, path: &str, expires: u64) -> String {
        let auth = self.pre_auth_value(store, method, path, expires);
        let text = canonical_json(&serde_json::to_value(&auth).unwrap()).unwrap();
        base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(text)
    }

    /// Opens a message sealed to this device's `enc` for `address` (with its string's `r` for
    /// a pre-join address).
    pub fn open(&self, address: &InboxAddress, sealed: &str) -> InboxPayload {
        let r = self.r();
        let r = matches!(address, InboxAddress::Pre(_)).then_some(r.as_str());
        open(&self.enc_secret(), address, r, sealed).unwrap()
    }
}

fn person_master(name: &str, n: u32) -> SigningKey {
    key(&format!("{name} master {n}"))
}

fn person_salt(name: &str, n: u32) -> String {
    bs58::encode(&sha256(format!("{name} salt {n}").as_bytes())[..16]).into_string()
}

fn person_next(name: &str, n: u32) -> String {
    commitment(&multikey(&person_master(name, n)), &person_salt(name, n))
}

fn person_device_key(name: &str, n: u32) -> SigningKey {
    key(&format!("{name} device {n}"))
}

/// A person's identity with its key log as the person's apps hold it.
pub struct Person {
    pub name: String,
    pub events: Vec<Event>,
    pub chain: KelChain,
    /// The number of the current master key.
    pub n: u32,
    /// The master key a `recover` handed the identity to, once the person holds it.
    recovered: Option<SigningKey>,
    /// Offers made so far (gives each a fresh id and secret).
    offers: u32,
    /// The `did:key` of the store the person's signed requests are for.
    pub store: String,
}

impl Person {
    /// Event #0 with master 0 and one standing device key `d1`, co-signed by `d1`.
    pub fn new(name: &str) -> Person {
        let d1 = person_device_key(name, 1);
        let device = DeviceKey {
            id: "d1".into(),
            sign: multikey(&d1),
            enc: enc_of(&d1),
            life: KeyLife::Standing,
        };
        let mut event =
            build::incept_human(&person_master(name, 0), person_next(name, 1), vec![device])
                .unwrap();
        build::cosign(&mut event, "d1", &d1).unwrap();
        Person {
            name: name.to_string(),
            chain: fold(std::slice::from_ref(&event)).unwrap(),
            events: vec![event],
            n: 0,
            recovered: None,
            offers: 0,
            store: test_store_did(),
        }
    }

    pub fn master(&self, n: u32) -> SigningKey {
        person_master(&self.name, n)
    }

    pub fn salt(&self, n: u32) -> String {
        person_salt(&self.name, n)
    }

    pub fn next(&self, n: u32) -> String {
        person_next(&self.name, n)
    }

    /// The key that #0 lists as `d<n>`.
    pub fn device_key(&self, n: u32) -> SigningKey {
        person_device_key(&self.name, n)
    }

    pub fn scid(&self) -> String {
        self.chain.id().clone()
    }

    pub fn did(&self) -> String {
        did_of(&self.scid())
    }

    pub fn current_master(&self) -> SigningKey {
        self.recovered
            .clone()
            .unwrap_or_else(|| self.master(self.n))
    }

    pub fn master_id(&self) -> String {
        self.chain.state().current_master().unwrap().id.clone()
    }

    pub fn head_seq(&self) -> u64 {
        self.chain.head().seq
    }

    /// The JSON of event `seq`.
    pub fn json(&self, seq: usize) -> Value {
        serde_json::to_value(&self.events[seq]).unwrap()
    }

    /// Appends `event` to the person's own copy (after the store took it). A `rotate` moves
    /// the current master on.
    pub fn push(&mut self, event: Event) {
        self.chain.append(&KelPolicy, &event).unwrap();
        if matches!(event.op, Op::Rotate { .. }) {
            self.n += 1;
        }
        self.events.push(event);
    }

    /// Where the current master signs from: its id and the head.
    pub fn signed_by(&self) -> SignedBy {
        let head = self.chain.head();
        SignedBy {
            key_id: self.master_id(),
            kel_seq: head.seq,
            kel_hash: head.hash.clone(),
        }
    }

    /// A fresh offer of `kind`, signed by the current master at the head. Answers the signed
    /// offer and its secret `s`.
    pub fn offer(
        &mut self,
        kind: OfferKind,
        bound: Option<String>,
        expires: u64,
    ) -> (SignedOffer, [u8; 32]) {
        self.offers += 1;
        let tag = format!("{} offer {}", self.name, self.offers);
        let s = sha256(format!("{tag} secret").as_bytes());
        let offer_id = bs58::encode(&sha256(format!("{tag} id").as_bytes())[..16]).into_string();
        let offer = Offer {
            scid: self.scid(),
            offer_id,
            kind,
            commit: offer_commit(&s),
            expires,
            device_key: bound,
        };
        let signed = sign_offer(offer, self.signed_by(), &self.current_master()).unwrap();
        (signed, s)
    }

    /// The `add` that spends `claim` on `offer` (not pushed).
    pub fn add_claimed(&self, offer: &Offer, claim: &ClaimView) -> Event {
        build::add_claimed(&self.chain, &self.current_master(), offer, claim).unwrap()
    }

    /// A `revoke` of `ids` (not pushed).
    pub fn revoke(&self, ids: &[&str]) -> Event {
        let ids: Vec<String> = ids.iter().map(|s| s.to_string()).collect();
        build::revoke(&self.chain, &self.current_master(), &ids, None).unwrap()
    }

    /// A `revoke` of `ids` with a `since` in ms (not pushed).
    pub fn revoke_since(&self, ids: &[&str], since: u64) -> Event {
        let ids: Vec<String> = ids.iter().map(|s| s.to_string()).collect();
        build::revoke(&self.chain, &self.current_master(), &ids, Some(since)).unwrap()
    }

    /// An `unlink` of `id` signed by the master (not pushed).
    pub fn unlink(&self, id: &str) -> Event {
        build::unlink(&self.chain, &self.current_master(), &id.to_string()).unwrap()
    }

    /// An `unlink` of key `id` signed by that key itself, `signer` (not pushed).
    pub fn unlink_self(&self, id: &str, signer: &SigningKey) -> Event {
        build::unlink_self(&self.chain, &id.to_string(), signer).unwrap()
    }

    /// The `rotate` to the next master (not pushed).
    pub fn rotate(&self, unlink: &[&str]) -> Event {
        let n = self.n + 1;
        let ids: Vec<String> = unlink.iter().map(|s| s.to_string()).collect();
        build::rotate(
            &self.chain,
            &self.master(n),
            &self.salt(n),
            Some(self.next(n + 1)),
            &ids,
        )
        .unwrap()
    }

    /// The body of a signed request by `key_id` at the person's head, for `self.store`.
    pub fn request_body(
        &self,
        key_id: &str,
        method: &str,
        path: &str,
        body: &[u8],
        expires: u64,
    ) -> RequestBody {
        let head = self.chain.head();
        RequestBody {
            did: self.did(),
            store: self.store.clone(),
            key_id: key_id.to_string(),
            kel_seq: head.seq,
            kel_hash: head.hash.clone(),
            method: method.to_string(),
            path: path.to_string(),
            body_hash: hash_bytes(body),
            nonce: bs58::encode(rand::random::<[u8; 16]>()).into_string(),
            expires,
        }
    }

    /// The `X-Coasys-Request` header for `req`, signed by `signer`.
    pub fn sign_request(req: RequestBody, signer: &SigningKey) -> String {
        let bytes = signing_bytes(REQUEST_DOMAIN, &req).unwrap();
        let sig = encode_proof_value(&Signer::sign(signer, &bytes));
        encode_header(&SignedRequest { req, sig })
    }

    /// A signed request header by `key_id`/`signer` that expires at `expires`.
    pub fn request(
        &self,
        key_id: &str,
        signer: &SigningKey,
        method: &str,
        path: &str,
        body: &[u8],
        expires: u64,
    ) -> String {
        Self::sign_request(
            self.request_body(key_id, method, path, body, expires),
            signer,
        )
    }

    /// A signed request by the current master key.
    pub fn master_request(&self, method: &str, path: &str, body: &[u8], expires: u64) -> String {
        self.request(
            &self.master_id(),
            &self.current_master(),
            method,
            path,
            body,
            expires,
        )
    }

    /// The agent record of the person, signed by `signer` and anchored at the head. Its
    /// profile is `agent` as the person's AD4M expression signed by `signer`
    /// ([`signed_profile`]).
    pub fn agent_record(&self, signer: &SigningKey, agent: Value, version: u64) -> AgentRecord {
        self.agent_record_at(signer, agent, version, self.chain.head().seq)
    }

    /// [`Person::agent_record`] anchored at seq `anchor`.
    pub fn agent_record_at(
        &self,
        signer: &SigningKey,
        agent: Value,
        version: u64,
        anchor: u64,
    ) -> AgentRecord {
        let profile = signed_profile(&self.did(), signer, &agent, PROFILE_TIME);
        self.record_with_profile(signer, profile, version, anchor)
    }

    /// The agent record of the person with `profile` stored as given, signed by `signer` and
    /// anchored at seq `anchor`.
    pub fn record_with_profile(
        &self,
        signer: &SigningKey,
        profile: Value,
        version: u64,
        anchor: u64,
    ) -> AgentRecord {
        let mut record = AgentRecord {
            did: self.did(),
            profile,
            version,
            signed_by: did_key(signer),
            anchor: Some(anchor),
            sig: String::new(),
        };
        record.sig = sign_record(&record, signer);
        record
    }

    /// The joined inbox address of `key_id`.
    pub fn joined(&self, key_id: &str) -> InboxAddress {
        InboxAddress::Joined {
            scid: self.scid(),
            key_id: key_id.to_string(),
        }
    }

    /// The current master key, sealed for the joined inbox of `key_id` (the `enc` the log
    /// lists for it), signed by the current master at the head.
    pub fn seal_master(&self, key_id: &str) -> String {
        self.try_seal_master(key_id).unwrap()
    }

    /// [`Person::seal_master`], an error text for a key the log does not list or a seal that
    /// fails.
    pub fn try_seal_master(&self, key_id: &str) -> Result<String, String> {
        let record = self
            .chain
            .state()
            .keys
            .get(key_id)
            .ok_or_else(|| format!("the log lists no key {key_id}"))?;
        let enc = record
            .enc
            .as_deref()
            .ok_or_else(|| format!("key {key_id} has no encryption key"))?;
        let body = InboxBody::Master {
            did: self.did(),
            index: self.n,
            secret: bs58::encode(self.current_master().to_bytes())
                .into_string()
                .into(),
        };
        let payload = sign_payload(
            record.sign.clone(),
            body,
            SENT_AT,
            self.signed_by(),
            &self.current_master(),
        )
        .map_err(|e| e.to_string())?;
        seal(
            enc,
            &self.joined(key_id),
            None,
            &payload,
            &mut rand::rngs::OsRng,
        )
        .map_err(|e| e.to_string())
    }

    /// The ticket of the bound `offer` (secret `s`), sealed for `device`'s pre-join inbox.
    pub fn seal_ticket(&self, device: &Device, offer: &SignedOffer, s: [u8; 32]) -> String {
        self.try_seal_ticket(device, offer, s).unwrap()
    }

    /// [`Person::seal_ticket`], an error text for a ticket that cannot be signed or sealed.
    pub fn try_seal_ticket(
        &self,
        device: &Device,
        offer: &SignedOffer,
        s: [u8; 32],
    ) -> Result<String, String> {
        let body = InboxBody::OfferTicket(Box::new(OfferTicket {
            store: "https://store.example".into(),
            scid: self.scid(),
            offer_id: offer.offer.offer_id.clone(),
            s: bs58::encode(s).into_string(),
            signed_offer: offer.clone(),
        }));
        let payload = sign_payload(
            device.sign_key(),
            body,
            SENT_AT,
            self.signed_by(),
            &self.current_master(),
        )
        .map_err(|e| e.to_string())?;
        seal(
            &enc_of(&device.key),
            &InboxAddress::Pre(device.pre_address()),
            Some(&device.r()),
            &payload,
            &mut rand::rngs::OsRng,
        )
        .map_err(|e| e.to_string())
    }

    /// A private record of `version`, wrapped to the readers of the person's log at its head
    /// (and to `recovery`, when given, attested by the current master), signed by d1.
    pub fn sealed_record(&self, version: u64, recovery: Option<String>) -> SealedRecord {
        self.try_sealed_record(version, recovery).unwrap()
    }

    /// [`Person::sealed_record`], the error text when the record cannot be sealed (no reader).
    pub fn try_sealed_record(
        &self,
        version: u64,
        recovery: Option<String>,
    ) -> Result<SealedRecord, String> {
        let recovery = recovery.map(|key| self.attest_recovery(key));
        self.try_sealed_record_by(version, recovery, &self.device_key(1))
    }

    /// `key` attested as the recovery key by the current master.
    pub fn attest_recovery(&self, key: String) -> Recovery {
        attest_recovery_key(&self.chain, key, &Seen::default(), &self.current_master()).unwrap()
    }

    /// `key` attested as the guardians key by the current master.
    pub fn attest_guardians(&self, key: String) -> Recovery {
        attest_guardians_key(&self.chain, key, &Seen::default(), &self.current_master()).unwrap()
    }

    /// [`Person::sealed_record`] carrying `specials` as given (an `Option<Recovery>` is a
    /// recovery key alone), signed by `signer`, a device key or a master key of the log.
    pub fn sealed_record_by(
        &self,
        version: u64,
        specials: impl Into<Specials>,
        signer: &SigningKey,
    ) -> SealedRecord {
        self.try_sealed_record_by(version, specials, signer)
            .unwrap()
    }

    fn try_sealed_record_by(
        &self,
        version: u64,
        specials: impl Into<Specials>,
        signer: &SigningKey,
    ) -> Result<SealedRecord, String> {
        let mut record = PrivateRecord::default();
        record.devices.insert(
            "d1".into(),
            DeviceEntry {
                name: RECORD_DEVICE_NAME.into(),
                kind: DeviceKind::DesktopApp,
                place: Some(Place::Computer),
                address: None,
                runs_executor: true,
                holds_master: HoldsMaster::Yes,
                master_index: None,
                vault: None,
                operator: None,
                holder_fact: None,
            },
        );
        seal_record(
            &self.chain,
            version,
            &record,
            specials,
            signer,
            &mut rand::rngs::OsRng,
        )
        .map_err(|e| e.to_string())
    }
}

/// The device name inside every [`Person::sealed_record`] (a scan proves the store never
/// holds it in plaintext).
pub const RECORD_DEVICE_NAME: &str = "Secret MacBook Name";

/// The X25519 secret of the `enc` of a person's device key `d<n>` (as the person's #0 and
/// [`Device`] make it: the Montgomery form of the signing key).
pub fn person_enc_secret(person: &Person, n: u32) -> X25519Secret {
    x25519_secret_of_ed25519(&person.device_key(n))
}

/// The timestamp of the profiles [`Person::agent_record`] signs.
pub const PROFILE_TIME: &str = "2027-01-15T08:00:00.000Z";

/// `agent` as an AD4M expression of `author` signed by the device key `signer`, as the
/// executor's `create_signed_expression` signs: the hex Ed25519 signature of
/// `sha256(json(data) || timestamp)`, `data` with every object's keys sorted, `timestamp` an
/// RFC 3339 UTC time with milliseconds. `proof.key` is the signer's `did:key`.
pub fn signed_profile(author: &str, signer: &SigningKey, agent: &Value, timestamp: &str) -> Value {
    let data = sorted(agent);
    let mut message = serde_json::to_vec(&data).unwrap();
    message.extend_from_slice(timestamp.as_bytes());
    let signature: String = Signer::sign(signer, &sha256(&message))
        .iter()
        .map(|b| format!("{b:02x}"))
        .collect();
    serde_json::json!({
        "author": author,
        "timestamp": timestamp,
        "data": data,
        "proof": { "key": did_key(signer), "signature": signature },
    })
}

/// `value` with every object's keys sorted, as the executor's `sort_json_value`.
fn sorted(value: &Value) -> Value {
    match value {
        Value::Object(map) => {
            let mut keys: Vec<&String> = map.keys().collect();
            keys.sort();
            Value::Object(
                keys.into_iter()
                    .map(|k| (k.clone(), sorted(&map[k])))
                    .collect(),
            )
        }
        Value::Array(items) => Value::Array(items.iter().map(sorted).collect()),
        other => other.clone(),
    }
}

/// The record signature (`coasys:agent-record` over `{profile, version, anchor}`) by `signer`.
pub fn sign_record(record: &AgentRecord, signer: &SigningKey) -> String {
    sign_record_in(ad4m_identity_core::AGENT_RECORD_DOMAIN, record, signer)
}

/// The record signature under `domain` (a test signs under another domain to see it refused).
pub fn sign_record_in(domain: &str, record: &AgentRecord, signer: &SigningKey) -> String {
    let bytes = signing_bytes(domain, &record.signed_value()).unwrap();
    encode_proof_value(&Signer::sign(signer, &bytes))
}

/// A `did:key` agent record of `signer`, signed by that key.
pub fn did_key_record(signer: &SigningKey, profile: Value, version: u64) -> AgentRecord {
    let mut record = AgentRecord {
        did: did_key(signer),
        profile,
        version,
        signed_by: did_key(signer),
        anchor: None,
        sig: String::new(),
    };
    record.sig = sign_record(&record, signer);
    record
}

// ----- format 2: guard and recover -----

#[cfg(feature = "format-2")]
impl Person {
    /// The policy that names `guardians` (sorted by DID) with `threshold` and a hold of
    /// `delay_s` seconds.
    pub fn policy(
        guardians: &[&Person],
        threshold: u32,
        delay_s: u64,
    ) -> ad4m_identity_core::GuardianPolicy {
        let mut dids: Vec<String> = guardians.iter().map(|g| g.did()).collect();
        dids.sort();
        ad4m_identity_core::GuardianPolicy {
            guardians: dids,
            threshold,
            delay_s,
            salt: bs58::encode(&sha256(b"policy salt")[..16]).into_string(),
        }
    }

    /// A `guard` that commits to `policy`, signed by the current master (not pushed).
    pub fn guard_event(&self, policy: &ad4m_identity_core::GuardianPolicy) -> Event {
        let hash = ad4m_identity_core::policy_hash(policy).unwrap();
        build::guard(&self.chain, &self.current_master(), &hash).unwrap()
    }

    /// The master key a `recover` of this person hands the identity to, and the commitment to
    /// the key after it.
    pub fn recovery_target(&self) -> (SigningKey, String) {
        self.recovery_target_of("recovered")
    }

    /// [`Person::recovery_target`] named `label`: a person recovers more than once, each time to
    /// a master key of its own.
    pub fn recovery_target_of(&self, label: &str) -> (SigningKey, String) {
        let new = key(&format!("{} {label} master", self.name));
        let after = key(&format!("{} {label} next", self.name));
        let salt = bs58::encode(&sha256(format!("{label} salt").as_bytes())[..16]).into_string();
        (new, commitment(&multikey(&after), &salt))
    }

    /// The head of this person's log, as a guardian's approval names it.
    pub fn guardian_head(&self) -> ad4m_identity_core::GuardianHead {
        let head = self.chain.head();
        ad4m_identity_core::GuardianHead {
            seq: head.seq,
            hash: head.hash.clone(),
        }
    }

    /// The approval of `guardian`'s key `d1` of a `recover` of this person to `new_master` and
    /// `next`, naming `head` of the guardian's log. It carries the guardian's credential with
    /// this person, issued [`OLD_CREDENTIAL_MS`] (older than any change delay a test sets), and
    /// the nonce [`Person::nonce_for`].
    pub fn approval_at(
        &self,
        guardian: &Person,
        head: &ad4m_identity_core::GuardianHead,
        new_master: &SigningKey,
        next: &String,
    ) -> ad4m_identity_core::Approval {
        let vrc = self.vrc_with(guardian, OLD_CREDENTIAL_MS);
        self.approval_with(
            guardian,
            head,
            new_master,
            next,
            &self.nonce_for(guardian),
            vrc,
        )
    }

    /// [`Person::approval_at`] with the `nonce` and the credential `vrc` the approval signs.
    pub fn approval_with(
        &self,
        guardian: &Person,
        head: &ad4m_identity_core::GuardianHead,
        new_master: &SigningKey,
        next: &String,
        nonce: &str,
        vrc: ad4m_identity_core::vrc::Vrc,
    ) -> ad4m_identity_core::Approval {
        let statement = ad4m_identity_core::recovery::approval_statement(
            &self.chain,
            &guardian.did(),
            head,
            &multikey(new_master),
            next,
            nonce,
            &vrc,
        );
        ad4m_identity_core::recovery::sign_approval(&statement, "d1", vrc, &guardian.device_key(1))
            .unwrap()
    }

    /// The in-person nonce this person's recovering device shows `guardian`.
    pub fn nonce_for(&self, guardian: &Person) -> String {
        bs58::encode(&sha256(format!("nonce {} {}", self.name, guardian.name).as_bytes())[..16])
            .into_string()
    }

    /// A relationship credential of this person and `other`, issued at `issued_ms`: both `d1`
    /// keys sign at the heads their logs hold now.
    pub fn vrc_with(&self, other: &Person, issued_ms: u64) -> ad4m_identity_core::vrc::Vrc {
        let (a, b) = if self.did() < other.did() {
            (self, other)
        } else {
            (other, self)
        };
        let terms = ad4m_identity_core::vrc::VrcTerms {
            a: a.did(),
            b: b.did(),
            context: "friends".into(),
            issued_ms,
            nonce: bs58::encode(&sha256(format!("vrc {} {}", a.name, b.name).as_bytes())[..16])
                .into_string(),
            key_a: "d1".into(),
            key_b: "d1".into(),
            kel_a: a.chain.head().hash,
            kel_b: b.chain.head().hash,
        };
        let sig_a = ad4m_identity_core::vrc::sign_terms(&terms, &a.device_key(1)).unwrap();
        let sig_b = ad4m_identity_core::vrc::sign_terms(&terms, &b.device_key(1)).unwrap();
        ad4m_identity_core::vrc::Vrc::from_parts(&terms, sig_a, sig_b).unwrap()
    }

    /// The person holds `new_master` as the master key, after a `recover` to it was pushed.
    pub fn recovered_to(&mut self, new_master: SigningKey) {
        self.recovered = Some(new_master);
    }

    /// A `recover` to `new_master` signed by it, with `approvals` (in ascending order of
    /// guardian), not pushed.
    pub fn recover_event(
        &self,
        policy: &ad4m_identity_core::GuardianPolicy,
        new_master: &SigningKey,
        next: String,
        approvals: Vec<ad4m_identity_core::Approval>,
    ) -> Event {
        let nonces = approvals.iter().map(|a| a.nonce.clone()).collect();
        build::recover(&self.chain, policy, new_master, next, nonces, approvals).unwrap()
    }
}
