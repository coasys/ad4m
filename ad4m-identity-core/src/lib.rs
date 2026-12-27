//! `ad4m-identity-core`: the `did:scid:coasys:1` identity core. The format spec
//! is `docs-src/identity/did-scid-coasys-1.md`; its rule ids (P1, L1, K1, …) are those of its
//! section 5.
//!
//! The key event log (KEL) is one chain type on `ad4m-hash-chain`: [`Event`] implements its
//! `Entry`, [`KelPolicy`] holds the spec's rules K1–K15, and [`fold`] gives a [`KelChain`]
//! whose `state()` is the [`KeyState`]. The core does no I/O and reads no clock (callers pass
//! `now`); it draws randomness only in `words::generate`. Features: `build` (event builders),
//! `words` (the 12 words and master-key derivation), `wasm` (wasm-bindgen exports). [`link`]
//! holds offers, claims and the match code of device linking; [`inbox`] the device inbox (HPKE
//! seals, payloads and their checks), [`record`] the private details record and [`requests`]
//! the request box. [`did_document`] derives the DID Core document of a log at a seq.

use serde_json::{json, Value};

mod event;
mod keys;
mod policy;
mod seal;
mod state;

pub mod device;
pub mod discovery;
pub mod document;
pub mod domain;
pub mod guardian_shares;
pub mod inbox;
pub mod key_log_file;
pub mod link;
pub mod lookup;
pub mod pow;
pub mod record;
pub mod recovery;
pub mod requests;
pub mod vouch;
pub mod vrc;

#[cfg(all(feature = "build", feature = "words"))]
pub mod browser_link;
#[cfg(feature = "build")]
pub mod build;
#[cfg(all(feature = "build", feature = "words"))]
pub mod holder;
#[cfg(all(feature = "build", feature = "words"))]
pub mod rotate_past;
#[cfg(all(feature = "build", feature = "words"))]
pub mod site_key;
#[cfg(all(feature = "build", feature = "words"))]
pub mod site_record;
#[cfg(all(feature = "build", feature = "words"))]
pub mod site_rotation;
#[cfg(feature = "wasm")]
pub mod wasm;
#[cfg(feature = "words")]
pub mod words;

pub use ad4m_hash_chain::{
    Chain, ChainError, ChainPolicy, Entry, ForkEvidence, Hash, Head, ImportOutcome, Multikey, Proof,
};
pub use document::{
    did_document, DidDocument, DocumentError, DocumentMetadata, VerificationMethod,
};
pub use domain::{
    signing_bytes, verify_signed, DomainError, HeadStatement, AGENT_RECORD_DOMAIN, HEAD_DOMAIN,
    LINK_DOMAIN, REQUEST_DOMAIN, SESSION_DOMAIN,
};
pub use event::{DeviceKey, Event, KeyLife, Kind, Op};
pub use keys::{
    decode_x25519_multikey, encode_x25519_multikey, is_ed25519_multikey, is_usable_x25519_multikey,
    is_x25519_multikey, x25519_multikey_of, x25519_secret_of_ed25519, X25519Secret,
};
pub use lookup::{ChainLookup, KeyListing, LogLookup, LookupError, Revocation};
pub use policy::{newer_format_message, FoldError, FormatError, KelPolicy};
pub use recovery::{
    approval_bytes, check_credentials_old_enough, policy_hash, verify_recover,
    verify_recovers_from, AppliedRecover, Approval, GuardianHead, GuardianPolicy, RecoverStatement,
    APPROVAL_DOMAIN,
};
pub use state::{KeyRecord, KeyState};
#[cfg(feature = "build")]
pub use vouch::sign_note;
pub use vouch::{verify_note, VouchNote, METHOD_EMAIL, VOUCH_DOMAIN};

/// The format identifier every event carries.
pub const FORMAT: &str = "coasys/1";
/// The identifier of format 2: format 1 plus the ops `guard` and `recover`. A build takes it only
/// with the `format-2` feature (spike); without it, `coasys/2` is a later format (`Format(Version)`).
pub const FORMAT_2: &str = "coasys/2";

/// Whether this build of the crate accepts format 2 (the `format-2` feature). Cargo turns a
/// feature on for every crate of one build when any crate asks for it, so a crate that must
/// never accept format 2 unless it opted in checks this constant at compile time (the store:
/// `identity-store/src/lib.rs`).
pub const KNOWS_FORMAT_2: bool = cfg!(feature = "format-2");

/// The number of a format this build accepts: 1 for `coasys/1`, 2 for `coasys/2` with the
/// `format-2` feature; `None` for any other string.
pub fn format_number(format: &str) -> Option<u32> {
    match format {
        FORMAT => Some(1),
        FORMAT_2 if KNOWS_FORMAT_2 => Some(2),
        _ => None,
    }
}
/// The prefix of every identity.
pub const DID_PREFIX: &str = "did:scid:coasys:1:";
/// The value of `scid` in event #0 while its SCID is computed (spec section 4).
pub const SCID_PLACEHOLDER: &str = "{SCID}";
/// The signing domain of log events.
pub const KEL_DOMAIN: &str = "coasys:kel";
/// The `proofPurpose` of every log proof.
pub const PROOF_PURPOSE: &str = "assertionMethod";
/// The largest event, in bytes of its canonical JSON text with its proofs (spec rule P7).
/// `offer` and `coSig` have no length of their own (a `rotate`'s `salt` is
/// exactly 16 bytes of base58btc, rule K13), so this bounds what one signed event can make every
/// verifier and host parse and store.
pub const EVENT_MAX_BYTES: usize = 64 * 1024;
/// The bytes of a next-key salt; a `rotate` carries it as base58btc (spec rule K13).
pub const SALT_LEN: usize = 16;

/// A key id: `m<n>` for master key *n*, `d<n>` for device keys.
pub type KeyId = String;

/// One log on the hash-chain module: `head()` and `hash_at()` give the head and the hash at each seq.
pub type KelChain = Chain<KelPolicy>;

/// `ad4m_hash_chain::fold::<KelPolicy>`: order and links in the module, rules K1–K15 in `KelPolicy`.
/// A log that holds a `recover` is refused with `ApprovalsUnchecked`: the guardians' keys sit in
/// other logs, so [`fold_with`] checks it.
pub fn fold(events: &[Event]) -> Result<KelChain, ChainError<FoldError>> {
    let chain = ad4m_hash_chain::fold(&KelPolicy, events)?;
    if chain.state().recovers.is_empty() {
        Ok(chain)
    } else {
        Err(ChainError::Policy(FoldError::ApprovalsUnchecked))
    }
}

/// [`fold`] for logs that may hold a `recover`: the structure rules of `KelPolicy`, then
/// [`verify_recover`] against `lookup`, the guardians' logs.
pub fn fold_with(
    events: &[Event],
    lookup: &dyn LogLookup,
) -> Result<KelChain, ChainError<FoldError>> {
    let chain = ad4m_hash_chain::fold(&KelPolicy, events)?;
    verify_recover(&chain, lookup).map_err(ChainError::Policy)?;
    Ok(chain)
}

/// [`fold`] for a host's own stored, already-verified log only: events a host reads back from its
/// own storage, each of which passed [`fold`], `KelChain::append` or [`import`] before it stored
/// it (`ad4m_hash_chain::fold_stored`). It leaves out checks that only refuse:
///
/// - the proofs' signatures (which proofs an event carries is still checked);
/// - a signing key the log already holds, a master on `rotate` included (rule K8);
/// - an `enc` key the log already holds, and a small-order `enc` (rule K9).
///
/// The first two cost the most (a signature per proof; a scan of every key per new signing key,
/// quadratic over a long log). The `enc` checks judge only what a new key may be: a log stored
/// before they applied must stay readable to its host. Every other rule runs, the canonical
/// X25519 encoding included, and the state changes the same, so it gives the same chain as
/// [`fold`] for every log `fold` accepts. Never call it on events from outside, a peer or a
/// client: a forged proof or a reused key would pass.
///
/// Behind the `stored-fold` feature, which only the identity store enables, so no executor,
/// wallet or wasm build can reach it by accident.
#[cfg(feature = "stored-fold")]
pub fn fold_stored(events: &[Event]) -> Result<KelChain, ChainError<FoldError>> {
    ad4m_hash_chain::fold_stored(&KelPolicy, events)
}

/// [`fold`] over events given as JSON: each one is parsed under the rules of its format first, and a
/// parse refusal is `ChainError::Policy(FoldError)` (unknown op or field, float, big integer, …).
pub fn fold_json(events: &[Value]) -> Result<KelChain, ChainError<FoldError>> {
    fold(&parse_events(events)?)
}

/// [`fold_with`] over events given as JSON.
pub fn fold_json_with(
    events: &[Value],
    lookup: &dyn LogLookup,
) -> Result<KelChain, ChainError<FoldError>> {
    fold_with(&parse_events(events)?, lookup)
}

/// The module's `import` with `KelPolicy`: sorts by `seq`, answers `Appended`, `AlreadyHave`,
/// `Gap` or `Fork`, and changes nothing unless it appended. `Appended` carries the events it
/// appended: a caller stores those, never its own copies (a stripped twin hashes the same).
/// A batch that appends a `recover` is refused with `ApprovalsUnchecked` and changes nothing:
/// [`import_with`] checks the approvals.
pub fn import(
    chain: &mut KelChain,
    events: &[Event],
) -> Result<ImportOutcome<Event>, ChainError<FoldError>> {
    if !events.iter().any(|e| matches!(e.op, Op::Recover { .. })) {
        return ad4m_hash_chain::import(chain, &KelPolicy, events);
    }
    let mut trial = chain.clone();
    let before = trial.state().recovers.len();
    let outcome = ad4m_hash_chain::import(&mut trial, &KelPolicy, events)?;
    if trial.state().recovers.len() > before {
        return Err(ChainError::Policy(FoldError::ApprovalsUnchecked));
    }
    *chain = trial;
    Ok(outcome)
}

/// [`import`] for batches that may hold a `recover`: the new events pass the structure rules,
/// then the approvals of every new `recover` pass [`verify_recover`] against `lookup`. `chain`
/// changes only when both hold.
pub fn import_with(
    chain: &mut KelChain,
    events: &[Event],
    lookup: &dyn LogLookup,
) -> Result<ImportOutcome<Event>, ChainError<FoldError>> {
    let mut trial = chain.clone();
    let first_new = chain.head().seq.saturating_add(1);
    let outcome = ad4m_hash_chain::import(&mut trial, &KelPolicy, events)?;
    recovery::verify_recovers_from(&trial, first_new, lookup).map_err(ChainError::Policy)?;
    *chain = trial;
    Ok(outcome)
}

/// [`import`] over events given as JSON.
pub fn import_json(
    chain: &mut KelChain,
    events: &[Value],
) -> Result<ImportOutcome<Event>, ChainError<FoldError>> {
    import(chain, &parse_events(events)?)
}

/// [`import_with`] over events given as JSON.
pub fn import_json_with(
    chain: &mut KelChain,
    events: &[Value],
    lookup: &dyn LogLookup,
) -> Result<ImportOutcome<Event>, ChainError<FoldError>> {
    import_with(chain, &parse_events(events)?, lookup)
}

fn parse_events(events: &[Value]) -> Result<Vec<Event>, ChainError<FoldError>> {
    events
        .iter()
        .map(|v| Event::from_json(v).map_err(ChainError::Policy))
        .collect()
}

/// The `ChainErrorCode` JSON of a fold or import error, as the wasm exports throw it. A KEL
/// refusal is `{"code": "policy", "reason": <FoldError name>, "detail": <message>}`, plus
/// `"format": <FormatError name>` for a `FoldError::Format`.
pub fn error_code(e: &ChainError<FoldError>) -> Value {
    match e {
        ChainError::Policy(fold) => {
            let mut code =
                json!({"code": "policy", "reason": fold.name(), "detail": fold.to_string()});
            if let FoldError::Format(format) = fold {
                code["format"] = Value::String(format.name().to_string());
            }
            code
        }
        other => other.code(),
    }
}

/// The event hash: `multihash_b58(sha256(JCS(event without proof)))`
/// (`ad4m_hash_chain::entry_hash::<Event>`). Fails only for an integer at or above 2^53.
pub fn event_hash(event: &Event) -> Result<Hash, FormatError> {
    ad4m_hash_chain::entry_hash(event).map_err(FormatError::from)
}

/// The SCID (spec section 4, rule K1): the hash of event #0 with `"scid": "{SCID}"` and no
/// proof. The `scid` and `proof` that `event0` holds are ignored.
pub fn derive_scid(event0: &Event) -> Result<String, FormatError> {
    let mut body = event0.clone();
    body.scid = SCID_PLACEHOLDER.to_string();
    body.proof.clear();
    event_hash(&body)
}

/// The identity of a SCID: `did:scid:coasys:1:<scid>`.
pub fn did_of(scid: &str) -> String {
    format!("{DID_PREFIX}{scid}")
}

/// The SCID of a `did:scid:coasys:1` identity, if `did` is one and its SCID is a sha2-256 multihash.
pub fn scid_of(did: &str) -> Option<&str> {
    let scid = did.strip_prefix(DID_PREFIX)?;
    ad4m_hash_chain::decode_hash(scid).ok()?;
    Some(scid)
}

/// The verification method of a key of an identity: `<did>#<keyId>`.
pub fn verification_method(did: &str, key_id: &str) -> String {
    format!("{did}#{key_id}")
}

/// The next-key commitment (spec section 4):
/// `multihash_b58(sha256(JCS({"key": key, "salt": salt})))`, where `salt` is base58btc (no
/// multibase prefix) of the 16-byte salt.
pub fn commitment(key: &str, salt: &str) -> Hash {
    // An object of two strings holds no number, so it always has a canonical form.
    let text = ad4m_hash_chain::canonical_json(&json!({ "key": key, "salt": salt }))
        .expect("an object of strings has a canonical form");
    ad4m_hash_chain::hash_bytes(text.as_bytes())
}
