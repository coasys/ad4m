//! The one place the executor decides what a `did:scid:coasys:1` says: which key speaks for an
//! identity (for expressions and links) and the DID document of a DID URL (section 8 of
//! `docs-src/identity/did-scid-coasys-1.md`).
//!
//! - [`key_valid_at_anchor`] and [`verify_expression`]: a device key's signature for its
//!   person, by the cached log up to its accepted, store-signed head (refreshed once from the
//!   store when the cache does not admit the key). Events past that head, or from a foreign
//!   `src`, never make a key speak.
//! - [`Resolver::resolve`]: a DID URL (`did:scid:coasys:1:<scid>[?src=…&versionId=…][#dN]`) or a
//!   bare device `did:key` to a DID Core resolution result, through the [`KelCache`] and the
//!   [`IdentityBackend`]. The cache only extends: a log from any source is imported, never put
//!   in place of a held one; a fork is recorded and reported.
//!
//! A `src` is a request to an address someone else chose. The configured store is read through
//! the agent language; a foreign `src` is read by the executor itself ([`SrcFetch`]), HTTPS
//! only, connecting only to public addresses ([`is_public`]) and following no redirect, unless
//! `identity.allowPrivateSrc` is set (see `src_fetch.rs` and `AGENTS.md`).

use std::collections::{HashMap, HashSet};
#[cfg(not(target_arch = "wasm32"))]
use std::net::IpAddr;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex as StdMutex};
use std::time::Duration;

use crate::rt::time::Instant;

#[cfg(not(target_arch = "wasm32"))]
use ad4m_identity_core::{did_document, Event, ForkEvidence, ImportOutcome};
use ad4m_identity_core::{did_of, scid_of, KelChain};
use serde_json::Value;

use super::backend::{IdentityBackend, IdentityError};
#[cfg(not(target_arch = "wasm32"))]
use super::cache::{fold_log, holding_rival, Ingested, MAX_PAGES, MAX_SRC_LOG_BYTES};
use super::cache::{
    scid_from, CacheError, KelCache, KeyLookup, KeyMap, PendingHold, RefreshCheck, TrustedLog,
};
#[cfg(not(target_arch = "wasm32"))]
use super::src_fetch::{refuse_private_host, SrcFetch};
#[cfg(not(target_arch = "wasm32"))]
use super::types::{
    convert, DidDocumentMetadata, DidResolutionMetadata, DidResolutionResult, ForkRecord,
    SkippedSource,
};
#[cfg(not(target_arch = "wasm32"))]
use super::verdict::KeyVerdict;
use super::verdict::{judge, LinkFacts, LinkVerdict, SignerLog};

/// The representation the resolver writes.
#[cfg(not(target_arch = "wasm32"))]
pub const DID_LD_JSON: &str = "application/did+ld+json";
/// How long a failed fetch from a foreign host keeps the resolver from asking it again for the
/// same identity.
#[cfg(not(target_arch = "wasm32"))]
pub const MISS_TTL: Duration = Duration::from_secs(300);
/// The most events a page holds (`identity-store`'s page size).
#[cfg(not(target_arch = "wasm32"))]
const PAGE_EVENTS: usize = 256;
/// How long (seconds) a log refreshed from the configured store may admit a key before the
/// next admission refreshes it again ([`verify_expression`]).
pub const ADMIT_FRESHNESS: u64 = 60;
/// How long (seconds) after a read of a log [`Resolver::prepare`] leaves it alone although the
/// store confirmed no head in the last [`ADMIT_FRESHNESS`]: a read that failed, or ended on a
/// head the store did not confirm, is tried again after this, not after the whole window.
pub const REFRESH_RETRY: u64 = 5;
/// The most signers the key map does not know that one [`Resolver::prepare`] asks the key
/// index about; the rest wait for a later batch or the re-check.
pub const DISCOVERY_PER_BATCH: usize = 64;
/// Bounds of the in-memory maps (failed fetches, confirmed keys).
const MAP_BOUND: usize = 4096;
/// How long the resolver stops asking the key index after it failed to answer, so an outage
/// fails fast into `Unavailable`.
pub const BREAKER: Duration = Duration::from_secs(30);
/// How long a failed admission read of one identity's log backs off before the next
/// [`Resolver::session_key`] tries the store again: a few seconds, per identity, so an
/// unreachable store is not paid a read timeout per login attempt.
#[cfg(not(target_arch = "wasm32"))]
const SESSION_READ_BACKOFF: Duration = Duration::from_secs(5);
/// The least time between two fresh store reads of one identity that a login for a key its
/// cached log does not list asks for ([`Resolver::unlisted_read_due`]): a few seconds, so an
/// anonymous caller with self-made keys cannot make one store read per challenge.
pub const UNLISTED_READ_FLOOR: Duration = Duration::from_secs(5);

/// The most identities `admission_failed` remembers a failed read for: past it the
/// oldest goes, as `note_refreshed`'s bound does. Per-identity backoff, never a
/// global one.
#[cfg(not(target_arch = "wasm32"))]
const ADMISSION_FAILED_BOUND: usize = 1024;

// ---------------------------------------------------------------------------------------------
// Keys that speak for an identity
// ---------------------------------------------------------------------------------------------

/// Whether the signing multikey `key` speaks for `did` by the cached log alone, read up to its
/// trusted seq ([`KelCache::trusted`]: the accepted, store-signed head): the log lists it as a
/// device key (a master signs the log, never for the person), valid at that seq and without the
/// bot mark. A key added past the trusted seq does not count yet, nor
/// does a revocation past it. `false` when the cache holds no log of `did`, no store-signed head
/// of it, or cannot read it: a log only a foreign `src` served shows its keys but proves nothing
/// about whose they are (spec section 11). `IdentityService::identity_of` reads it.
pub async fn key_speaks_for(cache: &KelCache, did: &str, key: &str) -> bool {
    let Some((chain, trusted)) = trusted_log(cache, did).await else {
        return false;
    };
    let state = chain.state();
    let Some(id) = device_key_id(state, key) else {
        return false;
    };
    state.speaks_for_person(&id) && state.key_valid_at(&id, trusted)
}

/// The id (`d<n>`) of the device key whose signing multikey is `key`; `None` for a master key
/// or a key the log does not list. A master signs the log's events, never for the person.
/// The id of `key` among the log's device keys, never a master (`KeyState::device_key_id_of`).
pub(super) fn device_key_id(state: &ad4m_identity_core::KeyState, key: &str) -> Option<String> {
    state.device_key_id_of(&key.to_string()).cloned()
}

/// The cached log of `did` and its trusted seq ([`KelCache::trusted`]); `None` without one or
/// when the cache cannot read it.
async fn trusted_log(cache: &KelCache, did: &str) -> Option<(KelChain, u64)> {
    match cache.trusted(scid_from(did)).await {
        Ok(found) => found,
        Err(e) => {
            log::warn!("identity: the cached log of {did} is unreadable: {e}");
            None
        }
    }
}

/// Verifies `expr`, authored by a `did:scid`, whose `proof.key` must be the bare `did:key` of a
/// key the author's log in `cache` lists, and whose own signature must hold under that key.
///
/// `record` is the expression's `proof.record`, which the agent language adds to a `did:scid`
/// profile: `{version, anchor, sig}` of the agent record it came in. The key counts at the
/// record's anchor: the record signature must hold ([`record_signature_holds`]) and the key be
/// valid at the anchor ([`key_valid_at_anchor`]). A profile signed before a revocation stays
/// valid after it. A `record` that does not hold makes the expression invalid. The
/// expression's own timestamp does not count: the signer states it.
///
/// The log counts only up to its trusted seq: an `add` carries only the master's signature, so
/// a log a foreign `src` served may list anyone's key. The log is refreshed once from the
/// configured store through `backend` (which advances the accepted head) and checked again when
/// the cached log does not admit the key (no log or no store-signed head yet, a trusted seq
/// below the anchor, or a device added since), and when it does admit it but last refreshed
/// more than [`ADMIT_FRESHNESS`] seconds ago in this run (a restart makes every log stale).
/// Offline: a refresh that fails (store unreachable) leaves the cached trusted head to answer.
pub async fn verify_expression<T: serde::Serialize>(
    cache: &KelCache,
    backend: Option<&dyn IdentityBackend>,
    expr: &crate::types::Expression<T>,
    record: &Value,
) -> Result<bool, anyhow::Error> {
    let now = super::now();
    verify_expression_at(cache, backend, expr, record, now).await
}

/// [`verify_expression`] by the clock `now` (unix seconds): the freshness window is judged at
/// `now`.
pub(crate) async fn verify_expression_at<T: serde::Serialize>(
    cache: &KelCache,
    backend: Option<&dyn IdentityBackend>,
    expr: &crate::types::Expression<T>,
    record: &Value,
    now: u64,
) -> Result<bool, anyhow::Error> {
    let Some(key) = expr
        .proof
        .key
        .strip_prefix("did:key:")
        .filter(|key| ad4m_hash_chain::decode_ed25519_multikey(key).is_some())
    else {
        return Ok(false);
    };
    let Some(record) = RecordProof::read(record) else {
        return Ok(false);
    };
    // The anchor counts only through the record signature: check it before the log.
    if !record_signature_holds(expr, key, &record)? {
        return Ok(false);
    }
    let admits = || key_valid_at_anchor(cache, &expr.author, key, record.anchor);
    let mut admitted = admits().await;
    if let Some(backend) = backend {
        // Admitted or not, a log is read from the store at most once per window: a key that
        // does not speak (or an author the store lacks) must not cost a store call per read.
        if !cache.refreshed_within(scid_from(&expr.author), now, ADMIT_FRESHNESS) {
            // A failed refresh changes nothing in the cache: the cached trusted head answers.
            // It counts as an attempt, so an unreachable store is tried once per window, not on
            // every read.
            if let Err(e) = cache.refresh(backend, &expr.author).await {
                log::info!("identity: refresh of {} failed ({e})", expr.author);
                cache.note_refreshed(scid_from(&expr.author), now);
            }
            admitted = admits().await;
        }
    }
    if !admitted {
        return Ok(false);
    }
    crate::agent::signatures::verify_by(expr, &expr.proof.key)
}

/// `proof.record` on a `did:scid` profile expression: the agent record's `version`, `anchor`
/// and `sig` (`ad4m_ldk::identity::AgentRecordProof`). A member it does not name makes it
/// malformed: nothing unsigned rides along.
#[derive(Debug, Clone, serde::Deserialize)]
#[serde(deny_unknown_fields)]
pub struct RecordProof {
    pub version: u64,
    pub anchor: u64,
    pub sig: String,
}

impl RecordProof {
    fn read(value: &Value) -> Option<RecordProof> {
        serde_json::from_value(value.clone()).ok()
    }
}

/// Whether `record.sig` is `key`'s `coasys:agent-record` signature over the agent record
/// `{profile, version, anchor}`, `profile` being `expr` as the record stores it: `author`,
/// `timestamp`, `data` and `proof: {key, signature}`, without `proof.record` or the
/// `proof.valid`/`proof.invalid` flags (the typed expression carries none of them).
fn record_signature_holds<T: serde::Serialize>(
    expr: &crate::types::Expression<T>,
    key: &str,
    record: &RecordProof,
) -> Result<bool, anyhow::Error> {
    let agent_record = ad4m_ldk::identity::AgentRecord {
        did: expr.author.clone(),
        profile: serde_json::to_value(expr)?,
        version: record.version,
        signed_by: expr.proof.key.clone(),
        anchor: Some(record.anchor),
        sig: record.sig.clone(),
    };
    Ok(
        ad4m_hash_chain::decode_proof_value(&agent_record.sig).is_some_and(|sig| {
            ad4m_identity_core::verify_signed(
                ad4m_identity_core::AGENT_RECORD_DOMAIN,
                &agent_record.signed_value(),
                key,
                &sig,
            )
        }),
    )
}

/// Whether the signing multikey `key` spoke for `did` at seq `anchor` of the cached log: the
/// anchor is at or below the log's trusted seq ([`KelCache::trusted`]: the accepted,
/// store-signed head), and the log lists `key` as a device key, valid at the anchor and without
/// the bot mark (the rule the store and the agent language apply to an agent record). A key revoked at seq N signs nothing valid anchored at or after N.
pub async fn key_valid_at_anchor(cache: &KelCache, did: &str, key: &str, anchor: u64) -> bool {
    let Some((chain, trusted)) = trusted_log(cache, did).await else {
        return false;
    };
    if anchor > trusted {
        return false;
    }
    let state = chain.state();
    let Some(id) = device_key_id(state, key) else {
        return false;
    };
    state.speaks_for_person(&id) && state.key_valid_at(&id, anchor)
}

// ---------------------------------------------------------------------------------------------
// Links: the verdict and the signer's person
// ---------------------------------------------------------------------------------------------

/// Who a signing key speaks for.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Author {
    /// A device key of a person's log. `revoked`: the seq that revoked it, at or below the
    /// trusted seq.
    Person {
        did: String,
        key_id: String,
        revoked: Option<u64>,
    },
    /// A bot key: it sits in its owner's log with the bot mark.
    Bot { owner: String, key_id: String },
    /// No log lists the key (a device-only identity), or the key does not parse.
    NoLog,
    /// The lookup failed. Callers that count or filter treat it as no person.
    Unavailable,
}

/// The signing multikey of a `did:key` DID; `None` for another DID or a malformed key.
pub fn multikey_of(did: &str) -> Option<&str> {
    did.strip_prefix("did:key:")
        .filter(|key| ad4m_hash_chain::decode_ed25519_multikey(key).is_some())
}

/// [`Author`] of `key` in the trusted log of `scid`. A master key speaks for no person.
fn author_in(scid: &str, log: &TrustedLog, key: &str) -> Author {
    let state = &log.state;
    let Some(id) = device_key_id(state, key) else {
        return Author::NoLog;
    };
    let revoked = state
        .keys
        .get(&id)
        .and_then(|r| r.revoked)
        .filter(|r| *r <= log.trusted);
    if state.is_bot(&id) {
        Author::Bot {
            owner: did_of(scid),
            key_id: id,
        }
    } else if state.is_sign_in(&id) {
        // It signs web logins only: a link under it is nobody's word.
        Author::NoLog
    } else {
        Author::Person {
            did: did_of(scid),
            key_id: id,
            revoked,
        }
    }
}

/// The verdict of a signed expression and the person it counts for.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CheckedLink {
    pub verdict: LinkVerdict,
    /// The `did:scid` of the signer's person (a bot's owner), only for a `Valid` link whose
    /// signer a log lists.
    pub person: Option<String>,
    /// The signer's key is a bot key of `person`'s log (the bot mark): the link counts for
    /// the person, authored by their bot. Only with `person`.
    pub by_bot: bool,
}

/// Checks `expr` by what `map` holds, with no I/O: the signature (the bytes its proof names),
/// then the signer's log ([`judge`]). `entered_after_revoke`: where the expression entered the
/// space's ordered history against its key's `revoke` (`None`: no order).
pub fn check_signed_with<T: serde::Serialize>(
    expr: &crate::types::Expression<T>,
    map: &KeyMap,
    entered_after_revoke: Option<bool>,
    now: u64,
) -> CheckedLink {
    check_signed_with_provenance(expr, map, entered_after_revoke, None, now, |_| false)
}

/// [`check_signed_with`]; `own(author)`: this executor signs `expr` itself, now (the local
/// write path, by one of its own agents), so no head the store confirmed within the window is
/// asked of it. Never for a link that arrived from a peer, whichever key signed it. Asked only
/// when the head is stale, so the local write pays for it only then.
pub fn check_signed_with_provenance<T: serde::Serialize>(
    expr: &crate::types::Expression<T>,
    map: &KeyMap,
    entered_after_revoke: Option<bool>,
    received_at: Option<u64>,
    now: u64,
    own: impl Fn(&str) -> bool,
) -> CheckedLink {
    check_signed_inner(expr, map, entered_after_revoke, received_at, now, own, None)
}

/// What the bulk import read about its file's signers before it judges their links
/// ([`Resolver::read_import_signers`]). A load outlasts [`ADMIT_FRESHNESS`], and a large one
/// the map's "no log" answers, so the answers read for it hold until its last link. The logs
/// themselves are read from the live key map, which keeps them while this lives: a revocation
/// that reaches it during the load counts. `default` is nothing read (no identity module).
#[derive(Debug, Default)]
pub struct ImportSigners {
    /// When the reading began (unix seconds).
    read_since: Option<u64>,
    /// Multikeys the store said no log lists.
    no_log: HashSet<String>,
    /// Every signer of the file, held in the key map ([`KeyMap::hold`]): a file with more
    /// signers than the map's bound must not drop the logs of its earlier batches.
    _hold: PendingHold,
}

/// [`check_signed_with_provenance`] for the bulk import. A listed signer is admitted on a head
/// confirmed for this import (within [`ADMIT_FRESHNESS`] of the start of `signers`' reading),
/// and a signer `signers` found no log for is one no log lists. A signer neither `map` nor
/// `signers` has an answer for was never read: its unanchored link is `CantCheck` (the periodic
/// re-check reads the log and judges it). Never `own`: an import hands in links already signed.
pub fn check_signed_import_with<T: serde::Serialize>(
    expr: &crate::types::Expression<T>,
    map: &KeyMap,
    signers: &ImportSigners,
    received_at: Option<u64>,
    now: u64,
) -> CheckedLink {
    check_signed_inner(expr, map, None, received_at, now, |_| false, Some(signers))
}

/// The one judgement behind both. `import`: the link is a bulk import's, whose answers about
/// its signers `import` holds; a signer with no answer waits (`CantCheck`) for its unanchored
/// link, as a signer held pending does.
fn check_signed_inner<T: serde::Serialize>(
    expr: &crate::types::Expression<T>,
    map: &KeyMap,
    entered_after_revoke: Option<bool>,
    received_at: Option<u64>,
    now: u64,
    own: impl Fn(&str) -> bool,
    import: Option<&ImportSigners>,
) -> CheckedLink {
    let signature_holds = crate::agent::signatures::signature_holds(expr);
    let signer = multikey_of(&expr.author);
    let mut lookup = signer.map_or(KeyLookup::NoLog, |key| map.lookup(key));
    if matches!(lookup, KeyLookup::Unknown)
        && signer.is_some_and(|key| import.is_some_and(|i| i.no_log.contains(key)))
    {
        lookup = KeyLookup::NoLog;
    }
    let admit_at = import.and_then(|i| i.read_since).unwrap_or(now);
    let log = match &lookup {
        KeyLookup::Listed { log, .. } => SignerLog::Listed {
            state: &log.state,
            trusted: log.trusted,
        },
        KeyLookup::NoLog => SignerLog::NoLog,
        KeyLookup::Unknown => SignerLog::Unknown,
    };
    let verdict = judge(&LinkFacts {
        signature_holds,
        signer: signer.unwrap_or_default(),
        anchor: expr.proof.anchor,
        log,
        entered_after_revoke,
        received_at,
    });
    // A link not counted yet is admitted only on a head the store confirmed within
    // `ADMIT_FRESHNESS`, whatever its anchor: an older head may miss a revocation of its key.
    // A stale head says `CantCheck` until a refresh lands (the periodic re-check reads those
    // links again). A link already counted keeps its order (`Some(false)`).
    let verdict = match (&verdict, &lookup) {
        (LinkVerdict::Valid, KeyLookup::Listed { scid, .. })
            if entered_after_revoke != Some(false)
                && !map.admits(scid, admit_at, ADMIT_FRESHNESS)
                && !own(&expr.author) =>
        {
            LinkVerdict::CantCheck
        }
        // Asked about and unanswered (the discovery cap, an index not answering): not a key
        // no log lists, so its unanchored link waits too. Not one this executor signs itself:
        // a local identity's log is pinned in the map, so an own key the map does not know has
        // none.
        (LinkVerdict::Valid, KeyLookup::Unknown)
            if signer.is_some_and(|k| import.is_some() || map.is_pending(k))
                && !own(&expr.author) =>
        {
            LinkVerdict::CantCheck
        }
        _ => verdict,
    };
    let (person, by_bot) = match (&verdict, &lookup, signer) {
        (LinkVerdict::Valid, KeyLookup::Listed { scid, log }, Some(key)) => {
            match author_in(scid, log, key) {
                Author::Person { did, .. } => (Some(did), false),
                Author::Bot { owner, .. } => (Some(owner), true),
                Author::NoLog | Author::Unavailable => (None, false),
            }
        }
        _ => (None, false),
    };
    CheckedLink {
        verdict,
        person,
        by_bot,
    }
}

// ---------------------------------------------------------------------------------------------
// DID URLs
// ---------------------------------------------------------------------------------------------

/// A DID Core resolution error.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
#[cfg(not(target_arch = "wasm32"))]
pub enum ResolveError {
    #[error("invalidDid: {0}")]
    InvalidDid(String),
    #[error("invalidDidUrl: {0}")]
    InvalidDidUrl(String),
    #[error("methodNotSupported: {0}")]
    MethodNotSupported(String),
    #[error("notFound: {0}")]
    NotFound(String),
    #[error("representationNotSupported: {0}")]
    RepresentationNotSupported(String),
    #[error("internalError: {0}")]
    Internal(String),
}

#[cfg(not(target_arch = "wasm32"))]
impl ResolveError {
    /// The DID Core error code.
    pub fn code(&self) -> &'static str {
        match self {
            ResolveError::InvalidDid(_) => "invalidDid",
            ResolveError::InvalidDidUrl(_) => "invalidDidUrl",
            ResolveError::MethodNotSupported(_) => "methodNotSupported",
            ResolveError::NotFound(_) => "notFound",
            ResolveError::RepresentationNotSupported(_) => "representationNotSupported",
            ResolveError::Internal(_) => "internalError",
        }
    }

    fn message(&self) -> &str {
        match self {
            ResolveError::InvalidDid(m)
            | ResolveError::InvalidDidUrl(m)
            | ResolveError::MethodNotSupported(m)
            | ResolveError::NotFound(m)
            | ResolveError::RepresentationNotSupported(m)
            | ResolveError::Internal(m) => m,
        }
    }
}

/// A parsed `did:scid:coasys:1` DID URL. Parameter values and the fragment are percent-decoded.
#[derive(Clone, Debug, PartialEq, Eq)]
#[cfg(not(target_arch = "wasm32"))]
pub struct ScidUrl {
    /// The DID: the part before `?` and `#`.
    pub did: String,
    pub scid: String,
    pub src: Option<String>,
    pub version_id: Option<u64>,
    /// The key id of the fragment (`d1`, `d1-enc`).
    pub fragment: Option<String>,
}

/// What a DID URL names.
#[derive(Clone, Debug, PartialEq, Eq)]
#[cfg(not(target_arch = "wasm32"))]
pub enum Target {
    Scid(ScidUrl),
    /// A bare device `did:key`: its signing multikey.
    Key(String),
}

/// Percent-decodes `s`; a `%` not followed by two hex digits, or bytes that are not UTF-8,
/// make the DID URL invalid.
#[cfg(not(target_arch = "wasm32"))]
fn percent_decode(s: &str, what: &str) -> Result<String, ResolveError> {
    let bytes = s.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%' {
            let ok = bytes.len() > i + 2
                && bytes[i + 1].is_ascii_hexdigit()
                && bytes[i + 2].is_ascii_hexdigit();
            if !ok {
                return Err(ResolveError::InvalidDidUrl(format!(
                    "{what}: a % without two hex digits"
                )));
            }
            i += 3;
        } else {
            i += 1;
        }
    }
    percent_encoding::percent_decode_str(s)
        .decode_utf8()
        .map(|c| c.into_owned())
        .map_err(|_| ResolveError::InvalidDidUrl(format!("{what}: not UTF-8 once decoded")))
}

/// `did:<method>:<id>` by DID Core's syntax (method: lower-case letters and digits).
#[cfg(not(target_arch = "wasm32"))]
fn is_some_did(s: &str) -> bool {
    let Some(rest) = s.strip_prefix("did:") else {
        return false;
    };
    match rest.split_once(':') {
        Some((method, id)) => {
            !method.is_empty()
                && method
                    .bytes()
                    .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
                && !id.is_empty()
        }
        None => false,
    }
}

/// Parses a DID URL (section 8): `did:scid:coasys:1:<scid>[?<params>][#<keyId>]`, or a bare
/// `did:key:<Ed25519 multikey>`. Reads `src` and `versionId`; `versionTime` is refused (the log
/// holds no time); other parameters are ignored. A parameter given twice is refused.
#[cfg(not(target_arch = "wasm32"))]
pub fn parse_did_url(input: &str) -> Result<Target, ResolveError> {
    if input.is_empty() {
        return Err(ResolveError::InvalidDid("empty".into()));
    }
    if input
        .chars()
        .any(|c| c.is_whitespace() || c.is_control() || !c.is_ascii())
    {
        return Err(ResolveError::InvalidDidUrl(
            "a DID URL is ASCII without spaces (percent-encode the rest)".into(),
        ));
    }
    let (rest, fragment) = match input.split_once('#') {
        Some((rest, fragment)) => (rest, Some(fragment)),
        None => (input, None),
    };
    let (did_part, query) = match rest.split_once('?') {
        Some((did, query)) => (did, Some(query)),
        None => (rest, None),
    };

    if let Some(key) = did_part.strip_prefix("did:key:") {
        if query.is_some() || fragment.is_some() || key.contains('/') {
            return Err(ResolveError::InvalidDidUrl(
                "a did:key resolves bare: no path, parameters or fragment".into(),
            ));
        }
        if ad4m_hash_chain::decode_ed25519_multikey(key).is_none() {
            return Err(ResolveError::InvalidDid(format!(
                "{did_part} is not an Ed25519 did:key"
            )));
        }
        return Ok(Target::Key(key.to_string()));
    }

    let (did, path) = match did_part.find('/') {
        Some(at) => (&did_part[..at], Some(&did_part[at..])),
        None => (did_part, None),
    };
    let Some(scid) = scid_of(did) else {
        if did.starts_with(ad4m_identity_core::DID_PREFIX) || !is_some_did(did) {
            return Err(ResolveError::InvalidDid(format!(
                "{did} is not a did:scid:coasys:1"
            )));
        }
        return Err(ResolveError::MethodNotSupported(format!(
            "this resolver reads did:scid:coasys:1 and device did:key, not {did}"
        )));
    };
    if path.is_some() {
        return Err(ResolveError::InvalidDidUrl(
            "a did:scid:coasys:1 URL has no path".into(),
        ));
    }

    let mut src = None;
    let mut version_id = None;
    for param in query.unwrap_or("").split('&').filter(|p| !p.is_empty()) {
        let (key, value) = param.split_once('=').ok_or_else(|| {
            ResolveError::InvalidDidUrl(format!("the parameter {param} has no value"))
        })?;
        let key = percent_decode(key, "a parameter name")?;
        match key.as_str() {
            "src" => {
                let value = percent_decode(value, "src")?;
                if value.is_empty() {
                    return Err(ResolveError::InvalidDidUrl("src is empty".into()));
                }
                if src.replace(value).is_some() {
                    return Err(ResolveError::InvalidDidUrl("src given twice".into()));
                }
            }
            "versionId" => {
                let value = percent_decode(value, "versionId")?;
                let seq = (!value.is_empty() && value.bytes().all(|b| b.is_ascii_digit()))
                    .then(|| value.parse::<u64>().ok())
                    .flatten()
                    .ok_or_else(|| {
                        ResolveError::InvalidDidUrl(format!(
                            "versionId {value} is not a decimal seq"
                        ))
                    })?;
                if version_id.replace(seq).is_some() {
                    return Err(ResolveError::InvalidDidUrl("versionId given twice".into()));
                }
            }
            "versionTime" => {
                return Err(ResolveError::InvalidDidUrl(
                    "versionTime is not supported: the log holds no time; use versionId".into(),
                ))
            }
            _ => {}
        }
    }

    let fragment = match fragment {
        None => None,
        Some(f) => {
            let f = percent_decode(f, "the fragment")?;
            let ok = !f.is_empty()
                && f.bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_' || b == b'.');
            if !ok {
                return Err(ResolveError::InvalidDidUrl(format!(
                    "the fragment #{f} is not a key id"
                )));
            }
            Some(f)
        }
    };

    Ok(Target::Scid(ScidUrl {
        did: did.to_string(),
        scid: scid.to_string(),
        src,
        version_id,
        fragment,
    }))
}

/// An HTTPS base a `src` names: `https://<host>[:port][/path]`.
#[derive(Clone, Debug, PartialEq, Eq)]
#[cfg(not(target_arch = "wasm32"))]
pub struct HttpsBase {
    pub url: url::Url,
    /// `https://<host>[:port][/path]`, without a trailing `/`.
    pub base: String,
    /// `<host>[:port][/path]`: the `src` form, and the `coasys:source` of an answer.
    pub label: String,
}

#[cfg(not(target_arch = "wasm32"))]
impl HttpsBase {
    fn from_url(url: url::Url) -> Result<Self, String> {
        if !url.username().is_empty() || url.password().is_some() {
            return Err("a src carries no user info".into());
        }
        if url.query().is_some() || url.fragment().is_some() {
            return Err("a src carries no query or fragment".into());
        }
        let host = url.host_str().ok_or("a src names a host")?.to_string();
        let port = url.port().map(|p| format!(":{p}")).unwrap_or_default();
        let path = url.path().trim_end_matches('/').to_string();
        let label = format!("{host}{port}{path}");
        Ok(HttpsBase {
            base: format!("https://{label}"),
            url,
            label,
        })
    }

    /// The same endpoint as `other`, by host, port (the scheme's default when absent) and path.
    fn same_endpoint(&self, other: &url::Url) -> bool {
        self.url.host_str() == other.host_str()
            && self.url.port_or_known_default() == other.port_or_known_default()
            && self.url.path().trim_end_matches('/') == other.path().trim_end_matches('/')
    }
}

/// What a `src` names (section 8, step 1).
#[derive(Clone, Debug, PartialEq, Eq)]
#[cfg(not(target_arch = "wasm32"))]
pub enum SrcKind {
    Https(HttpsBase),
    /// A scheme this resolver has no adapter for: the source is skipped.
    Unsupported(String),
}

/// Reads a `src` (already percent-decoded). It has a scheme when it starts with an RFC 3986
/// scheme and a `:` not followed by a port (digits, then `/` or the end); without one it is an
/// HTTPS base with `https://` left out.
#[cfg(not(target_arch = "wasm32"))]
pub fn parse_src(src: &str) -> Result<SrcKind, String> {
    let scheme_end = src.find(':').filter(|&at| {
        let scheme = &src[..at];
        let mut chars = scheme.chars();
        let valid = chars.next().is_some_and(|c| c.is_ascii_alphabetic())
            && chars.all(|c| c.is_ascii_alphanumeric() || matches!(c, '+' | '-' | '.'));
        let after = &src[at + 1..];
        let digits = after.bytes().take_while(u8::is_ascii_digit).count();
        let is_port = digits > 0 && matches!(after.as_bytes().get(digits), None | Some(b'/'));
        valid && !is_port
    });
    let rest = match scheme_end {
        Some(at) if src[..at].eq_ignore_ascii_case("https") => {
            match src[at + 1..].strip_prefix("//") {
                Some(rest) => rest,
                None => return Err("https: needs //".into()),
            }
        }
        Some(at) => return Ok(SrcKind::Unsupported(src[..at].to_ascii_lowercase())),
        None => src,
    };
    if rest.contains('\\') {
        return Err("a src has no backslash".into());
    }
    let url = url::Url::parse(&format!("https://{rest}")).map_err(|e| format!("{e}"))?;
    HttpsBase::from_url(url).map(SrcKind::Https)
}

/// Whether `ip` is a public unicast address: not loopback, private (RFC 1918, fc00::/7),
/// link-local, CGNAT (100.64/10), benchmarking (198.18/15), multicast, unspecified, "this
/// network" (0/8), reserved (240/4, broadcast) or IETF protocol (192.0.0/24). An IPv6 address
/// that carries an IPv4 one (mapped `::ffff:a.b.c.d`, compatible `::a.b.c.d`, NAT64
/// `64:ff9b::/96`, 6to4 `2002::/16`) is judged by that IPv4 address. The local-use NAT64
/// prefix `64:ff9b:1::/48` is never public (RFC 8215: not globally routable; and for a /48
/// prefix RFC 6052 does not place the IPv4 address in the last 32 bits).
#[cfg(not(target_arch = "wasm32"))]
pub fn is_public(ip: IpAddr) -> bool {
    fn v4_public(ip: std::net::Ipv4Addr) -> bool {
        let o = ip.octets();
        !(o[0] == 0
            || o[0] == 10
            || o[0] == 127
            || (o[0] == 100 && (o[1] & 0xc0) == 64)
            || (o[0] == 169 && o[1] == 254)
            || (o[0] == 172 && (o[1] & 0xf0) == 16)
            || (o[0] == 192 && o[1] == 168)
            || (o[0] == 198 && (o[1] & 0xfe) == 18)
            || (o[0] == 192 && o[1] == 0 && o[2] == 0)
            || o[0] >= 224)
    }
    match ip {
        IpAddr::V4(v4) => v4_public(v4),
        IpAddr::V6(v6) => {
            if v6.is_loopback() || v6.is_unspecified() {
                return false;
            }
            let s = v6.segments();
            let o = v6.octets();
            let embedded = |a: usize| std::net::Ipv4Addr::new(o[a], o[a + 1], o[a + 2], o[a + 3]);
            if s[..5] == [0, 0, 0, 0, 0] && (s[5] == 0xffff || s[5] == 0) {
                return v4_public(embedded(12));
            }
            // NAT64: the well-known prefix carries the IPv4 address in its last 32 bits.
            if s[..6] == [0x64, 0xff9b, 0, 0, 0, 0] {
                return v4_public(embedded(12));
            }
            // The local-use NAT64 prefix (RFC 8215) reaches only a local translator.
            if s[..3] == [0x64, 0xff9b, 1] {
                return false;
            }
            if s[0] == 0x2002 {
                return v4_public(embedded(2));
            }
            !((s[0] & 0xfe00) == 0xfc00
                || (s[0] & 0xffc0) == 0xfe80
                || (s[0] & 0xffc0) == 0xfec0
                || (s[0] & 0xff00) == 0xff00)
        }
    }
}

// ---------------------------------------------------------------------------------------------
// The resolver
// ---------------------------------------------------------------------------------------------

/// Where the resolver reads a log from.
#[cfg(not(target_arch = "wasm32"))]
enum Source {
    /// A `src` of the DID URL, checked.
    Foreign(HttpsBase),
    /// The executor's store (`identity.storeUrl`, else the universe seed's), through
    /// `KelCache::refresh` so that its signed head counts.
    Store,
    /// A source that was not used, with why.
    Skip(SkippedSource),
}

/// What [`Resolver::load`] found besides the log.
#[derive(Default)]
#[cfg(not(target_arch = "wasm32"))]
struct Loaded {
    /// The host that answered; `None`: the cache.
    source: Option<String>,
    skipped: Vec<SkippedSource>,
    /// A foreign `src` whose log conflicts with the one the cache holds: reported in the
    /// answer like a fork, never recorded (the foreign log was never cached).
    conflict: Option<ForkEvidence>,
}

/// Why a foreign `src` gave no log for the answer.
#[cfg(not(target_arch = "wasm32"))]
enum ForeignMiss {
    /// Its log and the cache's differ at a seq both hold.
    Conflict(ForkEvidence),
    /// The fetch failed, or what it served does not fold: why.
    Failed(String),
}

/// What a log says, at its trusted seq, about a device key that asks for a session.
#[derive(Clone, Debug, PartialEq, Eq)]
#[cfg(not(target_arch = "wasm32"))]
pub struct SessionKey {
    /// The log's SCID (bare).
    pub scid: String,
    /// The key's id in the log (`d2`).
    pub key_id: String,
    pub verdict: KeyVerdict,
    /// The key carries the bot mark at the trusted seq.
    pub bot: bool,
    /// The key is a master key of the log (`m1`), not a device key. Only a web login admits it:
    /// a master key signs for the person only in the browser of the site that holds it, never
    /// in a native sign-in (`key_login::admitted_key`).
    pub master: bool,
    /// The key carries the sign-in mark: it signs a web login only.
    pub sign_in: bool,
    /// The trusted seq the verdict was read at.
    pub head_seq: u64,
    /// When (Unix seconds) the store last answered this log: the last successful check, which
    /// a verdict read from the cache keeps. 0 when this run never read the store.
    pub checked_at: u64,
}

#[cfg(not(target_arch = "wasm32"))]
impl SessionKey {
    /// Whether the key may open or keep a person's session: valid, and not a bot's.
    pub fn admits(&self) -> bool {
        self.verdict == KeyVerdict::Valid && !self.bot
    }

    /// Whether an agent of this executor whose own device key this is speaks for the person: a
    /// sign-in key opens a web session ([`SessionKey::admits`]) and is no agent's.
    pub fn is_agents(&self) -> bool {
        self.admits() && !self.sign_in && !self.master
    }
}

/// Why no verdict of a session's key could be read.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[cfg(not(target_arch = "wasm32"))]
pub enum SessionKeyError {
    /// The log lists no such device key at its trusted seq — a master key, or a
    /// key added only past it — or the store answers it holds no log of the
    /// identity at all. A verdict: only a log that was read gives it.
    NotListed,
    /// The configured store did not answer, and the cache cannot judge either —
    /// its answer is too old, it holds no trusted log of the identity, or its
    /// log is unreadable.
    StoreUnavailable,
}

/// [`SessionKey`] of `key` in the log `state` of `scid` at the trusted seq `trusted`: a device
/// key, or a master key of the log (`master` set, for the caller to admit or refuse by what the
/// statement is for). A master rotated out or past the end of the log reads as revoked, as a
/// revoked device key does.
#[cfg(not(target_arch = "wasm32"))]
pub fn session_key_in(
    scid: &str,
    state: &ad4m_identity_core::KeyState,
    trusted: u64,
    key: &str,
    checked_at: u64,
) -> Result<SessionKey, SessionKeyError> {
    let (id, master) = match device_key_id(state, key) {
        Some(id) => (id, false),
        None => match state.masters.iter().find(|m| m.sign == key) {
            Some(m) => (m.id.clone(), true),
            None => return Err(SessionKeyError::NotListed),
        },
    };
    let added = if master {
        state.masters.iter().find(|m| m.id == id).map(|r| r.added)
    } else {
        state.keys.get(&id).map(|r| r.added)
    };
    if added.is_none_or(|added| added > trusted) {
        return Err(SessionKeyError::NotListed);
    }
    Ok(SessionKey {
        scid: scid.to_string(),
        verdict: super::verdict::key_verdict(state, trusted, key),
        bot: state.is_bot(&id),
        sign_in: state.is_sign_in(&id),
        master,
        key_id: id,
        head_seq: trusted,
        checked_at,
    })
}

/// A caller's hold on one identity's admission-read lock
/// ([`Resolver::admission_reads`]). Its drop — the read answered, or the caller's
/// future was cancelled — removes the map's entry, but only while the map still
/// holds this very handle and no other caller does ([`Arc::strong_count`] `== 2`:
/// the map's and the handle the drop took out of this guard): a stale
/// generation's drop removes no newer caller's entry. The drop takes the handle
/// before it counts and lets it go while the map's mutex is still held, so two
/// guards dropped at once can never both count their own holds: the second
/// one's check sees the first one's handle already gone.
#[cfg(not(target_arch = "wasm32"))]
struct AdmissionRead<'a> {
    reads: &'a StdMutex<HashMap<String, Arc<tokio::sync::Mutex<()>>>>,
    scid: String,
    lock: Option<Arc<tokio::sync::Mutex<()>>>,
}

#[cfg(not(target_arch = "wasm32"))]
impl Drop for AdmissionRead<'_> {
    fn drop(&mut self) {
        let mut reads = self
            .reads
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        #[cfg(test)]
        tests::inside_admission_map(self.reads as *const _ as usize);
        let Some(lock) = self.lock.take() else {
            return;
        };
        if reads
            .get(&self.scid)
            .is_some_and(|held| Arc::ptr_eq(held, &lock))
            && Arc::strong_count(&lock) == 2
        {
            reads.remove(&self.scid);
        }
    }
}

/// DID resolution through the key-log cache and the agent language.
pub struct Resolver {
    cache: Arc<KelCache>,
    backend: Arc<dyn IdentityBackend>,
    /// `identity.storeUrl`, parsed. The DID-document `resolve` family reads it —
    /// the key-map path asks the cache's own store record, so on wasm32 there
    /// is no use of it.
    #[allow(dead_code)]
    store: Option<url::Url>,
    /// `identity.allowPrivateSrc`: skip the public-address check (tests, local development).
    /// On wasm32 it is unused: there is no `src` fetch there.
    #[allow(dead_code)]
    allow_private_src: bool,
    /// The reader of foreign `src` hosts, under the same `allowPrivateSrc`.
    #[cfg(not(target_arch = "wasm32"))]
    src_fetch: SrcFetch,
    /// Failed fetches from foreign hosts: `(host label, scid)` → when.
    #[cfg(not(target_arch = "wasm32"))]
    misses: StdMutex<HashMap<(String, String), Instant>>,
    /// Device keys confirmed in a log: signing multikey → SCID.
    keys: StdMutex<HashMap<String, String>>,
    /// Until when the key index is not asked, after it failed to answer ([`BREAKER`]).
    index_down_until: StdMutex<Option<Instant>>,
    /// Failed admission reads of a log, by SCID, backing off per identity
    /// ([`SESSION_READ_BACKOFF`]): a failure is remembered briefly and `session_key`
    /// answers `StoreUnavailable` during it without another store call — and never
    /// counts the cached head as a fresh read.
    #[cfg(not(target_arch = "wasm32"))]
    admission_failed: StdMutex<HashMap<String, Instant>>,
    /// When a login for a key the cached log does not list last had its fresh read, by SCID
    /// ([`UNLISTED_READ_FLOOR`]).
    #[cfg(not(target_arch = "wasm32"))]
    unlisted_reads: StdMutex<HashMap<String, Instant>>,
    /// One "stale? → refresh → record the outcome" per identity at a time
    /// ([`Resolver::admission_read`]): the cache's fetch gate shares successful
    /// reads, not failures, so a caller that waited on a peer's read sees the
    /// failure the peer recorded instead of paying a store read of its own. Each
    /// caller takes the lock through a guard ([`AdmissionRead`]) whose drop removes
    /// the entry once no other caller holds it: the map holds exactly the
    /// identities with a caller in flight, which the login rate limits bound.
    #[cfg(not(target_arch = "wasm32"))]
    admission_reads: StdMutex<HashMap<String, Arc<tokio::sync::Mutex<()>>>>,
    /// Signers the key map does not know → the discovery pass that last asked about them
    /// ([`Resolver::discovery_turn`]).
    discovery_tried: StdMutex<HashMap<String, u64>>,
    /// The number of the current discovery pass (one per [`Resolver::prepare_at`]).
    discovery_pass: AtomicU64,
    /// The last key-index call met an agent language that does not serve the index
    /// ([`IdentityError::NotServed`]): a lookup costs no store call and answers "no log", so
    /// the discovery cap defers no signer.
    key_index_absent: AtomicBool,
}

impl Resolver {
    pub fn new(
        cache: Arc<KelCache>,
        backend: Arc<dyn IdentityBackend>,
        store_url: Option<&str>,
        allow_private_src: bool,
    ) -> Self {
        let store = store_url.and_then(|u| match url::Url::parse(u) {
            Ok(url) => Some(url),
            Err(e) => {
                log::warn!("identity: identity.storeUrl {u} does not parse ({e})");
                None
            }
        });
        Resolver {
            cache,
            backend,
            store,
            allow_private_src,
            #[cfg(not(target_arch = "wasm32"))]
            src_fetch: SrcFetch::new(allow_private_src),
            #[cfg(not(target_arch = "wasm32"))]
            misses: StdMutex::new(HashMap::new()),
            keys: StdMutex::new(HashMap::new()),
            index_down_until: StdMutex::new(None),
            #[cfg(not(target_arch = "wasm32"))]
            admission_failed: StdMutex::new(HashMap::new()),
            #[cfg(not(target_arch = "wasm32"))]
            unlisted_reads: StdMutex::new(HashMap::new()),
            #[cfg(not(target_arch = "wasm32"))]
            admission_reads: StdMutex::new(HashMap::new()),
            discovery_tried: StdMutex::new(HashMap::new()),
            discovery_pass: AtomicU64::new(0),
            key_index_absent: AtomicBool::new(false),
        }
    }

    /// Who the `did:key` `did_key` speaks for: the key map first (every trusted log the cache
    /// holds), then the key index, confirmed against the log at its store-signed head. A found
    /// person stays for good; "no log" holds for [`super::cache::NO_LOG_TTL`]; `Unavailable` is
    /// never kept.
    pub async fn author_of(&self, did_key: &str) -> Author {
        let Some(key) = multikey_of(did_key) else {
            return Author::NoLog;
        };
        match self.lookup_signer(key).await {
            KeyLookup::Listed { scid, log } => author_in(&scid, &log, key),
            KeyLookup::NoLog => Author::NoLog,
            KeyLookup::Unknown => Author::Unavailable,
        }
    }

    /// What the logs say about the signing multikey `key`, filling the key map: the map, a key
    /// [`Resolver::resolve`] confirmed, then the key index (a hint) and the log it names, read
    /// from the store once when the cached log does not list the key up to its trusted seq.
    /// `NoLog` when the index does not know the key or the named log does not list it (a
    /// warning: the index and the log disagree); `Unknown` when the store does not answer or the
    /// log lists the key only past its trusted seq.
    pub async fn lookup_signer(&self, key: &str) -> KeyLookup {
        let map = self.cache.key_map();
        match map.lookup(key) {
            KeyLookup::Unknown => {}
            known => return known,
        }
        let confirmed = self.keys.lock().ok().and_then(|k| k.get(key).cloned());
        if let Some(scid) = confirmed {
            if let found @ KeyLookup::Listed { .. } = self.trusted_listing(&scid, key).await {
                return found;
            }
        }
        if !self.cache.trusts_a_store() {
            // No head can be accepted, so no log speaks for anyone.
            map.note_no_log(key);
            return KeyLookup::NoLog;
        }
        if self.index_down() {
            map.note_pending(key);
            return KeyLookup::Unknown;
        }
        let answer = self.backend.key_owner(key, 0).await;
        if matches!(answer, Ok(_) | Err(IdentityError::NotFound)) {
            self.key_index_absent.store(false, Ordering::Relaxed);
        }
        let scid = match answer {
            Ok(Some(entry)) => match scid_of(&entry.did) {
                Some(scid) => scid.to_string(),
                None => {
                    log::warn!(
                        "identity: the key index names {} for did:key:{key}, not a did:scid:coasys:1",
                        entry.did
                    );
                    map.note_no_log(key);
                    return KeyLookup::NoLog;
                }
            },
            Ok(None) | Err(IdentityError::NotFound) => {
                map.note_no_log(key);
                return KeyLookup::NoLog;
            }
            Err(IdentityError::NotServed(call)) => {
                // No key index behind the agent language (one without the identity interface):
                // as with no store, no log speaks for anyone, so nothing waits for an answer.
                log::debug!("identity: the agent language does not serve {call}");
                self.key_index_absent.store(true, Ordering::Relaxed);
                map.note_no_log(key);
                return KeyLookup::NoLog;
            }
            Err(e) => {
                log::info!("identity: the key index did not answer for did:key:{key} ({e})");
                self.index_failed();
                map.note_pending(key);
                return KeyLookup::Unknown;
            }
        };
        if let found @ KeyLookup::Listed { .. } = self.trusted_listing(&scid, key).await {
            return found;
        }
        // The cached log may predate the key: read it from the store once.
        match self
            .cache
            .refresh(self.backend.as_ref(), &did_of(&scid))
            .await
        {
            Ok(_) => {}
            Err(CacheError::NotFound) => {}
            // A refresh that cannot finish yet says nothing of whether the log lists the key (a
            // later format, an outage, a store behind): the link is judged again when it reads.
            Err(e)
                if e.later_format().is_some()
                    || matches!(e, CacheError::Unavailable(_) | CacheError::Behind { .. }) =>
            {
                log::info!("identity: refresh of {} failed ({e})", did_of(&scid));
                if matches!(e, CacheError::Unavailable(_)) {
                    self.index_failed();
                }
                map.note_pending(key);
                return KeyLookup::Unknown;
            }
            // A log that does not read (a broken event, a fork, a page that does not parse):
            // judged on what the cache holds, as before. This is final even where waiting could
            // change it: a store that serves a bad page for a short time, or a later format
            // that breaks the members frozen across formats (spec section 5, "Later formats"),
            // which this build cannot name.
            Err(e) => log::info!("identity: refresh of {} failed ({e})", did_of(&scid)),
        }
        if let found @ KeyLookup::Listed { .. } = self.trusted_listing(&scid, key).await {
            return found;
        }
        let listed_at_all = match self.cache.chain(&scid).await {
            Ok(Some(chain)) => chain.state().record(key).is_some(),
            _ => false,
        };
        if listed_at_all {
            // Listed past its store-signed head: it may count once the head reaches it.
            map.note_pending(key);
            return KeyLookup::Unknown;
        }
        log::warn!(
            "identity: the key index names {} for did:key:{key}, but its log does not list the key",
            did_of(&scid)
        );
        map.note_no_log(key);
        KeyLookup::NoLog
    }

    /// The key map's answer for `key` once the trusted log of `scid` is in it (reading it puts
    /// it there); `Unknown` unless it lists the key.
    async fn trusted_listing(&self, scid: &str, key: &str) -> KeyLookup {
        if let Err(e) = self.cache.trusted(scid).await {
            log::warn!("identity: the cached log of {scid} is unreadable: {e}");
        }
        match self.cache.key_map().lookup(key) {
            found @ KeyLookup::Listed { .. } => found,
            _ => KeyLookup::Unknown,
        }
    }

    /// Reads the trusted log of each person in `people` (`did:scid`) the key map does not hold
    /// back into it from the cache: no store or key index call. For the re-check of stored
    /// links, whose person names the log their verdict came from, so a log the map's bound
    /// dropped judges them again. A person whose log the cache no longer trusts is skipped.
    /// `Err` names the logs the cache could not read: their links are judged without them, so
    /// the re-check is incomplete and must run again.
    pub async fn read_logs(&self, people: &[&str]) -> Result<(), String> {
        let map = self.cache.key_map();
        let mut seen = std::collections::HashSet::new();
        let mut unreadable = Vec::new();
        for person in people {
            let scid = super::cache::scid_from(person);
            if !seen.insert(scid) || map.log(scid).is_some() {
                continue;
            }
            if let Err(e) = self.cache.trusted(scid).await {
                log::warn!("identity: the cached log of {scid} is unreadable: {e}");
                unreadable.push(format!("{scid}: {e}"));
            }
        }
        if unreadable.is_empty() {
            Ok(())
        } else {
            Err(format!(
                "the cached key logs of {} stored people are unreadable ({})",
                unreadable.len(),
                unreadable.join("; ")
            ))
        }
    }

    /// Fills the key map for the signers of links about to be checked: each `(did:key,
    /// anchor)` once. A listed signer's log is refreshed from the store when it last was more
    /// than [`ADMIT_FRESHNESS`] ago, whatever the link's anchor: a cached head admits a key
    /// for that long at most, so a revocation the store holds reaches a link anchored before
    /// it (or unanchored) by the next admission, as [`verify_expression`] does for records.
    /// Offline, a failed refresh confirms nothing: past the window a new link on the cached
    /// head is `CantCheck` ([`KeyMap::admits`] in [`check_signed_with`]) until a read
    /// succeeds. A log whose head the store confirmed is read once per window; one it did
    /// not (a failed read, or an unreachable store) is tried again after [`REFRESH_RETRY`],
    /// not on every batch, and not only after the window. At most [`DISCOVERY_PER_BATCH`] signers the key map
    /// does not know are looked up per call; the others stay unknown until a later one.
    ///
    /// The returned hold keeps every signer of the batch pending in the key map
    /// ([`KeyMap::hold`]) until it drops: keep it until the batch's links are judged, so a key
    /// the batch got no answer for is `CantCheck` however long the prepare took.
    /// The backend this resolver refreshes key logs through — the agent-language
    /// backend on every target: stored-proof verification hands it to
    /// `verify_expression` so a stale cached log can be refreshed once.
    pub fn backend(&self) -> &dyn IdentityBackend {
        self.backend.as_ref()
    }

    pub async fn prepare(&self, signers: &[(String, Option<u64>)]) -> PendingHold {
        self.prepare_at(signers, super::now()).await
    }

    /// [`Resolver::prepare`] at the unix time `now` (tests move the clock).
    pub(crate) async fn prepare_at(
        &self,
        signers: &[(String, Option<u64>)],
        now: u64,
    ) -> PendingHold {
        let map = self.cache.key_map();
        // Held from the start: the batch's own record of what it asked about, which the
        // bounded, aging pending marks below cannot take back before its links are judged.
        let mut hold = map.hold(
            signers
                .iter()
                .filter_map(|(did, _)| multikey_of(did))
                .map(str::to_string),
        );
        // Signers the key map does not know: each may cost the key index a call. Which of them
        // this pass asks about: those asked about longest ago first.
        let unknown: Vec<&str> = signers
            .iter()
            .filter_map(|(did, _)| multikey_of(did))
            .filter(|key| matches!(map.lookup(key), KeyLookup::Unknown))
            .collect();
        let asked = self.discovery_turn(&unknown);
        // Asked in turn order, so a signer the index fails on (tripping the breaker) holds back
        // only those after it in this turn, which the next turn asks first.
        for key in &asked {
            self.lookup_signer(key).await;
        }
        let asked: std::collections::HashSet<&str> = asked.into_iter().collect();
        let mut seen = std::collections::HashSet::new();
        for (did, anchor) in signers {
            if !seen.insert((did.as_str(), *anchor)) {
                continue;
            }
            let Some(key) = multikey_of(did) else {
                continue;
            };
            let lookup = match map.lookup(key) {
                // No key index: the lookup costs no store call, so the cap does not apply.
                KeyLookup::Unknown
                    if !asked.contains(key) && self.key_index_absent.load(Ordering::Relaxed) =>
                {
                    self.lookup_signer(key).await
                }
                known => known,
            };
            let scid = match lookup {
                KeyLookup::Listed { scid, .. } => scid,
                KeyLookup::NoLog => continue,
                KeyLookup::Unknown => {
                    if !asked.contains(key) {
                        // Not asked about in this batch: its links wait (`CantCheck`) rather
                        // than count as a key no log lists.
                        map.note_pending(key);
                    }
                    continue;
                }
            };
            // One coherent read of throttle and outcome: only a recent successful refresh
            // skips the store; a missing outcome is unknown and refetches. A read whose
            // head the store did not confirm (a failed read, or an unreachable store) is
            // tried again once REFRESH_RETRY has passed, however young the throttle.
            let check = self.cache.refresh_check(&scid, now, ADMIT_FRESHNESS);
            let due = check == RefreshCheck::Refetch
                || (!map.admits(&scid, now, ADMIT_FRESHNESS)
                    && !self.cache.refreshed_within(&scid, now, REFRESH_RETRY));
            if due {
                if let Err(e) = self
                    .cache
                    .refresh(self.backend.as_ref(), &did_of(&scid))
                    .await
                {
                    log::info!("identity: refresh of {} failed ({e})", did_of(&scid));
                    self.cache.note_refreshed(&scid, now);
                    // Its links are judged on the cached log; a sweep that must see the
                    // current one (`Recheck::Logged`) answers failure and runs again.
                    hold.note_refresh_failed(did_of(&scid));
                }
                if let Err(e) = self.cache.trusted(&scid).await {
                    log::warn!("identity: the cached log of {scid} is unreadable: {e}");
                }
            } else if check == RefreshCheck::FreshFailed {
                // Throttled after a failed refresh: no refetch within the window, but the
                // failure stands on this hold too, so an immediate retry (a boot sweep's)
                // cannot report success on a log the store never answered.
                hold.note_refresh_failed(did_of(&scid));
            }
        }
        hold
    }

    /// Reads the signers of a bulk import's file ([`Resolver::prepare`], in batches of
    /// [`DISCOVERY_PER_BATCH`], so every one is asked about) and keeps the answers for the
    /// import to judge by: keep the result until the last link is judged. One key index call
    /// per signer the key map does not know, plus a log read per listed signer. Until the
    /// result drops, the key map keeps the log of every listed signer, past its bound for a
    /// file with more of them.
    pub async fn read_import_signers(&self, signers: &[(String, Option<u64>)]) -> ImportSigners {
        let map = self.cache.key_map();
        let mut read = ImportSigners {
            read_since: Some(super::now()),
            no_log: HashSet::new(),
            _hold: map.hold(
                signers
                    .iter()
                    .filter_map(|(did, _)| multikey_of(did))
                    .map(str::to_string),
            ),
        };
        for batch in signers.chunks(DISCOVERY_PER_BATCH) {
            let _hold = self.prepare(batch).await;
            for key in batch.iter().filter_map(|(did, _)| multikey_of(did)) {
                if matches!(map.lookup(key), KeyLookup::NoLog) {
                    read.no_log.insert(key.to_string());
                }
            }
        }
        read
    }

    /// What the log of `scid` says about the device key `key` (a multikey) that asks for a
    /// session: read from the configured store first when the log's last refresh is older than
    /// `max_age` seconds. A refresh that fails answers [`SessionKeyError::StoreUnavailable`]
    /// (fail closed), except that a store with no log of `scid` answers `NotListed`.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn session_key(
        &self,
        scid: &str,
        key: &str,
        max_age: u64,
    ) -> Result<SessionKey, SessionKeyError> {
        let scid = scid_from(scid);
        // Only a read the store answered counts as fresh: a failed refresh marks the
        // attempt (`refreshed`) but leaves `read_ok`, so an outage never ages a stale
        // head into an admissible one. A failed read also backs off per identity for
        // [`SESSION_READ_BACKOFF`] — an unreachable store is not paid a timeout per
        // login attempt — and never notes the cached head as read.
        if !self.cache.read_ok_within(scid, super::now(), max_age) {
            if self.admission_down(scid) {
                return Err(SessionKeyError::StoreUnavailable);
            }
            self.admission_read(scid, max_age).await?;
        }
        self.cached_session_key(scid, key).await
    }

    /// The lock one caller's [`Resolver::admission_read`] runs under: the map's
    /// entry for `scid` or a new one, handed back in a guard whose drop removes it
    /// once no other caller holds the handle.
    #[cfg(not(target_arch = "wasm32"))]
    fn admission_lock(&self, scid: &str) -> AdmissionRead<'_> {
        let mut reads = self
            .admission_reads
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        let lock = reads.entry(scid.to_string()).or_default().clone();
        AdmissionRead {
            reads: &self.admission_reads,
            scid: scid.to_string(),
            lock: Some(lock),
        }
    }

    /// The stale-log sequence of [`Resolver::session_key`] — refresh the log and
    /// record the read's outcome — under one lock per identity. A caller that
    /// waited on a peer's sequence re-checks instead of reading: the peer's
    /// success made its read fresh, the peer's failure started the identity's
    /// backoff and answers it `StoreUnavailable` at once.
    #[cfg(not(target_arch = "wasm32"))]
    async fn admission_read(&self, scid: &str, max_age: u64) -> Result<(), SessionKeyError> {
        let one_read = self.admission_lock(scid);
        let held = one_read.lock.as_ref().unwrap().lock().await;
        let outcome = if self.cache.read_ok_within(scid, super::now(), max_age) {
            Ok(())
        } else if self.admission_down(scid) {
            Err(SessionKeyError::StoreUnavailable)
        } else {
            match self
                .cache
                .refresh(self.backend.as_ref(), &did_of(scid))
                .await
            {
                Ok(_) => {
                    if let Ok(mut failed) = self.admission_failed.lock() {
                        failed.remove(scid);
                    }
                    Ok(())
                }
                Err(CacheError::NotFound) => {
                    if let Ok(mut failed) = self.admission_failed.lock() {
                        failed.remove(scid);
                    }
                    Err(SessionKeyError::NotListed)
                }
                Err(e) => {
                    log::info!("identity: refresh of {} failed ({e})", did_of(scid));
                    self.note_admission_failure(scid);
                    Err(SessionKeyError::StoreUnavailable)
                }
            }
        };
        drop(held);
        outcome
    }

    /// Whether a failed admission read of `scid`'s log is still within its backoff.
    #[cfg(not(target_arch = "wasm32"))]
    fn admission_down(&self, scid: &str) -> bool {
        self.admission_failed
            .lock()
            .ok()
            .and_then(|failed| failed.get(scid).copied())
            .is_some_and(|at| at.elapsed() < SESSION_READ_BACKOFF)
    }

    /// A failed admission read of `scid` starts its backoff now. Entries older than
    /// [`SESSION_READ_BACKOFF`] — never checked again — go, and past
    /// [`ADMISSION_FAILED_BOUND`] the oldest: the map is bounded by live backoffs.
    #[cfg(not(target_arch = "wasm32"))]
    fn note_admission_failure(&self, scid: &str) {
        let Ok(mut failed) = self.admission_failed.lock() else {
            return;
        };
        failed.retain(|_, at| at.elapsed() < SESSION_READ_BACKOFF);
        if failed.len() >= ADMISSION_FAILED_BOUND && !failed.contains_key(scid) {
            let oldest = failed
                .iter()
                .min_by_key(|(_, at)| **at)
                .map(|(scid, _)| scid.clone());
            if let Some(oldest) = oldest {
                failed.remove(&oldest);
            }
        }
        failed.insert(scid.to_string(), Instant::now());
    }

    /// Whether a login for a key that the cached log of `scid` does not list may read the
    /// store afresh now: not when one did less than [`UNLISTED_READ_FLOOR`] ago. Asking
    /// counts as the read. Entries past the floor go, and a map full of live ones answers
    /// no: the floor holds for every identity at once.
    #[cfg(not(target_arch = "wasm32"))]
    pub fn unlisted_read_due(&self, scid: &str) -> bool {
        let scid = scid_from(scid);
        let Ok(mut reads) = self.unlisted_reads.lock() else {
            return false;
        };
        reads.retain(|_, at| at.elapsed() < UNLISTED_READ_FLOOR);
        if reads.contains_key(scid) || reads.len() >= ADMISSION_FAILED_BOUND {
            return false;
        }
        reads.insert(scid.to_string(), Instant::now());
        true
    }

    /// Test seam: drops every recorded admission-read failure, so the next
    /// `session_key` reads the store again.
    #[cfg(test)]
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn forget_admission_failures(&self) {
        if let Ok(mut failed) = self.admission_failed.lock() {
            failed.clear();
        }
    }

    /// [`Resolver::session_key`] from the cached log only, whatever its age. A cache
    /// that cannot read its log — or that holds no trusted log of the identity at
    /// all — is an outage, not a verdict — [`SessionKeyError::StoreUnavailable`],
    /// never `NotListed`: a caller must not end a grant on a verdict nothing gave.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn cached_session_key(
        &self,
        scid: &str,
        key: &str,
    ) -> Result<SessionKey, SessionKeyError> {
        #[cfg(test)]
        tests::pause_cached_key(key).await;
        let scid = scid_from(scid);
        let (chain, trusted) = match self.cache.trusted(scid).await {
            Ok(Some(found)) => found,
            Ok(None) => return Err(SessionKeyError::StoreUnavailable),
            Err(e) => {
                log::warn!(
                    "identity: the cached log of {} is unreadable: {e}",
                    did_of(scid)
                );
                return Err(SessionKeyError::StoreUnavailable);
            }
        };
        session_key_in(
            scid,
            chain.state(),
            trusted,
            key,
            self.cache.read_ok_at(scid).unwrap_or(0),
        )
    }

    /// Which of the `unknown` signers this pass asks the key index about, at most
    /// [`DISCOVERY_PER_BATCH`], in the order they are to be asked: those never asked first,
    /// then those asked about longest ago, in batch order among equals. So signers the index
    /// keeps failing on (or that keep coming first in a batch) do not hold the others back for
    /// good: each pass moves on.
    fn discovery_turn<'a>(&self, unknown: &[&'a str]) -> Vec<&'a str> {
        let pass = self.discovery_pass.fetch_add(1, Ordering::Relaxed) + 1;
        let mut keys: Vec<&str> = Vec::with_capacity(unknown.len());
        let mut distinct = std::collections::HashSet::new();
        for key in unknown {
            if distinct.insert(*key) {
                keys.push(key);
            }
        }
        let Ok(mut tried) = self.discovery_tried.lock() else {
            return keys.into_iter().take(DISCOVERY_PER_BATCH).collect();
        };
        // A stable sort: never asked (0) first, then by the pass that last asked.
        keys.sort_by_key(|key| tried.get(*key).copied().unwrap_or(0));
        keys.truncate(DISCOVERY_PER_BATCH);
        if tried.len() >= MAP_BOUND {
            tried.clear();
        }
        for key in &keys {
            tried.insert(key.to_string(), pass);
        }
        keys
    }

    fn index_down(&self) -> bool {
        self.index_down_until
            .lock()
            .ok()
            .and_then(|until| *until)
            .is_some_and(|until| Instant::now() < until)
    }

    /// Test seam: the breaker's wait has passed ([`BREAKER`]), as it would after 30 s.
    #[cfg(test)]
    pub(crate) fn close_breaker(&self) {
        *self.index_down_until.lock().unwrap() = None;
    }

    fn index_failed(&self) {
        if let Ok(mut until) = self.index_down_until.lock() {
            *until = Some(Instant::now() + BREAKER);
        }
    }

    /// This resolver with `src_fetch` as its reader of foreign hosts (tests: plain HTTP to local
    /// hosts).
    #[cfg(test)]
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn with_src_fetch(mut self, src_fetch: SrcFetch) -> Self {
        self.src_fetch = src_fetch;
        self
    }

    /// Forgets what this resolver remembers of `scid`: its confirmed device keys and its failed
    /// fetches (`identity.resetLog`).
    pub fn forget(&self, scid: &str) {
        if let Ok(mut keys) = self.keys.lock() {
            keys.retain(|_, held| held != scid);
        }
        #[cfg(not(target_arch = "wasm32"))]
        if let Ok(mut misses) = self.misses.lock() {
            misses.retain(|(_, held), _| held != scid);
        }
    }

    /// The configured store as a `src` (`host[:port][/path]`).
    #[cfg(not(target_arch = "wasm32"))]
    fn store_src(&self) -> Option<String> {
        let url = self.store.as_ref()?;
        let host = url.host_str()?;
        let port = url.port().map(|p| format!(":{p}")).unwrap_or_default();
        Some(format!("{host}{port}{}", url.path().trim_end_matches('/')))
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn store_label(&self) -> String {
        self.store_src().unwrap_or_else(|| "store".into())
    }

    /// Resolves `did_url` (a `did:scid:coasys:1` DID URL or a bare device `did:key`). The cache
    /// answers unless `fresh`, or it lacks the log or the asked `versionId`.
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn resolve(&self, did_url: &str, fresh: bool) -> DidResolutionResult {
        self.resolve_as(did_url, fresh, None).await
    }

    /// [`Resolver::resolve`] for the representation `accept` (`None`: the default).
    #[cfg(not(target_arch = "wasm32"))]
    pub async fn resolve_as(
        &self,
        did_url: &str,
        fresh: bool,
        accept: Option<&str>,
    ) -> DidResolutionResult {
        if let Some(accept) = accept.filter(|a| !a.is_empty()) {
            let supported = accept
                .split(',')
                .map(|t| t.split(';').next().unwrap_or("").trim())
                .any(|t| t == DID_LD_JSON || t == "*/*" || t == "application/*");
            if !supported {
                return failure(
                    ResolveError::RepresentationNotSupported(format!(
                        "{accept}: this resolver writes {DID_LD_JSON}"
                    )),
                    DidResolutionMetadata::default(),
                );
            }
        }
        match parse_did_url(did_url) {
            Err(e) => failure(e, DidResolutionMetadata::default()),
            Ok(Target::Scid(url)) => self.resolve_scid(&url, fresh).await,
            Ok(Target::Key(key)) => self.resolve_key(&key, fresh).await,
        }
    }

    #[cfg(not(target_arch = "wasm32"))]
    async fn resolve_scid(&self, url: &ScidUrl, fresh: bool) -> DidResolutionResult {
        let mut meta = DidResolutionMetadata::default();
        match self
            .load(&url.scid, url.src.as_deref(), url.version_id, fresh)
            .await
        {
            Ok((chain, loaded)) => {
                meta.source = Some(loaded.source.unwrap_or_else(|| "cache".into()));
                meta.skipped = loaded.skipped;
                meta.fork = loaded.conflict.as_ref().map(fork_record);
                self.answer(&chain, url.version_id, url.fragment.as_deref(), meta)
                    .await
            }
            Err((e, loaded)) => {
                meta.skipped = loaded.skipped;
                failure(e, meta)
            }
        }
    }

    /// A device `did:key`: the key index names an identity (a hint), the identity's log must
    /// list the key at or below its trusted seq (the accepted, store-signed head), and the
    /// answer is the person's document at the head, `coasys:keyValid` at the trusted seq.
    #[cfg(not(target_arch = "wasm32"))]
    async fn resolve_key(&self, key: &str, fresh: bool) -> DidResolutionResult {
        let mut meta = DidResolutionMetadata::default();
        let known = match self.cache.key_map().lookup(key) {
            KeyLookup::Listed { scid, .. } => Some(scid),
            _ => self.keys.lock().ok().and_then(|k| k.get(key).cloned()),
        };
        let scid = match known {
            Some(scid) => scid,
            None => match self.backend.key_owner(key, 0).await {
                Ok(Some(entry)) => match scid_of(&entry.did) {
                    Some(scid) => scid.to_string(),
                    None => {
                        log::warn!(
                            "identity: the key index names {} for did:key:{key}, not a did:scid:coasys:1",
                            entry.did
                        );
                        meta.key_index_mismatch = Some(true);
                        return failure(
                            ResolveError::NotFound(format!(
                                "the key index names {}, not a did:scid:coasys:1",
                                entry.did
                            )),
                            meta,
                        );
                    }
                },
                Ok(None) | Err(IdentityError::NotFound) => {
                    return failure(
                        ResolveError::NotFound("the key index does not know this key".into()),
                        meta,
                    )
                }
                Err(e) => {
                    return failure(
                        ResolveError::NotFound(format!("the key index could not answer: {e}")),
                        meta,
                    )
                }
            },
        };

        // The key's id and the seq that added it.
        let device_key = |chain: &KelChain| {
            let state = chain.state();
            device_key_id(state, key).and_then(|id| state.keys.get(&id).map(|r| (id, r.added)))
        };
        // Listed up to the log's trusted seq: the store admitted the key for this person.
        let confirmed = |chain: &KelChain, trusted: Option<u64>| {
            device_key(chain)
                .zip(trusted)
                .is_some_and(|((_, added), t)| added <= t)
        };
        let (mut chain, mut loaded) = match self.load(&scid, None, None, fresh).await {
            Ok(found) => found,
            Err((e, loaded)) => {
                meta.skipped = loaded.skipped;
                return failure(e, meta);
            }
        };
        let mut trusted = self.trusted_seq(&scid).await;
        if !confirmed(&chain, trusted) && loaded.source.is_none() && !fresh {
            // The cached log may predate the key, or hold it only past its store-signed head:
            // read it from the store once.
            if let Ok(found) = self.load(&scid, None, None, true).await {
                (chain, loaded) = found;
                trusted = self.trusted_seq(&scid).await;
            }
        }
        meta.source = Some(loaded.source.unwrap_or_else(|| "cache".into()));
        meta.skipped = loaded.skipped;
        let Some((key_id, added)) = device_key(&chain) else {
            log::warn!(
                "identity: the key index names {} for did:key:{key}, but its log does not list the key",
                did_of(&scid)
            );
            meta.key_index_mismatch = Some(true);
            return failure(
                ResolveError::NotFound(format!(
                    "the log of {} does not list this key",
                    did_of(&scid)
                )),
                meta,
            );
        };
        // A log lists any key its master adds (spec section 11): only a listing up to the
        // store-signed head maps the key to this person.
        let Some(trusted) = trusted.filter(|t| added <= *t) else {
            log::info!(
                "identity: the log of {} lists did:key:{key} only past its store-signed head",
                did_of(&scid)
            );
            return failure(
                ResolveError::NotFound(format!(
                    "no store-signed head of the log of {} lists this key",
                    did_of(&scid)
                )),
                meta,
            );
        };
        if let Ok(mut keys) = self.keys.lock() {
            if keys.len() >= MAP_BOUND {
                keys.clear();
            }
            keys.insert(key.to_string(), scid.clone());
        }
        meta.key_valid = Some(chain.state().key_valid_at(&key_id, trusted));
        meta.key_id = Some(key_id);
        self.answer(&chain, None, None, meta).await
    }

    /// The trusted seq of `scid`'s cached log ([`KelCache::trusted`]), `None` without one.
    #[cfg(not(target_arch = "wasm32"))]
    async fn trusted_seq(&self, scid: &str) -> Option<u64> {
        match self.cache.trusted(scid).await {
            Ok(found) => found.map(|(_, seq)| seq),
            Err(e) => {
                log::warn!("identity: the cached log of {scid} is unreadable: {e}");
                None
            }
        }
    }

    /// The sources for `src`, in order: the `src`, then the configured store. A `src` that
    /// names the configured store is the configured store.
    #[cfg(not(target_arch = "wasm32"))]
    fn sources(&self, src: Option<&str>) -> Vec<Source> {
        let mut sources = Vec::new();
        if let Some(src) = src {
            match parse_src(src) {
                Ok(SrcKind::Https(base))
                    if self.store.as_ref().is_some_and(|s| base.same_endpoint(s)) => {}
                Ok(SrcKind::Https(base)) => sources.push(Source::Foreign(base)),
                Ok(SrcKind::Unsupported(scheme)) => sources.push(Source::Skip(SkippedSource {
                    src: src.to_string(),
                    reason: format!("no adapter for {scheme}:"),
                })),
                Err(why) => sources.push(Source::Skip(SkippedSource {
                    src: src.to_string(),
                    reason: format!("not an HTTPS base: {why}"),
                })),
            }
        }
        sources.push(Source::Store);
        sources
    }

    /// The log of `scid`: from the cache when it holds it (and `version`) and not `fresh`, else
    /// from the sources in order. A foreign `src`'s log is folded in memory on what the cache
    /// held and serves this answer only: none of it is cached. The configured store is read
    /// after it in any case (into the cache, which only extends), so a `src` serving a prefix
    /// cannot hide an event the store holds: the answer is the `src`'s log extended by the
    /// cache's, or, when the two differ at a seq both hold, the cache's with the conflict.
    #[cfg(not(target_arch = "wasm32"))]
    async fn load(
        &self,
        scid: &str,
        src: Option<&str>,
        version: Option<u64>,
        fresh: bool,
    ) -> Result<(KelChain, Loaded), (ResolveError, Loaded)> {
        let mut loaded = Loaded::default();
        let internal = |e: CacheError| ResolveError::Internal(format!("the key-log cache: {e}"));
        let cached = match self.cache.chain(scid).await {
            Ok(cached) => cached,
            Err(e) => return Err((internal(e), loaded)),
        };
        let covers = |chain: &KelChain| version.is_none_or(|v| v <= chain.head().seq);
        if let Some(chain) = cached.as_ref().filter(|c| !fresh && covers(c)) {
            return Ok((chain.clone(), loaded));
        }

        let did = did_of(scid);
        // The foreign host's label and the events it served past what the cache held.
        let mut foreign: Option<(String, KelChain, Vec<Event>)> = None;
        for source in self.sources(src) {
            match source {
                Source::Skip(skipped) => loaded.skipped.push(skipped),
                Source::Foreign(base) => {
                    if self.recent_miss(&base.label, scid) {
                        loaded.skipped.push(SkippedSource {
                            src: base.label,
                            reason: format!(
                                "a fetch failed within the last {} s",
                                MISS_TTL.as_secs()
                            ),
                        });
                        continue;
                    }
                    // The transport refuses private addresses itself; an IP literal or a
                    // loopback name is refused here, without a connection.
                    if !self.allow_private_src {
                        if let Err(why) = refuse_private_host(&base.url) {
                            log::info!("identity: refused src {}: {why}", base.label);
                            loaded.skipped.push(SkippedSource {
                                src: base.label,
                                reason: format!("refused: {why}"),
                            });
                            continue;
                        }
                    }
                    match self.fetch_foreign(scid, &base, cached.clone()).await {
                        Ok((chain, events)) => foreign = Some((base.label, chain, events)),
                        Err(ForeignMiss::Conflict(fork)) => loaded.conflict = Some(fork),
                        Err(ForeignMiss::Failed(why)) => {
                            self.note_miss(&base.label, scid);
                            loaded.skipped.push(SkippedSource {
                                src: base.label,
                                reason: why,
                            });
                        }
                    }
                }
                Source::Store => {
                    let fetched = match self.cache.refresh(self.backend.as_ref(), &did).await {
                        Ok(_) => Ok(()),
                        // A head no key of identity.storeKeys signed: the events still count,
                        // the head does not.
                        Err(CacheError::BadHeadSignature) => self.fetch_store_unsigned(scid).await,
                        Err(e) => Err(e),
                    };
                    match fetched {
                        Ok(()) => loaded.source = Some(self.store_label()),
                        // The cache keeps the log it held first; the fork is in the metadata.
                        Err(CacheError::Fork(_)) => {}
                        Err(e) => loaded.skipped.push(SkippedSource {
                            src: self.store_label(),
                            reason: e.to_string(),
                        }),
                    }
                }
            }
        }

        let held = match self.cache.chain(scid).await {
            Ok(held) => held,
            Err(e) => return Err((internal(e), loaded)),
        };
        match (foreign, held) {
            (Some((label, chain, _)), None) => {
                loaded.source = Some(label);
                Ok((chain, loaded))
            }
            // The src's events onto the cache's log: what the store holds past the src's
            // head stays (a revocation the src left out), and what the src holds past the
            // store's shows, untrusted.
            (Some((label, _, events)), Some(held)) => {
                let mut merged = held.clone();
                match ad4m_identity_core::import(&mut merged, &events) {
                    Ok(ImportOutcome::Appended { .. }) | Ok(ImportOutcome::AlreadyHave) => {
                        loaded.source = Some(label);
                        Ok((merged, loaded))
                    }
                    Ok(ImportOutcome::Fork(fork)) => {
                        match self.verified_conflict(scid, &held, fork, &events).await {
                            Ok(fork) => loaded.conflict = Some(fork),
                            // As a conflict found while fetching: the src is skipped for
                            // `MISS_TTL`, so its rival is not folded again on every request.
                            Err(why) => {
                                self.note_miss(&label, scid);
                                loaded.skipped.push(SkippedSource {
                                    src: label,
                                    reason: why,
                                })
                            }
                        }
                        Ok((held, loaded))
                    }
                    Ok(ImportOutcome::Gap { have, first }) => {
                        loaded.skipped.push(SkippedSource {
                            src: label,
                            reason: format!(
                                "its events start at seq {first}, the log ends at {have}"
                            ),
                        });
                        Ok((held, loaded))
                    }
                    Err(e) => {
                        loaded.skipped.push(SkippedSource {
                            src: label,
                            reason: format!(
                                "its events do not continue the log: {}",
                                ad4m_identity_core::error_code(&e)
                            ),
                        });
                        Ok((held, loaded))
                    }
                }
            }
            (None, Some(held)) => Ok((held, loaded)),
            (None, None) => Err((
                ResolveError::NotFound(format!("no source holds a log of {did}")),
                loaded,
            )),
        }
    }

    /// A hash-only conflict between the events a foreign `src` served (`served`) and the log the
    /// cache holds: `coasys:fork` only when a copy of the rival event a master of `chain` signed
    /// holds on the prefix below it ([`holding_rival`], the core's own rules and proofs), since
    /// `import` checks no proof of an event at a held seq. Else why it does not, for
    /// `coasys:skipped`: a host with no key cannot make an answer report a fork, nor make the
    /// executor fold the prefix (an unsigned body is refused by its proof).
    #[cfg(not(target_arch = "wasm32"))]
    async fn verified_conflict(
        &self,
        scid: &str,
        chain: &KelChain,
        fork: ForkEvidence,
        served: &[Event],
    ) -> Result<ForkEvidence, String> {
        let does_not_hold = |e: CacheError| {
            format!(
                "its event at seq {} conflicts with the log and does not hold: {e}",
                fork.seq
            )
        };
        // The prefix: the cache's events, then what the src served past them (a later page
        // can conflict with the src's own earlier one).
        let mut prefix = self
            .cache
            .stored_events(scid, 0)
            .await
            .map_err(|e| format!("the key-log cache: {e}"))?;
        let top = prefix.last().map(|e| e.seq);
        prefix.extend(
            served
                .iter()
                .filter(|e| top.is_none_or(|top| e.seq > top))
                .cloned(),
        );
        holding_rival(scid, chain, &prefix, &fork, served).map_err(does_not_hold)?;
        Ok(fork)
    }

    /// Reads `scid`'s log from the foreign host `base` over the did:scid host profile
    /// ([`SrcFetch`]) and folds it in memory on `held` (the cache's log, if any), never into the
    /// cache. The host's head is a hint of how far to page, never trusted. At most `MAX_PAGES`
    /// pages and [`MAX_SRC_LOG_BYTES`] in all. The log, and the events the host served (from
    /// `held`'s head on).
    #[cfg(not(target_arch = "wasm32"))]
    async fn fetch_foreign(
        &self,
        scid: &str,
        base: &HttpsBase,
        held: Option<KelChain>,
    ) -> Result<(KelChain, Vec<Event>), ForeignMiss> {
        let failed = |e: CacheError| ForeignMiss::Failed(e.to_string());
        let mut chain = held;
        let mut served: Vec<Event> = Vec::new();
        let mut budget = MAX_SRC_LOG_BYTES;
        for _ in 0..MAX_PAGES {
            let from = chain.as_ref().map_or(0, |c| c.head().seq);
            let (page, bytes) = match self.src_fetch.page(base, scid, from, budget).await {
                Ok(Some(found)) => found,
                Ok(None) => return Err(failed(CacheError::NotFound)),
                Err(why) => return Err(ForeignMiss::Failed(why)),
            };
            budget = budget.saturating_sub(bytes);
            let events = page.events;
            let count = events.len();
            let head = match chain.as_mut() {
                _ if events.is_empty() => break,
                None => {
                    let (started, _) = fold_log(scid, &events).map_err(failed)?;
                    let head = started.head();
                    chain = Some(started);
                    head
                }
                Some(chain) => match ad4m_identity_core::import(chain, &events)
                    .map_err(|e| failed(CacheError::Fold(e)))?
                {
                    ImportOutcome::AlreadyHave => break,
                    ImportOutcome::Appended { head, .. } => head,
                    ImportOutcome::Gap { have, first } => {
                        return Err(failed(CacheError::Gap {
                            have: Some(have),
                            first,
                        }))
                    }
                    ImportOutcome::Fork(fork) => {
                        let mut served_so_far = served.clone();
                        served_so_far.extend(events.iter().cloned());
                        return Err(
                            match self
                                .verified_conflict(scid, chain, fork, &served_so_far)
                                .await
                            {
                                Ok(fork) => ForeignMiss::Conflict(fork),
                                Err(why) => ForeignMiss::Failed(why),
                            },
                        );
                    }
                },
            };
            served.extend(events);
            if head.seq >= page.head.seq || count < PAGE_EVENTS {
                break;
            }
        }
        match chain {
            Some(chain) => Ok((chain, served)),
            None => Err(failed(CacheError::NotFound)),
        }
    }

    /// Reads `scid`'s log from the configured store page by page from the cached head and
    /// imports the events with no head: for a store whose head no key of `identity.storeKeys`
    /// signed (the events count, the head does not). A log past `MAX_PAGES` pages is
    /// unavailable, as in [`KelCache::refresh`].
    #[cfg(not(target_arch = "wasm32"))]
    async fn fetch_store_unsigned(&self, scid: &str) -> Result<(), CacheError> {
        self.fetch_store_unsigned_within(scid, MAX_PAGES).await
    }

    #[cfg(not(target_arch = "wasm32"))]
    async fn fetch_store_unsigned_within(
        &self,
        scid: &str,
        pages: usize,
    ) -> Result<(), CacheError> {
        let did = did_of(scid);
        for _ in 0..pages {
            let cached = self.cache.chain(scid).await?;
            let from = cached.as_ref().map_or(0, |c| c.head().seq);
            let Some(page) = self.backend.log(&did, from).await? else {
                return Err(CacheError::NotFound);
            };
            let events = page
                .events
                .iter()
                .map(Event::from_json)
                .collect::<Result<Vec<_>, _>>()
                .map_err(|e| CacheError::Fold(ad4m_identity_core::ChainError::Policy(e)))?;
            if events.is_empty() {
                return match cached {
                    Some(_) => Ok(()),
                    None => Err(CacheError::NotFound),
                };
            }
            match self.cache.ingest(scid, &events).await? {
                Ingested::AlreadyHave => return Ok(()),
                Ingested::Appended(head) => {
                    if head.seq >= page.head.seq || events.len() < PAGE_EVENTS {
                        return Ok(());
                    }
                }
            }
        }
        // Events left past the last page: the cache holds a prefix, which must not answer as
        // the store's log.
        Err(CacheError::Unavailable(format!(
            "the store's log of {did} runs past {pages} pages"
        )))
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn recent_miss(&self, host: &str, scid: &str) -> bool {
        let Ok(misses) = self.misses.lock() else {
            return false;
        };
        misses
            .get(&(host.to_string(), scid.to_string()))
            .is_some_and(|at| at.elapsed() < MISS_TTL)
    }

    #[cfg(not(target_arch = "wasm32"))]
    fn note_miss(&self, host: &str, scid: &str) {
        if let Ok(mut misses) = self.misses.lock() {
            misses.retain(|_, at| at.elapsed() < MISS_TTL);
            if misses.len() >= MAP_BOUND {
                return;
            }
            misses.insert((host.to_string(), scid.to_string()), Instant::now());
        }
    }

    /// Whether `chain`'s head is the log's trusted head: [`KelCache::trusted`] (the accepted
    /// head, while it verifies under the current `identity.storeKeys` and the cache holds its
    /// event) is at `chain`'s head, with its hash.
    #[cfg(not(target_arch = "wasm32"))]
    async fn head_trusted(&self, chain: &KelChain) -> bool {
        let head = chain.head();
        if !matches!(self.cache.trusted(chain.id()).await, Ok(Some((_, seq))) if seq == head.seq) {
            return false;
        }
        matches!(
            self.cache.accepted_head(chain.id()),
            Ok(Some(accepted)) if accepted.seq == head.seq && accepted.hash == head.hash
        )
    }

    /// The document of `chain` at `version`, or the method `#<fragment>` of it.
    #[cfg(not(target_arch = "wasm32"))]
    async fn answer(
        &self,
        chain: &KelChain,
        version: Option<u64>,
        fragment: Option<&str>,
        mut meta: DidResolutionMetadata,
    ) -> DidResolutionResult {
        let did = did_of(chain.id());
        let also_known_as: Vec<String> = self
            .store_src()
            .map(|src| format!("{did}?src={src}"))
            .into_iter()
            .collect();
        meta.head_trusted = Some(self.head_trusted(chain).await);
        // The first recorded fork; else a conflict of this answer's `src` the caller set.
        let recorded = match self.cache.forks(chain.id()).await {
            Ok(forks) => forks.first().map(fork_record),
            Err(e) => {
                log::warn!("identity: could not read the forks of {did}: {e}");
                None
            }
        };
        meta.fork = recorded.or(meta.fork.take());
        let (document, metadata) = match did_document(chain, version, &also_known_as) {
            Ok(found) => found,
            Err(e) => return failure(ResolveError::NotFound(e.to_string()), meta),
        };
        let written = (|| {
            let metadata: DidDocumentMetadata = convert(&metadata)?;
            let method = match fragment {
                None => None,
                Some(f) => {
                    let id = format!("#{f}");
                    match document.verification_method.iter().find(|m| m.id == id) {
                        Some(m) => {
                            let mut value = serde_json::to_value(m)?;
                            value["id"] = Value::String(format!("{did}{id}"));
                            Some(Some(value))
                        }
                        None => Some(None),
                    }
                }
            };
            Ok::<_, serde_json::Error>((metadata, method, serde_json::to_value(&document)?))
        })();
        let (metadata, method, document) = match written {
            Ok(written) => written,
            Err(e) => return failure(ResolveError::Internal(e.to_string()), meta),
        };
        meta.content_type = Some(DID_LD_JSON.into());
        match method {
            None => DidResolutionResult {
                did_document: Some(document),
                did_document_metadata: metadata,
                did_resolution_metadata: meta,
                verification_method: None,
            },
            Some(Some(method)) => DidResolutionResult {
                did_document: None,
                did_document_metadata: metadata,
                did_resolution_metadata: meta,
                verification_method: Some(method),
            },
            Some(None) => {
                meta.content_type = None;
                failure(
                    ResolveError::NotFound(format!(
                        "{did} has no verification method #{} at version {}",
                        fragment.unwrap_or_default(),
                        metadata.version_id.unwrap_or_default()
                    )),
                    meta,
                )
            }
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn fork_record(fork: &ForkEvidence) -> ForkRecord {
    ForkRecord {
        seq: fork.seq,
        ours: fork.ours.clone(),
        theirs: fork.theirs.clone(),
    }
}

/// A result that carries `error` and no document.
#[cfg(not(target_arch = "wasm32"))]
fn failure(e: ResolveError, mut meta: DidResolutionMetadata) -> DidResolutionResult {
    meta.error = Some(e.code().into());
    meta.message = Some(e.message().to_string());
    DidResolutionResult {
        did_document: None,
        did_document_metadata: DidDocumentMetadata::default(),
        did_resolution_metadata: meta,
        verification_method: None,
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::identity::cache::tests::{
        accept_signed, add_device, in_memory, store_key, trusting, FakeStore, TestLog,
    };
    use crate::identity::src_fetch::test_host::{from_of, response, TestHost};
    use crate::identity::types::DidDocument;
    use ad4m_identity_core::build::Signer;
    use std::sync::atomic::Ordering;
    use tokio::sync::Notify;

    fn scid_url(input: &str) -> ScidUrl {
        match parse_did_url(input).unwrap() {
            Target::Scid(url) => url,
            other => panic!("expected a did:scid URL, got {other:?}"),
        }
    }

    fn code(input: &str) -> &'static str {
        parse_did_url(input).unwrap_err().code()
    }

    /// A test's rendezvous inside the map's critical section: the test leaves a
    /// [`std::sync::Barrier`] here and the next `AdmissionRead::drop` to arrive
    /// waits on it,
    /// so the test starts a second drop exactly while the first holds the map.
    /// The first drop of THAT map consumes it; a drop of any other map (another test's
    /// resolver, in a parallel run) or without one is a no-op. The slot is keyed by the
    /// map's address, as the static is process-wide (Data's fix).
    pub(crate) static ADMISSION_DROP_BARRIER: StdMutex<Option<(usize, Arc<std::sync::Barrier>)>> =
        StdMutex::new(None);

    pub(crate) fn inside_admission_map(map: usize) {
        let barrier = {
            let mut slot = ADMISSION_DROP_BARRIER.lock().unwrap();
            if slot.as_ref().is_some_and(|(m, _)| *m == map) {
                slot.take().map(|(_, b)| b)
            } else {
                None
            }
        };
        if let Some(barrier) = barrier {
            barrier.wait();
        }
    }

    /// Test seam: the next [`Resolver::cached_session_key`] of the multikey in the slot
    /// notifies `entered`, then waits for `release`, as a lookup that waits on the cache does.
    /// Keyed by the multikey, as the static is process-wide; a lookup of any other key passes.
    type PauseSlot = Option<(String, Arc<Notify>, Arc<Notify>)>;
    pub(crate) static PAUSE_CACHED_KEY: StdMutex<PauseSlot> = StdMutex::new(None);

    pub(crate) async fn pause_cached_key(key: &str) {
        let pause = {
            let mut slot = PAUSE_CACHED_KEY.lock().unwrap();
            if slot.as_ref().is_some_and(|(k, _, _)| k == key) {
                slot.take()
            } else {
                None
            }
        };
        if let Some((_, entered, release)) = pause {
            entered.notify_one();
            release.notified().await;
        }
    }

    #[test]
    fn a_did_url_parses_into_did_src_version_and_fragment() {
        let log = TestLog::new(1);
        let did = did_of(&log.scid());
        let url = scid_url(&did);
        assert_eq!((url.did.as_str(), url.scid), (did.as_str(), log.scid()));
        assert_eq!((url.src, url.version_id, url.fragment), (None, None, None));

        let url = scid_url(&format!("{did}?src=store.example:8443&versionId=4#d3"));
        assert_eq!(url.did, did, "the DID is the part before ? and #");
        assert_eq!(url.src.as_deref(), Some("store.example:8443"));
        assert_eq!(url.version_id, Some(4));
        assert_eq!(url.fragment.as_deref(), Some("d3"));

        // Values are percent-decoded; unknown parameters are ignored.
        let url = scid_url(&format!(
            "{did}?hl=x&src=https%3A%2F%2Fstore.example%2Fkel&versionId=%31%30#d1%2Denc"
        ));
        assert_eq!(url.src.as_deref(), Some("https://store.example/kel"));
        assert_eq!(url.version_id, Some(10));
        assert_eq!(url.fragment.as_deref(), Some("d1-enc"));
        assert_eq!(scid_url(&format!("{did}?")).src, None);
    }

    #[test]
    fn bad_did_urls_carry_their_did_core_error() {
        let did = did_of(&TestLog::new(1).scid());
        for (input, want) in [
            ("".to_string(), "invalidDid"),
            ("not a did".to_string(), "invalidDidUrl"),
            ("did:scid:coasys:1:QmNotAHash".to_string(), "invalidDid"),
            ("did:scid:coasys:1:".to_string(), "invalidDid"),
            ("scid:coasys:1:Qm".to_string(), "invalidDid"),
            ("did:web:example.org".to_string(), "methodNotSupported"),
            ("did:scid:coasys:2:Qm".to_string(), "methodNotSupported"),
            (format!("{did}/path"), "invalidDidUrl"),
            (
                format!("{did}?versionTime=2026-01-01T00:00:00Z"),
                "invalidDidUrl",
            ),
            (format!("{did}?versionId=x"), "invalidDidUrl"),
            (format!("{did}?versionId=-1"), "invalidDidUrl"),
            (format!("{did}?versionId="), "invalidDidUrl"),
            (
                format!("{did}?versionId=99999999999999999999999"),
                "invalidDidUrl",
            ),
            (format!("{did}?versionId=1&versionId=2"), "invalidDidUrl"),
            (
                format!("{did}?src=a.example&src=b.example"),
                "invalidDidUrl",
            ),
            (format!("{did}?src="), "invalidDidUrl"),
            (format!("{did}?src"), "invalidDidUrl"),
            (format!("{did}?src=%zz"), "invalidDidUrl"),
            (format!("{did}?src=%FF"), "invalidDidUrl"),
            (format!("{did}#"), "invalidDidUrl"),
            (format!("{did}#d1/x"), "invalidDidUrl"),
            (format!("{did} "), "invalidDidUrl"),
        ] {
            assert_eq!(code(&input), want, "{input}");
        }
    }

    #[test]
    fn a_device_did_key_parses_only_bare() {
        let log = TestLog::new(1);
        let key = log.device.key();
        assert_eq!(
            parse_did_url(&format!("did:key:{key}")).unwrap(),
            Target::Key(key.clone())
        );
        assert_eq!(code(&format!("did:key:{key}#d1")), "invalidDidUrl");
        assert_eq!(code(&format!("did:key:{key}?src=x")), "invalidDidUrl");
        assert_eq!(code("did:key:z6Mkbad"), "invalidDid");
        let enc = ad4m_identity_core::encode_x25519_multikey(&[1; 32]);
        assert_eq!(code(&format!("did:key:{enc}")), "invalidDid");
    }

    #[test]
    fn a_src_is_an_https_base_with_or_without_its_scheme() {
        let base = |src: &str| match parse_src(src).unwrap() {
            SrcKind::Https(b) => (b.base, b.label),
            other => panic!("{src}: {other:?}"),
        };
        assert_eq!(
            base("store.example"),
            ("https://store.example".into(), "store.example".into())
        );
        assert_eq!(
            base("store.example:8443/logs/"),
            (
                "https://store.example:8443/logs".into(),
                "store.example:8443/logs".into()
            )
        );
        assert_eq!(base("HTTPS://Store.Example").0, "https://store.example");
        assert_eq!(base("https://store.example:443").0, "https://store.example");
        assert_eq!(base("[2001:db8::1]:8443").0, "https://[2001:db8::1]:8443");
        // Another scheme names an adapter this resolver does not have.
        for (src, scheme) in [
            ("http://store.example", "http"),
            ("did:web:store.example", "did"),
            ("ipfs:Qm", "ipfs"),
        ] {
            assert_eq!(parse_src(src).unwrap(), SrcKind::Unsupported(scheme.into()));
        }
        for src in [
            "https:store.example",
            "https://u:p@store.example",
            "store.example?x=1",
            "store.example:99999",
            "a\\b",
        ] {
            assert!(parse_src(src).is_err(), "{src}");
        }
    }

    #[test]
    fn only_public_addresses_pass() {
        for ip in [
            "127.0.0.1",
            "127.255.0.9",
            "10.1.2.3",
            "172.16.0.1",
            "172.31.255.255",
            "192.168.1.1",
            "169.254.169.254",
            "100.64.0.1",
            "100.127.255.255",
            "0.0.0.0",
            "224.0.0.1",
            "255.255.255.255",
            "::",
            "::1",
            "fc00::1",
            "fd12:3456::1",
            "fe80::1",
            "ff02::1",
            "::ffff:127.0.0.1",
            "::ffff:10.0.0.1",
            "::127.0.0.1",
            "64:ff9b::a00:1",
            "2002:c0a8:101::1",
            "198.18.0.1",
            "198.19.255.255",
            "64:ff9b:1::a00:1",
            "64:ff9b:1:ffff::7f00:1",
            // The local-use prefix is refused whatever it carries.
            "64:ff9b:1::808:808",
            "64:ff9b:1:808:808::",
            "::ffff:198.18.0.1",
        ] {
            assert!(!is_public(ip.parse().unwrap()), "{ip} must be refused");
        }
        for ip in [
            "203.0.113.7",
            "8.8.8.8",
            "172.32.0.1",
            "100.128.0.1",
            "2001:db8::1",
            "2606:4700::1111",
            "::ffff:8.8.8.8",
            "198.17.255.255",
            "198.20.0.1",
            "64:ff9b::808:808",
        ] {
            assert!(is_public(ip.parse().unwrap()), "{ip} is public");
        }
    }

    fn resolver(
        cache: KelCache,
        store: Arc<FakeStore>,
        store_url: Option<&str>,
    ) -> (Resolver, Arc<FakeStore>) {
        let backend: Arc<dyn IdentityBackend> = store.clone();
        (
            Resolver::new(Arc::new(cache), backend, store_url, false),
            store,
        )
    }

    fn methods(result: &DidResolutionResult) -> Vec<String> {
        let doc: DidDocument =
            serde_json::from_value(result.did_document.clone().expect("a document")).unwrap();
        doc.verification_method.into_iter().map(|m| m.id).collect()
    }

    /// A host on 127.0.0.1 serving `host_store`'s log over the did:scid host profile.
    async fn log_host(host_store: Arc<FakeStore>) -> TestHost {
        TestHost::start(move |target| match host_store.page(from_of(target)) {
            Some(page) => response("200 OK", &[], &serde_json::to_vec(&page).unwrap()),
            None => response("404 Not Found", &[], b""),
        })
        .await
    }

    /// A resolver with private srcs allowed that reads foreign hosts over plain HTTP, every
    /// name answering 127.0.0.1 (the hosts of [`log_host`]).
    fn local_resolver(cache: KelCache, store: Arc<FakeStore>) -> Resolver {
        let backend: Arc<dyn IdentityBackend> = store;
        let lookup: crate::identity::src_fetch::Lookup =
            Arc::new(|_| Box::pin(async { Ok(vec!["127.0.0.1".parse().unwrap()]) }));
        Resolver::new(Arc::new(cache), backend, None, true)
            .with_src_fetch(SrcFetch::plain_http(true, lookup))
    }

    // A failure older than the backoff leaves the map on the next noted failure, and
    // past the bound the oldest goes: bounded by live backoffs, per identity still.
    #[test]
    fn expired_admission_failures_leave_the_map_and_the_bound_holds() {
        let resolver = local_resolver(trusting(), Arc::new(FakeStore::new(vec![])));
        let old = Instant::now()
            .checked_sub(2 * SESSION_READ_BACKOFF)
            .unwrap();
        resolver
            .admission_failed
            .lock()
            .unwrap()
            .insert("old".into(), old);
        resolver.note_admission_failure("new");
        {
            let failed = resolver.admission_failed.lock().unwrap();
            assert!(
                !failed.contains_key("old"),
                "an expired entry leaves the map"
            );
            assert!(failed.contains_key("new"));
        }
        for i in 0..ADMISSION_FAILED_BOUND {
            resolver.note_admission_failure(&format!("s{i}"));
        }
        resolver.note_admission_failure("one-more");
        let failed = resolver.admission_failed.lock().unwrap();
        assert_eq!(failed.len(), ADMISSION_FAILED_BOUND, "the cap holds");
        assert!(failed.contains_key("one-more"));
    }

    // More identities with a caller in flight than the old bound keep their
    // locks — nothing evicts a held lock — and concurrent callers of one of
    // them still share its one store read. Every entry goes as its caller ends.
    #[tokio::test]
    async fn held_admission_locks_are_never_evicted() {
        let store = Arc::new(FakeStore::new(vec![]));
        let resolver = Arc::new(local_resolver(trusting(), store.clone()));
        const CALLERS: usize = 1025;
        let mut entered = Vec::with_capacity(CALLERS);
        for i in 0..CALLERS {
            let notify = Arc::new(Notify::new());
            store
                .stall_for
                .lock()
                .unwrap()
                .insert(did_of(&format!("held-{i}")), notify.clone());
            entered.push(notify);
        }
        let mut calls = Vec::with_capacity(CALLERS);
        for i in 0..CALLERS {
            let resolver = resolver.clone();
            calls.push(tokio::spawn(async move {
                resolver.admission_read(&format!("held-{i}"), 0).await
            }));
        }
        for notify in &entered {
            tokio::time::timeout(Duration::from_secs(30), notify.notified())
                .await
                .expect("every caller reached its stalled store read");
        }
        assert_eq!(
            resolver.admission_reads.lock().unwrap().len(),
            CALLERS,
            "no held lock is evicted"
        );
        // Concurrent callers of one held identity wait on its lock: no second read.
        for _ in 0..4 {
            let resolver = resolver.clone();
            calls.push(tokio::spawn(async move {
                resolver.admission_read("held-0", 0).await
            }));
        }
        for _ in 0..10 {
            tokio::task::yield_now().await;
        }
        assert_eq!(
            resolver.admission_reads.lock().unwrap().len(),
            CALLERS,
            "the waiters share the held entry"
        );
        assert_eq!(
            store.log_calls.load(Ordering::SeqCst),
            CALLERS,
            "the waiters paid no read of their own"
        );
        for call in &calls {
            call.abort();
        }
        for call in calls {
            let _ = call.await;
        }
        assert!(
            resolver.admission_reads.lock().unwrap().is_empty(),
            "a cancelled caller's entry goes with it"
        );
    }

    // A caller dropped while the map held its entry removes it; a caller whose
    // generation the map no longer holds — a newer caller's entry names the
    // identity — removes nothing.
    #[tokio::test]
    async fn a_stale_callers_drop_leaves_the_newer_callers_entry() {
        let store = Arc::new(FakeStore::new(vec![]));
        let resolver = Arc::new(local_resolver(trusting(), store.clone()));
        // A's read stalls inside the store while holding the lock.
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let a = {
            let resolver = resolver.clone();
            tokio::spawn(async move { resolver.admission_read("the-scid", 0).await })
        };
        tokio::time::timeout(Duration::from_secs(30), entered.notified())
            .await
            .expect("the read reached the paused store");
        // The map lost A's entry — an eviction as the old cap did — and B's
        // caller took the name under a new lock.
        resolver.admission_reads.lock().unwrap().remove("the-scid");
        store
            .stall_for
            .lock()
            .unwrap()
            .insert(did_of("the-scid"), Arc::new(Notify::new()));
        let b = {
            let resolver = resolver.clone();
            tokio::spawn(async move { resolver.admission_read("the-scid", 0).await })
        };
        for _ in 0..10 {
            if resolver
                .admission_reads
                .lock()
                .unwrap()
                .contains_key("the-scid")
            {
                break;
            }
            tokio::task::yield_now().await;
        }
        assert!(
            resolver
                .admission_reads
                .lock()
                .unwrap()
                .contains_key("the-scid"),
            "the newer caller's entry is in"
        );
        // A's stale drop removes nothing of B's.
        release.notify_one();
        assert_eq!(a.await.unwrap(), Err(SessionKeyError::NotListed));
        assert!(
            resolver
                .admission_reads
                .lock()
                .unwrap()
                .contains_key("the-scid"),
            "the stale drop removed no newer caller's entry"
        );
        b.abort();
        let _ = b.await;
        assert!(
            resolver.admission_reads.lock().unwrap().is_empty(),
            "the last caller's drop empties the map"
        );
    }

    // Two callers' guards of one identity's lock, dropped at the same instant,
    // leave no entry behind: the second drop's check runs only after the
    // first's hold is gone, so the last of them sees the map's and its own
    // hold alone and removes it. `a`'s drop signals from inside the map's
    // critical section, so `b`'s starts exactly while `a` holds the map — its
    // check lands inside the tail of `a`'s teardown, which freeing `a`'s long
    // `scid` outlasts. Which entry `a`'s own lookup names no longer matters:
    // its count is never two either way.
    #[test]
    fn concurrent_drops_of_one_locks_guards_leave_no_entry() {
        let resolver = local_resolver(trusting(), Arc::new(FakeStore::new(vec![])));
        for round in 0..200 {
            let mut a = resolver.admission_lock("the-scid");
            a.scid = "s".repeat(4 << 20);
            let b = resolver.admission_lock("the-scid");
            let inside = Arc::new(std::sync::Barrier::new(2));
            *ADMISSION_DROP_BARRIER.lock().unwrap() = Some((
                &resolver.admission_reads as *const _ as usize,
                inside.clone(),
            ));
            std::thread::scope(|scope| {
                scope.spawn(|| drop(a));
                // `a`'s drop holds the map while it waits on the barrier; the
                // parent passes the barrier and only then calls `drop(b)`, so
                // `b`'s lock attempt lands inside the tail of `a`'s critical
                // section — a narrow window, timing-based, run over the rounds.
                inside.wait();
                drop(b);
            });
            assert!(
                resolver.admission_reads.lock().unwrap().is_empty(),
                "round {round}: an entry no caller holds stayed in the map"
            );
        }
    }

    #[tokio::test]
    async fn the_cache_answers_without_a_fetch() {
        let mut log = TestLog::new(1);
        log.revoke_d1();
        let cache = in_memory(vec![]);
        cache.ingest(&log.scid(), &log.events).await.unwrap();
        let (resolver, store) = resolver(
            cache,
            Arc::new(FakeStore::new(vec![])),
            Some("https://store.example"),
        );
        let did = did_of(&log.scid());

        let head = resolver.resolve(&did, false).await;
        assert_eq!(head.did_resolution_metadata.error, None, "{head:?}");
        assert_eq!(
            head.did_resolution_metadata.source.as_deref(),
            Some("cache")
        );
        assert_eq!(head.did_resolution_metadata.head_trusted, Some(false));
        assert!(methods(&head).is_empty(), "d1 is revoked at the head");
        let doc = head.did_document.as_ref().unwrap();
        assert_eq!(doc["id"], did.as_str());
        assert_eq!(doc["alsoKnownAs"][0], format!("{did}?src=store.example"));
        assert_eq!(head.did_document_metadata.version_id.as_deref(), Some("1"));
        assert_eq!(head.did_document_metadata.next_version_id, None);
        assert_eq!(
            head.did_resolution_metadata.content_type.as_deref(),
            Some(DID_LD_JSON)
        );

        // The document is the core's own JSON, and the TypeScript contract reads it.
        let (core_doc, _) = ad4m_identity_core::did_document(
            &log.chain(),
            None,
            &[format!("{did}?src=store.example")],
        )
        .unwrap();
        assert_eq!(doc, &serde_json::to_value(&core_doc).unwrap());

        let earlier = resolver.resolve(&format!("{did}?versionId=0"), false).await;
        assert_eq!(methods(&earlier), vec!["#d1", "#d1-enc"]);
        assert_eq!(
            earlier.did_document_metadata.next_version_id.as_deref(),
            Some("1")
        );

        // A fragment dereferences one method, with an absolute id.
        let method = resolver
            .resolve(&format!("{did}?versionId=0#d1"), false)
            .await;
        assert!(method.did_document.is_none());
        let method = method.verification_method.unwrap();
        assert_eq!(method["id"], format!("{did}#d1"));
        assert_eq!(method["publicKeyMultibase"], log.device.key());
        let gone = resolver.resolve(&format!("{did}#d1"), false).await;
        assert_eq!(
            gone.did_resolution_metadata.error.as_deref(),
            Some("notFound")
        );
        assert_eq!(store.log_calls.load(Ordering::SeqCst), 0);
    }

    #[tokio::test]
    async fn a_src_is_read_over_the_host_profile_and_its_head_is_not_trusted() {
        let log = TestLog::new(1);
        // The configured store holds no log of this person, so only the src answers.
        let store = Arc::new(FakeStore::new(Vec::new()));
        // The foreign host signs its head with the key the cache trusts: still, a foreign
        // src's head never counts.
        let host = log_host(Arc::new(FakeStore::new(log.events.clone()))).await;
        let resolver = local_resolver(in_memory(vec![store.key.multikey()]), store.clone());
        let did = did_of(&log.scid());
        let src = format!("log.example:{}", host.port);
        let result = resolver.resolve(&format!("{did}?src={src}"), false).await;
        assert_eq!(result.did_resolution_metadata.error, None, "{result:?}");
        assert_eq!(host.connections(), 1, "the executor read the src itself");
        assert_eq!(
            store.log_calls.load(Ordering::SeqCst),
            1,
            "after the src, the configured store is read on"
        );
        assert!(
            result.did_resolution_metadata.fork.is_none(),
            "a store with no log of it is no fork: {result:?}"
        );
        assert_eq!(
            result.did_resolution_metadata.source.as_deref(),
            Some(src.as_str())
        );
        assert_eq!(result.did_resolution_metadata.head_trusted, Some(false));
        assert_eq!(methods(&result), vec!["#d1", "#d1-enc"]);
        assert!(
            resolver.cache.chain(&log.scid()).await.unwrap().is_none(),
            "the src's log answered this resolution only"
        );
        assert!(resolver
            .cache
            .stored_events(&log.scid(), 0)
            .await
            .unwrap()
            .is_empty());
        assert!(
            result.did_document.unwrap().get("alsoKnownAs").is_none(),
            "no store configured: no alsoKnownAs"
        );
    }

    #[tokio::test]
    async fn the_trusted_store_gives_a_trusted_head() {
        let mut log = TestLog::new(1);
        log.revoke_d1();
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let (resolver, store) = resolver(
            in_memory(vec![store.key.multikey()]),
            store,
            Some("http://127.0.0.1:9"),
        );
        let did = did_of(&log.scid());
        // A src that names the configured store reads from the configured store.
        let result = resolver
            .resolve(&format!("{did}?src=127.0.0.1:9"), false)
            .await;
        assert_eq!(result.did_resolution_metadata.error, None, "{result:?}");
        assert_eq!(
            result.did_resolution_metadata.source.as_deref(),
            Some("127.0.0.1:9")
        );
        assert_eq!(result.did_resolution_metadata.head_trusted, Some(true));
        assert!(
            store.log_calls.load(Ordering::SeqCst) > 0,
            "through the agent language"
        );
        assert_eq!(
            result.did_document_metadata.version_id.as_deref(),
            Some("1")
        );
    }

    #[tokio::test]
    async fn a_version_past_the_head_is_not_found() {
        let log = TestLog::new(1);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let (resolver, store) = resolver(in_memory(vec![store.key.multikey()]), store, None);
        let did = did_of(&log.scid());
        let result = resolver.resolve(&format!("{did}?versionId=5"), false).await;
        assert_eq!(
            result.did_resolution_metadata.error.as_deref(),
            Some("notFound")
        );
        assert!(result.did_document.is_none());
        // The cache lacked the seq, so the store was asked.
        assert_eq!(store.log_calls.load(Ordering::SeqCst), 1);
    }

    #[tokio::test]
    async fn a_fork_is_reported_and_the_held_log_answers() {
        let mut log = TestLog::new(1);
        let at_incept = log.chain();
        log.events.push(add_device(&at_incept, &log.master, 40));
        log.events.push(add_device(&log.chain(), &log.master, 41));
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        // The store holds another valid branch from seq 1, with a head below the cached one.
        let rival = add_device(&at_incept, &log.master, 42);
        let store = Arc::new(FakeStore::new(vec![log.events[0].clone(), rival.clone()]));
        let (resolver, _) = resolver(cache, store, None);
        let did = did_of(&log.scid());
        let result = resolver.resolve(&did, true).await;
        assert_eq!(result.did_resolution_metadata.error, None, "{result:?}");
        let fork = result
            .did_resolution_metadata
            .fork
            .clone()
            .expect("the fork");
        assert_eq!(fork.seq, 1);
        assert_eq!(&fork.ours, log.chain().hash_at(1).unwrap());
        assert_eq!(fork.theirs, ad4m_identity_core::event_hash(&rival).unwrap());
        assert_eq!(
            result.did_document_metadata.version_id.as_deref(),
            Some("2")
        );
        let ids = methods(&result);
        for id in ["#d1", "#d2", "#d3"] {
            assert!(
                ids.contains(&id.to_string()),
                "the held log lists {id}: {ids:?}"
            );
        }
    }

    #[tokio::test]
    async fn private_src_hosts_are_refused_without_a_fetch() {
        let log = TestLog::new(1);
        let did = did_of(&log.scid());
        let (resolver, store) = resolver(in_memory(vec![]), Arc::new(FakeStore::new(vec![])), None);
        for src in [
            "127.0.0.1",
            "10.0.0.8",
            "192.168.1.1:8443",
            "169.254.169.254",
            "100.64.1.1",
            "[::1]",
            "[fc00::1]",
            "[::ffff:127.0.0.1]",
            "localhost:8443",
            "https://0x7f.1",
        ] {
            let result = resolver.resolve(&format!("{did}?src={src}"), true).await;
            assert_eq!(
                result.did_resolution_metadata.error.as_deref(),
                Some("notFound"),
                "{src}"
            );
            let skipped = &result.did_resolution_metadata.skipped;
            assert!(
                skipped
                    .first()
                    .is_some_and(|s| s.reason.starts_with("refused")),
                "{src}: {skipped:?}"
            );
        }
        // The configured store was still asked, as the next source.
        assert!(store.log_calls.load(Ordering::SeqCst) > 0);
    }

    #[tokio::test]
    async fn allow_private_src_lets_a_loopback_src_through() {
        let log = TestLog::new(1);
        let host = log_host(Arc::new(FakeStore::new(log.events.clone()))).await;
        let resolver = local_resolver(in_memory(vec![]), Arc::new(FakeStore::new(vec![])));
        let did = did_of(&log.scid());
        let result = resolver
            .resolve(&format!("{did}?src=127.0.0.1:{}", host.port), false)
            .await;
        assert_eq!(result.did_resolution_metadata.error, None, "{result:?}");
        assert_eq!(host.connections(), 1);
    }

    #[tokio::test]
    async fn a_failed_foreign_fetch_is_not_repeated_for_a_while() {
        let log = TestLog::new(1);
        // The host holds no log: 404.
        let host = log_host(Arc::new(FakeStore::new(vec![]))).await;
        let resolver = local_resolver(in_memory(vec![]), Arc::new(FakeStore::new(vec![])));
        let url = format!("{}?src=log.example:{}", did_of(&log.scid()), host.port);
        for _ in 0..3 {
            let result = resolver.resolve(&url, true).await;
            assert_eq!(
                result.did_resolution_metadata.error.as_deref(),
                Some("notFound")
            );
        }
        assert_eq!(host.connections(), 1, "one fetch, then the miss");
        let result = resolver.resolve(&url, true).await;
        assert!(result.did_resolution_metadata.skipped[0]
            .reason
            .contains("failed within"));
    }

    #[tokio::test]
    async fn a_foreign_host_failure_is_skipped_with_its_reason() {
        let log = TestLog::new(1);
        let host = TestHost::start(|_| response("500 Internal Server Error", &[], b"")).await;
        let resolver = local_resolver(in_memory(vec![]), Arc::new(FakeStore::new(vec![])));
        let url = format!("{}?src=log.example:{}", did_of(&log.scid()), host.port);
        let result = resolver.resolve(&url, true).await;
        let skipped = &result.did_resolution_metadata.skipped;
        assert_eq!(skipped[0].src, format!("log.example:{}", host.port));
        assert_eq!(
            skipped[0].reason,
            "the host answered 500 Internal Server Error"
        );
    }

    #[tokio::test]
    async fn a_name_that_answers_a_private_address_at_fetch_time_is_never_connected() {
        // The up-front check passes a name; the address it answers when the client connects
        // is what counts (DNS rebinding).
        let log = TestLog::new(1);
        let host = log_host(Arc::new(FakeStore::new(log.events.clone()))).await;
        let lookup: crate::identity::src_fetch::Lookup =
            Arc::new(|_| Box::pin(async { Ok(vec!["127.0.0.1".parse().unwrap()]) }));
        let backend: Arc<dyn IdentityBackend> = Arc::new(FakeStore::new(vec![]));
        let resolver = Resolver::new(Arc::new(in_memory(vec![])), backend, None, false)
            .with_src_fetch(SrcFetch::plain_http(false, lookup));
        let url = format!("{}?src=rebind.example:{}", did_of(&log.scid()), host.port);
        let result = resolver.resolve(&url, true).await;
        assert_eq!(
            result.did_resolution_metadata.error.as_deref(),
            Some("notFound")
        );
        let reason = &result.did_resolution_metadata.skipped[0].reason;
        assert!(reason.contains("not a public address"), "{reason}");
        tokio::time::sleep(Duration::from_millis(100)).await;
        assert_eq!(host.connections(), 0);
    }

    #[tokio::test]
    async fn an_unsupported_representation_is_refused() {
        let log = TestLog::new(1);
        let (resolver, _) = resolver(in_memory(vec![]), Arc::new(FakeStore::new(vec![])), None);
        let did = did_of(&log.scid());
        let result = resolver
            .resolve_as(&did, false, Some("application/did+cbor"))
            .await;
        assert_eq!(
            result.did_resolution_metadata.error.as_deref(),
            Some("representationNotSupported")
        );
    }

    #[tokio::test]
    async fn a_device_did_key_resolves_to_its_person() {
        let log = TestLog::new(1);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let (resolver, store) = resolver(in_memory(vec![store.key.multikey()]), store, None);
        let result = resolver
            .resolve(&format!("did:key:{}", log.device.key()), false)
            .await;
        let meta = &result.did_resolution_metadata;
        assert_eq!(meta.error, None, "{result:?}");
        assert_eq!(meta.key_id.as_deref(), Some("d1"));
        assert_eq!(meta.key_valid, Some(true));
        assert_eq!(meta.key_index_mismatch, None);
        assert_eq!(
            result.did_document.as_ref().unwrap()["id"],
            did_of(&log.scid())
        );
        // The confirmed key is remembered: no second index call is needed.
        store.events.lock().unwrap().clear();
        let again = resolver
            .resolve(&format!("did:key:{}", log.device.key()), false)
            .await;
        assert_eq!(again.did_resolution_metadata.key_id.as_deref(), Some("d1"));
    }

    /// A store restored behind the cache on the same branch: a fresh resolve keeps answering
    /// the cached log at its accepted head, trusted, with no fork; the store is skipped as
    /// behind.
    #[tokio::test]
    async fn a_store_behind_the_cache_leaves_the_cached_head_answering() {
        let mut log = TestLog::new(1);
        log.revoke_d1();
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let (resolver, store) = resolver(
            in_memory(vec![store.key.multikey()]),
            store,
            Some("https://store.example"),
        );
        let did = did_of(&log.scid());
        let first = resolver.resolve(&did, true).await;
        assert_eq!(first.did_resolution_metadata.error, None, "{first:?}");

        store.events.lock().unwrap().truncate(1);
        let behind = resolver.resolve(&did, true).await;
        let meta = &behind.did_resolution_metadata;
        assert_eq!(meta.error, None, "{behind:?}");
        assert_eq!(meta.fork, None);
        assert_eq!(meta.head_trusted, Some(true));
        assert_eq!(
            behind.did_document_metadata.version_id.as_deref(),
            Some("1")
        );
        assert!(
            meta.skipped
                .iter()
                .any(|s| s.reason.contains("the store is behind")),
            "{meta:?}"
        );
    }

    #[tokio::test]
    async fn a_revoked_device_key_still_names_its_person() {
        let mut log = TestLog::new(1);
        log.revoke_d1();
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let (resolver, _) = resolver(in_memory(vec![store.key.multikey()]), store, None);
        let result = resolver
            .resolve(&format!("did:key:{}", log.device.key()), false)
            .await;
        let meta = &result.did_resolution_metadata;
        assert_eq!(meta.error, None, "{result:?}");
        assert_eq!(meta.key_id.as_deref(), Some("d1"));
        assert_eq!(meta.key_valid, Some(false));
        assert!(methods(&result).is_empty());
    }

    #[tokio::test]
    async fn an_unknown_device_key_is_not_found() {
        let log = TestLog::new(1);
        let stranger = TestLog::new(2);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let (resolver, _) = resolver(in_memory(vec![store.key.multikey()]), store, None);
        let result = resolver
            .resolve(&format!("did:key:{}", stranger.device.key()), false)
            .await;
        assert_eq!(
            result.did_resolution_metadata.error.as_deref(),
            Some("notFound")
        );
        assert_eq!(result.did_resolution_metadata.key_index_mismatch, None);
    }

    #[tokio::test]
    async fn an_index_answer_whose_log_lacks_the_key_is_a_mismatch() {
        let log = TestLog::new(1);
        let other = TestLog::new(2);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        // The index names `other`, whose log (cached here) does not list the key.
        *store.key_owner_override.lock().unwrap() = Some(did_of(&other.scid()));
        let cache = in_memory(vec![store.key.multikey()]);
        cache.ingest(&other.scid(), &other.events).await.unwrap();
        let (resolver, _) = resolver(cache, store, None);
        let result = resolver
            .resolve(&format!("did:key:{}", log.device.key()), false)
            .await;
        let meta = &result.did_resolution_metadata;
        assert_eq!(meta.error.as_deref(), Some("notFound"), "{result:?}");
        assert_eq!(meta.key_index_mismatch, Some(true));
        assert!(result.did_document.is_none());
    }

    // --- did:scid expressions: proof.record anchors the key ----------------------------------

    use super::test_profiles::{signed_profile, with_record};

    /// `verify_expression` on the JSON expression `answered`, its `proof.record` read as
    /// `verify_expression_proof_with` reads it.
    async fn verifies(cache: &KelCache, answered: &Value) -> bool {
        let expr: crate::types::Expression<Value> =
            serde_json::from_value(answered.clone()).unwrap();
        verify_expression(cache, None, &expr, &answered["proof"]["record"])
            .await
            .unwrap()
    }

    async fn cache_holding(log: &TestLog) -> KelCache {
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        cache
    }

    #[tokio::test]
    async fn a_profile_anchored_before_a_revocation_stays_valid_after_it() {
        let mut log = TestLog::new(41);
        let did = did_of(&log.scid());
        let profile = signed_profile(&did, &log.device);
        let anchored = with_record(&profile, &log.device, 1, 0);
        let cache = cache_holding(&log).await;
        assert!(verifies(&cache, &anchored).await);

        log.revoke_d1();
        accept_signed(&cache, &log.events).await;
        assert!(
            verifies(&cache, &anchored).await,
            "signed at seq 0, before the revoke at seq 1"
        );
        // Anchored at the head, the revoke counts: d1 is revoked there.
        assert!(!verifies(&cache, &with_record(&profile, &log.device, 2, 1)).await);
    }

    #[tokio::test]
    async fn a_profile_anchored_at_or_after_the_revocation_is_invalid() {
        let mut log = TestLog::new(42);
        let did = did_of(&log.scid());
        log.revoke_d1();
        let cache = cache_holding(&log).await;
        let profile = signed_profile(&did, &log.device);
        assert!(!verifies(&cache, &with_record(&profile, &log.device, 1, 1)).await);
    }

    #[tokio::test]
    async fn an_anchor_past_the_head_is_invalid() {
        let log = TestLog::new(43);
        let did = did_of(&log.scid());
        let cache = cache_holding(&log).await;
        let profile = signed_profile(&did, &log.device);
        assert!(!verifies(&cache, &with_record(&profile, &log.device, 1, 1)).await);
        assert!(!verifies(&cache, &with_record(&profile, &log.device, 1, 7)).await);
    }

    #[tokio::test]
    async fn a_tampered_record_is_invalid() {
        let mut log = TestLog::new(44);
        let did = did_of(&log.scid());
        let profile = signed_profile(&did, &log.device);
        // Signed anchored at seq 1, so the key is not valid there once revoked at seq 1...
        log.revoke_d1();
        let cache = cache_holding(&log).await;
        let at_one = with_record(&profile, &log.device, 3, 1);
        assert!(!verifies(&cache, &at_one).await);

        // ...and moving the anchor back, unsigned, does not help.
        let mut earlier = at_one.clone();
        earlier["proof"]["record"]["anchor"] = Value::from(0);
        assert!(!verifies(&cache, &earlier).await, "the anchor is signed");
        let mut version = with_record(&profile, &log.device, 3, 0);
        assert!(verifies(&cache, &version).await);
        version["proof"]["record"]["version"] = Value::from(4);
        assert!(!verifies(&cache, &version).await, "the version is signed");

        // A changed profile breaks the record signature (and the expression's).
        let mut changed = with_record(&profile, &log.device, 3, 0);
        changed["data"]["directMessageLanguage"] = Value::from("lang://other");
        assert!(!verifies(&cache, &changed).await);

        // Malformed records: a missing or an unsigned extra member, a bad signature.
        let good = with_record(&profile, &log.device, 3, 0);
        let mut missing = good.clone();
        missing["proof"]["record"]
            .as_object_mut()
            .unwrap()
            .remove("sig");
        let mut extra = good.clone();
        extra["proof"]["record"]["head"] = Value::from(1);
        let mut garbage = good.clone();
        garbage["proof"]["record"]["sig"] = Value::from("zNotASignature");
        let mut not_an_object = good.clone();
        not_an_object["proof"]["record"] = Value::from("0");
        for bad in [missing, extra, garbage, not_an_object] {
            assert!(!verifies(&cache, &bad).await, "{}", bad["proof"]["record"]);
        }

        // Another log's valid key signing the record for this person.
        let other = TestLog::new(45);
        accept_signed(&cache, &other.events).await;
        let foreign = with_record(&signed_profile(&did, &other.device), &other.device, 1, 0);
        assert!(!verifies(&cache, &foreign).await);
    }

    #[tokio::test]
    async fn a_record_that_holds_needs_the_expression_signature_too() {
        let log = TestLog::new(46);
        let did = did_of(&log.scid());
        let cache = cache_holding(&log).await;
        let mut profile = signed_profile(&did, &log.device);
        // The expression's own signature is broken; the record signs the broken profile.
        profile["proof"]["signature"] = Value::from(hex::encode([7u8; 64]));
        assert!(!verifies(&cache, &with_record(&profile, &log.device, 1, 0)).await);
    }

    /// Adds a bot key to `log` at the next seq; its secret.
    pub(super) fn add_bot(log: &mut TestLog, seed: u8) -> ed25519_dalek::SigningKey {
        use ad4m_identity_core::build::{add_unsigned, cosign};
        use ad4m_identity_core::{DeviceKey, KeyLife};
        let bot = ed25519_dalek::SigningKey::from_bytes(&[seed; 32]);
        let chain = log.chain();
        let device = DeviceKey {
            id: chain.state().next_device_id(),
            sign: bot.key(),
            enc: ad4m_identity_core::encode_x25519_multikey(&[seed; 32]),
            life: KeyLife::Bot,
        };
        let mut event = add_unsigned(&chain, device, "offer", "co-sig").unwrap();
        cosign(&mut event, "m0", &log.master).unwrap();
        log.events.push(event);
        bot
    }

    /// At start the re-check reads every log the cache holds ([`KelCache::load_held`]), so a
    /// key that no longer counts is reported, and the links stored `valid` by it are judged
    /// again, though no link or lookup asks for its log again.
    #[tokio::test]
    async fn the_start_load_reports_keys_that_no_longer_count() {
        use super::super::cache::KeyMap;
        use super::super::verdict::KeyVerdict;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let mut log = TestLog::new(86);
        log.revoke_d1();
        let keys = vec![store_key().multikey()];
        {
            let cache =
                KelCache::open_with_map(&path, keys.clone(), Arc::new(KeyMap::new())).unwrap();
            accept_signed(&cache, &log.events).await;
        }
        // The restart: a key map that holds nothing.
        let cache = KelCache::open_with_map(&path, keys, Arc::new(KeyMap::new())).unwrap();
        let mut changes = cache.subscribe();
        assert_eq!(cache.load_held().await.unwrap(), 1);
        let change = changes.try_recv().expect("a change for the revoked key");
        assert_eq!(change.key, log.device.key());
        assert_eq!(change.verdict, KeyVerdict::Revoked);
        assert!(cache.key_map().log(&log.scid()).is_some());
    }

    #[tokio::test]
    async fn a_bot_key_signs_no_anchored_profile() {
        let mut log = TestLog::new(47);
        let bot = add_bot(&mut log, 78);
        let cache = cache_holding(&log).await;
        let did = did_of(&log.scid());
        let by_bot = signed_profile(&did, &bot);
        assert!(!verifies(&cache, &with_record(&by_bot, &bot, 1, 1)).await);
        // The standing device key at the same anchor does verify.
        let by_device = signed_profile(&did, &log.device);
        assert!(verifies(&cache, &with_record(&by_device, &log.device, 1, 1)).await);
    }

    #[tokio::test]
    async fn an_anchored_profile_refreshes_a_log_shorter_than_its_anchor_once() {
        let mut log = TestLog::new(48);
        let did = did_of(&log.scid());
        let store = FakeStore::new(vec![]);
        let cache = in_memory(vec![store.key.multikey()]);
        cache.ingest(&log.scid(), &log.events).await.unwrap();
        // The store holds seq 1 (a bot added); the cache only seq 0.
        add_bot(&mut log, 79);
        *store.events.lock().unwrap() = log.events.clone();
        let anchored = with_record(&signed_profile(&did, &log.device), &log.device, 1, 1);
        assert!(!verifies(&cache, &anchored).await, "past the cached head");
        let expr: crate::types::Expression<Value> =
            serde_json::from_value(anchored.clone()).unwrap();
        let record = &anchored["proof"]["record"];
        assert!(verify_expression(&cache, Some(&store), &expr, record)
            .await
            .unwrap());
        assert_eq!(store.log_calls.load(Ordering::SeqCst), 1);
        // Now cached: no second read.
        assert!(verify_expression(&cache, Some(&store), &expr, record)
            .await
            .unwrap());
        assert_eq!(store.log_calls.load(Ordering::SeqCst), 1);
    }

    // --- authorship reads a log only up to its store-signed head -----------------------------

    /// Appends an `add` of the standing device key `key` to `log`, signed by its master only:
    /// what any controller can write, the key's holder agreeing or not (spec section 11).
    fn add_key(log: &mut TestLog, key: &ed25519_dalek::SigningKey, seed: u8) {
        use ad4m_identity_core::build::{add_unsigned, cosign};
        use ad4m_identity_core::{DeviceKey, KeyLife};
        let chain = log.chain();
        let device = DeviceKey {
            id: chain.state().next_device_id(),
            sign: key.key(),
            enc: ad4m_identity_core::encode_x25519_multikey(&[seed; 32]),
            life: KeyLife::Standing,
        };
        let mut event = add_unsigned(&chain, device, "offer", "co-sig").unwrap();
        cosign(&mut event, "m0", &log.master).unwrap();
        log.events.push(event);
    }

    /// A `did:key` the cached log lists only past its trusted seq (the store-signed head) does
    /// not resolve to that person, even though the index names it and the log lists it: the
    /// master alone can add any key. The store is down, so no read advances the head.
    #[tokio::test]
    async fn a_did_key_listed_only_past_the_trusted_seq_is_not_found() {
        let mut log = TestLog::new(91);
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        let added = ed25519_dalek::SigningKey::from_bytes(&[92; 32]);
        add_key(&mut log, &added, 93);
        cache.ingest(&log.scid(), &log.events).await.unwrap();
        let store = Arc::new(FakeStore::new(log.events.clone()));
        store.store_down.store(true, Ordering::SeqCst);
        let (resolver, _) = resolver(cache, store, None);
        let result = resolver
            .resolve(&format!("did:key:{}", added.key()), false)
            .await;
        let meta = &result.did_resolution_metadata;
        assert_eq!(meta.error.as_deref(), Some("notFound"), "{result:?}");
        assert_eq!(meta.key_index_mismatch, None);
        assert!(meta.key_id.is_none());
        // d1, listed at the trusted seq, resolves from the same log.
        let d1 = resolver
            .resolve(&format!("did:key:{}", log.device.key()), false)
            .await;
        assert_eq!(d1.did_resolution_metadata.key_id.as_deref(), Some("d1"));
    }

    /// A log only ingested (as a foreign `src` serves it) that lists the victim's key: the key
    /// does not speak for the log's person, so an expression by it authored as that person is
    /// invalid, with or without a record.
    #[tokio::test]
    async fn a_log_without_a_store_signed_head_makes_no_key_speak() {
        let victim = TestLog::new(50);
        let mut attacker = TestLog::new(51);
        add_key(&mut attacker, &victim.device, 52);
        let x = did_of(&attacker.scid());
        let cache = trusting();
        accept_signed(&cache, &victim.events).await;
        cache
            .ingest(&attacker.scid(), &attacker.events)
            .await
            .unwrap();
        assert!(cache.chain(&attacker.scid()).await.unwrap().is_some());
        // The victim's key is d2 at seq 1 of X's log, the attacker's own d1 at seq 0.
        assert!(!key_valid_at_anchor(&cache, &x, &victim.device.key(), 1).await);
        assert!(!key_valid_at_anchor(&cache, &x, &attacker.device.key(), 0).await);

        let rewritten = signed_profile(&x, &victim.device);
        assert!(!verifies(&cache, &with_record(&rewritten, &victim.device, 1, 1)).await);
        // The victim's key still speaks for the victim, whose log is the store's.
        let own = signed_profile(&did_of(&victim.scid()), &victim.device);
        assert!(verifies(&cache, &with_record(&own, &victim.device, 1, 0)).await);
    }

    /// A key added past the accepted head does not speak until a store-signed head covers it.
    #[tokio::test]
    async fn a_key_added_past_the_accepted_head_speaks_only_once_the_head_is_accepted() {
        let mut log = TestLog::new(53);
        let did = did_of(&log.scid());
        let cache = cache_holding(&log).await;
        let second = ed25519_dalek::SigningKey::from_bytes(&[54; 32]);
        add_key(&mut log, &second, 54);
        cache.ingest(&log.scid(), &log.events[1..]).await.unwrap();
        // The second key is d2, added at seq 1; the trusted seq is 0.
        let profile = with_record(&signed_profile(&did, &second), &second, 1, 1);
        assert!(!key_valid_at_anchor(&cache, &did, &second.key(), 1).await);
        assert!(!verifies(&cache, &profile).await);
        // The key listed at the trusted seq still speaks.
        assert!(key_valid_at_anchor(&cache, &did, &log.device.key(), 0).await);

        accept_signed(&cache, &log.events).await;
        assert!(key_valid_at_anchor(&cache, &did, &second.key(), 1).await);
        assert!(verifies(&cache, &profile).await);
    }

    /// A revocation past the accepted head counts only once a store-signed head covers it: a
    /// profile anchored at the revoke's seq is past the trusted seq until then, and the key is
    /// revoked there after.
    #[tokio::test]
    async fn a_revocation_past_the_accepted_head_counts_once_the_head_is_accepted() {
        let mut log = TestLog::new(55);
        let did = did_of(&log.scid());
        let cache = cache_holding(&log).await;
        log.revoke_d1();
        cache.ingest(&log.scid(), &log.events[1..]).await.unwrap();
        let profile = signed_profile(&did, &log.device);
        let before = with_record(&profile, &log.device, 1, 0);
        let at_revoke = with_record(&profile, &log.device, 2, 1);
        assert!(verifies(&cache, &before).await, "at the trusted seq 0");
        assert!(
            !verifies(&cache, &at_revoke).await,
            "past the trusted seq 0"
        );

        accept_signed(&cache, &log.events).await;
        assert!(verifies(&cache, &before).await, "signed before the revoke");
        assert!(
            !verifies(&cache, &at_revoke).await,
            "revoked at the trusted seq 1"
        );
    }

    /// An anchored profile whose anchor is past the trusted seq is invalid, even though the
    /// cached log reaches it; valid once the head is accepted.
    #[tokio::test]
    async fn an_anchor_past_the_trusted_seq_is_invalid_until_the_head_is_accepted() {
        let mut log = TestLog::new(56);
        let did = did_of(&log.scid());
        let cache = cache_holding(&log).await;
        let second = ed25519_dalek::SigningKey::from_bytes(&[57; 32]);
        add_key(&mut log, &second, 57);
        cache.ingest(&log.scid(), &log.events[1..]).await.unwrap();
        let anchored = with_record(&signed_profile(&did, &log.device), &log.device, 1, 1);
        assert_eq!(
            cache.chain(&log.scid()).await.unwrap().unwrap().head().seq,
            1
        );
        assert!(
            !verifies(&cache, &anchored).await,
            "anchor 1 past trusted 0"
        );
        accept_signed(&cache, &log.events).await;
        assert!(verifies(&cache, &anchored).await);
    }

    /// Through the resolver: resolving `did:scid:X?src=<foreign host>` caches X's log, which
    /// lists the victim's key K; an expression by K with `author` rewritten to X still does not
    /// verify, nor does `did:key:K` resolve to X. The foreign host signs its head with a key
    /// the cache trusts: a foreign `src`'s head never counts.
    #[tokio::test]
    async fn a_foreign_log_listing_a_victims_key_does_not_make_it_speak() {
        let victim = TestLog::new(58);
        let mut attacker = TestLog::new(59);
        add_key(&mut attacker, &victim.device, 60);
        let x = did_of(&attacker.scid());
        let host = log_host(Arc::new(FakeStore::new(attacker.events.clone()))).await;
        // The configured store holds only the victim's log; its index names X for every key.
        let store = Arc::new(FakeStore::new(victim.events.clone()));
        *store.key_owner_override.lock().unwrap() = Some(x.clone());
        let resolver = local_resolver(trusting(), store.clone());

        let resolved = resolver
            .resolve(&format!("{x}?src=log.example:{}", host.port), false)
            .await;
        assert_eq!(resolved.did_resolution_metadata.error, None, "{resolved:?}");
        assert_eq!(resolved.did_resolution_metadata.head_trusted, Some(false));
        assert_eq!(
            methods(&resolved),
            vec!["#d1", "#d1-enc", "#d2", "#d2-enc"],
            "resolution shows the foreign log's keys"
        );
        assert!(
            resolver
                .cache
                .chain(&attacker.scid())
                .await
                .unwrap()
                .is_none(),
            "a foreign log is never cached"
        );

        let rewritten = signed_profile(&x, &victim.device);
        let backend: &dyn IdentityBackend = store.as_ref();
        // The foreign log adds K at seq 1: K speaks for X at neither anchor.
        for anchor in [0, 1] {
            let anchored = with_record(&rewritten, &victim.device, 1, anchor);
            let expr: crate::types::Expression<Value> =
                serde_json::from_value(anchored.clone()).unwrap();
            assert!(!verify_expression(
                &resolver.cache,
                Some(backend),
                &expr,
                &anchored["proof"]["record"]
            )
            .await
            .unwrap());
        }

        let by_key = resolver
            .resolve(&format!("did:key:{}", victim.device.key()), false)
            .await;
        assert_eq!(
            by_key.did_resolution_metadata.error.as_deref(),
            Some("notFound"),
            "{by_key:?}"
        );
        assert_eq!(by_key.did_resolution_metadata.key_id, None);
        assert!(by_key.did_document.is_none());
    }

    #[tokio::test]
    async fn a_src_that_serves_a_prefix_does_not_hide_a_revocation_the_store_holds() {
        // d1 is revoked at seq 1; the foreign host serves only seq 0.
        let mut log = TestLog::new(61);
        let prefix = log.events.clone();
        log.revoke_d1();
        let host = log_host(Arc::new(FakeStore::new(prefix))).await;
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = local_resolver(trusting(), store);
        let did = did_of(&log.scid());

        let result = resolver
            .resolve(&format!("{did}?src=log.example:{}", host.port), false)
            .await;
        assert_eq!(result.did_resolution_metadata.error, None, "{result:?}");
        assert!(
            methods(&result).is_empty(),
            "d1 is revoked at the store's head: {result:?}"
        );
        assert_eq!(trusted_seq(&resolver.cache, &log.scid()).await, Some(1));
        assert!(!key_valid_at_anchor(&resolver.cache, &did, &log.device.key(), 1).await);
    }

    /// The trusted seq of the cached log of `scid` ([`KelCache::trusted`]).
    async fn trusted_seq(cache: &KelCache, scid: &str) -> Option<u64> {
        cache
            .trusted(scid)
            .await
            .unwrap()
            .map(|(_, trusted)| trusted)
    }

    #[tokio::test]
    async fn a_src_prefix_never_speaks_for_its_person_while_the_store_answer_is_pending() {
        // d1 is revoked at seq 1; the foreign host serves only seq 0, and the store's answer is
        // held back until a concurrent verifier has looked at the cache.
        let mut log = TestLog::new(62);
        let prefix = log.events.clone();
        log.revoke_d1();
        let host = log_host(Arc::new(FakeStore::new(prefix))).await;
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let resolver = local_resolver(trusting(), store);
        let did = did_of(&log.scid());
        let d1 = log.device.key();
        let url = format!("{did}?src=log.example:{}", host.port);
        let (result, ()) = tokio::join!(resolver.resolve(&url, false), async {
            tokio::time::timeout(std::time::Duration::from_secs(60), entered.notified())
                .await
                .expect("the read reached the paused store");
            // The src has answered (this is the window) and the store's answer is pending.
            // The prefix serves this resolution only: the shared cache holds none of it, and
            // only a store-signed head makes a key speak.
            let held = resolver.cache.chain(&log.scid()).await.unwrap();
            assert!(held.is_none(), "the src's prefix is not cached");
            assert!(
                !key_valid_at_anchor(&resolver.cache, &did, &d1, 0).await,
                "the src's prefix speaks for the person before the store answered"
            );
            release.notify_one();
        });
        assert_eq!(result.did_resolution_metadata.error, None, "{result:?}");
        assert!(
            methods(&result).is_empty(),
            "d1 is revoked at the store's head"
        );
        assert_eq!(trusted_seq(&resolver.cache, &log.scid()).await, Some(1));
        assert!(!key_valid_at_anchor(&resolver.cache, &did, &d1, 1).await);
    }

    #[tokio::test]
    async fn a_src_log_never_speaks_when_the_store_cannot_answer() {
        let log = TestLog::new(63);
        let host = log_host(Arc::new(FakeStore::new(log.events.clone()))).await;
        let store = Arc::new(FakeStore::new(log.events.clone()));
        store.store_down.store(true, Ordering::SeqCst);
        let resolver = local_resolver(trusting(), store);
        let did = did_of(&log.scid());
        let result = resolver
            .resolve(&format!("{did}?src=log.example:{}", host.port), false)
            .await;
        assert_eq!(result.did_resolution_metadata.error, None, "{result:?}");
        assert_eq!(
            methods(&result),
            vec!["#d1", "#d1-enc"],
            "shown in resolution"
        );
        assert!(
            resolver.cache.chain(&log.scid()).await.unwrap().is_none(),
            "a foreign log is never cached"
        );
        assert!(resolver
            .cache
            .stored_events(&log.scid(), 0)
            .await
            .unwrap()
            .is_empty());
        assert!(resolver.cache.accepted_head(&log.scid()).unwrap().is_none());
        assert!(!key_valid_at_anchor(&resolver.cache, &did, &log.device.key(), 0).await);
    }

    /// A foreign log that differs from the cache's at a seq both hold: the answer is the
    /// cache's log with the conflict as `coasys:fork`, and nothing is recorded (the foreign
    /// log was never cached).
    #[tokio::test]
    async fn a_src_that_conflicts_with_the_cache_is_reported_not_recorded() {
        let mut held = TestLog::new(80);
        held.revoke_d1();
        let mut other = TestLog::new(80);
        add_key(
            &mut other,
            &ed25519_dalek::SigningKey::from_bytes(&[81; 32]),
            81,
        );
        assert_eq!(held.scid(), other.scid());
        let host = log_host(Arc::new(FakeStore::new(other.events.clone()))).await;
        let resolver = local_resolver(trusting(), Arc::new(FakeStore::new(held.events.clone())));
        let did = did_of(&held.scid());
        resolver.resolve(&did, false).await;

        let result = resolver
            .resolve(&format!("{did}?src=log.example:{}", host.port), true)
            .await;
        assert_eq!(result.did_resolution_metadata.error, None, "{result:?}");
        let fork = result
            .did_resolution_metadata
            .fork
            .clone()
            .expect("the conflict");
        assert_eq!(fork.seq, 1);
        assert_eq!(fork.ours, held.chain().head().hash);
        assert_eq!(fork.theirs, other.chain().head().hash);
        assert!(
            methods(&result).is_empty(),
            "the cache's log, with the revoke"
        );
        assert_eq!(result.did_resolution_metadata.head_trusted, Some(true));
        assert!(
            resolver.cache.forks(&held.scid()).await.unwrap().is_empty(),
            "no fork recorded"
        );
        assert_eq!(
            resolver
                .cache
                .chain(&held.scid())
                .await
                .unwrap()
                .unwrap()
                .head()
                .hash,
            held.chain().head().hash
        );
    }

    /// A foreign `src` that serves another body at a held seq that no key signed: a hash-only
    /// conflict, not a fork. The answer is the cache's log with no `coasys:fork`; the `src` is
    /// in `coasys:skipped` with why.
    #[tokio::test]
    async fn a_src_with_an_unsigned_conflicting_event_reports_no_fork() {
        let mut held = TestLog::new(84);
        held.revoke_d1();
        let mut page =
            serde_json::to_value(FakeStore::new(held.events.clone()).page(0).unwrap()).unwrap();
        let mut forged = held.events[1].clone();
        forged.proof.clear();
        if let ad4m_identity_core::Op::Revoke { revoke, .. } = &mut forged.op {
            revoke.push("d9".into());
        }
        page["events"][1] = serde_json::to_value(&forged).unwrap();
        let body = serde_json::to_vec(&page).unwrap();
        let host = TestHost::start(move |_| response("200 OK", &[], &body)).await;
        let resolver = local_resolver(trusting(), Arc::new(FakeStore::new(held.events.clone())));
        let did = did_of(&held.scid());
        resolver.resolve(&did, false).await;

        let src = format!("log.example:{}", host.port);
        let result = resolver.resolve(&format!("{did}?src={src}"), true).await;
        let meta = &result.did_resolution_metadata;
        assert_eq!(meta.error, None, "{result:?}");
        assert_eq!(meta.fork, None, "an unsigned body is no fork: {result:?}");
        assert!(
            meta.skipped
                .iter()
                .any(|s| s.src == src && s.reason.contains("does not hold")),
            "{:?}",
            meta.skipped
        );
        assert!(
            methods(&result).is_empty(),
            "the cache's log, with the revoke"
        );
        assert!(resolver.cache.forks(&held.scid()).await.unwrap().is_empty());
    }

    /// A foreign `src` that serves a copy of its rival with the proofs stripped before the signed
    /// copy: every copy is tried, so the signed one reports the conflict as `coasys:fork`.
    #[tokio::test]
    async fn a_src_rival_behind_a_stripped_copy_is_still_reported() {
        let mut held = TestLog::new(85);
        let at_incept = held.chain();
        held.revoke_d1();
        let rival = add_device(&at_incept, &held.master, 86);
        let mut stripped = rival.clone();
        stripped.proof.clear();
        let mut page =
            serde_json::to_value(FakeStore::new(held.events.clone()).page(0).unwrap()).unwrap();
        page["events"] = serde_json::to_value([&held.events[0], &stripped, &rival]).unwrap();
        let body = serde_json::to_vec(&page).unwrap();
        let host = TestHost::start(move |_| response("200 OK", &[], &body)).await;
        let resolver = local_resolver(trusting(), Arc::new(FakeStore::new(held.events.clone())));
        let did = did_of(&held.scid());
        resolver.resolve(&did, false).await;

        let src = format!("log.example:{}", host.port);
        let result = resolver.resolve(&format!("{did}?src={src}"), true).await;
        let fork = result
            .did_resolution_metadata
            .fork
            .clone()
            .unwrap_or_else(|| panic!("the conflict: {result:?}"));
        assert_eq!(fork.seq, 1);
        assert_eq!(fork.theirs, ad4m_identity_core::event_hash(&rival).unwrap());
        assert!(resolver.cache.forks(&held.scid()).await.unwrap().is_empty());
    }

    /// A foreign `src` whose event names a member twice is skipped, though a `Value` of it keeps
    /// only the last of the two (here the event's own `seq`) and would fold.
    #[tokio::test]
    async fn a_src_event_that_names_a_member_twice_is_skipped() {
        let log = TestLog::new(87);
        let mut page =
            serde_json::to_value(FakeStore::new(log.events.clone()).page(0).unwrap()).unwrap();
        let held = page["events"][0].clone();
        page["events"][0] = Value::from("EVENT");
        let twice = format!("{{\"seq\":9,{}", &held.to_string()[1..]);
        let body = page.to_string().replace("\"EVENT\"", &twice).into_bytes();
        let read: Value = serde_json::from_slice(&body).unwrap();
        assert_eq!(read["events"][0], held);
        let host = TestHost::start(move |_| response("200 OK", &[], &body)).await;
        let resolver = local_resolver(trusting(), Arc::new(FakeStore::new(vec![])));
        let did = did_of(&log.scid());
        let src = format!("log.example:{}", host.port);
        let result = resolver.resolve(&format!("{did}?src={src}"), false).await;
        let skipped = &result.did_resolution_metadata.skipped;
        assert!(
            skipped
                .iter()
                .any(|s| s.src == src && s.reason.contains("twice")),
            "{result:?}"
        );
    }

    /// One resolution reads at most `MAX_SRC_LOG_BYTES` from a foreign host, whatever the page
    /// cap allows; past it the src is skipped and nothing of it is kept.
    #[tokio::test]
    async fn a_src_log_past_the_byte_cap_is_skipped() {
        let log = TestLog::new(82);
        let mut page =
            serde_json::to_value(FakeStore::new(log.events.clone()).page(0).unwrap()).unwrap();
        page["pad"] = Value::from("x".repeat(MAX_SRC_LOG_BYTES));
        let body = serde_json::to_vec(&page).unwrap();
        assert!(
            body.len() < ad4m_ldk::identity::MAX_LOG_PAGE_BYTES,
            "under the page cap"
        );
        let host = TestHost::start(move |_| response("200 OK", &[], &body)).await;
        let resolver = local_resolver(trusting(), Arc::new(FakeStore::new(vec![])));
        let did = did_of(&log.scid());
        let src = format!("log.example:{}", host.port);
        let result = resolver.resolve(&format!("{did}?src={src}"), false).await;
        assert_eq!(
            result.did_resolution_metadata.error.as_deref(),
            Some("notFound"),
            "{result:?}"
        );
        let skipped = &result.did_resolution_metadata.skipped;
        assert!(
            skipped
                .iter()
                .any(|s| s.src == src && s.reason.contains("bytes left to read")),
            "{skipped:?}"
        );
        assert!(resolver.cache.chain(&log.scid()).await.unwrap().is_none());
    }

    /// The master key signs the log, never for its person: an expression it signed with the
    /// person as author is invalid, with or without a record.
    #[tokio::test]
    async fn the_master_key_never_signs_for_its_person() {
        let log = TestLog::new(83);
        let did = did_of(&log.scid());
        let cache = cache_holding(&log).await;
        assert!(!key_valid_at_anchor(&cache, &did, &log.master.key(), 0).await);
        let by_master = signed_profile(&did, &log.master);
        assert!(!verifies(&cache, &with_record(&by_master, &log.master, 1, 0)).await);
        let by_device = signed_profile(&did, &log.device);
        assert!(verifies(&cache, &with_record(&by_device, &log.device, 1, 0)).await);
    }

    /// A log that admitted a key is read again from the store once per `ADMIT_FRESHNESS`, and
    /// the read advances its trusted seq. With the store unreachable the cached trusted head
    /// answers, and the failed attempt counts as the window's read. The anchor fixes the
    /// verdict: a revocation the refresh brings in does not touch a profile signed before it.
    #[tokio::test]
    async fn an_admitting_log_is_read_again_once_per_freshness_window() {
        let mut log = TestLog::new(84);
        let did = did_of(&log.scid());
        let store = FakeStore::new(log.events.clone());
        let cache = trusting();
        let anchored = with_record(&signed_profile(&did, &log.device), &log.device, 1, 0);
        let expr: crate::types::Expression<Value> =
            serde_json::from_value(anchored.clone()).unwrap();
        let record = &anchored["proof"]["record"];
        let backend: &dyn IdentityBackend = &store;
        let verify = |now: u64| verify_expression_at(&cache, Some(backend), &expr, record, now);
        let now = super::super::now();
        assert!(verify(now).await.unwrap(), "read from the store, d1 valid");

        log.revoke_d1();
        *store.events.lock().unwrap() = log.events.clone();
        let reads = store.log_calls.load(Ordering::SeqCst);
        assert!(verify(now + ADMIT_FRESHNESS - 5).await.unwrap());
        assert_eq!(store.log_calls.load(Ordering::SeqCst), reads, "no read");
        assert_eq!(trusted_seq(&cache, &log.scid()).await, Some(0));

        store.store_down.store(true, Ordering::SeqCst);
        assert!(
            verify(now + ADMIT_FRESHNESS + 5).await.unwrap(),
            "offline: the cached trusted head answers"
        );
        assert_eq!(store.log_calls.load(Ordering::SeqCst), reads + 1);

        store.store_down.store(false, Ordering::SeqCst);
        assert!(verify(now + ADMIT_FRESHNESS + 10).await.unwrap());
        assert_eq!(
            store.log_calls.load(Ordering::SeqCst),
            reads + 1,
            "a failed attempt counts: no new read within the window after it"
        );
        assert_eq!(trusted_seq(&cache, &log.scid()).await, Some(0));

        assert!(
            verify(now + 2 * ADMIT_FRESHNESS + 10).await.unwrap(),
            "signed at seq 0, before the revoke"
        );
        assert_eq!(store.log_calls.load(Ordering::SeqCst), reads + 2);
        assert_eq!(
            trusted_seq(&cache, &log.scid()).await,
            Some(1),
            "past the next window the store's revocation is read"
        );
    }

    /// A key the log does not admit (here one it never listed) reads the store once per
    /// `ADMIT_FRESHNESS` window too, not on every verification, store up or down.
    #[tokio::test]
    async fn a_key_that_does_not_speak_reads_the_store_once_per_window() {
        let log = TestLog::new(86);
        let did = did_of(&log.scid());
        let store = FakeStore::new(log.events.clone());
        let cache = trusting();
        let stranger = ed25519_dalek::SigningKey::from_bytes(&[87; 32]);
        // The record signature holds under the stranger's key, so the log decides.
        let anchored = with_record(&signed_profile(&did, &stranger), &stranger, 1, 0);
        let expr: crate::types::Expression<Value> =
            serde_json::from_value(anchored.clone()).unwrap();
        let record = &anchored["proof"]["record"];
        let backend: &dyn IdentityBackend = &store;
        let verify = |now: u64| verify_expression_at(&cache, Some(backend), &expr, record, now);
        let now = super::super::now();
        assert!(!verify(now).await.unwrap());
        assert_eq!(store.log_calls.load(Ordering::SeqCst), 1);
        assert!(!verify(now + 5).await.unwrap());
        assert!(!verify(now + ADMIT_FRESHNESS - 5).await.unwrap());
        assert_eq!(
            store.log_calls.load(Ordering::SeqCst),
            1,
            "no read within the window"
        );

        store.store_down.store(true, Ordering::SeqCst);
        assert!(!verify(now + ADMIT_FRESHNESS + 5).await.unwrap());
        assert_eq!(store.log_calls.load(Ordering::SeqCst), 2);
        assert!(!verify(now + ADMIT_FRESHNESS + 10).await.unwrap());
        assert_eq!(
            store.log_calls.load(Ordering::SeqCst),
            2,
            "a failed read counts as the window's read"
        );
    }

    /// `coasys:headTrusted` follows `KelCache::trusted`: once the key that signed the accepted
    /// head leaves `identity.storeKeys`, the cached log answers with an untrusted head.
    #[tokio::test]
    async fn head_trusted_follows_the_configured_store_keys_across_a_reopen() {
        use crate::identity::head::test_store_key::TestStoreKey;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let log = TestLog::new(85);
        let did = did_of(&log.scid());
        let store = Arc::new(FakeStore::new(log.events.clone()));
        {
            let cache = KelCache::open(&path, vec![store.key.multikey()]).unwrap();
            let (resolver, _) = resolver(cache, store.clone(), None);
            let result = resolver.resolve(&did, false).await;
            assert_eq!(result.did_resolution_metadata.head_trusted, Some(true));
        }
        let cache = KelCache::open(&path, vec![TestStoreKey::new(3).multikey()]).unwrap();
        let (resolver, store) = resolver(cache, store, None);
        let calls = store.log_calls.load(Ordering::SeqCst);
        let result = resolver.resolve(&did, false).await;
        assert_eq!(
            store.log_calls.load(Ordering::SeqCst),
            calls,
            "the cache answered"
        );
        assert_eq!(
            result.did_resolution_metadata.source.as_deref(),
            Some("cache")
        );
        assert_eq!(result.did_resolution_metadata.head_trusted, Some(false));
    }

    #[tokio::test]
    async fn a_tampered_record_is_invalid_even_when_the_key_is_valid_at_the_head() {
        // d1 is valid at every seq, so only the record itself refuses these.
        let log = TestLog::new(64);
        let did = did_of(&log.scid());
        let profile = signed_profile(&did, &log.device);
        let cache = cache_holding(&log).await;
        let good = with_record(&profile, &log.device, 3, 0);
        assert!(verifies(&cache, &good).await);
        let mut garbage = good.clone();
        garbage["proof"]["record"]["sig"] = Value::from("zNotASignature");
        let mut version = good.clone();
        version["proof"]["record"]["version"] = Value::from(4);
        let mut not_an_object = good.clone();
        not_an_object["proof"]["record"] = Value::from("0");
        for bad in [garbage, version, not_an_object] {
            assert!(!verifies(&cache, &bad).await, "{}", bad["proof"]["record"]);
        }
    }

    /// A store log with no trusted head that runs past the page bound is unavailable, as on the
    /// signed path: the prefix the cache took must not answer as the store's log.
    #[tokio::test]
    async fn an_unsigned_store_log_past_the_page_bound_is_unavailable() {
        use ad4m_identity_core::build::{add_unsigned, cosign};
        use ad4m_identity_core::{DeviceKey, KelPolicy, KeyLife};
        let log = TestLog::new(65);
        let mut events = log.events.clone();
        let mut chain = log.chain();
        // One full page, and two events past it.
        for i in 0..PAGE_EVENTS as u16 + 1 {
            let mut seed = [9u8; 32];
            seed[..2].copy_from_slice(&i.to_be_bytes());
            let device = DeviceKey {
                id: chain.state().next_device_id(),
                sign: ed25519_dalek::SigningKey::from_bytes(&seed).key(),
                enc: ad4m_identity_core::encode_x25519_multikey(&seed),
                life: KeyLife::Standing,
            };
            let mut add = add_unsigned(&chain, device, "offer", "co-sig").unwrap();
            cosign(&mut add, "m0", &log.master).unwrap();
            chain.append(&KelPolicy, &add).unwrap();
            events.push(add);
        }
        let store = Arc::new(FakeStore::new(events));
        *store.page_limit.lock().unwrap() = Some(PAGE_EVENTS);
        // No store key: the head counts for nothing, the events go through `ingest`.
        let (resolver, _) = resolver(in_memory(vec![]), store, Some("https://store.example"));
        let scid = log.scid();

        let past = resolver.fetch_store_unsigned_within(&scid, 1).await;
        assert!(
            matches!(&past, Err(CacheError::Unavailable(why)) if why.contains("runs past 1 pages")),
            "{past:?}"
        );
        // The next page holds the rest.
        resolver
            .fetch_store_unsigned_within(&scid, 1)
            .await
            .unwrap();
        let held = resolver.cache.chain(&scid).await.unwrap().unwrap();
        assert_eq!(held.head().seq, PAGE_EVENTS as u64 + 1);
    }
}

/// `did:scid` profile expressions as the agent language answers them, for tests here and in
/// `languages`.
#[cfg(test)]
pub(crate) mod test_profiles {
    use ad4m_identity_core::build::Signer;
    use ed25519_dalek::SigningKey;
    use serde_json::{json, Value};

    /// An Agent profile authored by `author`, signed by the device key `signer` the way
    /// `create_signed_expression` signs, `proof.key` the signer's `did:key`: what an agent
    /// record stores as its `profile`.
    pub fn signed_profile(author: &str, signer: &SigningKey) -> Value {
        let data = crate::js_core::utils::sort_json_value(&json!({
            "did": author,
            "perspective": { "links": [] },
            "directMessageLanguage": "lang://dm",
        }));
        let timestamp = chrono::Utc::now();
        let signature = ed25519_dalek::Signer::sign(
            signer,
            &crate::agent::signatures::hash_data_and_timestamp(&data, &timestamp),
        );
        json!({
            "author": author,
            "timestamp": timestamp.to_rfc3339_opts(chrono::SecondsFormat::Millis, true),
            "data": data,
            "proof": {
                "key": format!("did:key:{}", signer.key()),
                "signature": hex::encode(signature.to_bytes()),
            },
        })
    }

    /// `profile` with `proof.record`: `signer`'s `coasys:agent-record` signature over the agent record
    /// `{profile, version, anchor}`, as the agent language answers a `did:scid` profile.
    pub fn with_record(profile: &Value, signer: &SigningKey, version: u64, anchor: u64) -> Value {
        let record = ad4m_ldk::identity::AgentRecord {
            did: profile["author"].as_str().unwrap().to_string(),
            profile: profile.clone(),
            version,
            signed_by: profile["proof"]["key"].as_str().unwrap().to_string(),
            anchor: Some(anchor),
            sig: String::new(),
        };
        let bytes = ad4m_identity_core::signing_bytes(
            ad4m_identity_core::AGENT_RECORD_DOMAIN,
            &record.signed_value(),
        )
        .unwrap();
        let sig = ad4m_hash_chain::encode_proof_value(&signer.sign(&bytes));
        let mut answered = profile.clone();
        answered["proof"]["record"] = json!({ "version": version, "anchor": anchor, "sig": sig });
        answered
    }
}

#[cfg(test)]
mod link_check_tests {
    use super::*;
    use crate::agent::signatures::{
        anchored_signing_bytes, hash_data_and_timestamp, signature_holds, verify_by, TestSigner,
    };
    use crate::identity::cache::tests::{accept_signed, trusting, FakeStore, TestLog};
    use crate::identity::verdict::{InvalidReason, KeyVerdict, VerdictChange};
    use crate::types::{Expression, ExpressionProof, Link};
    use ad4m_identity_core::build::Signer;
    use std::sync::atomic::Ordering;

    const NOW: u64 = 1_000;

    fn link() -> Link {
        Link {
            source: "ad4m://s".into(),
            predicate: Some("ad4m://p".into()),
            target: "ad4m://t".into(),
        }
    }

    /// A link signed by `signer` (a key of a [`TestLog`]): anchored at `anchor`, or over the
    /// old signed bytes without one.
    fn signed_with(signer: &dyn Signer, anchor: Option<u64>) -> Expression<Link> {
        let key = signer.key();
        let now = chrono::Utc::now();
        let timestamp = now.to_rfc3339_opts(chrono::SecondsFormat::Millis, true);
        let data = link();
        let bytes = match anchor {
            Some(anchor) => anchored_signing_bytes(&data, &timestamp, anchor).unwrap(),
            None => hash_data_and_timestamp(&data, &now),
        };
        Expression {
            author: format!("did:key:{key}"),
            timestamp,
            data,
            proof: ExpressionProof {
                key: format!("did:key:{key}#{key}"),
                signature: hex::encode(signer.sign(&bytes)),
                anchor,
            },
        }
    }

    async fn cache_with(log: &TestLog) -> KelCache {
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        cache
    }

    fn check(cache: &KelCache, expr: &Expression<Link>) -> CheckedLink {
        check_signed_with(expr, cache.key_map(), None, NOW)
    }

    fn valid_for(did: Option<String>) -> CheckedLink {
        CheckedLink {
            verdict: LinkVerdict::Valid,
            person: did,
            by_bot: false,
        }
    }

    /// Valid, counted for `did`, authored by one of its bots.
    fn valid_for_bot(did: String) -> CheckedLink {
        CheckedLink {
            verdict: LinkVerdict::Valid,
            person: Some(did),
            by_bot: true,
        }
    }

    #[tokio::test]
    async fn an_anchored_link_by_a_device_key_counts_for_its_person() {
        let log = TestLog::new(61);
        let cache = cache_with(&log).await;
        let expr = signed_with(&log.device, Some(0));
        assert!(signature_holds(&expr));
        assert_eq!(check(&cache, &expr), valid_for(Some(did_of(&log.scid()))));
    }

    #[tokio::test]
    async fn the_signature_covers_the_anchor() {
        let log = TestLog::new(62);
        let cache = cache_with(&log).await;
        let mut moved = signed_with(&log.device, Some(0));
        moved.proof.anchor = Some(1);
        assert_eq!(
            check(&cache, &moved).verdict,
            LinkVerdict::Invalid(InvalidReason::BadSignature)
        );
        let mut dropped = signed_with(&log.device, Some(0));
        dropped.proof.anchor = None;
        assert_eq!(
            check(&cache, &dropped).verdict,
            LinkVerdict::Invalid(InvalidReason::BadSignature)
        );
    }

    #[test]
    fn a_did_key_link_without_an_anchor_verifies_as_before() {
        let signer = TestSigner::generate();
        let expr = signer.sign(link());
        assert!(
            verify_by(&expr, &expr.author).unwrap(),
            "the old signed bytes"
        );
        let map = KeyMap::new();
        assert_eq!(check_signed_with(&expr, &map, None, NOW), valid_for(None));
        map.note_no_log(&signer.multikey());
        assert_eq!(check_signed_with(&expr, &map, None, NOW), valid_for(None));
    }

    #[test]
    fn an_anchored_link_by_a_key_no_log_lists_does_not_count() {
        let signer = TestSigner::generate();
        let expr = signer.sign_anchored(link(), 0);
        assert!(signature_holds(&expr));
        let map = KeyMap::new();
        assert_eq!(
            check_signed_with(&expr, &map, None, NOW).verdict,
            LinkVerdict::CantCheck,
            "nothing known yet"
        );
        map.note_no_log(&signer.multikey());
        assert_eq!(
            check_signed_with(&expr, &map, None, NOW).verdict,
            LinkVerdict::Invalid(InvalidReason::NotListed)
        );
    }

    #[tokio::test]
    async fn a_master_key_never_signs_a_link() {
        let log = TestLog::new(63);
        let cache = cache_with(&log).await;
        for anchor in [Some(0), None] {
            let expr = signed_with(&log.master, anchor);
            assert_eq!(
                check(&cache, &expr).verdict,
                LinkVerdict::Invalid(InvalidReason::MasterKey)
            );
        }
    }

    #[tokio::test]
    async fn an_anchor_past_the_trusted_seq_cant_be_checked() {
        let log = TestLog::new(64);
        let cache = cache_with(&log).await;
        let expr = signed_with(&log.device, Some(1));
        assert_eq!(check(&cache, &expr).verdict, LinkVerdict::CantCheck);
    }

    #[tokio::test]
    async fn a_key_revoked_at_or_before_the_anchor_is_invalid() {
        let mut log = TestLog::new(65);
        log.revoke_d1();
        let cache = cache_with(&log).await;
        assert_eq!(
            check(&cache, &signed_with(&log.device, Some(1))).verdict,
            LinkVerdict::Invalid(InvalidReason::Revoked)
        );
        let before = signed_with(&log.device, Some(0));
        assert_eq!(
            check_signed_with(&before, cache.key_map(), Some(false), NOW),
            valid_for(Some(did_of(&log.scid()))),
            "signed before the revocation, and in the space before it"
        );
        assert_eq!(
            check(&cache, &before).verdict,
            LinkVerdict::Flagged,
            "signed before the revocation, order unknown"
        );
    }

    #[tokio::test]
    async fn a_revocation_reaches_the_link_that_could_not_be_checked() {
        let mut log = TestLog::new(66);
        let cache = cache_with(&log).await;
        let mut changes = cache.subscribe();
        let expr = signed_with(&log.device, Some(1));
        assert_eq!(check(&cache, &expr).verdict, LinkVerdict::CantCheck);

        log.revoke_d1();
        accept_signed(&cache, &log.events).await;
        assert_eq!(
            changes.try_recv().expect("a verdict change"),
            VerdictChange {
                key: log.device.key(),
                scid: log.scid(),
                verdict: KeyVerdict::Revoked,
            }
        );
        assert_eq!(
            check(&cache, &expr).verdict,
            LinkVerdict::Invalid(InvalidReason::Revoked)
        );
    }

    /// A key that signed before any log listed it (a guest key the claim lists as `d1`).
    #[tokio::test]
    async fn an_unanchored_link_by_a_key_a_log_adopts_is_judged_at_its_listing() {
        let mut log = TestLog::new(67);
        let expr = signed_with(&log.device, None);
        let cache = trusting();
        cache.key_map().note_no_log(&log.device.key());
        assert_eq!(check(&cache, &expr), valid_for(None), "no person yet");

        let mut changes = cache.subscribe();
        accept_signed(&cache, &log.events).await;
        assert_eq!(
            changes.try_recv().expect("the key's first listing").verdict,
            KeyVerdict::Valid
        );
        let person = Some(did_of(&log.scid()));
        assert_eq!(check(&cache, &expr), valid_for(person.clone()));

        // Revoked later: judged at the seq that listed the key, so it stays the person's
        // where the space is known to have held it before the revocation, and is flagged
        // otherwise.
        log.revoke_d1();
        accept_signed(&cache, &log.events).await;
        assert_eq!(
            check_signed_with(&expr, cache.key_map(), Some(false), NOW),
            valid_for(person)
        );
        for entered in [None, Some(true)] {
            assert_eq!(
                check_signed_with(&expr, cache.key_map(), entered, NOW).verdict,
                LinkVerdict::Flagged,
                "entered {entered:?}"
            );
        }
    }

    fn resolver_on(store: Arc<FakeStore>) -> Resolver {
        let backend: Arc<dyn IdentityBackend> = store;
        Resolver::new(Arc::new(trusting()), backend, None, false)
    }

    #[tokio::test]
    async fn author_of_finds_the_person_once_and_keeps_it() {
        let log = TestLog::new(68);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = resolver_on(store.clone());
        let device = format!("did:key:{}", log.device.key());
        let person = Author::Person {
            did: did_of(&log.scid()),
            key_id: "d1".into(),
            revoked: None,
        };
        assert_eq!(resolver.author_of(&device).await, person);
        assert_eq!(resolver.author_of(&device).await, person);
        assert_eq!(store.key_owner_calls.load(Ordering::SeqCst), 1);
        assert_eq!(
            resolver
                .author_of(&format!("did:key:{}", log.master.key()))
                .await,
            Author::NoLog,
            "a master key speaks for no person"
        );
        assert_eq!(
            resolver.author_of("did:web:example.com").await,
            Author::NoLog
        );
    }

    #[tokio::test]
    async fn author_of_keeps_no_log_and_never_keeps_unavailable() {
        let store = Arc::new(FakeStore::new(TestLog::new(69).events));
        let resolver = resolver_on(store.clone());
        let guest = TestSigner::generate();
        assert_eq!(resolver.author_of(&guest.did).await, Author::NoLog);
        assert_eq!(resolver.author_of(&guest.did).await, Author::NoLog);
        assert_eq!(store.key_owner_calls.load(Ordering::SeqCst), 1);

        let other = TestSigner::generate();
        store.key_index_down.store(true, Ordering::SeqCst);
        assert_eq!(resolver.author_of(&other.did).await, Author::Unavailable);
        assert!(matches!(
            resolver.cache.key_map().lookup(&other.multikey()),
            KeyLookup::Unknown
        ));
        // The breaker: the index is not asked again at once.
        let calls = store.key_owner_calls.load(Ordering::SeqCst);
        assert_eq!(resolver.author_of(&other.did).await, Author::Unavailable);
        assert_eq!(store.key_owner_calls.load(Ordering::SeqCst), calls);
    }

    #[tokio::test]
    async fn prepare_fills_the_key_map_for_a_check_without_io() {
        let log = TestLog::new(70);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = resolver_on(store);
        let expr = signed_with(&log.device, Some(0));
        assert_eq!(
            check_signed_with(&expr, resolver.cache.key_map(), None, NOW).verdict,
            LinkVerdict::CantCheck
        );
        let _hold = resolver
            .prepare(&[(expr.author.clone(), expr.proof.anchor)])
            .await;
        assert_eq!(
            check_signed_with(&expr, resolver.cache.key_map(), None, NOW),
            valid_for(Some(did_of(&log.scid())))
        );
    }

    /// A bot key is a device key with the mark: its agent's links anchor like any device's
    /// and count for the person, marked `by_bot`.
    #[tokio::test]
    async fn a_bot_keys_link_counts_for_its_person_with_the_bot_mark() {
        let mut log = TestLog::new(67);
        let bot = super::tests::add_bot(&mut log, 68);
        let cache = cache_with(&log).await;
        let agent = format!("did:key:{}", bot.key());
        let anchor = crate::identity::anchor_in(cache.key_map(), &agent, &log.scid());
        assert_eq!(anchor, Some(1), "the trusted seq");
        for anchor in [anchor, None] {
            assert_eq!(
                check(&cache, &signed_with(&bot, anchor)),
                valid_for_bot(did_of(&log.scid())),
                "anchor {anchor:?}"
            );
        }
    }

    /// One batch asks the key index about at most `DISCOVERY_PER_BATCH` signers the key map
    /// does not know; the rest stay unknown (their links `CantCheck`) for the next batch or the
    /// re-check. Signers the map already knows do not count.
    #[tokio::test]
    async fn a_batch_asks_the_key_index_about_a_bounded_number_of_new_signers() {
        let store = Arc::new(FakeStore::new(vec![]));
        let resolver = resolver_on(store.clone());
        let signers: Vec<(String, Option<u64>)> = (0..DISCOVERY_PER_BATCH + 36)
            .map(|_| (TestSigner::generate().did, Some(0)))
            .collect();
        let _hold = resolver.prepare(&signers).await;
        assert_eq!(
            store.key_owner_calls.load(Ordering::SeqCst),
            DISCOVERY_PER_BATCH
        );
        let unknown = signers
            .iter()
            .filter(|(did, _)| {
                matches!(
                    resolver.cache.key_map().lookup(multikey_of(did).unwrap()),
                    KeyLookup::Unknown
                )
            })
            .count();
        assert_eq!(unknown, 36);

        let _hold = resolver.prepare(&signers).await;
        assert_eq!(
            store.key_owner_calls.load(Ordering::SeqCst),
            DISCOVERY_PER_BATCH + 36
        );
    }

    /// A cached head the store has not confirmed within `ADMIT_FRESHNESS` admits no new link,
    /// whatever its anchor: the store may hold a revocation the cache has not seen. With the
    /// store down the refresh fails and the link stays `CantCheck`, not `Valid`; once the
    /// store answers, the read brings the revocation and the link is flagged.
    #[tokio::test]
    async fn a_failed_refresh_past_the_window_admits_no_new_link() {
        let mut log = TestLog::new(72);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = resolver_on(store.clone());
        let now = super::super::now();
        let signers = |links: &[Expression<Link>]| -> Vec<(String, Option<u64>)> {
            links
                .iter()
                .map(|l| (l.author.clone(), l.proof.anchor))
                .collect()
        };
        let fresh = signed_with(&log.device, Some(0));
        let _hold = resolver
            .prepare_at(&signers(std::slice::from_ref(&fresh)), now)
            .await;
        assert_eq!(
            check_signed_with(&fresh, resolver.cache.key_map(), None, now),
            valid_for(Some(did_of(&log.scid())))
        );

        // The store takes the revocation; the cached head does not know it.
        log.revoke_d1();
        *store.events.lock().unwrap() = log.events.clone();
        let later = now + ADMIT_FRESHNESS + 5;
        let links = [
            signed_with(&log.device, Some(0)),
            signed_with(&log.device, None),
        ];
        let verdicts = |at: u64| {
            links
                .iter()
                .map(|l| check_signed_with(l, resolver.cache.key_map(), None, at).verdict)
                .collect::<Vec<_>>()
        };
        assert_eq!(
            verdicts(later),
            [LinkVerdict::CantCheck, LinkVerdict::CantCheck]
        );

        store.store_down.store(true, Ordering::SeqCst);
        let _hold = resolver.prepare_at(&signers(&links), later).await;
        assert_eq!(
            verdicts(later),
            [LinkVerdict::CantCheck, LinkVerdict::CantCheck],
            "the store is unreachable: nothing confirms the head"
        );

        store.store_down.store(false, Ordering::SeqCst);
        let after = later + ADMIT_FRESHNESS + 5;
        let _hold = resolver.prepare_at(&signers(&links), after).await;
        assert_eq!(
            verdicts(after),
            [LinkVerdict::Flagged, LinkVerdict::Flagged]
        );
        // A link a counted row stands for keeps its verdict: no fresh head is asked of it.
        assert_eq!(
            check_signed_with(&fresh, resolver.cache.key_map(), Some(false), after),
            valid_for(Some(did_of(&log.scid())))
        );
    }

    /// A refresh fails; an immediate retry (a boot sweep's) within the throttle window does
    /// not refetch, yet its fresh hold still reports the failure. Only a refetch the store
    /// answers clears it.
    #[tokio::test]
    async fn an_immediate_retry_after_a_failed_refresh_still_reports_the_failure() {
        let log = TestLog::new(73);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = resolver_on(store.clone());
        let device = format!("did:key:{}", log.device.key());
        let person = did_of(&log.scid());
        let now = crate::identity::now();
        let signers = [(device.clone(), Some(0))];

        let hold = resolver.prepare_at(&signers, now).await;
        assert!(hold.refresh_failures().is_empty());
        drop(hold);

        let later = now + ADMIT_FRESHNESS + 5;
        store.store_down.store(true, Ordering::SeqCst);
        let hold = resolver.prepare_at(&signers, later).await;
        assert_eq!(hold.refresh_failures(), [person.clone()]);
        drop(hold);

        // The store is back, but the retry is within the window: no refetch, still failed.
        store.store_down.store(false, Ordering::SeqCst);
        let reads = store.log_calls.load(Ordering::SeqCst);
        let hold = resolver.prepare_at(&signers, later + 1).await;
        assert_eq!(store.log_calls.load(Ordering::SeqCst), reads);
        assert_eq!(hold.refresh_failures(), [person.clone()]);
        drop(hold);

        // Past the window the log is refetched; the store answers and the failure clears.
        let after = later + ADMIT_FRESHNESS + 5;
        let hold = resolver.prepare_at(&signers, after).await;
        assert!(store.log_calls.load(Ordering::SeqCst) > reads);
        assert!(hold.refresh_failures().is_empty());
        drop(hold);
        let hold = resolver.prepare_at(&signers, after + 1).await;
        assert!(hold.refresh_failures().is_empty());
    }

    /// Interleaving (a) at the resolver: L is fresh after a successful read, but its entry is
    /// evicted between the throttle read and the decision. `prepare` refetches instead of
    /// skipping the store with no failure.
    #[tokio::test]
    async fn prepare_refetches_when_the_entry_is_evicted_at_the_decision() {
        let log = TestLog::new(74);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = resolver_on(store.clone());
        let device = format!("did:key:{}", log.device.key());
        let scid = scid_from(&log.scid()).to_string();
        let now = crate::identity::now();
        let signers = [(device.clone(), Some(0))];
        drop(resolver.prepare_at(&signers, now).await);
        let reads = store.log_calls.load(Ordering::SeqCst);
        drop(resolver.prepare_at(&signers, now + 1).await);
        assert_eq!(store.log_calls.load(Ordering::SeqCst), reads, "throttled");
        crate::identity::cache::evict_at_next_refresh_check(&scid);
        let hold = resolver.prepare_at(&signers, now + 2).await;
        assert!(store.log_calls.load(Ordering::SeqCst) > reads, "refetched");
        assert!(hold.refresh_failures().is_empty());
    }

    /// The key index lists a signer, but the read of its log cannot finish yet (a later
    /// format, an outage): no verdict is stored, whether the link is anchored or not. Only an
    /// outage opens the key-index breaker. Once the log reads, the links are `Valid`. A log that
    /// is just invalid is not a reason to wait: see
    /// `a_broken_log_read_gets_a_final_verdict_not_pending`.
    #[tokio::test]
    async fn a_failed_log_read_leaves_the_signers_links_pending_never_not_listed() {
        for (tail, outage) in [
            (
                Some(serde_json::json!({"format": "coasys/2", "seq": 1})),
                false,
            ),
            (None, true),
        ] {
            let log = TestLog::new(76);
            let store = Arc::new(FakeStore::new(log.events.clone()));
            *store.raw_tail.lock().unwrap() = tail;
            store.store_down.store(outage, Ordering::SeqCst);
            let resolver = resolver_on(store.clone());
            let now = super::super::service::now();
            let links = [
                signed_with(&log.device, Some(0)),
                signed_with(&log.device, None),
            ];
            let signers: Vec<(String, Option<u64>)> = links
                .iter()
                .map(|l| (l.author.clone(), l.proof.anchor))
                .collect();
            let _hold = resolver.prepare_at(&signers, now).await;
            for link in &links {
                assert_eq!(
                    check_signed_with(link, resolver.cache.key_map(), None, now).verdict,
                    LinkVerdict::CantCheck,
                    "outage: {outage}"
                );
            }
            assert_eq!(
                resolver.index_down_until.lock().unwrap().is_some(),
                outage,
                "only an outage opens the breaker"
            );

            // The log reads again: both links hold.
            *store.raw_tail.lock().unwrap() = None;
            store.store_down.store(false, Ordering::SeqCst);
            *resolver.index_down_until.lock().unwrap() = None;
            let _hold = resolver.prepare_at(&signers, now).await;
            assert_eq!(
                check_signed_with(&links[0], resolver.cache.key_map(), None, now),
                valid_for(Some(did_of(&log.scid()))),
                "outage: {outage}"
            );
        }
    }

    /// The key index lists a signer, but its log in the store has a broken `coasys/1` tail (an
    /// invalid event, not a later format). That is no reason to wait: the key stays unlisted
    /// and the links get a final verdict, as before later formats were named. The store is
    /// not asked again on every prepare, and the breaker stays shut.
    #[tokio::test]
    async fn a_broken_log_read_gets_a_final_verdict_not_pending() {
        let log = TestLog::new(77);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        *store.raw_tail.lock().unwrap() = Some(serde_json::json!({"format": "coasys/1", "seq": 1}));
        let resolver = resolver_on(store.clone());
        let now = super::super::service::now();
        let links = [
            signed_with(&log.device, Some(0)),
            signed_with(&log.device, None),
        ];
        let signers: Vec<(String, Option<u64>)> = links
            .iter()
            .map(|l| (l.author.clone(), l.proof.anchor))
            .collect();
        let _hold = resolver.prepare_at(&signers, now).await;
        let verdicts: Vec<_> = links
            .iter()
            .map(|l| check_signed_with(l, resolver.cache.key_map(), None, now).verdict)
            .collect();
        eprintln!("broken-tail verdicts: {verdicts:?}");
        assert_eq!(
            verdicts,
            [
                LinkVerdict::Invalid(InvalidReason::NotListed),
                LinkVerdict::Valid
            ],
            "the verdicts a log that does not read had before later formats were named"
        );
        assert!(resolver.index_down_until.lock().unwrap().is_none());
    }

    /// Whoever holds a revoked device key (a thief, say) signs a link today, after the
    /// revocation is accepted, and names an anchor before it, or no anchor at all. The
    /// executor knows no space order, so the link is flagged and speaks for nobody.
    #[tokio::test]
    async fn a_revoked_key_cannot_backdate_an_anchor_to_speak_for_its_person() {
        let mut log = TestLog::new(71);
        log.revoke_d1();
        let cache = cache_with(&log).await;
        for anchor in [Some(0), None] {
            let expr = signed_with(&log.device, anchor);
            assert_eq!(
                check(&cache, &expr),
                CheckedLink {
                    verdict: LinkVerdict::Flagged,
                    person: None,
                    by_bot: false,
                },
                "signed after the revocation, anchor {anchor:?}"
            );
        }
    }

    /// This executor accepted a person's head at seq 0 and cached it. The owner then revokes
    /// the device at seq 1, which only the store knows. Whoever holds the revoked key keeps
    /// signing links anchored at 0, or with no anchor: the cached head may answer for them
    /// only for [`ADMIT_FRESHNESS`], after which the next admission reads the log again.
    #[tokio::test]
    async fn a_stale_cached_head_does_not_keep_admitting_a_revoked_key() {
        let mut log = TestLog::new(72);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = resolver_on(store.clone());
        let device = format!("did:key:{}", log.device.key());
        let person = Some(did_of(&log.scid()));
        let now = crate::identity::now();
        let judge =
            |expr: &Expression<Link>| check_signed_with(expr, resolver.cache.key_map(), None, NOW);

        let _hold = resolver.prepare_at(&[(device.clone(), Some(0))], now).await;
        assert_eq!(judge(&signed_with(&log.device, Some(0))), valid_for(person));

        // Revoked in the store only; the cached head still lists the key.
        log.revoke_d1();
        *store.events.lock().unwrap() = log.events.clone();

        // Within the window the cached head answers, without another read of the store.
        let reads = store.log_calls.load(Ordering::SeqCst);
        let _hold = resolver
            .prepare_at(&[(device.clone(), Some(0))], now + 5)
            .await;
        assert_eq!(store.log_calls.load(Ordering::SeqCst), reads);

        // Past it, the next link by that key refreshes the log, whatever its anchor.
        let later = now + ADMIT_FRESHNESS + 5;
        for anchor in [Some(0), None] {
            let expr = signed_with(&log.device, anchor);
            let _hold = resolver
                .prepare_at(&[(device.clone(), anchor)], later)
                .await;
            assert_eq!(
                judge(&expr),
                CheckedLink {
                    verdict: LinkVerdict::Flagged,
                    person: None,
                    by_bot: false,
                },
                "stale head, anchor {anchor:?}"
            );
        }
    }

    /// A read of a log that ran without the store confirming its head (`refreshed` is young,
    /// the confirmation is older than `ADMIT_FRESHNESS`) leaves a new link `CantCheck`. The next
    /// `prepare` reads the log again, however young `refreshed` is, once
    /// [`REFRESH_RETRY`] has passed since that read: a signal waits for no more than that.
    #[tokio::test]
    async fn a_read_that_confirmed_no_head_is_repeated_after_a_short_pause() {
        let log = TestLog::new(76);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = resolver_on(store.clone());
        let device = format!("did:key:{}", log.device.key());
        let scid = log.scid();
        let now = super::super::service::now();
        let link = signed_with(&log.device, Some(0));
        let judge = |at: u64| check_signed_with(&link, resolver.cache.key_map(), None, at);

        let _hold = resolver.prepare_at(&[(device.clone(), Some(0))], now).await;
        assert_eq!(judge(now), valid_for(Some(did_of(&scid))), "setup: read");

        // The last read ended without a confirmed head: a failed one counts as read, and
        // the confirmation is older than the window.
        let stale = |read_at: u64| {
            resolver
                .cache
                .key_map()
                .note_confirmed(&scid, now - ADMIT_FRESHNESS - 5);
            resolver.cache.note_refreshed(&scid, read_at);
        };
        stale(now - 1);
        assert_eq!(
            judge(now).verdict,
            LinkVerdict::CantCheck,
            "setup: stale head"
        );
        let reads = store.log_calls.load(Ordering::SeqCst);
        let _hold = resolver.prepare_at(&[(device.clone(), Some(0))], now).await;
        assert_eq!(
            store.log_calls.load(Ordering::SeqCst),
            reads,
            "a read a second ago is not repeated"
        );

        stale(now - REFRESH_RETRY - 1);
        let _hold = resolver.prepare_at(&[(device.clone(), Some(0))], now).await;
        assert!(
            store.log_calls.load(Ordering::SeqCst) > reads,
            "the head is not confirmed and the last read is past the pause: read again"
        );
        assert_eq!(judge(now), valid_for(Some(did_of(&scid))));
    }

    /// `DISCOVERY_PER_BATCH` signers the key index fails on every time stand before one it
    /// knows, in every batch. Each pass trips the breaker on a failing one; the signers not
    /// asked yet go first on the next pass, so the known one is found within a few passes,
    /// not never.
    #[tokio::test]
    async fn discovery_reaches_a_signer_behind_ones_the_index_keeps_failing_on() {
        let log = TestLog::new(75);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let resolver = resolver_on(store.clone());
        let failing: Vec<String> = (0..DISCOVERY_PER_BATCH)
            .map(|_| TestSigner::generate().did)
            .collect();
        store.key_index_down_for.lock().unwrap().extend(
            failing
                .iter()
                .map(|did| multikey_of(did).unwrap().to_string()),
        );
        let device = format!("did:key:{}", log.device.key());
        let signers: Vec<(String, Option<u64>)> = failing
            .iter()
            .cloned()
            .chain([device])
            .map(|did| (did, Some(0)))
            .collect();
        for _ in 0..3 {
            // The breaker's pause is over.
            *resolver.index_down_until.lock().unwrap() = None;
            let _hold = resolver.prepare(&signers).await;
            if matches!(
                resolver.cache.key_map().lookup(&log.device.key()),
                KeyLookup::Listed { .. }
            ) {
                return;
            }
        }
        panic!("the signer the index knows was never discovered");
    }

    /// A signer past the discovery cap stays unknown until a later batch. Its unanchored
    /// link must not count meanwhile: "unknown" is not "no log", and a revoked device's
    /// unanchored link would otherwise be stored `valid` and never looked at again.
    #[tokio::test]
    async fn an_unanchored_link_by_a_signer_past_the_discovery_cap_is_not_counted() {
        let store = Arc::new(FakeStore::new(vec![]));
        let resolver = resolver_on(store);
        let mut signers: Vec<(String, Option<u64>)> = (0..DISCOVERY_PER_BATCH)
            .map(|_| (TestSigner::generate().did, Some(0)))
            .collect();
        let link: Expression<Link> = TestSigner::generate().sign(link());
        signers.push((link.author.clone(), None));
        let _hold = resolver.prepare(&signers).await;
        let judge = || check_signed_with(&link, resolver.cache.key_map(), None, NOW);
        assert_eq!(
            judge().verdict,
            LinkVerdict::CantCheck,
            "not asked about yet"
        );
        // The next batch asks about it: no log, so it counts as before key logs.
        let _hold = resolver.prepare(&signers).await;
        assert_eq!(judge(), valid_for(None));
    }

    /// An agent language without the key index (a third-party language): no store answers through it, so a plain did:key signer is a key no log lists,
    /// as with no store. Its links count with no person, past the discovery cap too; nothing
    /// waits for an answer that cannot come. The same signer while the index is merely down
    /// does wait (`CantCheck`).
    #[tokio::test]
    async fn without_a_key_index_a_did_key_signer_counts_as_one_no_log_lists() {
        let store = Arc::new(FakeStore::new(vec![]));
        store.key_index_not_served.store(true, Ordering::SeqCst);
        let resolver = resolver_on(store.clone());
        let mut signers: Vec<(String, Option<u64>)> = (0..DISCOVERY_PER_BATCH)
            .map(|_| (TestSigner::generate().did, None))
            .collect();
        let past_cap: Expression<Link> = TestSigner::generate().sign(link());
        signers.push((past_cap.author.clone(), None));
        let _hold = resolver.prepare(&signers).await;
        assert_eq!(
            check_signed_with(&past_cap, resolver.cache.key_map(), None, NOW),
            valid_for(None),
            "past the cap, with no index to ask"
        );
        let first: Expression<Link> = TestSigner::generate().sign(link());
        let _hold = resolver.prepare(&[(first.author.clone(), None)]).await;
        assert_eq!(
            check_signed_with(&first, resolver.cache.key_map(), None, NOW),
            valid_for(None),
            "asked: the language does not serve the index"
        );

        // An index that is there but does not answer: the signer waits.
        store.key_index_not_served.store(false, Ordering::SeqCst);
        store.key_index_down.store(true, Ordering::SeqCst);
        let waiting: Expression<Link> = TestSigner::generate().sign(link());
        let _hold = resolver.prepare(&[(waiting.author.clone(), None)]).await;
        assert_eq!(
            check_signed_with(&waiting, resolver.cache.key_map(), None, NOW).verdict,
            LinkVerdict::CantCheck
        );
    }

    /// A "no log" answer older than `NO_LOG_TTL` is no answer: the next prepare asks the key
    /// index again, and when that lookup fails the signer waits. Its unanchored link is
    /// `cantCheck`, never `valid` with no person on the strength of the expired answer.
    #[tokio::test]
    async fn a_failed_lookup_after_an_expired_no_log_answer_leaves_the_link_cant_check() {
        let store = Arc::new(FakeStore::new(vec![]));
        let resolver = resolver_on(store.clone());
        let signer = TestSigner::generate();
        let expr: Expression<Link> = signer.sign(link());
        let map = resolver.cache.key_map();
        map.note_no_log_at(
            &signer.multikey(),
            Instant::now() - super::super::cache::NO_LOG_TTL - Duration::from_secs(1),
        );
        assert!(matches!(map.lookup(&signer.multikey()), KeyLookup::Unknown));

        store.key_index_down.store(true, Ordering::SeqCst);
        let _hold = resolver.prepare(&[(expr.author.clone(), None)]).await;
        assert_eq!(
            store.key_owner_calls.load(Ordering::SeqCst),
            1,
            "asked again"
        );
        assert_eq!(
            check_signed_with(&expr, map, None, NOW).verdict,
            LinkVerdict::CantCheck
        );
    }

    /// A file with more signers than the key map's bound: the logs the later batches load must
    /// not drop those of the earlier ones before the import has judged by them. Once the import
    /// is done, the bound drops them as any other.
    #[tokio::test]
    async fn an_import_keeps_its_signers_logs_past_the_key_map_bound() {
        use super::super::cache::KEY_MAP_BOUND;
        let log = TestLog::new(177);
        let resolver = resolver_on(Arc::new(FakeStore::new(log.events.clone())));
        let expr = signed_with(&log.device, Some(0));
        let signers = resolver
            .read_import_signers(&[(expr.author.clone(), Some(0))])
            .await;
        let map = resolver.cache.key_map();
        // Logs that list no key of this import, a bound's worth and one more.
        let fill = |name: &str| {
            let mut state = log.chain().state().clone();
            state.masters.clear();
            state.keys.clear();
            for i in 0..=KEY_MAP_BOUND {
                let other = TrustedLog {
                    state: state.clone(),
                    trusted: 0,
                };
                map.publish(&format!("{name}{i}"), other);
            }
        };
        fill("during");
        let now = super::super::service::now();
        assert_eq!(
            check_signed_import_with(&expr, map, &signers, None, now).verdict,
            LinkVerdict::Valid,
            "the log and its confirmation are still there"
        );
        drop(signers);
        fill("after");
        assert!(map.log(&log.scid()).is_none(), "nothing holds the log now");
    }

    /// The bound of the key map's pending marks never drops a mark a batch just made. One
    /// prepare with more unknown signers than the bound, the key index down: every signer is
    /// noted pending, the first one before the set fills. Its unanchored link is `cantCheck`,
    /// and so is the link of the signer noted once the set was full: neither is a key no log
    /// lists.
    #[tokio::test]
    async fn a_full_pending_set_keeps_its_marks_and_waits_for_the_rest() {
        use super::super::cache::KEY_MAP_BOUND;
        let store = Arc::new(FakeStore::new(vec![]));
        store.key_index_down.store(true, Ordering::SeqCst);
        let resolver = resolver_on(store.clone());
        let first: Expression<Link> = TestSigner::generate().sign(link());
        let last: Expression<Link> = TestSigner::generate().sign(link());
        let mut signers = vec![(first.author.clone(), None)];
        signers.extend((0..KEY_MAP_BOUND - 1).map(|_| (TestSigner::generate().did, None)));
        signers.push((last.author.clone(), None));
        let _hold = resolver.prepare(&signers).await;
        let map = resolver.cache.key_map();
        assert_eq!(
            check_signed_with(&first, map, None, NOW).verdict,
            LinkVerdict::CantCheck,
            "noted before the set filled"
        );
        assert_eq!(
            check_signed_with(&last, map, None, NOW).verdict,
            LinkVerdict::CantCheck,
            "noted once the set was full"
        );
    }

    /// A batch's prepare leaves a signer unanswered (the key index down) and goes on refreshing
    /// other signers past `PENDING_TTL` before its links are judged. Meanwhile other batches
    /// fill the pending marks, and the prune drops this signer's aged mark. The batch still
    /// judges its unanchored link `cantCheck`: the key it asked about and got no answer for is
    /// held by the batch itself, not by the global mark. Once the batch is done, the hold goes.
    #[tokio::test]
    async fn a_slow_batch_judges_a_signer_whose_pending_mark_was_pruned_as_pending() {
        use super::super::cache::{KEY_MAP_BOUND, PENDING_TTL};
        let store = Arc::new(FakeStore::new(vec![]));
        store.key_index_down.store(true, Ordering::SeqCst);
        let resolver = resolver_on(store);
        let link: Expression<Link> = TestSigner::generate().sign(link());
        let key = multikey_of(&link.author).unwrap().to_string();
        let hold = resolver.prepare(&[(link.author.clone(), None)]).await;
        let map = resolver.cache.key_map();
        assert!(map.has_pending_mark(&key), "the prepare noted the signer");

        // The batch takes longer than `PENDING_TTL`; other batches fill the marks.
        map.note_pending_at(&key, Instant::now() - PENDING_TTL - Duration::from_secs(1));
        for i in 0..KEY_MAP_BOUND {
            map.note_pending(&format!("z6MkOther{i}"));
        }
        assert!(
            !map.has_pending_mark(&key),
            "the prune dropped the aged mark"
        );
        assert!(matches!(map.lookup(&key), KeyLookup::Unknown));

        assert_eq!(
            check_signed_with(&link, map, None, NOW).verdict,
            LinkVerdict::CantCheck,
            "asked about and unanswered: the batch's own hold keeps it pending"
        );
        drop(hold);
        assert!(!map.is_pending(&key), "the batch is done: its hold went");
    }

    /// An unanchored link from a key nobody asked about is `cantCheck` on import, `valid` on
    /// the live path (which prepares first); a key answered "no log" is `valid` on both, and a
    /// bad signature is `invalid` on both.
    #[test]
    fn an_import_waits_on_an_unasked_signer_the_live_path_would_count() {
        let signer = TestSigner::generate();
        let expr: Expression<Link> = signer.sign(link());
        let map = KeyMap::new();
        assert_eq!(
            check_signed_with(&expr, &map, None, NOW).verdict,
            LinkVerdict::Valid,
            "as before"
        );
        let unread = ImportSigners::default();
        assert_eq!(
            check_signed_import_with(&expr, &map, &unread, None, NOW).verdict,
            LinkVerdict::CantCheck
        );
        let read = ImportSigners {
            read_since: Some(NOW),
            no_log: HashSet::from([signer.multikey()]),
            ..Default::default()
        };
        assert_eq!(
            check_signed_import_with(&expr, &map, &read, None, NOW).verdict,
            LinkVerdict::Valid,
            "read for this import, though the map holds no answer any more"
        );
        map.note_no_log(&signer.multikey());
        assert_eq!(
            check_signed_import_with(&expr, &map, &unread, None, NOW).verdict,
            LinkVerdict::Valid,
            "asked, and no log lists it"
        );
        let mut forged = expr.clone();
        forged.data.target = "ad4m://other".into();
        assert_eq!(
            check_signed_import_with(&forged, &KeyMap::new(), &read, None, NOW).verdict,
            LinkVerdict::Invalid(InvalidReason::BadSignature)
        );
    }

    /// The local write path does not wait on an unanswered prepare for the unanchored link one
    /// of this executor's own agents signs now: a local identity's log is pinned in the key map
    /// from start, so a local agent's key the map does not know has no log. An executor that
    /// runs without the agent language gets no answer for its own key, and its own writes
    /// (a class's SHACL among them) must still count. A peer's link by the same key waits.
    #[tokio::test]
    async fn an_own_unanchored_link_counts_while_the_prepare_is_unanswered() {
        let store = Arc::new(FakeStore::new(vec![]));
        store.key_index_down.store(true, Ordering::SeqCst);
        let resolver = resolver_on(store);
        let link: Expression<Link> = TestSigner::generate().sign(link());
        let _hold = resolver.prepare(&[(link.author.clone(), None)]).await;
        let map = resolver.cache.key_map();

        assert_eq!(
            check_signed_with_provenance(&link, map, None, None, NOW, |_| true).verdict,
            LinkVerdict::Valid,
            "this executor's own agent signed it now"
        );
        assert_eq!(
            check_signed_with(&link, map, None, NOW).verdict,
            LinkVerdict::CantCheck,
            "the same link from a peer waits for the answer"
        );
    }
}
