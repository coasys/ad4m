//! Offers and claims: how a holder of the current master key lets a new device
//! put its key into the log.
//!
//! The holder opens an [`Offer`] (a commit of a 32-byte secret `s`, an expiry, an optional bound
//! key) and signs it with the current master key ([`sign_offer`], domain
//! `coasys:offer`). It hands the device an offer string that carries `s` ([`OfferString`]). The
//! device makes a [`Claim`]: its signing key, its X25519 key, the claim secret of `s`
//! ([`claim_secret`]), and a co-signature over [`ClaimBody`] (domain `coasys:claim`). The store
//! sees the claim secret, never `s`. Both sides show the [`match_code`]; the holder checks
//! the store's [`ClaimView`] with [`verify_claim_view`], then appends the `add` that spends the
//! claim (`build::add_claimed`), and the store checks it with [`check_add`] (the claim check of
//! `identity-store/AGENTS.md`).
//!
//! Pure functions: no I/O, no clock (callers pass `now`), no randomness (callers draw `s` and
//! the offer id).

use ad4m_hash_chain::{
    canonical_json, canonical_json_exact, decode_hash, decode_proof_value, encode_hash, sha256,
    Hash, Multikey,
};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use zeroize::Zeroizing;

use crate::domain::{signing_bytes, verify_signed, DomainError, WipedJson};
use crate::event::{Event, KeyLife, Op};
use crate::keys::{is_ed25519_multikey, is_x25519_multikey};
use crate::{KelChain, KeyId, KeyState};

/// An offer takes claims for at most 5 minutes after it is issued.
pub const OFFER_TTL_S: u64 = 300;
/// A claimed offer accepts its `add` until `expires` plus 300 s.
pub const CONFIRM_GRACE_S: u64 = 300;
/// Offers in `open` or `claimed` per identity.
pub const MAX_OPEN_OFFERS: usize = 5;
/// The signing domain of offers.
pub const OFFER_DOMAIN: &str = "coasys:offer";
/// The signing domain of claim co-signatures.
pub const CLAIM_DOMAIN: &str = "coasys:claim";
/// The prefix of the offer commit `sha256("coasys:offer" ‖ claim_secret(s))` (a hash input, not
/// a signature).
pub const OFFER_COMMIT_PREFIX: &str = "coasys:offer";
/// The hash label of the claim secret `sha256("coasys:offer-claim" ‖ s)` (one of
/// [`crate::domain::LABELS`]).
pub const CLAIM_SECRET_LABEL: &str = "coasys:offer-claim";
/// The match code's hash label (one of [`crate::domain::LABELS`]).
pub const MATCH_LABEL: &str = "coasys:match";
/// The prefix of an offer string. Version 2: the claim carries the claim secret and the match
/// code covers `s`. A build that reads version 1 stops at the prefix, before it sends `s`.
pub const OFFER_STRING_PREFIX: &str = "coasys:offer:2:";
/// What every version of an offer string starts with: a string of another version is refused
/// with [`OTHER_OFFER_VERSION`].
const OFFER_STRING_FAMILY: &str = "coasys:offer:";
/// The refusal of an offer string of another version.
pub const OTHER_OFFER_VERSION: &str =
    "this link is from another version of Coasys: update both apps";
/// The prefix of a device string.
pub const DEVICE_STRING_PREFIX: &str = "coasys:device:1:";
/// The page that opens an offer link; the offer string sits only in the fragment.
pub const OFFER_LINK_PAGE: &str = "https://coasys.id/o";
/// The page that opens a device link; the device string sits only in the fragment.
pub const DEVICE_LINK_PAGE: &str = "https://coasys.id/d";
/// Bytes of the offer secret `s`.
pub const SECRET_LEN: usize = 32;
/// Bytes of an offer id.
pub const OFFER_ID_LEN: usize = 16;
/// Bytes of a device string's `r`.
pub const DEVICE_R_LEN: usize = 16;
/// Characters of a claim's or device string's hint.
pub const HINT_MAX_CHARS: usize = 64;
/// Bytes of the JSON an offer string or a device string holds, at most. The largest legitimate
/// one is a device string: its `kind`, two multikeys (48 characters each), `r` (22), `commit` (44), `exp` (16 digits), a
/// 64-character hint (at most 384 bytes as JSON, every character escaped as `\u00XX`) and the
/// field names come to under 680 bytes, which leaves over 1350 bytes for the store's URL.
pub const ENVELOPE_JSON_MAX: usize = 2048;

// Base58 decoding costs time quadratic in the text length, so every decoder refuses text longer
// than the longest encoding of its byte length before decoding. n bytes take at most
// ceil(n * log58(256)) = ceil(n * 1.3657) base58 characters.
/// The longest base58 text of the 32-byte secret `s`: ceil(43.70) = 44.
const SECRET_TEXT_MAX: usize = 44;
/// The longest base58 text of a 16-byte offer id or device string `r`: ceil(21.85) = 22.
const ID_TEXT_MAX: usize = 22;
/// The longest base58 body of an offer or device string (after its prefix), from
/// [`ENVELOPE_JSON_MAX`] bytes: ceil(2048 * 1.3657) = 2797. JSON starts with `{` (0x7b), so
/// 2049 bytes of it take at least 2798 characters: the text bound is the byte bound.
const ENVELOPE_TEXT_MAX: usize = 2797;

/// What the offer adds: a device (an app), a node (an executor), a bot or a sign-in key.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum OfferKind {
    Device,
    Node,
    Bot,
    /// A web page's key that only proves the person is here: the key it adds carries the
    /// sign-in mark. Serialised `"sign-in"`.
    #[serde(rename = "sign-in")]
    SignIn,
}

/// An offer, as the holder signs it.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Offer {
    pub scid: String,
    /// 16 random bytes, base58btc.
    pub offer_id: String,
    pub kind: OfferKind,
    /// `multihash_b58(sha256("coasys:offer" ‖ claim_secret(s)))` ([`offer_commit`]).
    pub commit: Hash,
    /// Unix seconds, at most issue time + [`OFFER_TTL_S`].
    pub expires: u64,
    /// A bound offer: only this signing key may claim.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub device_key: Option<Multikey>,
}

/// The log position of the master key that signed an offer.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct SignedBy {
    /// A master key id, `m<n>`.
    pub key_id: KeyId,
    pub kel_seq: u64,
    pub kel_hash: Hash,
}

/// `coasys:offer` over `{offer, by}`, by the current master key.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct SignedOffer {
    pub offer: Offer,
    pub by: SignedBy,
    /// `z` + base58btc of the 64-byte signature.
    pub sig: String,
}

/// A new device's claim on an offer.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Claim {
    pub offer_id: String,
    /// The claim secret of the offer string's `s` ([`claim_secret`]): 32 bytes, base58btc. The
    /// store checks it against `commit` and never stores it. It never sees `s` itself, which the
    /// match code of an offer string covers ([`MatchPath::Offer`]).
    pub s: String,
    /// Ed25519, made on the device.
    pub device_key: Multikey,
    /// X25519 of the device key.
    pub enc_key: Multikey,
    /// True only for an app that may keep the master key.
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub can_keep_master: bool,
    /// "Pixel 8", at most 64 characters; private, never enters the log.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub hint: Option<String>,
    /// The device key over `signing_bytes("coasys:claim", ClaimBody)`.
    pub co_sig: String,
    /// On the device-string path: the step of the device's [`CodeChain`] for this offer, base58btc.
    /// Outside the co-signature: the device string's `commit` binds it ([`check_reveal`]).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reveal: Option<String>,
}

/// What the claim's co-signature covers. `enc_key` and `can_keep_master` are in it, so a store
/// cannot swap the key a master key is later sealed to, nor make a server's claim look like an app's.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct ClaimBody<'a> {
    pub scid: &'a str,
    pub offer_id: &'a str,
    pub device_key: &'a str,
    pub enc_key: &'a str,
    pub can_keep_master: bool,
}

/// What the holder sees of a claim; `s` is gone.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct ClaimView {
    pub device_key: Multikey,
    pub enc_key: Multikey,
    pub can_keep_master: bool,
    #[serde(default)]
    pub hint: Option<String>,
    pub co_sig: String,
    pub claimed_at: u64,
    /// [`Claim::reveal`].
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reveal: Option<String>,
}

/// The state of an offer. Only `Open` and `Claimed` are live.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "state", rename_all = "kebab-case")]
pub enum OfferState {
    Open,
    Claimed { claim: ClaimView },
    Spent { seq: u64 },
    Expired,
    Cancelled,
    Contested,
    Superseded,
}

impl OfferState {
    /// The wire name (`"open"`, `"claimed"`, …).
    pub fn name(&self) -> &'static str {
        match self {
            OfferState::Open => "open",
            OfferState::Claimed { .. } => "claimed",
            OfferState::Spent { .. } => "spent",
            OfferState::Expired => "expired",
            OfferState::Cancelled => "cancelled",
            OfferState::Contested => "contested",
            OfferState::Superseded => "superseded",
        }
    }

    /// True for `Open` and `Claimed`.
    pub fn is_live(&self) -> bool {
        matches!(self, OfferState::Open | OfferState::Claimed { .. })
    }
}

/// Why an offer, a claim, an offer string or an `add` that spends a claim is refused.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum LinkError {
    #[error("malformed: {0}")]
    Malformed(String),
    #[error("the offer names another identity")]
    WrongScid,
    #[error("the signer is not the current master key")]
    Signer,
    #[error("the log moved past the position the offer names")]
    Moved,
    #[error("the signature does not verify")]
    Signature,
    #[error("the offer has expired")]
    Expired,
    #[error("the offer expires more than {OFFER_TTL_S} s ahead")]
    TooLong,
    #[error("the secret does not match the offer's commit")]
    Secret,
    #[error("the offer is bound to another key")]
    Bound,
    #[error("the claim's co-signature does not verify")]
    CoSig,
    #[error("the claim does not open the commitment of the scanned device string")]
    Reveal,
    #[error("the claim asks to keep the master key, which a sign-in key may not")]
    KeepMaster,
    #[error("the add does not spend the claim: {0}")]
    Claim(&'static str),
    #[error("{0}")]
    Domain(#[from] DomainError),
}

impl LinkError {
    /// A short name for error bodies.
    pub fn name(&self) -> &'static str {
        match self {
            LinkError::Malformed(_) => "malformed",
            LinkError::WrongScid => "wrong-chain",
            LinkError::Signer => "signer",
            LinkError::Moved => "moved",
            LinkError::Signature => "signature",
            LinkError::Expired => "expired",
            LinkError::TooLong => "expires",
            LinkError::Secret => "secret",
            LinkError::Bound => "bound",
            LinkError::CoSig => "cosig",
            LinkError::Reveal => "reveal",
            LinkError::KeepMaster => "keep-master",
            LinkError::Claim(_) => "claim",
            LinkError::Domain(_) => "domain",
        }
    }
}

fn malformed(what: impl Into<String>) -> LinkError {
    LinkError::Malformed(what.into())
}

fn b58_exact(text: &str, len: usize, text_max: usize) -> Option<Vec<u8>> {
    if text.len() > text_max {
        return None;
    }
    bs58::decode(text)
        .into_vec()
        .ok()
        .filter(|bytes| bytes.len() == len)
}

/// The secret `s` from its base58btc text, if it is 32 bytes. Decoded straight into a buffer
/// that is wiped when dropped: the same text form carries a master key in the inbox.
pub fn decode_secret(s: &str) -> Option<Zeroizing<[u8; SECRET_LEN]>> {
    if s.len() > SECRET_TEXT_MAX {
        return None;
    }
    let mut secret = Zeroizing::new([0u8; SECRET_LEN]);
    // `onto` a slice refuses a longer value; a shorter one gives a smaller count.
    let len = bs58::decode(s).onto(&mut secret[..]).ok()?;
    (len == SECRET_LEN).then_some(secret)
}

/// The offer commit of the offer string's secret `s`:
/// `multihash_b58(sha256("coasys:offer" ‖ claim_secret(s)))`.
pub fn offer_commit(s: &[u8; SECRET_LEN]) -> Hash {
    claim_commit(&claim_secret_bytes(s))
}

/// The commit of a claim secret, the value a claim carries.
fn claim_commit(claimed: &[u8; SECRET_LEN]) -> Hash {
    let mut input = Zeroizing::new(OFFER_COMMIT_PREFIX.as_bytes().to_vec());
    input.extend_from_slice(claimed);
    encode_hash(&sha256(&input))
}

fn claim_secret_bytes(s: &[u8; SECRET_LEN]) -> Zeroizing<[u8; SECRET_LEN]> {
    let mut input = Zeroizing::new(CLAIM_SECRET_LABEL.as_bytes().to_vec());
    input.extend_from_slice(s);
    Zeroizing::new(sha256(&input))
}

/// What a claim carries in place of the offer string's secret `s`:
/// `base58btc(sha256("coasys:offer-claim" ‖ s))`. It proves the claimant read the offer string,
/// and `s` does not follow from it, so the store, which sees the claim, cannot compute the match
/// code of an offer string ([`MatchPath::Offer`]).
pub fn claim_secret(s: &[u8; SECRET_LEN]) -> String {
    bs58::encode(&claim_secret_bytes(s)[..]).into_string()
}

/// The bytes the master key signs for an offer: `signing_bytes("coasys:offer", {offer, by})`.
pub fn offer_signing_bytes(offer: &Offer, by: &SignedBy) -> Result<Vec<u8>, LinkError> {
    Ok(signing_bytes(
        OFFER_DOMAIN,
        &json!({ "offer": offer, "by": by }),
    )?)
}

/// The claim body of `claim` for the identity `scid`.
pub fn claim_body<'a>(scid: &'a str, claim: &'a Claim) -> ClaimBody<'a> {
    ClaimBody {
        scid,
        offer_id: &claim.offer_id,
        device_key: &claim.device_key,
        enc_key: &claim.enc_key,
        can_keep_master: claim.can_keep_master,
    }
}

/// What the holder sees of `claim`, stored at `claimed_at`.
pub fn claim_view(claim: &Claim, claimed_at: u64) -> ClaimView {
    ClaimView {
        device_key: claim.device_key.clone(),
        enc_key: claim.enc_key.clone(),
        can_keep_master: claim.can_keep_master,
        hint: claim.hint.clone(),
        co_sig: claim.co_sig.clone(),
        claimed_at,
        reveal: claim.reveal.clone(),
    }
}

/// The shape of an offer: ids and keys well formed.
pub fn check_offer_shape(offer: &Offer) -> Result<(), LinkError> {
    if b58_exact(&offer.offer_id, OFFER_ID_LEN, ID_TEXT_MAX).is_none() {
        return Err(malformed("offerId is 16 bytes of base58btc"));
    }
    if decode_hash(&offer.commit).is_err() {
        return Err(malformed("commit is a sha2-256 multihash"));
    }
    if offer.expires > ad4m_hash_chain::MAX_SAFE_INTEGER {
        return Err(malformed("expires is not a safe integer"));
    }
    if let Some(key) = &offer.device_key {
        if !is_ed25519_multikey(key) {
            return Err(malformed("deviceKey is an Ed25519 multikey"));
        }
    }
    Ok(())
}

/// Signs `offer` at the position `by` with the current master key.
#[cfg(feature = "build")]
pub fn sign_offer(
    offer: Offer,
    by: SignedBy,
    master: &dyn crate::build::Signer,
) -> Result<SignedOffer, LinkError> {
    let bytes = offer_signing_bytes(&offer, &by)?;
    let sig = ad4m_hash_chain::encode_proof_value(&master.sign(&bytes));
    Ok(SignedOffer { offer, by, sig })
}

/// Checks a signed offer against the log: same identity, signed by the current master key at the
/// head, signature valid, `now < expires <= now + OFFER_TTL_S`, and a well-formed shape.
/// A position the log holds below the head gives [`LinkError::Moved`] (the store's `409`).
pub fn verify_offer(o: &SignedOffer, chain: &KelChain, now: u64) -> Result<(), LinkError> {
    verify_offer_signer(o, chain)?;
    if o.by.kel_seq != chain.head().seq {
        return Err(LinkError::Moved);
    }
    if o.offer.expires <= now {
        return Err(LinkError::Expired);
    }
    if o.offer.expires > now.saturating_add(OFFER_TTL_S) {
        return Err(LinkError::TooLong);
    }
    Ok(())
}

/// [`verify_offer`] without the time and the head: a well-formed offer of this identity that the
/// log's current master key signed as it stands, at a position the log holds. An offer the store
/// took before another event joined the log still passes, as it does the store's [`check_add`].
pub fn verify_offer_signer(o: &SignedOffer, chain: &KelChain) -> Result<(), LinkError> {
    check_offer_shape(&o.offer)?;
    if &o.offer.scid != chain.id() {
        return Err(LinkError::WrongScid);
    }
    let master = chain.state().current_master().ok_or(LinkError::Signer)?;
    let known = chain.hash_at(o.by.kel_seq) == Some(&o.by.kel_hash);
    if o.by.key_id != master.id || !known || o.by.kel_seq < master.added {
        return Err(LinkError::Signer);
    }
    let sig = decode_proof_value(&o.sig).ok_or(LinkError::Signature)?;
    let value = json!({ "offer": o.offer, "by": o.by });
    if !verify_signed(OFFER_DOMAIN, &value, &master.sign, &sig) {
        return Err(LinkError::Signature);
    }
    Ok(())
}

/// The claim a device makes with its signing key `device` and its X25519 key `enc`.
#[cfg(feature = "build")]
pub fn make_claim(
    scid: &str,
    offer_id: &str,
    s: [u8; SECRET_LEN],
    device: &dyn crate::build::Signer,
    enc: Multikey,
    can_keep_master: bool,
    hint: Option<String>,
) -> Result<Claim, LinkError> {
    let mut claim = Claim {
        offer_id: offer_id.to_string(),
        s: claim_secret(&s),
        device_key: device.key(),
        enc_key: enc,
        can_keep_master,
        hint,
        co_sig: String::new(),
        reveal: None,
    };
    let bytes = signing_bytes(CLAIM_DOMAIN, &claim_body(scid, &claim))?;
    claim.co_sig = ad4m_hash_chain::encode_proof_value(&device.sign(&bytes));
    Ok(claim)
}

/// Checks a claim's shape and its co-signature. It does not check `s` against an offer
/// ([`check_secret`]) nor a bound key.
pub fn verify_claim(scid: &str, c: &Claim) -> Result<(), LinkError> {
    if decode_secret(&c.s).is_none() {
        return Err(malformed("s is 32 bytes of base58btc"));
    }
    if b58_exact(&c.offer_id, OFFER_ID_LEN, ID_TEXT_MAX).is_none() {
        return Err(malformed("offerId is 16 bytes of base58btc"));
    }
    if !is_ed25519_multikey(&c.device_key) {
        return Err(malformed("deviceKey is an Ed25519 multikey"));
    }
    if !is_x25519_multikey(&c.enc_key) {
        return Err(malformed("encKey is an X25519 multikey"));
    }
    if c.hint
        .as_ref()
        .is_some_and(|h| h.chars().count() > HINT_MAX_CHARS)
    {
        return Err(malformed("hint is at most 64 characters"));
    }
    if c.reveal
        .as_ref()
        .is_some_and(|r| decode_secret(r).is_none())
    {
        return Err(malformed("reveal is 32 bytes of base58btc"));
    }
    let sig = decode_proof_value(&c.co_sig).ok_or(LinkError::CoSig)?;
    if !verify_signed(CLAIM_DOMAIN, &claim_body(scid, c), &c.device_key, &sig) {
        return Err(LinkError::CoSig);
    }
    Ok(())
}

/// The holder's check of a [`ClaimView`] the store answered for `offer`: the keys are well
/// formed, the hint is short, and the co-signature by `device_key` covers `scid`, `offer_id`,
/// `device_key`, `enc_key` and `can_keep_master`, and a sign-in claim does not ask for the
/// master key ([`check_keep_master`]). Of the view the match code covers `device_key` only, so
/// without this check a store could answer a view with another `enc_key` (where the device's
/// messages, and later the master key, are sealed to) or another `can_keep_master`, and the
/// master would sign it into the log. The co-signature cannot stop a store that swaps the whole
/// key (its own `device_key` and `enc_key` and a fresh co-signature): for a bound offer the
/// view must name the offer's `device_key` (`Bound`), and for an unbound one the match code,
/// which covers a value the store never sees ([`MatchPath`]), shows the swap. A holder calls it
/// before `build::add_claimed`. Needs no `s`.
pub fn verify_claim_view(offer: &Offer, view: &ClaimView) -> Result<(), LinkError> {
    if offer
        .device_key
        .as_ref()
        .is_some_and(|k| k != &view.device_key)
    {
        return Err(LinkError::Bound);
    }
    if !is_ed25519_multikey(&view.device_key) {
        return Err(malformed("deviceKey is an Ed25519 multikey"));
    }
    if !is_x25519_multikey(&view.enc_key) {
        return Err(malformed("encKey is an X25519 multikey"));
    }
    if view
        .hint
        .as_ref()
        .is_some_and(|h| h.chars().count() > HINT_MAX_CHARS)
    {
        return Err(malformed("hint is at most 64 characters"));
    }
    let body = ClaimBody {
        scid: &offer.scid,
        offer_id: &offer.offer_id,
        device_key: &view.device_key,
        enc_key: &view.enc_key,
        can_keep_master: view.can_keep_master,
    };
    let sig = decode_proof_value(&view.co_sig).ok_or(LinkError::CoSig)?;
    if !verify_signed(CLAIM_DOMAIN, &body, &view.device_key, &sig) {
        return Err(LinkError::CoSig);
    }
    check_keep_master(offer.kind, view.can_keep_master)
}

/// The kinds of key that may ever hold the master key: a standing key only. Every rule on who
/// keeps it, or is sent it, asks here ([`may_keep_master`], [`check_keep_master`],
/// `record::own_fact`, the store's joined inbox). To let a person opt in for a sign-in key one day,
/// change this rule: the formats already carry what it needs (the key's mark in the log, and
/// `canKeepMaster` under the claim's co-signature).
pub fn life_may_keep_master(life: KeyLife) -> bool {
    match life {
        KeyLife::Standing => true,
        KeyLife::Bot | KeyLife::SignIn => false,
    }
}

/// Refuses a claim that says `canKeepMaster` on a sign-in offer while
/// [`life_may_keep_master`] refuses sign-in keys. The holder checks it before it signs and the store
/// before it takes the `add`, so the log holds no such claim for a later rule to honour. A bot's
/// claim may say it (the claiming executor does not know the offer's kind); its key gets nothing.
pub fn check_keep_master(kind: OfferKind, can_keep_master: bool) -> Result<(), LinkError> {
    if can_keep_master && kind == OfferKind::SignIn && !life_may_keep_master(KeyLife::SignIn) {
        return Err(LinkError::KeepMaster);
    }
    Ok(())
}

/// Whether the log `events` (the identity's log from #0) lets device key `key_id` keep the
/// master key: a standing key of the `incept` (a device that made the identity), or a key of a
/// kind that may ([`life_may_keep_master`]) whose `add` carries the device's co-signature over a claim that said
/// `canKeepMaster: true` (the co-signature covers the flag, so the log proves it). A key the log
/// does not list is not let. Whether the key is still valid is the caller's check.
///
/// The private record's device kind never enters this: any linked device can write the record.
pub fn may_keep_master(events: &[Event], key_id: &str) -> bool {
    events.iter().any(|event| match &event.op {
        Op::Incept { add, .. } => add
            .iter()
            .any(|k| k.id == key_id && life_may_keep_master(k.life)),
        Op::Add { add, offer, co_sig } => add.iter().any(|k| {
            k.id == key_id
                && life_may_keep_master(k.life)
                && claimed_can_keep_master(&event.scid, offer, &k.sign, &k.enc, co_sig)
        }),
        _ => false,
    })
}

/// Whether `co_sig` is device key `sign`'s signature over its claim on `offer_id` of `scid`,
/// with `enc`, that said `canKeepMaster: true`.
fn claimed_can_keep_master(
    scid: &str,
    offer_id: &str,
    sign: &str,
    enc: &str,
    co_sig: &str,
) -> bool {
    let Some(sig) = decode_proof_value(co_sig) else {
        return false;
    };
    let body = ClaimBody {
        scid,
        offer_id,
        device_key: sign,
        enc_key: enc,
        can_keep_master: true,
    };
    verify_signed(CLAIM_DOMAIN, &body, sign, &sig)
}

/// True when the claim's secret ([`claim_secret`]) hashes to the offer's commit.
pub fn check_secret(offer: &Offer, c: &Claim) -> bool {
    decode_secret(&c.s).is_some_and(|claimed| claim_commit(&claimed) == offer.commit)
}

/// Whether `string` is `offer`'s offer string: it names the offer's identity and id, and its `s`
/// leads to the offer's commit. A holder checks the string it kept before its match code covers
/// `s`, and a device checks a ticket's string before it claims.
pub fn check_offer_string(offer: &Offer, string: &OfferString) -> Result<(), LinkError> {
    if offer.scid != string.scid || offer.offer_id != string.offer_id {
        return Err(malformed("the offer string is not this offer's"));
    }
    let s = decode_secret(&string.s).ok_or(LinkError::Secret)?;
    if offer_commit(&s) != offer.commit {
        return Err(LinkError::Secret);
    }
    Ok(())
}

/// Offers one device string can be claimed on: the steps of a [`CodeChain`].
pub const CODE_STEPS: usize = 16;
/// The hash label of a [`CodeChain`] step (one of [`crate::domain::LABELS`]).
pub const CODE_STEP_LABEL: &str = "coasys:code-step";

/// What a device keeps back so that nobody can search for a match code. The device string
/// carries [`CodeChain::commit`]; the claim on an offer carries the next step
/// ([`CodeChain::reveal_for`]), and the code covers it. So:
///
/// - whoever sends the device an offer fixes that offer before it knows the step, and cannot try
///   offers until the code is the one it wants;
/// - whoever shows a device string of its own fixes its steps before the holder draws the offer.
///
/// Each offer opens another step (a hash chain read from its end), so a step that is out says
/// nothing of the next one. After [`CODE_STEPS`] offers the device shows a new string.
pub struct CodeChain {
    seed: Zeroizing<[u8; SECRET_LEN]>,
    offers: Vec<String>,
}

fn code_step(value: &[u8; SECRET_LEN]) -> [u8; SECRET_LEN] {
    let mut input = Zeroizing::new(CODE_STEP_LABEL.as_bytes().to_vec());
    input.extend_from_slice(value);
    sha256(&input)
}

impl CodeChain {
    /// The chain of `seed`, 32 fresh random bytes for each device string.
    pub fn new(seed: [u8; SECRET_LEN]) -> CodeChain {
        CodeChain {
            seed: Zeroizing::new(seed),
            offers: Vec::new(),
        }
    }

    fn after(&self, steps: usize) -> String {
        let mut value = self.seed.clone();
        for _ in 0..steps {
            *value = code_step(&value);
        }
        bs58::encode(&value[..]).into_string()
    }

    /// The device string's `commit`.
    pub fn commit(&self) -> String {
        self.after(CODE_STEPS)
    }

    /// The step for the claim on `offer_id`: the same one each time for one offer, the next one
    /// for another. `None` once every step is used.
    pub fn reveal_for(&mut self, offer_id: &str) -> Option<String> {
        let at = match self.offers.iter().position(|id| id == offer_id) {
            Some(at) => at,
            None if self.offers.len() < CODE_STEPS => {
                self.offers.push(offer_id.to_string());
                self.offers.len() - 1
            }
            None => return None,
        };
        Some(self.after(CODE_STEPS - 1 - at))
    }
}

/// The holder's check of a claim on an offer it opened for a scanned device string: `reveal` is
/// a step of the chain that the string's `commit` ends. Without it the code proves nothing.
pub fn check_reveal(commit: &str, reveal: Option<&str>) -> Result<(), LinkError> {
    let mut value = reveal.and_then(decode_secret).ok_or(LinkError::Reveal)?;
    let commit = decode_secret(commit).ok_or(LinkError::Reveal)?;
    for _ in 0..CODE_STEPS {
        *value = code_step(&value);
        if value == commit {
            return Ok(());
        }
    }
    Err(LinkError::Reveal)
}

/// What the match code covers beside the claim on the device-string path ([`MatchPath::Scanned`]).
#[derive(Clone, Copy)]
pub struct Scanned<'a> {
    /// The device string's `kind`: the holder takes it from the string it scanned, the device
    /// from what it is.
    pub kind: ShownBy,
    /// The device string's `r`, which the store never sees.
    pub r: &'a str,
    /// The claim's `reveal`, checked against the string's `commit` ([`check_reveal`]).
    pub reveal: &'a str,
}

/// The path a link took, and what its match code covers for it beside the identity, the offer and
/// the claimed key: on a link, a value the store never sees, so that it cannot compute the code of
/// a key it would answer in place of the claimed one.
#[derive(Clone, Copy)]
pub enum MatchPath<'a> {
    /// The device took the holder's offer string (a scanned QR code, a link to a bot, a host's
    /// `host.join`): the string's `s`, base58btc. The claim carries its [`claim_secret`] only.
    Offer { s: &'a str },
    /// The holder scanned the device's string.
    Scanned(Scanned<'a>),
    /// No link: a device request ([`crate::requests`]), whose `offerId` is the request's id. The
    /// asking key is in the key log and signed the request, so the store has no key to swap in;
    /// the code only shows that both screens hold the same request.
    Request,
}

/// The bytes the match code hashes: `JCS({scid, offerId, deviceKey, domain: "coasys:match"})`,
/// with `s` added on the offer-string path and `kind`, `r` and `reveal` on the device-string path
/// (nothing added for a [`MatchPath::Request`]).
///
/// On the offer-string path the offer is bound to no key, so a store could answer the holder a
/// key of its own; `s`, which it never sees (the claim carries [`claim_secret`]), keeps it from
/// searching for a key whose code is the one the device shows. On the device-string path `kind`
/// keeps the two sides from agreeing on a code when the string's kind was changed on its way.
/// There the sender of a ticket picks `scid` and `offerId` after it has seen the device key: `r`,
/// from the QR code, keeps the store from computing the code, and `reveal`, unknown until the
/// device claims, keeps one who read the QR code from searching for an offer with a chosen code
/// ([`CodeChain`]).
///
/// The JSON copy and the bytes are wiped when they drop: on the offer-string path they hold `s`.
pub fn match_input(
    scid: &str,
    offer_id: &str,
    device_key: &str,
    path: MatchPath,
) -> Zeroizing<Vec<u8>> {
    let mut value = WipedJson(json!({
        "scid": scid,
        "offerId": offer_id,
        "deviceKey": device_key,
        "domain": MATCH_LABEL,
    }));
    match path {
        MatchPath::Offer { s } => value.0["s"] = json!(s),
        MatchPath::Scanned(scanned) => {
            value.0["kind"] = json!(scanned.kind);
            value.0["r"] = json!(scanned.r);
            value.0["reveal"] = json!(scanned.reveal);
        }
        MatchPath::Request => {}
    }
    Zeroizing::new(
        canonical_json_exact(&value.0)
            .expect("an object of strings has a canonical form")
            .into_bytes(),
    )
}

/// The match code both devices show: the first 6 characters of base32 (RFC 4648, no padding) of
/// `sha256(match_input)`, as two groups of three (`"R7K Q2M"`, 30 bits).
pub fn match_code(scid: &str, offer_id: &str, device_key: &str, path: MatchPath) -> String {
    let digest = sha256(&match_input(scid, offer_id, device_key, path));
    let code = base32(&digest[..4]);
    format!("{} {}", &code[0..3], &code[3..6])
}

const BASE32: &[u8; 32] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZ234567";

/// RFC 4648 base32 without padding.
fn base32(bytes: &[u8]) -> String {
    let mut out = String::new();
    let mut buffer: u32 = 0;
    let mut bits = 0;
    for byte in bytes {
        buffer = (buffer << 8) | u32::from(*byte);
        bits += 8;
        while bits >= 5 {
            bits -= 5;
            out.push(BASE32[((buffer >> bits) & 31) as usize] as char);
        }
    }
    if bits > 0 {
        out.push(BASE32[((buffer << (5 - bits)) & 31) as usize] as char);
    }
    out
}

/// Conditions 2–5 of the claim check (`identity-store/AGENTS.md`) for `event`, an `add`
/// appended on `before` that names `offer`, whose stored claim is `claim`. The store checks
/// condition 1 (a `Claimed` offer of the same SCID) when it reads the offer, and condition 6
/// (spend the claim, close the offer) when it commits.
pub fn check_add(
    offer: &SignedOffer,
    claim: &ClaimView,
    before: &KeyState,
    event: &Event,
    now: u64,
) -> Result<(), LinkError> {
    let Op::Add {
        add,
        offer: named,
        co_sig,
    } = &event.op
    else {
        return Err(LinkError::Claim("not an add"));
    };
    if event.scid != offer.offer.scid || named != &offer.offer.offer_id {
        return Err(LinkError::Claim("the add names another offer"));
    }
    let master = before
        .current_master()
        .ok_or(LinkError::Claim("the log has ended"))?;
    if offer.by.key_id != master.id {
        return Err(LinkError::Claim(
            "the offer's signer is no longer the master key",
        ));
    }
    if now >= offer.offer.expires.saturating_add(CONFIRM_GRACE_S) {
        return Err(LinkError::Claim("the offer's confirm time has passed"));
    }
    let [key] = add.as_slice() else {
        return Err(LinkError::Claim("an add lists one key"));
    };
    if key.sign != claim.device_key || key.enc != claim.enc_key || co_sig != &claim.co_sig {
        return Err(LinkError::Claim("the key is not the claimed key"));
    }
    check_keep_master(offer.offer.kind, claim.can_keep_master)?;
    match (offer.offer.kind, key.life) {
        (OfferKind::Bot, KeyLife::Bot)
        | (OfferKind::SignIn, KeyLife::SignIn)
        | (OfferKind::Device | OfferKind::Node, KeyLife::Standing) => Ok(()),
        (OfferKind::Bot, _) => Err(LinkError::Claim("a bot offer adds a bot key")),
        (OfferKind::SignIn, _) => Err(LinkError::Claim("a sign-in offer adds a sign-in key")),
        (_, KeyLife::Bot) => Err(LinkError::Claim("only a bot offer adds a bot key")),
        (_, _) => Err(LinkError::Claim("only a sign-in offer adds a sign-in key")),
    }
}

fn encode_string(prefix: &str, value: &Value) -> String {
    let text = canonical_json(value).expect("strings and safe integers have a canonical form");
    format!("{prefix}{}", bs58::encode(text.as_bytes()).into_string())
}

fn decode_string(prefix: &str, text: &str) -> Result<Value, LinkError> {
    let body = text
        .strip_prefix(prefix)
        .ok_or_else(|| malformed(format!("the string does not start with {prefix}")))?;
    if body.len() > ENVELOPE_TEXT_MAX {
        return Err(malformed(format!(
            "the string holds more than {ENVELOPE_JSON_MAX} bytes"
        )));
    }
    let bytes = bs58::decode(body)
        .into_vec()
        .map_err(|_| malformed("the string is not base58btc"))?;
    let value: Value =
        serde_json::from_slice(&bytes).map_err(|_| malformed("the string holds no JSON"))?;
    let canonical = canonical_json(&value).map_err(|e| malformed(e.to_string()))?;
    if canonical.as_bytes() != bytes.as_slice() {
        return Err(malformed("the string's JSON is not canonical"));
    }
    Ok(value)
}

/// What an offer string carries: the store, the identity, the offer and its secret. It carries
/// no `kind` and no `expires`, so the link stays short; the claim's answer gives both.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct OfferString {
    /// The store's base URL.
    pub store: String,
    pub scid: String,
    pub offer_id: String,
    /// 32 bytes, base58btc.
    pub s: String,
}

impl OfferString {
    /// `coasys:offer:2:<base58btc(JCS({store, scid, offerId, s}))>`.
    pub fn encode(&self) -> String {
        encode_string(
            OFFER_STRING_PREFIX,
            &serde_json::to_value(self).expect("plain strings serialise"),
        )
    }

    /// The offer link: the offer string only in the fragment of `https://coasys.id/o`.
    pub fn link(&self) -> String {
        format!("{OFFER_LINK_PAGE}#{}", self.encode())
    }

    /// Parses an offer string. Refuses any other prefix (an offer string of another version with
    /// [`OTHER_OFFER_VERSION`]), any extra field, a short code, a secret that is not 32 bytes and
    /// an offer id that is not 16 bytes.
    pub fn parse(text: &str) -> Result<OfferString, LinkError> {
        if !text.starts_with(OFFER_STRING_PREFIX) && text.starts_with(OFFER_STRING_FAMILY) {
            return Err(malformed(OTHER_OFFER_VERSION));
        }
        let value = decode_string(OFFER_STRING_PREFIX, text)?;
        let parsed: OfferString =
            serde_json::from_value(value).map_err(|e| malformed(e.to_string()))?;
        if decode_secret(&parsed.s).is_none() {
            return Err(malformed("s is 32 bytes of base58btc"));
        }
        if b58_exact(&parsed.offer_id, OFFER_ID_LEN, ID_TEXT_MAX).is_none() {
            return Err(malformed("offerId is 16 bytes of base58btc"));
        }
        if decode_hash(&parsed.scid).is_err() {
            return Err(malformed("scid is a sha2-256 multihash"));
        }
        if parsed.store.is_empty() {
            return Err(malformed("store is the store's base URL"));
        }
        Ok(parsed)
    }

    /// Parses what a person pastes: an offer string, or an offer link that holds the string in
    /// its fragment. A link with a query, or with the string anywhere but the fragment, is refused.
    pub fn parse_link(text: &str) -> Result<OfferString, LinkError> {
        let text = text.trim();
        if text.starts_with(OFFER_STRING_FAMILY) {
            return OfferString::parse(text);
        }
        let (page, fragment) = text
            .split_once('#')
            .ok_or_else(|| malformed("an offer link holds the offer string in its fragment"))?;
        if page.contains('?') {
            return Err(malformed("an offer link has no query"));
        }
        if page.contains(OFFER_STRING_FAMILY) {
            return Err(malformed("the offer string sits only in the fragment"));
        }
        OfferString::parse(fragment)
    }
}

/// What shows a device string. It says so itself, inside the string, and the match code covers it.
///
/// It is the showing side's own word. It stops a mix-up and a change on the way: a string whose
/// kind another party changed gives another code on each screen. It cannot stop a hostile page
/// that says `device`. Against that stands the person alone, so a holder names a `device` for what
/// it is (an app that acts as the person) and asks before it adds one.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum ShownBy {
    /// The app on a computer or a phone, or an executor: it gets a standing key.
    Device,
    /// A web page: it gets a key with the sign-in mark. Serialised `"sign-in"`.
    #[serde(rename = "sign-in")]
    SignIn,
}

impl ShownBy {
    /// The kind of offer the holder opens for the string.
    pub fn offer_kind(self) -> OfferKind {
        match self {
            ShownBy::Device => OfferKind::Device,
            ShownBy::SignIn => OfferKind::SignIn,
        }
    }

    /// Whether an offer of `kind` is for what shows the string: a sign-in offer for a sign-in
    /// string, and no other.
    pub fn takes(self, kind: OfferKind) -> bool {
        (self == ShownBy::SignIn) == (kind == OfferKind::SignIn)
    }
}

/// What a device string carries: what shows it, the device's public keys, a fresh `r` and `commit`, its expiry, a hint and
/// the store. No secret.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DeviceString {
    pub kind: ShownBy,
    pub sign: Multikey,
    pub enc: Multikey,
    /// 16 bytes, base58btc.
    pub r: String,
    /// The end of the device's [`CodeChain`]: 32 bytes, base58btc.
    pub commit: String,
    /// Unix seconds; 5 minutes after the string shows.
    pub exp: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub hint: Option<String>,
    pub store: String,
}

impl DeviceString {
    /// `coasys:device:1:<base58btc(JCS({kind, sign, enc, r, commit, exp, hint, store}))>`.
    pub fn encode(&self) -> String {
        encode_string(
            DEVICE_STRING_PREFIX,
            &serde_json::to_value(self).expect("strings and an integer serialise"),
        )
    }

    /// The device link: the device string only in the fragment of `https://coasys.id/d`. A phone's
    /// camera opens it in the browser, where the bare string opens nothing.
    pub fn link(&self) -> String {
        format!("{DEVICE_LINK_PAGE}#{}", self.encode())
    }

    /// Parses a device string, or a device link (`https://<page>#<device string>`) that holds the
    /// string in its fragment. A link with a query, or with the string anywhere but the fragment,
    /// is refused. So is a link around a string that says `device`: only a browser shows a link.
    pub fn parse_link(text: &str) -> Result<DeviceString, LinkError> {
        let text = text.trim();
        if text.starts_with(DEVICE_STRING_PREFIX) {
            return DeviceString::parse(text);
        }
        let (page, fragment) = text
            .split_once('#')
            .ok_or_else(|| malformed("a device link holds the device string in its fragment"))?;
        if !(page.starts_with("https://") || page.starts_with("http://")) {
            return Err(malformed("a device link is a web address"));
        }
        if page.contains('?') || page.contains(DEVICE_STRING_PREFIX) {
            return Err(malformed("the device string sits only in the fragment"));
        }
        let device = DeviceString::parse(fragment)?;
        if device.kind != ShownBy::SignIn {
            return Err(malformed(
                "only a browser shows its device string as a link",
            ));
        }
        Ok(device)
    }

    /// Parses a device string. Refuses any other prefix, any extra field and malformed keys.
    pub fn parse(text: &str) -> Result<DeviceString, LinkError> {
        let value = decode_string(DEVICE_STRING_PREFIX, text.trim())?;
        let parsed: DeviceString =
            serde_json::from_value(value).map_err(|e| malformed(e.to_string()))?;
        if !is_ed25519_multikey(&parsed.sign) {
            return Err(malformed("sign is an Ed25519 multikey"));
        }
        if !is_x25519_multikey(&parsed.enc) {
            return Err(malformed("enc is an X25519 multikey"));
        }
        if b58_exact(&parsed.r, DEVICE_R_LEN, ID_TEXT_MAX).is_none() {
            return Err(malformed("r is 16 bytes of base58btc"));
        }
        if decode_secret(&parsed.commit).is_none() {
            return Err(malformed("commit is 32 bytes of base58btc"));
        }
        if parsed
            .hint
            .as_ref()
            .is_some_and(|h| h.chars().count() > HINT_MAX_CHARS)
        {
            return Err(malformed("hint is at most 64 characters"));
        }
        Ok(parsed)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn base32_follows_rfc4648() {
        // RFC 4648 section 10 test vectors, without padding.
        assert_eq!(base32(b""), "");
        assert_eq!(base32(b"f"), "MY");
        assert_eq!(base32(b"fo"), "MZXQ");
        assert_eq!(base32(b"foo"), "MZXW6");
        assert_eq!(base32(b"foob"), "MZXW6YQ");
        assert_eq!(base32(b"fooba"), "MZXW6YTB");
        assert_eq!(base32(b"foobar"), "MZXW6YTBOI");
    }

    #[test]
    fn match_code_is_two_groups_of_three() {
        let code = match_code("QmScid", "offer", "z6MkKey", MatchPath::Offer { s: "s" });
        assert_eq!(code.len(), 7);
        assert_eq!(&code[3..4], " ");
        assert!(code
            .chars()
            .filter(|c| *c != ' ')
            .all(|c| BASE32.contains(&(c as u8))));
        let other = |key, s| match_code("QmScid", "offer", key, MatchPath::Offer { s });
        assert_ne!(code, other("z6MkOther", "s"));
        assert_ne!(
            code,
            other("z6MkKey", "t"),
            "the code covers the offer string's secret"
        );
        let request = match_code("QmScid", "offer", "z6MkKey", MatchPath::Request);
        assert_ne!(code, request, "a request's code is no offer's");
        assert_eq!(
            match_input("QmScid", "offer", "z6MkKey", MatchPath::Request).as_slice(),
            br#"{"deviceKey":"z6MkKey","domain":"coasys:match","offerId":"offer","scid":"QmScid"}"#
        );
    }

    #[test]
    fn length_limits_fit_the_longest_encodings() {
        assert_eq!(
            bs58::encode([0xff; SECRET_LEN]).into_string().len(),
            SECRET_TEXT_MAX
        );
        assert_eq!(
            bs58::encode([0xff; OFFER_ID_LEN]).into_string().len(),
            ID_TEXT_MAX
        );
        assert_eq!(
            bs58::encode([0xff; DEVICE_R_LEN]).into_string().len(),
            ID_TEXT_MAX
        );
        assert_eq!(
            bs58::encode([0xff; ENVELOPE_JSON_MAX]).into_string().len(),
            ENVELOPE_TEXT_MAX
        );
        // The smallest JSON one byte over the limit already takes a longer text.
        let mut over = vec![0u8; ENVELOPE_JSON_MAX + 1];
        over[0] = b'{';
        assert!(bs58::encode(over).into_string().len() > ENVELOPE_TEXT_MAX);
    }

    #[test]
    fn overlong_text_is_refused_before_decoding() {
        // A megabyte of base58 would take minutes to decode; refused, it takes no time.
        let huge = "2".repeat(1 << 20);
        let started = std::time::Instant::now();
        assert_eq!(decode_secret(&huge), None);
        assert_eq!(b58_exact(&huge, OFFER_ID_LEN, ID_TEXT_MAX), None);
        assert!(
            decode_string(OFFER_STRING_PREFIX, &format!("{OFFER_STRING_PREFIX}{huge}")).is_err()
        );
        assert!(decode_string(
            DEVICE_STRING_PREFIX,
            &format!("{DEVICE_STRING_PREFIX}{huge}")
        )
        .is_err());
        assert!(started.elapsed() < std::time::Duration::from_secs(1));
    }
}
