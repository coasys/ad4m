//! The device inbox: every device-to-device message of device linking, before and after the
//! device joins (spec section 17).
//!
//! A message is an [`InboxPayload`] signed by a master key of the identity under
//! `coasys:inbox` and sealed with HPKE ([`seal`]) to the receiving device's X25519 key, so the
//! store keeps only ciphertext and can neither read nor strip the signature. The store places
//! a message at an [`InboxAddress`]: a pre-join address ([`pre_address`]) that a device's
//! string gives before its key is in the log, or the device's key id after it joined. The
//! device opens it ([`open`]) and checks it against its replayed copy of the log
//! ([`check_payload`]) before it acts.
//!
//! A pre-join inbox is read with a [`PreInboxAuth`]: the device's key is in no log yet, so a
//! store request cannot carry it.
//!
//! Pure functions: no I/O, no clock (callers pass `now`), and the caller's RNG for a seal.

use std::fmt;

use ad4m_hash_chain::{canonical_json_exact, decode_proof_value, sha256, Multikey};
use rand_core::{CryptoRng, RngCore};
use serde::{Deserialize, Serialize};
use serde_json::{json, Value};
use zeroize::Zeroizing;

use crate::domain::{
    labelled_bytes, secret_signing_bytes, signing_bytes, verify_secret_signed, verify_signed,
    DomainError, WipedJson,
};
use crate::keys::{is_ed25519_multikey, X25519Secret};
use crate::link::{
    decode_secret, offer_commit, verify_offer, LinkError, OfferString, SignedBy, SignedOffer,
};
use crate::seal;
use crate::{KelChain, KeyId};

/// The signing domain of inbox payloads; also the `info` label of the seal
/// (`"coasys:inbox" ‖ 0x00 ‖ address`).
pub const INBOX_DOMAIN: &str = "coasys:inbox";
/// The signing domain of a pre-join read.
pub const INBOX_READ_DOMAIN: &str = "coasys:inbox-read";
/// The label of a pre-join address's hash.
pub const INBOX_ADDRESS_LABEL: &str = "coasys:inbox-address";
/// A joined message waits up to 30 days.
pub const JOINED_TTL_S: u64 = 30 * 86_400;
/// A master key waits up to 24 hours: it is the one secret the inbox carries that does not
/// expire by itself.
pub const MASTER_TTL_S: u64 = 86_400;
/// A relationship message waits up to 1 hour: the exchange happens between two people who are
/// together.
pub const VRC_TTL_S: u64 = 3_600;
/// The longest sealed text (base64url) the store keeps.
pub const MAX_SEALED_BYTES: usize = 8 * 1024;
/// Pre-join messages per writing identity at one address, and per offer over every address.
/// Counted per identity at an address, so an identity that learned a device string cannot fill
/// the room of the holder that scanned it. Counted per offer as well, because the address
/// depends on the device string's `r` and the offer binds only its key: without it one offer
/// would back 2 messages at each of many addresses. Each message needs an open offer of its
/// writer, and an identity holds at most [`crate::link::MAX_OPEN_OFFERS`] open offers, so one
/// identity holds at most 10 pre-join messages (80 KiB of sealed text) in all at a time, each
/// gone with its offer (5 minutes); one address holds 2 × the identities with an open offer
/// bound to its key.
pub const MAX_PRE_MESSAGES: usize = 2;
/// Messages per joined inbox.
pub const MAX_JOINED_MESSAGES: usize = 16;
/// How far ahead a pre-join read's `expires` may lie (as a store request's).
pub const PRE_AUTH_MAX_AHEAD_S: u64 = 300;
/// The prefix of a pre-join address's text.
pub const PRE_PREFIX: &str = "pre:";

/// Where the store keeps a message.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum InboxAddress {
    /// Before the device joins: [`pre_address`] of its device string.
    Pre(String),
    /// After the device joins: the identity and the device's key id in its log.
    Joined { scid: String, key_id: KeyId },
}

impl InboxAddress {
    /// The address as text: `pre:<a>` or `<scid>/<keyId>`. It enters the seal's `info`, so a
    /// message sealed for one address does not open at another.
    pub fn text(&self) -> String {
        match self {
            InboxAddress::Pre(a) => format!("{PRE_PREFIX}{a}"),
            InboxAddress::Joined { scid, key_id } => format!("{scid}/{key_id}"),
        }
    }
}

/// Why an inbox message, its seal or a pre-join read is refused.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum InboxError {
    #[error("malformed: {0}")]
    Malformed(String),
    #[error("the message does not open with this key at this address")]
    Open,
    #[error("the message is for another device")]
    Recipient,
    #[error("the signer is not a master key of the identity at a position the log holds")]
    Signer,
    #[error("the message is signed at seq {0}, past this log's head: read the log first")]
    Behind(u64),
    #[error("the signature does not verify")]
    Signature,
    #[error("the offer ticket does not hold: {0}")]
    Ticket(LinkError),
    #[error("the secret is not master key {0} of the log")]
    Master(u32),
    #[error("the message is older than its kind lives")]
    Expired,
    #[error("a pending notice is written by the identity store: read it with check_notice")]
    Notice,
    #[error("{0}")]
    Domain(#[from] DomainError),
}

impl InboxError {
    /// A short name for error bodies.
    pub fn name(&self) -> &'static str {
        match self {
            InboxError::Malformed(_) => "malformed",
            InboxError::Open => "open",
            InboxError::Recipient => "recipient",
            InboxError::Signer => "signer",
            InboxError::Behind(_) => "behind",
            InboxError::Signature => "signature",
            InboxError::Ticket(_) => "ticket",
            InboxError::Master(_) => "master",
            InboxError::Expired => "expired",
            InboxError::Notice => "notice",
            InboxError::Domain(_) => "domain",
        }
    }
}

fn malformed(what: impl Into<String>) -> InboxError {
    InboxError::Malformed(what.into())
}

/// True when `r` is a device string's `r`: 16 bytes of base58btc.
fn is_device_r(r: &str) -> bool {
    r.len() <= 22
        && bs58::decode(r)
            .into_vec()
            .is_ok_and(|b| b.len() == crate::link::DEVICE_R_LEN)
}

/// The pre-join address of a device string's `sign` and `r`:
/// `base58btc(sha256(JCS({"domain": "coasys:inbox-address", "r": r, "sign": sign})))`.
pub fn pre_address(sign: &str, r: &str) -> Result<String, InboxError> {
    if !is_ed25519_multikey(sign) {
        return Err(malformed("sign is an Ed25519 multikey"));
    }
    if !is_device_r(r) {
        return Err(malformed("r is 16 bytes of base58btc"));
    }
    let bytes = labelled_bytes(INBOX_ADDRESS_LABEL, &json!({ "sign": sign, "r": r }))?;
    Ok(bs58::encode(sha256(&bytes)).into_string())
}

/// What a holder sends a device it scanned: the offer to claim, the offer string's fields and
/// the signed offer, which the device checks against the log before it claims. `Debug` never
/// prints the offer secret.
#[derive(Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct OfferTicket {
    /// The store's base URL.
    pub store: String,
    pub scid: String,
    pub offer_id: String,
    /// The offer secret, 32 bytes, base58btc.
    pub s: String,
    pub signed_offer: SignedOffer,
}

impl fmt::Debug for OfferTicket {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("OfferTicket")
            .field("store", &self.store)
            .field("scid", &self.scid)
            .field("offer_id", &self.offer_id)
            .field("signed_offer", &self.signed_offer)
            .finish_non_exhaustive()
    }
}

impl OfferTicket {
    /// The offer string the ticket stands for.
    pub fn offer_string(&self) -> OfferString {
        OfferString {
            store: self.store.clone(),
            scid: self.scid.clone(),
            offer_id: self.offer_id.clone(),
            s: self.s.clone(),
        }
    }
}

/// What a message says. `Debug` never prints a master key's secret.
#[derive(Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "kebab-case", deny_unknown_fields)]
pub enum InboxBody {
    /// Linking with the holder scanning: the bound offer the device claims.
    OfferTicket(Box<OfferTicket>),
    /// A master key for a device that keeps it, sealed to the device's own `enc` key.
    #[serde(rename_all = "camelCase")]
    Master {
        /// The identity, bare.
        did: String,
        /// The master key's number: `masters[index]` of the log.
        index: u32,
        /// The Ed25519 secret of that master key, 32 bytes, base58btc.
        secret: MasterSecret,
    },
    /// A notice from the identity store that a `guard` or a `recover` of the identity changed
    /// its state in the store's pending table. The store holds no master key: it signs the
    /// payload with its store key (`by.key_id` is that key, `by.kel_seq` and `by.kel_hash` the
    /// head the notice speaks about). A device reads it with [`check_notice`] against the store
    /// keys it trusts, shows it, and learns the truth from the store's list of pending events,
    /// never from the notice alone.
    #[serde(rename_all = "camelCase")]
    PendingNotice {
        /// The identity, bare.
        scid: String,
        /// The pending event: the hash of the event.
        id: String,
        /// `guard` or `recover`.
        kind: String,
        /// `pending`, `appended`, `cancelled` or `failed`.
        state: String,
        /// When the store appends the event, in unix milliseconds.
        due_at_ms: u64,
    },
    /// A relationship credential's half, signed by its proposer, for the other end to sign. The
    /// sender is another identity: the payload's `by` names a device key of the sender, not a
    /// master key of the recipient (checked by [`check_vrc_payload`]).
    VrcProposal(Box<crate::vrc::VrcProposal>),
    /// The relationship credential both ends signed, sent back to the proposer.
    VrcAccept { vrc: Box<crate::vrc::Vrc> },
    /// "Who in this context do you know?", from a contact (`from`, a DID). Signed by a device key
    /// of the sender, as the relationship messages are ([`crate::discovery`]).
    DiscoveryAsk {
        from: String,
        ask: crate::discovery::DiscoveryAsk,
    },
    /// The introductions that came back for an ask, each sealed to the asker.
    DiscoveryAnswer {
        from: String,
        answer: crate::discovery::DiscoveryAnswer,
    },
    /// The way back a hop seals to its own device: `from` is the hop itself.
    DiscoveryRoute {
        from: String,
        route: crate::discovery::DiscoveryRoute,
    },
}

impl InboxBody {
    /// How long a message of this kind lives, in seconds: the `ttl` its sender writes it
    /// with, and the oldest `sentAt` [`check_payload`] takes.
    pub fn ttl_s(&self) -> u64 {
        match self {
            InboxBody::OfferTicket(_) => JOINED_TTL_S,
            InboxBody::Master { .. } => MASTER_TTL_S,
            InboxBody::PendingNotice { .. } => JOINED_TTL_S,
            InboxBody::VrcProposal(_) | InboxBody::VrcAccept { .. } => VRC_TTL_S,
            InboxBody::DiscoveryAsk { .. }
            | InboxBody::DiscoveryAnswer { .. }
            | InboxBody::DiscoveryRoute { .. } => crate::discovery::DISCOVERY_TTL_S,
        }
    }
}

/// The base58btc text of a master key's secret: wiped when dropped, a plain string on the wire,
/// and never printed.
#[derive(Clone, PartialEq, Eq)]
pub struct MasterSecret(Zeroizing<String>);

impl MasterSecret {
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl From<String> for MasterSecret {
    fn from(text: String) -> Self {
        MasterSecret(Zeroizing::new(text))
    }
}

impl fmt::Debug for MasterSecret {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("MasterSecret(..)")
    }
}

impl Serialize for MasterSecret {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        s.serialize_str(&self.0)
    }
}

impl<'de> Deserialize<'de> for MasterSecret {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        String::deserialize(d).map(MasterSecret::from)
    }
}

impl fmt::Debug for InboxBody {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            InboxBody::OfferTicket(ticket) => f.debug_tuple("OfferTicket").field(ticket).finish(),
            InboxBody::Master { did, index, .. } => f
                .debug_struct("Master")
                .field("did", did)
                .field("index", index)
                .finish_non_exhaustive(),
            InboxBody::PendingNotice {
                scid,
                id,
                kind,
                state,
                due_at_ms,
            } => f
                .debug_struct("PendingNotice")
                .field("scid", scid)
                .field("id", id)
                .field("kind", kind)
                .field("state", state)
                .field("due_at_ms", due_at_ms)
                .finish(),
            InboxBody::VrcProposal(p) => f.debug_tuple("VrcProposal").field(p).finish(),
            InboxBody::VrcAccept { vrc } => f.debug_struct("VrcAccept").field("vrc", vrc).finish(),
            InboxBody::DiscoveryAsk { from, ask } => f
                .debug_struct("DiscoveryAsk")
                .field("from", from)
                .field("ask", ask)
                .finish(),
            InboxBody::DiscoveryAnswer { from, answer } => f
                .debug_struct("DiscoveryAnswer")
                .field("from", from)
                .field("answer", answer)
                .finish(),
            InboxBody::DiscoveryRoute { from, route } => f
                .debug_struct("DiscoveryRoute")
                .field("from", from)
                .field("route", route)
                .finish(),
        }
    }
}

/// The plaintext inside a sealed message.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct InboxPayload {
    /// The receiving device's signing key; the device refuses any other.
    pub to: Multikey,
    pub body: InboxBody,
    /// Unix seconds, the sender's clock.
    pub sent_at: u64,
    /// A master key of the identity at a log position.
    pub by: SignedBy,
    /// That master key over [`payload_signing_bytes`].
    pub sig: String,
}

/// The bytes a master key signs for a payload:
/// `signing_bytes("coasys:inbox", {to, body, sentAt, by})`. A `master` body holds a secret, so
/// the JSON copy made for the text is wiped and the bytes are wiped when they drop
/// ([`crate::domain::secret_signing_bytes`]).
pub fn payload_signing_bytes(
    to: &str,
    body: &InboxBody,
    sent_at: u64,
    by: &SignedBy,
) -> Result<Zeroizing<Vec<u8>>, InboxError> {
    Ok(secret_signing_bytes(
        INBOX_DOMAIN,
        WipedJson(json!({ "to": to, "body": body, "sentAt": sent_at, "by": by })),
    )?)
}

/// A payload to `to`, signed by `master` at the position `by`.
#[cfg(feature = "build")]
pub fn sign_payload(
    to: Multikey,
    body: InboxBody,
    sent_at: u64,
    by: SignedBy,
    master: &dyn crate::build::Signer,
) -> Result<InboxPayload, InboxError> {
    // The bytes hold the body, a master key's secret too: wiped once signed.
    let bytes = payload_signing_bytes(&to, &body, sent_at, &by)?;
    let sig = ad4m_hash_chain::encode_proof_value(&master.sign(&bytes));
    Ok(InboxPayload {
        to,
        body,
        sent_at,
        by,
        sig,
    })
}

/// The seal's `info`: `"coasys:inbox" ‖ 0x00 ‖ address` for a joined address, and
/// `"coasys:inbox" ‖ 0x00 ‖ "pre:" address ‖ 0x00 ‖ r` for a pre-join address. `r` is the
/// device string's `r`, the secret the QR code carries: the store sees the address and `sign`
/// but never `r`, so only a holder that scanned the code seals a pre-join message that opens.
/// `None` for a pre-join address, or `Some` for a joined one, is refused.
pub fn seal_info(address: &InboxAddress, r: Option<&str>) -> Result<Vec<u8>, InboxError> {
    match (address, r) {
        (InboxAddress::Joined { .. }, None) => Ok(seal::info(INBOX_DOMAIN, &address.text())),
        (InboxAddress::Pre(_), Some(r)) if is_device_r(r) => {
            let mut info = seal::info(INBOX_DOMAIN, &address.text());
            info.push(0);
            info.extend_from_slice(r.as_bytes());
            Ok(info)
        }
        (InboxAddress::Pre(_), _) => Err(malformed(
            "a pre-join seal needs the device string's r (16 bytes of base58btc)",
        )),
        (InboxAddress::Joined { .. }, Some(_)) => {
            Err(malformed("a joined seal carries no device string's r"))
        }
    }
}

/// Seals `payload` (its canonical JSON) to the X25519 key `to_enc` for `address`; `r` is the
/// device string's `r` for a pre-join address and `None` for a joined one ([`seal_info`]).
pub fn seal<R: CryptoRng + RngCore>(
    to_enc: &str,
    address: &InboxAddress,
    r: Option<&str>,
    payload: &InboxPayload,
    rng: &mut R,
) -> Result<String, InboxError> {
    // A `master` body holds a secret: the JSON copy and the text are wiped, and the text is
    // written once at its length, so no shorter copy of it is left in freed memory.
    let value = WipedJson::of(payload).map_err(|e| malformed(e.to_string()))?;
    let text =
        Zeroizing::new(canonical_json_exact(&value.0).map_err(|e| malformed(e.to_string()))?);
    let info = seal_info(address, r)?;
    let sealed = seal::seal(to_enc, &info, text.as_bytes(), rng)
        .map_err(|_| malformed("the recipient is an X25519 multikey"))?;
    if sealed.len() > MAX_SEALED_BYTES {
        return Err(malformed(format!(
            "a sealed message is at most {MAX_SEALED_BYTES} bytes"
        )));
    }
    Ok(sealed)
}

/// Opens a message sealed for `address` (and, for a pre-join address, the device string's
/// `r`) with the device's X25519 `secret`. It does not check the payload: [`check_payload`]
/// does, against the log. A wrong or missing `r` reads as "does not open".
pub fn open(
    secret: &X25519Secret,
    address: &InboxAddress,
    r: Option<&str>,
    sealed: &str,
) -> Result<InboxPayload, InboxError> {
    if sealed.len() > MAX_SEALED_BYTES {
        return Err(InboxError::Open);
    }
    let info = seal_info(address, r).map_err(|_| InboxError::Open)?;
    let bytes = seal::open(secret, &info, sealed).map_err(|_| InboxError::Open)?;
    serde_json::from_slice(&bytes).map_err(|e| malformed(e.to_string()))
}

const NOT_MASTER_SIGNED: &str = "a relationship or discovery message is not signed by a master key: use check_vrc_payload or check_discovery_payload";

/// What a device does with a payload that passed [`check_payload`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Accept {
    /// Claim the ticket's offer (after showing the identity and the match code).
    ClaimOffer(Box<OfferTicket>),
    /// Keep master key `index`, the current one.
    KeepMaster { index: u32 },
    /// A master key that no longer counts: acknowledge the message and drop it.
    Stale,
}

/// The device's checks after opening, against its replayed copy of the log, at `now`:
/// `to` is `me`; `sentAt` is at most [`InboxBody::ttl_s`] before `now`; `by` names a master
/// key of the identity, valid at a position the log holds with that hash; the signature
/// verifies. A position past the log's head is `Behind`: the log copy is old, not the message
/// wrong, so a consumer keeps the message and checks it again with a newer log. An offer
/// ticket's signed offer verifies (`link::verify_offer`), names the ticket's
/// offer, is signed by the same master key, is bound to `me`, and its commit is the ticket's
/// `s`. A `Master` secret must be `masters[index]` of the log; `index` must be the current
/// master, or the answer is `Stale`.
///
/// A payload carries no single-use mark: a store can deliver an exact copy of a message again,
/// and while its master is still current the copy passes as the first did. A consumer acts
/// idempotently: keeping a master key it already keeps changes nothing, and a ticket whose
/// offer it already claimed fails at the store's claim.
pub fn check_payload(
    p: &InboxPayload,
    me: &str,
    chain: &KelChain,
    now: u64,
) -> Result<Accept, InboxError> {
    if p.to != me {
        return Err(InboxError::Recipient);
    }
    if p.sent_at.saturating_add(p.body.ttl_s()) < now {
        return Err(InboxError::Expired);
    }
    if matches!(p.body, InboxBody::PendingNotice { .. }) {
        return Err(InboxError::Notice);
    }
    if matches!(
        p.body,
        InboxBody::VrcProposal(_)
            | InboxBody::VrcAccept { .. }
            | InboxBody::DiscoveryAsk { .. }
            | InboxBody::DiscoveryAnswer { .. }
            | InboxBody::DiscoveryRoute { .. }
    ) {
        return Err(malformed(NOT_MASTER_SIGNED));
    }
    // Before the master lookup: a log that is behind may not hold the signing master yet.
    if p.by.kel_seq > chain.head().seq {
        return Err(InboxError::Behind(p.by.kel_seq));
    }
    let state = chain.state();
    let master = state
        .masters
        .iter()
        .find(|m| m.id == p.by.key_id)
        .ok_or(InboxError::Signer)?;
    if chain.hash_at(p.by.kel_seq) != Some(&p.by.kel_hash)
        || !state.key_valid_at(&master.id, p.by.kel_seq)
    {
        return Err(InboxError::Signer);
    }
    let sig = decode_proof_value(&p.sig).ok_or(InboxError::Signature)?;
    // A `master` body holds a secret: the copies made to check the signature are wiped.
    let signed = WipedJson(json!({ "to": p.to, "body": p.body, "sentAt": p.sent_at, "by": p.by }));
    if !verify_secret_signed(INBOX_DOMAIN, signed, &master.sign, &sig) {
        return Err(InboxError::Signature);
    }
    match &p.body {
        InboxBody::OfferTicket(ticket) => {
            check_ticket(ticket, &p.by, me, chain, now)?;
            Ok(Accept::ClaimOffer(ticket.clone()))
        }
        InboxBody::Master { did, index, secret } => {
            if did != &state.did {
                return Err(InboxError::Master(*index));
            }
            let listed = state
                .masters
                .get(*index as usize)
                .ok_or(InboxError::Master(*index))?;
            let secret = decode_secret(secret.as_str()).ok_or(InboxError::Master(*index))?;
            let key = ed25519_dalek::SigningKey::from_bytes(&secret);
            let multikey = ad4m_hash_chain::encode_ed25519_multikey(key.verifying_key().as_bytes());
            if multikey != listed.sign {
                return Err(InboxError::Master(*index));
            }
            let current = state.current_master().map(|m| &m.id) == Some(&listed.id);
            Ok(if current {
                Accept::KeepMaster { index: *index }
            } else {
                Accept::Stale
            })
        }
        InboxBody::PendingNotice { .. } => Err(InboxError::Notice),
        InboxBody::VrcProposal(_)
        | InboxBody::VrcAccept { .. }
        | InboxBody::DiscoveryAsk { .. }
        | InboxBody::DiscoveryAnswer { .. }
        | InboxBody::DiscoveryRoute { .. } => Err(malformed(NOT_MASTER_SIGNED)),
    }
}

/// The checks of a store's pending notice: `to` is `me`, `sentAt` is at most the notice's
/// [`InboxBody::ttl_s`] before `now`, `by.key_id` is one of `store_keys` (the store keys the
/// device trusts, `identity.storeKeys`), and its signature verifies over
/// [`payload_signing_bytes`]. A device with no trusted store key refuses every notice. The notice
/// is still only a hint: the device reads the store's pending list and checks it against the log.
/// Any other body is refused as `Malformed`.
pub fn check_notice(
    p: &InboxPayload,
    me: &str,
    store_keys: &[Multikey],
    now: u64,
) -> Result<(), InboxError> {
    if !matches!(p.body, InboxBody::PendingNotice { .. }) {
        return Err(malformed("the message is not a pending notice"));
    }
    if p.to != me {
        return Err(InboxError::Recipient);
    }
    if p.sent_at.saturating_add(p.body.ttl_s()) < now {
        return Err(InboxError::Expired);
    }
    if !store_keys.iter().any(|k| k == &p.by.key_id) {
        return Err(InboxError::Signer);
    }
    let sig = decode_proof_value(&p.sig).ok_or(InboxError::Signature)?;
    let signed = json!({ "to": p.to, "body": p.body, "sentAt": p.sent_at, "by": p.by });
    if !verify_signed(INBOX_DOMAIN, &signed, &p.by.key_id, &sig) {
        return Err(InboxError::Signature);
    }
    Ok(())
}

/// What a device does with a relationship message that passed [`check_vrc_payload`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum VrcMessage {
    /// The other end proposes: check the nonce against the offer, sign, answer with `VrcAccept`.
    Proposal(Box<crate::vrc::VrcProposal>),
    /// The other end signed: store the credential.
    Accept(Box<crate::vrc::Vrc>),
}

/// A relationship message's checks: `to` is `me` (the recipient device's signing key), `me_did`
/// is one end of the terms, `sentAt` is at most [`VRC_TTL_S`] before `now`, the body checks
/// ([`crate::vrc::check_proposal`] for the proposer's end, [`crate::vrc::check_vrc`] for both),
/// and the payload's `by` names the sender's end key at the log head it signed at, with a
/// signature under `coasys:inbox`. `by.kel_seq` is not read: a device key's position in the log
/// is the head hash the terms already carry.
pub fn check_vrc_payload<L: crate::lookup::LogLookup + ?Sized>(
    p: &InboxPayload,
    me: &str,
    me_did: &str,
    lookup: &L,
    now: u64,
) -> Result<VrcMessage, InboxError> {
    use crate::vrc::{check_proposal, check_vrc, End};
    if p.to != me {
        return Err(InboxError::Recipient);
    }
    if p.sent_at.saturating_add(p.body.ttl_s()) < now {
        return Err(InboxError::Expired);
    }
    let now_ms = now.saturating_mul(1000);
    let (sender_did, sender_end, message) = match &p.body {
        InboxBody::VrcProposal(proposal) => {
            if proposal.terms.end_of(me_did) != Some(proposal.end.other()) {
                return Err(InboxError::Recipient);
            }
            check_proposal(proposal, lookup, now_ms).map_err(|e| malformed(e.to_string()))?;
            (
                proposal.terms.did(proposal.end).to_string(),
                proposal.end,
                VrcMessage::Proposal(proposal.clone()),
            )
        }
        InboxBody::VrcAccept { vrc } => {
            let mine = vrc.terms().end_of(me_did).ok_or(InboxError::Recipient)?;
            check_vrc(vrc, lookup, now_ms).map_err(|e| malformed(e.to_string()))?;
            let end: End = mine.other();
            (
                vrc.terms().did(end).to_string(),
                end,
                VrcMessage::Accept(vrc.clone()),
            )
        }
        _ => return Err(malformed("not a relationship message")),
    };
    let terms = match &message {
        VrcMessage::Proposal(p) => p.terms.clone(),
        VrcMessage::Accept(v) => v.terms(),
    };
    if p.by.key_id != terms.key_id(sender_end) {
        return Err(InboxError::Signer);
    }
    let sign = match lookup
        .key_listed(&sender_did, &p.by.key_id, Some(&p.by.kel_hash))
        .map_err(|_| InboxError::Signer)?
    {
        crate::lookup::KeyListing::Valid { sign, .. } => sign,
        _ => return Err(InboxError::Signer),
    };
    let sig = decode_proof_value(&p.sig).ok_or(InboxError::Signature)?;
    let signed = WipedJson(json!({ "to": p.to, "body": p.body, "sentAt": p.sent_at, "by": p.by }));
    if !verify_secret_signed(INBOX_DOMAIN, signed, &sign, &sig) {
        return Err(InboxError::Signature);
    }
    Ok(message)
}

fn check_ticket(
    ticket: &OfferTicket,
    by: &SignedBy,
    me: &str,
    chain: &KelChain,
    now: u64,
) -> Result<(), InboxError> {
    let signed = &ticket.signed_offer;
    verify_offer(signed, chain, now).map_err(InboxError::Ticket)?;
    let offer = &signed.offer;
    if offer.scid != ticket.scid || offer.offer_id != ticket.offer_id {
        return Err(InboxError::Ticket(LinkError::Malformed(
            "the signed offer is not the ticket's offer".into(),
        )));
    }
    if signed.by.key_id != by.key_id {
        return Err(InboxError::Ticket(LinkError::Signer));
    }
    if offer.device_key.as_deref() != Some(me) {
        return Err(InboxError::Ticket(LinkError::Bound));
    }
    let s = decode_secret(&ticket.s).ok_or(InboxError::Ticket(LinkError::Secret))?;
    if offer_commit(&s) != offer.commit {
        return Err(InboxError::Ticket(LinkError::Secret));
    }
    Ok(())
}

/// A pre-join read or acknowledgement: header `X-Coasys-Inbox` = base64url(JCS(PreInboxAuth)).
/// `sig` is the device key `sign` over [`pre_auth_signing_bytes`]. It carries no `r`: `r` is
/// the secret the device string shares with the holder that scans it, and the store must not
/// learn it. The store cannot check `address` against `sign`, so it serves a pre-join reader
/// only the messages whose writer bound them to the reader's `sign`. Like a store request it names the store it is for (`store`, the store key's
/// `did:key`, so a read cannot be replayed to another store), its method and path (without the
/// query), and its nonce is single use.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct PreInboxAuth {
    pub address: String,
    pub sign: Multikey,
    /// did:key of the store the read is for: a store refuses a read for another
    /// (`403 store`), as it refuses a signed request.
    pub store: String,
    pub method: String,
    pub path: String,
    /// 16 bytes, base58btc.
    pub nonce: String,
    pub expires: u64,
    pub sig: String,
}

fn pre_auth_value(auth: &PreInboxAuth) -> Value {
    json!({
        "address": auth.address,
        "sign": auth.sign,
        "store": auth.store,
        "method": auth.method,
        "path": auth.path,
        "nonce": auth.nonce,
        "expires": auth.expires,
    })
}

/// The bytes the device key signs: `signing_bytes("coasys:inbox-read", auth without sig)`.
pub fn pre_auth_signing_bytes(auth: &PreInboxAuth) -> Result<Vec<u8>, InboxError> {
    Ok(signing_bytes(INBOX_READ_DOMAIN, &pre_auth_value(auth))?)
}

/// A pre-join read of the inbox of `sign`'s device string with `r`, at the store whose key is
/// the `did:key` `store`, signed by `device`. `r` gives the address and is not sent.
#[cfg(feature = "build")]
pub fn sign_pre_auth(
    r: &str,
    store: &str,
    method: &str,
    path: &str,
    nonce: &str,
    expires: u64,
    device: &dyn crate::build::Signer,
) -> Result<PreInboxAuth, InboxError> {
    let sign = device.key();
    let mut auth = PreInboxAuth {
        address: pre_address(&sign, r)?,
        sign,
        store: store.to_string(),
        method: method.to_string(),
        path: path.to_string(),
        nonce: nonce.to_string(),
        expires,
        sig: String::new(),
    };
    auth.sig = ad4m_hash_chain::encode_proof_value(&device.sign(&pre_auth_signing_bytes(&auth)?));
    Ok(auth)
}

/// Checks a pre-join read's signature and the shape of its key. The store checks `store`,
/// `method`, `path`, `expires` and the nonce against the request it serves; without `r` it
/// cannot check `address`, so it serves only the messages bound to `sign`.
pub fn verify_pre_auth(auth: &PreInboxAuth) -> Result<(), InboxError> {
    if !is_ed25519_multikey(&auth.sign) {
        return Err(malformed("sign is an Ed25519 multikey"));
    }
    let sig = decode_proof_value(&auth.sig).ok_or(InboxError::Signature)?;
    if !verify_signed(INBOX_READ_DOMAIN, &pre_auth_value(auth), &auth.sign, &sig) {
        return Err(InboxError::Signature);
    }
    Ok(())
}

/// Checks a sealed text's shape as the store keeps it: at most [`MAX_SEALED_BYTES`] of
/// base64url that decodes to more than a seal's framing (the encapsulated key and the tag), so
/// it holds a ciphertext of at least one byte. The store cannot open it.
pub fn check_sealed(sealed: &str) -> Result<(), InboxError> {
    if sealed.len() > MAX_SEALED_BYTES {
        return Err(malformed(format!(
            "a sealed message is at most {MAX_SEALED_BYTES} bytes"
        )));
    }
    let framing = seal::sealed_len(0);
    if seal::decoded_len(sealed).is_none_or(|n| n <= framing) {
        return Err(malformed(format!(
            "sealed is base64url without padding of more than {framing} bytes"
        )));
    }
    Ok(())
}
