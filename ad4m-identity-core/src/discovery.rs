//! Discovery by trust: "who in context C do you know?", asked of a contact and passed on hop by
//! hop.
//!
//! Three messages carry it, each an [`crate::inbox::InboxBody`] a device key signs and seals to
//! the receiving device, as the relationship messages are:
//!
//! - [`DiscoveryAsk`]: the asker names a context, how many hops are left and a fresh key
//!   (`reply_to`) that only the asker holds. A contact that passes the ask on sends a new one
//!   with one hop less and the same `reply_to`, so the far end never learns who asked.
//! - [`DiscoveryAnswer`]: the introductions that came back. Each [`IntroOffer`] is sealed to
//!   `reply_to` ([`seal_intro`]), so the contacts that pass it up read nothing of it, and they
//!   do not learn whether the asker accepts it.
//! - [`DiscoveryRoute`]: the way back. A hop that passes an ask on seals, to its own device
//!   key, who asked it and the route it got itself. The ask carries this text to the far end
//!   and the answer carries it back. The hop keeps no record of the ask, and no other hop can
//!   open or forge the text, because it is signed by the hop's own device key.
//!
//! A message names its sender (`from`, a DID). [`check_discovery_payload`] checks that the
//! sender's device key is a standing key of its log at the head the message names, that the
//! log does not revoke it, and the signature. Whether the sender and the receiver know each
//! other (a relationship credential in the context) is the receiver's check: only it holds the
//! credentials.
//!
//! Pure functions: no I/O, no clock (callers pass `now`).

use ad4m_hash_chain::{decode_proof_value, sha256, Multikey};
use rand_core::{CryptoRng, RngCore};
use serde::{Deserialize, Serialize};
use serde_json::json;

use crate::domain::{verify_secret_signed, WipedJson};
use crate::inbox::{InboxBody, InboxError, InboxPayload, INBOX_DOMAIN, MAX_SEALED_BYTES};
use crate::keys::{is_usable_x25519_multikey, X25519Secret};
use crate::lookup::{KeyListing, LogLookup, Revocation};
use crate::seal;
use crate::vrc::{CONTEXT_MAX, NONCE_LEN};

/// The label of the seal of an introduction; its place is the ask's nonce.
pub const INTRO_LABEL: &str = "coasys:discovery-intro";
/// The label of a hop's opaque hint.
pub const HINT_LABEL: &str = "coasys:discovery-hint";
/// The most hops an ask may name: "friends of friends of friends".
pub const MAX_HOPS: u8 = 3;
/// The most introductions one answer holds.
pub const MAX_OFFERS: usize = 16;
/// The longest `via_hint`, in bytes.
pub const HINT_MAX: usize = 64;
/// A discovery message waits up to 1 hour.
pub const DISCOVERY_TTL_S: u64 = 3_600;

/// What an asker sends a contact. `hops_left` counts the hops after the receiver: with 1, the
/// receiver asks its own contacts, and they introduce themselves.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct DiscoveryAsk {
    pub context: String,
    pub hops_left: u8,
    /// 16 random bytes, base58btc: one ask, one nonce.
    pub nonce: String,
    /// The asker's fresh X25519 key for this ask: introductions are sealed to it.
    pub reply_to: Multikey,
    /// The route back to the hop that passed this ask on: sealed by that hop to itself, opaque
    /// to everyone else. `None` in the asker's own ask.
    pub ret: Option<String>,
}

/// One introduction, sealed to the asker.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct IntroOffer {
    /// Opaque: [`via_hint`] of the hop that sent the offer on. The asker computes the hint of
    /// each contact it asked and so knows which contact sent it; nobody else can read it.
    pub via_hint: String,
    /// [`seal_intro`] of the introduction, base64url.
    pub sealed: String,
}

/// The answer to an ask: the introductions, or none.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct DiscoveryAnswer {
    pub nonce: String,
    pub offers: Vec<IntroOffer>,
    /// The `ret` of the ask this answers.
    pub ret: Option<String>,
}

/// What a hop seals to itself when it passes an ask on: the contact that asked it, the context
/// and the route that contact gave.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct DiscoveryRoute {
    pub upstream: String,
    pub context: String,
    pub nonce: String,
    pub ret: Option<String>,
}

/// A checked discovery message.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum DiscoveryMessage {
    Ask {
        from: String,
        ask: DiscoveryAsk,
    },
    Answer {
        from: String,
        answer: DiscoveryAnswer,
    },
    /// A route this device sealed to itself.
    Route(DiscoveryRoute),
}

fn malformed(what: impl Into<String>) -> InboxError {
    InboxError::Malformed(what.into())
}

fn check_context(context: &str) -> Result<(), InboxError> {
    if context.is_empty() || context.len() > CONTEXT_MAX {
        return Err(malformed(format!(
            "a context is 1 to {CONTEXT_MAX} bytes of text"
        )));
    }
    Ok(())
}

fn check_nonce(nonce: &str) -> Result<(), InboxError> {
    match bs58::decode(nonce).into_vec() {
        Ok(bytes) if bytes.len() == NONCE_LEN => Ok(()),
        _ => Err(malformed("a nonce is 16 bytes of base58btc")),
    }
}

fn check_ret(ret: &Option<String>) -> Result<(), InboxError> {
    match ret {
        Some(r) if r.is_empty() || r.len() > MAX_SEALED_BYTES => {
            Err(malformed("a route is a sealed text of at most 8 KiB"))
        }
        _ => Ok(()),
    }
}

impl DiscoveryAsk {
    /// The shape rules: a context of 1 to [`CONTEXT_MAX`] bytes, 1 to [`MAX_HOPS`] hops, a nonce
    /// and a usable X25519 `reply_to`.
    pub fn check_shape(&self) -> Result<(), InboxError> {
        check_context(&self.context)?;
        check_nonce(&self.nonce)?;
        check_ret(&self.ret)?;
        if self.hops_left > MAX_HOPS {
            return Err(malformed(format!("an ask names at most {MAX_HOPS} hops")));
        }
        if !is_usable_x25519_multikey(&self.reply_to) {
            return Err(malformed("reply_to is a usable X25519 multikey"));
        }
        Ok(())
    }
}

impl DiscoveryAnswer {
    pub fn check_shape(&self) -> Result<(), InboxError> {
        check_nonce(&self.nonce)?;
        check_ret(&self.ret)?;
        if self.offers.len() > MAX_OFFERS {
            return Err(malformed(format!(
                "an answer holds at most {MAX_OFFERS} offers"
            )));
        }
        for offer in &self.offers {
            if offer.via_hint.is_empty()
                || offer.via_hint.len() > HINT_MAX
                || offer.sealed.is_empty()
                || offer.sealed.len() > MAX_SEALED_BYTES
            {
                return Err(malformed("an offer holds a hint and a sealed text"));
            }
        }
        Ok(())
    }
}

impl DiscoveryRoute {
    pub fn check_shape(&self) -> Result<(), InboxError> {
        check_context(&self.context)?;
        check_nonce(&self.nonce)?;
        check_ret(&self.ret)
    }
}

/// The opaque hint of the hop `did` for the ask `nonce`: the first 16 bytes of
/// `sha256(label ‖ 0x00 ‖ nonce ‖ 0x00 ‖ did)`, base58btc. A contact's hint differs for each
/// ask, so two asks do not show that the same contact answered both.
pub fn via_hint(nonce: &str, did: &str) -> String {
    let mut bytes = HINT_LABEL.as_bytes().to_vec();
    for part in [nonce, did] {
        bytes.push(0);
        bytes.extend_from_slice(part.as_bytes());
    }
    bs58::encode(&sha256(&bytes)[..16]).into_string()
}

/// Seals an introduction (`plaintext`) to the ask's `reply_to` key.
pub fn seal_intro<R: CryptoRng + RngCore>(
    reply_to: &str,
    nonce: &str,
    plaintext: &[u8],
    rng: &mut R,
) -> Result<String, InboxError> {
    let sealed = seal::seal(reply_to, &seal::info(INTRO_LABEL, nonce), plaintext, rng)
        .map_err(|_| malformed("reply_to is an X25519 multikey"))?;
    if sealed.len() > MAX_SEALED_BYTES {
        return Err(malformed("an introduction is at most 8 KiB sealed"));
    }
    Ok(sealed)
}

/// Opens an introduction with the secret of the ask's `reply_to` key. A wrong key, a wrong
/// nonce or a changed text reads as "does not open".
pub fn open_intro(
    secret: &X25519Secret,
    nonce: &str,
    sealed: &str,
) -> Result<zeroize::Zeroizing<Vec<u8>>, InboxError> {
    if sealed.len() > MAX_SEALED_BYTES {
        return Err(InboxError::Open);
    }
    seal::open(secret, &seal::info(INTRO_LABEL, nonce), sealed).map_err(|_| InboxError::Open)
}

/// A discovery message's checks: `to` is `me` (the receiving device's signing key), `sentAt` is
/// at most [`DISCOVERY_TTL_S`] before `now`, the shape rules hold, the sender's device key is a
/// standing key of the sender's log at the head the message names and is not revoked at the
/// log's head, and the signature under `coasys:inbox` verifies. A `route` must name `me_did` as
/// its sender: a hop reads only the routes it made.
pub fn check_discovery_payload<L: LogLookup + ?Sized>(
    p: &InboxPayload,
    me: &str,
    me_did: &str,
    lookup: &L,
    now: u64,
) -> Result<DiscoveryMessage, InboxError> {
    if p.to != me {
        return Err(InboxError::Recipient);
    }
    if p.sent_at.saturating_add(p.body.ttl_s()) < now {
        return Err(InboxError::Expired);
    }
    let (from, message) = match &p.body {
        InboxBody::DiscoveryAsk { from, ask } => {
            ask.check_shape()?;
            (
                from,
                DiscoveryMessage::Ask {
                    from: from.clone(),
                    ask: ask.clone(),
                },
            )
        }
        InboxBody::DiscoveryAnswer { from, answer } => {
            answer.check_shape()?;
            (
                from,
                DiscoveryMessage::Answer {
                    from: from.clone(),
                    answer: answer.clone(),
                },
            )
        }
        InboxBody::DiscoveryRoute { from, route } => {
            route.check_shape()?;
            if from != me_did {
                return Err(InboxError::Recipient);
            }
            (from, DiscoveryMessage::Route(route.clone()))
        }
        _ => return Err(malformed("not a discovery message")),
    };
    let sign = match lookup
        .key_listed(from, &p.by.key_id, Some(&p.by.kel_hash))
        .map_err(|_| InboxError::Signer)?
    {
        KeyListing::Valid { sign } => sign,
        _ => return Err(InboxError::Signer),
    };
    if lookup
        .revocation(from, &p.by.key_id)
        .map_err(|_| InboxError::Signer)?
        != Revocation::None
    {
        return Err(InboxError::Signer);
    }
    let sig = decode_proof_value(&p.sig).ok_or(InboxError::Signature)?;
    let signed = WipedJson(json!({ "to": p.to, "body": p.body, "sentAt": p.sent_at, "by": p.by }));
    if !verify_secret_signed(INBOX_DOMAIN, signed, &sign, &sig) {
        return Err(InboxError::Signature);
    }
    Ok(message)
}
