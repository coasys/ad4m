//! The relationship credential (VRC): two people sign that they know each other.
//!
//! A VRC holds the terms of one relationship and two signatures, one by a device key of each
//! identity. It is not a claim of one side: it exists only when both keys signed the same terms,
//! so neither side can make one alone, and neither side can show one the other did not sign.
//!
//! **The terms.** [`VrcTerms`] names both identities (`a` is the lower DID, so the order is not a
//! choice), the key of each end, the log head each end signed at (`kel_a`, `kel_b`), a free
//! `context` text, the time `issued_ms` and a `nonce` both ends signed. Both signatures cover
//! the same bytes, [`vrc_signing_bytes`] (domain `coasys:vrc`), so a signature of one VRC fits no
//! other: not another nonce, not another partner, not the other end.
//!
//! **The check.** [`check_vrc`] reads the logs only through [`LogLookup`]. It asks, for each end,
//! whether the key was a standing device key at the log head the end named, whether the log later
//! revoked it, and from when. A log carries no clock, so a revoke without `since` counts as
//! "from before now", and the check refuses the VRC. A log the caller does not hold is a named
//! error, never a pass.
//!
//! **What the check cannot see.** `issued_ms` is part of what the key holder signs. A thief of a
//! key that the person revoked "since" some time can sign terms with an earlier `issued_ms`. The
//! anchor limits this: the thief needs a log head from before the revoke. The check does not
//! close the case.

#[cfg(feature = "build")]
use ad4m_hash_chain::encode_proof_value;
use ad4m_hash_chain::{decode_proof_value, hash_bytes, Hash};
use serde::{Deserialize, Serialize};

use crate::domain::{signing_bytes, verify_signed, DomainError};
use crate::lookup::{KeyListing, LogLookup, LookupError, Revocation};
use crate::DID_PREFIX;

/// The signing domain of relationship credentials.
pub const VRC_DOMAIN: &str = "coasys:vrc";
/// The longest `context`, in bytes.
pub const CONTEXT_MAX: usize = 128;
/// The bytes of a nonce; it is base58btc text.
pub const NONCE_LEN: usize = 16;
/// How far in the future `issued_ms` may lie, in ms.
pub const FUTURE_SLACK_MS: u64 = 5 * 60 * 1000;

/// Whether `text` is a nonce: base58btc of [`NONCE_LEN`] bytes. The text is bounded before it is
/// decoded: 16 bytes take at most 22 base58 characters.
pub fn is_nonce(text: &str) -> bool {
    text.len() <= 22
        && bs58::decode(text)
            .into_vec()
            .is_ok_and(|b| b.len() == NONCE_LEN)
}

/// One end of a VRC.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum End {
    A,
    B,
}

impl End {
    pub fn other(self) -> End {
        match self {
            End::A => End::B,
            End::B => End::A,
        }
    }
}

impl std::fmt::Display for End {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            End::A => "a",
            End::B => "b",
        })
    }
}

/// What both ends sign. The key ids and the log heads are in it, so a signature names the
/// key and the log position it was made at.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct VrcTerms {
    /// The lower DID of the two.
    pub a: String,
    pub b: String,
    pub context: String,
    pub issued_ms: u64,
    /// 16 random bytes, base58btc: one exchange, one nonce.
    pub nonce: String,
    pub key_a: String,
    pub key_b: String,
    /// The event hash of the head of the log of `a` that its end signed at.
    pub kel_a: Hash,
    pub kel_b: Hash,
}

/// One end's signature.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct SignedBy {
    /// The device key id in the log of the end's DID.
    pub key_id: String,
    /// The log head the end signed at.
    pub kel_hash: Hash,
    /// `z` + base58btc of the 64-byte signature of [`vrc_signing_bytes`].
    pub sig: String,
}

/// A relationship credential.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Vrc {
    /// The hash of the signing bytes: both ends and the store name the VRC by it.
    pub id: Hash,
    pub a: String,
    pub b: String,
    pub context: String,
    pub issued_ms: u64,
    pub nonce: String,
    pub sig_a: SignedBy,
    pub sig_b: SignedBy,
}

/// One end's half of a VRC, sent to the other end to sign.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct VrcProposal {
    pub terms: VrcTerms,
    /// The end the proposer signed as.
    pub end: End,
    /// The proposer's signature (a proof value).
    pub sig: String,
}

/// Why a VRC or a proposal does not stand.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum VrcError {
    #[error("the credential is malformed: {0}")]
    Malformed(&'static str),
    #[error("`a` must be the lower DID of the two")]
    Order,
    #[error("the id does not match the terms")]
    IdMismatch,
    #[error("the credential is issued in the future")]
    FromTheFuture,
    #[error("the signature of end {end} does not verify")]
    BadSignature { end: End },
    #[error("the key of end {end} was revoked when it signed")]
    KeyRevoked { end: End },
    #[error("the key of end {end} was unlinked when it signed")]
    KeyUnlinked { end: End },
    #[error("the log of end {end} does not list the key as a standing device key")]
    KeyUnlisted { end: End },
    #[error("no log of end {end} is available, so its key cannot be checked")]
    LogUnavailable { end: End },
    #[error("the log head end {end} signed at is not in its log")]
    UnknownAnchor { end: End },
    #[error("the key of end {end} was revoked later, from before the credential was issued")]
    KeyRevokedSince { end: End, since: Option<u64> },
    #[error("{0}")]
    Domain(DomainError),
}

impl From<DomainError> for VrcError {
    fn from(e: DomainError) -> Self {
        VrcError::Domain(e)
    }
}

impl VrcTerms {
    /// The signing bytes of these terms ([`vrc_signing_bytes`]).
    pub fn signing_bytes(&self) -> Result<Vec<u8>, VrcError> {
        Ok(signing_bytes(VRC_DOMAIN, self)?)
    }

    /// The id of the credential these terms make.
    pub fn id(&self) -> Result<Hash, VrcError> {
        Ok(hash_bytes(&self.signing_bytes()?))
    }

    /// The DID of one end.
    pub fn did(&self, end: End) -> &str {
        match end {
            End::A => &self.a,
            End::B => &self.b,
        }
    }

    pub fn key_id(&self, end: End) -> &str {
        match end {
            End::A => &self.key_a,
            End::B => &self.key_b,
        }
    }

    pub fn kel(&self, end: End) -> &Hash {
        match end {
            End::A => &self.kel_a,
            End::B => &self.kel_b,
        }
    }

    /// The end of `did`, if it is one of the two.
    pub fn end_of(&self, did: &str) -> Option<End> {
        if self.a == did {
            Some(End::A)
        } else if self.b == did {
            Some(End::B)
        } else {
            None
        }
    }

    /// The structural rules: the order of the DIDs, the shapes, the clock.
    pub fn check_shape(&self, now_ms: u64) -> Result<(), VrcError> {
        for did in [&self.a, &self.b] {
            if !did.starts_with(DID_PREFIX) || did.len() > 128 {
                return Err(VrcError::Malformed("a DID is not a did:scid:coasys:1 DID"));
            }
        }
        if self.a >= self.b {
            return Err(VrcError::Order);
        }
        for id in [&self.key_a, &self.key_b] {
            if !id.starts_with('d') || id.len() > 16 {
                return Err(VrcError::Malformed("a key id is not a device key id"));
            }
        }
        if self.context.is_empty() || self.context.len() > CONTEXT_MAX {
            return Err(VrcError::Malformed("the context is empty or too long"));
        }
        if !is_nonce(&self.nonce) {
            return Err(VrcError::Malformed(
                "the nonce is not 16 bytes of base58btc",
            ));
        }
        if self.issued_ms > now_ms.saturating_add(FUTURE_SLACK_MS) {
            return Err(VrcError::FromTheFuture);
        }
        Ok(())
    }
}

impl Vrc {
    /// The terms the two signatures cover.
    pub fn terms(&self) -> VrcTerms {
        VrcTerms {
            a: self.a.clone(),
            b: self.b.clone(),
            context: self.context.clone(),
            issued_ms: self.issued_ms,
            nonce: self.nonce.clone(),
            key_a: self.sig_a.key_id.clone(),
            key_b: self.sig_b.key_id.clone(),
            kel_a: self.sig_a.kel_hash.clone(),
            kel_b: self.sig_b.kel_hash.clone(),
        }
    }

    /// The DID of the other end, for the one that is `me`.
    pub fn partner_of(&self, me: &str) -> Option<&str> {
        match (self.a == me, self.b == me) {
            (true, false) => Some(&self.b),
            (false, true) => Some(&self.a),
            _ => None,
        }
    }

    /// Joins the terms and the two signatures. The ends sign the terms' bytes
    /// ([`vrc_signing_bytes`]); this does not check them ([`check_vrc`] does).
    pub fn from_parts(terms: &VrcTerms, sig_a: String, sig_b: String) -> Result<Vrc, VrcError> {
        Ok(Vrc {
            id: terms.id()?,
            a: terms.a.clone(),
            b: terms.b.clone(),
            context: terms.context.clone(),
            issued_ms: terms.issued_ms,
            nonce: terms.nonce.clone(),
            sig_a: SignedBy {
                key_id: terms.key_a.clone(),
                kel_hash: terms.kel_a.clone(),
                sig: sig_a,
            },
            sig_b: SignedBy {
                key_id: terms.key_b.clone(),
                kel_hash: terms.kel_b.clone(),
                sig: sig_b,
            },
        })
    }
}

/// The bytes both ends sign: `signing_bytes("coasys:vrc", terms)`.
pub fn vrc_signing_bytes(v: &Vrc) -> Result<Vec<u8>, VrcError> {
    v.terms().signing_bytes()
}

/// A device key signs the terms as `end`. The caller has to hold the key `terms` names for `end`.
#[cfg(feature = "build")]
pub fn sign_terms<S: crate::build::Signer>(
    terms: &VrcTerms,
    signer: &S,
) -> Result<String, VrcError> {
    Ok(encode_proof_value(&signer.sign(&terms.signing_bytes()?)))
}

/// The proposal of one end: its half of a VRC.
#[cfg(feature = "build")]
pub fn propose<S: crate::build::Signer>(
    terms: VrcTerms,
    end: End,
    signer: &S,
) -> Result<VrcProposal, VrcError> {
    let sig = sign_terms(&terms, signer)?;
    Ok(VrcProposal { terms, end, sig })
}

/// The log of `end` as the check reads it, with the error mapped to the named ones.
fn lookup_err(end: End, e: LookupError) -> VrcError {
    match e {
        LookupError::NoLog(_) => VrcError::LogUnavailable { end },
        LookupError::UnknownHead(_) => VrcError::UnknownAnchor { end },
        LookupError::Failed(_) => VrcError::LogUnavailable { end },
    }
}

/// One end: the key stood at the head it signed at, the signature verifies, and the log did not
/// revoke the key from a time at or before `issued_ms`.
fn check_end<L: LogLookup + ?Sized>(
    terms: &VrcTerms,
    end: End,
    sig: &str,
    lookup: &L,
) -> Result<(), VrcError> {
    let did = terms.did(end);
    let key_id = terms.key_id(end);
    let listing = lookup
        .key_listed(did, key_id, Some(terms.kel(end)))
        .map_err(|e| lookup_err(end, e))?;
    let (sign, revoked_later) = match listing {
        KeyListing::Valid {
            sign,
            revoked_later,
            ..
        } => (sign, revoked_later),
        KeyListing::Revoked => return Err(VrcError::KeyRevoked { end }),
        KeyListing::Unlinked => return Err(VrcError::KeyUnlinked { end }),
        KeyListing::Unlisted => return Err(VrcError::KeyUnlisted { end }),
    };
    let sig_bytes = decode_proof_value(sig).ok_or(VrcError::BadSignature { end })?;
    if !verify_signed(VRC_DOMAIN, terms, &sign, &sig_bytes) {
        return Err(VrcError::BadSignature { end });
    }
    match revoked_later {
        Revocation::None => Ok(()),
        Revocation::Since(since) if since > terms.issued_ms => Ok(()),
        Revocation::Since(since) => Err(VrcError::KeyRevokedSince {
            end,
            since: Some(since),
        }),
        Revocation::Unspecified => Err(VrcError::KeyRevokedSince { end, since: None }),
    }
}

/// Checks a credential: both signatures over the same terms, both keys standing in their logs at
/// the heads they signed at, neither revoked from before `issued_ms`. `now_ms` bounds
/// `issued_ms` from above.
pub fn check_vrc<L: LogLookup + ?Sized>(v: &Vrc, lookup: &L, now_ms: u64) -> Result<(), VrcError> {
    let terms = v.terms();
    terms.check_shape(now_ms)?;
    if terms.id()? != v.id {
        return Err(VrcError::IdMismatch);
    }
    check_end(&terms, End::A, &v.sig_a.sig, lookup)?;
    check_end(&terms, End::B, &v.sig_b.sig, lookup)
}

/// Checks a proposal: the terms are well formed and the proposer's end holds. The other end has
/// not signed yet, so only the proposer's key is read.
pub fn check_proposal<L: LogLookup + ?Sized>(
    p: &VrcProposal,
    lookup: &L,
    now_ms: u64,
) -> Result<(), VrcError> {
    p.terms.check_shape(now_ms)?;
    check_end(&p.terms, p.end, &p.sig, lookup)
}

/// The accepting end joins a checked proposal and its own signature into the credential.
/// `sig` is the accepter's signature ([`sign_terms`]) of the same terms.
pub fn accept(p: &VrcProposal, sig: String) -> Result<Vrc, VrcError> {
    match p.end {
        End::A => Vrc::from_parts(&p.terms, p.sig.clone(), sig),
        End::B => Vrc::from_parts(&p.terms, sig, p.sig.clone()),
    }
}
