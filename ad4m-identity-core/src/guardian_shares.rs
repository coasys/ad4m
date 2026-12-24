//! The guardians' shares of the guardians key: the way a guardian recovery restores the whole
//! private record.
//!
//! The private record has one entry, `"guardians"`, wrapped to a guardians key that exists only
//! as shares. When a person sets a guardian policy, their client makes a fresh X25519 key pair,
//! splits its 32-byte secret into one Shamir share per guardian (any `threshold` shares rebuild
//! it, fewer reveal nothing) and wipes the secret. [`HeldShare`] is the share a guardian keeps
//! in its own private record; [`SealedShare`] is the share on its way, sealed to one reader.
//!
//! The split uses the `vsss-rs` crate (GF(2^8) Shamir, constant time). A share is the share
//! number (one byte, 1 to 255) followed by the 32 value bytes: [`SHARE_LEN`] bytes. Threshold 1
//! needs no polynomial: every share is the number 1 followed by the secret.
//!
//! Shamir shares carry no integrity: a wrong share rebuilds a wrong secret and says nothing.
//! [`combine_secret`] therefore checks that the rebuilt secret has the public half the record
//! names. Every share is bound to the policy it was made for: [`SealedShare::open`] refuses a
//! share whose policy hash is not the expected one, and the header is the AAD of the seal.
//!
//! A [`SealedShare`] is a hybrid envelope. A random 32-byte key is sealed (HPKE, `info` of
//! [`wrap_info`] of the label scid) to the reader's `enc` key, and the share is encrypted under
//! it with XChaCha20-Poly1305. The sealed key has the shape of a record key, so a guardian
//! whose device key lives in an executor's wallet opens it with the executor's
//! `identity.unwrapRecordKey` and never hands out its secret.

use std::collections::BTreeMap;

use ad4m_hash_chain::{canonical_json, Multikey};
use base64::Engine;
use chacha20poly1305::aead::{Aead, KeyInit, Payload};
use chacha20poly1305::{XChaCha20Poly1305, XNonce};
use rand_core::{CryptoRng, RngCore};
use serde::{Deserialize, Serialize};
use serde_json::json;
use vsss_rs::Gf256;
use zeroize::Zeroizing;

use crate::keys::{x25519_multikey_of, X25519Secret};
use crate::record::{unwrap_key, wrap_info, RECORD_KEY_LEN};
use crate::seal::{self, b64};

/// Bytes of one share: the share number, then the 32 bytes of the secret's share.
pub const SHARE_LEN: usize = 33;
/// The most shares one split makes: a share number is one byte.
pub const MAX_SHARES: usize = 255;
/// The domain of a sealed share's header, the first part of its AAD.
pub const SHARE_DOMAIN: &str = "coasys:guardian-share";

const NONCE_LEN: usize = 24;

/// Why a share cannot be made, sealed, opened or combined.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum ShareError {
    #[error("the threshold must be at least 1 and at most the number of shares, and at most {MAX_SHARES} shares")]
    Threshold,
    #[error("the share does not split")]
    Split,
    #[error("the recipient key is not an X25519 key")]
    Recipient,
    #[error("the share does not open")]
    Open,
    #[error("the share is for another policy")]
    WrongPolicy,
    #[error("the share is malformed")]
    Malformed,
    #[error("{have} shares are fewer than the threshold {need}")]
    TooFew { have: usize, need: usize },
    #[error("two shares have the same number")]
    Duplicate,
    #[error("the shares do not rebuild the guardians key")]
    WrongKey,
}

/// The share a guardian keeps in its own private record: the owner it guards, the policy hash
/// the share was made for (the log's guard commitment), the threshold and the share, base64url.
/// The record is encrypted, so the share is never in the clear at rest.
#[derive(Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct HeldShare {
    pub for_did: String,
    pub policy_hash: String,
    pub threshold: u8,
    pub share: String,
}

impl std::fmt::Debug for HeldShare {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("HeldShare")
            .field("for_did", &self.for_did)
            .field("policy_hash", &self.policy_hash)
            .field("threshold", &self.threshold)
            .field("share", &"<redacted>")
            .finish()
    }
}

impl HeldShare {
    /// A held share of `owner_did`'s policy `policy_hash` from the share bytes.
    pub fn new(owner_did: &str, policy_hash: &str, threshold: u8, share: &[u8]) -> Self {
        Self {
            for_did: owner_did.to_string(),
            policy_hash: policy_hash.to_string(),
            threshold,
            share: b64().encode(share),
        }
    }

    /// The share bytes, wiped when dropped.
    pub fn bytes(&self) -> Result<Zeroizing<Vec<u8>>, ShareError> {
        let bytes = Zeroizing::new(
            b64()
                .decode(&self.share)
                .map_err(|_| ShareError::Malformed)?,
        );
        if bytes.len() != SHARE_LEN || bytes[0] == 0 {
            return Err(ShareError::Malformed);
        }
        Ok(bytes)
    }
}

/// Splits `secret` into `limit` shares, any `threshold` of which rebuild it.
pub fn split_secret<R: CryptoRng + RngCore>(
    secret: &X25519Secret,
    threshold: usize,
    limit: usize,
    rng: &mut R,
) -> Result<Vec<Zeroizing<Vec<u8>>>, ShareError> {
    if threshold == 0 || threshold > limit || limit > MAX_SHARES {
        return Err(ShareError::Threshold);
    }
    let bytes = Zeroizing::new(secret.to_bytes());
    if threshold == 1 {
        return Ok((0..limit)
            .map(|_| {
                let mut share = Zeroizing::new(vec![1u8]);
                share.extend_from_slice(bytes.as_ref());
                share
            })
            .collect());
    }
    let shares = Gf256::split_array(threshold, limit, bytes.as_ref(), &mut *rng)
        .map_err(|_| ShareError::Split)?;
    Ok(shares.into_iter().map(Zeroizing::new).collect())
}

/// Rebuilds the secret from `shares` (each [`SHARE_LEN`] bytes) of a split with `threshold`,
/// and checks that its public half is `expected_key`.
pub fn combine_secret(
    shares: &[Zeroizing<Vec<u8>>],
    threshold: usize,
    expected_key: &str,
) -> Result<X25519Secret, ShareError> {
    if threshold == 0 {
        return Err(ShareError::Threshold);
    }
    if shares.len() < threshold {
        return Err(ShareError::TooFew {
            have: shares.len(),
            need: threshold,
        });
    }
    if shares.iter().any(|s| s.len() != SHARE_LEN || s[0] == 0) {
        return Err(ShareError::Malformed);
    }
    let used = &shares[..threshold];
    for (i, a) in used.iter().enumerate() {
        if used[..i].iter().any(|b| b[0] == a[0]) {
            return Err(ShareError::Duplicate);
        }
    }
    let secret = if threshold == 1 {
        Zeroizing::new(used[0][1..].to_vec())
    } else {
        let plain: Vec<Vec<u8>> = used.iter().map(|s| s.to_vec()).collect();
        let plain = Zeroizing::new(plain.concat());
        let chunks: Vec<Vec<u8>> = plain.chunks(SHARE_LEN).map(<[u8]>::to_vec).collect();
        let rebuilt = Gf256::combine_array(&chunks).map_err(|_| ShareError::Malformed)?;
        Zeroizing::new(rebuilt)
    };
    let bytes: [u8; 32] = secret
        .as_slice()
        .try_into()
        .map_err(|_| ShareError::Malformed)?;
    let secret = X25519Secret::from(bytes);
    if x25519_multikey_of(&secret) != expected_key {
        return Err(ShareError::WrongKey);
    }
    Ok(secret)
}

/// Who a [`SealedShare`] is between and what it is for. The header is the AAD of the seal.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct ShareHeader {
    /// The scid of the person whose guardians key the share belongs to.
    pub owner: String,
    /// The scid of the guardian the share belongs to.
    pub guardian: String,
    /// The scid that the sealed key's `info` names: the guardian's for the share on its way to
    /// the guardian, the owner's for the share on its way to a recovering device.
    pub label: String,
    /// The hash of the policy the share was made for (the log's guard commitment).
    pub policy_hash: String,
    pub threshold: u8,
}

/// A share sealed to one reader.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct SealedShare {
    pub header: ShareHeader,
    /// The random key of the ciphertext, sealed to the reader like a record key (`info` of
    /// [`wrap_info`] of `header.label`).
    pub wrapped: String,
    pub nonce: String,
    pub ciphertext: String,
}

fn header_aad(header: &ShareHeader) -> Result<Vec<u8>, ShareError> {
    let value = json!({ "domain": SHARE_DOMAIN, "header": header });
    canonical_json(&value)
        .map(String::into_bytes)
        .map_err(|_| ShareError::Malformed)
}

impl SealedShare {
    /// Seals `share` to the X25519 key `to_enc` under `header`.
    pub fn seal<R: CryptoRng + RngCore>(
        header: ShareHeader,
        share: &[u8],
        to_enc: &Multikey,
        rng: &mut R,
    ) -> Result<Self, ShareError> {
        if share.len() != SHARE_LEN {
            return Err(ShareError::Malformed);
        }
        let mut key = Zeroizing::new([0u8; RECORD_KEY_LEN]);
        rng.fill_bytes(key.as_mut());
        let mut nonce = [0u8; NONCE_LEN];
        rng.fill_bytes(&mut nonce);
        let aad = header_aad(&header)?;
        let ciphertext = XChaCha20Poly1305::new(key.as_ref().into())
            .encrypt(
                XNonce::from_slice(&nonce),
                Payload {
                    msg: share,
                    aad: &aad,
                },
            )
            .map_err(|_| ShareError::Open)?;
        let wrapped = seal::seal(to_enc, &wrap_info(&header.label), key.as_ref(), rng)
            .map_err(|_| ShareError::Recipient)?;
        Ok(Self {
            header,
            wrapped,
            nonce: bs58::encode(nonce).into_string(),
            ciphertext: b64().encode(ciphertext),
        })
    }

    /// The share, opened with the reader's X25519 `secret`. `policy_hash` is the hash the
    /// caller expects: a share made for another policy is refused.
    pub fn open(
        &self,
        secret: &X25519Secret,
        policy_hash: &str,
    ) -> Result<Zeroizing<Vec<u8>>, ShareError> {
        let key =
            unwrap_key(&self.wrapped, &self.header.label, secret).map_err(|_| ShareError::Open)?;
        self.open_with_key(&key, policy_hash)
    }

    /// The share, opened with the 32-byte key that [`unwrap_key`] (or an executor's
    /// `identity.unwrapRecordKey`) gave for [`Self::wrapped`].
    pub fn open_with_key(
        &self,
        key: &[u8; RECORD_KEY_LEN],
        policy_hash: &str,
    ) -> Result<Zeroizing<Vec<u8>>, ShareError> {
        if self.header.policy_hash != policy_hash {
            return Err(ShareError::WrongPolicy);
        }
        let nonce = bs58::decode(&self.nonce)
            .into_vec()
            .ok()
            .filter(|n| n.len() == NONCE_LEN)
            .ok_or(ShareError::Malformed)?;
        let ciphertext = b64()
            .decode(&self.ciphertext)
            .map_err(|_| ShareError::Malformed)?;
        let aad = header_aad(&self.header)?;
        let plain = XChaCha20Poly1305::new(key.into())
            .decrypt(
                XNonce::from_slice(&nonce),
                Payload {
                    msg: &ciphertext,
                    aad: &aad,
                },
            )
            .map_err(|_| ShareError::Open)?;
        let plain = Zeroizing::new(plain);
        if plain.len() != SHARE_LEN || plain[0] == 0 {
            return Err(ShareError::Malformed);
        }
        Ok(plain)
    }
}

/// The shares of one split, by guardian DID: the guardian's share sealed to each of the
/// guardian's device keys that the guardian's log lists, so any of its devices opens it.
pub type SealedShares = BTreeMap<String, Vec<SealedShare>>;

#[cfg(test)]
mod tests {
    use super::*;
    use rand_core::OsRng;

    fn secret() -> X25519Secret {
        X25519Secret::random_from_rng(OsRng)
    }

    #[test]
    fn threshold_shares_rebuild_and_fewer_do_not() {
        let s = secret();
        let key = x25519_multikey_of(&s);
        let shares = split_secret(&s, 3, 5, &mut OsRng).unwrap();
        assert_eq!(shares.len(), 5);
        assert!(shares.iter().all(|x| x.len() == SHARE_LEN));
        let back = combine_secret(
            &[shares[4].clone(), shares[0].clone(), shares[2].clone()],
            3,
            &key,
        )
        .unwrap();
        assert_eq!(back.to_bytes(), s.to_bytes());
        assert_eq!(
            combine_secret(&shares[..2], 3, &key).err().unwrap(),
            ShareError::TooFew { have: 2, need: 3 }
        );
        // Two shares combined as if the threshold were two give a wrong secret, which the
        // public-key check refuses.
        assert_eq!(
            combine_secret(&shares[..2], 2, &key).err().unwrap(),
            ShareError::WrongKey
        );
    }

    #[test]
    fn threshold_one_and_duplicates() {
        let s = secret();
        let key = x25519_multikey_of(&s);
        let shares = split_secret(&s, 1, 2, &mut OsRng).unwrap();
        assert_eq!(
            combine_secret(&shares[1..], 1, &key).unwrap().to_bytes(),
            s.to_bytes()
        );
        let shares = split_secret(&s, 2, 3, &mut OsRng).unwrap();
        assert_eq!(
            combine_secret(&[shares[0].clone(), shares[0].clone()], 2, &key)
                .err()
                .unwrap(),
            ShareError::Duplicate
        );
        assert_eq!(
            split_secret(&s, 4, 3, &mut OsRng).unwrap_err(),
            ShareError::Threshold
        );
        assert_eq!(
            split_secret(&s, 0, 3, &mut OsRng).unwrap_err(),
            ShareError::Threshold
        );
    }

    #[test]
    fn a_wrong_key_is_refused() {
        let s = secret();
        let shares = split_secret(&s, 2, 3, &mut OsRng).unwrap();
        let other = x25519_multikey_of(&secret());
        assert_eq!(
            combine_secret(&shares[..2], 2, &other).err().unwrap(),
            ShareError::WrongKey
        );
    }

    fn header(label: &str, policy: &str) -> ShareHeader {
        ShareHeader {
            owner: "owner".into(),
            guardian: "guardian".into(),
            label: label.into(),
            policy_hash: policy.into(),
            threshold: 2,
        }
    }

    #[test]
    fn a_sealed_share_opens_for_its_reader_and_policy_only() {
        let reader = secret();
        let to = x25519_multikey_of(&reader);
        let shares = split_secret(&secret(), 2, 3, &mut OsRng).unwrap();
        let sealed =
            SealedShare::seal(header("guardian", "p1"), &shares[0], &to, &mut OsRng).unwrap();
        assert_eq!(
            sealed.open(&reader, "p1").unwrap().as_slice(),
            shares[0].as_slice()
        );
        assert_eq!(
            sealed.open(&reader, "p2").unwrap_err(),
            ShareError::WrongPolicy
        );
        assert_eq!(sealed.open(&secret(), "p1").unwrap_err(), ShareError::Open);
        // The header is bound: another policy in the header does not open even with the
        // matching expectation.
        let mut moved = sealed.clone();
        moved.header.policy_hash = "p2".into();
        assert_eq!(moved.open(&reader, "p2").unwrap_err(), ShareError::Open);
        let mut moved = sealed.clone();
        moved.header.guardian = "other".into();
        assert_eq!(moved.open(&reader, "p1").unwrap_err(), ShareError::Open);
    }

    #[test]
    fn a_held_share_round_trips_and_hides_in_debug() {
        let shares = split_secret(&secret(), 2, 3, &mut OsRng).unwrap();
        let held = HeldShare::new("did:scid:coasys:1:x", "p", 2, &shares[1]);
        assert_eq!(held.bytes().unwrap().as_slice(), shares[1].as_slice());
        assert!(!format!("{held:?}").contains(&held.share));
        let json = serde_json::to_string(&held).unwrap();
        assert_eq!(serde_json::from_str::<HeldShare>(&json).unwrap(), held);
    }
}
