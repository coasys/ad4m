//! The membrane: how a Coasys service checks that a write comes from an admitted identity
//! (section 18 of `docs-src/identity/did-scid-coasys-1.md`).
//!
//! A write carries two signatures in one header, `X-Coasys-Membrane`:
//!
//! - a [`MembranePass`] `{did, key, exp}`, signed by the identity store's key under
//!   [`MEMBRANE_PASS_DOMAIN`]: this device key belongs to this identity until `exp`. The store
//!   signs it for an identity it admitted, by a vouching note or a proof of work, unless its
//!   `DENY_DIDS` lists the identity (`POST /v1/pass`);
//! - a [`MembraneRequest`] `{aud, method, path, bodyHash, exp}`, signed by the pass's `key`
//!   under [`MEMBRANE_REQUEST_DOMAIN`]: this one write.
//!
//! The header is `base64url(JCS({pass, passSig, req, sig}))`. A service checks both
//! signatures with [`verify_header`]: two Ed25519 verifies against the store keys of its
//! universe's seed, no call to the store and no state. A stolen pass is useless without the
//! device key, and a request for one `aud` fails at any other service.

use ad4m_hash_chain::{
    canonical_json, decode_proof_value, encode_proof_value, hash_bytes, Hash, Multikey,
};
use base64::Engine;
use serde::{Deserialize, Serialize};

use crate::domain::{
    signing_bytes, verify_signed, DomainError, MEMBRANE_PASS_DOMAIN, MEMBRANE_REQUEST_DOMAIN,
};
use crate::scid_of;

/// The header that carries a membrane header.
pub const MEMBRANE_HEADER: &str = "x-coasys-membrane";
/// A pass expires at most this long after the store makes it.
pub const PASS_MAX_TTL_S: u64 = 3600;
/// A request expires at most this long after its signer makes it.
pub const REQUEST_MAX_TTL_S: u64 = 120;

/// The store's statement that `key` speaks for the admitted identity `did` until `exp`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MembranePass {
    /// The `did:scid` of the identity.
    pub did: String,
    /// The device key's multikey (`z6Mk…`).
    pub key: Multikey,
    /// Unix seconds.
    pub exp: u64,
}

/// One write, as the pass's key signs it.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct MembraneRequest {
    /// The host name of the service the write is for, with the port when the URL has one.
    pub aud: String,
    /// The HTTP method.
    pub method: String,
    /// The URL path, percent-decoded, without the query.
    pub path: String,
    /// `hash_bytes` of the request body (the hash of no bytes for a request without a body).
    pub body_hash: Hash,
    /// Unix seconds.
    pub exp: u64,
}

/// What the header carries: the pass and the request with their signatures (proof values).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct MembraneHeader {
    pub pass: MembranePass,
    pub pass_sig: String,
    pub req: MembraneRequest,
    pub sig: String,
}

impl MembranePass {
    /// The bytes the store key signs: [`signing_bytes`] under [`MEMBRANE_PASS_DOMAIN`].
    pub fn signing_bytes(&self) -> Result<Vec<u8>, DomainError> {
        signing_bytes(MEMBRANE_PASS_DOMAIN, self)
    }
}

impl MembraneRequest {
    /// The request of a write: `body` is what the client sends (empty for none).
    pub fn new(aud: &str, method: &str, path: &str, body: &[u8], exp: u64) -> Self {
        MembraneRequest {
            aud: aud.to_string(),
            method: method.to_ascii_uppercase(),
            path: path.to_string(),
            body_hash: hash_bytes(body),
            exp,
        }
    }

    /// The bytes the pass's key signs: [`signing_bytes`] under [`MEMBRANE_REQUEST_DOMAIN`].
    pub fn signing_bytes(&self) -> Result<Vec<u8>, DomainError> {
        signing_bytes(MEMBRANE_REQUEST_DOMAIN, self)
    }
}

impl MembraneHeader {
    /// The header value: `base64url(JCS(self))`, without padding.
    pub fn encode(&self) -> Result<String, DomainError> {
        let value = serde_json::to_value(self)
            .map_err(|e| ad4m_hash_chain::CanonError::Serde(e.to_string()))?;
        Ok(base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(canonical_json(&value)?))
    }

    /// Reads a header value. Padded and unpadded base64url are both taken.
    pub fn decode(header: &str) -> Result<Self, MembraneError> {
        let bytes = base64::engine::general_purpose::URL_SAFE_NO_PAD
            .decode(header.trim().trim_end_matches('='))
            .map_err(|_| MembraneError::Malformed("the header is not base64url"))?;
        serde_json::from_slice(&bytes)
            .map_err(|_| MembraneError::Malformed("the header is not a membrane header"))
    }
}

/// A store key's signature of `pass`, for a pass the store makes (`signer` is the store key's
/// signing function: it takes the bytes and answers the 64-byte signature).
pub fn sign_pass(
    pass: &MembranePass,
    sign: impl FnOnce(&[u8]) -> [u8; 64],
) -> Result<String, DomainError> {
    Ok(encode_proof_value(&sign(&pass.signing_bytes()?)))
}

/// The header of one write: `pass` and its signature from the store, `req` signed by the device
/// key (`sign` takes the bytes and answers the 64-byte signature).
pub fn sign_request(
    pass: MembranePass,
    pass_sig: String,
    req: MembraneRequest,
    sign: impl FnOnce(&[u8]) -> [u8; 64],
) -> Result<MembraneHeader, DomainError> {
    let sig = encode_proof_value(&sign(&req.signing_bytes()?));
    Ok(MembraneHeader {
        pass,
        pass_sig,
        req,
        sig,
    })
}

/// Why a service refuses a membrane header. A service answers every one of them
/// `401 membrane-required`; the text says which check failed.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum MembraneError {
    #[error("{0}")]
    Malformed(&'static str),
    #[error("the pass has expired")]
    PassExpired,
    #[error("the pass lasts longer than 1 hour")]
    PassTooLong,
    #[error("the request has expired")]
    RequestExpired,
    #[error("the request lasts longer than 120 seconds")]
    RequestTooLong,
    #[error("the request is for another service")]
    Audience,
    #[error("the request is for another method")]
    Method,
    #[error("the request is for another path")]
    Path,
    #[error("the body does not match bodyHash")]
    Body,
    #[error("the pass is not signed by a store key of this universe")]
    PassSignature,
    #[error("the request is not signed by the pass's key")]
    RequestSignature,
}

impl MembraneError {
    /// The name of the failed check, stable across languages (the vectors pin it).
    pub fn name(&self) -> &'static str {
        match self {
            MembraneError::Malformed(_) => "malformed",
            MembraneError::PassExpired => "pass-expired",
            MembraneError::PassTooLong => "pass-too-long",
            MembraneError::RequestExpired => "request-expired",
            MembraneError::RequestTooLong => "request-too-long",
            MembraneError::Audience => "audience",
            MembraneError::Method => "method",
            MembraneError::Path => "path",
            MembraneError::Body => "body",
            MembraneError::PassSignature => "pass-signature",
            MembraneError::RequestSignature => "request-signature",
        }
    }
}

/// What a service knows about the write it checks.
pub struct Expected<'a> {
    /// The service's own host name (with the port when the URL has one).
    pub aud: &'a str,
    pub method: &'a str,
    /// The path as received, without the query.
    pub path: &'a str,
    pub body: &'a [u8],
    /// Unix seconds.
    pub now: u64,
    /// The store keys of the universe's seed (`identityStore.keys`).
    pub store_keys: &'a [Multikey],
}

/// Checks the header of a write: the request is for this service, method, path and body, the
/// pass and the request have not expired and live no longer than their limits, a store key
/// signed the pass and the pass's key signed the request. Answers the pass: the identity the
/// write is for.
pub fn verify_header(header: &str, expected: &Expected<'_>) -> Result<MembranePass, MembraneError> {
    let MembraneHeader {
        pass,
        pass_sig,
        req,
        sig,
    } = MembraneHeader::decode(header)?;
    if scid_of(&pass.did).is_none() {
        return Err(MembraneError::Malformed("the pass names no did:scid"));
    }
    if pass.exp <= expected.now {
        return Err(MembraneError::PassExpired);
    }
    if pass.exp > expected.now.saturating_add(PASS_MAX_TTL_S) {
        return Err(MembraneError::PassTooLong);
    }
    if req.exp <= expected.now {
        return Err(MembraneError::RequestExpired);
    }
    if req.exp > expected.now.saturating_add(REQUEST_MAX_TTL_S) {
        return Err(MembraneError::RequestTooLong);
    }
    if req.aud != expected.aud {
        return Err(MembraneError::Audience);
    }
    if !req.method.eq_ignore_ascii_case(expected.method) {
        return Err(MembraneError::Method);
    }
    if percent_decode(expected.path).as_deref() != Some(req.path.as_str()) {
        return Err(MembraneError::Path);
    }
    if req.body_hash != hash_bytes(expected.body) {
        return Err(MembraneError::Body);
    }
    let pass_sig = decode_proof_value(&pass_sig)
        .ok_or(MembraneError::Malformed("the pass signature is malformed"))?;
    if !expected
        .store_keys
        .iter()
        .any(|key| verify_signed(MEMBRANE_PASS_DOMAIN, &pass, key, &pass_sig))
    {
        return Err(MembraneError::PassSignature);
    }
    let sig =
        decode_proof_value(&sig).ok_or(MembraneError::Malformed("the signature is malformed"))?;
    if !verify_signed(MEMBRANE_REQUEST_DOMAIN, &req, &pass.key, &sig) {
        return Err(MembraneError::RequestSignature);
    }
    Ok(pass)
}

/// The path with its `%XX` escapes decoded, so a client that escapes a `:` in a DID and one
/// that does not name the same path. `None` for a broken escape or bytes that are not UTF-8.
pub fn percent_decode(path: &str) -> Option<String> {
    let bytes = path.as_bytes();
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'%' {
            let hex = bytes.get(i + 1..i + 3)?;
            if !hex.iter().all(u8::is_ascii_hexdigit) {
                return None;
            }
            out.push(u8::from_str_radix(std::str::from_utf8(hex).ok()?, 16).ok()?);
            i += 3;
        } else {
            out.push(bytes[i]);
            i += 1;
        }
    }
    String::from_utf8(out).ok()
}

#[cfg(test)]
mod tests {
    use ed25519_dalek::{Signer as _, SigningKey};

    use super::*;

    const DID: &str = "did:scid:coasys:1:zQmExample";

    #[test]
    fn percent_decode_names_the_same_path_with_and_without_escapes() {
        assert_eq!(
            percent_decode("/v1/agents/did%3Ascid%3acoasys%3A1%3AQm").as_deref(),
            Some("/v1/agents/did:scid:coasys:1:Qm")
        );
        assert_eq!(percent_decode("/v1/pow").as_deref(), Some("/v1/pow"));
        assert_eq!(percent_decode("/v1/%2"), None);
        assert_eq!(percent_decode("/v1/%+1"), None);
        assert_eq!(percent_decode("/v1/%FF"), None);
    }

    #[test]
    fn a_header_round_trips_through_its_text() {
        let store = SigningKey::from_bytes(&[1; 32]);
        let device = SigningKey::from_bytes(&[2; 32]);
        let pass = MembranePass {
            did: DID.into(),
            key: ad4m_hash_chain::encode_ed25519_multikey(device.verifying_key().as_bytes()),
            exp: 100,
        };
        let pass_sig = sign_pass(&pass, |b| store.sign(b).to_bytes()).unwrap();
        let req = MembraneRequest::new("g.example", "post", "/", b"{}", 50);
        let header = sign_request(pass, pass_sig, req, |b| device.sign(b).to_bytes()).unwrap();
        let text = header.encode().unwrap();
        assert_eq!(MembraneHeader::decode(&text).unwrap(), header);
        assert_eq!(header.req.method, "POST");
    }
}
