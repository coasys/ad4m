//! Key statements: what a device key signs to log in to an executor, or to renew the session it
//! got there (`user.loginWithKey`, `user.renewSession`). The shape is the executor's `KeyStatement`
//! (`rust-executor/src/identity/types.rs`), signed as `signing_bytes("coasys:session", statement)`.
//!
//! The same statement as the phone's (`ad4m-phone-custody/src/session.rs`): `tests/origin_vectors.json`
//! of that crate holds this `origin_of` and the phone's to the same answers.

use ad4m_identity_core::{signing_bytes, SESSION_DOMAIN};
use ed25519_dalek::SigningKey;
use serde::{Deserialize, Serialize};

use crate::error::{invalid, Error};

/// What a statement asks for.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum SessionPurpose {
    /// A new session.
    Login,
    /// One more hour for the session `grant` names.
    Renew,
}

/// What the caller supplies of a statement. The identity, the key and the time are the browser's.
#[derive(Clone, Debug, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct SessionRequest {
    pub purpose: SessionPurpose,
    /// The executor's DID, from `user.sessionChallenge`.
    pub executor: String,
    /// The URL the page dials (`https://host[:port][/path]`, or `ws(s)://`). The statement names
    /// its origin; the executor accepts only an origin it answers at.
    pub url: String,
    /// The challenge from `user.sessionChallenge`: 32 bytes, base64url without padding.
    pub challenge: String,
    /// The grant id a renewal renews; none for a login.
    #[serde(default)]
    pub grant: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(tag = "kind", rename_all = "lowercase")]
enum SessionClient {
    Native,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct KeyStatement {
    v: u8,
    purpose: SessionPurpose,
    scid: String,
    key: String,
    executor: String,
    audience: String,
    challenge: String,
    client: SessionClient,
    #[serde(skip_serializing_if = "Option::is_none")]
    grant: Option<String>,
    issued_at: u64,
}

/// `{statement, sig}`.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct SignedKeyStatement {
    pub statement: KeyStatement,
    pub sig: String,
}

/// The statement for `request`, by the device key `key` of the identity `did`, at `now` (unix
/// seconds). The statement's `scid` field carries the DID, as the executor reads it.
pub fn statement(
    request: &SessionRequest,
    did: &str,
    key: &str,
    now: u64,
) -> Result<KeyStatement, Error> {
    match (request.purpose, &request.grant) {
        (SessionPurpose::Login, Some(_)) => return Err(invalid("a login names no grant")),
        (SessionPurpose::Renew, None) => return Err(invalid("a renewal names its grant")),
        (SessionPurpose::Renew, Some(g)) if g.is_empty() => {
            return Err(invalid("a renewal names its grant"))
        }
        _ => {}
    }
    if !request.executor.starts_with("did:") {
        return Err(invalid("the executor is the DID sessionChallenge answered"));
    }
    if !is_challenge(&request.challenge) {
        return Err(invalid(
            "the challenge is 32 bytes of base64url, as sessionChallenge answers it",
        ));
    }
    Ok(KeyStatement {
        v: 1,
        purpose: request.purpose,
        scid: did.to_string(),
        key: key.to_string(),
        executor: request.executor.clone(),
        audience: origin_of(&request.url)?,
        challenge: request.challenge.clone(),
        client: SessionClient::Native,
        grant: request.grant.clone(),
        issued_at: now,
    })
}

/// The statement and the device key's signature, a proof value (`z` + base58btc).
pub fn sign(statement: KeyStatement, key: &SigningKey) -> Result<SignedKeyStatement, Error> {
    let bytes = signing_bytes(SESSION_DOMAIN, &statement).map_err(|e| invalid(e.to_string()))?;
    let sig = ed25519_dalek::Signer::sign(key, &bytes).to_bytes();
    Ok(SignedKeyStatement {
        statement,
        sig: ad4m_hash_chain::encode_proof_value(&sig),
    })
}

fn is_challenge(text: &str) -> bool {
    use base64::engine::general_purpose::URL_SAFE_NO_PAD;
    use base64::Engine;
    text.len() == 43 && URL_SAFE_NO_PAD.decode(text).is_ok_and(|b| b.len() == 32)
}

/// The longest host DNS allows.
const MAX_HOST: usize = 253;

/// `a-z`, digits, `.`, `-` and `_` (a name or an IPv4 address), or a bracketed IPv6 address. The
/// host is already lowercase.
fn is_plain_host(host: &str) -> bool {
    match host.strip_prefix('[') {
        Some(inner) => inner.strip_suffix(']').is_some_and(|v6| {
            !v6.is_empty()
                && v6
                    .bytes()
                    .all(|b| b.is_ascii_hexdigit() || b == b':' || b == b'.')
        }),
        None => host.bytes().all(|b| {
            b.is_ascii_lowercase() || b.is_ascii_digit() || matches!(b, b'.' | b'-' | b'_')
        }),
    }
}

/// 1 to 5 digits, no leading zero, at most 65535: one spelling per port.
fn is_canonical_port(port: &str) -> bool {
    !port.is_empty()
        && port.len() <= 5
        && !port.starts_with('0')
        && port.bytes().all(|b| b.is_ascii_digit())
        && port.parse::<u32>().is_ok_and(|p| p <= 65535)
}

/// `scheme://host[:port]` of `url`: `ws`/`wss` as `http`/`https`, the host lowercase, a default
/// port left out. The executor normalises the same way (`key_login::normalise_origin`).
pub fn origin_of(url: &str) -> Result<String, Error> {
    let not = |why: &str| invalid(format!("{url} is not an http(s) or ws(s) URL: {why}"));
    let (scheme, rest) = url
        .trim()
        .split_once("://")
        .ok_or_else(|| not("no scheme"))?;
    let (scheme, default_port) = match scheme.to_ascii_lowercase().as_str() {
        "http" | "ws" => ("http", "80"),
        "https" | "wss" => ("https", "443"),
        _ => return Err(not("the scheme is not http, https, ws or wss")),
    };
    let authority = rest.split(['/', '?', '#']).next().unwrap_or_default();
    if authority.is_empty() {
        return Err(not("no host"));
    }
    if authority.contains('@') {
        return Err(not("credentials in the URL"));
    }
    // One spelling per host: a non-ASCII host is refused (an internationalised name is given in
    // its punycode form), as is anything that is not a plain DNS name, an IPv4 address or a
    // bracketed IPv6 address.
    if !authority.is_ascii() {
        return Err(not("the host is not ASCII; use its punycode (xn--) form"));
    }
    let authority = authority.to_ascii_lowercase();
    // An IPv6 host is bracketed, so the port is what follows `]:`.
    let (host, port) = match authority.rfind(':') {
        Some(i) if !authority[i..].contains(']') => (&authority[..i], Some(&authority[i + 1..])),
        _ => (authority.as_str(), None),
    };
    if host.is_empty() {
        return Err(not("no host"));
    }
    if host.len() > MAX_HOST || !is_plain_host(host) {
        return Err(not("the host is not a plain name or address"));
    }
    match port {
        Some(p) if !is_canonical_port(p) => Err(not("the port is not a number")),
        Some(p) if p != default_port => Ok(format!("{scheme}://{host}:{p}")),
        _ => Ok(format!("{scheme}://{host}")),
    }
}
