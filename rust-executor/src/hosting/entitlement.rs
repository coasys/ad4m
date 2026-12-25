//! The Coasys entitlement token: what a host checks before it serves an account.
//!
//! The platform signs an entitlement for an account: a compact JWS with the header
//! `{"alg":"EdDSA","typ":"coasys-entitlement+jwt","kid":...}`. The `kid` picks an Ed25519 public
//! key from a JWK Set. The payload holds the claims of [`Entitlement`]. A token lives 10 minutes.
//!
//! [`verify_entitlement`] checks a token. It does no I/O and reads no clock: the caller gives
//! `now` (whole seconds since the epoch). `exp` has no leeway. `iat` may be at most
//! `now + skew_secs` ahead.
//!
//! The TypeScript package `@coasys/entitlement` of coasys/platform is the reference. The checks
//! run in the same order there, so both sides give the same [`EntitlementError::kind`] for the
//! same token:
//!
//! 1. Three base64url segments, a header that is a JSON object: else `malformed`.
//! 2. `alg` is `EdDSA`, `typ` is `coasys-entitlement+jwt`, `kid` is text: else `wrong-header`.
//! 3. A key with that `kid` in the set (Ed25519, usable): else `unknown-key`.
//! 4. The payload and the signature are base64url: else `malformed`. The signature is valid:
//!    else `bad-signature`.
//! 5. The payload is a JSON object: else `malformed`.
//! 6. `v` is 1: else `unknown-version`.
//! 7. Every claim has its type: else `malformed`. Then `status` is known: else `unknown-status`.
//! 8. `exp` is after `now`: else `expired`. `iat` is at most `now + skew`: else
//!    `not-yet-valid`.
//!
//! `entitlement-v1.json` in this folder is a copy of
//! `packages/entitlement/fixtures/entitlement-v1.json` in coasys/platform. The tests run every
//! case of it. Both sides must change together: change the file in coasys/platform first, then
//! copy it here.
//!
//! Nothing calls the verifier yet. The provisioning step will call it: the gateway or the node
//! will refuse `host.join` for an account that has no current entitlement.

use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use base64::Engine;
use ed25519_dalek::{Signature, Verifier, VerifyingKey};
use serde::Deserialize;
use serde_json::{Map, Value};

/// The only version this module accepts (claim `v`).
pub const ENTITLEMENT_VERSION: u8 = 1;
/// The JWS header `typ` of an entitlement.
pub const ENTITLEMENT_TYP: &str = "coasys-entitlement+jwt";
/// The only signature algorithm.
pub const ALG: &str = "EdDSA";
/// The clock skew a verifier allows for `iat`, in seconds.
pub const DEFAULT_SKEW_SECS: u64 = 60;

/// The largest integer a JavaScript number holds exactly (2^53 - 1). The platform signs no
/// larger number, so a verifier refuses one.
const MAX_SAFE_INTEGER: u64 = (1 << 53) - 1;

/// Account states. A verifier refuses any other value.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum EntitlementStatus {
    Active,
    PastDue,
    Held,
    Closed,
}

impl EntitlementStatus {
    fn parse(s: &str) -> Option<Self> {
        match s {
            "active" => Some(Self::Active),
            "past_due" => Some(Self::PastDue),
            "held" => Some(Self::Held),
            "closed" => Some(Self::Closed),
            _ => None,
        }
    }

    /// The text of the claim.
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Active => "active",
            Self::PastDue => "past_due",
            Self::Held => "held",
            Self::Closed => "closed",
        }
    }
}

/// What the plan allows. 0 means none.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Limits {
    pub max_spaces: u64,
    pub storage_bytes: u64,
    pub ai_credits_per_period: u64,
}

/// What a valid token says about an account. Times are whole seconds since the epoch (UTC).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Entitlement {
    pub v: u8,
    /// DID of the person.
    pub sub: String,
    pub account_id: String,
    pub plan: String,
    pub executor_tier: String,
    pub status: EntitlementStatus,
    pub limits: Limits,
    /// The id of the newest ledger entry of the account (0 for none).
    pub balance_epoch: u64,
    /// Issued at.
    pub iat: u64,
    /// Expires at. The token is invalid at `exp` and after.
    pub exp: u64,
}

/// Why a token is refused. One variant for each kind of the TypeScript side.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum EntitlementError {
    #[error("malformed: {0}")]
    Malformed(&'static str),
    #[error("wrong-header: {0}")]
    WrongHeader(&'static str),
    #[error("unknown-key")]
    UnknownKey,
    #[error("bad-signature")]
    BadSignature,
    #[error("unknown-version")]
    UnknownVersion,
    #[error("unknown-status: {0}")]
    UnknownStatus(String),
    #[error("expired")]
    Expired,
    #[error("not-yet-valid")]
    NotYetValid,
}

impl EntitlementError {
    /// The kind as the TypeScript side names it.
    pub fn kind(&self) -> &'static str {
        match self {
            Self::Malformed(_) => "malformed",
            Self::WrongHeader(_) => "wrong-header",
            Self::UnknownKey => "unknown-key",
            Self::BadSignature => "bad-signature",
            Self::UnknownVersion => "unknown-version",
            Self::UnknownStatus(_) => "unknown-status",
            Self::Expired => "expired",
            Self::NotYetValid => "not-yet-valid",
        }
    }
}

/// One key of a JWK Set. Other members are ignored.
#[derive(Clone, Debug, Default, Deserialize)]
pub struct Jwk {
    #[serde(default)]
    pub kty: Option<String>,
    #[serde(default)]
    pub crv: Option<String>,
    #[serde(default)]
    pub kid: Option<String>,
    /// The public key, base64url.
    #[serde(default)]
    pub x: Option<String>,
}

/// A JWK Set of public Ed25519 keys (RFC 7517).
#[derive(Clone, Debug, Default, Deserialize)]
pub struct JwkSet {
    pub keys: Vec<Jwk>,
}

/// True for a non-negative integer a JavaScript number holds exactly. A JSON number such as
/// `17.0` or `1e3` counts as the integer, as it does in JavaScript.
fn as_nat(v: Option<&Value>) -> Option<u64> {
    let n = match v? {
        Value::Number(n) => n,
        _ => return None,
    };
    let nat = match n.as_u64() {
        Some(u) => u,
        None => {
            let f = n.as_f64()?;
            if !(f >= 0.0 && f.fract() == 0.0 && f <= MAX_SAFE_INTEGER as f64) {
                return None;
            }
            f as u64
        }
    };
    (nat <= MAX_SAFE_INTEGER).then_some(nat)
}

fn as_text(v: Option<&Value>) -> Option<&str> {
    match v? {
        Value::String(s) if !s.is_empty() => Some(s),
        _ => None,
    }
}

fn decode_json_object(segment: &str) -> Option<Map<String, Value>> {
    let bytes = URL_SAFE_NO_PAD.decode(segment).ok()?;
    let text = std::str::from_utf8(&bytes).ok()?;
    match serde_json::from_str::<Value>(text).ok()? {
        Value::Object(map) => Some(map),
        _ => None,
    }
}

/// Checks a token and returns its entitlement.
///
/// `now` is whole seconds since the epoch. `keys` holds the public keys of the platform; the
/// `kid` of the token picks one. `skew_secs` is the leeway for `iat` ([`DEFAULT_SKEW_SECS`]).
/// The order of the checks is in the module doc.
pub fn verify_entitlement(
    token: &str,
    keys: &JwkSet,
    now: u64,
    skew_secs: u64,
) -> Result<Entitlement, EntitlementError> {
    use EntitlementError as E;

    // 1. Three non-empty segments of `[A-Za-z0-9_-]`.
    let segments: Vec<&str> = token.split('.').collect();
    let word = |c: char| c.is_ascii_alphanumeric() || c == '_' || c == '-';
    if segments.len() != 3
        || segments
            .iter()
            .any(|s| s.is_empty() || !s.chars().all(word))
    {
        return Err(E::Malformed("segments"));
    }
    let header = decode_json_object(segments[0]).ok_or(E::Malformed("header"))?;

    // 2.
    if header.get("alg").and_then(Value::as_str) != Some(ALG) {
        return Err(E::WrongHeader("alg"));
    }
    if header.get("typ").and_then(Value::as_str) != Some(ENTITLEMENT_TYP) {
        return Err(E::WrongHeader("typ"));
    }
    let kid = as_text(header.get("kid")).ok_or(E::WrongHeader("kid"))?;

    // 3. A key of the set that cannot be used is a problem of the set: `unknown-key` too.
    let jwk = keys
        .keys
        .iter()
        .find(|k| {
            k.kid.as_deref() == Some(kid)
                && k.kty.as_deref() == Some("OKP")
                && k.crv.as_deref() == Some("Ed25519")
        })
        .ok_or(E::UnknownKey)?;
    let key_bytes: [u8; 32] = jwk
        .x
        .as_deref()
        .and_then(|x| URL_SAFE_NO_PAD.decode(x).ok())
        .and_then(|b| b.try_into().ok())
        .ok_or(E::UnknownKey)?;
    let key = VerifyingKey::from_bytes(&key_bytes).map_err(|_| E::UnknownKey)?;

    // 4. The TypeScript library decodes payload and signature before it verifies.
    let payload_bytes = URL_SAFE_NO_PAD
        .decode(segments[1])
        .map_err(|_| E::Malformed("jws"))?;
    let sig_bytes = URL_SAFE_NO_PAD
        .decode(segments[2])
        .map_err(|_| E::Malformed("jws"))?;
    let signature = Signature::from_slice(&sig_bytes).map_err(|_| E::BadSignature)?;
    let signing_input = &token[..segments[0].len() + 1 + segments[1].len()];
    key.verify(signing_input.as_bytes(), &signature)
        .map_err(|_| E::BadSignature)?;

    // 5.
    let payload = std::str::from_utf8(&payload_bytes)
        .ok()
        .and_then(|t| serde_json::from_str::<Value>(t).ok())
        .and_then(|v| match v {
            Value::Object(m) => Some(m),
            _ => None,
        })
        .ok_or(E::Malformed("payload"))?;

    // 6. `v` is the number 1 (`1.0` too).
    if payload.get("v").and_then(Value::as_f64) != Some(f64::from(ENTITLEMENT_VERSION)) {
        return Err(E::UnknownVersion);
    }

    // 7.
    let claims = || -> Option<(Entitlement, &str)> {
        let limits = payload.get("limits")?.as_object()?;
        let iat = as_nat(payload.get("iat"))?;
        let exp = as_nat(payload.get("exp"))?;
        if exp <= iat {
            return None;
        }
        let status_text = as_text(payload.get("status"))?;
        let entitlement = Entitlement {
            v: ENTITLEMENT_VERSION,
            sub: as_text(payload.get("sub"))?.to_owned(),
            account_id: as_text(payload.get("accountId"))?.to_owned(),
            plan: as_text(payload.get("plan"))?.to_owned(),
            executor_tier: as_text(payload.get("executorTier"))?.to_owned(),
            // Replaced below: the status is checked after the types of all claims.
            status: EntitlementStatus::Closed,
            limits: Limits {
                max_spaces: as_nat(limits.get("maxSpaces"))?,
                storage_bytes: as_nat(limits.get("storageBytes"))?,
                ai_credits_per_period: as_nat(limits.get("aiCreditsPerPeriod"))?,
            },
            balance_epoch: as_nat(payload.get("balanceEpoch"))?,
            iat,
            exp,
        };
        Some((entitlement, status_text))
    };
    let (entitlement, status_text) = claims().ok_or(E::Malformed("claims"))?;
    let status = EntitlementStatus::parse(status_text)
        .ok_or_else(|| E::UnknownStatus(status_text.to_owned()))?;

    // 8.
    if entitlement.exp <= now {
        return Err(E::Expired);
    }
    if entitlement.iat > now.saturating_add(skew_secs) {
        return Err(E::NotYetValid);
    }
    Ok(Entitlement {
        status,
        ..entitlement
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A copy of `packages/entitlement/fixtures/entitlement-v1.json` of coasys/platform.
    const FIXTURE: &str = include_str!("entitlement-v1.json");

    #[derive(Deserialize)]
    struct Fixture {
        now: u64,
        #[serde(rename = "skewSeconds")]
        skew_seconds: u64,
        keys: JwkSet,
        valid: Vec<Case>,
        invalid: Vec<Case>,
    }

    #[derive(Deserialize)]
    struct Case {
        name: String,
        token: String,
        claims: Option<Value>,
        error: Option<String>,
    }

    fn fixture() -> Fixture {
        serde_json::from_str(FIXTURE).expect("the fixture parses")
    }

    /// The claims of a result in the JSON shape of the fixture.
    fn claims_json(e: &Entitlement) -> Value {
        serde_json::json!({
            "v": e.v,
            "sub": e.sub,
            "accountId": e.account_id,
            "plan": e.plan,
            "executorTier": e.executor_tier,
            "status": e.status.as_str(),
            "limits": {
                "maxSpaces": e.limits.max_spaces,
                "storageBytes": e.limits.storage_bytes,
                "aiCreditsPerPeriod": e.limits.ai_credits_per_period,
            },
            "balanceEpoch": e.balance_epoch,
            "iat": e.iat,
            "exp": e.exp,
        })
    }

    #[test]
    fn fixture_has_49_cases() {
        let f = fixture();
        assert_eq!(f.valid.len(), 10);
        assert_eq!(f.invalid.len(), 39);
    }

    #[test]
    fn every_valid_case_of_the_fixture_gives_its_claims() {
        let f = fixture();
        for case in &f.valid {
            let got = verify_entitlement(&case.token, &f.keys, f.now, f.skew_seconds)
                .unwrap_or_else(|e| panic!("case {}: refused with {e}", case.name));
            assert_eq!(
                claims_json(&got),
                *case.claims.as_ref().expect("a valid case has claims"),
                "case {}",
                case.name
            );
        }
    }

    #[test]
    fn every_invalid_case_of_the_fixture_gives_its_error_kind() {
        let f = fixture();
        for case in &f.invalid {
            let err = verify_entitlement(&case.token, &f.keys, f.now, f.skew_seconds)
                .err()
                .unwrap_or_else(|| panic!("case {}: accepted", case.name));
            assert_eq!(
                Some(err.kind()),
                case.error.as_deref(),
                "case {}: {err}",
                case.name
            );
        }
    }

    #[test]
    fn skew_and_expiry_follow_the_caller_clock() {
        let f = fixture();
        let basic = &f.valid[0];
        let exp = 1_800_000_540;
        let iat = 1_799_999_940;
        assert!(verify_entitlement(&basic.token, &f.keys, exp - 1, 60).is_ok());
        assert_eq!(
            verify_entitlement(&basic.token, &f.keys, exp, 60),
            Err(EntitlementError::Expired)
        );
        // `iat` is `now + skew` at the edge: valid. One second earlier: not yet valid.
        assert!(verify_entitlement(&basic.token, &f.keys, iat - 60, 60).is_ok());
        assert_eq!(
            verify_entitlement(&basic.token, &f.keys, iat - 61, 60),
            Err(EntitlementError::NotYetValid)
        );
        assert!(verify_entitlement(&basic.token, &f.keys, iat - 61, 61).is_ok());
    }

    #[test]
    fn a_key_that_cannot_be_used_is_unknown_key() {
        let f = fixture();
        let mut keys = f.keys.clone();
        keys.keys[0].x = Some("AAAA".to_owned());
        assert_eq!(
            verify_entitlement(&f.valid[0].token, &keys, f.now, 60),
            Err(EntitlementError::UnknownKey)
        );
    }
}
