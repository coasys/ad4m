//! The platform access token: a compact JWS signed with Ed25519, checked against a JWKS.
//!
//! Header `{"alg":"EdDSA","typ":"at+jwt","kid":...}`, payload `{iss, aud, sub, did, sid, jti,
//! iat, exp}`. `sub` is the account id and is the tenant the token reaches. The keys are the
//! file the gateway is given (`{"keys":[{"kty":"OKP","crv":"Ed25519","x":...,"kid":...}]}`);
//! the file is read once at start.

use crate::node::valid_tenant_name;
use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use base64::Engine;
use ed25519_dalek::{Signature, VerifyingKey};
use serde::Deserialize;
use std::collections::HashMap;
use std::path::Path;

/// What a valid token says.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Claims {
    /// The account id, and the tenant.
    pub tenant: String,
    pub did: String,
    pub session: String,
    pub token_id: String,
    pub expires: u64,
}

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum TokenError {
    #[error("the token is not a compact JWS")]
    Malformed,
    #[error("the token's header is not EdDSA at+jwt with a known kid")]
    Header,
    #[error("the token's signature is wrong")]
    Signature,
    #[error("the token's {0} is wrong")]
    Claim(&'static str),
    #[error("the token has expired")]
    Expired,
}

#[derive(Deserialize)]
struct Header {
    alg: String,
    typ: String,
    kid: String,
}

#[derive(Deserialize)]
struct RawClaims {
    iss: String,
    aud: serde_json::Value,
    sub: String,
    did: String,
    sid: String,
    jti: String,
    iat: u64,
    exp: u64,
}

#[derive(Deserialize)]
struct Jwks {
    keys: Vec<Jwk>,
}

#[derive(Deserialize)]
struct Jwk {
    kty: String,
    crv: String,
    x: String,
    kid: String,
}

/// The keys and the rules of a token.
pub struct TokenVerifier {
    keys: HashMap<String, VerifyingKey>,
    issuer: String,
    audience: String,
    skew_secs: u64,
}

impl TokenVerifier {
    pub fn from_jwks(
        jwks: &str,
        issuer: &str,
        audience: &str,
        skew_secs: u64,
    ) -> Result<TokenVerifier, String> {
        let jwks: Jwks = serde_json::from_str(jwks).map_err(|e| format!("the JWKS: {e}"))?;
        let mut keys = HashMap::new();
        for k in jwks.keys {
            if k.kty != "OKP" || k.crv != "Ed25519" {
                continue;
            }
            let x = URL_SAFE_NO_PAD
                .decode(&k.x)
                .map_err(|e| format!("key {}: x: {e}", k.kid))?;
            let x: [u8; 32] = x
                .try_into()
                .map_err(|_| format!("key {}: x is not 32 bytes", k.kid))?;
            let key = VerifyingKey::from_bytes(&x).map_err(|e| format!("key {}: {e}", k.kid))?;
            keys.insert(k.kid, key);
        }
        if keys.is_empty() {
            return Err("the JWKS holds no Ed25519 key".into());
        }
        Ok(TokenVerifier {
            keys,
            issuer: issuer.to_string(),
            audience: audience.to_string(),
            skew_secs,
        })
    }

    pub fn from_file(
        path: &Path,
        issuer: &str,
        audience: &str,
        skew_secs: u64,
    ) -> Result<TokenVerifier, String> {
        let text = std::fs::read_to_string(path)
            .map_err(|e| format!("the JWKS file {}: {e}", path.display()))?;
        Self::from_jwks(&text, issuer, audience, skew_secs)
    }

    /// Checks the token against the keys and the rules at unix time `now`.
    pub fn verify(&self, token: &str, now: u64) -> Result<Claims, TokenError> {
        let mut parts = token.split('.');
        let (Some(head), Some(body), Some(sig), None) =
            (parts.next(), parts.next(), parts.next(), parts.next())
        else {
            return Err(TokenError::Malformed);
        };
        let decode = |part: &str| {
            URL_SAFE_NO_PAD
                .decode(part)
                .map_err(|_| TokenError::Malformed)
        };
        let header: Header =
            serde_json::from_slice(&decode(head)?).map_err(|_| TokenError::Malformed)?;
        if header.alg != "EdDSA" || header.typ != "at+jwt" {
            return Err(TokenError::Header);
        }
        let key = self.keys.get(&header.kid).ok_or(TokenError::Header)?;
        let signature = Signature::from_slice(&decode(sig)?).map_err(|_| TokenError::Signature)?;
        key.verify_strict(format!("{head}.{body}").as_bytes(), &signature)
            .map_err(|_| TokenError::Signature)?;

        let claims: RawClaims =
            serde_json::from_slice(&decode(body)?).map_err(|_| TokenError::Malformed)?;
        if claims.iss != self.issuer {
            return Err(TokenError::Claim("iss"));
        }
        let audience_ok = match &claims.aud {
            serde_json::Value::String(a) => *a == self.audience,
            serde_json::Value::Array(all) => all.iter().any(|a| a.as_str() == Some(&self.audience)),
            _ => false,
        };
        if !audience_ok {
            return Err(TokenError::Claim("aud"));
        }
        if now >= claims.exp.saturating_add(self.skew_secs) {
            return Err(TokenError::Expired);
        }
        if claims.iat > now.saturating_add(self.skew_secs) || claims.iat > claims.exp {
            return Err(TokenError::Claim("iat"));
        }
        if !valid_tenant_name(&claims.sub) {
            return Err(TokenError::Claim("sub"));
        }
        if claims.did.is_empty() || claims.sid.is_empty() || claims.jti.is_empty() {
            return Err(TokenError::Claim("did, sid or jti"));
        }
        Ok(Claims {
            tenant: claims.sub,
            did: claims.did,
            session: claims.sid,
            token_id: claims.jti,
            expires: claims.exp,
        })
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use ed25519_dalek::{Signer, SigningKey};
    use serde_json::json;

    pub(crate) const ISS: &str = "https://platform.test";
    pub(crate) const AUD: &str = "ad4m-gateway";

    pub(crate) fn key(seed: u8) -> SigningKey {
        SigningKey::from_bytes(&[seed; 32])
    }

    pub(crate) fn jwks(keys: &[(&str, &SigningKey)]) -> String {
        let keys: Vec<_> = keys
            .iter()
            .map(|(kid, k)| {
                json!({"kty":"OKP","crv":"Ed25519","kid":kid,
                       "x": URL_SAFE_NO_PAD.encode(k.verifying_key().as_bytes())})
            })
            .collect();
        json!({ "keys": keys }).to_string()
    }

    pub(crate) fn sign(
        key: &SigningKey,
        header: serde_json::Value,
        claims: serde_json::Value,
    ) -> String {
        let head = URL_SAFE_NO_PAD.encode(header.to_string());
        let body = URL_SAFE_NO_PAD.encode(claims.to_string());
        let sig = key.sign(format!("{head}.{body}").as_bytes());
        format!("{head}.{body}.{}", URL_SAFE_NO_PAD.encode(sig.to_bytes()))
    }

    fn claims(now: u64) -> serde_json::Value {
        json!({"iss":ISS,"aud":AUD,"sub":"acme","did":"did:key:z","sid":"s1","jti":"j1",
               "iat":now,"exp":now+300})
    }

    fn header() -> serde_json::Value {
        json!({"alg":"EdDSA","typ":"at+jwt","kid":"k1"})
    }

    fn verifier() -> TokenVerifier {
        TokenVerifier::from_jwks(&jwks(&[("k1", &key(1))]), ISS, AUD, 30).unwrap()
    }

    #[test]
    fn a_good_token_names_its_tenant() {
        let t = sign(&key(1), header(), claims(1000));
        let c = verifier().verify(&t, 1000).unwrap();
        assert_eq!((c.tenant.as_str(), c.did.as_str()), ("acme", "did:key:z"));
    }

    #[test]
    fn a_token_is_refused_for_each_wrong_part() {
        let v = verifier();
        let now = 1000;
        let bad_key = sign(&key(2), header(), claims(now));
        assert_eq!(v.verify(&bad_key, now), Err(TokenError::Signature));
        let unknown_kid = sign(
            &key(1),
            json!({"alg":"EdDSA","typ":"at+jwt","kid":"k9"}),
            claims(now),
        );
        assert_eq!(v.verify(&unknown_kid, now), Err(TokenError::Header));
        let wrong_typ = sign(
            &key(1),
            json!({"alg":"EdDSA","typ":"JWT","kid":"k1"}),
            claims(now),
        );
        assert_eq!(v.verify(&wrong_typ, now), Err(TokenError::Header));
        let none = sign(
            &key(1),
            json!({"alg":"none","typ":"at+jwt","kid":"k1"}),
            claims(now),
        );
        assert_eq!(v.verify(&none, now), Err(TokenError::Header));
        let mut c = claims(now);
        c["iss"] = json!("https://other");
        assert_eq!(
            v.verify(&sign(&key(1), header(), c), now),
            Err(TokenError::Claim("iss"))
        );
        let mut c = claims(now);
        c["aud"] = json!(["x", "y"]);
        assert_eq!(
            v.verify(&sign(&key(1), header(), c), now),
            Err(TokenError::Claim("aud"))
        );
        let mut c = claims(now);
        c["sub"] = json!("../etc");
        assert_eq!(
            v.verify(&sign(&key(1), header(), c), now),
            Err(TokenError::Claim("sub"))
        );
        assert_eq!(v.verify("a.b", now), Err(TokenError::Malformed));
        assert_eq!(v.verify("a.b.c.d", now), Err(TokenError::Malformed));
    }

    #[test]
    fn the_clock_is_checked_with_a_small_skew() {
        let v = verifier();
        let t = sign(&key(1), header(), claims(1000));
        // exp = 1300, skew 30.
        assert!(v.verify(&t, 1329).is_ok());
        assert_eq!(v.verify(&t, 1330), Err(TokenError::Expired));
        // iat = 1000: 20 s early is within the skew, 40 s early is not.
        assert!(v.verify(&t, 980).is_ok());
        assert_eq!(v.verify(&t, 960), Err(TokenError::Claim("iat")));
    }

    #[test]
    fn an_array_audience_that_holds_ours_is_taken() {
        let mut c = claims(1000);
        c["aud"] = json!(["x", AUD]);
        assert!(verifier().verify(&sign(&key(1), header(), c), 1000).is_ok());
    }
}
