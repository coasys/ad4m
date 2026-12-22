//! Connect on the web: what a browser login (`client: web`) needs beyond a native one.
//!
//! A web page never gets its token from `user.loginWithKey`. The app's signer (in the
//! app's own page) signs the statement with the person's browser key, the executor checks it as any key login
//! and mints the grant, but keeps the token: the answer is a one-time code. The app's
//! connect library holds a PKCE `codeVerifier` the signer never saw, and `user.redeemCode` gives the token for
//! the code only with the verifier whose SHA-256 is the statement's `codeChallenge`.
//!
//! - [`Codes`]: the open codes, 60 s, single use, at most [`MAX_OPEN_CODES`] and at most
//!   [`MAX_CODES_PER_IDENTITY`] for one identity (its oldest goes first). A code that is
//!   used (right or wrong) or dropped ends its grant: the token it held was never released. An
//!   expired code is swept by the next login (no timer runs per code); its token was never
//!   released, so it opens nothing meanwhile.
//!
//! A web login never holds the operator role. No app registry is read: the origin is the one
//! in the signed statement, and the code is redeemed only from that origin.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use base64::Engine;
use rand::RngCore;
use sha2::{Digest, Sha256};

use super::key_login::{normalise_origin, EndUnlessAnswered, KeyLoginError};
use super::types::KeySessionResult;
use crate::utils::constant_time_eq;

/// How long a code stays open.
pub const CODE_TTL: u64 = 60;

/// How many codes wait at once. A login is refused (`too-many-codes`) while this many are open
/// and none has expired; an expired code is swept, and its grant ended, by the next login.
pub const MAX_OPEN_CODES: usize = 256;

/// How many of the open codes one identity holds. Its next login drops its oldest code (and
/// ends that grant), so one identity can not fill [`MAX_OPEN_CODES`] and block the web logins
/// of everyone else on the host.
pub const MAX_CODES_PER_IDENTITY: usize = 8;

const B64: base64::engine::GeneralPurpose = base64::engine::general_purpose::URL_SAFE_NO_PAD;

/// `codeChallenge` for `verifier` (RFC 7636 S256): `base64url(SHA-256(verifier))`.
pub fn s256(verifier: &str) -> String {
    B64.encode(Sha256::digest(verifier.as_bytes()))
}

/// Whether `challenge` is the S256 of some verifier: a SHA-256 in base64url without padding.
pub fn is_s256_challenge(challenge: &str) -> bool {
    B64.decode(challenge).is_ok_and(|bytes| bytes.len() == 32) && challenge.len() == 43
}

/// RFC 7636 section 4.1: 43 to 128 characters of `[A-Za-z0-9-._~]`.
fn is_verifier(verifier: &str) -> bool {
    (43..=128).contains(&verifier.len())
        && verifier
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || matches!(b, b'-' | b'.' | b'_' | b'~'))
}

/// A login waiting for its code to be redeemed.
struct Pending {
    code_challenge: String,
    /// The origin the code was issued for. A redeem that arrives with an `Origin` header must
    /// come from it; PKCE stays the proof, this is a second check.
    origin: String,
    expires: u64,
    /// The session the code opens; its token is not released before the redeem.
    session: KeySessionResult,
    /// The grant of `session`: ended when this is dropped unredeemed.
    grant: EndUnlessAnswered,
}

/// The open codes. In memory only: a restart drops them (and the grants stay ended, as their
/// guards drop).
#[derive(Clone, Default)]
pub struct Codes {
    open: Arc<Mutex<HashMap<String, Pending>>>,
}

impl Codes {
    /// A one-time code for the login `session` (whose grant `grant` is not yet answered), bound
    /// to `code_challenge` and the app's `origin`, open until the expiry it answers with.
    pub(super) fn issue(
        &self,
        session: KeySessionResult,
        grant: EndUnlessAnswered,
        code_challenge: String,
        origin: String,
        now: u64,
    ) -> Result<(String, u64), KeyLoginError> {
        let mut bytes = [0u8; 32];
        rand::rngs::OsRng.fill_bytes(&mut bytes);
        let code = B64.encode(bytes);
        let expires = now + CODE_TTL;
        let mut open = self.lock()?;
        // Expired codes go first. They end their grants as they drop, a database write, so they
        // drop once the lock is released.
        let expired: Vec<String> = open
            .iter()
            .filter(|(_, pending)| pending.expires < now)
            .map(|(code, _)| code.clone())
            .collect();
        let mut dropped: Vec<Pending> = expired.iter().filter_map(|c| open.remove(c)).collect();
        let mut own: Vec<(u64, String)> = open
            .iter()
            .filter(|(_, pending)| pending.session.scid == session.scid)
            .map(|(code, pending)| (pending.expires, code.clone()))
            .collect();
        if own.len() >= MAX_CODES_PER_IDENTITY {
            own.sort();
            let excess = own.len() + 1 - MAX_CODES_PER_IDENTITY;
            dropped.extend(own.iter().take(excess).filter_map(|(_, c)| open.remove(c)));
        }
        if open.len() >= MAX_OPEN_CODES {
            drop(open);
            drop(dropped);
            // The refused login's grant ends as `grant` drops with this return.
            return Err(KeyLoginError::TooManyCodes);
        }
        open.insert(
            code.clone(),
            Pending {
                code_challenge,
                origin,
                expires,
                session,
                grant,
            },
        );
        drop(open);
        drop(dropped);
        Ok((code, expires))
    }

    /// `user.redeemCode`: the session `code` opened, when `verifier` is the one whose S256 the
    /// login named, the code has not expired, and `origin` (the request's `Origin` header, when
    /// it has one) is the origin the code was issued for. A native caller can send any header,
    /// so this does not replace PKCE; it stops a browser page of another origin. The code is
    /// used up whatever the answer, and a refusal ends the grant: a wrong guess spends the code.
    pub fn redeem(
        &self,
        code: &str,
        verifier: &str,
        origin: Option<&str>,
        now: u64,
    ) -> Result<KeySessionResult, KeyLoginError> {
        let pending = self.lock()?.remove(code).ok_or(KeyLoginError::Code)?;
        let other_origin =
            origin.is_some_and(|o| normalise_origin(o).map_or(true, |o| o != pending.origin));
        if other_origin
            || now > pending.expires
            || !is_verifier(verifier)
            || !constant_time_eq(&s256(verifier), &pending.code_challenge)
        {
            return Err(KeyLoginError::Code);
        }
        pending.grant.keep();
        Ok(pending.session)
    }

    fn lock(&self) -> Result<std::sync::MutexGuard<'_, HashMap<String, Pending>>, KeyLoginError> {
        self.open
            .lock()
            .map_err(|_| KeyLoginError::Internal("the code store is poisoned".into()))
    }
}

/// The state of web logins in an [`super::service::IdentityService`].
#[derive(Default)]
pub struct Connect {
    pub codes: Codes,
}

#[cfg(test)]
mod tests {
    use super::*;

    /// RFC 7636 appendix B.
    #[test]
    fn s256_is_the_rfc_7636_transform() {
        let verifier = "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk";
        assert_eq!(
            s256(verifier),
            "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
        );
        assert!(is_s256_challenge(&s256(verifier)));
        assert!(is_verifier(verifier));
    }

    #[test]
    fn a_challenge_is_a_sha256_and_a_verifier_is_43_to_128_unreserved_characters() {
        assert!(!is_s256_challenge("short"));
        assert!(!is_s256_challenge(&"A".repeat(44)));
        assert!(!is_s256_challenge(&format!("{}=", "A".repeat(42))));
        assert!(!is_verifier(&"a".repeat(42)));
        assert!(!is_verifier(&"a".repeat(129)));
        assert!(!is_verifier(&format!("{} ", "a".repeat(42))));
    }
}
