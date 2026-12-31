//! TURN credentials: the pair a relay accepts for one member, minted from the relay's shared
//! secret, and the grant the relay-login service answers at `POST /v1/login`.
//!
//! Minting follows the TURN REST API scheme (`draft-uberti-behave-turn-rest-00`), which coturn
//! implements with `use-auth-secret` and `static-auth-secret`:
//!
//! ```text
//! username   = <expiry, unix seconds>:<member>
//! credential = base64(HMAC-SHA1(key = secret, message = username))
//! ```

use std::time::{Duration, SystemTime, UNIX_EPOCH};

use base64::Engine;
use hmac::{Hmac, Mac};
use serde::{Deserialize, Serialize};
use sha1::Sha1;

/// How long a login that the executor mints from `sfu_ice_servers` stays valid: one day, the
/// value `draft-uberti-behave-turn-rest-00` recommends. A login of the relay-login service lasts
/// 12 hours: the pass it was asked with is the proof at the door, not the length of the login.
///
/// The relay checks the expiry when a connection to it first authenticates.
/// coturn then keeps that connection's key, so refreshing an allocation, its
/// permissions and channels goes on working after the expiry: a call is not
/// cut off, however long it runs. A *new* allocation needs an unexpired
/// credential: a join, an ICE restart, a rebuild of a lost connection. The SDK
/// uses the `sfuConfig` a session was created with for all of these, so the
/// lifetime has to outlast a session, not only the delay between
/// `sfu.getConfig` and the join. It also bounds how long a removed member can
/// still use the relay.
pub const TURN_CREDENTIAL_LIFETIME: Duration = Duration::from_secs(24 * 60 * 60);

/// Mints the TURN login of `member` that ends at `expiry` (unix seconds): `(username,
/// credential)`. The secret keys the HMAC and goes nowhere else. The relay service and the
/// executor both mint through this one function (the service through the `turnCredential` export
/// of `identity-wasm`).
pub fn turn_credential(secret: &[u8], member: &str, expiry: u64) -> (String, String) {
    let username = format!("{expiry}:{member}");
    let mut mac = Hmac::<Sha1>::new_from_slice(secret).expect("HMAC takes a key of any length");
    mac.update(username.as_bytes());
    let credential = base64::engine::general_purpose::STANDARD.encode(mac.finalize().into_bytes());
    (username, credential)
}

/// The unix second at which a login minted at `now` ends, when it lives
/// [`TURN_CREDENTIAL_LIFETIME`].
pub fn expiry_after_lifetime(now: SystemTime) -> u64 {
    (now + TURN_CREDENTIAL_LIFETIME)
        .duration_since(UNIX_EPOCH)
        .unwrap_or_default()
        .as_secs()
}

/// One relay entry of a grant: the same shape as a browser's `RTCIceServer`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct RelayServer {
    pub urls: Vec<String>,
    pub username: String,
    pub credential: String,
}

/// The answer of `POST /v1/login` of the relay-login service: the relay entries of the identity
/// and the unix second the credentials expire. An executor that gets no grant uses no relay.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TurnGrant {
    pub ice_servers: Vec<RelayServer>,
    pub expires_at: u64,
}

#[cfg(test)]
mod tests {
    use super::*;

    const SECRET: &str = "ad4m-test-turn-secret";
    const MEMBER: &str = "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK";

    /// The vector was computed with OpenSSL, not with this code:
    /// `printf '%s' '<username>' | openssl dgst -sha1 -hmac '<secret>' -binary | base64`.
    #[test]
    fn a_minted_pair_matches_the_openssl_vector() {
        let (username, credential) = turn_credential(SECRET.as_bytes(), MEMBER, 1_893_456_000);

        assert_eq!(username, format!("1893456000:{MEMBER}"));
        assert_eq!(credential, "Yzlo4quu5TmWyV0SGeso8UZ3SoA=");
    }

    #[test]
    fn the_lifetime_expiry_is_now_plus_the_lifetime() {
        let now = UNIX_EPOCH + Duration::from_secs(1_000);
        assert_eq!(
            expiry_after_lifetime(now),
            1_000 + TURN_CREDENTIAL_LIFETIME.as_secs()
        );
    }

    #[test]
    fn each_member_and_each_expiry_gets_their_own_credential() {
        let a = turn_credential(SECRET.as_bytes(), "did:key:a", 100);
        let b = turn_credential(SECRET.as_bytes(), "did:key:b", 100);
        let later = turn_credential(SECRET.as_bytes(), "did:key:a", 101);
        assert_ne!(a.0, b.0);
        assert_ne!(a.1, b.1);
        assert_ne!(a.1, later.1);
    }
}
