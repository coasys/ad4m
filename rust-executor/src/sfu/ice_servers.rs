//! The ICE servers an executor is configured with (`sfu_ice_servers`), and the
//! TURN credentials it mints for a member from a relay's shared secret.
//!
//! A configured entry ([`IceServerSetting`]) and the entry a caller receives
//! ([`IceServer`]) are two types, and only the first has a `secret` field: the
//! secret cannot reach a caller through the wire type.
//!
//! Minting follows the TURN REST API scheme
//! (`draft-uberti-behave-turn-rest-00`), which coturn implements with
//! `use-auth-secret` and `static-auth-secret`:
//!
//! ```text
//! username   = <expiry, unix seconds>:<member DID>
//! credential = base64(HMAC-SHA1(key = secret, message = username))
//! ```

use super::types::IceServer;
use crate::rt::time::{SystemTime, UNIX_EPOCH};
use crate::secret::Secret;
use base64::Engine;
use hmac::{Hmac, Mac};
use serde::{Deserialize, Serialize, Serializer};
use sha1::Sha1;
use std::time::Duration;

/// How long a minted TURN credential stays valid: one day, the value
/// `draft-uberti-behave-turn-rest-00` recommends.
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

/// One entry of `sfu_ice_servers`: a STUN or TURN server, with either a fixed
/// `username` and `credential`, or the relay's shared `secret`, from which
/// each member gets their own short-lived pair. Not both (the config is
/// refused, see `ExecutorConfigFile::to_ad4m_config`).
#[derive(Debug, Clone, Default, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IceServerSetting {
    /// One or more URLs (`stun:`, `turn:`, `turns:`).
    pub urls: Vec<String>,
    /// Fixed TURN username.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub username: Option<String>,
    /// Fixed TURN credential.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub credential: Option<String>,
    /// The relay's shared secret (coturn `static-auth-secret`). It never
    /// leaves the executor.
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        serialize_with = "write_secret",
        deserialize_with = "read_secret"
    )]
    pub secret: Option<Secret>,
}

/// Reads the secret, refusing an empty one. An empty `secret` would be `Some` here while
/// the page-side probe treats it as absent, so both sides reject it. `null` is no secret.
fn read_secret<'de, D: serde::Deserializer<'de>>(
    deserializer: D,
) -> Result<Option<Secret>, D::Error> {
    let secret = Option::<Secret>::deserialize(deserializer)?;
    match secret {
        Some(secret) if secret.expose().is_empty() => {
            Err(serde::de::Error::custom("`secret` must not be empty"))
        }
        other => Ok(other),
    }
}

/// Serialises the secret's value: a setting is serialised to lay a flag or a
/// variable over the config file, which the next read must get back whole.
/// What is shown or logged goes through `Ad4mConfig::redacted_json` or `Debug`,
/// which both hide it.
fn write_secret<S: Serializer>(secret: &Option<Secret>, serializer: S) -> Result<S::Ok, S::Error> {
    match secret {
        Some(secret) => serializer.serialize_str(secret.expose()),
        None => serializer.serialize_none(),
    }
}

impl PartialEq for IceServerSetting {
    fn eq(&self, other: &Self) -> bool {
        // Two configs being compared, not a presented secret being checked.
        let secret = |s: &Self| s.secret.as_ref().map(|secret| secret.expose().to_owned());
        self.urls == other.urls
            && self.username == other.username
            && self.credential == other.credential
            && secret(self) == secret(other)
    }
}

impl IceServerSetting {
    /// What `member` receives for this entry at `now`: the entry's own
    /// `username` and `credential`, or a pair minted from its `secret`.
    pub fn for_member(&self, member: &str, now: SystemTime) -> IceServer {
        let (username, credential) = match &self.secret {
            Some(secret) => {
                let expiry = (now + TURN_CREDENTIAL_LIFETIME)
                    .duration_since(UNIX_EPOCH)
                    .unwrap_or_default()
                    .as_secs();
                let username = format!("{expiry}:{member}");
                // The secret keys the HMAC here and goes nowhere else.
                let credential = turn_credential(secret.expose(), &username);
                (Some(username), Some(credential))
            }
            None => (self.username.clone(), self.credential.clone()),
        };
        IceServer {
            urls: self.urls.clone(),
            username,
            credential,
        }
    }
}

/// `base64(HMAC-SHA1(secret, username))`.
fn turn_credential(secret: &str, username: &str) -> String {
    let mut mac =
        Hmac::<Sha1>::new_from_slice(secret.as_bytes()).expect("HMAC takes a key of any length");
    mac.update(username.as_bytes());
    base64::engine::general_purpose::STANDARD.encode(mac.finalize().into_bytes())
}

#[cfg(test)]
mod tests {
    use super::*;

    const SECRET: &str = "ad4m-test-turn-secret";
    const MEMBER: &str = "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK";

    fn with_secret() -> IceServerSetting {
        IceServerSetting {
            urls: vec!["turns:turn.example.org:443?transport=tcp".into()],
            secret: Some(SECRET.into()),
            ..Default::default()
        }
    }

    /// The vector was computed with OpenSSL, not with this code:
    /// `printf '%s' '<username>' | openssl dgst -sha1 -hmac '<secret>' -binary | base64`.
    #[test]
    fn a_minted_pair_matches_the_openssl_vector() {
        let expiry = 1_893_456_000;
        let now = UNIX_EPOCH + Duration::from_secs(expiry) - TURN_CREDENTIAL_LIFETIME;

        let minted = with_secret().for_member(MEMBER, now);

        assert_eq!(
            minted,
            IceServer {
                urls: vec!["turns:turn.example.org:443?transport=tcp".into()],
                username: Some(format!("1893456000:{MEMBER}")),
                credential: Some("Yzlo4quu5TmWyV0SGeso8UZ3SoA=".into()),
            }
        );
    }

    #[test]
    fn each_member_gets_their_own_credential() {
        let now = SystemTime::now();
        let a = with_secret().for_member("did:key:a", now);
        let b = with_secret().for_member("did:key:b", now);
        assert_ne!(a.username, b.username);
        assert_ne!(a.credential, b.credential);
    }

    #[test]
    fn an_entry_without_a_secret_is_handed_out_as_configured() {
        let fixed = IceServerSetting {
            urls: vec!["turn:turn.example.org:3478".into()],
            username: Some("caller".into()),
            credential: Some("turn-password".into()),
            secret: None,
        };
        let handed = fixed.for_member(MEMBER, SystemTime::now());
        assert_eq!(handed.urls, fixed.urls);
        assert_eq!(handed.username, fixed.username);
        assert_eq!(handed.credential, fixed.credential);
    }

    #[test]
    fn an_empty_secret_is_refused_and_null_is_no_secret() {
        let empty = serde_json::json!({"urls": ["turn:r.example:3478"], "secret": ""});
        assert!(serde_json::from_value::<IceServerSetting>(empty).is_err());
        let null = serde_json::json!({"urls": ["turn:r.example:3478"], "secret": null});
        assert!(serde_json::from_value::<IceServerSetting>(null)
            .unwrap()
            .secret
            .is_none());
        let some = serde_json::json!({"urls": ["turn:r.example:3478"], "secret": "s"});
        assert!(serde_json::from_value::<IceServerSetting>(some)
            .unwrap()
            .secret
            .is_some());
        assert!(crate::config_file::parse_ice_servers(
            r#"[{"urls":["turn:r.example:3478"],"secret":""}]"#
        )
        .is_err());
    }

    #[test]
    fn debug_hides_the_secret_and_serialisation_keeps_it() {
        let setting = with_secret();
        let debug = format!("{setting:?} {setting:#?}");
        assert!(!debug.contains(SECRET), "{debug}");
        let json = serde_json::to_value(&setting).unwrap();
        assert_eq!(json["secret"], SECRET);
        assert_eq!(
            serde_json::from_value::<IceServerSetting>(json).unwrap(),
            setting
        );
    }
}
