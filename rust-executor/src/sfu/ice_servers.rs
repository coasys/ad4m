//! The ICE servers an executor is configured with (`sfu_ice_servers`), and the
//! TURN credentials it mints for a member from a relay's shared secret.
//!
//! A configured entry ([`IceServerSetting`]) and the entry a caller receives
//! ([`IceServer`]) are two types, and only the first has a `secret` field: the
//! secret cannot reach a caller through the wire type.
//!
//! The minting rule is `ad4m_identity_core::turn::turn_credential`, the one the
//! relay-login service uses too.

use super::types::IceServer;
use crate::secret::Secret;
use ad4m_identity_core::turn::{expiry_after_lifetime, turn_credential};
use serde::{Deserialize, Serialize, Serializer};
use std::time::SystemTime;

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
        serialize_with = "write_secret"
    )]
    pub secret: Option<Secret>,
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
                let (username, credential) = turn_credential(
                    secret.expose().as_bytes(),
                    member,
                    expiry_after_lifetime(now),
                );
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

#[cfg(test)]
mod tests {
    use super::*;
    use ad4m_identity_core::turn::TURN_CREDENTIAL_LIFETIME;
    use std::time::{Duration, UNIX_EPOCH};

    const SECRET: &str = "ad4m-test-turn-secret";
    const MEMBER: &str = "did:key:z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK";

    fn with_secret() -> IceServerSetting {
        IceServerSetting {
            urls: vec!["turns:turn.example.org:443?transport=tcp".into()],
            secret: Some(SECRET.into()),
            ..Default::default()
        }
    }

    /// The minting rule and its OpenSSL vector are tested in `ad4m-identity-core`; this
    /// checks that an entry with a secret carries that rule's pair.
    #[test]
    fn a_secret_entry_is_minted_with_the_shared_rule() {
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
