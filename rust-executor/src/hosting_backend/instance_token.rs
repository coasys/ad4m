//! The per-instance token of a hosted executor, in the format of the Coasys platform Worker.
//!
//! The executor sends one `Authorization: Bearer <INTERNAL_API_TOKEN>`, so the token carries
//! the instance: `<instance>.<hex HMAC-SHA256(EXECUTOR_TOKEN_KEY, "ad4m-instance-token:" +
//! instance)>`. The key is the UTF-8 bytes of the `EXECUTOR_TOKEN_KEY` string, the hex is
//! lower case, and an instance name is `[a-z0-9-]{1,63}`. The backend recomputes the HMAC and
//! reads the instance from the token; it keeps no token table. Whoever holds the key can mint
//! the token of every instance.

use hmac::{Hmac, Mac};
use sha2::Sha256;

/// Longest instance name.
pub const MAX_INSTANCE_LEN: usize = 63;

/// An instance name: lower-case letters, digits and hyphens, 1 to 63 characters.
pub fn valid_instance(name: &str) -> bool {
    !name.is_empty()
        && name.len() <= MAX_INSTANCE_LEN
        && name
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'-')
}

fn mac(token_key: &str, instance: &str) -> Hmac<Sha256> {
    let mut mac = Hmac::<Sha256>::new_from_slice(token_key.as_bytes())
        .expect("HMAC takes a key of any length");
    mac.update(b"ad4m-instance-token:");
    mac.update(instance.as_bytes());
    mac
}

/// The token of `instance`, or `None` when the name is not a valid instance name.
pub fn mint_instance_token(token_key: &str, instance: &str) -> Option<String> {
    if !valid_instance(instance) {
        return None;
    }
    let tag = mac(token_key, instance).finalize().into_bytes();
    Some(format!("{instance}.{}", hex::encode(tag)))
}

/// The instance a token names, or `None` when the token is malformed or its HMAC does not
/// match. The comparison runs in constant time.
pub fn verify_instance_token(token_key: &str, token: &str) -> Option<String> {
    let (instance, tag_hex) = token.split_once('.')?;
    if !valid_instance(instance) {
        return None;
    }
    // Lower-case hex only, as the Worker accepts.
    if tag_hex.bytes().any(|b| b.is_ascii_uppercase()) {
        return None;
    }
    let tag = hex::decode(tag_hex).ok()?;
    mac(token_key, instance).verify_slice(&tag).ok()?;
    Some(instance.to_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    // Computed outside this code:
    // printf 'ad4m-instance-token:acme-1' | openssl dgst -sha256 -hmac 'throwaway-token-key'
    const KEY: &str = "throwaway-token-key";
    const ACME_TOKEN: &str =
        "acme-1.006481bbda3ceebb8c5f274ee887c90f11cabd5d48c235ffe23af634fcccd6f3";

    #[test]
    fn mint_matches_a_fixed_vector() {
        assert_eq!(mint_instance_token(KEY, "acme-1").unwrap(), ACME_TOKEN);
    }

    #[test]
    fn verify_returns_the_instance_and_refuses_the_rest() {
        assert_eq!(
            verify_instance_token(KEY, ACME_TOKEN).as_deref(),
            Some("acme-1")
        );
        // Another key.
        assert_eq!(verify_instance_token("other-key", ACME_TOKEN), None);
        // The tag of one instance under another name.
        let (_, tag) = ACME_TOKEN.split_once('.').unwrap();
        assert_eq!(verify_instance_token(KEY, &format!("acme-2.{tag}")), None);
        // Upper-case hex, no dot, empty parts, a bad name, a short tag.
        let upper = ACME_TOKEN.replace(tag, &tag.to_ascii_uppercase());
        assert_eq!(verify_instance_token(KEY, &upper), None);
        for bad in [
            "",
            "acme-1",
            "acme-1.",
            ".abcd",
            "Acme.00",
            "acme-1.zz",
            "acme-1.00",
        ] {
            assert_eq!(verify_instance_token(KEY, bad), None, "{bad:?}");
        }
    }

    #[test]
    fn instance_names_follow_the_worker_rule() {
        assert!(valid_instance("a"));
        assert!(valid_instance(&"a".repeat(63)));
        assert!(!valid_instance(&"a".repeat(64)));
        for bad in ["", "a_b", "A", "a.b", "a b", "é"] {
            assert!(!valid_instance(bad), "{bad:?}");
            assert_eq!(mint_instance_token(KEY, bad), None);
        }
    }
}
