//! The store's head key and its signed heads (domain `coasys:head`).
//!
//! A signed head proves what the store said about a log at a time: `sig` is the store key's
//! Ed25519 signature of `signing_bytes("coasys:head", {scid, seq, hash, time, store})`, where
//! `store` is the store key's `did:key` (`ad4m_identity_core::HeadStatement`). Executors check it
//! against `identity.storeKeys`.

use std::path::Path;

use ad4m_hash_chain::{encode_ed25519_multikey, encode_proof_value, Multikey};
use ad4m_identity_core::inbox::{payload_signing_bytes, InboxBody, InboxError, InboxPayload};
use ad4m_identity_core::link::SignedBy;
use ad4m_identity_core::record::{sign_receipt, RecordError, RecordReceipt, SealedRecord};
use ad4m_identity_core::{Head, HeadStatement};
use ad4m_ldk::identity::SignedHead;
use ed25519_dalek::SigningKey;

/// The store's Ed25519 head key.
pub struct StoreKey {
    key: SigningKey,
}

/// Why the key file cannot serve.
#[derive(Debug, thiserror::Error)]
pub enum KeyError {
    #[error("key file {0}: {1}")]
    Io(String, std::io::Error),
    #[error("key file {0} does not hold 32 bytes of base58btc")]
    Format(String),
    #[error("key file {0} exists; keygen does not overwrite a key")]
    Exists(String),
}

impl StoreKey {
    /// A key from its 32-byte secret.
    pub fn from_secret(secret: [u8; 32]) -> Self {
        StoreKey {
            key: SigningKey::from_bytes(&secret),
        }
    }

    /// A fresh key from the OS random source.
    pub fn generate() -> Self {
        Self::from_secret(rand::random())
    }

    /// Reads the key file: the 32-byte secret as base58btc text.
    pub fn load(path: &Path) -> Result<Self, KeyError> {
        let name = path.display().to_string();
        let text = std::fs::read_to_string(path).map_err(|e| KeyError::Io(name.clone(), e))?;
        let bytes = bs58::decode(text.trim())
            .into_vec()
            .map_err(|_| KeyError::Format(name.clone()))?;
        let secret: [u8; 32] = bytes.try_into().map_err(|_| KeyError::Format(name))?;
        Ok(Self::from_secret(secret))
    }

    /// Writes a new key file (owner read and write only). Refuses to overwrite one.
    pub fn create(path: &Path) -> Result<Self, KeyError> {
        let name = path.display().to_string();
        if path.exists() {
            return Err(KeyError::Exists(name));
        }
        let key = Self::generate();
        let text = bs58::encode(key.key.to_bytes()).into_string() + "\n";
        write_private(path, text.as_bytes()).map_err(|e| KeyError::Io(name, e))?;
        Ok(key)
    }

    /// Loads the key file, or makes one when it does not exist.
    pub fn load_or_create(path: &Path) -> Result<Self, KeyError> {
        if path.exists() {
            Self::load(path)
        } else {
            Self::create(path)
        }
    }

    /// The public multikey (`z6Mk…`) for the executors' `identity.storeKeys`.
    pub fn multikey(&self) -> Multikey {
        encode_ed25519_multikey(self.key.verifying_key().as_bytes())
    }

    /// The store's `did:key`.
    pub fn did(&self) -> String {
        format!("did:key:{}", self.multikey())
    }

    /// Signs the head of `scid` at `seq`/`hash`, at `time`.
    pub fn sign_head(&self, scid: &str, seq: u64, hash: &str, time: u64) -> SignedHead {
        let store = self.did();
        let statement = HeadStatement {
            scid,
            seq,
            hash,
            time,
            store: &store,
        };
        let bytes = statement
            .signing_bytes()
            .expect("a head of strings and safe integers has a canonical form");
        let sig = ed25519_dalek::Signer::sign(&self.key, &bytes).to_bytes();
        SignedHead {
            scid: scid.to_string(),
            seq,
            hash: hash.to_string(),
            time,
            store,
            sig: encode_proof_value(&sig),
        }
    }

    /// A pending notice of the store to device key `to`, about the head `head` of the log: the
    /// payload's `by` names this store key, and the signature covers `{to, body, sentAt, by}`
    /// under the domain `coasys:inbox`. Readers check it with `check_notice` against the store
    /// keys they trust.
    pub fn sign_notice(
        &self,
        to: Multikey,
        body: InboxBody,
        sent_at: u64,
        head: &Head,
    ) -> Result<InboxPayload, InboxError> {
        let by = SignedBy {
            key_id: self.multikey(),
            kel_seq: head.seq,
            kel_hash: head.hash.clone(),
        };
        let bytes = payload_signing_bytes(&to, &body, sent_at, &by)?;
        let sig = ed25519_dalek::Signer::sign(&self.key, &bytes).to_bytes();
        Ok(InboxPayload {
            to,
            body,
            sent_at,
            by,
            sig: encode_proof_value(&sig),
        })
    }

    /// The receipt for the record write `sealed` of `scid` the store accepted at the log head `at`
    /// at `time` (domain `coasys:record-receipt`): readers check that their log holds that head,
    /// check the record's writer at its seq, and distrust it when a revoke's `since` is at or
    /// before `time`.
    pub fn sign_receipt(
        &self,
        scid: &str,
        sealed: &SealedRecord,
        at: &Head,
        time: u64,
    ) -> Result<RecordReceipt, RecordError> {
        sign_receipt(scid, sealed, at, time, &self.key)
    }
}

#[cfg(unix)]
fn write_private(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    use std::io::Write;
    use std::os::unix::fs::OpenOptionsExt;
    let mut file = std::fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .mode(0o600)
        .open(path)?;
    file.write_all(bytes)
}

#[cfg(not(unix))]
fn write_private(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    use std::io::Write;
    let mut file = std::fs::OpenOptions::new()
        .write(true)
        .create_new(true)
        .open(path)?;
    file.write_all(bytes)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn verify_head(head: &SignedHead, trusted: &[Multikey]) -> bool {
        HeadStatement {
            scid: &head.scid,
            seq: head.seq,
            hash: &head.hash,
            time: head.time,
            store: &head.store,
        }
        .verify(&head.sig, trusted)
    }

    #[test]
    fn a_head_verifies_under_its_key_only() {
        let key = StoreKey::from_secret([1; 32]);
        let other = StoreKey::from_secret([2; 32]);
        let head = key.sign_head("QmScid", 3, "QmHash", 1_700_000_000);
        assert!(verify_head(&head, &[key.multikey()]));
        assert!(!verify_head(&head, &[other.multikey()]));
        let mut moved = head.clone();
        moved.seq = 4;
        assert!(!verify_head(&moved, &[key.multikey()]));
    }

    #[test]
    fn the_key_file_round_trips_and_is_not_overwritten() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("store-key");
        let made = StoreKey::create(&path).unwrap();
        assert_eq!(StoreKey::load(&path).unwrap().multikey(), made.multikey());
        assert!(matches!(StoreKey::create(&path), Err(KeyError::Exists(_))));
        assert_eq!(
            StoreKey::load_or_create(&path).unwrap().multikey(),
            made.multikey()
        );
    }
}
