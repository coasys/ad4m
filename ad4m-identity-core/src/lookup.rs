//! How a check reads the key log of another identity.
//!
//! A relationship credential ([`crate::vrc`]) holds two signatures, and each key sits in the log
//! of its own identity. The check does not own those logs: the caller does. [`LogLookup`] is the
//! one question the check asks of them. [`ChainLookup`] answers it from logs the caller already
//! folded; a host that reads logs over the network fetches them first and then asks the same
//! way, so the check itself stays a pure function with no I/O.
//!
//! The log carries no clock. A key ends at a seq (`revoke`, `unlink`, `rotate`), and a `revoke`
//! may carry `since`, the time in ms from which the person no longer trusts the key. A signer
//! therefore names the log position it signed at (a head hash), and [`LogLookup::key_listed`]
//! judges the key at that position. [`LogLookup::revocation`] then tells whether the key ended
//! later, and from which time.

use ad4m_hash_chain::{Hash, Multikey};

use crate::KelChain;

/// What a log says of one key at one log position.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum KeyListing {
    /// A standing device key of the person, valid at the position; `sign` is its Ed25519 key.
    Valid { sign: Multikey },
    /// The key was revoked at or before the position.
    Revoked,
    /// The key was unlinked at or before the position: it signs nothing new from there on.
    Unlinked,
    /// The log does not list the key at the position: no such id, a key added later, or a key
    /// that never speaks for the person (a master key, a bot key or a sign-in key).
    Unlisted,
    /// The caller holds no log of this identity, or the one it holds cannot answer.
    LogUnavailable,
}

/// Whether, and from when, a key ended in the log at its head.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Revocation {
    /// The head does not revoke the key.
    None,
    /// The head revokes the key from `since` (ms since the epoch).
    Since(u64),
    /// The head revokes the key and names no time: its own append time, which no log holds.
    Unspecified,
}

/// Why a lookup cannot answer.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum LookupError {
    /// The log is known, but no event of it has this hash: the position is not in this log (a
    /// fork, or a log that is behind).
    #[error("the log has no position with hash {0}")]
    UnknownHead(Hash),
    /// The caller holds no log of this identity.
    #[error("no log of {0}")]
    NoLog(String),
}

/// The questions a check asks of the logs. `did` is a `did:scid:coasys:1:<scid>`, `key_id` a
/// device key id (`d2`).
pub trait LogLookup {
    /// The key at the log position whose event hash is `at_head`, or at the head of the log when
    /// `at_head` is `None`.
    fn key_listed(
        &self,
        did: &str,
        key_id: &str,
        at_head: Option<&Hash>,
    ) -> Result<KeyListing, LookupError>;

    /// Whether the log's head revokes the key, and from when.
    fn revocation(&self, did: &str, key_id: &str) -> Result<Revocation, LookupError>;
}

/// [`LogLookup`] over logs the caller already folded and trusts. A host that trusts a log only up
/// to a seq (the executor trusts a log up to the head its store signed) names that seq with
/// [`ChainLookup::with_trusted`]: events past it do not exist for the lookup.
#[derive(Default)]
pub struct ChainLookup<'a> {
    chains: Vec<(&'a KelChain, Option<u64>)>,
}

impl<'a> ChainLookup<'a> {
    pub fn new() -> Self {
        ChainLookup { chains: Vec::new() }
    }

    /// Adds the log of one identity.
    pub fn with(mut self, chain: &'a KelChain) -> Self {
        self.chains.push((chain, None));
        self
    }

    /// Adds the log of one identity, trusted up to `seq` only.
    pub fn with_trusted(mut self, chain: &'a KelChain, seq: u64) -> Self {
        self.chains.push((chain, Some(seq)));
        self
    }

    /// The log of `did` and the last seq the lookup reads of it.
    fn chain(&self, did: &str) -> Result<(&'a KelChain, u64), LookupError> {
        self.chains
            .iter()
            .find(|(c, _)| c.state().did == did)
            .map(|(c, limit)| (*c, limit.unwrap_or(u64::MAX).min(c.head().seq)))
            .ok_or_else(|| LookupError::NoLog(did.to_string()))
    }
}

impl LogLookup for ChainLookup<'_> {
    fn key_listed(
        &self,
        did: &str,
        key_id: &str,
        at_head: Option<&Hash>,
    ) -> Result<KeyListing, LookupError> {
        let (chain, last) = self.chain(did)?;
        let state = chain.state();
        let seq = match at_head {
            None => last,
            Some(hash) => (0..=last)
                .find(|seq| chain.hash_at(*seq) == Some(hash))
                .ok_or_else(|| LookupError::UnknownHead(hash.clone()))?,
        };
        // A master key signs log events and offers, never content; a bot or sign-in key does
        // not speak for the person (`KeyState::speaks_for_person`).
        let Some(record) = state.keys.get(key_id) else {
            return Ok(KeyListing::Unlisted);
        };
        if record.added > seq || !state.speaks_for_person(&record.id) {
            return Ok(KeyListing::Unlisted);
        }
        if record.revoked.is_some_and(|r| r <= seq) {
            return Ok(KeyListing::Revoked);
        }
        if record.unlinked.is_some_and(|u| u <= seq) {
            return Ok(KeyListing::Unlinked);
        }
        Ok(KeyListing::Valid {
            sign: record.sign.clone(),
        })
    }

    fn revocation(&self, did: &str, key_id: &str) -> Result<Revocation, LookupError> {
        let (chain, last) = self.chain(did)?;
        Ok(match chain.state().keys.get(key_id) {
            Some(r) if r.revoked.is_some_and(|seq| seq <= last) => match r.revoked_since {
                Some(since) => Revocation::Since(since),
                None => Revocation::Unspecified,
            },
            _ => Revocation::None,
        })
    }
}
