//! How a check reads the key log of another identity.
//!
//! Two checks read logs they do not own: [`crate::check_vrc`] (a relationship credential holds
//! two signatures, and each key sits in the log of its own identity) and
//! [`crate::verify_recover`] (each guardian's approval names a key in the guardian's log). The
//! caller owns the logs. [`LogLookup`] is the one question both checks ask. [`ChainLookup`]
//! answers it from logs the caller already folded; a host that reads logs over the network
//! fetches them first and then asks the same way, so the checks stay pure functions with no I/O.
//!
//! The log carries no clock. A key ends at a seq (`revoke`, `unlink`, `rotate`), and a `revoke`
//! may carry `since`, the time in ms from which the person no longer trusts the key. A signer
//! therefore names the log position it signed at (a head hash), and [`LogLookup::key_listed`]
//! judges the key at that position. The answer also tells whether the key ended later, and from
//! which time ([`Revocation`]): a credential check needs it, a recovery check does not (an
//! approval stays valid after its key ends).

use std::collections::BTreeMap;

use ad4m_hash_chain::{Hash, Multikey};

use crate::event::Kind;
use crate::KelChain;

/// What a log says of one key at one log position.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum KeyListing {
    /// A standing device key of the person, valid at the position. A later `revoke`, `unlink` or
    /// `recover` does not change the position's answer; `revoked_later` reports a later `revoke`.
    Valid {
        /// The Ed25519 key of the device key.
        sign: Multikey,
        /// The `Kind` of the log's `incept`. Only a person's log may guard (the check is in
        /// [`crate::verify_recover`], so every lookup answers with the kind and none can skip it).
        kind: Kind,
        /// The seq of the position the answer was read at.
        seq: u64,
        /// Whether the log's head revokes the key, and from when.
        revoked_later: Revocation,
    },
    /// The key was revoked at or before the position.
    Revoked,
    /// The key was unlinked at or before the position: it signs nothing new from there on.
    Unlinked,
    /// The log does not list the key at the position: no such id, a key added later, or a key
    /// that never speaks for the person (a master key, a bot key or a sign-in key).
    Unlisted,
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

/// Why a lookup cannot answer. It is not an answer about the key, and a check that needs the
/// answer is refused.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum LookupError {
    /// The log is known, but no event of it has this hash: the position is not in this log (a
    /// fork, or a log that is behind).
    #[error("the log has no position with hash {0}")]
    UnknownHead(Hash),
    /// The caller holds no log of this identity.
    #[error("no log of {0}")]
    NoLog(String),
    /// The lookup itself failed (a store that cannot be reached, a corrupt cache).
    #[error("{0}")]
    Failed(String),
}

/// The question a check asks of the logs. `did` is a `did:scid:coasys:1:<scid>`, `key_id` a
/// device key id (`d2`). The verifier decides how much it trusts the logs behind it.
pub trait LogLookup {
    /// The key at the log position whose event hash is `at_head`, or at the head of the log when
    /// `at_head` is `None`. The lookup must first confirm that the hash is in the log and answer
    /// [`LookupError::UnknownHead`] when it is not. The key is then read as of that position: an
    /// event after it does not change the answer, except in `revoked_later`.
    fn key_listed(
        &self,
        did: &str,
        key_id: &str,
        at_head: Option<&Hash>,
    ) -> Result<KeyListing, LookupError>;
}

/// [`LogLookup`] over logs the caller already folded and trusts. A host that trusts a log only up
/// to a seq (the executor trusts a log up to the head its store signed) names that seq with
/// [`ChainLookup::with_trusted`]: events past it do not exist for the lookup. A log counts only
/// under its own DID.
#[derive(Clone, Default)]
pub struct ChainLookup<'a> {
    chains: Vec<(&'a KelChain, Option<u64>)>,
}

impl<'a> ChainLookup<'a> {
    pub fn new() -> Self {
        ChainLookup { chains: Vec::new() }
    }

    /// A lookup over folded logs held in memory, by DID. A log held under a key that is not its
    /// own DID counts for no identity.
    pub fn over(logs: &'a BTreeMap<String, KelChain>) -> Self {
        logs.iter()
            .filter(|(did, chain)| chain.state().did == **did)
            .fold(Self::new(), |l, (_, chain)| l.with(chain))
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
        let revoked_later = match record.revoked {
            Some(at) if at <= last => match record.revoked_since {
                Some(since) => Revocation::Since(since),
                None => Revocation::Unspecified,
            },
            _ => Revocation::None,
        };
        Ok(KeyListing::Valid {
            sign: record.sign.clone(),
            kind: state.kind,
            seq,
            revoked_later,
        })
    }
}
