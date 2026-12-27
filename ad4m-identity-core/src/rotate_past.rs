//! The `rotate` events that change the master key with the 12 words, past a key the store may hold
//! against the identity.
//!
//! A `rotate` that another event beat to its seq is a rival event, validly signed by master key
//! *n*+1: the store records it as a fork by that key. Once *n*+1 is current, the store freezes the
//! identity: it refuses every signed request, and every append but a `rotate`. Whoever holds master
//! key *n* can cause this on purpose, with one event at the right moment.
//!
//! So a `rotate` that was sent and that the log does not hold spends its key. The next rotation
//! goes past that key: two `rotate`s in one append, to *n*+1 and on to *n*+2, which no fork names.
//! The store takes the append whole or not at all. An answer that was lost counts as a refusal,
//! since nobody can tell.

use crate::build::{rotate, BuildError};
use crate::words::{self, Seed, WordsError};
use crate::{import, ChainError, Event, FoldError, KelChain, KeyId};

#[derive(Debug, thiserror::Error)]
pub enum RotatePastError {
    #[error(transparent)]
    Words(#[from] WordsError),
    #[error(transparent)]
    Build(#[from] BuildError),
    #[error("{0}")]
    Log(#[from] ChainError<FoldError>),
}

/// The rotation of `chain` to master key `index` of `seed`, the one after its current key, dropping
/// the device keys `unlink`. `spent`: a `rotate` to `index` was sent and is not in the log, so a
/// second `rotate` goes to `index` + 1. The master key of the last event is the new one.
pub fn rotate_past(
    chain: &KelChain,
    seed: &Seed,
    index: u32,
    unlink: &[KeyId],
    spent: bool,
) -> Result<Vec<Event>, RotatePastError> {
    let to = |chain: &KelChain, index: u32, unlink: &[KeyId]| -> Result<Event, RotatePastError> {
        let signer = words::master_key(seed, index)?;
        let salt = bs58::encode(words::salt(seed, index)).into_string();
        let (next, _) = words::next_commitment(seed, index + 1)?;
        Ok(rotate(chain, &signer, &salt, Some(next), unlink)?)
    };
    let first = to(chain, index, unlink)?;
    if !spent {
        return Ok(vec![first]);
    }
    let mut after = chain.clone();
    import(&mut after, std::slice::from_ref(&first))?;
    let second = to(&after, index + 1, &[])?;
    Ok(vec![first, second])
}
