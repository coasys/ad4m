//! Social recovery in format 2 of the key log: the guardian policy and its hash, a guardian's
//! approval of one `recover`, and the check of those approvals against the guardians' own logs.
//!
//! The fold of one log reads no other log, and a guardian's key is listed in the guardian's
//! log. So the work splits in two (verdict: `docs-src/identity/format-2-guardian-check.md`):
//!
//! - `KelPolicy` checks the structure of a `recover` (the policy equals the hash the log holds,
//!   the guardians are distinct and not the owner, enough approvals name them) and records what
//!   each approval signs in [`crate::KeyState::recovers`].
//! - [`verify_recover`] checks each approval against the guardian's log through a [`LogLookup`].
//!   [`crate::import_with`] and [`crate::fold_with`] call it; [`crate::import`] and
//!   [`crate::fold`] refuse every log that holds a `recover`, so no caller of those can skip it.

use ad4m_hash_chain::{canonical_json, hash_bytes, Hash, Multikey};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;

use crate::domain::{signing_bytes, verify_signed, DomainError};
use crate::policy::{check_salt, FoldError, FormatError};
use crate::{scid_of, KelChain, KeyId};

/// The signing domain of a guardian's approval of a `recover`.
pub const APPROVAL_DOMAIN: &str = "coasys:recover-approval";

/// The guardians of an identity. Its hash (`recovery`) sits in the log; the policy itself stays
/// private until a `recover` reveals it. JSON member names are camelCase, as in events.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct GuardianPolicy {
    /// `did:scid:coasys:1:<scid>` of each guardian, in ascending order, no duplicates.
    pub guardians: Vec<String>,
    /// How many distinct guardians must approve: `1 <= threshold <= guardians.len()`.
    pub threshold: u32,
    /// The delay of a `recover`, in seconds. The log carries and hashes it; the store enforces
    /// it on its clock. The fold reads no clock.
    pub delay_s: u64,
    /// base58btc of 16 bytes: keeps the hash of a small guardian list from being guessed.
    pub salt: String,
}

/// `multihash(JCS(policy))`: the value a `guard` puts in the log.
pub fn policy_hash(policy: &GuardianPolicy) -> Result<Hash, FormatError> {
    let value =
        serde_json::to_value(policy).map_err(|e| FormatError::NotCanonical(e.to_string()))?;
    let text = canonical_json(&value)?;
    Ok(hash_bytes(text.as_bytes()))
}

impl GuardianPolicy {
    /// The rules of the policy itself, checked when a `recover` reveals it: well-formed
    /// guardian DIDs, sorted without duplicates, the owner not among them, a threshold from 1
    /// to the number of guardians, a salt of 16 bytes. `owner` is the DID of the identity that
    /// recovers.
    pub fn check(&self, owner: &str) -> Result<(), FoldError> {
        for guardian in &self.guardians {
            if scid_of(guardian).is_none() {
                return Err(FoldError::GuardianNotDid(guardian.clone()));
            }
        }
        for pair in self.guardians.windows(2) {
            if pair[0] == pair[1] {
                return Err(FoldError::DuplicateGuardian(pair[0].clone()));
            }
            if pair[0] > pair[1] {
                return Err(FoldError::GuardiansNotSorted);
            }
        }
        if self.guardians.iter().any(|g| g == owner) {
            return Err(FoldError::OwnerIsGuardian);
        }
        let n = self.guardians.len();
        if self.threshold == 0 || usize::try_from(self.threshold).map_or(true, |t| t > n) {
            return Err(FoldError::ThresholdOutOfRange {
                threshold: self.threshold,
                guardians: n,
            });
        }
        check_salt(&self.salt)
    }
}

/// One guardian's approval of one `recover`: a signature by a device key that the guardian's
/// own log lists.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct Approval {
    /// The DID of the guardian.
    pub guardian: String,
    /// A device key of that guardian (`d<n>`).
    pub key_id: KeyId,
    /// base58btc of the 64-byte signature over [`approval_bytes`].
    pub sig: String,
}

/// What a guardian signs: one `recover` of one log at one head, to one new master key and one
/// next-key commitment. `prev` pins the head, so an approval holds for no other state of the
/// log: a `rotate` that moves the head ends every approval made before it.
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct RecoverStatement {
    pub scid: String,
    /// The hash of the head the `recover` extends.
    pub prev: Hash,
    pub new_master: Multikey,
    pub next: Hash,
}

/// The bytes a guardian's device key signs: `JCS(statement + {"domain": "coasys:recover-approval"})`.
pub fn approval_bytes(statement: &RecoverStatement) -> Result<Vec<u8>, DomainError> {
    signing_bytes(APPROVAL_DOMAIN, statement)
}

/// A `recover` the log holds, with what its approvals sign: the record
/// [`verify_recover`] checks.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AppliedRecover {
    /// The seq of the `recover`.
    pub seq: u64,
    /// The hash of the event before it.
    pub prev: Hash,
    pub new_master: Multikey,
    pub next: Hash,
    /// The revealed policy's guardians and threshold.
    pub guardians: Vec<String>,
    pub threshold: u32,
    pub approvals: Vec<Approval>,
}

impl AppliedRecover {
    /// What each of its approvals signed, for the log `scid`.
    pub fn statement(&self, scid: &str) -> RecoverStatement {
        RecoverStatement {
            scid: scid.to_string(),
            prev: self.prev.clone(),
            new_master: self.new_master.clone(),
            next: self.next.clone(),
        }
    }
}

/// The structure rules of the approvals of a `recover`, on the revealed `policy`: no approval by
/// the owner, every approval by a guardian of the policy, one approval per guardian in
/// ascending order, and at least `threshold` of them.
pub(crate) fn check_approvals(
    policy: &GuardianPolicy,
    owner: &str,
    approvals: &[Approval],
) -> Result<(), FoldError> {
    for approval in approvals {
        if approval.guardian == owner {
            return Err(FoldError::SelfApproval);
        }
        if policy.guardians.binary_search(&approval.guardian).is_err() {
            return Err(FoldError::ApprovalNotGuardian(approval.guardian.clone()));
        }
    }
    for pair in approvals.windows(2) {
        if pair[0].guardian == pair[1].guardian {
            return Err(FoldError::DuplicateApproval(pair[0].guardian.clone()));
        }
        if pair[0].guardian > pair[1].guardian {
            return Err(FoldError::ApprovalOrder);
        }
    }
    let need = usize::try_from(policy.threshold).unwrap_or(usize::MAX);
    if approvals.len() < need {
        return Err(FoldError::ThresholdNotMet {
            have: approvals.len(),
            need: policy.threshold,
        });
    }
    Ok(())
}

/// What a guardian's log says about one key.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum KeyListing {
    /// The log lists the key as a device key that speaks for the person, and it is not ended.
    Valid { sign: Multikey },
    /// The log listed the key and has ended it (revoked, unlinked, or the log ended).
    Revoked,
    /// The log does not list the key as a device key that speaks for the person.
    Unlisted,
    /// The lookup holds no log of that DID (or none at the head asked for).
    LogUnavailable,
}

/// The lookup itself failed (a store that cannot be reached, a corrupt cache). It is not an
/// answer about the key, and a `recover` that needs the answer is refused.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
#[error("{0}")]
pub struct LookupError(pub String);

/// Where a verifier finds a guardian's key. The verifier decides how much it trusts the logs
/// behind it: a store resolves and folds the guardian's log itself.
pub trait LogLookup {
    /// What the log of `did` says about its key `key_id` at the head with hash `at_head`
    /// (`None`: the latest head the lookup holds). [`verify_recover`] asks with `None`: a key
    /// ended since the approval does not count.
    fn key_listed(
        &self,
        did: &str,
        key_id: &str,
        at_head: Option<&Hash>,
    ) -> Result<KeyListing, LookupError>;
}

/// A [`LogLookup`] over folded logs held in memory, by DID. A log counts only under its own DID.
#[derive(Clone, Copy)]
pub struct ChainLookup<'a> {
    logs: &'a BTreeMap<String, KelChain>,
}

impl<'a> ChainLookup<'a> {
    pub fn new(logs: &'a BTreeMap<String, KelChain>) -> ChainLookup<'a> {
        ChainLookup { logs }
    }
}

impl LogLookup for ChainLookup<'_> {
    fn key_listed(
        &self,
        did: &str,
        key_id: &str,
        at_head: Option<&Hash>,
    ) -> Result<KeyListing, LookupError> {
        let Some(chain) = self.logs.get(did).filter(|c| c.state().did == did) else {
            return Ok(KeyListing::LogUnavailable);
        };
        let at = match at_head {
            None => chain.head().seq,
            Some(hash) => match chain.hashes().iter().position(|h| h == hash) {
                Some(seq) => seq as u64,
                None => return Ok(KeyListing::LogUnavailable),
            },
        };
        let state = chain.state();
        // A master key signs log events only; a device key signs for the person.
        let Some(record) = state.keys.get(key_id) else {
            return Ok(KeyListing::Unlisted);
        };
        if record.added > at || record.bot || record.sign_in {
            return Ok(KeyListing::Unlisted);
        }
        let ended = |end: Option<u64>| end.is_some_and(|end| end <= at);
        if ended(record.revoked) || ended(record.unlinked) {
            return Ok(KeyListing::Revoked);
        }
        Ok(KeyListing::Valid {
            sign: record.sign.clone(),
        })
    }
}

/// Checks the approvals of every `recover` in `chain` against the guardians' logs. Each approval
/// must verify: a listed, unended device key of the named guardian, and a signature over the
/// statement of that `recover`. Fails closed: a guardian whose log the lookup cannot give, or
/// a lookup that fails, refuses the `recover`.
///
/// It reads the state of the chain only, so any verifier can call it on a chain it holds. A key
/// that a guardian ended after the `recover` was appended fails this check for a verifier that
/// asks later; a verifier checks a new `recover` once, when it imports it
/// ([`crate::import_with`]).
pub fn verify_recover(chain: &KelChain, lookup: &dyn LogLookup) -> Result<(), FoldError> {
    check_recovers(chain, 0, lookup)
}

/// [`verify_recover`] for the `recover` events from index `skip` on (the ones an import added).
pub(crate) fn check_recovers(
    chain: &KelChain,
    skip: usize,
    lookup: &dyn LogLookup,
) -> Result<(), FoldError> {
    let state = chain.state();
    for recover in state.recovers.iter().skip(skip) {
        let statement = recover.statement(&state.scid);
        for approval in &recover.approvals {
            check_approval(lookup, &statement, approval)?;
        }
    }
    Ok(())
}

fn check_approval(
    lookup: &dyn LogLookup,
    statement: &RecoverStatement,
    approval: &Approval,
) -> Result<(), FoldError> {
    let listing = lookup
        .key_listed(&approval.guardian, &approval.key_id, None)
        .map_err(|e| FoldError::GuardianLookupFailed(e.0))?;
    let sign = match listing {
        KeyListing::Valid { sign } => sign,
        KeyListing::Revoked => {
            return Err(FoldError::GuardianKeyRevoked(approval.guardian.clone()))
        }
        KeyListing::Unlisted => {
            return Err(FoldError::GuardianKeyUnlisted(approval.guardian.clone()))
        }
        KeyListing::LogUnavailable => {
            return Err(FoldError::GuardianLogUnavailable(approval.guardian.clone()))
        }
    };
    // A rule that depends on the guardian itself (only a person may be a guardian: an open
    // decision) goes here: `KeyListing::Valid` would carry the kind of the guardian's log, and
    // the rule would refuse with its own `FoldError` before the signature is checked.
    let signature = bs58::decode(&approval.sig).into_vec().unwrap_or_default();
    if !verify_signed(APPROVAL_DOMAIN, statement, &sign, &signature) {
        return Err(FoldError::ApprovalBadSignature(approval.guardian.clone()));
    }
    Ok(())
}

/// The statement a guardian signs to approve a `recover` that extends the head of `chain` with
/// `new_master` and `next`.
#[cfg(feature = "build")]
pub fn approval_statement(
    chain: &KelChain,
    new_master: &Multikey,
    next: &Hash,
) -> RecoverStatement {
    RecoverStatement {
        scid: chain.id().clone(),
        prev: chain.head().hash,
        new_master: new_master.clone(),
        next: next.clone(),
    }
}

/// A guardian's approval of `statement`, signed by its device key `key_id`.
#[cfg(feature = "build")]
pub fn sign_approval(
    statement: &RecoverStatement,
    guardian: &str,
    key_id: &str,
    signer: &dyn crate::build::Signer,
) -> Result<Approval, DomainError> {
    let signature = crate::build::sign_domain(APPROVAL_DOMAIN, statement, signer)?;
    Ok(Approval {
        guardian: guardian.to_string(),
        key_id: key_id.to_string(),
        sig: bs58::encode(signature).into_string(),
    })
}
