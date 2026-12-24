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
//!
//! An approval names the head of the guardian's own log, and the guardian signs it. The lookup
//! confirms that the head is in that log, and answers for the key as of that head: a key ended
//! at or before the head is refused, a key ended after it is accepted. Only a person may
//! guard: the answer carries the `Kind` of the guardian's log, and any kind but `Human` is
//! refused.

use ad4m_hash_chain::{canonical_json, hash_bytes, Hash, Multikey};
use serde::{Deserialize, Serialize};

use crate::domain::{signing_bytes, verify_signed, DomainError};
use crate::event::Kind;
use crate::lookup::{KeyListing, LogLookup, LookupError};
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
    /// The head of the guardian's log at which the guardian signed. The key is checked at this
    /// head, not at the head of any later day.
    pub head: GuardianHead,
    /// base58btc of the 64-byte signature over [`approval_bytes`].
    pub sig: String,
}

/// A head of a guardian's log: the seq of an event and its hash. An approval names it, so a
/// verifier checks the guardian's key as the log showed it then; the hash must be the hash of the
/// event at that seq in the guardian's log (a head of a fork is not a head).
#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct GuardianHead {
    pub seq: u64,
    pub hash: Hash,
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
    /// The DID of the guardian that signs.
    pub guardian: String,
    /// The head of the guardian's log at which the guardian signs.
    pub guardian_head: GuardianHead,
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
    pub fn statement(&self, scid: &str, approval: &Approval) -> RecoverStatement {
        RecoverStatement {
            scid: scid.to_string(),
            prev: self.prev.clone(),
            new_master: self.new_master.clone(),
            next: self.next.clone(),
            guardian: approval.guardian.clone(),
            guardian_head: approval.head.clone(),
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

/// Checks the approvals of every `recover` in `chain` against the guardians' logs. Each approval
/// must verify: its head is in the guardian's log, a device key of the guardian is listed and
/// not ended at that head, and the signature covers the statement of that `recover` (which
/// names the guardian and the head). Fails closed: a guardian whose log or head the lookup
/// cannot give, or a lookup that fails, refuses the `recover`.
///
/// A key that ends at the head or before it refuses the approval; a key that ends after it does
/// not, so the check gives the same answer on every later day.
pub fn verify_recover(chain: &KelChain, lookup: &dyn LogLookup) -> Result<(), FoldError> {
    verify_recovers_from(chain, 0, lookup)
}

/// [`verify_recover`] for the `recover` events at seq `from_seq` or later. A host that checked the
/// earlier ones when it appended them (a store that appends one `recover` at a time) needs only
/// the guardians' logs of the new one; a verifier that folds a log it never saw uses
/// [`verify_recover`], which checks them all.
pub fn verify_recovers_from(
    chain: &KelChain,
    from_seq: u64,
    lookup: &dyn LogLookup,
) -> Result<(), FoldError> {
    let state = chain.state();
    for recover in state.recovers.iter().filter(|r| r.seq >= from_seq) {
        for approval in &recover.approvals {
            check_approval(lookup, &recover.statement(&state.scid, approval), approval)?;
        }
    }
    Ok(())
}

fn check_approval(
    lookup: &dyn LogLookup,
    statement: &RecoverStatement,
    approval: &Approval,
) -> Result<(), FoldError> {
    let guardian = || approval.guardian.clone();
    let listing = lookup
        .key_listed(
            &approval.guardian,
            &approval.key_id,
            Some(&approval.head.hash),
        )
        .map_err(|e| match e {
            LookupError::NoLog(_) => FoldError::GuardianLogUnavailable(guardian()),
            LookupError::UnknownHead(_) => FoldError::GuardianHeadNotInLog(guardian()),
            LookupError::Failed(why) => FoldError::GuardianLookupFailed(why),
        })?;
    // The key ending after the head does not matter (`revoked_later` is for credentials): an
    // approval stays valid after its key ends, as an anchored link verdict does.
    let (sign, kind) = match listing {
        // The head names a seq as well as a hash: both must be the event of the guardian's log.
        KeyListing::Valid { seq, .. } if seq != approval.head.seq => {
            return Err(FoldError::GuardianHeadNotInLog(guardian()))
        }
        KeyListing::Valid { sign, kind, .. } => (sign, kind),
        KeyListing::Revoked | KeyListing::Unlinked => {
            return Err(FoldError::GuardianKeyRevoked(guardian()))
        }
        KeyListing::Unlisted => return Err(FoldError::GuardianKeyUnlisted(guardian())),
    };
    // Only a person may guard. The policy is a hash until a `recover` reveals it, so no earlier
    // step can know the kind of a guardian: the rule lives here.
    if kind != Kind::Human {
        return Err(FoldError::GuardianNotAPerson(approval.guardian.clone()));
    }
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
    guardian: &str,
    guardian_head: &GuardianHead,
    new_master: &Multikey,
    next: &Hash,
) -> RecoverStatement {
    RecoverStatement {
        scid: chain.id().clone(),
        prev: chain.head().hash,
        new_master: new_master.clone(),
        next: next.clone(),
        guardian: guardian.to_string(),
        guardian_head: guardian_head.clone(),
    }
}

/// A guardian's approval of `statement`, signed by its device key `key_id`.
#[cfg(feature = "build")]
pub fn sign_approval(
    statement: &RecoverStatement,
    key_id: &str,
    signer: &dyn crate::build::Signer,
) -> Result<Approval, DomainError> {
    let signature = crate::build::sign_domain(APPROVAL_DOMAIN, statement, signer)?;
    Ok(Approval {
        guardian: statement.guardian.clone(),
        key_id: key_id.to_string(),
        head: statement.guardian_head.clone(),
        sig: bs58::encode(signature).into_string(),
    })
}
