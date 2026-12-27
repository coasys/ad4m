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

use std::collections::BTreeSet;

use ad4m_hash_chain::{canonical_json, hash_bytes, Hash, Multikey};
use serde::{Deserialize, Serialize};

use crate::domain::{signing_bytes, verify_signed, DomainError};
use crate::event::Kind;
use crate::lookup::{ChainLookup, KeyListing, LogLookup, LookupError};
use crate::policy::{check_salt, FoldError, FormatError};
use crate::vrc::{check_vrc, is_nonce, Vrc};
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
    /// The in-person nonce the recovering device showed the guardian: base58btc of 16 bytes. The
    /// `recover` lists it in its `nonces`. Empty means the approval has none, and is refused.
    #[serde(default)]
    pub nonce: String,
    /// The guardian's copy of its relationship credential with the identity that recovers. The
    /// guardian holds it in its own private record; the recovering identity may have lost its
    /// copy. `None` is refused. The signature covers its id.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub vrc: Option<Vrc>,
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
    /// The in-person nonce of this approval.
    pub nonce: String,
    /// The id of the guardian's credential with the identity (`null` when it has none).
    pub vrc: Option<Hash>,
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
    /// The nonces the recovering device issued, as the event lists them.
    pub nonces: Vec<String>,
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
            nonce: approval.nonce.clone(),
            vrc: approval.vrc.as_ref().map(|v| v.id.clone()),
        }
    }
}

/// The structure rules of the approvals of a `recover`, on the revealed `policy`: no approval by
/// the owner, every approval by a guardian of the policy, one approval per guardian in
/// ascending order, at least `threshold` of them, and each carries a credential and a nonce.
///
/// The nonces: the recovering device issued them, and the `recover` lists them (`nonces`; the
/// new master signs the event). Each approval must carry one of them (a nonce that is missing, or
/// not 16 bytes of base58btc, is `ApprovalNonceMissing`; one that the list lacks is
/// `ApprovalNonceNotIssued`), no nonce may stand twice in the list or in the approvals
/// (`NonceReused`), and the list holds no nonce that no approval carries (`NoncesUnused`).
pub(crate) fn check_approvals(
    policy: &GuardianPolicy,
    owner: &str,
    nonces: &[String],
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
    let mut issued = BTreeSet::new();
    for nonce in nonces {
        if !issued.insert(nonce.as_str()) {
            return Err(FoldError::NonceReused(nonce.clone()));
        }
    }
    let mut used = BTreeSet::new();
    for approval in approvals {
        if approval.vrc.is_none() {
            return Err(FoldError::ApprovalNoCredential(approval.guardian.clone()));
        }
        if !is_nonce(&approval.nonce) {
            return Err(FoldError::ApprovalNonceMissing(approval.guardian.clone()));
        }
        if !issued.contains(approval.nonce.as_str()) {
            return Err(FoldError::ApprovalNonceNotIssued(approval.guardian.clone()));
        }
        if !used.insert(approval.nonce.as_str()) {
            return Err(FoldError::NonceReused(approval.nonce.clone()));
        }
    }
    if issued.len() != used.len() {
        return Err(FoldError::NoncesUnused);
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
        // The credential names a head of the owner's own log: the log up to the head the
        // `recover` extends answers for it, so the caller's lookup needs no log of the owner.
        let lookup = WithOwnLog {
            chain,
            last: recover.seq.saturating_sub(1),
            inner: lookup,
        };
        for approval in &recover.approvals {
            check_approval(
                &lookup,
                &state.did,
                &recover.statement(&state.scid, approval),
                approval,
            )?;
        }
    }
    Ok(())
}

/// The age rule of the credentials in `approvals`: each was issued at least `min_age_s` seconds
/// before `now_ms`. It needs a clock, which the fold lacks, so the host that holds the clock (the
/// store, when it accepts a `recover`) calls it. `issued_ms` is part of the terms both ends
/// signed, so a verifier trusts it as far as it trusts both keys. An approval without a
/// credential is `ApprovalNoCredential`.
pub fn check_credentials_old_enough(
    approvals: &[Approval],
    now_ms: u64,
    min_age_s: u64,
) -> Result<(), FoldError> {
    let min_age_ms = min_age_s.saturating_mul(1000);
    for approval in approvals {
        let vrc = approval
            .vrc
            .as_ref()
            .ok_or_else(|| FoldError::ApprovalNoCredential(approval.guardian.clone()))?;
        if vrc.issued_ms.saturating_add(min_age_ms) > now_ms {
            return Err(FoldError::CredentialTooYoung {
                guardian: approval.guardian.clone(),
                issued_ms: vrc.issued_ms,
                min_age_s,
            });
        }
    }
    Ok(())
}

/// A lookup that answers for the log being checked from that log, up to `last`, and for every
/// other identity from `inner`.
struct WithOwnLog<'a> {
    chain: &'a KelChain,
    last: u64,
    inner: &'a dyn LogLookup,
}

impl LogLookup for WithOwnLog<'_> {
    fn key_listed(
        &self,
        did: &str,
        key_id: &str,
        at_head: Option<&Hash>,
    ) -> Result<KeyListing, LookupError> {
        if self.chain.state().did == did {
            ChainLookup::new()
                .with_trusted(self.chain, self.last)
                .key_listed(did, key_id, at_head)
        } else {
            self.inner.key_listed(did, key_id, at_head)
        }
    }
}

fn check_approval(
    lookup: &dyn LogLookup,
    owner: &str,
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
    // The credential: the guardian's own copy, and it links exactly the guardian and the
    // identity that recovers. Its age needs a clock, which the fold lacks: the store checks it
    // (`identity-store/src/pending.rs`). `u64::MAX` lifts the check of a credential issued in
    // the future, which is the same clock rule.
    let vrc = approval
        .vrc
        .as_ref()
        .ok_or_else(|| FoldError::ApprovalNoCredential(guardian()))?;
    if vrc.partner_of(&approval.guardian) != Some(owner) {
        return Err(FoldError::CredentialNotBetween(guardian()));
    }
    check_vrc(vrc, lookup, u64::MAX).map_err(|e| FoldError::CredentialInvalid {
        guardian: guardian(),
        why: e.to_string(),
    })?;
    Ok(())
}

/// The statement a guardian signs to approve a `recover` that extends the head of `chain` with
/// `new_master` and `next`, with the in-person `nonce` the recovering device showed and the
/// guardian's credential `vrc` with the identity.
#[cfg(feature = "build")]
pub fn approval_statement(
    chain: &KelChain,
    guardian: &str,
    guardian_head: &GuardianHead,
    new_master: &Multikey,
    next: &Hash,
    nonce: &str,
    vrc: &Vrc,
) -> RecoverStatement {
    RecoverStatement {
        scid: chain.id().clone(),
        prev: chain.head().hash,
        new_master: new_master.clone(),
        next: next.clone(),
        guardian: guardian.to_string(),
        guardian_head: guardian_head.clone(),
        nonce: nonce.to_string(),
        vrc: Some(vrc.id.clone()),
    }
}

/// A guardian's approval of `statement`, signed by its device key `key_id`. `vrc` must be the
/// credential `statement` names: an approval that carries another one does not verify.
#[cfg(feature = "build")]
pub fn sign_approval(
    statement: &RecoverStatement,
    key_id: &str,
    vrc: Vrc,
    signer: &dyn crate::build::Signer,
) -> Result<Approval, DomainError> {
    let signature = crate::build::sign_domain(APPROVAL_DOMAIN, statement, signer)?;
    Ok(Approval {
        guardian: statement.guardian.clone(),
        key_id: key_id.to_string(),
        head: statement.guardian_head.clone(),
        nonce: statement.nonce.clone(),
        vrc: Some(vrc),
        sig: bs58::encode(signature).into_string(),
    })
}
