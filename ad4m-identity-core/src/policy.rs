//! `KelPolicy`: the key log as a chain type on `ad4m-hash-chain` (rules K1–K15 in
//! section 5 of `docs-src/identity/did-scid-coasys-1.md`). The module checks canonical form,
//! `seq`, `prev` and the chain id first; the policy then decides who must sign and what the
//! event may do.

use ad4m_hash_chain::{decode_hash, verify_proof, ChainId, ChainPolicy, Hash, Multikey, Proof};
use std::collections::BTreeMap;

use crate::event::{DeviceKey, Event, KeyLife, Op};
use crate::keys::{is_ed25519_multikey, is_usable_x25519_multikey, is_x25519_multikey};
use crate::recovery::{check_approvals, policy_hash, AppliedRecover};
use crate::state::{KeyRecord, KeyState};
use crate::{commitment, derive_scid, format_number, KeyId, DID_PREFIX, KEL_DOMAIN, PROOF_PURPOSE};

/// Why an event does not have the format-1 shape. Reaches callers as `FoldError::Format`.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum FormatError {
    #[error("format {format:?}, expected \"coasys/1\"")]
    Version { format: String, seq: Option<u64> },
    #[error("unknown op {0:?}")]
    UnknownOp(String),
    #[error("unknown field {0:?}")]
    UnknownField(String),
    #[error("missing field {0:?}")]
    Missing(String),
    #[error("field {0:?} has the wrong JSON type")]
    Type(String),
    #[error("floating-point number {0}")]
    Float(String),
    #[error("integer {0} is at or above 2^53")]
    BigInteger(String),
    #[error("kind {0:?} is not supported by format 1")]
    UnsupportedKind(String),
    #[error("not canonical: {0}")]
    NotCanonical(String),
    #[error("the text is not JSON: {0}")]
    NotJson(String),
    #[error("an object names the member {0:?} twice")]
    DuplicateMember(String),
    #[error("bad proof member: {0}")]
    Proof(String),
    #[error("{0:?} is not a sha2-256 multihash")]
    BadHash(String),
    #[error("salt {0:?} is not base58btc of 16 bytes")]
    BadSalt(String),
    #[error("scid {got:?}, the incept derives {want:?}")]
    Scid { want: String, got: String },
    #[error("the first event of a log must be an incept")]
    NotIncept,
    #[error("an incept may only open a log")]
    InceptAfterGenesis,
    #[error("a revoke must name at least one key")]
    EmptyRevoke,
    #[error(
        "the event is {0} bytes of canonical JSON, above the limit of {limit}",
        limit = crate::EVENT_MAX_BYTES
    )]
    TooLarge(usize),
}

/// The refusal's text for a log with a later-format event at `seq` ([`FormatError::later_format`]):
/// the executor answers it as `409`, the direct store path as the same error. Starts with the
/// code `newer-format:`, which a client reads back as one named error.
pub fn newer_format_message(seq: u64, format: &str) -> String {
    format!(
        "newer-format: event {seq} of this identity uses {format}; install the latest Coasys on this device"
    )
}

/// The KEL's own refusals. They reach callers as `ChainError::Policy(FoldError)`.
/// Wrong seq, wrong prev and a different scid are `ChainError::Seq`, `Prev` and `WrongChain`.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum FoldError {
    #[error("Format: {0}")]
    Format(FormatError),
    #[error("MissingProof: no proof by {0}")]
    MissingProof(KeyId),
    #[error("BadProof: the proof by {0} does not hold")]
    BadProof(KeyId),
    #[error("UnknownKey: {0}")]
    UnknownKey(KeyId),
    #[error("RevokedKey: {0}")]
    RevokedKey(KeyId),
    #[error("UnlinkedKey: {0}")]
    UnlinkedKey(KeyId),
    #[error("DuplicateKey: {0} is already in the log")]
    DuplicateKey(Multikey),
    #[error("KeyIdOrder: key id {got}, expected {want}")]
    KeyIdOrder { want: KeyId, got: KeyId },
    #[error("BotInIncept: an incept lists no bot key")]
    BotInIncept,
    #[error("SignInInIncept: an incept lists no sign-in key")]
    SignInInIncept,
    #[error("AddNotOne: an add lists exactly one key")]
    AddNotOne,
    #[error("NextMismatch: master and salt do not hash to the committed next key")]
    NextMismatch,
    #[error("Ended: the log has ended")]
    Ended,
    #[error("UnsupportedKeyType: format 1 takes Ed25519 signing and X25519 encryption keys")]
    UnsupportedKeyType,
    #[error("FormatDecrease: format {to} after format {from}")]
    FormatDecrease { from: u32, to: u32 },
    #[error("OpNotInFormat: op {op:?} is not an op of {format:?}")]
    OpNotInFormat { op: &'static str, format: String },
    #[error("NoGuardians: the log holds no guard")]
    NoGuardians,
    #[error("PolicyHashMismatch: the policy does not hash to the recovery the log holds")]
    PolicyHashMismatch,
    #[error("GuardiansNotSorted: the guardians are not in ascending order")]
    GuardiansNotSorted,
    #[error("DuplicateGuardian: {0} is listed twice")]
    DuplicateGuardian(String),
    #[error("GuardianNotDid: {0:?} is not a did:scid:coasys:1 DID")]
    GuardianNotDid(String),
    #[error("ThresholdOutOfRange: threshold {threshold} of {guardians} guardians")]
    ThresholdOutOfRange { threshold: u32, guardians: usize },
    #[error("OwnerIsGuardian: the identity is among its own guardians")]
    OwnerIsGuardian,
    #[error("SelfApproval: the identity approves its own recover")]
    SelfApproval,
    #[error("ApprovalNotGuardian: {0} is not a guardian of the policy")]
    ApprovalNotGuardian(String),
    #[error("ApprovalOrder: the approvals are not in ascending order of guardian")]
    ApprovalOrder,
    #[error("DuplicateApproval: {0} approves twice")]
    DuplicateApproval(String),
    #[error("ThresholdNotMet: {have} approvals, {need} needed")]
    ThresholdNotMet { have: usize, need: u32 },
    #[error("UnlinkMismatch: a recover unlinks exactly the device keys that are still active")]
    UnlinkMismatch,
    #[error("ApprovalsUnchecked: the log holds a recover whose approvals nobody checked against the guardians' logs; use fold_with or import_with")]
    ApprovalsUnchecked,
    #[error("ApprovalBadSignature: the approval by {0} does not verify")]
    ApprovalBadSignature(String),
    #[error("GuardianKeyRevoked: the key of {0} is ended")]
    GuardianKeyRevoked(String),
    #[error(
        "GuardianKeyUnlisted: the log of {0} does not list the key as a device key of the person"
    )]
    GuardianKeyUnlisted(String),
    #[error("GuardianLogUnavailable: no log of {0}")]
    GuardianLogUnavailable(String),
    #[error(
        "GuardianHeadNotInLog: the head the approval of {0} names is not in the guardian's log"
    )]
    GuardianHeadNotInLog(String),
    #[error("GuardianNotAPerson: the log of {0} is not of kind person")]
    GuardianNotAPerson(String),
    #[error("ApprovalNoCredential: the approval by {0} carries no relationship credential")]
    ApprovalNoCredential(String),
    #[error("CredentialNotBetween: the credential in the approval by {0} does not link that guardian and this identity")]
    CredentialNotBetween(String),
    #[error(
        "CredentialInvalid: the credential in the approval by {guardian} does not stand: {why}"
    )]
    CredentialInvalid { guardian: String, why: String },
    #[error("CredentialTooYoung: the credential in the approval by {guardian} was issued at {issued_ms} ms, less than {min_age_s} s before the store's clock")]
    CredentialTooYoung {
        guardian: String,
        issued_ms: u64,
        min_age_s: u64,
    },
    #[error("ApprovalNonceMissing: the approval by {0} carries no nonce, or one that is not 16 bytes of base58btc")]
    ApprovalNonceMissing(String),
    #[error("ApprovalNonceNotIssued: the nonce in the approval by {0} is not in the list of nonces the recover names")]
    ApprovalNonceNotIssued(String),
    #[error("NonceReused: the nonce {0} is used twice")]
    NonceReused(String),
    #[error("NoncesUnused: the recover lists a nonce that no approval carries")]
    NoncesUnused,
    #[error("GuardianLookupFailed: {0}")]
    GuardianLookupFailed(String),
}

impl FormatError {
    /// `Some((seq, format))` when this is a later format of this identity: `coasys/<n>` with
    /// n > 1 (at most 4 digits) at seq > 0. A different format at seq 0, or a malformed or
    /// longer format string, is a plain invalid event: the format string goes into the text a
    /// person reads and into a 409, so it stays short.
    pub fn later_format(&self) -> Option<(u64, String)> {
        let FormatError::Version {
            format,
            seq: Some(seq),
        } = self
        else {
            return None;
        };
        let n = format.strip_prefix("coasys/")?;
        let canonical = (1..=4).contains(&n.len())
            && n.bytes().all(|b| b.is_ascii_digit())
            && !n.starts_with('0');
        (canonical && n != "1" && *seq > 0).then(|| (*seq, format.clone()))
    }

    /// The variant name (`"UnknownField"`, …).
    pub fn name(&self) -> &'static str {
        match self {
            FormatError::Version { .. } => "Version",
            FormatError::UnknownOp(_) => "UnknownOp",
            FormatError::UnknownField(_) => "UnknownField",
            FormatError::Missing(_) => "Missing",
            FormatError::Type(_) => "Type",
            FormatError::Float(_) => "Float",
            FormatError::BigInteger(_) => "BigInteger",
            FormatError::UnsupportedKind(_) => "UnsupportedKind",
            FormatError::NotCanonical(_) => "NotCanonical",
            FormatError::NotJson(_) => "NotJson",
            FormatError::DuplicateMember(_) => "DuplicateMember",
            FormatError::Proof(_) => "Proof",
            FormatError::BadHash(_) => "BadHash",
            FormatError::BadSalt(_) => "BadSalt",
            FormatError::Scid { .. } => "Scid",
            FormatError::NotIncept => "NotIncept",
            FormatError::InceptAfterGenesis => "InceptAfterGenesis",
            FormatError::EmptyRevoke => "EmptyRevoke",
            FormatError::TooLarge(_) => "TooLarge",
        }
    }
}

impl FoldError {
    /// The variant name: the `reason` of a `policy` error code and the store's 400 body.
    pub fn name(&self) -> &'static str {
        match self {
            FoldError::Format(_) => "Format",
            FoldError::MissingProof(_) => "MissingProof",
            FoldError::BadProof(_) => "BadProof",
            FoldError::UnknownKey(_) => "UnknownKey",
            FoldError::RevokedKey(_) => "RevokedKey",
            FoldError::UnlinkedKey(_) => "UnlinkedKey",
            FoldError::DuplicateKey(_) => "DuplicateKey",
            FoldError::KeyIdOrder { .. } => "KeyIdOrder",
            FoldError::BotInIncept => "BotInIncept",
            FoldError::SignInInIncept => "SignInInIncept",
            FoldError::AddNotOne => "AddNotOne",
            FoldError::NextMismatch => "NextMismatch",
            FoldError::Ended => "Ended",
            FoldError::UnsupportedKeyType => "UnsupportedKeyType",
            FoldError::FormatDecrease { .. } => "FormatDecrease",
            FoldError::OpNotInFormat { .. } => "OpNotInFormat",
            FoldError::NoGuardians => "NoGuardians",
            FoldError::PolicyHashMismatch => "PolicyHashMismatch",
            FoldError::GuardiansNotSorted => "GuardiansNotSorted",
            FoldError::DuplicateGuardian(_) => "DuplicateGuardian",
            FoldError::GuardianNotDid(_) => "GuardianNotDid",
            FoldError::ThresholdOutOfRange { .. } => "ThresholdOutOfRange",
            FoldError::OwnerIsGuardian => "OwnerIsGuardian",
            FoldError::SelfApproval => "SelfApproval",
            FoldError::ApprovalNotGuardian(_) => "ApprovalNotGuardian",
            FoldError::ApprovalOrder => "ApprovalOrder",
            FoldError::DuplicateApproval(_) => "DuplicateApproval",
            FoldError::ThresholdNotMet { .. } => "ThresholdNotMet",
            FoldError::UnlinkMismatch => "UnlinkMismatch",
            FoldError::ApprovalsUnchecked => "ApprovalsUnchecked",
            FoldError::ApprovalBadSignature(_) => "ApprovalBadSignature",
            FoldError::GuardianKeyRevoked(_) => "GuardianKeyRevoked",
            FoldError::GuardianKeyUnlisted(_) => "GuardianKeyUnlisted",
            FoldError::GuardianLogUnavailable(_) => "GuardianLogUnavailable",
            FoldError::GuardianHeadNotInLog(_) => "GuardianHeadNotInLog",
            FoldError::GuardianNotAPerson(_) => "GuardianNotAPerson",
            FoldError::ApprovalNoCredential(_) => "ApprovalNoCredential",
            FoldError::CredentialNotBetween(_) => "CredentialNotBetween",
            FoldError::CredentialInvalid { .. } => "CredentialInvalid",
            FoldError::CredentialTooYoung { .. } => "CredentialTooYoung",
            FoldError::ApprovalNonceMissing(_) => "ApprovalNonceMissing",
            FoldError::ApprovalNonceNotIssued(_) => "ApprovalNonceNotIssued",
            FoldError::NonceReused(_) => "NonceReused",
            FoldError::NoncesUnused => "NoncesUnused",
            FoldError::GuardianLookupFailed(_) => "GuardianLookupFailed",
        }
    }
}

impl From<FormatError> for FoldError {
    fn from(e: FormatError) -> Self {
        FoldError::Format(e)
    }
}

/// The KEL's chain type. The module checks `seq`, `prev` and the chain id first, then calls the policy.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct KelPolicy;

impl ChainPolicy for KelPolicy {
    type Entry = Event;
    type State = KeyState;
    type Error = FoldError;
    const TYPE: &'static str = "coasys:kel";
    const DOMAIN: &'static str = KEL_DOMAIN;

    /// Event #0 (spec rules K1–K4): the SCID and the `incept` signers. The chain id is the SCID.
    fn genesis(&self, event: &Event) -> Result<(ChainId, KeyState), FoldError> {
        genesis(event, Replay::Full)
    }

    fn chain_of(&self, event: &Event) -> ChainId {
        event.scid.clone()
    }

    /// Spec rules K5–K15. Calls `verify_proof` with the key that `KeyState` names and the
    /// domain "coasys:kel".
    fn apply(&self, state: &mut KeyState, event: &Event) -> Result<(), FoldError> {
        apply(state, event, Replay::Full)
    }

    /// [`genesis`](Self::genesis) without the checks `Replay::Stored` leaves out:
    /// for [`crate::fold_stored`] only, on a host's own stored events. The state is the same.
    fn genesis_stored(&self, event: &Event) -> Result<(ChainId, KeyState), FoldError> {
        genesis(event, Replay::Stored)
    }

    /// [`apply`](Self::apply) without the checks `Replay::Stored` leaves out: for
    /// [`crate::fold_stored`] only, on a host's own stored events. The state changes the same.
    fn apply_stored(&self, state: &mut KeyState, event: &Event) -> Result<(), FoldError> {
        apply(state, event, Replay::Stored)
    }
}

/// Which replay runs: `Full`, every check (every event from outside), or `Stored`
/// ([`crate::fold_stored`], a host's own stored events, each of which passed `Full` when it was
/// stored). `Stored` leaves out checks that only refuse: each proof's signature, a duplicate
/// signing key (a master on `rotate` included; K8), a duplicate or a small-order `enc` (K9);
/// [`crate::fold_stored`] says why. Which proofs an event carries, and every other rule, are
/// checked either way, and the state changes the same.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Replay {
    Full,
    Stored,
}

fn genesis(event: &Event, replay: Replay) -> Result<(ChainId, KeyState), FoldError> {
    check_format(event, None)?;
    let Op::Incept {
        kind,
        master,
        next,
        add,
    } = &event.op
    else {
        return Err(FormatError::NotIncept.into());
    };
    let want = derive_scid(event)?;
    if want != event.scid {
        return Err(FormatError::Scid {
            want,
            got: event.scid.clone(),
        }
        .into());
    }
    if !is_ed25519_multikey(master) {
        return Err(FoldError::UnsupportedKeyType);
    }
    check_hash(next)?;
    let mut state = KeyState {
        did: format!("{DID_PREFIX}{}", event.scid),
        scid: event.scid.clone(),
        kind: *kind,
        masters: vec![KeyRecord {
            id: "m0".into(),
            sign: master.clone(),
            enc: None,
            added: 0,
            revoked: None,
            unlinked: None,
            revoked_since: None,
            bot: false,
            sign_in: false,
        }],
        next: Some(next.clone()),
        keys: BTreeMap::new(),
        encs: Default::default(),
        ended: false,
        format: 1,
        recovery: None,
        guard_seq: None,
        recovers: Vec::new(),
    };
    for key in add {
        match key.life {
            KeyLife::Standing => {}
            KeyLife::Bot => return Err(FoldError::BotInIncept),
            KeyLife::SignIn => return Err(FoldError::SignInInIncept),
        }
        insert_key(&mut state, key, 0, replay)?;
    }
    let mut signers: Vec<(KeyId, Multikey)> = vec![("m0".into(), master.clone())];
    signers.extend(add.iter().map(|k| (k.id.clone(), k.sign.clone())));
    check_signers(&state.did, event, &signers, replay)?;
    Ok((event.scid.clone(), state))
}

fn apply(state: &mut KeyState, event: &Event, replay: Replay) -> Result<(), FoldError> {
    if state.ended {
        return Err(FoldError::Ended);
    }
    state.format = check_format(event, Some(state.format))?;
    let seq = event.seq;
    match &event.op {
        Op::Incept { .. } => return Err(FormatError::InceptAfterGenesis.into()),
        Op::Add { add, .. } => {
            let [key] = add.as_slice() else {
                return Err(FoldError::AddNotOne);
            };
            require_master(state, event, replay)?;
            insert_key(state, key, seq, replay)?;
        }
        Op::Revoke { revoke, since } => {
            if revoke.is_empty() {
                return Err(FormatError::EmptyRevoke.into());
            }
            require_master(state, event, replay)?;
            revoke_keys(state, revoke, seq, *since)?;
        }
        Op::Unlink { unlink } => {
            let record = state
                .keys
                .get(unlink)
                .ok_or_else(|| FoldError::UnknownKey(unlink.clone()))?;
            if record.revoked.is_some() {
                return Err(FoldError::RevokedKey(unlink.clone()));
            }
            if record.unlinked.is_some() {
                return Err(FoldError::UnlinkedKey(unlink.clone()));
            }
            let method = format!("{}#{unlink}", state.did);
            if event.proof.iter().any(|p| p.verification_method == method) {
                // the key unlinks itself: its proof only
                let signer = (unlink.clone(), record.sign.clone());
                check_signers(&state.did, event, &[signer], replay)?;
            } else {
                require_master(state, event, replay)?;
            }
            if let Some(record) = state.keys.get_mut(unlink) {
                record.unlinked = Some(seq);
            }
        }
        Op::Rotate {
            master,
            salt,
            next,
            unlink,
            recovery,
        } => {
            if !is_ed25519_multikey(master) {
                return Err(FoldError::UnsupportedKeyType);
            }
            if let Some(next) = next {
                check_hash(next)?;
            }
            if let Some(recovery) = recovery {
                check_hash(recovery)?;
            }
            check_salt(salt)?;
            if state.next.as_deref() != Some(commitment(master, salt).as_str()) {
                return Err(FoldError::NextMismatch);
            }
            if replay == Replay::Full && state.key_id_of(master).is_some() {
                return Err(FoldError::DuplicateKey(master.clone()));
            }
            let id = state.next_master_id();
            check_signers(&state.did, event, &[(id.clone(), master.clone())], replay)?;
            // the rotation drops these keys as an `unlink` would: never revoked
            for id in unlink {
                let record = state
                    .keys
                    .get_mut(id)
                    .ok_or_else(|| FoldError::UnknownKey(id.clone()))?;
                if record.revoked.is_some() {
                    return Err(FoldError::RevokedKey(id.clone()));
                }
                if record.unlinked.is_some() {
                    return Err(FoldError::UnlinkedKey(id.clone()));
                }
                record.unlinked = Some(seq);
            }
            if let Some(old) = state.masters.last_mut() {
                old.revoked = Some(seq);
            }
            state.masters.push(KeyRecord {
                id,
                sign: master.clone(),
                enc: None,
                added: seq,
                revoked: None,
                unlinked: None,
                revoked_since: None,
                bot: false,
                sign_in: false,
            });
            // A rotate by the words replaces the guardian policy at once; without `recovery`
            // the policy the log holds stays.
            if let Some(recovery) = recovery {
                state.recovery = Some(recovery.clone());
                state.guard_seq = Some(seq);
            }
            state.next = next.clone();
            if next.is_none() {
                // `next: null` ends the log: every key stops at this seq.
                state.ended = true;
                for record in state.masters.iter_mut().chain(state.keys.values_mut()) {
                    record.revoked.get_or_insert(seq);
                }
            }
        }
        Op::Guard { recovery } => {
            check_hash(recovery)?;
            require_master(state, event, replay)?;
            state.recovery = Some(recovery.clone());
            state.guard_seq = Some(seq);
        }
        Op::Recover {
            policy,
            new_master,
            next,
            nonces,
            approvals,
            unlink,
        } => apply_recover(
            state, event, replay, policy, new_master, next, nonces, approvals, unlink,
        )?,
    }
    Ok(())
}

/// The structure rules of a `recover` (see `docs-src/identity/format-2-guardian-check.md`):
/// the revealed policy is the one the log committed to, it is well formed, enough distinct
/// guardians approve, and the new master key signs. The guardians' keys are not checked here:
/// they sit in other logs ([`crate::recovery::verify_recover`]).
#[allow(clippy::too_many_arguments)]
fn apply_recover(
    state: &mut KeyState,
    event: &Event,
    replay: Replay,
    policy: &crate::recovery::GuardianPolicy,
    new_master: &Multikey,
    next: &Hash,
    nonces: &[String],
    approvals: &[crate::recovery::Approval],
    unlink: &[KeyId],
) -> Result<(), FoldError> {
    let seq = event.seq;
    let committed = state.recovery.clone().ok_or(FoldError::NoGuardians)?;
    if policy_hash(policy)? != committed {
        return Err(FoldError::PolicyHashMismatch);
    }
    policy.check(&state.did)?;
    check_approvals(policy, &state.did, nonces, approvals)?;
    if !is_ed25519_multikey(new_master) {
        return Err(FoldError::UnsupportedKeyType);
    }
    if replay == Replay::Full && state.key_id_of(new_master).is_some() {
        return Err(FoldError::DuplicateKey(new_master.clone()));
    }
    check_hash(next)?;
    let active: Vec<&KeyId> = state
        .keys
        .iter()
        .filter(|(_, r)| r.revoked.is_none() && r.unlinked.is_none())
        .map(|(id, _)| id)
        .collect();
    if !active.iter().copied().eq(unlink.iter()) {
        return Err(FoldError::UnlinkMismatch);
    }
    let prev = event
        .prev
        .clone()
        .ok_or_else(|| FormatError::Missing("prev".into()))?;
    // No key of this log proves a recover. The new master signs it, to show it holds the key.
    let id = state.next_master_id();
    check_signers(
        &state.did,
        event,
        &[(id.clone(), new_master.clone())],
        replay,
    )?;
    for key in unlink {
        if let Some(record) = state.keys.get_mut(key) {
            record.unlinked = Some(seq);
        }
    }
    if let Some(old) = state.masters.last_mut() {
        old.revoked = Some(seq);
    }
    state.masters.push(KeyRecord {
        id,
        sign: new_master.clone(),
        enc: None,
        added: seq,
        revoked: None,
        unlinked: None,
        revoked_since: None,
        bot: false,
        sign_in: false,
    });
    state.next = Some(next.clone());
    // The policy is revealed: the commitment is spent, and the new master guards afresh.
    state.recovery = None;
    state.guard_seq = None;
    state.recovers.push(AppliedRecover {
        seq,
        prev,
        new_master: new_master.clone(),
        next: next.clone(),
        guardians: policy.guardians.clone(),
        threshold: policy.threshold,
        nonces: nonces.to_vec(),
        approvals: approvals.to_vec(),
    });
    Ok(())
}

/// The number of the event's format, after the rules of the formats: a format the build does
/// not know is `Version`; a log opens in format 1; the number never goes down; `guard` and
/// `recover` are ops of format 2 only. `before` is the format of the log so far (`None` at #0).
fn check_format(event: &Event, before: Option<u32>) -> Result<u32, FoldError> {
    let Some(number) = format_number(&event.format) else {
        return Err(FormatError::Version {
            format: event.format.clone(),
            seq: Some(event.seq),
        }
        .into());
    };
    match before {
        None if number != 1 => {
            return Err(FormatError::Version {
                format: event.format.clone(),
                seq: Some(event.seq),
            }
            .into())
        }
        Some(from) if number < from => return Err(FoldError::FormatDecrease { from, to: number }),
        _ => {}
    }
    let format_2_only = matches!(
        event.op,
        Op::Guard { .. }
            | Op::Recover { .. }
            | Op::Rotate {
                recovery: Some(_),
                ..
            }
    );
    if format_2_only && number != 2 {
        return Err(FoldError::OpNotInFormat {
            op: event.op.name(),
            format: event.format.clone(),
        });
    }
    Ok(number)
}

fn check_hash(hash: &Hash) -> Result<(), FoldError> {
    decode_hash(hash)
        .map(|_| ())
        .map_err(|_| FormatError::BadHash(hash.clone()).into())
}

/// A next-key salt is base58btc of [`SALT_LEN`] bytes, nothing else (spec rule K13). The text
/// is bounded before decoding: 16 bytes take at most 22 base58 characters.
pub(crate) fn check_salt(salt: &str) -> Result<(), FoldError> {
    let ok = salt.len() <= 22
        && bs58::decode(salt)
            .into_vec()
            .is_ok_and(|bytes| bytes.len() == crate::SALT_LEN);
    if ok {
        Ok(())
    } else {
        Err(FormatError::BadSalt(salt.to_string()).into())
    }
}

/// Spec rules K7, K8, K9 and K15 for one listed key, then adds it at `seq`.
fn insert_key(
    state: &mut KeyState,
    key: &DeviceKey,
    seq: u64,
    replay: Replay,
) -> Result<(), FoldError> {
    let want = state.next_device_id();
    if key.id != want {
        return Err(FoldError::KeyIdOrder {
            want,
            got: key.id.clone(),
        });
    }
    if !is_ed25519_multikey(&key.sign) || !is_x25519_multikey(&key.enc) {
        return Err(FoldError::UnsupportedKeyType);
    }
    // A new key's enc is one a key exchange makes secret (not a small-order point, which every
    // sender derives the same secret for). Logs already holding such a key replay as stored.
    if replay == Replay::Full && !is_usable_x25519_multikey(&key.enc) {
        return Err(FoldError::UnsupportedKeyType);
    }
    if replay == Replay::Full && state.key_id_of(&key.sign).is_some() {
        return Err(FoldError::DuplicateKey(key.sign.clone()));
    }
    // An enc key belongs to one key of the log, for good: a record is wrapped to it, and whoever
    // held an ended key (revoked, or unlinked) may still hold its secret, so a new key with that
    // enc would open every later version for them. A device linked again gets a new enc.
    if replay == Replay::Full && state.encs.contains(&key.enc) {
        return Err(FoldError::DuplicateKey(key.enc.clone()));
    }
    state.encs.insert(key.enc.clone());
    state.keys.insert(
        key.id.clone(),
        KeyRecord {
            id: key.id.clone(),
            sign: key.sign.clone(),
            enc: Some(key.enc.clone()),
            added: seq,
            revoked: None,
            unlinked: None,
            revoked_since: None,
            bot: key.life == KeyLife::Bot,
            sign_in: key.life == KeyLife::SignIn,
        },
    );
    Ok(())
}

fn revoke_keys(
    state: &mut KeyState,
    ids: &[KeyId],
    seq: u64,
    since: Option<u64>,
) -> Result<(), FoldError> {
    for id in ids {
        let record = state
            .keys
            .get_mut(id)
            .ok_or_else(|| FoldError::UnknownKey(id.clone()))?;
        if record.revoked.is_some() {
            return Err(FoldError::RevokedKey(id.clone()));
        }
        record.revoked = Some(seq);
        record.revoked_since = since;
    }
    Ok(())
}

/// `add`, `revoke`: the current master key signs, and no other key.
fn require_master(state: &KeyState, event: &Event, replay: Replay) -> Result<(), FoldError> {
    let master = state.current_master().ok_or(FoldError::Ended)?;
    check_signers(
        &state.did,
        event,
        &[(master.id.clone(), master.sign.clone())],
        replay,
    )
}

/// Spec rules K4 and K10: each listed signer has exactly one proof, naming `<did>#<id>`, purpose
/// `assertionMethod`, domain `coasys:kel`, that verifies under its key. Any other proof fails.
/// With `Replay::Stored` the proofs are matched to their signers as above, and only
/// `verify_proof` is left out.
fn check_signers(
    did: &str,
    event: &Event,
    signers: &[(KeyId, Multikey)],
    replay: Replay,
) -> Result<(), FoldError> {
    for (id, key) in signers {
        let method = format!("{did}#{id}");
        let mut matching = event
            .proof
            .iter()
            .filter(|p| p.verification_method == method);
        let proof: &Proof = matching
            .next()
            .ok_or_else(|| FoldError::MissingProof(id.clone()))?;
        if matching.next().is_some() || proof.proof_purpose != PROOF_PURPOSE {
            return Err(FoldError::BadProof(id.clone()));
        }
        if replay == Replay::Full {
            verify_proof(event, proof, key, KEL_DOMAIN)
                .map_err(|_| FoldError::BadProof(id.clone()))?;
        }
    }
    if let Some(extra) = event.proof.iter().find(|p| {
        !signers
            .iter()
            .any(|(id, _)| p.verification_method == format!("{did}#{id}"))
    }) {
        let named = extra
            .verification_method
            .strip_prefix(did)
            .and_then(|rest| rest.strip_prefix('#'))
            .unwrap_or(&extra.verification_method);
        return Err(FoldError::BadProof(named.to_string()));
    }
    Ok(())
}
