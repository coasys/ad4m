//! `KelPolicy`: the key log as a chain type on `ad4m-hash-chain` (rules K1–K15 in
//! section 5 of `docs-src/identity/did-scid-coasys-1.md`). The module checks canonical form,
//! `seq`, `prev` and the chain id first; the policy then decides who must sign and what the
//! event may do.

use ad4m_hash_chain::{decode_hash, verify_proof, ChainId, ChainPolicy, Hash, Multikey, Proof};
use std::collections::BTreeMap;

use crate::event::{DeviceKey, Event, KeyLife, Op, BOT_ACTIONS};
use crate::keys::{is_ed25519_multikey, is_usable_x25519_multikey, is_x25519_multikey};
use crate::state::{KeyRecord, KeyState};
use crate::{commitment, derive_scid, KeyId, DID_PREFIX, FORMAT, KEL_DOMAIN, PROOF_PURPOSE};

/// Why an event does not have the format-1 shape. Reaches callers as `FoldError::Format`.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum FormatError {
    #[error("format {0:?}, expected \"coasys/1\"")]
    Version(String),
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
    #[error("bot action {0:?} is not one of read, write, join")]
    UnknownAction(String),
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
    #[error("an incept must list at least one device key")]
    EmptyAdd,
    #[error("a revoke must name at least one key")]
    EmptyRevoke,
    #[error(
        "the event is {0} bytes of canonical JSON, above the limit of {limit}",
        limit = crate::EVENT_MAX_BYTES
    )]
    TooLarge(usize),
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
    #[error("NotABot: {0} carries no bot mark")]
    NotABot(KeyId),
    #[error("BotInIncept: an incept lists no bot key")]
    BotInIncept,
    #[error("EmptyScope: a bot scope names at least one action")]
    EmptyScope,
    #[error("AddNotOne: an add lists exactly one key")]
    AddNotOne,
    #[error("NextMismatch: master and salt do not hash to the committed next key")]
    NextMismatch,
    #[error("Ended: the log has ended")]
    Ended,
    #[error("UnsupportedKeyType: format 1 takes Ed25519 signing and X25519 encryption keys")]
    UnsupportedKeyType,
    #[error("CanWithoutBotMark: `can` on a key without `kind: \"bot\"`")]
    CanWithoutBotMark,
    #[error("ExpiresWithoutBotMark: `expires` on a key without `kind: \"bot\"`")]
    ExpiresWithoutBotMark,
}

impl FormatError {
    /// The variant name (`"UnknownField"`, …).
    pub fn name(&self) -> &'static str {
        match self {
            FormatError::Version(_) => "Version",
            FormatError::UnknownOp(_) => "UnknownOp",
            FormatError::UnknownField(_) => "UnknownField",
            FormatError::Missing(_) => "Missing",
            FormatError::Type(_) => "Type",
            FormatError::Float(_) => "Float",
            FormatError::BigInteger(_) => "BigInteger",
            FormatError::UnsupportedKind(_) => "UnsupportedKind",
            FormatError::UnknownAction(_) => "UnknownAction",
            FormatError::NotCanonical(_) => "NotCanonical",
            FormatError::NotJson(_) => "NotJson",
            FormatError::DuplicateMember(_) => "DuplicateMember",
            FormatError::Proof(_) => "Proof",
            FormatError::BadHash(_) => "BadHash",
            FormatError::BadSalt(_) => "BadSalt",
            FormatError::Scid { .. } => "Scid",
            FormatError::NotIncept => "NotIncept",
            FormatError::InceptAfterGenesis => "InceptAfterGenesis",
            FormatError::EmptyAdd => "EmptyAdd",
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
            FoldError::NotABot(_) => "NotABot",
            FoldError::BotInIncept => "BotInIncept",
            FoldError::EmptyScope => "EmptyScope",
            FoldError::AddNotOne => "AddNotOne",
            FoldError::NextMismatch => "NextMismatch",
            FoldError::Ended => "Ended",
            FoldError::UnsupportedKeyType => "UnsupportedKeyType",
            FoldError::CanWithoutBotMark => "CanWithoutBotMark",
            FoldError::ExpiresWithoutBotMark => "ExpiresWithoutBotMark",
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

    /// [`genesis`](Self::genesis) without the signature and duplicate-key checks (`Replay`):
    /// for [`crate::fold_stored`] only, on a host's own stored events. The state is the same.
    fn genesis_stored(&self, event: &Event) -> Result<(ChainId, KeyState), FoldError> {
        genesis(event, Replay::Stored)
    }

    /// [`apply`](Self::apply) without the signature and duplicate-key checks (`Replay`): for
    /// [`crate::fold_stored`] only, on a host's own stored events. The state changes the same.
    fn apply_stored(&self, state: &mut KeyState, event: &Event) -> Result<(), FoldError> {
        apply(state, event, Replay::Stored)
    }
}

/// Which replay runs: `Full`, every check (every event from outside), or `Stored`
/// ([`crate::fold_stored`], a host's own stored events, each of which passed `Full` when it was
/// stored). `Stored` leaves out the two checks that only refuse and cost the most: each proof's
/// signature, and the scan of every key for a duplicate signing or enc key (rule K8), which makes a
/// replay of a long log of rotations or adds quadratic. Which proofs an event carries, and every
/// other rule, are checked either way, and the state changes the same.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Replay {
    Full,
    Stored,
}

fn genesis(event: &Event, replay: Replay) -> Result<(ChainId, KeyState), FoldError> {
    check_format(event)?;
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
    if add.is_empty() {
        return Err(FormatError::EmptyAdd.into());
    }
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
            scopes: Vec::new(),
        }],
        next: Some(next.clone()),
        keys: BTreeMap::new(),
        ended: false,
    };
    for key in add {
        if matches!(key.life, KeyLife::Bot(_)) {
            return Err(FoldError::BotInIncept);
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
    check_format(event)?;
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
        } => {
            if !is_ed25519_multikey(master) {
                return Err(FoldError::UnsupportedKeyType);
            }
            if let Some(next) = next {
                check_hash(next)?;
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
                scopes: Vec::new(),
            });
            state.next = next.clone();
            if next.is_none() {
                // `next: null` ends the log: every key stops at this seq.
                state.ended = true;
                for record in state.masters.iter_mut().chain(state.keys.values_mut()) {
                    record.revoked.get_or_insert(seq);
                }
            }
        }
        Op::Scope { key, can, expires } => {
            check_actions(can)?;
            require_master(state, event, replay)?;
            let record = state
                .keys
                .get_mut(key)
                .ok_or_else(|| FoldError::UnknownKey(key.clone()))?;
            if record.revoked.is_some() {
                return Err(FoldError::RevokedKey(key.clone()));
            }
            if record.unlinked.is_some() {
                return Err(FoldError::UnlinkedKey(key.clone()));
            }
            if record.scopes.is_empty() {
                return Err(FoldError::NotABot(key.clone()));
            }
            record.scopes.push((
                seq,
                crate::event::BotScope {
                    can: can.clone(),
                    expires: *expires,
                },
            ));
        }
    }
    Ok(())
}

fn check_format(event: &Event) -> Result<(), FoldError> {
    if event.format != FORMAT {
        return Err(FormatError::Version(event.format.clone()).into());
    }
    Ok(())
}

fn check_hash(hash: &Hash) -> Result<(), FoldError> {
    decode_hash(hash)
        .map(|_| ())
        .map_err(|_| FormatError::BadHash(hash.clone()).into())
}

/// A next-key salt is base58btc of [`SALT_LEN`] bytes, nothing else (spec rule K13). The text
/// is bounded before decoding: 16 bytes take at most 22 base58 characters.
fn check_salt(salt: &str) -> Result<(), FoldError> {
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

fn check_actions(can: &[String]) -> Result<(), FoldError> {
    if can.is_empty() {
        return Err(FoldError::EmptyScope);
    }
    match can.iter().find(|a| !BOT_ACTIONS.contains(&a.as_str())) {
        Some(action) => Err(FormatError::UnknownAction(action.clone()).into()),
        None => Ok(()),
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
    // An enc key is one standing key's: a record is wrapped to it, so when one of two standing
    // keys that shared it is revoked, the other's wrap would still open the next version. A key
    // that has ended (revoked or unlinked) may pass its enc on: reusing it needs its secret, so
    // the new key has the same holder (a computer linked again after an unlink).
    if replay == Replay::Full
        && state.keys.values().any(|r| {
            r.revoked.is_none() && r.unlinked.is_none() && r.enc.as_ref() == Some(&key.enc)
        })
    {
        return Err(FoldError::DuplicateKey(key.enc.clone()));
    }
    let scopes = match &key.life {
        KeyLife::Standing => Vec::new(),
        KeyLife::Bot(scope) => {
            check_actions(&scope.can)?;
            vec![(seq, scope.clone())]
        }
    };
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
            scopes,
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

/// `add`, `revoke`, `scope`: the current master key signs, and no other key.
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
