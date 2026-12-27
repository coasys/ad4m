//! Event builders (feature `build`). The caller holds the keys: an `*_unsigned` builder gives
//! the event with no proof, [`signing_input`] gives the bytes each key signs, and
//! [`attach_proof`] adds the proof from a signature. The [`Signer`] forms do all three with a
//! key that may live in memory, an OS keychain or an executor wallet.
//!
//! Builders shape events; they do not decide validity. `fold` and `Chain::append` do.

use ad4m_hash_chain::{encode_proof_value, Hash, Multikey, Proof};
use serde::Serialize;

use crate::domain::{signing_bytes, DomainError};
use crate::event::{DeviceKey, Event, KeyLife, Kind, Op};
use crate::link::{ClaimView, Offer, OfferKind};
use crate::policy::FormatError;
use crate::{
    commitment, derive_scid, did_of, policy_hash, verification_method, Approval, GuardianPolicy,
    KelChain, KeyId, FORMAT, FORMAT_2, KEL_DOMAIN, PROOF_PURPOSE, SCID_PLACEHOLDER,
};

/// Hides where a key lives: memory, an OS keychain, an executor wallet.
pub trait Signer {
    /// The signing multikey (`z6Mk…`).
    fn key(&self) -> Multikey;
    /// The Ed25519 signature of `bytes`.
    fn sign(&self, bytes: &[u8]) -> [u8; 64];
}

impl Signer for ed25519_dalek::SigningKey {
    fn key(&self) -> Multikey {
        ad4m_hash_chain::encode_ed25519_multikey(self.verifying_key().as_bytes())
    }
    fn sign(&self, bytes: &[u8]) -> [u8; 64] {
        ed25519_dalek::Signer::sign(self, bytes).to_bytes()
    }
}

/// Why a builder cannot shape an event.
#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum BuildError {
    #[error("{0}")]
    Format(#[from] FormatError),
    #[error("the log has ended")]
    Ended,
    #[error("the signer is not the current master key")]
    NotCurrentMaster,
    #[error("the signer is not the device key the log lists under that id")]
    NotTheKey,
    #[error("the revealed key and salt do not hash to the committed next key")]
    NextMismatch,
    #[error("the event already carries a proof by {0}")]
    AlreadySigned(KeyId),
}

/// `seq`, `prev` and `scid` of the event after the chain's head.
fn after_head(chain: &KelChain) -> Result<(u64, Hash, String), BuildError> {
    if chain.state().ended {
        return Err(BuildError::Ended);
    }
    let head = chain.head();
    Ok((head.seq + 1, head.hash, chain.id().clone()))
}

/// The event after the head, in the format of the log so far (a log never goes back to format 1
/// once a format-2 event is in it).
fn later(chain: &KelChain, op: Op) -> Result<Event, BuildError> {
    let format = if chain.state().format >= 2 {
        FORMAT_2
    } else {
        FORMAT
    };
    later_in(chain, format, op)
}

fn later_in(chain: &KelChain, format: &str, op: Op) -> Result<Event, BuildError> {
    let (seq, prev, scid) = after_head(chain)?;
    Ok(Event {
        format: format.to_string(),
        scid,
        seq,
        prev: Some(prev),
        op,
        proof: Vec::new(),
    })
}

/// Event #0 of a person's log with its SCID (spec section 4) and no proof. Device ids must run `d1`, `d2`, ….
pub fn incept_unsigned(
    master: &Multikey,
    next: Hash,
    devices: Vec<DeviceKey>,
) -> Result<Event, BuildError> {
    let mut event = Event {
        format: FORMAT.to_string(),
        scid: SCID_PLACEHOLDER.to_string(),
        seq: 0,
        prev: None,
        op: Op::Incept {
            kind: Kind::Human,
            master: master.clone(),
            next,
            add: devices,
        },
        proof: Vec::new(),
    };
    event.scid = derive_scid(&event)?;
    Ok(event)
}

/// An `add` of one key after the head. `device.id` must be `state().next_device_id()`.
pub fn add_unsigned(
    chain: &KelChain,
    device: DeviceKey,
    offer: &str,
    co_sig: &str,
) -> Result<Event, BuildError> {
    later(
        chain,
        Op::Add {
            add: vec![device],
            offer: offer.to_string(),
            co_sig: co_sig.to_string(),
        },
    )
}

/// A `revoke` of device keys after the head. `since` (ms since the epoch) is the time from
/// which the person no longer trusts them; `None` means the revoke's own append time.
pub fn revoke_unsigned(
    chain: &KelChain,
    keys: &[KeyId],
    since: Option<u64>,
) -> Result<Event, BuildError> {
    later(
        chain,
        Op::Revoke {
            revoke: keys.to_vec(),
            since,
        },
    )
}

/// An `unlink` of one device key after the head, with no proof.
pub fn unlink_unsigned(chain: &KelChain, key: &KeyId) -> Result<Event, BuildError> {
    later(
        chain,
        Op::Unlink {
            unlink: key.clone(),
        },
    )
}

/// A `guard` (format 2) after the head: commits the log to the policy that hashes to `recovery`.
pub fn guard_unsigned(chain: &KelChain, recovery: &Hash) -> Result<Event, BuildError> {
    later_in(
        chain,
        FORMAT_2,
        Op::Guard {
            recovery: recovery.clone(),
        },
    )
}

/// A `recover` (format 2) after the head, with no proof: reveals `policy`, hands the identity to
/// `new_master` with the commitment `next`, and unlinks every active device key (the list the
/// fold demands). `nonces` are the in-person nonces the recovering device issued, one per
/// approval. `approvals` must be in ascending order of guardian.
pub fn recover_unsigned(
    chain: &KelChain,
    policy: &GuardianPolicy,
    new_master: &Multikey,
    next: Hash,
    nonces: Vec<String>,
    approvals: Vec<Approval>,
) -> Result<Event, BuildError> {
    let unlink = chain
        .state()
        .keys
        .values()
        .filter(|r| r.revoked.is_none() && r.unlinked.is_none())
        .map(|r| r.id.clone())
        .collect();
    later_in(
        chain,
        FORMAT_2,
        Op::Recover {
            policy: policy.clone(),
            new_master: new_master.clone(),
            next,
            nonces,
            approvals,
            unlink,
        },
    )
}

/// The commitment a `guard` carries for `policy`.
pub fn guard_commitment(policy: &GuardianPolicy) -> Result<Hash, BuildError> {
    Ok(policy_hash(policy)?)
}

/// A `rotate` that reveals `master` with its `salt`, commits to `next` (`None` ends the
/// identity) and may unlink device keys (they stop signing; links they made earlier stay
/// valid. To distrust a key, `revoke` it).
pub fn rotate_unsigned(
    chain: &KelChain,
    master: &Multikey,
    salt: &str,
    next: Option<Hash>,
    unlink: &[KeyId],
) -> Result<Event, BuildError> {
    later(
        chain,
        Op::Rotate {
            master: master.clone(),
            salt: salt.to_string(),
            next,
            unlink: unlink.to_vec(),
            recovery: None,
        },
    )
}

/// [`rotate_unsigned`] in format 2 with `recovery`: the rotate replaces the guardian policy hash
/// at once (the words remove a thief's guardians).
pub fn rotate_guarding_unsigned(
    chain: &KelChain,
    master: &Multikey,
    salt: &str,
    next: Option<Hash>,
    unlink: &[KeyId],
    recovery: &Hash,
) -> Result<Event, BuildError> {
    later_in(
        chain,
        FORMAT_2,
        Op::Rotate {
            master: master.clone(),
            salt: salt.to_string(),
            next,
            unlink: unlink.to_vec(),
            recovery: Some(recovery.clone()),
        },
    )
}

/// The proof config (no `proofValue`) of `key_id` over `event`: `<did>#<keyId>`,
/// `assertionMethod`, domain `coasys:kel`.
pub fn proof_config(event: &Event, key_id: &str) -> Proof {
    Proof::unsigned(
        &verification_method(&did_of(&event.scid), key_id),
        PROOF_PURPOSE,
        KEL_DOMAIN,
    )
}

/// The bytes `key_id`'s key signs for `event` (eddsa-jcs-2022, domain `coasys:kel`):
/// `sha256(JCS(proof config)) ‖ sha256(JCS(event without proof))`.
pub fn signing_input(event: &Event, key_id: &str) -> Result<Vec<u8>, BuildError> {
    ad4m_hash_chain::signing_input(event, &proof_config(event, key_id))
        .map_err(|e| BuildError::Format(e.into()))
}

/// Adds the proof of `key_id` made from `signature` over [`signing_input`]. Refuses a second
/// proof by the same key id. The signature is not checked here; `fold` checks it.
pub fn attach_proof(
    event: &mut Event,
    key_id: &str,
    signature: &[u8; 64],
) -> Result<(), BuildError> {
    let mut proof = proof_config(event, key_id);
    if event
        .proof
        .iter()
        .any(|p| p.verification_method == proof.verification_method)
    {
        return Err(BuildError::AlreadySigned(key_id.to_string()));
    }
    proof.proof_value = encode_proof_value(signature);
    event.proof.push(proof);
    Ok(())
}

/// Signs `event` as `key_id` with `signer` and attaches the proof. Each device listed in an
/// `incept` co-signs #0 this way.
pub fn cosign(event: &mut Event, key_id: &str, signer: &dyn Signer) -> Result<(), BuildError> {
    let input = signing_input(event, key_id)?;
    attach_proof(event, key_id, &signer.sign(&input))
}

/// Builds #0 with the master proof (`m0`) only. Each listed device adds its proof with [`cosign`].
pub fn incept_human(
    master: &dyn Signer,
    next: Hash,
    devices: Vec<DeviceKey>,
) -> Result<Event, BuildError> {
    let mut event = incept_unsigned(&master.key(), next, devices)?;
    cosign(&mut event, "m0", master)?;
    Ok(event)
}

fn signed_by_master(
    chain: &KelChain,
    master: &dyn Signer,
    mut event: Event,
) -> Result<Event, BuildError> {
    let current = chain.state().current_master().ok_or(BuildError::Ended)?;
    if current.sign != master.key() {
        return Err(BuildError::NotCurrentMaster);
    }
    let id = current.id.clone();
    cosign(&mut event, &id, master)?;
    Ok(event)
}

/// The `add` that spends `claim` on `offer`, signed by the current master key.
/// The key takes the next device id. A bot or sign-in offer adds a key with that mark; a
/// device or node offer gives a standing key.
pub fn add_claimed(
    chain: &KelChain,
    master: &dyn Signer,
    offer: &Offer,
    claim: &ClaimView,
) -> Result<Event, BuildError> {
    let life = match offer.kind {
        OfferKind::Bot => KeyLife::Bot,
        OfferKind::SignIn => KeyLife::SignIn,
        OfferKind::Device | OfferKind::Node => KeyLife::Standing,
    };
    let device = DeviceKey {
        id: chain.state().next_device_id(),
        sign: claim.device_key.clone(),
        enc: claim.enc_key.clone(),
        life,
    };
    let event = add_unsigned(chain, device, &offer.offer_id, &claim.co_sig)?;
    signed_by_master(chain, master, event)
}

/// A `revoke` signed by the current master key.
pub fn revoke(
    chain: &KelChain,
    master: &dyn Signer,
    keys: &[KeyId],
    since: Option<u64>,
) -> Result<Event, BuildError> {
    let event = revoke_unsigned(chain, keys, since)?;
    signed_by_master(chain, master, event)
}

/// An `unlink` signed by the current master key.
pub fn unlink(chain: &KelChain, master: &dyn Signer, key: &KeyId) -> Result<Event, BuildError> {
    let event = unlink_unsigned(chain, key)?;
    signed_by_master(chain, master, event)
}

/// An `unlink` of `key_id` signed by that key itself. The signer must be the key the log lists
/// under `key_id`.
pub fn unlink_self(
    chain: &KelChain,
    key_id: &KeyId,
    signer: &dyn Signer,
) -> Result<Event, BuildError> {
    let record = chain
        .state()
        .keys
        .get(key_id)
        .filter(|r| r.sign == signer.key())
        .ok_or(BuildError::NotTheKey)?;
    let mut event = unlink_unsigned(chain, &record.id)?;
    cosign(&mut event, key_id, signer)?;
    Ok(event)
}

/// A `rotate` signed by the revealed key, which takes the id `m<n+1>`.
pub fn rotate(
    chain: &KelChain,
    revealed: &dyn Signer,
    salt: &str,
    next: Option<Hash>,
    unlink: &[KeyId],
) -> Result<Event, BuildError> {
    let key = revealed.key();
    if chain.state().next.as_deref() != Some(commitment(&key, salt).as_str()) {
        return Err(if chain.state().ended {
            BuildError::Ended
        } else {
            BuildError::NextMismatch
        });
    }
    let mut event = rotate_unsigned(chain, &key, salt, next, unlink)?;
    let id = chain.state().next_master_id();
    cosign(&mut event, &id, revealed)?;
    Ok(event)
}

/// [`rotate`] in format 2 with `recovery`: replaces the guardian policy hash at once.
pub fn rotate_guarding(
    chain: &KelChain,
    revealed: &dyn Signer,
    salt: &str,
    next: Option<Hash>,
    unlink: &[KeyId],
    recovery: &Hash,
) -> Result<Event, BuildError> {
    let key = revealed.key();
    if chain.state().next.as_deref() != Some(commitment(&key, salt).as_str()) {
        return Err(if chain.state().ended {
            BuildError::Ended
        } else {
            BuildError::NextMismatch
        });
    }
    let mut event = rotate_guarding_unsigned(chain, &key, salt, next, unlink, recovery)?;
    let id = chain.state().next_master_id();
    cosign(&mut event, &id, revealed)?;
    Ok(event)
}

/// A `guard` signed by the current master key.
pub fn guard(chain: &KelChain, master: &dyn Signer, recovery: &Hash) -> Result<Event, BuildError> {
    let event = guard_unsigned(chain, recovery)?;
    signed_by_master(chain, master, event)
}

/// A `recover` signed by the new master key, which takes the id `m<n+1>`. No key of the log
/// signs it: the `approvals` are its authority.
pub fn recover(
    chain: &KelChain,
    policy: &GuardianPolicy,
    new_master: &dyn Signer,
    next: Hash,
    nonces: Vec<String>,
    approvals: Vec<Approval>,
) -> Result<Event, BuildError> {
    let mut event = recover_unsigned(chain, policy, &new_master.key(), next, nonces, approvals)?;
    let id = chain.state().next_master_id();
    cosign(&mut event, &id, new_master)?;
    Ok(event)
}

/// Signs `value` under a domain-field `domain` (see [`signing_bytes`]). Refuses labels,
/// unknown domains and `coasys:kel`.
pub fn sign_domain<T: Serialize>(
    domain: &str,
    value: &T,
    signer: &dyn Signer,
) -> Result<[u8; 64], DomainError> {
    Ok(signer.sign(&signing_bytes(domain, value)?))
}
