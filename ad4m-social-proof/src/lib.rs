//! Proofs over relationships: "k distinct VRCs in context C, from members of space S, none
//! revoked", shown without naming the vouchers. Research spike; the report is `README.md`.
//!
//! Candidate (a), built here for real: BBS+ credentials (`bbs`), an SPS-EQ certificate of the
//! space on each voucher's key class (`setmember`), a Vitto-Biryukov accumulator of the valid
//! VRC ids (`accumulator`), composed in one Fiat-Shamir proof (`proof`). Candidate (b), a
//! Groth16 SNARK over Merkle-committed sets, is `snark` (feature `snark`, native only).
//!
//! # The `Vrc` stand-in
//!
//! The VRC type of `ad4m-identity-core` (`vrc.rs`) is built in parallel. This crate does not
//! depend on it. [`VrcEdge`] holds what a proof needs from a VRC; when the two branches merge,
//! `VrcEdge` is built from the real `Vrc` by this mapping:
//!
//! | `VrcEdge` field | the real `Vrc` |
//! |---|---|
//! | `id` | the VRC's id (32 bytes; its hash if the id is longer) |
//! | `holder_did` | the DID of the party the VRC is about (the one who proves) |
//! | `voucher_did` | the DID of the other party (the one who vouches) |
//! | `context` | the context anchor of the VRC (for example `space:<uuid>:member`) |
//! | `issued_at` | the time both parties signed, in seconds |
//!
//! A [`ProvableVrc`] is a VRC plus the BBS+ material its voucher makes at the in-person exchange
//! (`issue_vrc`): the proof cryptosuite signature, the tag, the voucher's key class and the
//! space's certificate on it. Ed25519 signatures of the VRC stay as they are.

pub mod accumulator;
pub mod bbs;
pub mod bench;
pub mod fixture;
pub mod group;
pub mod proof;
pub mod setmember;
#[cfg(feature = "snark")]
pub mod snark;
#[cfg(all(feature = "wasm", target_arch = "wasm32"))]
pub mod wasm;

use std::collections::HashMap;

use ark_bls12_381::G1Affine;
use ark_ec::CurveGroup;
use ark_std::rand::{CryptoRng, RngCore};

pub use accumulator::{AccumulatorManager, AccumulatorValue, AccumulatorWitnesses, Change};
pub use bbs::BbsSignature;
pub use proof::{prove, verify};
pub use setmember::{MemberCert, MemberDirectory, SetCommitment, VoucherKeys, VoucherPublic};

use group::{tag_base, Writer};

#[derive(Debug, thiserror::Error, PartialEq, Eq)]
pub enum ProofError {
    #[error("the holder has {have} usable distinct vouchers and the statement needs {need}")]
    NotEnoughVouchers { have: u32, need: u32 },
    #[error("the witnesses belong to another accumulator value than the statement's")]
    StaleWitness,
    #[error("malformed proof: {0}")]
    Format(&'static str),
    #[error("the proof does not match the statement: {0}")]
    StatementMismatch(&'static str),
    #[error("the proof holds {have} vouchers and the statement needs {need}")]
    TooFewInProof { have: u32, need: u32 },
    #[error("two vouchers in the proof are the same voucher")]
    DuplicateVoucher,
    #[error("the zero-knowledge proof does not verify")]
    Invalid,
    #[error("the holder's signature over the proof does not verify")]
    BadHolderSignature,
}

/// What a proof needs from a VRC. See the crate documentation for the mapping to the real `Vrc`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct VrcEdge {
    pub id: [u8; 32],
    pub holder_did: String,
    pub voucher_did: String,
    pub context: String,
    pub issued_at: u64,
}

/// A VRC with the BBS+ material that makes it provable.
#[derive(Clone)]
pub struct ProvableVrc {
    pub edge: VrcEdge,
    /// The time attribute the voucher signed: `issued_at` when revocation is by accumulator, the
    /// epoch number when revocation is by expiry.
    pub time_attr: u64,
    pub signature: BbsSignature,
    /// `x2 * tag_base(context, holder)`: a signature of the voucher on the holder in the context.
    pub tag: G1Affine,
    pub voucher: VoucherPublic,
    /// The space's certificate on `voucher`. `None` when the voucher is not a member.
    pub cert: Option<MemberCert>,
}

/// The voucher's side of the in-person exchange: make the provable form of a VRC.
pub fn issue_vrc(
    edge: VrcEdge,
    time_attr: u64,
    keys: &VoucherKeys,
    cert: Option<MemberCert>,
    rng: &mut (impl RngCore + CryptoRng),
) -> ProvableVrc {
    let attrs = bbs::attributes(&edge.holder_did, &edge.context, &edge.id, time_attr);
    let signature = bbs::sign(keys, &attrs, rng);
    let base = tag_base(&edge.context, &edge.holder_did);
    let tag = (base * keys.tag_secret()).into_affine();
    ProvableVrc {
        edge,
        time_attr,
        signature,
        tag,
        voucher: keys.public(),
        cert,
    }
}

impl ProvableVrc {
    /// The holder's check on receipt: the BBS+ signature and the tag verify under the voucher's
    /// key (no proof, no hiding).
    pub fn check(&self) -> bool {
        use ark_bls12_381::Bls12_381;
        use ark_ec::pairing::Pairing;
        use ark_ff::One;
        let attrs = bbs::attributes(
            &self.edge.holder_did,
            &self.edge.context,
            &self.edge.id,
            self.time_attr,
        );
        if !bbs::verify(self.voucher.g, self.voucher.w1, &self.signature, &attrs) {
            return false;
        }
        let base = tag_base(&self.edge.context, &self.edge.holder_did);
        let neg = -ark_bls12_381::G1Projective::from(base);
        Bls12_381::multi_pairing(
            [self.tag, neg.into_affine()],
            [self.voucher.g, self.voucher.w2],
        )
        .0
        .is_one()
    }
}

/// How a verifier is told a VRC is still valid.
#[derive(Clone, PartialEq, Eq, Debug)]
// The statement is built once per proof; boxing the accumulator value would only add a pointer
// hop to a research crate's public type.
#[allow(clippy::large_enum_variant)]
pub enum Revocation {
    /// The chosen design: a zero-knowledge proof of non-revocation against the accumulator of the
    /// valid VRC ids.
    Accumulator(AccumulatorValue),
    /// The fallback: VRCs carry an epoch number and expire; renewal is a new signature. The
    /// verifier names the current epoch.
    Epoch(u64),
}

/// The statement. Changes from the plan's interface: `accumulator` is `revocation`, an enum of
/// the accumulator or the fallback epoch, so one statement type serves both measurements.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct SocialStatement {
    /// For example `space:<uuid>:member`.
    pub context: String,
    /// k distinct vouchers.
    pub min_count: u32,
    /// The space's member list: the public key of its directory.
    pub member_set: SetCommitment,
    pub revocation: Revocation,
    /// The verifier's, so a proof is not replayed.
    pub nonce: String,
}

impl SocialStatement {
    /// SHA-256 over a canonical encoding of the statement.
    pub fn digest(&self) -> [u8; 32] {
        use sha2::{Digest, Sha256};
        let mut w = Writer::default();
        w.bytes(self.context.as_bytes());
        w.u32(self.min_count);
        self.member_set.write(&mut w);
        match &self.revocation {
            Revocation::Accumulator(a) => {
                w.u32(1);
                a.write(&mut w);
            }
            Revocation::Epoch(e) => {
                w.u32(2);
                w.bytes(&e.to_be_bytes());
            }
        }
        w.bytes(self.nonce.as_bytes());
        let mut h = Sha256::new();
        h.update(b"ad4m-social-proof/statement/v1");
        h.update(&w.0);
        h.finalize().into()
    }
}

/// A proof and the statement it answers. `bytes` is all the verifier receives besides the
/// statement it made itself.
#[derive(Clone, Debug)]
pub struct SocialProof {
    pub statement: SocialStatement,
    pub bytes: Vec<u8>,
}

/// The holder's identity key. In the real layer this is the device key of the `did:scid`.
pub trait Signer {
    fn did(&self) -> String;
    fn sign(&self, msg: &[u8]) -> Vec<u8>;
}

/// Looks up a holder's key and checks a signature. In the real layer: resolve the `did:scid` and
/// check against its key log.
pub trait HolderVerifier {
    fn verify(&self, did: &str, msg: &[u8], sig: &[u8]) -> bool;
}

/// An Ed25519 holder key, for tests and benchmarks.
pub struct Ed25519Signer {
    pub did: String,
    pub key: ed25519_dalek::SigningKey,
}

impl Signer for Ed25519Signer {
    fn did(&self) -> String {
        self.did.clone()
    }
    fn sign(&self, msg: &[u8]) -> Vec<u8> {
        use ed25519_dalek::Signer as _;
        self.key.sign(msg).to_bytes().to_vec()
    }
}

/// An Ed25519 key table, for tests and benchmarks.
#[derive(Default)]
pub struct Ed25519Holders(pub HashMap<String, ed25519_dalek::VerifyingKey>);

impl HolderVerifier for Ed25519Holders {
    fn verify(&self, did: &str, msg: &[u8], sig: &[u8]) -> bool {
        use ed25519_dalek::Verifier as _;
        let Some(vk) = self.0.get(did) else {
            return false;
        };
        let Ok(sig) = ed25519_dalek::Signature::from_slice(sig) else {
            return false;
        };
        vk.verify(msg, &sig).is_ok()
    }
}
