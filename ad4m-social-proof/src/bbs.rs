//! BBS+ signatures (Camenisch, Drijvers, Lehmann 2016; the scheme of the W3C BBS cryptosuite
//! family, in the Type-3 pairing form with signatures in G1 and public keys in G2) over the four
//! attributes of a VRC: holder, context, VRC id, time.
//!
//! `sign` and `verify` are the plain scheme. The zero-knowledge proof of knowledge of a signature
//! is in `proof.rs`, because it is composed with the accumulator and the member-set proofs and
//! hides the public key too.

use ark_bls12_381::{Bls12_381, G1Affine, G1Projective, G2Affine, G2Projective};
use ark_ec::pairing::Pairing;
use ark_ec::{CurveGroup, VariableBaseMSM};
use ark_ff::{Field, One, UniformRand};
use ark_std::rand::{CryptoRng, RngCore};

use crate::group::{generators, hash_to_scalar, id_scalar, Scalar, ATTRS};
use crate::setmember::VoucherKeys;

/// A BBS+ signature `(A, e, s)`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct BbsSignature {
    pub a: G1Affine,
    pub e: Scalar,
    pub s: Scalar,
}

/// The four signed attributes of a VRC as scalars: holder DID, context, VRC id, time.
pub fn attributes(holder_did: &str, context: &str, id: &[u8; 32], time: u64) -> [Scalar; ATTRS] {
    [
        hash_to_scalar("ad4m-social-proof/holder", &[holder_did.as_bytes()]),
        hash_to_scalar("ad4m-social-proof/context", &[context.as_bytes()]),
        id_scalar(id),
        Scalar::from(time),
    ]
}

/// `B = b0 + s*h0 + sum(m_i * h_i)`.
pub fn commit(attrs: &[Scalar; ATTRS], s: Scalar) -> G1Projective {
    let g = generators();
    let mut bases = vec![g.b0, g.h[0]];
    let mut scalars = vec![Scalar::one(), s];
    for (i, m) in attrs.iter().enumerate() {
        bases.push(g.h[i + 1]);
        scalars.push(*m);
    }
    G1Projective::msm(&bases, &scalars).expect("bases and scalars have the same length")
}

pub fn sign(
    keys: &VoucherKeys,
    attrs: &[Scalar; ATTRS],
    rng: &mut (impl RngCore + CryptoRng),
) -> BbsSignature {
    let e = Scalar::rand(rng);
    let s = Scalar::rand(rng);
    let b = commit(attrs, s);
    let inv = (keys.bbs_secret() + e)
        .inverse()
        .expect("x + e is not zero except with negligible probability");
    BbsSignature {
        a: (b * inv).into_affine(),
        e,
        s,
    }
}

/// Plain verification against the key `w` with the G2 base `g`: `e(A, w + e*g) = e(B, g)`.
pub fn verify(g: G2Affine, w: G2Affine, sig: &BbsSignature, attrs: &[Scalar; ATTRS]) -> bool {
    let b = commit(attrs, sig.s).into_affine();
    let rhs: G2Projective = G2Projective::from(w) + G2Projective::from(g) * sig.e;
    let neg_b = -G1Projective::from(b);
    let pair = Bls12_381::multi_pairing([sig.a, neg_b.into_affine()], [rhs.into_affine(), g]);
    pair.0.is_one()
}
