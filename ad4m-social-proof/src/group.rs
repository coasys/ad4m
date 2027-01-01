//! The pairing group, hashing into it and the wire format.
//!
//! Curve: BLS12-381 through arkworks (`ark-bls12-381`). G1 has 48-byte points, G2 has 96-byte
//! points, a scalar has 32 bytes (compressed encodings). Every point read from the wire is
//! checked to lie on the curve and in the prime-order subgroup.

use std::sync::OnceLock;

use ark_bls12_381::{Fr, G1Affine, G1Projective, G2Affine};
use ark_ec::hashing::{
    curve_maps::wb::WBMap, map_to_curve_hasher::MapToCurveBasedHasher, HashToCurve,
};
use ark_ec::{AffineRepr, CurveGroup};
use ark_ff::{field_hashers::DefaultFieldHasher, PrimeField};
use ark_serialize::{CanonicalDeserialize, CanonicalSerialize};
use sha2::{Digest, Sha256, Sha512};

use crate::ProofError;

/// A scalar of the group order.
pub type Scalar = Fr;

/// Number of attributes in the signed credential: holder, context, VRC id, time.
pub const ATTRS: usize = 4;

/// The generators of G1 the credential signature and the proof use. `h[0]` blinds the signature;
/// `h[1..=ATTRS]` carry the attributes. `b0` is the base of the signed product. Nobody knows a
/// discrete-log relation between them: each comes from hash-to-curve of a fixed label.
pub struct Generators {
    pub b0: G1Affine,
    pub h: [G1Affine; ATTRS + 1],
}

pub fn generators() -> &'static Generators {
    static GENS: OnceLock<Generators> = OnceLock::new();
    GENS.get_or_init(|| {
        let b0 = hash_to_g1(b"ad4m-social-proof/gen/b0", b"");
        let mut h = [G1Affine::zero(); ATTRS + 1];
        for (i, slot) in h.iter_mut().enumerate() {
            *slot = hash_to_g1(b"ad4m-social-proof/gen/h", &[i as u8]);
        }
        Generators { b0, h }
    })
}

/// Hash a message to a G1 point (RFC 9380, `BLS12381G1_XMD:SHA-256_SSWU_RO_` suite shape, with the
/// caller's domain separation tag).
pub fn hash_to_g1(dst: &[u8], msg: &[u8]) -> G1Affine {
    type Hasher = MapToCurveBasedHasher<
        G1Projective,
        DefaultFieldHasher<Sha256, 128>,
        WBMap<ark_bls12_381::g1::Config>,
    >;
    let hasher = Hasher::new(dst).expect("the BLS12-381 G1 map parameters are valid");
    hasher.hash(msg).expect("hash to G1 does not fail")
}

/// Hash length-prefixed parts to a scalar. 512 bits reduced modulo the order: the bias is below
/// 2^-250.
pub fn hash_to_scalar(dst: &str, parts: &[&[u8]]) -> Scalar {
    let mut h = Sha512::new();
    h.update((dst.len() as u32).to_be_bytes());
    h.update(dst.as_bytes());
    for p in parts {
        h.update((p.len() as u32).to_be_bytes());
        h.update(p);
    }
    Scalar::from_be_bytes_mod_order(&h.finalize())
}

/// The 128-bit weights of the batch check: a scalar below 2^128 from a hash.
pub fn short_scalar(seed: &[u8], index: u32) -> Scalar {
    let mut h = Sha256::new();
    h.update(b"ad4m-social-proof/batch-weight");
    h.update(seed);
    h.update(index.to_be_bytes());
    let d = h.finalize();
    Scalar::from_be_bytes_mod_order(&d[..16])
}

/// The tag base of a holder in a context: the point every voucher signs for them.
pub fn tag_base(context: &str, holder_did: &str) -> G1Affine {
    let mut msg = Vec::new();
    msg.extend((context.len() as u32).to_be_bytes());
    msg.extend(context.as_bytes());
    msg.extend(holder_did.as_bytes());
    hash_to_g1(b"ad4m-social-proof/tag-base", &msg)
}

/// A scalar from a SHA-256 of a byte string's domain: the accumulator element of a VRC id.
pub fn id_scalar(id: &[u8; 32]) -> Scalar {
    hash_to_scalar("ad4m-social-proof/vrc-id", &[id])
}

/// Writer of the proof's wire format: fixed-width compressed points and scalars, length-prefixed
/// byte strings.
#[derive(Default)]
pub struct Writer(pub Vec<u8>);

impl Writer {
    pub fn point<T: CanonicalSerialize>(&mut self, p: &T) {
        p.serialize_compressed(&mut self.0).expect("a Vec grows");
    }
    pub fn u32(&mut self, v: u32) {
        self.0.extend(v.to_be_bytes());
    }
    pub fn bytes(&mut self, b: &[u8]) {
        self.u32(b.len() as u32);
        self.0.extend(b);
    }
}

/// Reader of the wire format. Points are validated (curve and subgroup).
pub struct Reader<'a>(pub &'a [u8]);

impl Reader<'_> {
    pub fn point<T: CanonicalDeserialize>(&mut self) -> Result<T, ProofError> {
        T::deserialize_compressed(&mut self.0).map_err(|_| ProofError::Format("point"))
    }
    pub fn u32(&mut self) -> Result<u32, ProofError> {
        if self.0.len() < 4 {
            return Err(ProofError::Format("length"));
        }
        let (head, rest) = self.0.split_at(4);
        self.0 = rest;
        Ok(u32::from_be_bytes([head[0], head[1], head[2], head[3]]))
    }
    pub fn bytes(&mut self) -> Result<Vec<u8>, ProofError> {
        let n = self.u32()? as usize;
        if self.0.len() < n {
            return Err(ProofError::Format("bytes"));
        }
        let (head, rest) = self.0.split_at(n);
        self.0 = rest;
        Ok(head.to_vec())
    }
    pub fn done(&self) -> Result<(), ProofError> {
        if self.0.is_empty() {
            Ok(())
        } else {
            Err(ProofError::Format("trailing bytes"))
        }
    }
}

/// Serialize a point to bytes.
pub fn to_bytes<T: CanonicalSerialize>(p: &T) -> Vec<u8> {
    let mut v = Vec::new();
    p.serialize_compressed(&mut v).expect("a Vec grows");
    v
}

/// Normalise a batch of projective G1 points.
pub fn norm1(points: &[G1Projective]) -> Vec<G1Affine> {
    G1Projective::normalize_batch(points)
}

/// The G2 generator and the G1 generator.
pub fn g2_gen() -> G2Affine {
    G2Affine::generator()
}
pub fn g1_gen() -> G1Affine {
    G1Affine::generator()
}
