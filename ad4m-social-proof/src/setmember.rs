//! The member set: who counts as a voucher in a space, without naming them in a proof.
//!
//! A BBS+ signature verifies under the signer's public key. A proof that shows that key would
//! name the voucher. The set-membership part of the proof therefore has to hide the key, not only
//! an attribute. Two pieces do it:
//!
//! * A voucher's public key is a *class* `(g2, w1, w2)` in G2: `w1` for the BBS+ signature, `w2`
//!   for the tag signature. Any scalar multiple `(t*g2, t*w1, t*w2)` is the same key in a form
//!   nobody can link to the first (the pairing checks hold for every multiple).
//! * The space signs the class with a structure-preserving signature on equivalence classes
//!   (SPS-EQ, Fuchsbauer, Hanser and Slamanig 2015, Type-3 pairing, here with the messages in G2
//!   and the public key in G1). The signature can be moved to any other member of the class
//!   without the secret key. A prover re-randomises the key and the signature with a fresh `t`
//!   for each voucher and shows the pair. The verifier learns that *some* member of the space
//!   signed, not which one.
//!
//! The "set commitment" of the interface is the space's SPS-EQ public key ([`SetCommitment`]):
//! three G1 points that stand for the whole member list. A new member is a new signature; a
//! member who leaves is handled by a new key (the space re-signs the members that stay).

use ark_bls12_381::{G1Affine, G1Projective, G2Affine, G2Projective};
use ark_ec::CurveGroup;
use ark_ff::{Field, UniformRand};
use ark_std::rand::{CryptoRng, RngCore};

use crate::group::{g1_gen, g2_gen, Reader, Scalar, Writer};
use crate::ProofError;

/// A voucher's secret keys: `x1` signs BBS+ credentials, `x2` signs tags.
#[derive(Clone)]
pub struct VoucherKeys {
    x1: Scalar,
    x2: Scalar,
}

/// A voucher's public key class representative `(g2, w1, w2)`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct VoucherPublic {
    pub g: G2Affine,
    pub w1: G2Affine,
    pub w2: G2Affine,
}

impl VoucherKeys {
    pub fn generate(rng: &mut (impl RngCore + CryptoRng)) -> Self {
        Self {
            x1: Scalar::rand(rng),
            x2: Scalar::rand(rng),
        }
    }
    pub fn public(&self) -> VoucherPublic {
        let g = g2_gen();
        VoucherPublic {
            g,
            w1: (g * self.x1).into_affine(),
            w2: (g * self.x2).into_affine(),
        }
    }
    pub(crate) fn bbs_secret(&self) -> Scalar {
        self.x1
    }
    pub(crate) fn tag_secret(&self) -> Scalar {
        self.x2
    }
}

/// The space's public key for its member list.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct SetCommitment {
    pub x: [G1Affine; 3],
}

impl SetCommitment {
    pub fn write(&self, w: &mut Writer) {
        for p in &self.x {
            w.point(p);
        }
    }
    pub fn read(r: &mut Reader) -> Result<Self, ProofError> {
        Ok(Self {
            x: [r.point()?, r.point()?, r.point()?],
        })
    }
}

/// The space's side: signs member keys.
pub struct MemberDirectory {
    sk: [Scalar; 3],
    commitment: SetCommitment,
}

/// A space's signature on a voucher's key class: `Z` and `Y` in G2, `y_hat` in G1.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct MemberCert {
    pub z: G2Affine,
    pub y: G2Affine,
    pub y_hat: G1Affine,
}

impl MemberDirectory {
    pub fn generate(rng: &mut (impl RngCore + CryptoRng)) -> Self {
        let sk = [Scalar::rand(rng), Scalar::rand(rng), Scalar::rand(rng)];
        let g = g1_gen();
        let x = [
            (g * sk[0]).into_affine(),
            (g * sk[1]).into_affine(),
            (g * sk[2]).into_affine(),
        ];
        Self {
            sk,
            commitment: SetCommitment { x },
        }
    }

    pub fn commitment(&self) -> SetCommitment {
        self.commitment.clone()
    }

    /// Admit a member: sign the class of the member's key.
    pub fn admit(
        &self,
        member: &VoucherPublic,
        rng: &mut (impl RngCore + CryptoRng),
    ) -> MemberCert {
        let y = Scalar::rand(rng);
        let inv = y.inverse().expect("a random scalar is not zero");
        let m: G2Projective =
            member.g * self.sk[0] + member.w1 * self.sk[1] + member.w2 * self.sk[2];
        MemberCert {
            z: (m * y).into_affine(),
            y: (g2_gen() * inv).into_affine(),
            y_hat: (g1_gen() * inv).into_affine(),
        }
    }
}

/// Move a key class and its certificate to a new, unlinkable member of the same class.
pub fn change_rep(
    member: &VoucherPublic,
    cert: &MemberCert,
    rng: &mut (impl RngCore + CryptoRng),
) -> (Scalar, VoucherPublic, MemberCert) {
    let t = Scalar::rand(rng);
    let psi = Scalar::rand(rng);
    let psi_inv = psi.inverse().expect("a random scalar is not zero");
    let tp = t * psi;
    let proj = [
        member.g * t,
        member.w1 * t,
        member.w2 * t,
        cert.z * tp,
        cert.y * psi_inv,
    ];
    let a = G2Projective::normalize_batch(&proj);
    let yh = (cert.y_hat * psi_inv).into_affine();
    (
        t,
        VoucherPublic {
            g: a[0],
            w1: a[1],
            w2: a[2],
        },
        MemberCert {
            z: a[3],
            y: a[4],
            y_hat: yh,
        },
    )
}

/// Check a certificate on its own (used by tests and by a holder who receives a VRC). The proof's
/// verifier folds these two pairing equations into its batch check.
pub fn verify_cert(set: &SetCommitment, key: &VoucherPublic, cert: &MemberCert) -> bool {
    use ark_bls12_381::Bls12_381;
    use ark_ec::pairing::Pairing;
    use ark_ff::One;
    let g1 = [
        set.x[0],
        set.x[1],
        set.x[2],
        (-G1Projective::from(cert.y_hat)).into_affine(),
    ];
    let g2 = [key.g, key.w1, key.w2, cert.z];
    if !Bls12_381::multi_pairing(g1, g2).0.is_one() {
        return false;
    }
    let a = [g1_gen(), (-G1Projective::from(cert.y_hat)).into_affine()];
    let b = [cert.y, g2_gen()];
    Bls12_381::multi_pairing(a, b).0.is_one()
}
