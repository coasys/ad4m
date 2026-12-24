//! The accumulator of valid VRCs: a positive accumulator of Vitto and Biryukov (the "bilinear map"
//! accumulator, Nguyen 2005 in the form that Dock's `vb_accumulator` crate also implements).
//!
//! The manager holds a secret `alpha`. The accumulator value is `V = g1 * prod(alpha + y)` over
//! the ids `y` of the valid VRCs. The witness of `y` is `W = V / (alpha + y)`; it checks as
//! `e(W, alpha*g2 + y*g2) = e(V, g2)`. A holder proves in zero knowledge that a hidden `y` has
//! such a witness (see `proof.rs`), so the verifier learns neither the id nor the witness.
//!
//! Costs: adding or removing one id is one scalar inversion and one G1 multiplication for the
//! manager. A holder updates each witness with one G1 multiplication and one inversion, and
//! needs only public values (the old and the new accumulator value and the id that changed).

use std::collections::HashMap;

use ark_bls12_381::{G1Affine, G1Projective, G2Affine};
use ark_ec::CurveGroup;
use ark_ff::{Field, UniformRand};
use ark_std::rand::{CryptoRng, RngCore};

use crate::group::{g1_gen, g2_gen, id_scalar, Reader, Scalar, Writer};
use crate::ProofError;

/// The public accumulator: the value and the manager's public key.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct AccumulatorValue {
    pub v: G1Affine,
    /// `alpha * g2`
    pub key: G2Affine,
}

impl AccumulatorValue {
    pub fn write(&self, w: &mut Writer) {
        w.point(&self.v);
        w.point(&self.key);
    }
    pub fn read(r: &mut Reader) -> Result<Self, ProofError> {
        Ok(Self {
            v: r.point()?,
            key: r.point()?,
        })
    }
}

/// The manager of one accumulator. In the plan this is whoever keeps the "current valid-VRC set"
/// (an open question of the report).
#[derive(Clone)]
pub struct AccumulatorManager {
    alpha: Scalar,
    value: AccumulatorValue,
}

/// One change a holder applies to a witness.
#[derive(Clone, Debug)]
pub enum Change {
    /// `id` was added; the accumulator value before and after the addition.
    Added {
        id: [u8; 32],
        value_before: G1Affine,
        value_after: G1Affine,
    },
    /// `id` was removed; `value_after` is the accumulator value after the removal.
    Removed { id: [u8; 32], value_after: G1Affine },
}

/// The witnesses a holder keeps, with the accumulator value they belong to.
#[derive(Clone)]
pub struct AccumulatorWitnesses {
    pub value: AccumulatorValue,
    pub by_id: HashMap<[u8; 32], G1Affine>,
}

impl AccumulatorManager {
    pub fn new(rng: &mut (impl RngCore + CryptoRng)) -> Self {
        let alpha = Scalar::rand(rng);
        let key = (g2_gen() * alpha).into_affine();
        Self {
            alpha,
            value: AccumulatorValue { v: g1_gen(), key },
        }
    }

    pub fn value(&self) -> AccumulatorValue {
        self.value.clone()
    }

    /// Add a VRC id. Returns the change holders apply to their witnesses and the witness of the
    /// new id (the value before the addition).
    pub fn add(&mut self, id: &[u8; 32]) -> (Change, G1Affine) {
        let before = self.value.v;
        let y = id_scalar(id);
        self.value.v = (G1Projective::from(before) * (self.alpha + y)).into_affine();
        (
            Change::Added {
                id: *id,
                value_before: before,
                value_after: self.value.v,
            },
            before,
        )
    }

    /// Remove a VRC id: the VRC ends.
    pub fn remove(&mut self, id: &[u8; 32]) -> Change {
        let y = id_scalar(id);
        let inv = (self.alpha + y)
            .inverse()
            .expect("alpha + y is not zero except with negligible probability");
        self.value.v = (G1Projective::from(self.value.v) * inv).into_affine();
        Change::Removed {
            id: *id,
            value_after: self.value.v,
        }
    }

    /// The witness of `id` against the current value, computed with the secret. The manager can
    /// issue a witness to a holder who lost theirs.
    pub fn witness(&self, id: &[u8; 32]) -> G1Affine {
        let y = id_scalar(id);
        let inv = (self.alpha + y).inverse().expect("not zero");
        (G1Projective::from(self.value.v) * inv).into_affine()
    }
}

impl AccumulatorWitnesses {
    pub fn new(value: AccumulatorValue) -> Self {
        Self {
            value,
            by_id: HashMap::new(),
        }
    }

    /// Apply one change to every witness the holder keeps. The removed id's own witness is dropped.
    /// Each remaining witness costs one inversion and one G1 multiplication.
    pub fn apply(&mut self, change: &Change) {
        match change {
            Change::Added {
                id,
                value_before,
                value_after,
            } => {
                let y_add = id_scalar(id);
                for (k, w) in self.by_id.iter_mut() {
                    // W' = V_before + (y_add - y) * W
                    let upd = G1Projective::from(*value_before)
                        + G1Projective::from(*w) * (y_add - id_scalar(k));
                    *w = upd.into_affine();
                }
                self.value.v = *value_after;
            }
            Change::Removed { id, value_after } => {
                self.by_id.remove(id);
                let y_del = id_scalar(id);
                // W' = (W - V_after) / (y_del - y)
                let ys: Vec<([u8; 32], Scalar)> = self
                    .by_id
                    .keys()
                    .map(|k| (*k, y_del - id_scalar(k)))
                    .collect();
                let mut denoms: Vec<Scalar> = ys.iter().map(|(_, d)| *d).collect();
                ark_ff::batch_inversion(&mut denoms);
                for ((k, _), inv) in ys.iter().zip(denoms) {
                    let w = self.by_id.get_mut(k).expect("key was listed");
                    let upd = (G1Projective::from(*w) - G1Projective::from(*value_after)) * inv;
                    *w = upd.into_affine();
                }
                self.value.v = *value_after;
            }
        }
    }
}

/// Check a witness against a value without zero knowledge: `e(W, key + y*g2) = e(V, g2)`.
pub fn verify_witness(value: &AccumulatorValue, id: &[u8; 32], witness: &G1Affine) -> bool {
    use ark_bls12_381::{Bls12_381, G2Projective};
    use ark_ec::pairing::Pairing;
    use ark_ff::One;
    let y = id_scalar(id);
    let rhs = (G2Projective::from(value.key) + G2Projective::from(g2_gen()) * y).into_affine();
    let neg_v = (-G1Projective::from(value.v)).into_affine();
    Bls12_381::multi_pairing([*witness, neg_v], [rhs, g2_gen()])
        .0
        .is_one()
}
