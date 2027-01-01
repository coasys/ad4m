//! Candidate (b): a Groth16 SNARK over Merkle-committed sets (feature `snark`, native only).
//!
//! The statement is the same as candidate (a)'s: k distinct vouchers in a context, members of the
//! space, VRC not revoked. The commitments are Poseidon Merkle trees:
//!
//! * `member_root`: the root of the tree of the space's member keys (Jubjub public keys).
//! * `valid_root`: the root of the tree of the valid VRC ids. This plays the part of the
//!   accumulator: ending a VRC changes one leaf and the root.
//!
//! For each voucher the circuit checks: the voucher's Jubjub key is in the member tree; the
//! voucher's Schnorr signature (over Jubjub, challenge by Poseidon) on `(holder, context, id)`;
//! the id is in the valid tree; and the public tag `Poseidon(voucher key, context, holder)`. The
//! verifier checks that the k tags differ. A tag is the same in every proof of this holder in this
//! context, so it is a stable pseudonym of the voucher for the verifier (candidate (a) blinds it
//! by a fresh scalar; here that needs more constraints).
//!
//! The circuit has a fixed number of vouchers k, so each k needs its own trusted setup. Whoever
//! runs a setup can forge proofs for that circuit; a real deployment would need a ceremony or a
//! universal setup (PLONK-style), which this spike does not build.

use ark_bls12_381::{Bls12_381, Fr as Fq};
use ark_crypto_primitives::sponge::constraints::CryptographicSpongeVar;
use ark_crypto_primitives::sponge::poseidon::constraints::PoseidonSpongeVar;
use ark_crypto_primitives::sponge::poseidon::{
    find_poseidon_ark_and_mds, PoseidonConfig, PoseidonSponge,
};
use ark_crypto_primitives::sponge::CryptographicSponge;
use ark_ec::{AffineRepr, CurveGroup};
use ark_ed_on_bls12_381::constraints::EdwardsVar;
use ark_ed_on_bls12_381::{EdwardsAffine, EdwardsProjective, Fr as Jj};
use ark_ff::{BigInteger, PrimeField, UniformRand};
use ark_groth16::{Groth16, PreparedVerifyingKey, ProvingKey};
use ark_r1cs_std::alloc::AllocVar;
use ark_r1cs_std::boolean::Boolean;
use ark_r1cs_std::convert::ToBitsGadget;
use ark_r1cs_std::eq::EqGadget;
use ark_r1cs_std::fields::fp::FpVar;
use ark_r1cs_std::groups::CurveVar;
use ark_r1cs_std::prelude::AllocationMode;
use ark_r1cs_std::select::CondSelectGadget;
use ark_relations::gr1cs::{
    ConstraintSynthesizer, ConstraintSystem, ConstraintSystemRef, SynthesisError,
};
use ark_snark::SNARK;
use ark_std::rand::{CryptoRng, RngCore};

/// Depth of both Merkle trees: 2^10 = 1024 leaves.
pub const DEPTH: usize = 10;

/// Poseidon over the BLS12-381 scalar field: width 3 (rate 2, capacity 1), x^5, 8 full and 57
/// partial rounds (the Poseidon paper's choice for a 255-bit field and 128-bit security).
pub fn poseidon_config() -> PoseidonConfig<Fq> {
    let (ark, mds) = find_poseidon_ark_and_mds::<Fq>(255, 2, 8, 57, 0);
    PoseidonConfig::new(8, 57, 5, mds, ark, 2, 1)
}

pub fn hash(cfg: &PoseidonConfig<Fq>, inputs: &[Fq]) -> Fq {
    let mut s = PoseidonSponge::new(cfg);
    s.absorb(&inputs.to_vec());
    s.squeeze_field_elements::<Fq>(1)[0]
}

fn hash_var(
    cs: ConstraintSystemRef<Fq>,
    cfg: &PoseidonConfig<Fq>,
    inputs: &[FpVar<Fq>],
) -> Result<FpVar<Fq>, SynthesisError> {
    let mut s = PoseidonSpongeVar::new(cs, cfg);
    s.absorb(&inputs.to_vec())?;
    Ok(s.squeeze_field_elements(1)?.remove(0))
}

/// A Poseidon Merkle tree of fixed depth with zero-leaves for empty slots.
#[derive(Clone)]
pub struct Tree {
    cfg: PoseidonConfig<Fq>,
    /// `levels[0]` are the leaves; `levels[DEPTH]` holds the root.
    levels: Vec<Vec<Fq>>,
}

/// A Merkle path: the sibling at each level and the bit that says whether the node is the right
/// child.
#[derive(Clone)]
pub struct Path {
    pub siblings: Vec<Fq>,
    pub right: Vec<bool>,
}

impl Tree {
    pub fn new(cfg: &PoseidonConfig<Fq>, leaves: &[Fq]) -> Self {
        let mut level: Vec<Fq> = leaves.to_vec();
        level.resize(1 << DEPTH, Fq::from(0u64));
        let mut levels = vec![level];
        for _ in 0..DEPTH {
            let prev = levels.last().expect("nonempty");
            let next: Vec<Fq> = prev.chunks(2).map(|c| hash(cfg, &[c[0], c[1]])).collect();
            levels.push(next);
        }
        Tree {
            cfg: cfg.clone(),
            levels,
        }
    }

    pub fn root(&self) -> Fq {
        self.levels[DEPTH][0]
    }

    pub fn path(&self, index: usize) -> Path {
        let mut siblings = Vec::new();
        let mut right = Vec::new();
        let mut i = index;
        for l in 0..DEPTH {
            siblings.push(self.levels[l][i ^ 1]);
            right.push(i & 1 == 1);
            i >>= 1;
        }
        Path { siblings, right }
    }

    /// Set one leaf and recompute the path to the root (the manager's cost when a VRC ends).
    /// Returns the new node values on the path, from the leaf up: what holders need to update
    /// their paths.
    pub fn set(&mut self, index: usize, leaf: Fq) -> Vec<Fq> {
        let mut changed = vec![leaf];
        self.levels[0][index] = leaf;
        let mut i = index;
        for l in 0..DEPTH {
            let (a, b) = (self.levels[l][i & !1], self.levels[l][i | 1]);
            let h = hash(&self.cfg, &[a, b]);
            i >>= 1;
            self.levels[l + 1][i] = h;
            changed.push(h);
        }
        changed
    }
}

impl Path {
    /// A holder's update of its own path after the leaf at `changed_index` moved to new values
    /// `changed` (as returned by [`Tree::set`]). Costs no hash: at the level where the two paths
    /// meet, the sibling is the new value on the changed path.
    pub fn update(&mut self, my_index: usize, changed_index: usize, changed: &[Fq]) {
        if my_index == changed_index {
            return;
        }
        let diff = (my_index ^ changed_index).ilog2() as usize;
        // At level `diff` the two nodes are siblings: the changed node is at level `diff`.
        self.siblings[diff] = changed[diff];
    }
}

/// A voucher's Schnorr key over Jubjub.
pub struct VoucherKey {
    sk: Jj,
    pub pk: EdwardsAffine,
}

impl VoucherKey {
    pub fn generate(rng: &mut (impl RngCore + CryptoRng)) -> Self {
        let sk = Jj::rand(rng);
        let pk = (EdwardsProjective::from(EdwardsAffine::generator()) * sk).into_affine();
        Self { sk, pk }
    }
    pub fn leaf(&self, cfg: &PoseidonConfig<Fq>) -> Fq {
        hash(cfg, &[self.pk.x, self.pk.y])
    }
}

fn to_jj(e: Fq) -> Jj {
    Jj::from_le_bytes_mod_order(&e.into_bigint().to_bytes_le())
}

pub struct Signature {
    pub r: EdwardsAffine,
    pub s: Jj,
}

/// Schnorr over Jubjub: `s*G = R + e*pk`, `e = Poseidon(R, pk, msg)`.
pub fn sign(
    cfg: &PoseidonConfig<Fq>,
    key: &VoucherKey,
    msg: Fq,
    rng: &mut (impl RngCore + CryptoRng),
) -> Signature {
    let r = Jj::rand(rng);
    let big_r = (EdwardsProjective::from(EdwardsAffine::generator()) * r).into_affine();
    let e = hash(cfg, &[big_r.x, big_r.y, key.pk.x, key.pk.y, msg]);
    Signature {
        r: big_r,
        s: r + to_jj(e) * key.sk,
    }
}

/// Everything the circuit needs about one voucher.
#[derive(Clone)]
pub struct VoucherWitness {
    pub pk: EdwardsAffine,
    pub sig_r: EdwardsAffine,
    pub sig_s: Jj,
    pub member_path: Path,
    pub id: Fq,
    pub valid_path: Path,
}

/// The public part: roots, context, holder, nonce, and the k tags.
#[derive(Clone)]
pub struct Public {
    pub member_root: Fq,
    pub valid_root: Fq,
    pub context: Fq,
    pub holder: Fq,
    pub nonce: Fq,
    pub tags: Vec<Fq>,
}

impl Public {
    pub fn inputs(&self) -> Vec<Fq> {
        let mut v = vec![
            self.member_root,
            self.valid_root,
            self.context,
            self.holder,
            self.nonce,
        ];
        v.extend(&self.tags);
        v
    }
}

/// The message a voucher signs for a VRC.
pub fn vrc_message(cfg: &PoseidonConfig<Fq>, holder: Fq, context: Fq, id: Fq) -> Fq {
    hash(cfg, &[holder, context, id])
}

pub fn tag(cfg: &PoseidonConfig<Fq>, pk: &EdwardsAffine, context: Fq, holder: Fq) -> Fq {
    hash(cfg, &[pk.x, context, holder])
}

#[derive(Clone)]
pub struct SocialCircuit {
    pub cfg: PoseidonConfig<Fq>,
    pub k: usize,
    pub public: Option<Public>,
    pub vouchers: Option<Vec<VoucherWitness>>,
}

fn merkle_var(
    cs: ConstraintSystemRef<Fq>,
    cfg: &PoseidonConfig<Fq>,
    leaf: FpVar<Fq>,
    path: Option<&Path>,
) -> Result<FpVar<Fq>, SynthesisError> {
    let mut cur = leaf;
    for l in 0..DEPTH {
        let sib = FpVar::new_witness(cs.clone(), || {
            path.map(|p| p.siblings[l])
                .ok_or(SynthesisError::AssignmentMissing)
        })?;
        let right = Boolean::new_witness(cs.clone(), || {
            path.map(|p| p.right[l])
                .ok_or(SynthesisError::AssignmentMissing)
        })?;
        let left_in = FpVar::conditionally_select(&right, &sib, &cur)?;
        let right_in = FpVar::conditionally_select(&right, &cur, &sib)?;
        cur = hash_var(cs.clone(), cfg, &[left_in, right_in])?;
    }
    Ok(cur)
}

impl ConstraintSynthesizer<Fq> for SocialCircuit {
    fn generate_constraints(self, cs: ConstraintSystemRef<Fq>) -> Result<(), SynthesisError> {
        let missing = || SynthesisError::AssignmentMissing;
        let p = self.public.as_ref();
        let member_root =
            FpVar::new_input(cs.clone(), || p.map(|p| p.member_root).ok_or_else(missing))?;
        let valid_root =
            FpVar::new_input(cs.clone(), || p.map(|p| p.valid_root).ok_or_else(missing))?;
        let context = FpVar::new_input(cs.clone(), || p.map(|p| p.context).ok_or_else(missing))?;
        let holder = FpVar::new_input(cs.clone(), || p.map(|p| p.holder).ok_or_else(missing))?;
        let nonce = FpVar::new_input(cs.clone(), || p.map(|p| p.nonce).ok_or_else(missing))?;
        // Bind the nonce into the circuit: an unused public input is not bound by Groth16.
        let _ = &nonce * &nonce;
        let gen = EdwardsVar::new_constant(cs.clone(), EdwardsAffine::generator())?;
        for i in 0..self.k {
            let tag_pub =
                FpVar::new_input(cs.clone(), || p.map(|p| p.tags[i]).ok_or_else(missing))?;
            let w = self.vouchers.as_ref().map(|v| &v[i]);
            // Voucher key and its place in the member tree.
            let pk = EdwardsVar::new_variable(
                cs.clone(),
                || w.map(|w| w.pk.into_group()).ok_or_else(missing),
                AllocationMode::Witness,
            )?;
            let leaf = hash_var(cs.clone(), &self.cfg, &[pk.x.clone(), pk.y.clone()])?;
            merkle_var(cs.clone(), &self.cfg, leaf, w.map(|w| &w.member_path))?
                .enforce_equal(&member_root)?;
            // The VRC id and its place in the valid tree.
            let id = FpVar::new_witness(cs.clone(), || w.map(|w| w.id).ok_or_else(missing))?;
            let id_leaf = hash_var(cs.clone(), &self.cfg, std::slice::from_ref(&id))?;
            merkle_var(cs.clone(), &self.cfg, id_leaf, w.map(|w| &w.valid_path))?
                .enforce_equal(&valid_root)?;
            // The voucher's signature on (holder, context, id).
            let msg = hash_var(
                cs.clone(),
                &self.cfg,
                &[holder.clone(), context.clone(), id],
            )?;
            let r = EdwardsVar::new_variable(
                cs.clone(),
                || w.map(|w| w.sig_r.into_group()).ok_or_else(missing),
                AllocationMode::Witness,
            )?;
            let e = hash_var(
                cs.clone(),
                &self.cfg,
                &[r.x.clone(), r.y.clone(), pk.x.clone(), pk.y.clone(), msg],
            )?;
            let e_bits = e.to_bits_le()?;
            let s_bits: Vec<Boolean<Fq>> = {
                let bits: Option<Vec<bool>> = w.map(|w| {
                    let mut b = w.sig_s.into_bigint().to_bits_le();
                    b.truncate(253);
                    b
                });
                (0..253)
                    .map(|j| {
                        Boolean::new_witness(cs.clone(), || {
                            bits.as_ref().map(|b| b[j]).ok_or_else(missing)
                        })
                    })
                    .collect::<Result<_, _>>()?
            };
            let lhs = gen.scalar_mul_le(s_bits.iter())?;
            let rhs = r + pk.scalar_mul_le(e_bits.iter())?;
            lhs.enforce_equal(&rhs)?;
            // The tag.
            hash_var(
                cs.clone(),
                &self.cfg,
                &[pk.x, context.clone(), holder.clone()],
            )?
            .enforce_equal(&tag_pub)?;
        }
        Ok(())
    }
}

/// Number of R1CS constraints of the circuit for k vouchers.
pub fn constraint_count(k: usize) -> usize {
    let cs = ConstraintSystem::<Fq>::new_ref();
    cs.set_mode(ark_relations::gr1cs::SynthesisMode::Setup);
    SocialCircuit {
        cfg: poseidon_config(),
        k,
        public: None,
        vouchers: None,
    }
    .generate_constraints(cs.clone())
    .expect("synthesis");
    cs.finalize();
    cs.num_constraints()
}

pub struct Keys {
    pub pk: ProvingKey<Bls12_381>,
    pub pvk: PreparedVerifyingKey<Bls12_381>,
}

/// The trusted setup for k vouchers.
pub fn setup(k: usize, rng: &mut (impl RngCore + CryptoRng)) -> Keys {
    let circuit = SocialCircuit {
        cfg: poseidon_config(),
        k,
        public: None,
        vouchers: None,
    };
    let (pk, vk) = Groth16::<Bls12_381>::circuit_specific_setup(circuit, rng).expect("setup");
    Keys {
        pvk: Groth16::<Bls12_381>::process_vk(&vk).expect("vk"),
        pk,
    }
}

/// The proof, as the verifier gets it, with its size in bytes (compressed).
pub fn prove(
    keys: &Keys,
    cfg: &PoseidonConfig<Fq>,
    public: &Public,
    vouchers: Vec<VoucherWitness>,
    rng: &mut (impl RngCore + CryptoRng),
) -> ark_groth16::Proof<Bls12_381> {
    let circuit = SocialCircuit {
        cfg: cfg.clone(),
        k: vouchers.len(),
        public: Some(public.clone()),
        vouchers: Some(vouchers),
    };
    Groth16::<Bls12_381>::prove(&keys.pk, circuit, rng).expect("prove")
}

/// Verify, and check that the tags differ.
pub fn verify(keys: &Keys, public: &Public, proof: &ark_groth16::Proof<Bls12_381>) -> bool {
    let mut t = public.tags.clone();
    t.sort();
    if t.windows(2).any(|w| w[0] == w[1]) {
        return false;
    }
    Groth16::<Bls12_381>::verify_with_processed_vk(&keys.pvk, &public.inputs(), proof)
        .unwrap_or(false)
}
