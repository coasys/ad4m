#![cfg(feature = "snark")]
//! Candidate (b): the Groth16 circuit proves what it states and nothing weaker.

use ad4m_social_proof::snark::*;
use ark_bls12_381::Fr;
use ark_ff::UniformRand;
use ark_relations::gr1cs::{ConstraintSynthesizer, ConstraintSystem};
use ark_std::rand::rngs::StdRng;
use ark_std::rand::SeedableRng;

struct Fixture {
    cfg: ark_crypto_primitives::sponge::poseidon::PoseidonConfig<Fr>,
    keys: Vec<VoucherKey>,
    ids: Vec<Fr>,
    sigs: Vec<Signature>,
    members: Tree,
    valid: Tree,
    context: Fr,
    holder: Fr,
}

fn fixture(n: usize) -> Fixture {
    let mut rng = StdRng::seed_from_u64(11);
    let cfg = poseidon_config();
    let keys: Vec<VoucherKey> = (0..n).map(|_| VoucherKey::generate(&mut rng)).collect();
    let leaves: Vec<Fr> = keys.iter().map(|k| k.leaf(&cfg)).collect();
    let ids: Vec<Fr> = (0..n).map(|_| Fr::rand(&mut rng)).collect();
    let id_leaves: Vec<Fr> = ids.iter().map(|i| hash(&cfg, &[*i])).collect();
    let context = Fr::rand(&mut rng);
    let holder = Fr::rand(&mut rng);
    let sigs = (0..n)
        .map(|i| {
            sign(
                &cfg,
                &keys[i],
                vrc_message(&cfg, holder, context, ids[i]),
                &mut rng,
            )
        })
        .collect();
    Fixture {
        members: Tree::new(&cfg, &leaves),
        valid: Tree::new(&cfg, &id_leaves),
        cfg,
        keys,
        ids,
        sigs,
        context,
        holder,
    }
}

fn witnesses(f: &Fixture, which: &[usize]) -> Vec<VoucherWitness> {
    which
        .iter()
        .map(|&i| VoucherWitness {
            pk: f.keys[i].pk,
            sig_r: f.sigs[i].r,
            sig_s: f.sigs[i].s,
            member_path: f.members.path(i),
            id: f.ids[i],
            valid_path: f.valid.path(i),
        })
        .collect()
}

fn public(f: &Fixture, which: &[usize]) -> Public {
    Public {
        member_root: f.members.root(),
        valid_root: f.valid.root(),
        context: f.context,
        holder: f.holder,
        nonce: Fr::from(42u64),
        tags: which
            .iter()
            .map(|&i| tag(&f.cfg, &f.keys[i].pk, f.context, f.holder))
            .collect(),
    }
}

fn satisfied(f: &Fixture, pubs: &Public, w: Vec<VoucherWitness>) -> bool {
    let cs = ConstraintSystem::<Fr>::new_ref();
    SocialCircuit {
        cfg: f.cfg.clone(),
        k: w.len(),
        public: Some(pubs.clone()),
        vouchers: Some(w),
    }
    .generate_constraints(cs.clone())
    .expect("synthesis");
    cs.is_satisfied().expect("satisfaction check")
}

#[test]
fn valid_witness_satisfies_and_proof_verifies() {
    let f = fixture(8);
    let which = [1, 4];
    let pubs = public(&f, &which);
    assert!(satisfied(&f, &pubs, witnesses(&f, &which)));
    let mut rng = StdRng::seed_from_u64(1);
    let keys = setup(2, &mut rng);
    let proof = prove(&keys, &f.cfg, &pubs, witnesses(&f, &which), &mut rng);
    assert!(verify(&keys, &pubs, &proof));
}

#[test]
fn wrong_tag_or_other_nonce_fails() {
    let f = fixture(8);
    let which = [1, 4];
    let pubs = public(&f, &which);
    let mut rng = StdRng::seed_from_u64(2);
    let keys = setup(2, &mut rng);
    let proof = prove(&keys, &f.cfg, &pubs, witnesses(&f, &which), &mut rng);
    let mut other_tag = pubs.clone();
    other_tag.tags[0] += Fr::from(1u64);
    assert!(!verify(&keys, &other_tag, &proof));
    let mut other_nonce = pubs.clone();
    other_nonce.nonce = Fr::from(43u64);
    assert!(!verify(&keys, &other_nonce, &proof));
}

#[test]
fn voucher_outside_member_tree_is_unsatisfied() {
    let f = fixture(8);
    let mut rng = StdRng::seed_from_u64(3);
    let outsider = VoucherKey::generate(&mut rng);
    let sig = sign(
        &f.cfg,
        &outsider,
        vrc_message(&f.cfg, f.holder, f.context, f.ids[0]),
        &mut rng,
    );
    let mut w = witnesses(&f, &[0]);
    w[0].pk = outsider.pk;
    w[0].sig_r = sig.r;
    w[0].sig_s = sig.s;
    let pubs = Public {
        tags: vec![tag(&f.cfg, &outsider.pk, f.context, f.holder)],
        ..public(&f, &[0])
    };
    assert!(!satisfied(&f, &pubs, w));
}

#[test]
fn ended_vrc_is_unsatisfied_after_tree_update() {
    let mut f = fixture(8);
    let which = [2];
    let old_path = witnesses(&f, &which);
    f.valid.set(2, Fr::from(0u64));
    let pubs = public(&f, &which);
    // The holder still has the path of the old tree: it no longer reaches the new root.
    assert!(!satisfied(&f, &pubs, old_path));
}

#[test]
fn forged_signature_is_unsatisfied() {
    let f = fixture(8);
    let mut w = witnesses(&f, &[3]);
    w[0].sig_s += ark_ed_on_bls12_381::Fr::from(1u64);
    assert!(!satisfied(&f, &public(&f, &[3]), w));
}

#[test]
fn same_voucher_twice_fails_the_tag_check() {
    let f = fixture(8);
    let which = [5, 5];
    let pubs = public(&f, &which);
    let mut rng = StdRng::seed_from_u64(4);
    let keys = setup(2, &mut rng);
    let proof = prove(&keys, &f.cfg, &pubs, witnesses(&f, &which), &mut rng);
    assert!(!verify(&keys, &pubs, &proof));
}

#[test]
fn holder_path_update_matches_recomputed_tree() {
    let mut f = fixture(16);
    let changed = f.valid.set(3, Fr::from(0u64));
    for i in (0..16).filter(|&i| i != 3) {
        let mut stale = {
            // Path of the tree before the change: rebuild from the fixture's own data.
            let g = fixture(16);
            g.valid.path(i)
        };
        stale.update(i, 3, &changed);
        let fresh = f.valid.path(i);
        assert_eq!(stale.siblings, fresh.siblings, "leaf {i}");
    }
}
