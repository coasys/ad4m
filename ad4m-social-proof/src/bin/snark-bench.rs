//! Benchmark of candidate (b), the Groth16 circuit. `snark-bench [k...]` (default 1 3 10).
//! Prints one JSON object per line. Needs feature `snark`.

use std::time::Instant;

use ad4m_social_proof::snark::*;
use ark_ff::UniformRand;
use ark_serialize::CanonicalSerialize;
use ark_std::rand::rngs::StdRng;
use ark_std::rand::SeedableRng;

fn ms(t: Instant) -> f64 {
    t.elapsed().as_secs_f64() * 1000.0
}

fn main() {
    let ks: Vec<usize> = {
        let a: Vec<usize> = std::env::args()
            .skip(1)
            .filter_map(|a| a.parse().ok())
            .collect();
        if a.is_empty() {
            vec![1, 3, 10]
        } else {
            a
        }
    };
    let mut rng = StdRng::seed_from_u64(7);
    let cfg = poseidon_config();
    // 1000 vouchers in the member tree; 1000 VRCs in the valid tree (one per voucher).
    let n = 1000usize;
    let t = Instant::now();
    let keys: Vec<VoucherKey> = (0..n).map(|_| VoucherKey::generate(&mut rng)).collect();
    let leaves: Vec<_> = keys.iter().map(|k| k.leaf(&cfg)).collect();
    let mut members = Tree::new(&cfg, &leaves);
    let ids: Vec<_> = (0..n).map(|_| ark_bls12_381::Fr::rand(&mut rng)).collect();
    let id_leaves: Vec<_> = ids.iter().map(|id| hash(&cfg, &[*id])).collect();
    let mut valid = Tree::new(&cfg, &id_leaves);
    println!(
        "{{\"case\":\"snark/build_trees_and_keys\",\"vouchers\":{n},\"ms\":{:.1}}}",
        ms(t)
    );

    let context = ark_bls12_381::Fr::rand(&mut rng);
    let holder = ark_bls12_381::Fr::rand(&mut rng);
    let nonce = ark_bls12_381::Fr::rand(&mut rng);
    let sigs: Vec<Signature> = (0..n)
        .map(|i| {
            sign(
                &cfg,
                &keys[i],
                vrc_message(&cfg, holder, context, ids[i]),
                &mut rng,
            )
        })
        .collect();

    for &k in &ks {
        let cons = constraint_count(k);
        println!("{{\"case\":\"snark/constraints\",\"k\":{k},\"constraints\":{cons}}}");
        let t = Instant::now();
        let kp = setup(k, &mut rng);
        println!("{{\"case\":\"snark/setup\",\"k\":{k},\"ms\":{:.1}}}", ms(t));
        let witnesses: Vec<VoucherWitness> = (0..k)
            .map(|i| VoucherWitness {
                pk: keys[i].pk,
                sig_r: sigs[i].r,
                sig_s: sigs[i].s,
                member_path: members.path(i),
                id: ids[i],
                valid_path: valid.path(i),
            })
            .collect();
        let public = Public {
            member_root: members.root(),
            valid_root: valid.root(),
            context,
            holder,
            nonce,
            tags: (0..k)
                .map(|i| tag(&cfg, &keys[i].pk, context, holder))
                .collect(),
        };
        let t = Instant::now();
        let proof = prove(&kp, &cfg, &public, witnesses, &mut rng);
        let prove_ms = ms(t);
        let mut size = Vec::new();
        proof.serialize_compressed(&mut size).expect("vec");
        let t = Instant::now();
        let ok = verify(&kp, &public, &proof);
        println!(
            "{{\"case\":\"snark/prove_verify\",\"k\":{k},\"prove_ms\":{prove_ms:.1},\"verify_ms\":{:.2},\"proof_bytes\":{},\"public_inputs\":{},\"ok\":{ok}}}",
            ms(t),
            size.len(),
            public.inputs().len()
        );
    }

    // The update when a VRC ends: the manager recomputes one path; a holder's path update.
    let t = Instant::now();
    let changed = valid.set(0, ark_bls12_381::Fr::from(0u64));
    println!(
        "{{\"case\":\"snark/manager_remove_one\",\"ms\":{:.3}}}",
        ms(t)
    );
    let mut paths: Vec<Path> = (1..n).map(|i| valid.path(i)).collect();
    let t = Instant::now();
    for (j, p) in paths.iter_mut().enumerate() {
        p.update(j + 1, 0, &changed);
    }
    println!(
        "{{\"case\":\"snark/holder_update_all_paths\",\"paths\":{},\"ms\":{:.3}}}",
        paths.len(),
        ms(t)
    );
    let _ = &mut members;
}
