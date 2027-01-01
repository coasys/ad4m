//! The tests of plan 4.6. Run them in release mode: the pairing code is slow in debug builds
//! (`cargo test --release -p ad4m-social-proof`).

use ad4m_social_proof::accumulator::verify_witness;
use ad4m_social_proof::fixture::World;
use ad4m_social_proof::group::to_bytes;
use ad4m_social_proof::proof::{prove_with, Checks};
use ad4m_social_proof::setmember::{verify_cert, MemberDirectory};
use ad4m_social_proof::{issue_vrc, prove, verify, ProofError, VrcEdge};
use ark_std::rand::rngs::StdRng;
use ark_std::rand::{RngCore, SeedableRng};
use proptest::prelude::*;

fn rng(seed: u64) -> StdRng {
    StdRng::seed_from_u64(seed)
}

fn contains(hay: &[u8], needle: &[u8]) -> bool {
    needle.len() <= hay.len() && hay.windows(needle.len()).any(|w| w == needle)
}

#[test]
fn issued_vrc_checks_and_cert_verifies() {
    let w = World::build(3, 1);
    let set = w.directory.commitment();
    for v in &w.vrcs {
        assert!(v.check());
        assert!(verify_cert(&set, &v.voucher, v.cert.as_ref().unwrap()));
    }
    let other = MemberDirectory::generate(&mut rng(99)).commitment();
    assert!(!verify_cert(
        &other,
        &w.vrcs[0].voucher,
        w.vrcs[0].cert.as_ref().unwrap()
    ));
}

#[test]
fn k_valid_vouchers_verify() {
    let mut w = World::build(8, 2);
    let s = w.statement(3, "nonce-1");
    let p = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
    verify(&p, &s, &w.holders).unwrap();
}

#[test]
fn k_minus_one_fails() {
    let mut w = World::build(2, 3);
    // The holder has 2 vouchers: a proof of 3 cannot be made.
    let s3 = w.statement(3, "n");
    assert_eq!(
        prove(&w.vrcs, &w.witnesses, &s3, &w.holder, &mut w.rng).unwrap_err(),
        ProofError::NotEnoughVouchers { have: 2, need: 3 }
    );
    // A proof of 2, shown against a statement that asks 3, fails; so does a proof whose
    // statement field was changed to ask 3.
    let s2 = w.statement(2, "n");
    let p2 = prove(&w.vrcs, &w.witnesses, &s2, &w.holder, &mut w.rng).unwrap();
    verify(&p2, &s2, &w.holders).unwrap();
    assert!(verify(&p2, &s3, &w.holders).is_err());
    let mut relabelled = p2.clone();
    relabelled.statement = s3.clone();
    assert!(verify(&relabelled, &s3, &w.holders).is_err());
}

#[test]
fn revoked_vrc_fails() {
    let mut w = World::build(3, 4);
    let old_witness = w.witnesses.by_id[&w.vrcs[0].edge.id];
    w.end_vrc(0);
    let s = w.statement(3, "n");
    // The holder's witnesses are current and the revoked VRC has none: no proof.
    assert_eq!(
        prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap_err(),
        ProofError::NotEnoughVouchers { have: 2, need: 3 }
    );
    // The holder puts the old witness back and proves anyway: the verifier refuses.
    w.witnesses.by_id.insert(w.vrcs[0].edge.id, old_witness);
    let p = prove_with(
        &w.vrcs,
        &w.witnesses,
        &s,
        &w.holder,
        &mut w.rng,
        Checks::default(),
    )
    .unwrap();
    assert_eq!(verify(&p, &s, &w.holders).unwrap_err(), ProofError::Invalid);
    // Witnesses of the old accumulator value are refused by `prove` itself.
    let mut stale = w.witnesses.clone();
    stale.value = w.manager.value();
    let other = World::build(1, 77).manager.value();
    stale.value = other;
    assert_eq!(
        prove(&w.vrcs, &stale, &s, &w.holder, &mut w.rng).unwrap_err(),
        ProofError::StaleWitness
    );
}

#[test]
fn updated_witnesses_prove_after_add_and_remove() {
    let mut w = World::build(5, 5);
    w.end_vrc(0);
    // A new VRC is added by the manager; the holder applies the change.
    let keys = ad4m_social_proof::VoucherKeys::generate(&mut w.rng);
    let cert = w.directory.admit(&keys.public(), &mut w.rng);
    let mut id = [0u8; 32];
    w.rng.fill_bytes(&mut id);
    let edge = VrcEdge {
        id,
        holder_did: w.holder.did.clone(),
        voucher_did: "did:scid:coasys:1:late".into(),
        context: w.context.clone(),
        issued_at: 1,
    };
    let (change, witness) = w.manager.add(&id);
    w.witnesses.apply(&change);
    w.witnesses.by_id.insert(id, witness);
    w.vrcs
        .push(issue_vrc(edge, 1, &keys, Some(cert), &mut w.rng));
    for v in &w.vrcs[1..] {
        assert!(verify_witness(
            &w.witnesses.value,
            &v.edge.id,
            &w.witnesses.by_id[&v.edge.id]
        ));
    }
    let s = w.statement(5, "n");
    let p = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
    verify(&p, &s, &w.holders).unwrap();
}

#[test]
fn voucher_outside_member_set_fails() {
    // Two members and one outsider: the holder cannot reach 3.
    let mut w = World::build_with(2, 1, 6);
    let s = w.statement(3, "n");
    assert_eq!(
        prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap_err(),
        ProofError::NotEnoughVouchers { have: 2, need: 3 }
    );
    // The outsider gets a certificate from another directory (a ring outside the space) and
    // the holder proves with it: the verifier refuses.
    let ring = MemberDirectory::generate(&mut rng(1234));
    let cert = ring.admit(&w.vrcs[2].voucher, &mut w.rng);
    w.vrcs[2].cert = Some(cert);
    let p = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
    assert_eq!(verify(&p, &s, &w.holders).unwrap_err(), ProofError::Invalid);
}

#[test]
fn two_vrcs_from_one_voucher_count_once() {
    let mut w = World::build(2, 7);
    // A second VRC from voucher 0, with its own id and witness.
    let mut id = [0u8; 32];
    w.rng.fill_bytes(&mut id);
    let edge = VrcEdge {
        id,
        holder_did: w.holder.did.clone(),
        voucher_did: "did:scid:coasys:1:voucher-0".into(),
        context: w.context.clone(),
        issued_at: 5,
    };
    let (change, witness) = w.manager.add(&id);
    w.witnesses.apply(&change);
    w.witnesses.by_id.insert(id, witness);
    let cert = w.vrcs[0].cert.clone();
    let dup = issue_vrc(edge, 5, &w.voucher_keys[0], cert, &mut w.rng);
    w.vrcs.push(dup);
    assert_eq!(w.vrcs.len(), 3);
    let s = w.statement(3, "n");
    assert_eq!(
        prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap_err(),
        ProofError::NotEnoughVouchers { have: 2, need: 3 }
    );
    // A holder who skips the check: the verifier sees two equal blinded tags and refuses.
    let p = prove_with(
        &w.vrcs,
        &w.witnesses,
        &s,
        &w.holder,
        &mut w.rng,
        Checks {
            allow_same_voucher: true,
        },
    )
    .unwrap();
    assert_eq!(
        verify(&p, &s, &w.holders).unwrap_err(),
        ProofError::DuplicateVoucher
    );
}

#[test]
fn another_nonce_fails() {
    let mut w = World::build(4, 8);
    let s = w.statement(3, "nonce-a");
    let p = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
    let s2 = w.statement(3, "nonce-b");
    assert!(verify(&p, &s2, &w.holders).is_err());
    // Replaying the bytes under a rewritten statement field is refused too.
    let mut replay = p.clone();
    replay.statement = s2.clone();
    assert_eq!(
        verify(&replay, &s2, &w.holders).unwrap_err(),
        ProofError::BadHolderSignature
    );
}

#[test]
fn tampered_bytes_and_other_holder_fail() {
    let mut w = World::build(4, 9);
    let s = w.statement(3, "n");
    let p = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
    let mut bad = p.clone();
    let mid = bad.bytes.len() / 2;
    bad.bytes[mid] ^= 1;
    assert!(verify(&bad, &s, &w.holders).is_err());
    let empty = ad4m_social_proof::Ed25519Holders::default();
    assert_eq!(
        verify(&p, &s, &empty).unwrap_err(),
        ProofError::BadHolderSignature
    );
}

#[test]
fn verifier_bytes_hold_no_voucher_did_and_no_voucher_key() {
    let mut w = World::build(5, 10);
    let s = w.statement(3, "n");
    let p = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
    verify(&p, &s, &w.holders).unwrap();
    for v in &w.vrcs {
        assert!(
            !contains(&p.bytes, v.edge.voucher_did.as_bytes()),
            "voucher DID in bytes"
        );
        assert!(
            !contains(&p.bytes, &to_bytes(&v.voucher.w1)),
            "voucher BBS key in bytes"
        );
        assert!(
            !contains(&p.bytes, &to_bytes(&v.voucher.w2)),
            "voucher tag key in bytes"
        );
        let cert = v.cert.as_ref().unwrap();
        assert!(!contains(&p.bytes, &to_bytes(&cert.z)));
        assert!(!contains(&p.bytes, &to_bytes(&cert.y)));
        assert!(!contains(&p.bytes, &to_bytes(&cert.y_hat)));
        assert!(
            !contains(&p.bytes, &to_bytes(&v.tag)),
            "unblinded tag in bytes"
        );
        assert!(
            !contains(&p.bytes, &to_bytes(&v.signature.a)),
            "signature in bytes"
        );
        assert!(!contains(&p.bytes, &v.edge.id), "VRC id in bytes");
    }
    // The holder's own DID is in the bytes: no pseudonyms.
    assert!(contains(&p.bytes, w.holder.did.as_bytes()));
}

#[test]
fn two_proofs_of_one_holder_share_no_voucher_value() {
    let mut w = World::build(3, 11);
    let s = w.statement(3, "n1");
    let a = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
    let b = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
    verify(&a, &s, &w.holders).unwrap();
    verify(&b, &s, &w.holders).unwrap();
    // Every 48-byte window of the first proof, after the holder's DID, is absent from the second:
    // no tag, key or signature element repeats.
    let skip = 4 + w.holder.did.len() + 4;
    let x = &a.bytes[skip + 48..a.bytes.len() - 80];
    let y = &b.bytes[skip + 48..b.bytes.len() - 80];
    for chunk in x.chunks(48) {
        if chunk.len() == 48 {
            assert!(!contains(y, chunk));
        }
    }
}

#[test]
fn expiry_fallback_works_and_expired_vrcs_fail() {
    let mut w = World::build(4, 12);
    w.renew_all(5);
    let s = w.statement_epoch(3, 5, "n");
    let p = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
    verify(&p, &s, &w.holders).unwrap();
    // The epoch moves on: the old VRCs no longer count.
    let s6 = w.statement_epoch(3, 6, "n");
    assert_eq!(
        prove(&w.vrcs, &w.witnesses, &s6, &w.holder, &mut w.rng).unwrap_err(),
        ProofError::NotEnoughVouchers { have: 0, need: 3 }
    );
    assert!(verify(&p, &s6, &w.holders).is_err());
    // A proof for epoch 5 shown as epoch 6 with a rewritten statement fails.
    let mut r = p.clone();
    r.statement = s6.clone();
    assert!(verify(&r, &s6, &w.holders).is_err());
}

proptest! {
    #![proptest_config(ProptestConfig { cases: 16, ..ProptestConfig::default() })]

    /// A valid proof verifies for random edge sets: random number of members, outsiders, ended
    /// VRCs and k.
    #[test]
    fn random_edge_sets(
        seed in any::<u64>(),
        members in 2usize..8,
        outsiders in 0usize..3,
        ended in 0usize..3,
        k in 1u32..4,
    ) {
        let mut w = World::build_with(members, outsiders, seed);
        for i in 0..ended.min(members) {
            w.end_vrc(i);
        }
        // Drop the ended VRCs from the holder's set, as the holder would.
        let alive: Vec<_> = w.vrcs.iter().filter(|v| w.witnesses.by_id.contains_key(&v.edge.id) || v.cert.is_none()).cloned().collect();
        let usable = alive.iter().filter(|v| v.cert.is_some() && w.witnesses.by_id.contains_key(&v.edge.id)).count() as u32;
        let s = w.statement(k, "prop");
        let result = prove(&alive, &w.witnesses, &s, &w.holder, &mut w.rng);
        if usable >= k {
            let p = result.unwrap();
            prop_assert!(verify(&p, &s, &w.holders).is_ok());
        } else {
            prop_assert_eq!(result.unwrap_err(), ProofError::NotEnoughVouchers { have: usable, need: k });
        }
    }
}
