//! A synthetic world for tests, benchmarks and the wasm and phone runs: a space with members, a
//! holder with VRCs from them, an accumulator. Everything is generated from a seed. No real key
//! and no real identity is involved.

use ark_std::rand::rngs::StdRng;
use ark_std::rand::{RngCore, SeedableRng};

use crate::accumulator::{AccumulatorManager, AccumulatorWitnesses, Change};
use crate::setmember::{MemberDirectory, VoucherKeys};
use crate::{
    issue_vrc, Ed25519Holders, Ed25519Signer, ProvableVrc, Revocation, SocialStatement, VrcEdge,
};

pub struct World {
    pub rng: StdRng,
    pub context: String,
    pub directory: MemberDirectory,
    pub manager: AccumulatorManager,
    pub holder: Ed25519Signer,
    pub holders: Ed25519Holders,
    pub voucher_keys: Vec<VoucherKeys>,
    pub vrcs: Vec<ProvableVrc>,
    pub witnesses: AccumulatorWitnesses,
}

impl World {
    /// A holder with `n_vrcs` VRCs, each from a different member of the space.
    pub fn build(n_vrcs: usize, seed: u64) -> World {
        Self::build_with(n_vrcs, 0, seed)
    }

    /// As `build`, plus `n_outsiders` more VRCs from vouchers the space never admitted.
    pub fn build_with(n_vrcs: usize, n_outsiders: usize, seed: u64) -> World {
        let mut rng = StdRng::seed_from_u64(seed);
        let context = "space:00000000-test:member".to_string();
        let directory = MemberDirectory::generate(&mut rng);
        let mut manager = AccumulatorManager::new(&mut rng);
        let mut seed32 = [0u8; 32];
        rng.fill_bytes(&mut seed32);
        let holder_key = ed25519_dalek::SigningKey::from_bytes(&seed32);
        let holder_did = "did:scid:coasys:1:holder-test".to_string();
        let mut holders = Ed25519Holders::default();
        holders
            .0
            .insert(holder_did.clone(), holder_key.verifying_key());
        let holder = Ed25519Signer {
            did: holder_did.clone(),
            key: holder_key,
        };
        let mut witnesses = AccumulatorWitnesses::new(manager.value());
        let mut voucher_keys = Vec::new();
        let mut vrcs = Vec::new();
        for i in 0..(n_vrcs + n_outsiders) {
            let keys = VoucherKeys::generate(&mut rng);
            let member = i < n_vrcs;
            let cert = member.then(|| directory.admit(&keys.public(), &mut rng));
            let mut id = [0u8; 32];
            rng.fill_bytes(&mut id);
            let edge = VrcEdge {
                id,
                holder_did: holder_did.clone(),
                voucher_did: format!("did:scid:coasys:1:voucher-{i}"),
                context: context.clone(),
                issued_at: 1_700_000_000 + i as u64,
            };
            let (change, _) = manager.add(&id);
            let _ = change;
            let time_attr = edge.issued_at;
            vrcs.push(issue_vrc(edge, time_attr, &keys, cert, &mut rng));
            voucher_keys.push(keys);
        }
        // Witnesses against the final value: the manager issues them (it holds the secret).
        witnesses.value = manager.value();
        for v in &vrcs {
            witnesses
                .by_id
                .insert(v.edge.id, manager.witness(&v.edge.id));
        }
        World {
            rng,
            context,
            directory,
            manager,
            holder,
            holders,
            voucher_keys,
            vrcs,
            witnesses,
        }
    }

    /// A statement with the accumulator as the revocation method.
    pub fn statement(&self, k: u32, nonce: &str) -> SocialStatement {
        SocialStatement {
            context: self.context.clone(),
            min_count: k,
            member_set: self.directory.commitment(),
            revocation: Revocation::Accumulator(self.manager.value()),
            nonce: nonce.to_string(),
        }
    }

    /// A statement with expiry as the revocation method.
    pub fn statement_epoch(&self, k: u32, epoch: u64, nonce: &str) -> SocialStatement {
        SocialStatement {
            context: self.context.clone(),
            min_count: k,
            member_set: self.directory.commitment(),
            revocation: Revocation::Epoch(epoch),
            nonce: nonce.to_string(),
        }
    }

    /// Re-issue every VRC for `epoch`: the renewal of the fallback. Each voucher signs again.
    pub fn renew_all(&mut self, epoch: u64) {
        let mut renewed = Vec::with_capacity(self.vrcs.len());
        for (v, keys) in self.vrcs.iter().zip(&self.voucher_keys) {
            renewed.push(issue_vrc(
                v.edge.clone(),
                epoch,
                keys,
                v.cert.clone(),
                &mut self.rng,
            ));
        }
        self.vrcs = renewed;
    }

    /// End one VRC: the manager removes it and the holder applies the change to every witness.
    pub fn end_vrc(&mut self, index: usize) -> Change {
        let id = self.vrcs[index].edge.id;
        let change = self.manager.remove(&id);
        self.witnesses.apply(&change);
        change
    }
}
