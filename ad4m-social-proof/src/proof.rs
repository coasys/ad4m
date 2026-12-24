//! The composed proof: `prove` and `verify`.
//!
//! For each of the k vouchers the holder shows, in one Fiat-Shamir proof:
//!
//! 1. A re-randomised key class `(g', w1', w2')` of the voucher and the space's SPS-EQ
//!    certificate moved to it (`setmember`). The verifier learns that a member of the space
//!    signed, not which.
//! 2. A BBS+ proof of knowledge of a signature under `w1'` on the attributes (holder, context,
//!    VRC id, time). The holder and the context are disclosed (and equal the statement's); the
//!    id and, with an accumulator, the time stay hidden.
//! 3. With an accumulator: a proof that the hidden VRC id has a witness in the accumulator
//!    (`accumulator`), tied to the BBS+ proof by one shared response for the id.
//! 4. A blinded tag `T = nu * tag`: the voucher's signature on the holder in the context, times
//!    one fresh scalar `nu` for the whole proof. Two VRCs of one voucher give one `T`, so the
//!    verifier counts distinct `T` values. `nu` is fresh, so the same voucher gives a different
//!    `T` in the next proof.
//!
//! The holder then signs the whole proof body with their identity key.
//!
//! All pairing equations of all vouchers fold into one multi-pairing with random 128-bit weights
//! (a hash of the proof, so verification needs no RNG), and one final exponentiation.

use ark_bls12_381::{Bls12_381, G1Affine, G1Projective, G2Affine};
use ark_ec::pairing::Pairing;
use ark_ec::{AffineRepr, CurveGroup, VariableBaseMSM};
use ark_ff::{Field, One, UniformRand, Zero};
use ark_std::rand::{CryptoRng, RngCore};
use sha2::{Digest, Sha256};

use crate::accumulator::AccumulatorWitnesses;
use crate::bbs::attributes;
use crate::group::{
    g1_gen, g2_gen, generators, hash_to_scalar, id_scalar, norm1, short_scalar, tag_base, Reader,
    Scalar, Writer,
};
use crate::setmember::{change_rep, VoucherPublic};
use crate::{
    HolderVerifier, ProofError, ProvableVrc, Revocation, Signer, SocialProof, SocialStatement,
};

const BODY_DST: &[u8] = b"ad4m-social-proof/holder-signature/v1";

/// One voucher's part of a proof, as it goes on the wire.
struct Item {
    key: VoucherPublic,
    z: G2Affine,
    y: G2Affine,
    y_hat: G1Affine,
    a1: G1Affine,
    abar: G1Affine,
    d: G1Affine,
    tag: G1Affine,
    acc: Option<(G1Affine, G1Affine)>, // (witness^ra, ubar)
    // responses
    z_e: Scalar,
    z_r2: Scalar,
    z_r3: Scalar,
    z_sp: Scalar,
    z_id: Scalar,
    z_time: Option<Scalar>,
    z_ra: Option<Scalar>,
}

impl Item {
    /// The public part, hashed into the challenge.
    fn write_public(&self, w: &mut Writer) {
        w.point(&self.key.g);
        w.point(&self.key.w1);
        w.point(&self.key.w2);
        w.point(&self.z);
        w.point(&self.y);
        w.point(&self.y_hat);
        w.point(&self.a1);
        w.point(&self.abar);
        w.point(&self.d);
        w.point(&self.tag);
        if let Some((wh, ub)) = &self.acc {
            w.point(wh);
            w.point(ub);
        }
    }

    fn write(&self, w: &mut Writer) {
        self.write_public(w);
        w.point(&self.z_e);
        w.point(&self.z_r2);
        w.point(&self.z_r3);
        w.point(&self.z_sp);
        w.point(&self.z_id);
        if let (Some(zt), Some(zr)) = (&self.z_time, &self.z_ra) {
            w.point(zt);
            w.point(zr);
        }
    }

    fn read(r: &mut Reader, with_acc: bool) -> Result<Self, ProofError> {
        let key = VoucherPublic {
            g: r.point()?,
            w1: r.point()?,
            w2: r.point()?,
        };
        let z = r.point()?;
        let y = r.point()?;
        let y_hat = r.point()?;
        let a1 = r.point()?;
        let abar = r.point()?;
        let d = r.point()?;
        let tag = r.point()?;
        let acc = if with_acc {
            Some((r.point()?, r.point()?))
        } else {
            None
        };
        let z_e = r.point()?;
        let z_r2 = r.point()?;
        let z_r3 = r.point()?;
        let z_sp = r.point()?;
        let z_id = r.point()?;
        let (z_time, z_ra) = if with_acc {
            (Some(r.point()?), Some(r.point()?))
        } else {
            (None, None)
        };
        Ok(Self {
            key,
            z,
            y,
            y_hat,
            a1,
            abar,
            d,
            tag,
            acc,
            z_e,
            z_r2,
            z_r3,
            z_sp,
            z_id,
            z_time,
            z_ra,
        })
    }
}

/// The three (or two) Schnorr commitments of one voucher.
struct Commitments {
    t1: G1Affine,
    t2: G1Affine,
    t3: Option<G1Affine>,
}

fn challenge(
    stmt: &[u8; 32],
    holder: &str,
    h_nu: &G1Affine,
    t_nu: &G1Affine,
    items: &[Item],
    commits: &[Commitments],
) -> Scalar {
    let mut w = Writer::default();
    w.bytes(stmt);
    w.bytes(holder.as_bytes());
    w.point(h_nu);
    w.point(t_nu);
    for (it, c) in items.iter().zip(commits) {
        it.write_public(&mut w);
        w.point(&c.t1);
        w.point(&c.t2);
        if let Some(t3) = &c.t3 {
            w.point(t3);
        }
    }
    hash_to_scalar("ad4m-social-proof/challenge", &[&w.0])
}

fn msm1(bases: &[G1Affine], scalars: &[Scalar]) -> G1Projective {
    G1Projective::msm(bases, scalars).expect("same length")
}

fn eligible<'a>(
    vrcs: &'a [ProvableVrc],
    witnesses: &AccumulatorWitnesses,
    s: &SocialStatement,
    holder: &str,
    dedupe: bool,
) -> Vec<&'a ProvableVrc> {
    let mut out: Vec<&ProvableVrc> = Vec::new();
    let mut seen: Vec<G1Affine> = Vec::new();
    for v in vrcs {
        if v.edge.holder_did != holder || v.edge.context != s.context || v.cert.is_none() {
            continue;
        }
        match &s.revocation {
            Revocation::Accumulator(_) => {
                if !witnesses.by_id.contains_key(&v.edge.id) {
                    continue;
                }
            }
            Revocation::Epoch(e) => {
                if v.time_attr != *e {
                    continue;
                }
            }
        }
        // Two VRCs of one voucher in this context share one tag: they count once.
        if dedupe && seen.contains(&v.tag) {
            continue;
        }
        seen.push(v.tag);
        out.push(v);
        if out.len() as u32 == s.min_count {
            break;
        }
    }
    out
}

/// Make a proof for `s` from the holder's VRCs and witnesses.
///
/// Changes from the plan's signature: `rng` is an argument (no hidden global randomness, so the
/// code runs in wasm and in tests with a fixed seed). The `Vrc` slice is a slice of
/// [`ProvableVrc`].
pub fn prove(
    vrcs: &[ProvableVrc],
    witnesses: &AccumulatorWitnesses,
    s: &SocialStatement,
    holder_key: &dyn Signer,
    rng: &mut (impl RngCore + CryptoRng),
) -> Result<SocialProof, ProofError> {
    if let Revocation::Accumulator(a) = &s.revocation {
        if witnesses.value != *a {
            return Err(ProofError::StaleWitness);
        }
    }
    prove_with(vrcs, witnesses, s, holder_key, rng, Checks::default())
}

/// Checks `prove` makes that tests switch off to show the verifier refuses what they let through.
#[doc(hidden)]
#[derive(Clone, Copy, Default)]
pub struct Checks {
    /// Take two VRCs of one voucher as two vouchers.
    pub allow_same_voucher: bool,
}

/// As [`prove`], without the check that the witnesses belong to the statement's accumulator
/// value, and with the switches of [`Checks`]. A holder with stale witnesses makes a proof that
/// fails to verify; tests use this to show it.
#[doc(hidden)]
pub fn prove_with(
    vrcs: &[ProvableVrc],
    witnesses: &AccumulatorWitnesses,
    s: &SocialStatement,
    holder_key: &dyn Signer,
    rng: &mut (impl RngCore + CryptoRng),
    checks: Checks,
) -> Result<SocialProof, ProofError> {
    let holder = holder_key.did();
    let chosen = eligible(vrcs, witnesses, s, &holder, !checks.allow_same_voucher);
    if (chosen.len() as u32) < s.min_count {
        return Err(ProofError::NotEnoughVouchers {
            have: chosen.len() as u32,
            need: s.min_count,
        });
    }
    let gens = generators();
    let stmt = s.digest();
    let with_acc = matches!(s.revocation, Revocation::Accumulator(_));
    let acc_value = match &s.revocation {
        Revocation::Accumulator(a) => Some(a),
        Revocation::Epoch(_) => None,
    };

    // The blinded tag base.
    let base = tag_base(&s.context, &holder);
    let nu = Scalar::rand(rng);
    let h_nu = (base * nu).into_affine();
    let rho_nu = Scalar::rand(rng);
    let t_nu = (base * rho_nu).into_affine();

    struct Secrets {
        e: Scalar,
        r2: Scalar,
        r3: Scalar,
        sp: Scalar,
        id: Scalar,
        time: Scalar,
        ra: Scalar,
        rho: [Scalar; 7], // e, r2, r3, sp, id, time, ra
    }

    let mut items: Vec<Item> = Vec::new();
    let mut commits: Vec<Commitments> = Vec::new();
    let mut secrets: Vec<Secrets> = Vec::new();

    for v in &chosen {
        let cert = v.cert.as_ref().expect("filtered above");
        let (_, key, cert2) = change_rep(&v.voucher, cert, rng);
        let attrs = attributes(&v.edge.holder_did, &v.edge.context, &v.edge.id, v.time_attr);
        let sig = &v.signature;
        let b = crate::bbs::commit(&attrs, sig.s);

        let r1 = Scalar::rand(rng);
        let r2 = Scalar::rand(rng);
        let r3 = r1.inverse().expect("random nonzero");
        let a1 = G1Projective::from(sig.a) * r1;
        let b_r1 = b * r1;
        let abar = b_r1 - a1 * sig.e;
        let d = b_r1 - G1Projective::from(gens.h[0]) * r2;
        let sp = sig.s - r2 * r3;
        let tag = (G1Projective::from(v.tag) * nu).into_affine();

        let y = id_scalar(&v.edge.id);
        let (acc, ra) = if let Some(av) = acc_value {
            let w = witnesses.by_id[&v.edge.id];
            let ra = Scalar::rand(rng);
            let what = G1Projective::from(w) * ra;
            let ubar = G1Projective::from(av.v) * ra - what * y;
            let aff = G1Projective::normalize_batch(&[what, ubar]);
            (Some((aff[0], aff[1])), ra)
        } else {
            (None, Scalar::zero())
        };
        let aff = G1Projective::normalize_batch(&[a1, abar, d]);
        let rho: [Scalar; 7] = std::array::from_fn(|_| Scalar::rand(rng));
        let (a1, abar, d) = (aff[0], aff[1], aff[2]);

        // Schnorr commitments.
        let t1 = msm1(&[a1, gens.h[0]], &[-rho[0], rho[1]]);
        let mut bases = vec![d, gens.h[0], gens.h[3]];
        let mut scal = vec![rho[2], -rho[3], -rho[4]];
        if with_acc {
            bases.push(gens.h[4]);
            scal.push(-rho[5]);
        }
        let t2 = msm1(&bases, &scal);
        let t3 =
            acc.map(|(what, _)| msm1(&[acc_value.expect("acc mode").v, what], &[rho[6], -rho[4]]));
        let mut ts = vec![t1, t2];
        if let Some(t3) = t3 {
            ts.push(t3);
        }
        let ts = norm1(&ts);

        items.push(Item {
            key,
            z: cert2.z,
            y: cert2.y,
            y_hat: cert2.y_hat,
            a1,
            abar,
            d,
            tag,
            acc,
            z_e: Scalar::zero(),
            z_r2: Scalar::zero(),
            z_r3: Scalar::zero(),
            z_sp: Scalar::zero(),
            z_id: Scalar::zero(),
            z_time: None,
            z_ra: None,
        });
        commits.push(Commitments {
            t1: ts[0],
            t2: ts[1],
            t3: if with_acc { Some(ts[2]) } else { None },
        });
        secrets.push(Secrets {
            e: sig.e,
            r2,
            r3,
            sp,
            id: y,
            time: attrs[3],
            ra,
            rho,
        });
    }

    let c = challenge(&stmt, &holder, &h_nu, &t_nu, &items, &commits);
    for (it, sc) in items.iter_mut().zip(&secrets) {
        it.z_e = sc.rho[0] + c * sc.e;
        it.z_r2 = sc.rho[1] + c * sc.r2;
        it.z_r3 = sc.rho[2] + c * sc.r3;
        it.z_sp = sc.rho[3] + c * sc.sp;
        it.z_id = sc.rho[4] + c * sc.id;
        if with_acc {
            it.z_time = Some(sc.rho[5] + c * sc.time);
            it.z_ra = Some(sc.rho[6] + c * sc.ra);
        }
    }
    let z_nu = rho_nu + c * nu;

    let mut w = Writer::default();
    w.bytes(holder.as_bytes());
    w.u32(items.len() as u32);
    w.point(&h_nu);
    w.point(&z_nu);
    w.point(&c);
    for it in &items {
        it.write(&mut w);
    }
    let sig = holder_key.sign(&body_digest(&stmt, &w.0));
    w.bytes(&sig);
    Ok(SocialProof {
        statement: s.clone(),
        bytes: w.0,
    })
}

fn body_digest(stmt: &[u8; 32], body: &[u8]) -> [u8; 32] {
    let mut h = Sha256::new();
    h.update(BODY_DST);
    h.update(stmt);
    h.update(body);
    h.finalize().into()
}

/// Check `p` against the statement `s` the verifier made. The verifier needs no secret and
/// learns the holder's DID, the statement, and k blinded tags; nothing about the vouchers.
pub fn verify(
    p: &SocialProof,
    s: &SocialStatement,
    holders: &dyn HolderVerifier,
) -> Result<(), ProofError> {
    if p.statement != *s {
        return Err(ProofError::StatementMismatch("statement differs"));
    }
    let stmt = s.digest();
    let with_acc = matches!(s.revocation, Revocation::Accumulator(_));
    let acc_value = match &s.revocation {
        Revocation::Accumulator(a) => Some(a),
        Revocation::Epoch(_) => None,
    };
    let mut r = Reader(&p.bytes);
    let holder_bytes = r.bytes()?;
    let holder = String::from_utf8(holder_bytes).map_err(|_| ProofError::Format("holder"))?;
    let count = r.u32()?;
    if count < s.min_count {
        return Err(ProofError::TooFewInProof {
            have: count,
            need: s.min_count,
        });
    }
    if count > 4096 {
        return Err(ProofError::Format("count"));
    }
    let h_nu: G1Affine = r.point()?;
    let z_nu: Scalar = r.point()?;
    let c: Scalar = r.point()?;
    let mut items = Vec::with_capacity(count as usize);
    for _ in 0..count {
        items.push(Item::read(&mut r, with_acc)?);
    }
    let body_len = p.bytes.len() - r.0.len();
    let sig = r.bytes()?;
    r.done()?;
    let body = &p.bytes[..body_len];

    // The holder signs the body under their identity.
    if !holders.verify(&holder, &body_digest(&stmt, body), &sig) {
        return Err(ProofError::BadHolderSignature);
    }

    // Distinct vouchers: distinct blinded tags.
    let mut tags: Vec<[u8; 48]> = items
        .iter()
        .map(|i| {
            let mut b = [0u8; 48];
            let v = crate::group::to_bytes(&i.tag);
            b.copy_from_slice(&v);
            b
        })
        .collect();
    tags.sort();
    if tags.windows(2).any(|w| w[0] == w[1]) {
        return Err(ProofError::DuplicateVoucher);
    }
    if h_nu.is_zero() {
        return Err(ProofError::Invalid);
    }

    let gens = generators();
    let base = tag_base(&s.context, &holder);
    let attr_holder = hash_to_scalar("ad4m-social-proof/holder", &[holder.as_bytes()]);
    let attr_ctx = hash_to_scalar("ad4m-social-proof/context", &[s.context.as_bytes()]);

    // Recompute the Schnorr commitments from the responses and check the challenge.
    let t_nu = (G1Projective::from(base) * z_nu - G1Projective::from(h_nu) * c).into_affine();
    let mut commits = Vec::with_capacity(items.len());
    for it in &items {
        if it.a1.is_zero() || it.key.g.is_zero() {
            return Err(ProofError::Invalid);
        }
        let t1 = msm1(
            &[it.a1, gens.h[0], it.abar, it.d],
            &[-it.z_e, it.z_r2, -c, c],
        );
        let (rev_time_base, rev_time_scalar) = match &s.revocation {
            Revocation::Epoch(e) => (Some(gens.h[4]), Scalar::from(*e)),
            Revocation::Accumulator(_) => (None, Scalar::zero()),
        };
        let mut bases = vec![it.d, gens.h[0], gens.h[3], gens.b0, gens.h[1], gens.h[2]];
        let mut scal = vec![
            it.z_r3,
            -it.z_sp,
            -it.z_id,
            -c,
            -c * attr_holder,
            -c * attr_ctx,
        ];
        if let (Some(b), Some(zt)) = (rev_time_base, Some(rev_time_scalar)) {
            bases.push(b);
            scal.push(-c * zt);
        }
        if let Some(zt) = it.z_time {
            bases.push(gens.h[4]);
            scal.push(-zt);
        }
        let t2 = msm1(&bases, &scal);
        let t3 = match (&it.acc, acc_value, it.z_ra) {
            (Some((what, ubar)), Some(av), Some(zra)) => {
                Some(msm1(&[av.v, *what, *ubar], &[zra, -it.z_id, -c]))
            }
            _ => None,
        };
        let mut ts = vec![t1, t2];
        if let Some(t3) = t3 {
            ts.push(t3);
        }
        let ts = norm1(&ts);
        commits.push(Commitments {
            t1: ts[0],
            t2: ts[1],
            t3: if with_acc { Some(ts[2]) } else { None },
        });
    }
    let c2 = challenge(&stmt, &holder, &h_nu, &t_nu, &items, &commits);
    if c2 != c {
        return Err(ProofError::Invalid);
    }

    // Batch all pairing equations.
    let mut seed = Sha256::new();
    seed.update(stmt);
    seed.update(body);
    let seed: [u8; 32] = seed.finalize().into();
    let x = &s.member_set.x;
    let mut g1s: Vec<G1Projective> = Vec::new();
    let mut g2s: Vec<G2Affine> = Vec::new();
    let mut sum_g2gen = G1Projective::zero();
    let mut sum_key = G1Projective::zero();
    let h_nu_p = G1Projective::from(h_nu);
    for (i, it) in items.iter().enumerate() {
        let w: [Scalar; 5] = std::array::from_fn(|j| short_scalar(&seed, (i * 5 + j) as u32));
        // e(A', w1') = e(Abar, g')                                   weight w0
        // e(T, g') = e(h_nu, w2')                                    weight w1
        // e(X1,g') e(X2,w1') e(X3,w2') = e(Yhat, Z)                  weight w2
        // e(g1, Y) = e(Yhat, g2)                                     weight w3
        // e(What, key) = e(Ubar, g2)                                 weight w4
        g1s.push(
            -G1Projective::from(it.abar) * w[0]
                + G1Projective::from(it.tag) * w[1]
                + G1Projective::from(x[0]) * w[2],
        );
        g2s.push(it.key.g);
        g1s.push(G1Projective::from(it.a1) * w[0] + G1Projective::from(x[1]) * w[2]);
        g2s.push(it.key.w1);
        g1s.push(-h_nu_p * w[1] + G1Projective::from(x[2]) * w[2]);
        g2s.push(it.key.w2);
        g1s.push(-G1Projective::from(it.y_hat) * w[2]);
        g2s.push(it.z);
        g1s.push(G1Projective::from(g1_gen()) * w[3]);
        g2s.push(it.y);
        sum_g2gen -= G1Projective::from(it.y_hat) * w[3];
        if let Some((what, ubar)) = &it.acc {
            sum_g2gen -= G1Projective::from(*ubar) * w[4];
            sum_key += G1Projective::from(*what) * w[4];
        }
    }
    g1s.push(sum_g2gen);
    g2s.push(g2_gen());
    if let Some(av) = acc_value {
        g1s.push(sum_key);
        g2s.push(av.key);
    }
    let g1a = norm1(&g1s);
    if Bls12_381::multi_pairing(g1a, g2s).0.is_one() {
        Ok(())
    } else {
        Err(ProofError::Invalid)
    }
}
