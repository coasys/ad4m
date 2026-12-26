//! The benchmark suite behind the `social-proof-bench` binary (desktop, phone), the wasm export
//! and the criterion bench. One function, so every platform runs the same cases. The caller gives
//! the clock (milliseconds, any origin), because `std::time::Instant` does not work in wasm.

use crate::fixture::World;
use crate::{prove, verify};

/// One measured case. `mean_ms` and `min_ms` are over `iters` runs.
#[derive(Clone, Debug)]
pub struct Row {
    pub case: String,
    pub k: u32,
    pub iters: u32,
    pub mean_ms: f64,
    pub min_ms: f64,
    /// Proof size in bytes, or 0 when the case has none.
    pub bytes: usize,
}

impl Row {
    pub fn json(&self) -> String {
        format!(
            "{{\"case\":\"{}\",\"k\":{},\"iters\":{},\"mean_ms\":{:.3},\"min_ms\":{:.3},\"bytes\":{}}}",
            self.case, self.k, self.iters, self.mean_ms, self.min_ms, self.bytes
        )
    }
}

fn time<T>(iters: u32, now: &dyn Fn() -> f64, mut f: impl FnMut() -> T) -> (f64, f64, T) {
    let mut last = None;
    let mut total = 0.0;
    let mut min = f64::MAX;
    for _ in 0..iters {
        let t0 = now();
        let out = f();
        let dt = now() - t0;
        total += dt;
        if dt < min {
            min = dt;
        }
        last = Some(out);
    }
    (total / iters as f64, min, last.expect("iters is not zero"))
}

/// Run the suite: `n_vrcs` VRCs in the holder's set, proofs for each `k` in `ks`, each case
/// `iters` times.
pub fn run_suite(n_vrcs: usize, ks: &[u32], iters: u32, now: &dyn Fn() -> f64) -> Vec<Row> {
    let mut rows = Vec::new();
    let mut push = |case: &str, k: u32, iters: u32, mean: f64, min: f64, bytes: usize| {
        rows.push(Row {
            case: case.to_string(),
            k,
            iters,
            mean_ms: mean,
            min_ms: min,
            bytes,
        });
    };

    let t0 = now();
    let mut w = World::build(n_vrcs, 42);
    push("setup_world", 0, 1, now() - t0, now() - t0, 0);

    for &k in ks {
        let s = w.statement(k, "bench-nonce");
        let (mean, min, p) = time(iters, now, || {
            prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).expect("prove")
        });
        push("accumulator/prove", k, iters, mean, min, p.bytes.len());
        let (mean, min, ()) = time(iters, now, || {
            verify(&p, &s, &w.holders).expect("verify");
        });
        push("accumulator/verify", k, iters, mean, min, p.bytes.len());
    }

    // The fallback: expiry and renewal. Renewal re-signs every VRC.
    let (mean, min, ()) = time(1, now, || w.renew_all(7));
    push("expiry/renew_all_vrcs", 0, 1, mean, min, 0);
    push(
        "expiry/renew_one_vrc",
        0,
        1,
        mean / n_vrcs as f64,
        min / n_vrcs as f64,
        0,
    );
    for &k in ks {
        let s = w.statement_epoch(k, 7, "bench-nonce");
        let (mean, min, p) = time(iters, now, || {
            prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).expect("prove")
        });
        push("expiry/prove", k, iters, mean, min, p.bytes.len());
        let (mean, min, ()) = time(iters, now, || {
            verify(&p, &s, &w.holders).expect("verify");
        });
        push("expiry/verify", k, iters, mean, min, p.bytes.len());
    }

    // The accumulator update when a VRC ends: the manager's step, then every holder witness.
    let mut remove_total = 0.0;
    let mut remove_min = f64::MAX;
    let mut apply_total = 0.0;
    let mut apply_min = f64::MAX;
    let mut witnesses = w.witnesses.clone();
    for i in 0..iters as usize {
        let id = w.vrcs[i].edge.id;
        let t0 = now();
        let change = w.manager.remove(&id);
        let dt = now() - t0;
        remove_total += dt;
        remove_min = remove_min.min(dt);
        let t0 = now();
        witnesses.apply(&change);
        let dt = now() - t0;
        apply_total += dt;
        apply_min = apply_min.min(dt);
    }
    let n_after = witnesses.by_id.len().max(1);
    push(
        "accumulator/manager_remove_one",
        0,
        iters,
        remove_total / iters as f64,
        remove_min,
        0,
    );
    push(
        "accumulator/holder_update_all_witnesses_one_removal",
        n_vrcs as u32,
        iters,
        apply_total / iters as f64,
        apply_min,
        0,
    );
    push(
        "accumulator/holder_update_one_witness",
        0,
        iters,
        apply_total / iters as f64 / n_after as f64,
        apply_min / n_after as f64,
        0,
    );
    rows
}
