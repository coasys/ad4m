//! Criterion benchmarks of candidate (a): proof time, verify time and the accumulator update, with
//! 1000 VRCs in the holder's set and k = 3, 10, 30.

use ad4m_social_proof::fixture::World;
use ad4m_social_proof::{prove, verify};
use criterion::{criterion_group, criterion_main, BatchSize, Criterion};

fn bench(c: &mut Criterion) {
    let mut w = World::build(1000, 42);
    for k in [3u32, 10, 30] {
        let s = w.statement(k, "bench-nonce");
        let mut g = c.benchmark_group(format!("accumulator/k{k}"));
        g.sample_size(10);
        g.bench_function("prove", |b| {
            b.iter(|| prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap())
        });
        let p = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
        g.bench_function("verify", |b| b.iter(|| verify(&p, &s, &w.holders).unwrap()));
        g.finish();
    }
    w.renew_all(7);
    for k in [3u32, 10, 30] {
        let s = w.statement_epoch(k, 7, "bench-nonce");
        let mut g = c.benchmark_group(format!("expiry/k{k}"));
        g.sample_size(10);
        g.bench_function("prove", |b| {
            b.iter(|| prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap())
        });
        let p = prove(&w.vrcs, &w.witnesses, &s, &w.holder, &mut w.rng).unwrap();
        g.bench_function("verify", |b| b.iter(|| verify(&p, &s, &w.holders).unwrap()));
        g.finish();
    }
    let mut g = c.benchmark_group("accumulator/update");
    g.sample_size(10);
    let id = w.vrcs[0].edge.id;
    g.bench_function("manager_remove_one", |b| {
        b.iter_batched(
            || w.manager.clone(),
            |mut m| m.remove(&id),
            BatchSize::SmallInput,
        )
    });
    let mut m2 = w.manager.clone();
    let change = m2.remove(&id);
    g.bench_function("holder_update_1000_witnesses", |b| {
        b.iter_batched(
            || w.witnesses.clone(),
            |mut ws| ws.apply(&change),
            BatchSize::LargeInput,
        )
    });
    g.finish();
}

criterion_group!(benches, bench);
criterion_main!(benches);
