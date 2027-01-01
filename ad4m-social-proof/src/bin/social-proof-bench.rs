//! Runs the benchmark suite and prints one JSON object per line. The phone run uses the
//! aarch64-linux-android build of this binary:
//! `social-proof-bench [n_vrcs] [iters] [k...]` (defaults: 1000, 5, 3 10 30).

use std::time::Instant;

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let n: usize = args.first().and_then(|a| a.parse().ok()).unwrap_or(1000);
    let iters: u32 = args.get(1).and_then(|a| a.parse().ok()).unwrap_or(5);
    let ks: Vec<u32> = if args.len() > 2 {
        args[2..].iter().filter_map(|a| a.parse().ok()).collect()
    } else {
        vec![3, 10, 30]
    };
    let start = Instant::now();
    let now = move || start.elapsed().as_secs_f64() * 1000.0;
    for row in ad4m_social_proof::bench::run_suite(n, &ks, iters, &now) {
        println!("{}", row.json());
    }
}
