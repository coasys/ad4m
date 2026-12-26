//! wasm-bindgen export that runs the benchmark suite in Node or a browser, the pattern of
//! `ad4m-identity-core/src/wasm.rs`:
//!
//! ```ts
//! runSuiteJson(nVrcs: number, iters: number, ks: Uint32Array): string; // one JSON row per line
//! ```
//!
//! The clock is `performance.now()`, which Node and every browser have.

use wasm_bindgen::prelude::*;
use wasm_bindgen::JsCast;

fn now() -> f64 {
    let global = js_sys::global();
    let perf = js_sys::Reflect::get(&global, &JsValue::from_str("performance"))
        .expect("the global has `performance`");
    let f: js_sys::Function = js_sys::Reflect::get(&perf, &JsValue::from_str("now"))
        .expect("performance has `now`")
        .dyn_into()
        .expect("`now` is a function");
    f.call0(&perf)
        .expect("performance.now() does not throw")
        .as_f64()
        .expect("performance.now() returns a number")
}

#[wasm_bindgen(js_name = runSuiteJson)]
pub fn run_suite_json(n_vrcs: u32, iters: u32, ks: Vec<u32>) -> String {
    crate::bench::run_suite(n_vrcs as usize, &ks, iters, &now)
        .iter()
        .map(|r| r.json())
        .collect::<Vec<_>>()
        .join("\n")
}
