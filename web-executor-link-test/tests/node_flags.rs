//! The Node that runs the wasm tests. `wasm-bindgen-test-runner` ends it with `process.exit()`,
//! which in Node 24 deadlocks while a background compile job waits for a garbage collection
//! that only the exiting thread can run (<https://github.com/nodejs/node/issues/64274>): the
//! tests pass and the process never ends. `NODE_ARGS` in `.cargo/config.toml` keeps those
//! compilers on the main thread. Drop both once every Node that runs these tests has the fix.
#![cfg(target_arch = "wasm32")]

use wasm_bindgen::prelude::wasm_bindgen;
use wasm_bindgen_test::wasm_bindgen_test;

#[wasm_bindgen(inline_js = "export function exec_argv() { return process.execArgv.join(' '); }")]
extern "C" {
    fn exec_argv() -> String;
}

#[wasm_bindgen_test]
fn the_test_node_compiles_on_the_main_thread() {
    let args = exec_argv();
    for flag in ["--no-concurrent-sparkplug", "--no-concurrent-recompilation"] {
        assert!(
            args.split(' ').any(|arg| arg == flag),
            "node runs without {flag}, so it can hang on exit; its arguments: {args}"
        );
    }
}
