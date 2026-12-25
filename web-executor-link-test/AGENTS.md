# web-executor-link-test/ — agent guide

A cdylib that proves the web executor (ad4m-executor for wasm32) links. Built by
`scripts/web-executor/check.sh`: `cargo build --release -p web-executor-link-test --target
wasm32-unknown-unknown`, which also gives the Wasm size.

- `src/lib.rs`: one export, `ad4m_web_link_probe`, that opens an in-memory `Ad4mDb` and
  `SparqlStore` and builds the RPC handler map. It exists so the linker keeps ring 2; an
  export that reaches less proves less.
- `tests/`: wasm-bindgen tests of the executor as a whole crate, under Node (`check.sh`
  runs them): SQLite and Oxigraph open in memory, the handler map serves only `agent.*` and
  `perspective.*`, Prolog reads answer empty matches, removing a perspective pool
  succeeds, `rt::fs` keeps files in memory, `rt::JoinSet` reaps and aborts its tasks, the
  timers (`rt::time`) keep firing after many cancelled sleeps, links get the verdict their
  signature earns (`verdict.rs`, through `boot` and `dispatch`), the scope index opens off
  (`scope_index.rs`), and the endpoint scan probes
  `localhost` and `127.0.0.1` — never `[::1]` — reporting a dead port refused and a listening
  one answered (`endpoint_scan.rs`). The executor's own `--lib` tests do
  not build for wasm32 (its ring-2 test modules use native-only helpers), so tests that need
  the real crate on wasm32 go here.
- Node under the test runner gets `NODE_ARGS` from `.cargo/config.toml`, which keeps V8's
  compilers on the main thread: the runner ends Node with `process.exit()`, which in Node 24
  can deadlock against a background compile after every test passed
  (<https://github.com/nodejs/node/issues/64274>). `tests/node_flags.rs` pins the flags. A
  `NODE_ARGS` of your own replaces them. This covers every wasm-bindgen test crate of the
  workspace.
- `wasm-bindgen-test-runner` must be the `wasm-bindgen` version in `Cargo.lock`; a
  mismatch fails the wasm file on a schema-version error before any test runs. CI installs
  the locked one into `target/wasm-tools` (`cargo install wasm-bindgen-cli --version
  <locked> --locked --root target/wasm-tools`); put that `bin/` on `PATH` or set
  `CARGO_TARGET_WASM32_UNKNOWN_UNKNOWN_RUNNER` to the binary.
- Native: `#![cfg(target_arch = "wasm32")]` and a wasm32-only dependency, so it is an empty
  lib with no dependencies and changes no native build.
- Not the web executor's entry crate (that is S9's `web-executor/`), and never published.
