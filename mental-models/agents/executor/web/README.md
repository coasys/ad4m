# Web executor

The **web executor** is the wasm32 build of the executor crate (`ad4m-executor`, lib `rust_executor`). On that target [lib.rs](../../../../rust-executor/src/lib.rs) includes [lib_wasm.rs](../../../../rust-executor/src/lib_wasm.rs). On every other target it includes [lib_native.rs](../../../../rust-executor/src/lib_native.rs). The wasm crate root declares `rt` and `web`, and it re-exports `Term` and `LeafAnswer` as `scryer_prolog`.

**Why:** Deno, Holochain, RocksDB and the other native-only crates do not build for wasm32. A second crate root keeps them off this build. Call sites that spawn tasks or read clocks use the [executor runtime](../runtime.md), so the same names compile on both targets.

**Parent:** [Executor](../README.md)

<details><summary>How it works</summary>

1. [rust-executor/Cargo.toml](../../../../rust-executor/Cargo.toml) splits dependencies by target. The wasm32 table has no `deno_core`, Holochain, the SFU, scryer-prolog or RocksDB. Oxigraph uses the `js` feature. Randomness comes from the JS host (`getrandom` with a JS feature).
2. [build.rs](../../../../rust-executor/build.rs) returns at once on wasm32. It embeds no Deno snapshot, no dapp and no Holochain DNA.
3. `lib_wasm.rs` declares `rt` and `web`. `web/rt.rs` runs tasks on the JS event loop. `web/time.rs` reads the clocks and runs the timers. The [executor runtime](../runtime.md) re-exports both on wasm32. The crate takes the name `scryer_prolog` and re-exports `Term` and `LeafAnswer` from `web/scryer_types.rs`. scryer-prolog does not build for wasm32, and no engine builds these values.
4. Shared modules mark native-only items with `cfg(not(target_arch = "wasm32"))`. On wasm32, `SparqlStore::new(Some(path))` returns an error and `new(None)` opens an in-memory store. Flush and backup of the store are native-only. `SharedDb` and `SharedWallet` are native-only. `find_port` is native-only. jemalloc stats are zeros. `perspectives::interpretation` and `perspectives::agent_session` are native-only. Shared modules import `anyhow` directly. The wasm target does not depend on `deno_core`.
5. `web/prolog_service` is a `PrologService` with the native signatures. `PROLOG_MODE` is `Disabled`. Every query returns the error `Prolog is not available in the web executor`. `lib_wasm.rs` does not declare the module. [check-prolog-stub.py](../../../../scripts/web-executor/check-prolog-stub.py) checks that every `prolog_service::` path and every `scryer_prolog::` path the shared source uses is in these files.
6. Tests of `web/` use `wasm-bindgen-test` and run under Node (`wasm-bindgen-test-runner`, target `wasm32-unknown-unknown`).

</details>

<details><summary>Where in the code</summary>

- [rust-executor/src/lib.rs](../../../../rust-executor/src/lib.rs): the `include!` of the two crate roots.
- [rust-executor/src/lib_wasm.rs](../../../../rust-executor/src/lib_wasm.rs): the wasm32 crate root.
- [rust-executor/src/web/](../../../../rust-executor/src/web): `rt.rs`, `time.rs`, `scryer_types.rs`, `prolog_service/`. Its [AGENTS.md](../../../../rust-executor/src/web/AGENTS.md) lists the files.
- [rust-executor/Cargo.toml](../../../../rust-executor/Cargo.toml): the native and wasm32 dependency tables.
- [scripts/web-executor/census.py](../../../../scripts/web-executor/census.py): counts direct uses of `tokio::spawn`, std clocks and threads in the executor source. A call through `crate::rt` is not counted.

</details>
