//! Code that exists only in the web executor (wasm32). Declared in `lib_wasm.rs` only.

pub mod ai;
pub mod boot;
pub mod db;
pub mod fs;
pub mod rt;
pub mod scryer_types;
pub mod session;
pub mod status;
pub mod time;
// `prolog_service/` is `crate::prolog_service`, declared by path in `lib_wasm.rs`.
pub mod stubs;
