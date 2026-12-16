// Crate root of the web executor (wasm32): ring 2 real, the modules outside it stubbed.
// Included by src/lib.rs, so no inner doc comment (`//!`) is possible here.

#[macro_use]
extern crate lazy_static;

// ---- ring 2: the executor's own modules, unchanged ----
pub mod agent;
// The wasm api tree keeps every item ring 2 names, including the event-stream
// machinery only the native axum socket drives.
#[allow(dead_code)]
#[path = "api/mod_wasm.rs"]
pub mod api;
pub mod billing;
pub mod call_diag;
pub mod config;
pub mod config_file;
pub mod content_hash;
pub mod db;
pub mod db_backend;
// Event constructors and the audience routing that only native services use.
#[allow(dead_code)]
mod events;
mod globals;
pub mod helpers;
pub mod log_files;
pub mod log_filter;
pub mod logging;
pub mod metrics;
pub mod neighbourhoods;
// The flow engine and the instance machinery it reaches run on native services
// that are stubbed here, so they compile but nothing calls in.
#[allow(dead_code)]
pub mod perspectives;
pub mod presence;
// Public on wasm32 so web-executor-link-test can call the stub. Native keeps this private.
#[path = "web/prolog_service/mod.rs"]
pub mod prolog_service;
mod pubsub;
pub mod rt;
pub mod secret;
pub mod types;
pub mod user_management;
pub mod utils;
pub mod wallet;
pub use config::Ad4mConfig;
pub use secret::Secret;

pub mod web;

// ---- outside ring 2: hand-written stubs (src/web/stubs/), only the items ring 2 names ----
// The real `ai_service` compiles: its `local` (child processes) and `harness` (tool-calling
// loop) modules are stubbed inside `ai_service/mod.rs` (`web/stubs/ai_local.rs`,
// `web/stubs/ai_harness.rs`); the providers talk to model servers over `fetch`.
pub mod ai_service;
#[path = "web/stubs/ai_sessions.rs"]
pub mod ai_sessions;
#[path = "web/stubs/config_rpc.rs"]
pub mod config_rpc;
#[path = "web/stubs/email_service.rs"]
pub mod email_service;
#[path = "entanglement_service/mod.rs"]
pub mod entanglement_service;
#[path = "web/stubs/holochain_service.rs"]
pub mod holochain_service;
// The real module: the link path (resolver, cache, backend) runs here; `identity/mod.rs`
// keeps the rest behind `wasm32` gates (`web/stubs/identity_wasm.rs`).
pub mod identity;
#[path = "web/stubs/languages/mod.rs"]
pub mod languages;
// The language host channel (S13): typed language/export/args calls the page's
// language host answers. `crate::languages` dispatches through it.
#[path = "web/languages/mod.rs"]
pub mod language_host;
#[path = "web/stubs/mcp.rs"]
pub mod mcp;
#[path = "web/stubs/runtime_service.rs"]
pub mod runtime_service;
#[path = "web/stubs/sfu.rs"]
pub mod sfu;

// Ring 2 names scryer-prolog's answer types by their crate path (`use scryer_prolog::Term;` in
// perspectives/utils.rs). scryer-prolog does not build for wasm32: this crate takes the name,
// and its root re-exports the stand-ins from web/scryer_types.rs.
extern crate self as scryer_prolog;
pub use web::scryer_types::{LeafAnswer, Term};
