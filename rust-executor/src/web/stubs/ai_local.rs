//! `crate::ai_service::local` on wasm32: no local AI runtimes in the web executor (no child
//! processes, no model files). Declared by `#[path]` inside `ai_service/mod.rs` so the real
//! `ai_service` compiles: every `local::` item its other files name answers as native does
//! with no local AI installed.
//!
//! - `is_managed_endpoint_name`: no managed endpoints exist on wasm32 (only `local::install`
//!   creates them) — always `false`.
//! - `onnx_runtime::ready`: no ONNX Runtime. The wasm `SpeechGate` is a unit that passes
//!   every utterance (as native's does where the runtime is absent) and never calls it; it
//!   is declared for signature parity only.
//! - `managed_health`: unreachable in practice (`endpoint.managed` is never set); answers an
//!   unreachable health rather than panic.
//! - `LocalAiRefused`, `ProgressEvent`, `hardware::Backend`: the wire types ring 2 names —
//!   `ai.local*` methods are not registered (`api/unsupported_wasm.rs` answers them 501).

use serde::{Deserialize, Serialize};
use ts_rs::TS;

use crate::types::{Endpoint, EndpointHealth, EndpointState};

/// Same shape and meaning as native `local::LocalAiRefused`: the answer `default_model`
/// gives for a type with no model — callers downcast it.
#[derive(Debug)]
pub struct LocalAiRefused(pub String);

impl std::fmt::Display for LocalAiRefused {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl std::error::Error for LocalAiRefused {}

/// No local AI on wasm32, so no endpoint is local AI's.
pub(crate) fn is_managed_endpoint_name(_name: &str) -> bool {
    false
}

/// The health of a managed endpoint. No endpoint is managed on wasm32 (nothing installs a
/// runtime), so this reports it unreachable; `endpoints::probe_health` stores it as such.
pub async fn managed_health(_endpoint: &Endpoint) -> EndpointHealth {
    EndpointHealth {
        state: EndpointState::Unreachable,
        checked_at: Some(chrono::Utc::now().timestamp_millis()),
        detail: Some("managed endpoints are not available in the web executor".into()),
        served_models: Vec::new(),
    }
}

/// Same shape as native `local::ProgressEvent` (the `ai-local-progress` payload).
#[derive(Serialize, Deserialize, Debug, Clone, PartialEq, TS)]
#[serde(rename_all = "camelCase")]
#[ts(rename = "LocalAiProgress")]
pub struct ProgressEvent {
    pub phase: String,
    pub item: Option<String>,
    #[ts(type = "number")]
    pub item_done_bytes: u64,
    #[ts(type = "number")]
    pub item_total_bytes: u64,
    #[ts(type = "number")]
    pub done_bytes: u64,
    #[ts(type = "number")]
    pub total_bytes: u64,
    pub detail: Option<String>,
}

pub mod onnx_runtime {
    /// Whether the speech gate's ONNX Runtime is loaded. Never, on wasm32: `SpeechGate`
    /// treats this as "no runtime", passes every utterance, and warns at open — the same
    /// answer as a native executor before a local AI install put it in the store.
    #[allow(dead_code)]
    pub(crate) fn ready() -> bool {
        false
    }
}

pub mod hardware {
    use serde::{Deserialize, Serialize};
    use ts_rs::TS;

    /// Same variants as native `local::hardware::Backend` (a config key names one).
    #[derive(
        Serialize, Deserialize, Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, TS,
    )]
    #[serde(rename_all = "lowercase")]
    #[ts(rename = "LocalAiBackend")]
    pub enum Backend {
        Cpu,
        Metal,
        Vulkan,
        Cuda,
        Rocm,
    }
}
