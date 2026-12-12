//! `crate::languages` on wasm32: no language runtime (Deno) in the web executor.
//!
//! Real: `capability`, `error`, `literal`, `mount_types`, `report` (pure Rust, the native files by path).
//! Stubbed: `LanguageController` (every call is a [`LanguageError`] naming the web
//! executor — except `literal`, a URL codec the stub shares with native:
//! `expression_create` signs and encodes, `get_expression` decodes and re-verifies
//! the proof, as native does on every read), `Language`
//! (an empty capability set, so every call answers as native does for a
//! language without that capability).

#[path = "../../../languages/capability.rs"]
pub mod capability;
#[path = "../../../languages/error.rs"]
pub mod error;
pub mod language;
#[path = "../../../languages/literal.rs"]
pub mod literal;
#[path = "../../../languages/mount_types.rs"]
pub mod mount_types;
#[path = "../../../languages/report.rs"]
pub mod report;

/// `crate::languages::language_runtime_handle` on wasm32. No language runs here, so there is
/// no per-language queue: a host task is spawned on the tab's executor.
pub mod language_runtime_handle {
    use std::future::Future;

    /// Spawns `task` on the tab's executor (`crate::rt::spawn`).
    pub(crate) fn spawn_host_task(task: impl Future<Output = ()> + 'static) {
        crate::rt::spawn(task);
    }
}

use crate::agent::AgentContext;
use crate::types::InteractionCall;
use anyhow::Error as AnyError;
use error::LanguageError;
use language::Language;
use serde_json::Value as JsonValue;

type Address = String;

const WHAT: &str = "the language runtime";

fn unavailable(address: &str) -> LanguageError {
    LanguageError::RuntimeError {
        address: address.to_string(),
        message: crate::web::stubs::NotAvailable(WHAT).to_string(),
    }
}

/// The addresses of the system languages. None is loaded in the web executor.
#[derive(Clone, Debug, Default)]
pub struct SystemLanguageAddresses {
    pub language_language: Option<String>,
    pub agent_language: Option<String>,
    pub neighbourhood_language: Option<String>,
    pub perspective_language: Option<String>,
}

/// `LanguageController` without runtimes: it loads nothing and every call is an error.
#[derive(Clone, Default)]
pub struct LanguageController;

impl LanguageController {
    /// No language runtime runs, so there are no call counters (`GET /metrics`).
    pub async fn call_stats(&self) -> Vec<crate::metrics::LanguageRow> {
        Vec::new()
    }

    pub fn global_instance() -> LanguageController {
        LanguageController
    }

    /// `Ok(())`: there are no system languages to load in the web executor, so loading all of
    /// them succeeds at once. The one stub that answers `Ok` instead of an error: `agent.generate`
    /// and `agent.unlock` load them after the keys are made, and an error here would put a
    /// standing `agent.error` on every web agent. A language that is asked for later still
    /// answers "not available" (`language_by_address`, `install_language`, ...).
    pub async fn load_core_system_languages(
        &self,
        _language_language_only: bool,
    ) -> Result<(), LanguageError> {
        Ok(())
    }

    /// No language is ever loaded.
    pub async fn is_language_loaded(&self, _language_address: &str) -> bool {
        false
    }

    pub async fn language_by_ref(&self, address: &str) -> Result<Language, LanguageError> {
        Err(unavailable(address))
    }

    pub async fn install_language(language: Address) -> Result<(), AnyError> {
        Err(unavailable(&language).into())
    }

    pub async fn language_by_address(address: Address) -> Result<Option<Language>, AnyError> {
        Err(unavailable(&address).into())
    }

    /// No language runs, so no expression answers an interaction.
    pub async fn expression_interact(
        &self,
        url: &str,
        _interaction: &crate::types::InteractionCall,
        _agent: &AgentContext,
    ) -> Result<Option<String>, LanguageError> {
        Err(unavailable(url))
    }

    pub fn parse_expr_url(url: &str) -> Result<(String, String), LanguageError> {
        Err(unavailable(url))
    }

    pub async fn get_agent_language(&self) -> Result<Language, LanguageError> {
        Err(unavailable("agent language"))
    }

    /// `literal` decodes its expression part and then re-verifies the proof, as
    /// native `get_expression` does on every read: `proof.valid` / `proof.invalid`
    /// come from the check, never from what the URL carried. Every other language
    /// is refused.
    pub async fn get_expression(
        &self,
        lang_address: &str,
        expression_address: &str,
    ) -> Result<Option<JsonValue>, LanguageError> {
        if lang_address == "literal" {
            let mut expression = literal::literal_decode(expression_address)?;
            Self::verify_literal_proof(&mut expression);
            return Ok(Some(expression));
        }
        Err(unavailable(lang_address))
    }

    /// Sets `proof.valid` / `proof.invalid` of a decoded literal from a real check, as native
    /// `verify_expression_proof` does on every read. Whatever the URL carried in those fields is
    /// overwritten. The check is `identity::check_signed_own`, the stubs' one real-work path:
    /// a good signature counts for an author that is one of this executor's agents; any other
    /// signer is `cantCheck` (no key log here), so not valid. A value that is not a signed
    /// envelope, or a malformed one, reads invalid.
    fn verify_literal_proof(expression: &mut JsonValue) {
        let valid =
            match serde_json::from_value::<crate::types::Expression<JsonValue>>(expression.clone())
            {
                Ok(mut expr) => {
                    // Native signs over alphabetically sorted keys.
                    expr.data = sort_json_value(&expr.data);
                    hex::decode(&expr.proof.signature).is_ok()
                        && crate::identity::check_signed_own(&expr, None, None)
                            .verdict
                            .counts()
                }
                Err(_) => false,
            };
        if let Some(proof) = expression.get_mut("proof").and_then(|p| p.as_object_mut()) {
            proof.insert("valid".to_string(), JsonValue::Bool(valid));
            proof.insert("invalid".to_string(), JsonValue::Bool(!valid));
        }
    }

    /// A language interaction (an `interact` command's call): no language runtime
    /// runs here.
    pub async fn expression_interact(
        &self,
        url: &str,
        _call: &InteractionCall,
        _agent: &AgentContext,
    ) -> Result<Option<String>, LanguageError> {
        Err(unavailable(url))
    }

    /// `literal` signs and encodes without a language runtime — the same shared
    /// path native takes, so a `resolveLanguage:"literal"` property stores its
    /// signed envelope. Every other language is refused.
    pub async fn expression_create(
        &self,
        lang_address: &str,
        content: JsonValue,
        agent_context: &AgentContext,
    ) -> Result<String, LanguageError> {
        if lang_address == "literal" {
            return literal::literal_create_signed_expression(content, agent_context);
        }
        Err(unavailable(lang_address))
    }
}

/// Keys in alphabetical order, at every depth: the order native signs over (`js_core` is not
/// built on wasm32, so this is the same few lines).
fn sort_json_value(value: &JsonValue) -> JsonValue {
    match value {
        JsonValue::Object(obj) => JsonValue::Object(serde_json::Map::from_iter(
            obj.iter()
                .map(|(k, v)| (k.clone(), sort_json_value(v)))
                .collect::<std::collections::BTreeMap<_, _>>(),
        )),
        JsonValue::Array(arr) => JsonValue::Array(arr.iter().map(sort_json_value).collect()),
        _ => value.clone(),
    }
}
