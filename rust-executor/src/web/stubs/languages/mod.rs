//! `crate::languages` on wasm32: the languages the page's host serves, through
//! the host channel (`crate::language_host`).
//!
//! Real: `capability`, `error`, `literal` (pure Rust, the native files by path).
//! Channel-backed: `LanguageController` (a registered language takes calls; an
//! unregistered one, or no host at all, answers `NotAvailable`/`NotFound` as
//! native does for a language that is not there), `Language` (the host-reported
//! capability set: `has()` for what the language advertised, the native absent
//! answer for the rest). Still absent: install-by-address, the system languages.

#[path = "../../../languages/byte_array.rs"]
pub mod byte_array;
#[path = "../../../languages/capability.rs"]
pub mod capability;
#[path = "../../../languages/error.rs"]
pub mod error;
pub mod language;
#[path = "../../../languages/literal.rs"]
pub mod literal;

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

/// `LanguageController` over the host channel: registered languages take calls,
/// everything else keeps the "not available" answers. The host itself is in
/// `crate::language_host`; this holds no JS value.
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

    /// Whether `language_address` is a language the host registered.
    pub async fn is_language_loaded(&self, language_address: &str) -> bool {
        crate::language_host::is_registered(language_address)
    }

    /// A registered language, `NotFound` when the host serves none under the
    /// address, `NotAvailable` when there is no host at all.
    pub async fn language_by_ref(&self, address: &str) -> Result<Language, LanguageError> {
        if crate::language_host::is_registered(address) {
            Ok(Language::new(address.to_string()))
        } else if crate::language_host::host_registered() {
            Err(LanguageError::NotFound {
                address: address.to_string(),
            })
        } else {
            Err(unavailable(address))
        }
    }

    /// Install-by-address stays unavailable in this slice: the host registers
    /// languages, nothing downloads them.
    pub async fn install_language(language: Address) -> Result<(), AnyError> {
        Err(unavailable(&language).into())
    }

    /// `Some` for a registered language, `None` when the host serves none
    /// under the address (native's answer for a language not loaded).
    pub async fn language_by_address(address: Address) -> Result<Option<Language>, AnyError> {
        if crate::language_host::is_registered(&address) {
            return Ok(Some(Language::new(address)));
        }
        if crate::language_host::host_registered() {
            return Ok(None);
        }
        Err(unavailable(&address).into())
    }

    /// The parser of native `LanguageController::parse_expr_url`
    /// (src/languages/mod.rs), unchanged: it is pure.
    pub fn parse_expr_url(url: &str) -> Result<(String, String), LanguageError> {
        if let Some(rest) = url.strip_prefix("literal://") {
            return Ok(("literal".to_string(), rest.to_string()));
        }
        if let Some(rest) = url.strip_prefix("literal:") {
            return Ok(("literal".to_string(), rest.to_string()));
        }

        // DID URLs: "did:key:z6Mk..." -> language alias "did", expression address is the full DID
        if url.starts_with("did:") {
            return Ok(("did".to_string(), url.to_string()));
        }

        match url.find("://") {
            Some(idx) => {
                let scheme = &url[..idx];
                let path = &url[idx + 3..];
                Ok((scheme.to_string(), path.to_string()))
            }
            None => Err(LanguageError::InvalidBundle {
                message: format!("Invalid expression URL (missing ://): {}", url),
            }),
        }
    }

    pub async fn get_agent_language(&self) -> Result<Language, LanguageError> {
        Err(unavailable("agent language"))
    }

    /// `expressionGet` on a registered language; `literal:` expressions decode
    /// in place, as native does. An unregistered language stays unavailable.
    pub async fn get_expression(
        &self,
        lang_address: &str,
        expression_address: &str,
    ) -> Result<Option<JsonValue>, LanguageError> {
        if lang_address == "literal" {
            return literal::literal_decode(expression_address).map(Some);
        }
        if !crate::language_host::is_registered(lang_address) {
            return Err(unavailable(lang_address));
        }
        crate::language_host::language::expression_get(lang_address, expression_address).await
    }

    /// `expressionCreate` on a registered language; an unregistered language
    /// stays unavailable. `_agent_context` is the caller's context on native;
    /// the typed request does not carry it yet in this slice.
    pub async fn expression_create(
        &self,
        lang_address: &str,
        content: JsonValue,
        _agent_context: &AgentContext,
    ) -> Result<String, LanguageError> {
        if !crate::language_host::is_registered(lang_address) {
            return Err(unavailable(lang_address));
        }
        crate::language_host::language::expression_create(lang_address, content).await
    }
}
