//! `crate::languages` on wasm32: the languages the page's host serves, through
//! the host channel (`crate::language_host`).
//!
//! Real: `byte_array`, `capability`, `error`, `literal`, `mount_types`, `report`
//! (pure Rust, the native files by path).
//! Channel-backed: `LanguageController` (a registered language takes calls; an
//! unregistered one, or no host at all, answers `NotAvailable`/`NotFound` as
//! native does for a language that is not there), `Language` (the host-reported
//! capability set: `has()` for what the language advertised, the native absent
//! answer for the rest). Install-by-address and the system-language load live
//! in `crate::language_host::install` — `language_by_ref`, `install_language`
//! and `load_core_system_languages` delegate to it, and `get_agent_language`
//! answers the seed's `agentLanguage` pin. `literal` is a URL codec shared with
//! native: `expression_create` signs and encodes, `get_expression` decodes and
//! re-verifies the proof, as native does on every read. Still absent: the icon
//! eval (`get_language_icons` answers `None`s), the settings writes and
//! expression interactions (`expression_interact*` answer not-available — the
//! host's export table has no interaction dispatch).

#[path = "../../../languages/byte_array.rs"]
pub mod byte_array;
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

/// `crate::languages::language_runtime` on wasm32. No language isolate runs
/// here: `CallKind` is the scheduling kind of the host channel
/// (`crate::language_host`), re-exported under the native path.
pub mod language_runtime {
    pub(crate) use crate::language_host::CallKind;
}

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
    pub file_storage_language: Option<String>,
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

    /// `language_language_only` scopes the system load to the language
    /// language; the rest waits on the same records install-by-address
    /// fills (`language_host::install`).
    pub async fn load_core_system_languages(
        &self,
        language_language_only: bool,
    ) -> Result<(), LanguageError> {
        if language_language_only {
            // The flag's callers only need the language language: the
            // record for it alone.
            let seed = crate::web::boot::seed();
            match seed {
                Some(seed) => crate::language_host::install::wait_language_language(&seed)
                    .await
                    .map_err(|message| LanguageError::LoadError {
                        address: "language_language".to_string(),
                        message,
                    }),
                None => Ok(()),
            }
        } else {
            // Boot already kicked the system load; `generate`/`unlock` (this
            // call's callers) answer as soon as the agent is ready — a call
            // that needs one language waits on that language's own record
            // (`wait_language_ready`), never on the whole load. The load's
            // per-language failures surface as `boot-progress` events and at
            // the calls that need the failed language. The seed's known link
            // languages start once the agent this call just made exists:
            // `wait_system_languages` waits the load's record, then installs
            // them (`start_known_link_languages`).
            crate::rt::spawn(async {
                let _ = crate::language_host::install::wait_system_languages().await;
            });
            Ok(())
        }
    }

    /// Whether `language_address` is a language the host serves calls on:
    /// registered and not mid-install. The loader registers a bundle
    /// before `init` runs — an init-time emit must route — so an address
    /// whose install record is still `Running` answers `is_registered`
    /// while its init is pending; native's answer (the runtime enters
    /// `runtimes` only once init completed) is `false` for it.
    pub async fn is_language_loaded(&self, language_address: &str) -> bool {
        crate::language_host::is_registered(language_address)
            && !crate::language_host::install::install_running(language_address)
    }

    /// `language_by_ref` on native: installs the address under the
    /// trusted-author rules when the host does not serve it yet, and
    /// answers the language when it does.
    pub async fn language_by_ref(&self, address: &str) -> Result<Language, LanguageError> {
        crate::language_host::install::language_by_address(address)
            .await
            .map_err(|message| LanguageError::LoadError {
                address: address.to_string(),
                message,
            })?;
        Ok(Language::new(address.to_string()))
    }

    /// `install_language` on native: fetch the source through the language
    /// language, verify it hashes to the address, load it. Joins and the
    /// seed's pins come in this way.
    pub async fn install_language(language: Address) -> Result<(), AnyError> {
        crate::language_host::install::install_language(&language)
            .await
            .map_err(|e| anyhow::anyhow!(e))
    }

    /// `Some` for a loaded language — registered and not mid-install, as
    /// `is_language_loaded` answers it — `None` while its install still
    /// runs or when the host serves none under the address (native's
    /// answer for a language not loaded).
    pub async fn language_by_address(address: Address) -> Result<Option<Language>, AnyError> {
        if crate::language_host::is_registered(&address)
            && !crate::language_host::install::install_running(&address)
        {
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

    /// `system_addresses.agent_language` on native: the seed's agent
    /// language pin, once its install finishes — `agent.generate`'s publish
    /// task calls this, so it waits on the agent language's own record, not
    /// on the rest of the system load. The publish
    /// (`expression_create` on its address) then goes through the host
    /// channel, as any registered language's does.
    pub async fn get_agent_language(&self) -> Result<Language, LanguageError> {
        let address = crate::web::boot::seed()
            .and_then(|seed| seed.agent_language)
            .ok_or_else(|| LanguageError::NotFound {
                address: "agent_language".to_string(),
            })?;
        crate::language_host::install::wait_language_ready(&address)
            .await
            .map_err(|message| LanguageError::LoadError {
                address: address.clone(),
                message,
            })?;
        Ok(Language::new(address))
    }

    /// `agent_language_for` on native: the agent language for a call that
    /// only it may serve (an identity capability). Native's
    /// `language_for_capability` check is vacuous here — the address is the
    /// seed's `agentLanguage` pin itself — and `call_export`'s `has` check
    /// reads what the language actually advertised.
    pub async fn agent_language_for(
        &self,
        _cap: capability::Capability,
    ) -> Result<Language, LanguageError> {
        self.get_agent_language().await
    }

    /// `forget_agent_profile` on native: the agent-language profile cache
    /// drops `did`'s entry after a write. The web executor keeps no such
    /// cache: nothing to forget.
    pub async fn forget_agent_profile(&self, _did: &str) {}

    /// `expressionGet` on a registered language. `literal` decodes its expression part and
    /// re-verifies the proof, as native `get_expression` does on every read: `proof.valid` /
    /// `proof.invalid` come from the check, never from what the URL carried. An unregistered
    /// language gets native's answer for a language that is not loaded: `NotFound`
    /// ("Language not found"), not the runtime's unavailable.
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
        if !crate::language_host::is_registered(lang_address) {
            return Err(LanguageError::NotFound {
                address: lang_address.to_string(),
            });
        }
        let mut expression =
            crate::language_host::language::expression_get(lang_address, expression_address)
                .await?;
        // The stored flags the language kept are not the executor's verdict:
        // native recomputes them on every read (`verify_expression_proof`),
        // so does this — through the real resolver: the signer's log is
        // prepared into the key map, then `check_signed` judges it.
        if let Some(expr_json) = &mut expression {
            Self::verify_stored_proof(lang_address, expr_json).await;
        }
        Ok(expression)
    }

    /// `verify_expression_proof` for a language's stored expression, the same steps: the
    /// signer's log is prepared into the key map first (`resolver.prepare`), then a
    /// `did:key` author is judged through `check_signed` — a revoked signer's real
    /// signature reads invalid — and a `did:scid` author only through `verify_expression`
    /// on its `proof.record`, admitted on the agent language alone (`honours_record`).
    /// A malformed or unparseable envelope reads invalid. The flags are written only onto
    /// an object that carries `proof`, as on native.
    async fn verify_stored_proof(lang_address: &str, expr_json: &mut JsonValue) {
        // The identity module's running state is `STARTED` on this target —
        // `identity::service()` is native-only, so the resolver and cache come from the
        // `started_*` shares `identity.status` also reads.
        let resolver = crate::identity::started_resolver();
        // A `did:key` signer a log lists is checked from the key map, which admits it only
        // on a recently confirmed head: refresh it first, as a link's signers are before a
        // write. The hold keeps the signer pending until the check below has judged it.
        let _signer = match (&resolver, did_key_signer(expr_json)) {
            (Some(resolver), Some(signer)) => Some(resolver.prepare(&[signer]).await),
            _ => None,
        };
        // `honours_record`: a record counts on the agent language's answers alone — the
        // store refuses an agent record anchored before a revocation; anyone else could
        // wrap a fresh signature by a revoked key in a record naming an earlier anchor.
        let record_admitted = crate::web::boot::seed()
            .and_then(|seed| seed.agent_language)
            .as_deref()
            == Some(lang_address);
        let valid = match serde_json::from_value::<crate::types::Expression<JsonValue>>(
            expr_json.clone(),
        ) {
            Ok(mut expr) => {
                // Native signs over alphabetically sorted keys.
                expr.data = sort_json_value(&expr.data);
                let verdict = if expr.author.starts_with(ad4m_identity_core::DID_PREFIX) {
                    // Only the agent language's profile names a `did:scid` author, with
                    // the agent record it came in as `proof.record`.
                    let record = expr_json
                        .get("proof")
                        .and_then(|proof| proof.get("record"))
                        .filter(|record| record_admitted && !record.is_null());
                    match (crate::identity::started_cache(), record) {
                        (Some(cache), Some(record)) => {
                            crate::identity::verify_expression(
                                cache.as_ref(),
                                resolver.as_deref().map(|r| r.backend()),
                                &expr,
                                record,
                            )
                            .await
                        }
                        _ => Ok(false),
                    }
                } else {
                    crate::agent::signatures::verify(&expr)
                };
                verdict.unwrap_or(false)
            }
            Err(_) => false,
        };
        if let Some(proof) = expr_json.get_mut("proof").and_then(|p| p.as_object_mut()) {
            proof.insert("valid".to_string(), JsonValue::Bool(valid));
            proof.insert("invalid".to_string(), JsonValue::Bool(!valid));
        }
    }

    /// `expression_interactions` on native. The web host's export table has no
    /// `interactions`/`expressionInteract` dispatch, so a language loaded here
    /// cannot answer them: an error, not an empty list — an empty list would
    /// tell a caller the language holds no interaction where native would
    /// have asked it.
    pub async fn expression_interactions(
        &self,
        url: &str,
    ) -> Result<Vec<crate::types::InteractionMeta>, LanguageError> {
        Err(LanguageError::RuntimeError {
            address: url.to_string(),
            message: crate::web::stubs::NotAvailable("expression interactions").to_string(),
        })
    }

    /// `expression_interact` on native: unsupported for the same reason as
    /// `expression_interactions`.
    pub async fn expression_interact(
        &self,
        url: &str,
        _call: &crate::types::InteractionCall,
        _agent: &AgentContext,
    ) -> Result<Option<String>, LanguageError> {
        Err(LanguageError::RuntimeError {
            address: url.to_string(),
            message: crate::web::stubs::NotAvailable("expression interactions").to_string(),
        })
    }

    /// Sets `proof.valid` / `proof.invalid` of a decoded literal from a real check, as native
    /// `verify_expression_proof` does on every read. Whatever the URL carried in those fields is
    /// overwritten. The check is the verdict of `identity::check_signed` and it must be `Valid`
    /// (never `counts()`: the proof flag says the signature is admitted, which `cantCheck` is
    /// not), no own-write exception (the envelope came from the caller, not from this call).
    /// Here no key log exists, so a good signature from any author, a local key included, is
    /// `cantCheck`, so not valid. A value that is not a signed
    /// envelope, or a malformed one, reads invalid.
    fn verify_literal_proof(expression: &mut JsonValue) {
        let valid =
            match serde_json::from_value::<crate::types::Expression<JsonValue>>(expression.clone())
            {
                Ok(mut expr) => {
                    // Native signs over alphabetically sorted keys.
                    expr.data = sort_json_value(&expr.data);
                    // The call native makes: the non-own judgement, the same for any author. A
                    // supplied envelope was not signed by this call, so a local key earns no
                    // own-write exception; with no key log here a good signature is `cantCheck`.
                    // Valid only, never `counts()`: the proof flag admits a signature the
                    // executor verified, and a `cantCheck` verdict is not that.
                    matches!(
                        crate::identity::check_signed(&expr).verdict,
                        crate::identity::verdict::LinkVerdict::Valid
                    )
                }
                Err(_) => false,
            };
        if let Some(proof) = expression.get_mut("proof").and_then(|p| p.as_object_mut()) {
            proof.insert("valid".to_string(), JsonValue::Bool(valid));
            proof.insert("invalid".to_string(), JsonValue::Bool(!valid));
        }
    }

    /// `expressionCreate` on a registered language; `literal` signs and encodes without a
    /// language runtime, the same shared path native takes. An unregistered language gets
    /// native's answer for a language that is not loaded: `NotFound` ("Language not found"),
    /// not the runtime's unavailable.
    pub async fn expression_create(
        &self,
        lang_address: &str,
        content: JsonValue,
        agent_context: &AgentContext,
    ) -> Result<String, LanguageError> {
        if lang_address == "literal" {
            return literal::literal_create_signed_expression(content, agent_context);
        }
        if !crate::language_host::is_registered(lang_address) {
            return Err(LanguageError::NotFound {
                address: lang_address.to_string(),
            });
        }
        crate::language_host::language::expression_create(lang_address, content).await
    }

    /// `create_neighbourhood_with_context` on native: a signed `Neighbourhood`
    /// expression through the seed's neighbourhood language; its address.
    /// The language's own record is the wait — a create during boot blocks
    /// until the neighbourhood language is ready, not until every language is.
    pub async fn create_neighbourhood_with_context(
        neighbourhood: crate::types::Neighbourhood,
        context: &AgentContext,
    ) -> Result<Address, AnyError> {
        let language = crate::language_host::install::neighbourhood_language()
            .ok_or_else(|| anyhow::anyhow!("Neighbourhood language not loaded"))?;
        crate::language_host::install::wait_language_ready(&language)
            .await
            .map_err(|e| anyhow::anyhow!("Neighbourhood language not ready: {e}"))?;
        let content = serde_json::to_value(&neighbourhood)?;
        let result = Self::global_instance()
            .expression_create(&language, content, context)
            .await
            .map_err(|e| anyhow::anyhow!("Failed to create neighbourhood: {}", e))?;
        // `expressionCreate` answers the full `lang://expr` URL; the
        // neighbourhood's address is the part after it, as native strips it.
        let expr_addr = match result.find("://") {
            Some(idx) => result[idx + 3..].to_string(),
            None => result,
        };
        Ok(expr_addr)
    }

    /// `get_neighbourhood` on native: the expression the neighbourhood
    /// language serves under `address`, or `None`. Waits on the
    /// neighbourhood language's own record — a join during boot blocks on
    /// it alone.
    pub async fn get_neighbourhood(
        address: Address,
    ) -> Result<Option<crate::types::DecoratedNeighbourhoodExpression>, AnyError> {
        let language = crate::language_host::install::neighbourhood_language()
            .ok_or_else(|| anyhow::anyhow!("Neighbourhood language not loaded"))?;
        crate::language_host::install::wait_language_ready(&language)
            .await
            .map_err(|e| anyhow::anyhow!("Neighbourhood language not ready: {e}"))?;
        match Self::global_instance()
            .get_expression(&language, &address)
            .await
        {
            Ok(Some(expr_json)) => {
                let neighbourhood: Option<crate::types::DecoratedNeighbourhoodExpression> =
                    serde_json::from_value(expr_json)?;
                Ok(neighbourhood)
            }
            Ok(None) => Ok(None),
            Err(e) => Err(anyhow::anyhow!("Failed to get neighbourhood: {}", e)),
        }
    }

    /// `get_language_name` on native: the name the bundle's module declared
    /// or an install's meta overrode (`""` for a language without one).
    pub async fn get_language_name(&self, address: &str) -> String {
        crate::language_host::language_name(address).unwrap_or_default()
    }

    /// `set_language_name` on native.
    pub async fn set_language_name(&self, address: &str, name: &str) {
        crate::language_host::set_language_name(address, name);
    }

    /// `get_settings_public` on native: the seed's `languageSettings[address]`,
    /// `null` when the seed names none.
    pub async fn get_settings_public(&self, language_address: &str) -> JsonValue {
        crate::web::boot::language_settings(language_address).unwrap_or(JsonValue::Null)
    }

    /// `get_language_icons` on native. The web host has no script eval for
    /// the icon functions, and the flat-export table does not dispatch
    /// them: all three are `None`.
    pub async fn get_language_icons(
        &self,
        _address: &str,
    ) -> (Option<String>, Option<String>, Option<String>) {
        (None, None, None)
    }

    /// `get_language_expression` on native: the meta the language language
    /// serves for `address`. Waits on the language language's own record
    /// while its install is still running.
    pub async fn get_language_expression(
        &self,
        address: &str,
    ) -> Result<Option<JsonValue>, LanguageError> {
        if let Some(seed) = crate::web::boot::seed() {
            crate::language_host::install::wait_language_language(&seed)
                .await
                .map_err(|message| LanguageError::LoadError {
                    address: "language_language".to_string(),
                    message,
                })?;
        }
        let language_language =
            crate::language_host::install::language_language().ok_or_else(|| {
                LanguageError::LoadError {
                    address: address.to_string(),
                    message: "Language language not loaded".to_string(),
                }
            })?;
        self.get_expression(&language_language, address).await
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

/// The `(author, anchor)` a `did:key` author of `expr_json` is worth a key-index call for —
/// [`LanguageController::verify_stored_proof`]'s prepare, copied from native
/// `languages::did_key_signer`. `None`: not a `did:key`, or a signature that does not hold
/// (already `invalid`, whatever a log says — no lookup owed it).
fn did_key_signer(expr_json: &JsonValue) -> Option<(String, Option<u64>)> {
    let author = expr_json.get("author")?.as_str()?;
    if !author.starts_with("did:key:") {
        return None;
    }
    let mut expr: crate::types::Expression<JsonValue> =
        serde_json::from_value(expr_json.clone()).ok()?;
    // The same bytes the check verifies: the data in its canonical key order.
    expr.data = sort_json_value(&expr.data);
    if !crate::agent::signatures::signature_holds(&expr) {
        return None;
    }
    Some((expr.author, expr.proof.anchor))
}
