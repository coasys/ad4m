//! The web executor's start, [`boot`], and its one-frame way in for tests, [`dispatch`]. The
//! connections a page opens (the RPC socket's loop, events per connection) are `web::session`.
//!
//! `boot` does, in memory, the part of native `run()` (`lib_native.rs`) that ring 2 needs:
//! the config, the database, the wallet, the agent service and the handler map. SQLite is on
//! the backend `web::db::open_storage` chose before boot (OPFS, IndexedDB, a snapshot in the
//! file store, else `:memory:`; phase A2), so settings and API keys survive a reload where
//! it persists. Every perspective's link store is an in-memory Oxigraph (no
//! `app_data_path`); it is rebuilt from SQLite link rows at boot. The agent file and profiles are in `rt::fs`'s map, which survives a
//! reload when the page restored it from a file store before `boot` (`rt::fs::restore`, phase
//! A1); `boot` then reads the agent file in, locked. There is no HTTP server, no language runtime and no Holochain.
//!
//! The caller is the page that started the Worker. It is the operator, with no token
//! (decision 6): the context is native's own for an empty token on a loopback listener of an
//! executor without an admin credential ([`RequestContext::open`]), so the web executor adds
//! no new way to become the operator. Any script on the page is the operator.
//!
//! No JS type is named here: the `web-executor` crate turns these into wasm-bindgen exports.

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;
use std::sync::Arc;

use serde::Deserialize;
use serde_json::{json, Value};

use crate::agent::capabilities::ListenerReach;
use crate::api::ws_handler::{build_handler_map, HandlerMap};
use crate::types::RequestContext;

/// The app data path the agent service is given. Only a key prefix in `rt::fs`'s map: the
/// global config keeps `app_data_path` empty, so perspectives open in-memory stores. The
/// files under it are `ad4m/agent.json`, `ad4m/agentProfile.json`, `ad4m/users`, and the
/// file-store cached language bundles (`languages/install::bundle_path`).
pub(crate) const VIRTUAL_APP_PATH: &str = "/ad4m-web";

/// What `boot` was given: a JSON object, every key optional. Unknown keys are refused.
#[derive(Debug, Default, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct BootConfig {
    /// `true` for an executor that loads only the language language.
    pub language_language_only: Option<bool>,
    /// The network seed the system languages and trusted authors come from.
    /// Same keys as the native `BootstrapSeed` file, plus `languageSettings`:
    /// the per-language settings the `languageSettings()` host call answers
    /// (`{"storagePath": "<dir>"}` gives a store language its shared dir).
    #[serde(default)]
    pub seed: Option<BootSeed>,
    /// The ICE servers `sfu.getConfig` hands out for calls — the native
    /// config's `sfu_ice_servers` over the boot channel instead of a file.
    /// This node hosts no SFU, but the mesh calls it serves go over the same
    /// servers; an entry's shared `secret` mints per-member credentials.
    /// Absent or empty: the SDK falls back to public STUN.
    #[serde(default)]
    pub ice_servers: Option<Vec<crate::sfu::IceServerSetting>>,
    /// Opt-in for the HWC (holo-web-conductor) bridge: the core only parses
    /// it — the JS host (`web-executor/js/local-language.ts`) reads the same
    /// boot JSON and starts the conductor on the first `holochain*` call.
    /// Absent keeps those calls at their not-available answer.
    #[serde(default)]
    pub holochain: Option<BootHolochain>,
}

/// `BootConfig.holochain`: where the JS-side HWC conductor reaches its
/// h2hc-linker. Every field optional — `{}` enables the bridge offline
/// (local chain, no DHT).
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct BootHolochain {
    /// The linker's HTTP API (its `/dht/*` and `/k2/*` endpoints).
    #[serde(default)]
    pub linker_url: Option<String>,
    /// The linker's signal WebSocket; the JS side derives it from
    /// `linkerUrl` when absent.
    #[serde(default)]
    pub linker_ws_url: Option<String>,
    /// The deployment's k2 bootstrap URL — the zero-arc client does not
    /// consume it (the linker does); carried so the whole deployment's
    /// addresses live in one config object.
    #[serde(default)]
    pub bootstrap_url: Option<String>,
}

/// `BootConfig.seed`: a `BootstrapSeed` (runtime_service/mod.rs) with the
/// web executor's own extra `languageSettings`. A seed for a native network
/// stays readable: a field this build does not know is ignored.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct BootSeed {
    /// The language-language's bundle source: the seed's trust root,
    /// evaluated directly at system-language load — never fetched.
    #[serde(default)]
    pub language_language_bundle: String,
    /// The system language addresses the seed pins: installed through the
    /// language language and verified by hash against these addresses
    /// (the pin), whatever their meta's author says.
    #[serde(default)]
    pub agent_language: Option<String>,
    #[serde(default)]
    pub neighbourhood_language: Option<String>,
    #[serde(default)]
    pub perspective_language: Option<String>,
    /// DIDs whose signed language meta admits an install, beside the
    /// executor's own agent and the database's trusted list.
    #[serde(default)]
    pub trusted_agents: Vec<String>,
    /// Language addresses whose install skips the meta check: the pin is
    /// the content hash the address names.
    #[serde(default)]
    pub known_link_languages: Vec<String>,
    #[serde(default)]
    pub direct_message_language: String,
    /// Per-language settings by address, as `languageSettings()` answers
    /// them (a JSON object, e.g. `{"storagePath": "<dir>"}`).
    #[serde(default)]
    pub language_settings: std::collections::HashMap<String, serde_json::Value>,
    /// The seed's `identityStore` (`runtime_service::IdentityStoreSeed` —
    /// the native wire type, shared through the stub's `seed` re-export):
    /// the store URL and keys the agent language's `storeUrl`/`storeKeys`
    /// settings carry.
    #[serde(default)]
    pub identity_store: Option<crate::runtime_service::IdentityStoreSeed>,
}

thread_local! {
    /// The seed the booted executor runs with, once `boot` stores it.
    static SEED: RefCell<Option<BootSeed>> = const { RefCell::new(None) };
}

/// The boot config's seed, once `boot` ran: `None` before boot or for a
/// boot without one (no system languages, no store, no install).
pub(crate) fn seed() -> Option<BootSeed> {
    SEED.with(|seed| seed.borrow().clone())
}

/// One language's settings as `languageSettings()` answers them: the
/// seed's `languageSettings[address]`, `null` otherwise. For the seed's
/// agent language the `storeUrl`/`storeKeys` the `identityStore` names are
/// merged in over whatever it says, and removed when the seed names no
/// store — what `write_agent_language_settings` writes into the language's
/// `settings.json` on every native start.
pub(crate) fn language_settings(address: &str) -> Option<serde_json::Value> {
    let seed = seed()?;
    let raw = seed.language_settings.get(address).cloned();
    if Some(address) != seed.agent_language.as_deref() {
        return raw;
    }
    let mut fields = raw
        .and_then(|settings| settings.as_object().cloned())
        .unwrap_or_default();
    match &seed.identity_store {
        Some(store) => {
            fields.insert("storeUrl".into(), store.url.clone().into());
            fields.insert("storeKeys".into(), store.keys.clone().into());
        }
        None => {
            fields.remove("storeUrl");
            fields.remove("storeKeys");
        }
    }
    if fields.is_empty() {
        None
    } else {
        Some(fields.into())
    }
}

struct Core {
    handlers: Arc<HandlerMap>,
    operator: Arc<RequestContext>,
}

thread_local! {
    static CORE: RefCell<Option<Rc<Core>>> = const { RefCell::new(None) };
}

/// Starts the executor in memory. `config_json` is a [`BootConfig`] (`"{}"` for the
/// defaults). Fails on a config it cannot read, a second boot, or a database that does not
/// open; the error says which.
pub fn boot(config_json: &str) -> Result<(), String> {
    if CORE.with(|core| core.borrow().is_some()) {
        return Err("the web executor is already booted".to_string());
    }
    let boot_config: BootConfig = if config_json.trim().is_empty() {
        BootConfig::default()
    } else {
        serde_json::from_str(config_json).map_err(|e| format!("boot config: {e}"))?
    };

    // `unprepared`, not `Default`: `prepare` reads the environment and names the data folder
    // on disk. No data path, so every perspective's store is in memory; no Holochain.
    let mut config = crate::config::Ad4mConfig::unprepared();
    config.run_holochain = Some(false);
    config.connect_holochain = Some(false);
    config.language_language_only = Some(boot_config.language_language_only.unwrap_or(false));
    config.run_dapp_server = Some(false);
    config.sfu_ice_servers = boot_config.ice_servers;
    crate::config::set_global_config(config);

    // On the backend `web::db::open_storage` chose before boot (phase A2); `:memory:` when
    // the page did not ask for one.
    crate::web::db::open_database().map_err(|e| format!("database: {e}"))?;
    // The database backend is the default one (`LocalDb` over `Ad4mDb`), as native without
    // `db_backend = "shared"`.
    let wallet: Arc<dyn crate::wallet::WalletBackend> = Arc::new(crate::wallet::LocalWallet::new());
    crate::wallet::try_init_wallet_backend(wallet);
    crate::agent::AgentService::init_global_instance(VIRTUAL_APP_PATH.to_string());
    // An agent file `rt::fs::restore` brought back from the page's store (phase A1): read it
    // in, as native `run()` does. It stays locked: its keystore opens only with
    // `agent.unlock(passphrase)`.
    crate::agent::AgentService::with_mutable_global_instance(|agent| {
        if agent.is_initialized() {
            agent.load();
            log::info!("agent file restored from the file store; locked until agent.unlock");
        }
    });

    // The key-log cache and the resolver behind the link verdicts, as native
    // `run()` starts them after the database. The cache's database is the
    // same `ad4m_db.sqlite` under OPFS; under the file-store backend the
    // snapshot holds only `Ad4mDb`'s own connection, so the cache is in
    // memory and rebuilt from the store (a cache loses nothing but reads).
    let kel_path = match crate::web::db::backend() {
        Some(crate::web::db::Backend::Opfs) => std::path::PathBuf::from(crate::web::db::DB_FILE),
        _ => std::path::PathBuf::from(":memory:"),
    };
    let identity_settings = crate::identity::IdentitySettings::from_config(
        &crate::config::get_global_config(),
        boot_config
            .seed
            .as_ref()
            .and_then(|seed| seed.identity_store.as_ref()),
    );
    // As native start: a bad store URL or key (an empty seed `identityStore.url`, a malformed
    // key) stops the boot, before the cache opens or any task starts.
    identity_settings
        .check()
        .map_err(|e| format!("identity settings: {e}"))?;
    crate::identity::init(&kel_path, &identity_settings).map_err(|e| format!("identity: {e}"))?;
    // The local identities' logs load on the event loop (it reads the cache,
    // which an empty database answers empty): `identity::init`'s STARTED is
    // set, so the link paths never wait on this.
    crate::rt::spawn(crate::identity::load_local_identities());

    // The perspectives the database kept (phase A2), as native `run()` opens them. Their
    // links come from the database's `link` rows where any are left (the SPARQL migration);
    // the Oxigraph stores themselves are in memory and are rebuilt from SQLite link rows at boot.
    crate::perspectives::open_at_start();

    // The AI service, in the background — native `run()` awaits it, the page's first `ai.*`
    // call waits on `global_instance()` instead. The health loop follows it, as native.
    // `endpoints::config::apply` is not run: `Ad4mConfig::unprepared` names no AI settings
    // (a seed cannot carry one — `ai_endpoints`' keys come from the environment, which a
    // Worker has none of). The page registers its endpoints through `ai.addEndpoint`, into
    // the same `ai_endpoints` table the config would.
    crate::rt::spawn(async {
        if let Err(e) = crate::ai_service::AIService::init_global_instance().await {
            log::warn!("the AI service did not start: {e}");
            return;
        }
        crate::ai_service::endpoints::spawn_health_loop();
    });

    let operator = RequestContext::open("", &None, ListenerReach::Loopback)
        .map_err(|e| format!("operator session: {e}"))?;
    debug_assert!(operator.is_operator());
    let core = Core {
        handlers: Arc::new(build_handler_map()),
        operator: Arc::new(operator),
    };
    CORE.with(|slot| *slot.borrow_mut() = Some(Rc::new(core)));
    SEED.with(|slot| *slot.borrow_mut() = boot_config.seed);
    // The system languages load on the event loop: the language language
    // out of the seed bundle, then the seed's other addresses through it.
    // Its first poll runs after the caller's synchronous wiring (the host
    // channel and the page's loader register first); `agent.generate`
    // waits on the same record, and a `language.get` before the load
    // completes waits too rather than racing it.
    crate::language_host::install::start_system_languages();
    Ok(())
}

/// The handler map, once booted: every connection dispatches through it.
pub(crate) fn handlers() -> Option<Arc<HandlerMap>> {
    CORE.with(|core| core.borrow().as_ref().map(|core| core.handlers.clone()))
}

/// The boot's operator context: every `ai.*` call the page's own ops make
/// (`web::ai::transcription_feed`) runs as it, as a WorkerSocket connection does.
pub(crate) fn operator() -> Option<Arc<RequestContext>> {
    CORE.with(|core| core.borrow().as_ref().map(|core| core.operator.clone()))
}

/// One request frame in, its reply frame out, as on the RPC socket (`api/ws_rpc.rs`):
/// `{"id", "type", "params"}` gives `{"id", "result"}` or `{"id", "error": {"code",
/// "message", "data"?}}`. Never fails: a frame it cannot read, or a call before `boot`,
/// answers with an error frame.
///
/// One frame, outside any connection: no `events.watch`, no `request.cancel`, and its context
/// has no `connection_id`, so a live query opened here is bound to nothing. The smoke test's
/// entry; a page uses `web::session::connect`.
pub async fn dispatch(frame_json: String) -> String {
    let frame: Value = match serde_json::from_str(&frame_json) {
        Ok(frame) => frame,
        Err(_) => return error_frame(&Value::Null, 400, "Invalid JSON"),
    };
    let id = frame.get("id").cloned().unwrap_or(Value::Null);
    let Some(method) = frame.get("type").and_then(Value::as_str) else {
        return error_frame(&id, 400, "Missing 'type' field");
    };
    let Some(core) = CORE.with(|core| core.borrow().clone()) else {
        return error_frame(&id, 503, "the web executor is not booted");
    };
    let params = frame.get("params").cloned().unwrap_or_else(|| json!({}));
    let reply = match core
        .handlers
        .dispatch(method, params, core.operator.clone())
        .await
    {
        Ok(result) => json!({ "id": id, "result": result }),
        Err(e) => json!({ "id": id, "error": e.to_wire() }),
    };
    reply.to_string()
}

fn error_frame(id: &Value, code: u16, message: &str) -> String {
    json!({ "id": id, "error": { "code": code, "message": message } }).to_string()
}

// ── Attaching a link language ──
//
// `neighbourhood.publish` and `neighbourhood.join` have no wasm handlers
// (api/mod_wasm.rs): the page gives a perspective its link language directly,
// by writing the neighbourhood expression `update_perspective_with` wakes the
// `ensure_link_language` loop with (perspective_instance.rs). The loop
// attaches the language the host channel registered under that address —
// registering a bundle under the neighbourhood's `linkLanguage` address is
// the attach; there is no install-by-address in the web executor.
//
// `update_perspective_with` also caches the link-language → perspective route
// the emit functions deliver on, so an attach made before the bundle's `init`
// runs is what lets a diff the init emits reach the perspective.

thread_local! {
    /// The link language this Worker attached to each perspective uuid.
    /// `attach_link_language` admits one address per uuid, ever: the record
    /// outlives the handle's `neighbourhood` and even the perspective, so a
    /// uuid re-used after teardown keeps the address it had — a fresh
    /// perspective takes a fresh uuid.
    static ATTACHED_LINK_LANGUAGES: RefCell<HashMap<String, String>> =
        RefCell::new(HashMap::new());
}

/// Gives `uuid` a neighbourhood whose link language is `link_language`
/// (a language address the page registered with the language host) — once.
/// `creator` is the publish path's state
/// (`NeighbourhoodCreationInitiated`): the perspective pushes its whole
/// shared link set once the language attaches — `share_links_after_publish` —
/// the only path that sends links made before the neighbourhood existed
/// (perspectives/AGENTS.md); `!creator` is the join path's
/// (`NeighbourhoodJoinInitiated`).
///
/// The neighbourhood expression is signed as the main agent, as a native
/// publish signs it; fails before `agent.generate` writes the DID.
///
/// A perspective never moves rooms in one Worker: re-attaching the same
/// address is a no-op and a different one is refused, whether the
/// perspective still has that address or only ever had it (the record
/// above outlives the handle). The admission lands before the first await,
/// so two attaches racing one uuid see the first one's address; a failure
/// below takes the admission back — a refused or failed attach is "ever
/// had" only once it landed.
pub async fn attach_link_language(
    uuid: &str,
    link_language: &str,
    creator: bool,
) -> Result<(), String> {
    let fresh = ATTACHED_LINK_LANGUAGES.with(|attached| {
        let existing = attached.borrow().get(uuid).cloned();
        match existing {
            Some(attached) if attached == link_language => Ok(false),
            Some(attached) => Err(format!(
                "perspective {uuid} is attached to link language {attached} in this Worker; reload the Worker to change it"
            )),
            None => {
                attached
                    .borrow_mut()
                    .insert(uuid.to_string(), link_language.to_string());
                Ok(true)
            }
        }
    })?;
    if !fresh {
        return Ok(());
    }
    let result = async {
        // A neighbourhood this Worker did not record binds its address
        // anyway: nothing on the wasm handler map writes one, but the
        // handle is the attach loop's truth, so check it before
        // overwriting.
        if let Some(perspective) = crate::perspectives::get_perspective(uuid) {
            if let Some(neighbourhood) = &perspective.persisted.load().neighbourhood {
                return if neighbourhood.data.link_language == link_language {
                    Ok(())
                } else {
                    Err(format!(
                        "perspective {uuid} already has link language {}; reload the Worker to change it",
                        neighbourhood.data.link_language
                    ))
                };
            }
        }
        let expression = crate::agent::create_signed_expression(
            crate::types::domain::Neighbourhood {
                link_language: link_language.to_string(),
                meta: crate::types::domain::Perspective { links: vec![] },
            },
            &crate::agent::AgentContext::main_agent(),
        )
        .map_err(|e| format!("the neighbourhood expression needs an agent first: {e}"))?;
        let neighbourhood = crate::types::DecoratedNeighbourhoodExpression {
            author: expression.author,
            timestamp: expression.timestamp,
            data: expression.data,
            proof: crate::types::DecoratedExpressionProof {
                key: expression.proof.key,
                signature: expression.proof.signature,
                valid: None,
                invalid: None,
                anchor: expression.proof.anchor,
            },
        };
        let shared_url = format!("neighbourhood://{}", neighbourhood.data.link_language);
        crate::perspectives::update_perspective_with(uuid, |handle| {
            handle.neighbourhood = Some(neighbourhood);
            handle.shared_url = Some(shared_url);
            handle.state = if creator {
                crate::types::PerspectiveState::NeighbourhoodCreationInitiated
            } else {
                crate::types::PerspectiveState::NeighbourhoodJoinInitiated
            };
        })
        .await?;
        Ok(())
    }
    .await;
    if result.is_err() {
        ATTACHED_LINK_LANGUAGES.with(|attached| {
            let still_mine = attached
                .borrow()
                .get(uuid)
                .is_some_and(|a| a == link_language);
            if still_mine {
                attached.borrow_mut().remove(uuid);
            }
        });
    }
    result
}

/// Refused: the web executor has no link-language transition, so a link
/// language ends only with its perspective — tear the perspective down to
/// end it.
pub async fn detach_link_language(_uuid: &str) -> Result<(), String> {
    Err("detach_link_language is not supported in the web executor: the only way to end a link language is to tear the perspective down".to_string())
}
