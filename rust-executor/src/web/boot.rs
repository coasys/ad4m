//! The web executor's start, [`boot`]. The connections a page opens (the RPC socket's loop,
//! events per connection) are `web::session`, the only way in for calls.
//!
//! `boot` does, in memory, the part of native `run()` (`lib_native.rs`) that ring 2 needs:
//! the config, the database, the wallet, the agent service and the handler map. Nothing is
//! written to a disk and nothing survives a reload: SQLite is `:memory:`, every perspective's
//! store is an in-memory Oxigraph (no `app_data_path`), and the agent file and profiles are in
//! `rt::fs`'s map. There is no HTTP server, no language runtime and no Holochain.
//!
//! A connection without a token is the operator: the context is native's own for an empty
//! token on a loopback listener of an executor without an admin credential
//! ([`RequestContext::open`]), so the web executor adds no new way to become the operator.
//! `boot` checks that this holds. A token selects its own session (`web::session::connect`).
//!
//! No JS type is named here: the `web-executor` crate turns these into wasm-bindgen exports.

use std::cell::RefCell;
use std::rc::Rc;
use std::sync::Arc;

use serde::Deserialize;

use crate::agent::capabilities::ListenerReach;
use crate::api::ws_handler::{build_handler_map, HandlerMap};
use crate::types::RequestContext;

/// The app data path the agent service is given. Only a key prefix in `rt::fs`'s map: the
/// global config keeps `app_data_path` empty, so perspectives open in-memory stores.
const VIRTUAL_APP_PATH: &str = "/ad4m-web";

/// What `boot` was given: a JSON object, every key optional. Unknown keys are refused.
#[derive(Debug, Default, Deserialize)]
#[serde(rename_all = "camelCase", deny_unknown_fields)]
pub struct BootConfig {
    /// `true` for an executor that loads only the language language (no effect yet: there are
    /// no system languages in the web executor).
    pub language_language_only: Option<bool>,
}

struct Core {
    handlers: Arc<HandlerMap>,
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
    crate::config::set_global_config(config);

    crate::db::Ad4mDb::init_global_instance(":memory:").map_err(|e| format!("database: {e}"))?;
    // The database backend is the default one (`LocalDb` over `Ad4mDb`), as native without
    // `db_backend = "shared"`.
    let wallet: Arc<dyn crate::wallet::WalletBackend> = Arc::new(crate::wallet::LocalWallet::new());
    crate::wallet::try_init_wallet_backend(wallet);
    crate::agent::AgentService::init_global_instance(VIRTUAL_APP_PATH.to_string());

    let operator = RequestContext::open("", &None, ListenerReach::Loopback)
        .map_err(|e| format!("operator session: {e}"))?;
    debug_assert!(operator.is_operator());
    let core = Core {
        handlers: Arc::new(build_handler_map()),
    };
    CORE.with(|slot| *slot.borrow_mut() = Some(Rc::new(core)));
    Ok(())
}

/// The handler map, once booted: every connection dispatches through it.
pub(crate) fn handlers() -> Option<Arc<HandlerMap>> {
    CORE.with(|core| core.borrow().as_ref().map(|core| core.handlers.clone()))
}
