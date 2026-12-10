use deno_core::anyhow::anyhow;
use deno_core::error::AnyError;
use holochain::conductor::api::AppInfo;
use holochain::prelude::hash_type::Agent;
use holochain::prelude::{
    ExternIO, HoloHash, InstallAppPayload, Signal, Signature, ZomeCallResponse,
};
use lazy_static::lazy_static;

use crate::agent::AgentContext;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;
use std::time::{Duration, Instant};
use tokio::sync::mpsc::{UnboundedReceiver, UnboundedSender};
use tokio::sync::{oneshot, Mutex, RwLock};

#[derive(Clone)]
pub struct HolochainServiceInterface {
    pub sender: UnboundedSender<Envelope>,
    pub stream_receiver: Arc<Mutex<UnboundedReceiver<Signal>>>,
}

/// One queued request plus the two instants the dispatch loop reads when it admits the
/// request (`dispatch::admit`, once the request has its permit, the write lock or the drain).
///
/// `queued_at` feeds the time-in-queue log line, the "five-minute diagnosis" #1133 asked
/// for. `deadline` is the instant after which the caller has already given up (its own
/// `timeout` fired); a request still waiting past it when it is admitted is answered with
/// an error instead of run, so a stale presence broadcast never reaches the conductor.
/// `None` never expires.
///
/// Built only by `HolochainServiceInterface::send`, so every request carries both.
#[derive(Debug)]
pub struct Envelope {
    pub request: HolochainServiceRequest,
    pub queued_at: Instant,
    pub deadline: Option<Instant>,
}

#[derive(Debug)]
pub enum HolochainServiceRequest {
    InstallApp(InstallAppPayload, oneshot::Sender<HolochainServiceResponse>),
    CallZomeFunction {
        app_id: String,
        cell_name: String,
        zome_name: String,
        fn_name: String,
        payload: Option<ExternIO>,
        expected_cell: Option<holochain::prelude::CellId>,
        response: oneshot::Sender<HolochainServiceResponse>,
    },
    RemoveApp(String, oneshot::Sender<HolochainServiceResponse>),
    AgentInfos(oneshot::Sender<HolochainServiceResponse>),
    AddAgentInfos(Vec<String>, oneshot::Sender<HolochainServiceResponse>),
    Sign(String, oneshot::Sender<HolochainServiceResponse>),
    Shutdown(oneshot::Sender<HolochainServiceResponse>),
    GetAgentKey(oneshot::Sender<HolochainServiceResponse>),
    GetAppInfo(String, oneshot::Sender<HolochainServiceResponse>),
    LogNetworkMetrics(oneshot::Sender<HolochainServiceResponse>),
    GetNetworkMetrics(oneshot::Sender<HolochainServiceResponse>),
    PackDna(String, oneshot::Sender<HolochainServiceResponse>),
    UnPackDna(String, oneshot::Sender<HolochainServiceResponse>),
    PackHapp(String, oneshot::Sender<HolochainServiceResponse>),
    UnPackHapp(String, oneshot::Sender<HolochainServiceResponse>),
    NewSignKeypair(oneshot::Sender<HolochainServiceResponse>),
    SignWithKey(
        HoloHash<Agent>,
        Vec<u8>,
        oneshot::Sender<HolochainServiceResponse>,
    ),
    EnableApp(String, oneshot::Sender<HolochainServiceResponse>),
}

impl HolochainServiceRequest {
    /// Variant name for log lines.
    pub fn name(&self) -> &'static str {
        use HolochainServiceRequest::*;
        match self {
            InstallApp(..) => "InstallApp",
            CallZomeFunction { .. } => "CallZomeFunction",
            RemoveApp(..) => "RemoveApp",
            AgentInfos(..) => "AgentInfos",
            AddAgentInfos(..) => "AddAgentInfos",
            Sign(..) => "Sign",
            Shutdown(..) => "Shutdown",
            GetAgentKey(..) => "GetAgentKey",
            GetAppInfo(..) => "GetAppInfo",
            LogNetworkMetrics(..) => "LogNetworkMetrics",
            GetNetworkMetrics(..) => "GetNetworkMetrics",
            PackDna(..) => "PackDna",
            UnPackDna(..) => "UnPackDna",
            PackHapp(..) => "PackHapp",
            UnPackHapp(..) => "UnPackHapp",
            NewSignKeypair(..) => "NewSignKeypair",
            SignWithKey(..) => "SignWithKey",
            EnableApp(..) => "EnableApp",
        }
    }

    /// Requests that change the conductor's app set. The dispatch loop runs these one at a
    /// time, after every in-flight request has finished and before any new one starts;
    /// every other variant is `&self` over the `Arc`-shared conductor and runs concurrently.
    pub fn is_lifecycle(&self) -> bool {
        use HolochainServiceRequest::*;
        matches!(
            self,
            InstallApp(..) | RemoveApp(..) | EnableApp(..) | Shutdown(..)
        )
    }

    /// Answered from the conductor's keystore or its local app state, in milliseconds,
    /// never through a zome or the network. `run_dispatch_loop` runs these in their own lane
    /// so a full zome call pool never delays them:
    ///
    /// - `Sign`, `SignWithKey`: one keystore signature.
    /// - `GetAgentKey`: lists the keystore's public keys.
    /// - `NewSignKeypair`: one keystore key generation.
    /// - `GetAppInfo`: one read of the conductor's app state; no cell, no network.
    ///
    /// Not local: zome calls, `AgentInfos`/`AddAgentInfos` and the network metrics go
    /// through kitsune2, and pack/unpack read and write bundles on disk with no bound on
    /// their size.
    pub fn is_local(&self) -> bool {
        use HolochainServiceRequest::*;
        matches!(
            self,
            Sign(..) | SignWithKey(..) | GetAgentKey(..) | NewSignKeypair(..) | GetAppInfo(..)
        )
    }

    /// Answer the request with `err` without running it. The caller's `await` on the
    /// matching interface method returns `Err(err)`.
    pub fn refuse(self, err: AnyError) {
        use HolochainServiceRequest::*;
        use HolochainServiceResponse as R;
        let _ = match self {
            InstallApp(_, tx) => tx.send(R::InstallApp(Err(err))),
            CallZomeFunction { response, .. } => response.send(R::CallZomeFunction(Err(err))),
            RemoveApp(_, tx) => tx.send(R::RemoveApp(Err(err))),
            AgentInfos(tx) => tx.send(R::AgentInfos(Err(err))),
            AddAgentInfos(_, tx) => tx.send(R::AddAgentInfos(Err(err))),
            Sign(_, tx) => tx.send(R::Sign(Err(err))),
            Shutdown(tx) => tx.send(R::Shutdown(Err(err))),
            GetAgentKey(tx) => tx.send(R::GetAgentKey(Err(err))),
            GetAppInfo(_, tx) => tx.send(R::GetAppInfo(Err(err))),
            LogNetworkMetrics(tx) => tx.send(R::LogNetworkMetrics(Err(err))),
            GetNetworkMetrics(tx) => tx.send(R::GetNetworkMetrics(Err(err))),
            PackDna(_, tx) => tx.send(R::PackDna(Err(err))),
            UnPackDna(_, tx) => tx.send(R::UnPackDna(Err(err))),
            PackHapp(_, tx) => tx.send(R::PackHapp(Err(err))),
            UnPackHapp(_, tx) => tx.send(R::UnPackHapp(Err(err))),
            NewSignKeypair(tx) => tx.send(R::NewSignKeypair(Err(err))),
            SignWithKey(_, _, tx) => tx.send(R::SignWithKey(Err(err))),
            EnableApp(_, tx) => tx.send(R::EnableApp(Err(err))),
        };
    }
}

#[derive(Debug)]
pub enum HolochainServiceResponse {
    InstallApp(Result<AppInfo, AnyError>),
    CallZomeFunction(Result<ZomeCallResponse, AnyError>),
    RemoveApp(Result<(), AnyError>),
    AgentInfos(Result<Vec<String>, AnyError>),
    AddAgentInfos(Result<(), AnyError>),
    Sign(Result<Signature, AnyError>),
    Shutdown(Result<(), AnyError>),
    GetAgentKey(Result<HoloHash<Agent>, AnyError>),
    GetAppInfo(Result<Option<AppInfo>, AnyError>),
    InitComplete(Result<(), AnyError>),
    LogNetworkMetrics(Result<(), AnyError>),
    GetNetworkMetrics(Result<String, AnyError>),
    PackDna(Result<String, AnyError>),
    UnPackDna(Result<String, AnyError>),
    PackHapp(Result<String, AnyError>),
    UnPackHapp(Result<String, AnyError>),
    NewSignKeypair(Result<HoloHash<Agent>, AnyError>),
    SignWithKey(Result<Signature, AnyError>),
    EnableApp(Result<(), AnyError>),
}

impl HolochainServiceInterface {
    /// The one place an `Envelope` is built: stamps `queued_at` and hands the request to
    /// the dispatch loop. `deadline` is the caller's own give-up instant, or `None`.
    fn send(
        &self,
        request: HolochainServiceRequest,
        deadline: Option<Instant>,
    ) -> Result<(), AnyError> {
        self.sender
            .send(Envelope {
                request,
                queued_at: Instant::now(),
                deadline,
            })
            .map_err(|e| anyhow!("Holochain service channel closed: {}", e.0.request.name()))
    }

    pub async fn install_app(&self, payload: InstallAppPayload) -> Result<AppInfo, AnyError> {
        let (response_sender, response_receiver) = oneshot::channel();
        self.send(
            HolochainServiceRequest::InstallApp(payload, response_sender),
            None,
        )?;

        match response_receiver.await.unwrap() {
            HolochainServiceResponse::InstallApp(result) => {
                if let Err(e) = &result {
                    log::error!("Error installing Holochain app: {:?}", e);
                }
                result
            }
            _ => unreachable!(),
        }
    }

    pub async fn call_zome_function(
        &self,
        app_id: String,
        cell_name: String,
        zome_name: String,
        fn_name: String,
        payload: Option<ExternIO>,
        deadline: Option<Instant>,
    ) -> Result<ZomeCallResponse, AnyError> {
        self.call_zome_function_bound(
            app_id, cell_name, zome_name, fn_name, payload, deadline, None,
        )
        .await
    }

    /// Selects and checks the cell under the dispatch lifecycle read lock, before any write.
    pub async fn call_zome_function_bound(
        &self,
        app_id: String,
        cell_name: String,
        zome_name: String,
        fn_name: String,
        payload: Option<ExternIO>,
        deadline: Option<Instant>,
        expected_cell: Option<holochain::prelude::CellId>,
    ) -> Result<ZomeCallResponse, AnyError> {
        let (response_sender, response_receiver) = oneshot::channel();
        self.send(
            HolochainServiceRequest::CallZomeFunction {
                app_id,
                cell_name,
                zome_name,
                fn_name,
                payload,
                expected_cell,
                response: response_sender,
            },
            deadline,
        )?;
        match response_receiver.await? {
            HolochainServiceResponse::CallZomeFunction(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn remove_app(&self, app_id: String) -> Result<(), AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(
            HolochainServiceRequest::RemoveApp(app_id, response_tx),
            None,
        )?;
        match response_rx.await? {
            HolochainServiceResponse::RemoveApp(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn enable_app(&self, app_id: String) -> Result<(), AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(
            HolochainServiceRequest::EnableApp(app_id, response_tx),
            None,
        )?;
        match response_rx.await? {
            HolochainServiceResponse::EnableApp(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn agent_infos(&self) -> Result<Vec<String>, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(HolochainServiceRequest::AgentInfos(response_tx), None)?;
        match response_rx.await? {
            HolochainServiceResponse::AgentInfos(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn add_agent_infos(&self, agent_infos: Vec<String>) -> Result<(), AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(
            HolochainServiceRequest::AddAgentInfos(agent_infos, response_tx),
            None,
        )?;
        match response_rx.await? {
            HolochainServiceResponse::AddAgentInfos(result) => result,
            _ => unreachable!(),
        }
    }

    /// Signs with `HolochainService::sign`, i.e. with whichever key `list_public_keys`
    /// happens to return first. That was well-defined back when a node had one Holochain
    /// agent key; since #1099 gave every language its own key, "the first one" names no
    /// particular language. Has no in-tree caller (`HolochainServiceRequest::Sign` is
    /// otherwise only ever constructed by `dispatch::tests`'s dispatch-loop checks) and is
    /// not exposed to language JS at all.
    pub async fn sign(&self, data: String) -> Result<Signature, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(HolochainServiceRequest::Sign(data, response_tx), None)?;
        match response_rx.await? {
            HolochainServiceResponse::Sign(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn shutdown(&self) -> Result<(), AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(HolochainServiceRequest::Shutdown(response_tx), None)?;
        match response_rx.await? {
            HolochainServiceResponse::Shutdown(result) => result,
            _ => unreachable!(),
        }
    }

    /// Whether this conductor has stopped: its dispatch loop ends after a shutdown, which
    /// closes the channel. The global keeps the handle until an `init` replaces it.
    pub fn is_stopped(&self) -> bool {
        self.sender.is_closed()
    }

    /// Returns `HolochainService::get_agent_key`'s "first key in lair", not the calling
    /// language's own agent key. That was well-defined back when a node had one Holochain
    /// agent key shared by every language; since #1099, lair holds one key per language and
    /// "the first one" is whichever happened to be created earliest, not this caller's. Has
    /// no in-tree caller. Kept (not removed) because it is exposed to language JS as
    /// `getAgentKey()` and a third-party language may call it. Use
    /// [`Self::agent_key_for_language`] for the calling language's own key.
    pub async fn get_agent_key(&self) -> Result<HoloHash<Agent>, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(HolochainServiceRequest::GetAgentKey(response_tx), None)?;
        match response_rx.await? {
            HolochainServiceResponse::GetAgentKey(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn sign_with_key(
        &self,
        agent_key: HoloHash<Agent>,
        data: Vec<u8>,
    ) -> Result<Signature, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(
            HolochainServiceRequest::SignWithKey(agent_key, data, response_tx),
            None,
        )?;
        match response_rx.await? {
            HolochainServiceResponse::SignWithKey(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn new_sign_keypair_random(&self) -> Result<HoloHash<Agent>, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(HolochainServiceRequest::NewSignKeypair(response_tx), None)?;
        match response_rx.await? {
            HolochainServiceResponse::NewSignKeypair(result) => result,
            _ => unreachable!(),
        }
    }

    /// Resolve the Holochain agent key of the main agent in one language (issue #1099):
    /// [`Self::agent_key_for`] with [`AgentContext::main_agent`].
    pub async fn agent_key_for_language(
        &self,
        language_address: &str,
        app_id: &str,
    ) -> Result<HoloHash<Agent>, AnyError> {
        self.agent_key_for(language_address, &AgentContext::main_agent(), app_id)
            .await
    }

    /// The agent key stored for `agent` in `language_address` (see [`Self::agent_key_for`]),
    /// if one is. Never adopts or mints one.
    pub fn stored_agent_key_for(
        language_address: &str,
        agent: &AgentContext,
    ) -> Result<Option<HoloHash<Agent>>, AnyError> {
        let stored = crate::db_backend::db_backend()
            .get_setting(&agent_key_setting(language_address, agent))?;
        Ok(stored.and_then(|key| holochain::prelude::AgentPubKey::try_from(key.as_str()).ok()))
    }

    /// Resolve the Holochain agent key of `agent` in one language.
    ///
    /// Each language gets its own agent key so that two languages bundling
    /// the same DNA + network seed produce distinct cells (cell id =
    /// DNA hash + agent pubkey) instead of colliding on one shared cell
    /// with last-writer-wins signal routing (issue #1099). Each managed user
    /// gets its own key in each language on top of that (issue #1775), so a
    /// user writes and signs in the language's DNAs as its own Holochain agent.
    /// The main agent's mapping is the one #1099 introduced and is unchanged.
    /// Resolution order, the same for both:
    ///
    /// 1. The mapping stored in Ad4mDb from a previous resolution
    ///    (`language_agent_key:<language>` for the main agent,
    ///    `language_agent_key:<language>:<did>` for a managed user).
    /// 2. Adoption: the key of an app already installed under `app_id` (the
    ///    language's own app id for the main agent, the user's app id for a
    ///    user) — for the main agent, an install from before per-language
    ///    keys keeps its cell, source chain and DHT identity. A user's key is
    ///    stored before its app is installed, and the per-user installer asks
    ///    only while the user's app is absent, so a user never adopts: a user
    ///    app without a stored key is refused (`user_cells`).
    /// 3. A fresh keypair otherwise.
    ///
    /// The resolved key is persisted before it is answered, so every path is
    /// stable across restarts.
    ///
    /// Removing a language leaves its stored mappings, its lair keys, and its
    /// `LANGUAGE_KEY_LOCKS` entries in place — a reinstall under the same address reuses the
    /// same keys, matching dev's old behaviour with the single global key, but
    /// `LANGUAGE_KEY_LOCKS` only ever grows.
    pub async fn agent_key_for(
        &self,
        language_address: &str,
        agent: &AgentContext,
        app_id: &str,
    ) -> Result<HoloHash<Agent>, AnyError> {
        let setting_key = agent_key_setting(language_address, agent);
        // Serialize per (language, agent) across lookup → adoption → keygen →
        // persist: a concurrent caller waits here and then finds the
        // winner's key in the stored mapping instead of generating its own.
        let lock = LANGUAGE_KEY_LOCKS
            .lock()
            .expect("LANGUAGE_KEY_LOCKS poisoned")
            .entry(setting_key.clone())
            .or_default()
            .clone();
        let _guard = lock.lock().await;

        // A failed read must propagate: treating it as "no stored key"
        // would generate and persist a new key over a valid mapping,
        // silently forking the language's cell identity.
        if let Some(stored) = crate::db_backend::db_backend().get_setting(&setting_key)? {
            match holochain::prelude::AgentPubKey::try_from(stored.as_str()) {
                Ok(key) => return Ok(key),
                Err(_) => log::warn!(
                    "Stored agent key {} is in invalid format, re-resolving",
                    setting_key
                ),
            }
        }
        let key = match self.get_app_info(app_id.to_string()).await? {
            Some(app_info) => app_info.agent_pub_key,
            None => self.new_sign_keypair_random().await?,
        };
        crate::db_backend::db_backend().set_setting(&setting_key, &key.to_string())?;
        Ok(key)
    }

    pub async fn get_app_info(&self, app_id: String) -> Result<Option<AppInfo>, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(
            HolochainServiceRequest::GetAppInfo(app_id, response_tx),
            None,
        )?;
        match response_rx.await? {
            HolochainServiceResponse::GetAppInfo(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn log_network_metrics(&self) -> Result<(), AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(
            HolochainServiceRequest::LogNetworkMetrics(response_tx),
            None,
        )?;
        match response_rx.await? {
            HolochainServiceResponse::LogNetworkMetrics(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn get_network_metrics(&self) -> Result<String, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(
            HolochainServiceRequest::GetNetworkMetrics(response_tx),
            None,
        )?;
        match response_rx.await? {
            HolochainServiceResponse::GetNetworkMetrics(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn pack_dna(&self, path: String) -> Result<String, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(HolochainServiceRequest::PackDna(path, response_tx), None)?;
        match response_rx.await? {
            HolochainServiceResponse::PackDna(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn unpack_dna(&self, path: String) -> Result<String, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(HolochainServiceRequest::UnPackDna(path, response_tx), None)?;
        match response_rx.await? {
            HolochainServiceResponse::UnPackDna(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn pack_happ(&self, path: String) -> Result<String, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(HolochainServiceRequest::PackHapp(path, response_tx), None)?;
        match response_rx.await? {
            HolochainServiceResponse::PackHapp(result) => result,
            _ => unreachable!(),
        }
    }

    pub async fn unpack_happ(&self, path: String) -> Result<String, AnyError> {
        let (response_tx, response_rx) = oneshot::channel();
        self.send(HolochainServiceRequest::UnPackHapp(path, response_tx), None)?;
        match response_rx.await? {
            HolochainServiceResponse::UnPackHapp(result) => result,
            _ => unreachable!(),
        }
    }
}

lazy_static! {
    static ref HOLOCHAIN_SERVICE: Arc<RwLock<Option<HolochainServiceInterface>>> =
        Arc::new(RwLock::new(None));

    /// Serializes `agent_key_for` per (language, agent): without this, two
    /// concurrent first resolutions of the same language can both observe
    /// "no stored key, no installed app" and each generate + persist a
    /// different key — last write wins in the DB while apps may already be
    /// installed under the losing key (cell id = DNA hash + agent key).
    static ref LANGUAGE_KEY_LOCKS: std::sync::Mutex<std::collections::HashMap<String, Arc<Mutex<()>>>> =
        std::sync::Mutex::new(std::collections::HashMap::new());
}

/// The Ad4mDb setting that stores `agent`'s key in `language_address`.
fn agent_key_setting(language_address: &str, agent: &AgentContext) -> String {
    match agent.managed_did() {
        None => format!("language_agent_key:{}", language_address),
        Some(did) => format!("language_agent_key:{}:{}", language_address, did),
    }
}

/// Set while `HolochainService::init` is running. What `holochain_service_once_started`
/// waits on. Set and cleared only through `ConductorStarting`.
static CONDUCTOR_STARTING: AtomicBool = AtomicBool::new(false);

/// How long any accessor waits for the conductor before giving up. Also bounds a
/// generate/unlock waiting on another's startup (`agent::conductor_startup`).
pub(crate) const SERVICE_WAIT: Duration = Duration::from_secs(120);

/// Marks a conductor start in progress for as long as it is held. Clearing on drop means an
/// error, a panic or a cancelled task can't leave the flag set.
pub struct ConductorStarting(());

impl ConductorStarting {
    pub fn begin() -> Self {
        CONDUCTOR_STARTING.store(true, Ordering::SeqCst);
        Self(())
    }
}

impl Drop for ConductorStarting {
    fn drop(&mut self) {
        CONDUCTOR_STARTING.store(false, Ordering::SeqCst);
    }
}

/// Polls `get` until it returns something, `keep_waiting` turns false, or `timeout` passes.
/// Generic over `get` only so the tests needn't touch the global service.
async fn wait_for<T, Fut>(
    timeout: Duration,
    keep_waiting: impl Fn() -> bool,
    get: impl Fn() -> Fut,
) -> Option<T>
where
    Fut: std::future::Future<Output = Option<T>>,
{
    let deadline = tokio::time::Instant::now() + timeout;
    loop {
        if let Some(value) = get().await {
            return Some(value);
        }
        if !keep_waiting() {
            // Checked again: the start may have set the service just before it stopped waiting.
            return get().await;
        }
        if tokio::time::Instant::now() >= deadline {
            return None;
        }
        tokio::time::sleep(Duration::from_millis(200)).await;
    }
}

pub async fn get_holochain_service() -> HolochainServiceInterface {
    // Language threads may call this before HolochainService::init() has
    // finished setting the global — instead of panicking immediately we
    // give the conductor up to 120 seconds to start.
    wait_for(SERVICE_WAIT, || true, maybe_get_holochain_service)
        .await
        .unwrap_or_else(|| panic!("Holochain Conductor not started after 120s timeout"))
}

/// The Holochain service, waiting for it while a conductor start is in progress.
///
/// For callers that took `maybe_get_holochain_service()` to mean "not running" because the
/// conductor used to be up by the time unlock replied (see `agent::conductor_startup`). They
/// wait out a start instead of failing in the seconds after unlock. They still get `None` at
/// once when nothing is starting it (a locked agent, or a start that failed), and after 120s
/// if a start never finishes.
pub async fn holochain_service_once_started() -> Option<HolochainServiceInterface> {
    let service = wait_for(
        SERVICE_WAIT,
        || CONDUCTOR_STARTING.load(Ordering::SeqCst),
        maybe_get_holochain_service,
    )
    .await;
    if service.is_none() && CONDUCTOR_STARTING.load(Ordering::SeqCst) {
        log::warn!("Holochain conductor still starting after 120s; giving up waiting");
    }
    service
}

pub async fn maybe_get_holochain_service() -> Option<HolochainServiceInterface> {
    let lock = HOLOCHAIN_SERVICE.read().await;
    lock.clone()
}

pub async fn set_holochain_service(service: HolochainServiceInterface) {
    let mut lock = HOLOCHAIN_SERVICE.write().await;
    *lock = Some(service);
}

/// Removes the conductor's handle and returns it, so a test can run without the conductor
/// an earlier test left and put it back after.
#[cfg(test)]
pub(crate) async fn take_holochain_service() -> Option<HolochainServiceInterface> {
    HOLOCHAIN_SERVICE.write().await.take()
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::AtomicUsize;
    use std::time::Instant;

    /// A shut-down conductor reports itself stopped: like the real dispatch loop, the fake
    /// one ends after the shutdown, which closes the channel.
    #[tokio::test]
    async fn a_shut_down_conductor_reports_itself_stopped() {
        let (sender, mut receiver) = tokio::sync::mpsc::unbounded_channel::<Envelope>();
        let (_signal_tx, signal_rx) = tokio::sync::mpsc::unbounded_channel();
        let service = HolochainServiceInterface {
            sender,
            stream_receiver: Arc::new(Mutex::new(signal_rx)),
        };
        tokio::spawn(async move {
            while let Some(envelope) = receiver.recv().await {
                if let HolochainServiceRequest::Shutdown(tx) = envelope.request {
                    let _ = tx.send(HolochainServiceResponse::Shutdown(Ok(())));
                    break;
                }
            }
        });
        assert!(!service.is_stopped());

        service.shutdown().await.unwrap();
        tokio::task::yield_now().await;

        assert!(service.is_stopped());
    }

    #[tokio::test]
    async fn wait_returns_none_at_once_when_nothing_is_starting() {
        let started = Instant::now();
        let found = wait_for(SERVICE_WAIT, || false, || async { None::<()> }).await;
        assert!(found.is_none());
        assert!(started.elapsed() < Duration::from_millis(100));
    }

    #[tokio::test]
    async fn wait_returns_the_value_once_a_start_provides_it() {
        let polls = AtomicUsize::new(0);
        let found = wait_for(
            SERVICE_WAIT,
            || true,
            || {
                let n = polls.fetch_add(1, Ordering::SeqCst);
                async move { (n >= 2).then_some(()) }
            },
        )
        .await;
        assert!(found.is_some());
    }

    #[tokio::test]
    async fn wait_gives_up_when_a_start_never_finishes() {
        let found = wait_for(Duration::from_millis(300), || true, || async { None::<()> }).await;
        assert!(found.is_none());
    }

    #[tokio::test]
    async fn wait_rechecks_after_the_start_stops() {
        let polls = AtomicUsize::new(0);
        let found = wait_for(
            SERVICE_WAIT,
            || false,
            || {
                let n = polls.fetch_add(1, Ordering::SeqCst);
                async move { (n >= 1).then_some(()) }
            },
        )
        .await;
        assert!(found.is_some());
    }

    #[tokio::test]
    async fn conductor_starting_clears_even_if_the_start_panics() {
        let task = tokio::spawn(async {
            let _starting = ConductorStarting::begin();
            assert!(CONDUCTOR_STARTING.load(Ordering::SeqCst));
            panic!("start failed");
        });
        assert!(task.await.is_err());
        assert!(!CONDUCTOR_STARTING.load(Ordering::SeqCst));
    }
}
