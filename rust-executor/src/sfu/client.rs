//! The executor side of the contract: [`SfuClient`] sends each
//! [`SfuRequest`] to the SFU service and publishes the service's events to
//! the executor's clients.
//!
//! The executor side owns what the service does not: the call policy (read
//! and written through [`config_store`]) and the ICE servers its callers use,
//! with TURN credentials of each member's own. RPC authorization stays in the
//! handlers (`api::sfu_ws`).
//!
//! The executor's own service runs in its process
//! ([`SfuTransport::InProcess`]), in a child process
//! ([`SfuTransport::Process`], `--sfu-process`), or on another executor
//! ([`SfuTransport::Remote`], `sfu_service_url`). The client also reaches
//! the services of other URLs ([`SfuClient::request_to`]), with one
//! connection per URL. The requests, replies and events are the same over
//! each transport.
//!
//! **The join gate.** One rule for every transport: the client asks the
//! caller's gate before it sends a join and again when the reply comes, and
//! leaves the new session when the gate no longer holds. The in-process
//! service also asks it under the room lock, so there a revoked join changes
//! nothing at all.

use std::collections::HashMap;
use std::num::NonZeroUsize;
use std::sync::{Arc, Mutex as StdMutex};

use lru::LruCache;
use once_cell::sync::OnceCell;

use super::config_store;
use super::contract::{
    SfuError, SfuEvent, SfuEventSink, SfuJoin, SfuJoinGate, SfuJoined, SfuNodeStatus, SfuReply,
    SfuRequest, SfuResult, SfuResume, SfuRoomRef, SfuSessionRef, SfuStartRoom,
};
use super::hub::{SfuHub, LOCAL_CONN};
use super::ice_servers::IceServerSetting;
use super::process::SfuProcess;
use super::remote::SfuRemote;
use super::service::SfuServiceConfig;
use super::statement::{now_ms, SfuAction, SfuSigner, SfuStatement, LOCAL_AUDIENCE};
use super::types::{CallSessionInfo, SfuConfig, SfuRoomInfo, SfuRoomKey, SfuRoomTarget};
use crate::events::Event;

static SFU_CLIENT: OnceCell<Arc<SfuClient>> = OnceCell::new();

/// The executor's SFU client, once the service has started.
pub fn get_sfu_client() -> Option<Arc<SfuClient>> {
    SFU_CLIENT.get().cloned()
}

/// How the client reaches a service.
#[derive(Clone)]
pub enum SfuTransport {
    /// The service runs in this process. Requests are method calls on its
    /// hub as [`LOCAL_CONN`], and the hub gives each event to
    /// [`publish_to_clients`], in order with the replies.
    InProcess(Arc<SfuHub>),
    /// The service runs in a child process ([`super::process`]). Requests
    /// and events cross its stdin and stdout, and the events go to
    /// [`publish_to_clients`] in order with the replies.
    Process(Arc<SfuProcess>),
    /// The service runs on another executor ([`super::remote`]). Requests
    /// and events cross one WebSocket, and the events go to
    /// [`publish_to_clients`] in order with the replies.
    Remote(Arc<SfuRemote>),
}

impl SfuTransport {
    /// Send `request` as it is. Only the in-process service can ask `gate`
    /// under its room lock.
    async fn raw(&self, request: SfuRequest, gate: SfuJoinGate) -> SfuResult {
        match self {
            SfuTransport::InProcess(hub) => hub.handle(LOCAL_CONN, request, gate).await,
            SfuTransport::Process(process) => process.request(request).await,
            SfuTransport::Remote(remote) => remote.request(request).await,
        }
    }
}

/// The caller of a join or a resume: its gate ([`SfuJoinGate`]) and the
/// signer of its agent, with which the client resumes the session after a
/// lost connection to a remote service.
#[derive(Clone)]
pub struct SfuCaller {
    pub authorised: SfuJoinGate,
    pub signer: SfuSigner,
}

/// The executor's handle on the SFU services.
pub struct SfuClient {
    /// The executor's own service.
    transport: SfuTransport,
    ice_servers: Vec<IceServerSetting>,
    /// The audience of the own service's join statements.
    audience: String,
    /// Where the events of every service go.
    events: SfuEventSink,
    /// One connection per service URL, opened on first use.
    remotes: StdMutex<HashMap<String, Arc<SfuRemote>>>,
    /// The keys of the rooms that the joins of this executor opened or
    /// joined, by service and room. The least recently used key goes first.
    room_keys: StdMutex<LruCache<(String, SfuRoomRef), SfuRoomKey>>,
    /// The service of each session that is not on the own service. The
    /// later requests about the session go there.
    placed: StdMutex<LruCache<SfuSessionRef, String>>,
    /// Held by a join without a room key, so that of two joins on this
    /// executor only one opens the room and the other uses its key.
    opening: tokio::sync::Mutex<()>,
}

/// How many room keys and placed sessions the client keeps.
const KEPT: NonZeroUsize = match NonZeroUsize::new(4096) {
    Some(kept) => kept,
    None => panic!("the limit is not zero"),
};

/// A join as the RPC handler asks for it. The client adds the room key and
/// the statement for the service that it sends the join to.
pub struct SfuCallJoin {
    pub room: SfuRoomRef,
    pub agent_did: String,
    pub device_id: String,
    pub session_key: String,
    pub sdp_offer: String,
    pub accept_redirect: bool,
    pub capacity: usize,
}

/// Publish one service event on the executor pubsub, to the agents it names.
pub fn publish_to_clients(event: SfuEvent) {
    let event = match &event {
        SfuEvent::Renegotiation(offer) => Event::sfu_renegotiation_offer(offer),
        SfuEvent::Data {
            message,
            recipients,
        } => Event::sfu_data(message, recipients.clone()),
        SfuEvent::Roster { roster, recipients } => {
            Event::sfu_room_roster(roster, recipients.clone())
        }
        SfuEvent::SessionReplaced(replaced) => Event::sfu_session_replaced(replaced),
        SfuEvent::Migrate(migrate) => Event::sfu_migrate(migrate),
    };
    crate::pubsub::get_global_pubsub_sync().publish_event(event);
}

impl SfuClient {
    /// Start the service in this process, with its events going to
    /// [`publish_to_clients`], and make the client the executor's. The
    /// service listens for other executors when `config.listen` is set.
    pub async fn start_in_process(
        config: SfuServiceConfig,
        ice_servers: Vec<IceServerSetting>,
    ) -> Result<Arc<SfuClient>, String> {
        let hub = SfuHub::launch(config, Arc::new(publish_to_clients)).await?;
        let audience = hub.audience().to_string();
        Ok(Self::install(Self::new(
            SfuTransport::InProcess(hub),
            ice_servers,
            audience,
        )))
    }

    /// Start the service in a child process, with its events going to
    /// [`publish_to_clients`], and make the client the executor's. Fails
    /// when the first child does not start.
    pub async fn start_process(
        config: SfuServiceConfig,
        ice_servers: Vec<IceServerSetting>,
    ) -> Result<Arc<SfuClient>, String> {
        let audience = config
            .listen
            .as_ref()
            .map(|listen| listen.public_url.clone())
            .unwrap_or_else(|| LOCAL_AUDIENCE.to_string());
        let process = SfuProcess::start(config, Arc::new(publish_to_clients)).await?;
        Ok(Self::install(Self::new(
            SfuTransport::Process(process),
            ice_servers,
            audience,
        )))
    }

    /// Use the SFU service of another executor at `url`, run none here, and
    /// make the client the executor's. The connection opens on the first
    /// request.
    pub fn start_remote(url: &str, ice_servers: Vec<IceServerSetting>) -> Arc<SfuClient> {
        let events: SfuEventSink = Arc::new(publish_to_clients);
        let remote = SfuRemote::new(url, events);
        Self::install(Self::new(
            SfuTransport::Remote(remote),
            ice_servers,
            url.to_string(),
        ))
    }

    fn new(transport: SfuTransport, ice_servers: Vec<IceServerSetting>, audience: String) -> Self {
        let mut remotes = HashMap::new();
        if let SfuTransport::Remote(remote) = &transport {
            remotes.insert(remote.url().to_string(), remote.clone());
        }
        SfuClient {
            transport,
            ice_servers,
            audience,
            events: Arc::new(publish_to_clients),
            remotes: StdMutex::new(remotes),
            room_keys: StdMutex::new(LruCache::new(KEPT)),
            placed: StdMutex::new(LruCache::new(KEPT)),
            opening: tokio::sync::Mutex::new(()),
        }
    }

    fn install(client: SfuClient) -> Arc<SfuClient> {
        let client = Arc::new(client);
        let _ = SFU_CLIENT.set(client.clone());
        client
    }

    /// The audience a join or resume statement for the executor's own
    /// service names: the service's public URL, or [`LOCAL_AUDIENCE`] for a
    /// service no other executor reaches.
    pub fn audience(&self) -> &str {
        &self.audience
    }

    /// Send `request` to the executor's own service for `caller`.
    pub async fn request(&self, request: SfuRequest, caller: &SfuCaller) -> SfuResult {
        self.on(self.transport.clone(), request, Some(caller)).await
    }

    /// Send `request` to the service at `url`, over the one connection of
    /// this executor to that URL: the executor's own service when `url` is
    /// its audience, else a connection the client opens on first use and
    /// keeps. The statement of a join or resume names `url` as its audience.
    pub async fn request_to(
        &self,
        url: &str,
        request: SfuRequest,
        caller: Option<&SfuCaller>,
    ) -> SfuResult {
        let transport = if url == self.audience {
            self.transport.clone()
        } else {
            SfuTransport::Remote(self.remote(url))
        };
        self.on(transport, request, caller).await
    }

    /// Send a request to the executor's own service without a caller: no
    /// gate, and a session it makes on a remote service is not resumed
    /// after a lost connection.
    pub async fn send(&self, request: SfuRequest) -> SfuResult {
        self.on(self.transport.clone(), request, None).await
    }

    /// The service of a room target, as this executor reaches it: the own
    /// service without a target, the target's URL, or the own service when
    /// the target is a local-only service of this executor. A local-only
    /// service of another executor is [`SfuError::Unreachable`].
    fn service_of(
        &self,
        target: Option<&SfuRoomTarget>,
        executor: &str,
    ) -> Result<String, SfuError> {
        match target {
            None => Ok(self.audience.clone()),
            Some(SfuRoomTarget { url: Some(url), .. }) => Ok(url.clone()),
            Some(target) if target.executor == executor => Ok(self.audience.clone()),
            Some(target) => Err(SfuError::Unreachable(format!(
                "The SFU service of executor {} takes no joins from other executors",
                target.executor
            ))),
        }
    }

    /// The key of `room` on `service` that this executor holds.
    fn room_key(&self, service: &str, room: &SfuRoomRef) -> Option<SfuRoomKey> {
        self.room_keys
            .lock()
            .expect("room keys poisoned")
            .get(&(service.to_string(), room.clone()))
            .cloned()
    }

    fn keep_room_key(&self, service: &str, room: &SfuRoomRef, key: SfuRoomKey) {
        self.room_keys
            .lock()
            .expect("room keys poisoned")
            .put((service.to_string(), room.clone()), key);
    }

    fn drop_room_key(&self, service: &str, room: &SfuRoomRef) {
        self.room_keys
            .lock()
            .expect("room keys poisoned")
            .pop(&(service.to_string(), room.clone()));
    }

    /// The service that `session` lives on: the one its join or resume went
    /// to, else the own service.
    fn service_for(&self, session: &SfuSessionRef) -> String {
        self.placed
            .lock()
            .expect("placed sessions poisoned")
            .get(session)
            .cloned()
            .unwrap_or_else(|| self.audience.clone())
    }

    /// Record that `session` lives on `service`. The own service needs no
    /// entry.
    fn place(&self, session: SfuSessionRef, service: &str) {
        let mut placed = self.placed.lock().expect("placed sessions poisoned");
        if service == self.audience {
            placed.pop(&session);
        } else {
            placed.put(session, service.to_string());
        }
    }

    fn unplace(&self, session: &SfuSessionRef) {
        self.placed
            .lock()
            .expect("placed sessions poisoned")
            .pop(session);
    }

    /// Join a call for `caller`: in the room of `target` on its service, or
    /// without a target in the room on the own service. `executor` is the
    /// DID of this executor.
    ///
    /// The join gives the room key of the target, else the key this
    /// executor holds for the room. A join without a key opens the room and
    /// gets its key. When the key that this executor holds is of a room that
    /// closed, the join opens the room again. The answer names the room as
    /// a target, which a member on another executor joins with.
    pub async fn join(
        &self,
        join: SfuCallJoin,
        target: Option<&SfuRoomTarget>,
        executor: &str,
        caller: &SfuCaller,
    ) -> Result<CallSessionInfo, SfuError> {
        let service = self.service_of(target, executor)?;
        let joined = match target.map(|target| target.room_key.clone()) {
            Some(key) => self.join_on(&service, &join, Some(key), caller).await?,
            None => match self.room_key(&service, &join.room) {
                Some(key) => match self.join_on(&service, &join, Some(key), caller).await {
                    Err(SfuError::UnknownRoom(_)) => {
                        self.drop_room_key(&service, &join.room);
                        self.open(&service, &join, caller).await?
                    }
                    other => other?,
                },
                None => self.open(&service, &join, caller).await?,
            },
        };
        let SfuJoined {
            mut session,
            room_key,
        } = joined;
        if session.participant_id.is_empty() {
            return Ok(session);
        }
        let room_key = room_key.ok_or_else(|| {
            SfuError::Failed("The SFU service answered a join without the room key".into())
        })?;
        self.keep_room_key(&service, &join.room, room_key.clone());
        self.place(
            SfuSessionRef {
                room: join.room,
                agent_did: join.agent_did,
                participant_id: session.participant_id.clone(),
            },
            &service,
        );
        session.room = Some(SfuRoomTarget {
            url: (service != LOCAL_AUDIENCE).then_some(service),
            executor: target
                .map(|target| target.executor.clone())
                .unwrap_or_else(|| executor.to_string()),
            room_key,
        });
        Ok(session)
    }

    /// A join without a target and without a key this executor holds. The
    /// lock makes a second such join wait, and then use the key of the
    /// first.
    async fn open(
        &self,
        service: &str,
        join: &SfuCallJoin,
        caller: &SfuCaller,
    ) -> Result<SfuJoined, SfuError> {
        let _opening = self.opening.lock().await;
        let key = self.room_key(service, &join.room);
        let joined = self.join_on(service, join, key, caller).await?;
        if let Some(key) = &joined.room_key {
            self.keep_room_key(service, &join.room, key.clone());
        }
        Ok(joined)
    }

    /// Send `join` with `room_key` to `service`, signed for that service.
    async fn join_on(
        &self,
        service: &str,
        join: &SfuCallJoin,
        room_key: Option<SfuRoomKey>,
        caller: &SfuCaller,
    ) -> Result<SfuJoined, SfuError> {
        let proof = SfuStatement::new(
            SfuAction::Join,
            &join.room,
            &join.agent_did,
            &join.session_key,
            service,
        )
        .sign(&caller.signer, now_ms())?;
        let request = SfuRequest::Join(SfuJoin {
            room: join.room.clone(),
            agent_did: join.agent_did.clone(),
            device_id: join.device_id.clone(),
            session_key: join.session_key.clone(),
            sdp_offer: join.sdp_offer.clone(),
            accept_redirect: join.accept_redirect,
            capacity: join.capacity,
            proof,
            room_key,
        });
        match self.request_to(service, request, Some(caller)).await? {
            SfuReply::Session(joined) => Ok(joined),
            other => Err(unexpected("join", &other)),
        }
    }

    /// Resume `session` for `caller` on the service it lives on: the one
    /// its join went to on this executor, else the service of `target`,
    /// else the own service.
    pub async fn resume(
        &self,
        session: SfuSessionRef,
        target: Option<&SfuRoomTarget>,
        executor: &str,
        caller: &SfuCaller,
    ) -> SfuResult {
        let placed = self
            .placed
            .lock()
            .expect("placed sessions poisoned")
            .get(&session)
            .cloned();
        let service = match placed {
            Some(service) => service,
            None => self.service_of(target, executor)?,
        };
        let proof = SfuStatement::new(
            SfuAction::Resume,
            &session.room,
            &session.agent_did,
            &session.participant_id,
            &service,
        )
        .sign(&caller.signer, now_ms())?;
        let result = self
            .request_to(
                &service,
                SfuRequest::Resume(SfuResume {
                    session: session.clone(),
                    proof,
                }),
                Some(caller),
            )
            .await;
        match &result {
            Ok(SfuReply::Resume(reply)) if reply.listed => self.place(session, &service),
            Ok(_) => self.unplace(&session),
            Err(_) => {}
        }
        result
    }

    /// Send a request about one session (answer, ICE, quality, data,
    /// leave) to the service the session lives on. A request about no
    /// session goes to the own service.
    pub async fn send_session(&self, request: SfuRequest) -> SfuResult {
        let session = request.session().cloned();
        let service = session
            .as_ref()
            .map(|session| self.service_for(session))
            .unwrap_or_else(|| self.audience.clone());
        let leave = matches!(request, SfuRequest::Leave(_));
        let result = self.request_to(&service, request, None).await;
        if let (true, Some(session), Ok(_)) = (leave, &session, &result) {
            self.unplace(session);
        }
        result
    }

    /// Open a room on the own service before anybody joins it. The client
    /// keeps the key when this request opened the room, so the joins of
    /// this executor use it.
    pub async fn start_room(&self, start: SfuStartRoom) -> Result<SfuRoomInfo, SfuError> {
        let room = start.room.clone();
        match self.send(SfuRequest::StartRoom(start)).await? {
            SfuReply::Room(started) => {
                if let Some(key) = started.room_key {
                    self.keep_room_key(&self.audience, &room, key);
                }
                Ok(started.room)
            }
            other => Err(unexpected("startRoom", &other)),
        }
    }

    /// The connection to `url`, made on first use.
    fn remote(&self, url: &str) -> Arc<SfuRemote> {
        self.remotes
            .lock()
            .expect("remotes poisoned")
            .entry(url.to_string())
            .or_insert_with(|| SfuRemote::new(url, self.events.clone()))
            .clone()
    }

    /// Send `request` over `transport` with the gate rule: a join asks the
    /// caller's gate before it is sent and again on the reply, and leaves
    /// the new session when the gate no longer holds. On a remote service
    /// the client also keeps the list of sessions to resume.
    async fn on(
        &self,
        transport: SfuTransport,
        request: SfuRequest,
        caller: Option<&SfuCaller>,
    ) -> SfuResult {
        let gate: SfuJoinGate = caller
            .map(|caller| caller.authorised.clone())
            .unwrap_or_else(|| Arc::new(|| true));
        match request {
            SfuRequest::Join(join) => {
                if !gate() {
                    return Err(SfuError::caller_revoked());
                }
                let signer = caller.map(|caller| caller.signer.clone());
                // The join and the leave that may follow it run on a task of
                // their own, so a caller that goes away cannot leave a
                // session of a revoked caller in the room.
                tokio::spawn(async move {
                    let room = join.room.clone();
                    let agent_did = join.agent_did.clone();
                    let reply = transport.raw(SfuRequest::Join(join), gate.clone()).await?;
                    let SfuReply::Session(joined) = &reply else {
                        return Ok(reply);
                    };
                    if joined.session.participant_id.is_empty() {
                        return Ok(reply);
                    }
                    let session = SfuSessionRef {
                        room,
                        agent_did,
                        participant_id: joined.session.participant_id.clone(),
                    };
                    if !gate() {
                        let left = transport
                            .raw(SfuRequest::Leave(session), Arc::new(|| true))
                            .await;
                        if let Err(e) = left {
                            log::warn!("SFU: could not leave the session of a revoked caller: {e}");
                        }
                        return Err(SfuError::caller_revoked());
                    }
                    if let (SfuTransport::Remote(remote), Some(signer)) = (&transport, signer) {
                        remote.remember(session, signer);
                    }
                    Ok(reply)
                })
                .await
                .unwrap_or_else(|e| Err(SfuError::Failed(format!("The join failed: {e}"))))
            }
            SfuRequest::Resume(resume) => {
                let session = resume.session.clone();
                let result = transport.raw(SfuRequest::Resume(resume), gate).await;
                if let SfuTransport::Remote(remote) = &transport {
                    match &result {
                        Ok(SfuReply::Resume(reply)) if reply.listed => {
                            if let Some(caller) = caller {
                                remote.remember(session, caller.signer.clone());
                            }
                        }
                        Ok(_) | Err(SfuError::Forbidden(_)) | Err(SfuError::Unauthorized(_)) => {
                            remote.forget(&session.participant_id)
                        }
                        Err(_) => {}
                    }
                }
                result
            }
            SfuRequest::Leave(session) => {
                let pid = session.participant_id.clone();
                let result = transport.raw(SfuRequest::Leave(session), gate).await;
                if let (SfuTransport::Remote(remote), Ok(_)) = (&transport, &result) {
                    remote.forget(&pid);
                }
                result
            }
            other => transport.raw(other, gate).await,
        }
    }

    /// The service's node status.
    pub async fn status(&self) -> Result<SfuNodeStatus, SfuError> {
        match self.send(SfuRequest::Status).await? {
            SfuReply::Status(status) => Ok(status),
            other => Err(unexpected("status", &other)),
        }
    }

    /// The neighbourhood's call config for `member`: its policy (`mode`,
    /// `maxMeshParticipants`) from its links, the SFU nodes and capacity
    /// from the service, and the ICE servers of this executor, with TURN
    /// credentials of `member`'s own where an entry has a shared secret.
    pub async fn get_config(
        &self,
        neighbourhood_url: &str,
        member: &str,
    ) -> Result<SfuConfig, String> {
        let policy = config_store::read_policy(neighbourhood_url).await;
        let status = self.status().await.map_err(|e| e.to_string())?;
        let now = std::time::SystemTime::now();
        Ok(SfuConfig {
            max_participants_per_node: Some(status.max_participants_per_node),
            sfu_peers: status.cascade_peers,
            preferred_sfu_did: status.preferred_node,
            ice_servers: self
                .ice_servers
                .iter()
                .map(|server| server.for_member(member, now))
                .collect(),
            ..policy.into_config()
        })
    }

    /// Validate `config` and store its policy in the neighbourhood as a link
    /// signed by `context`, replacing the one `context` stored before. The
    /// caller checks that `context` is the creator.
    pub async fn set_config(
        &self,
        neighbourhood_url: &str,
        config: SfuConfig,
        context: &crate::agent::AgentContext,
    ) -> Result<(), String> {
        let policy = config_store::call_policy(config)?;
        config_store::write_policy(neighbourhood_url, &policy, context).await
    }

    /// The SFU node a client of this executor reaches under the
    /// neighbourhood's mode: this node itself for `designated`, the
    /// `"gateway"` sentinel for `gateway`, none otherwise.
    /// Errors as [`Self::get_config`] does when the policy cannot be read: a
    /// peer answered on a failed check could send a call to the wrong place.
    pub async fn sfu_peer_for_neighbourhood(
        &self,
        neighbourhood_url: &str,
    ) -> Result<Option<String>, String> {
        let policy = config_store::read_policy(neighbourhood_url).await;
        Ok(match policy.mode.as_str() {
            "designated" => Some(self.status().await.map_err(|e| e.to_string())?.node_did),
            "gateway" => Some("gateway".to_string()), // Sentinel — caller resolves gateway DID
            _ => None,
        })
    }

    /// The SFU nodes under the neighbourhood's mode: for `cascaded`, this
    /// node and its configured cascade peers. Errors as [`Self::get_config`]
    /// does.
    pub async fn sfu_peers_for_neighbourhood(
        &self,
        neighbourhood_url: &str,
    ) -> Result<Vec<String>, String> {
        let policy = config_store::read_policy(neighbourhood_url).await;
        let node = || async { self.status().await.map_err(|e| e.to_string()) };
        Ok(match policy.mode.as_str() {
            "cascaded" => {
                let status = node().await?;
                std::iter::once(status.node_did)
                    .chain(status.cascade_peers)
                    .collect()
            }
            "designated" => vec![node().await?.node_did],
            "gateway" => vec!["gateway".to_string()],
            _ => vec![],
        })
    }
}

/// A reply of the wrong kind: the service broke the contract.
fn unexpected(request: &str, reply: &SfuReply) -> SfuError {
    SfuError::Failed(format!(
        "The SFU service answered {} with {:?}",
        request, reply
    ))
}

#[cfg(test)]
impl SfuClient {
    /// The client the RPC handlers see, on a service of the tests. Set once;
    /// a later test reuses it. The suite runs with `--test-threads=1`.
    pub(crate) async fn install_for_rpc_tests() -> Arc<SfuClient> {
        if let Some(existing) = get_sfu_client() {
            return existing;
        }
        let hub = SfuHub::for_tests(
            Arc::new(publish_to_clients),
            LOCAL_AUDIENCE,
            super::hub::RESUME_WINDOW,
        )
        .await;
        let client = Arc::new(SfuClient::for_tests(hub, vec![]));
        let _ = SFU_CLIENT.set(client.clone());
        get_sfu_client().unwrap_or(client)
    }

    /// A client of a test's own on `hub`. Not installed in the global slot.
    pub(crate) fn for_tests(hub: Arc<SfuHub>, ice_servers: Vec<IceServerSetting>) -> Self {
        let audience = hub.audience().to_string();
        Self::new(SfuTransport::InProcess(hub), ice_servers, audience)
    }

    /// A client of a test's own on a service in `process`. Not installed in
    /// the global slot.
    pub(crate) fn for_process_tests(process: Arc<SfuProcess>) -> Self {
        Self::new(
            SfuTransport::Process(process),
            vec![],
            LOCAL_AUDIENCE.to_string(),
        )
    }

    /// A client of a test's own whose service is the one at `url`, with its
    /// events going to `events`. Not installed in the global slot.
    pub(crate) fn for_remote_tests(url: &str, events: SfuEventSink) -> Self {
        let mut client = Self::new(
            SfuTransport::Remote(SfuRemote::new(url, events.clone())),
            vec![],
            url.to_string(),
        );
        client.events = events;
        client
    }

    /// The connection to `url`, when the client opened one.
    pub(crate) fn remote_for(&self, url: &str) -> Option<Arc<SfuRemote>> {
        self.remotes.lock().unwrap().get(url).cloned()
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::sfu::contract::{SfuJoin, SfuResume, SfuRoomRef};
    use crate::sfu::hub::RESUME_WINDOW;
    use crate::sfu::listener::{self, SfuListenConfig};
    use crate::sfu::statement::tests::{proof_for, signer_of};
    use crate::sfu::statement::SfuAction;
    use crate::sfu::types::SfuRefusal;
    use tokio::sync::mpsc;

    pub(crate) fn room(name: &str) -> SfuRoomRef {
        SfuRoomRef {
            neighbourhood_url: "neighbourhood://client".into(),
            room_name: name.into(),
        }
    }

    /// `agent`'s join of `room` with session key `key`, signed for
    /// `audience`.
    pub(crate) fn signed_join(
        agent: &Arc<TestSigner>,
        room: &SfuRoomRef,
        key: &str,
        audience: &str,
    ) -> SfuRequest {
        SfuRequest::Join(SfuJoin {
            room: room.clone(),
            agent_did: agent.did.clone(),
            device_id: "laptop".into(),
            session_key: key.into(),
            sdp_offer: offer(),
            accept_redirect: false,
            capacity: 8,
            proof: proof_for(agent, SfuAction::Join, room, key, audience),
            room_key: None,
        })
    }

    /// `request` with the key of its room on `hub` while the room is open,
    /// as an executor that holds the key sends it.
    pub(crate) async fn keyed(hub: &SfuHub, request: SfuRequest) -> SfuRequest {
        match request {
            SfuRequest::Join(join) => SfuRequest::Join(SfuJoin {
                room_key: hub.service().room_key_of(&join.room).await,
                ..join
            }),
            other => other,
        }
    }

    /// `agent`'s resume of session `pid` in `room`, signed for `audience`.
    pub(crate) fn signed_resume(
        agent: &Arc<TestSigner>,
        room: &SfuRoomRef,
        pid: &str,
        audience: &str,
    ) -> SfuRequest {
        SfuRequest::Resume(SfuResume {
            session: SfuSessionRef {
                room: room.clone(),
                agent_did: agent.did.clone(),
                participant_id: pid.into(),
            },
            proof: proof_for(agent, SfuAction::Resume, room, pid, audience),
        })
    }

    pub(crate) fn caller_of(agent: &Arc<TestSigner>) -> SfuCaller {
        SfuCaller {
            authorised: Arc::new(|| true),
            signer: signer_of(agent),
        }
    }

    /// A sink that sends each event to the returned receiver.
    pub(crate) fn channel_sink() -> (SfuEventSink, mpsc::UnboundedReceiver<SfuEvent>) {
        let (tx, rx) = mpsc::unbounded_channel();
        (
            Arc::new(move |event| {
                let _ = tx.send(event);
            }),
            rx,
        )
    }

    /// The next roster in `events` that names `recipient`, as its sorted
    /// participant ids.
    pub(crate) async fn next_roster(
        events: &mut mpsc::UnboundedReceiver<SfuEvent>,
        recipient: &str,
    ) -> Vec<String> {
        loop {
            let event = events.recv().await.expect("the sink is open");
            if let SfuEvent::Roster { roster, recipients } = event {
                if recipients.iter().any(|r| r == recipient) {
                    let mut pids: Vec<String> = roster
                        .participants
                        .iter()
                        .map(|p| p.participant_id.clone())
                        .collect();
                    pids.sort();
                    return pids;
                }
            }
        }
    }

    pub(crate) fn session_of(reply: SfuReply) -> String {
        match reply {
            SfuReply::Session(joined) => joined.session.participant_id,
            other => panic!("a join is answered with a session, not {other:?}"),
        }
    }

    /// A service on another executor, listening on a free local port; its
    /// URL is its audience.
    pub(crate) async fn listening_hub(
        local: SfuEventSink,
        window: std::time::Duration,
    ) -> (Arc<SfuHub>, String) {
        let socket = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!("ws://{}", socket.local_addr().unwrap());
        let hub = SfuHub::for_tests(local, &url, window).await;
        let config = SfuListenConfig {
            address: String::new(),
            public_url: url.clone(),
            tls: None,
        };
        listener::serve(hub.clone(), socket, &config).await.unwrap();
        (hub, url)
    }

    /// A browser's offer: one audio section, as a caller sends to join.
    pub(crate) fn offer() -> String {
        let mut caller = str0m::Rtc::builder().build(std::time::Instant::now());
        let mut change = caller.sdp_api();
        change.add_media(
            str0m::media::MediaKind::Audio,
            str0m::media::Direction::SendRecv,
            None,
            None,
            None,
        );
        serde_json::to_string(&change.apply().unwrap().0).unwrap()
    }

    /// The in-process service answers a signed join with a session, and the
    /// roster event of that join goes to the sink with the joiner as its
    /// recipient, before the reply.
    #[tokio::test]
    async fn an_in_process_join_is_answered_and_its_roster_goes_to_the_joiner() {
        let (sink, mut events) = channel_sink();
        let hub = SfuHub::for_tests(sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let client = SfuClient::for_tests(hub.clone(), vec![]);
        let alice = Arc::new(TestSigner::generate());
        let room = room("contract-join");

        let reply = client
            .request(
                signed_join(&alice, &room, "key-1", client.audience()),
                &caller_of(&alice),
            )
            .await
            .unwrap();
        let SfuReply::Session(SfuJoined { session, room_key }) = reply else {
            panic!("a join is answered with a session, not {reply:?}");
        };
        // The join opened the room, so it got the room's key.
        assert_eq!(room_key, hub.service().room_key_of(&room).await);
        assert!(room_key.is_some());
        assert_eq!(session.neighbourhood_url, room.neighbourhood_url);
        assert!(!session.participant_id.is_empty());
        assert!(!session.sdp_answer.is_empty());

        // The service sends the roster before it answers the join.
        let SfuEvent::Roster { roster, recipients } = events.try_recv().unwrap() else {
            panic!("the first event of a join is its roster");
        };
        assert_eq!(recipients, vec![alice.did.clone()]);
        assert_eq!(
            roster
                .participants
                .iter()
                .map(|p| p.participant_id.clone())
                .collect::<Vec<_>>(),
            vec![session.participant_id.clone()]
        );

        // A join signed for another service is refused.
        let refused = client
            .request(
                signed_join(&alice, &room, "key-2", "wss://other.example"),
                &caller_of(&alice),
            )
            .await
            .unwrap_err();
        assert_eq!(refused.status_code(), 401, "{refused}");

        // A capacity past the limit is refused and changes nothing.
        let refused = client
            .send(SfuRequest::StartRoom(crate::sfu::contract::SfuStartRoom {
                room: SfuRoomRef {
                    neighbourhood_url: "neighbourhood://contract-join".into(),
                    room_name: "too-big".into(),
                },
                capacity: crate::sfu::MAX_ROOM_CAPACITY + 1,
            }))
            .await
            .unwrap_err();
        assert_eq!(refused.status_code(), 500, "{refused}");
        let SfuReply::Rooms(rooms) = client.send(SfuRequest::ListRooms).await.unwrap() else {
            panic!("listRooms is answered with rooms");
        };
        assert_eq!(rooms.len(), 1);
        hub.service().shutdown().await;
    }

    /// The gate rule: a join of a caller revoked before it is sent never
    /// reaches the service, and one revoked while it runs keeps no session.
    #[tokio::test]
    async fn a_revoked_caller_keeps_no_session() {
        let (sink, _events) = channel_sink();
        let hub = SfuHub::for_tests(sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let client = SfuClient::for_tests(hub.clone(), vec![]);
        let alice = Arc::new(TestSigner::generate());
        let room = room("revoked");

        let revoked = SfuCaller {
            authorised: Arc::new(|| false),
            signer: signer_of(&alice),
        };
        let refused = client
            .request(
                signed_join(&alice, &room, "key-1", LOCAL_AUDIENCE),
                &revoked,
            )
            .await
            .unwrap_err();
        assert_eq!(refused, SfuError::caller_revoked());
        let SfuReply::Rooms(rooms) = client.send(SfuRequest::ListRooms).await.unwrap() else {
            panic!("listRooms is answered with rooms");
        };
        assert!(rooms.is_empty(), "{rooms:?}");

        // Revoked after the first ask: the service refuses under its lock,
        // or the client leaves on the reply. Either way no session stays.
        let asks = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let revoked_later = SfuCaller {
            authorised: {
                let asks = asks.clone();
                Arc::new(move || asks.fetch_add(1, std::sync::atomic::Ordering::SeqCst) == 0)
            },
            signer: signer_of(&alice),
        };
        let refused = client
            .request(
                signed_join(&alice, &room, "key-2", LOCAL_AUDIENCE),
                &revoked_later,
            )
            .await
            .unwrap_err();
        assert_eq!(refused, SfuError::caller_revoked());
        assert!(hub.owned_by(LOCAL_CONN).is_empty());
        hub.service().shutdown().await;
    }

    /// `request_to` keeps one connection per URL: a second request reuses
    /// it. When the connection drops, the client opens it again and resumes
    /// its session there, and the service sends the roster again.
    #[tokio::test]
    async fn request_to_keeps_one_connection_per_url_and_reconnects() {
        let (service_sink, _service_events) = channel_sink();
        let (remote_hub, url) = listening_hub(service_sink, RESUME_WINDOW).await;
        let (local_sink, _local_events) = channel_sink();
        let local_hub = SfuHub::for_tests(local_sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let (sink, mut events) = channel_sink();
        let mut client = SfuClient::for_tests(local_hub.clone(), vec![]);
        client.events = sink;
        let alice = Arc::new(TestSigner::generate());
        let room = room("remote");

        assert!(client.remote_for(&url).is_none());
        let pid = session_of(
            client
                .request_to(
                    &url,
                    signed_join(&alice, &room, "key-1", &url),
                    Some(&caller_of(&alice)),
                )
                .await
                .unwrap(),
        );
        // The roster came before the reply, over the same connection.
        assert_eq!(
            events.try_recv().ok().map(|e| e.recipients()),
            Some(vec![alice.did.clone()])
        );
        client
            .request_to(&url, SfuRequest::Status, None)
            .await
            .unwrap();
        let remote = client.remote_for(&url).unwrap();
        assert_eq!(remote.opened(), 1);
        assert_eq!(remote_hub.owned_by(1), vec![pid.clone()]);
        // The executor's own service did not see the session.
        assert!(local_hub.owned_by(LOCAL_CONN).is_empty());

        remote.drop_link().await;
        assert_eq!(
            next_roster(&mut events, &alice.did).await,
            vec![pid.clone()]
        );
        assert_eq!(remote.opened(), 2);
        assert!(remote_hub.owned_by(1).is_empty());
        assert_eq!(remote_hub.owned_by(2), vec![pid.clone()]);

        // A leave over the new connection ends the session.
        client
            .request_to(
                &url,
                SfuRequest::Leave(SfuSessionRef {
                    room: room.clone(),
                    agent_did: alice.did.clone(),
                    participant_id: pid.clone(),
                }),
                None,
            )
            .await
            .unwrap();
        assert!(remote_hub.owned_by(2).is_empty());
        assert_eq!(remote.opened(), 2);
        remote_hub.service().shutdown().await;
        local_hub.service().shutdown().await;
    }

    /// A client whose own service is remote sends its own requests there,
    /// and `request_to` of that URL uses the same connection.
    #[tokio::test]
    async fn a_remote_service_is_the_clients_own() {
        let (service_sink, _service_events) = channel_sink();
        let (remote_hub, url) = listening_hub(service_sink, RESUME_WINDOW).await;
        let (sink, mut events) = channel_sink();
        let client = SfuClient::for_remote_tests(&url, sink);
        let alice = Arc::new(TestSigner::generate());
        let room = room("own-remote");

        assert_eq!(client.audience(), url);
        let pid = session_of(
            client
                .request(
                    signed_join(&alice, &room, "key-1", client.audience()),
                    &caller_of(&alice),
                )
                .await
                .unwrap(),
        );
        assert_eq!(
            next_roster(&mut events, &alice.did).await,
            vec![pid.clone()]
        );
        let resumed = client
            .request_to(
                &url,
                signed_resume(&alice, &room, &pid, &url),
                Some(&caller_of(&alice)),
            )
            .await
            .unwrap();
        assert!(
            matches!(resumed, SfuReply::Resume(ref r) if r.listed),
            "{resumed:?}"
        );
        assert_eq!(client.remote_for(&url).unwrap().opened(), 1);
        assert_eq!(remote_hub.owned_by(1), vec![pid]);
        remote_hub.service().shutdown().await;
    }

    /// `agent`'s join of `room` with session key `key`, as `sfu.callJoin`
    /// gives it to [`SfuClient::join`].
    pub(crate) fn call_join(agent: &Arc<TestSigner>, room: &SfuRoomRef, key: &str) -> SfuCallJoin {
        SfuCallJoin {
            room: room.clone(),
            agent_did: agent.did.clone(),
            device_id: "laptop".into(),
            session_key: key.into(),
            sdp_offer: offer(),
            accept_redirect: false,
            capacity: 8,
        }
    }

    /// The rooms of the service of `hub`, as `(room name, sessions)`.
    async fn rooms_on(hub: &SfuHub) -> Vec<(String, usize)> {
        hub.service()
            .list_rooms()
            .await
            .into_iter()
            .map(|room| (room.room_name, room.participant_count))
            .collect()
    }

    /// A join without a target opens the room on the own service and names
    /// it as a target with the room's key. A second join on the same
    /// executor needs no target: the executor holds the key. A target with
    /// a wrong key is refused with `bad-room-key`, and the target of a
    /// local-only service on another executor with `sfu-unreachable`.
    #[tokio::test]
    async fn a_join_without_a_target_opens_the_room_and_names_its_target() {
        let (sink, _events) = channel_sink();
        let hub = SfuHub::for_tests(sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let client = SfuClient::for_tests(hub.clone(), vec![]);
        let (alice, bob, carol) = (
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
        );
        let room = room("target-own");

        let first = client
            .join(
                call_join(&alice, &room, "a"),
                None,
                "did:exec:a",
                &caller_of(&alice),
            )
            .await
            .unwrap();
        let target = first.room.clone().expect("a join names its room");
        assert_eq!(target.url, None, "a local-only service has no URL");
        assert_eq!(target.executor, "did:exec:a");
        assert_eq!(
            Some(target.room_key.clone()),
            hub.service().room_key_of(&room).await
        );

        let second = client
            .join(
                call_join(&bob, &room, "b"),
                None,
                "did:exec:a",
                &caller_of(&bob),
            )
            .await
            .unwrap();
        assert_eq!(second.room, Some(target.clone()));
        assert_eq!(rooms_on(&hub).await, vec![("target-own".to_string(), 2)]);

        let wrong = SfuRoomTarget {
            room_key: SfuRoomKey::random(),
            ..target.clone()
        };
        let refused = client
            .join(
                call_join(&carol, &room, "c"),
                Some(&wrong),
                "did:exec:a",
                &caller_of(&carol),
            )
            .await
            .unwrap_err();
        assert_eq!(refused.refusal(), Some(SfuRefusal::BadRoomKey), "{refused}");

        let refused = client
            .join(
                call_join(&carol, &room, "c"),
                Some(&target),
                "did:exec:b",
                &caller_of(&carol),
            )
            .await
            .unwrap_err();
        assert_eq!(
            refused.refusal(),
            Some(SfuRefusal::SfuUnreachable),
            "{refused}"
        );
        assert_eq!(
            rooms_on(&hub).await,
            vec![("target-own".to_string(), 2)],
            "a refused join added a session"
        );
        hub.service().shutdown().await;
    }

    /// A target with a URL sends the join to that service, not the own one,
    /// and the later requests of the session go there too: a resume
    /// without a target, and a leave.
    #[tokio::test]
    async fn a_target_routes_the_join_and_the_session_to_its_service() {
        let (service_sink, _service_events) = channel_sink();
        let (remote_hub, url) = listening_hub(service_sink, RESUME_WINDOW).await;
        // Executor B uses the service at `url` as its own.
        let (b_sink, _b_events) = channel_sink();
        let b = SfuClient::for_remote_tests(&url, b_sink);
        // Executor A has a service of its own in its process.
        let (a_sink, _a_events) = channel_sink();
        let a_hub = SfuHub::for_tests(a_sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let a = SfuClient::for_tests(a_hub.clone(), vec![]);
        let (alice, carol) = (
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
        );
        let room = room("target-remote");

        let opened = b
            .join(
                call_join(&alice, &room, "a"),
                None,
                "did:exec:b",
                &caller_of(&alice),
            )
            .await
            .unwrap();
        let target = opened.room.clone().unwrap();
        assert_eq!(target.url.as_deref(), Some(url.as_str()));
        assert_eq!(target.executor, "did:exec:b");

        let joined = a
            .join(
                call_join(&carol, &room, "c"),
                Some(&target),
                "did:exec:a",
                &caller_of(&carol),
            )
            .await
            .unwrap();
        assert_eq!(joined.room, Some(target.clone()));
        assert_eq!(
            rooms_on(&remote_hub).await,
            vec![("target-remote".to_string(), 2)]
        );
        assert!(
            rooms_on(&a_hub).await.is_empty(),
            "the join went to the own service"
        );

        let session = SfuSessionRef {
            room: room.clone(),
            agent_did: carol.did.clone(),
            participant_id: joined.participant_id.clone(),
        };
        let resumed = a
            .resume(session.clone(), None, "did:exec:a", &caller_of(&carol))
            .await
            .unwrap();
        assert!(
            matches!(resumed, SfuReply::Resume(ref r) if r.listed),
            "the resume did not reach the service of the session: {resumed:?}"
        );
        let left = a.send_session(SfuRequest::Leave(session)).await.unwrap();
        assert!(matches!(left, SfuReply::Done(true)), "{left:?}");
        assert_eq!(
            rooms_on(&remote_hub).await,
            vec![("target-remote".to_string(), 1)]
        );
        remote_hub.service().shutdown().await;
        a_hub.service().shutdown().await;
    }

    /// The key that an executor holds is of a room that closed: a join
    /// without a target opens the room again with a new key. A join with
    /// the old target is refused with `unknown-room`.
    #[tokio::test]
    async fn a_join_with_the_key_of_a_closed_room_opens_it_again() {
        let (sink, _events) = channel_sink();
        let hub = SfuHub::for_tests(sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let client = SfuClient::for_tests(hub.clone(), vec![]);
        let (alice, bob) = (
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
        );
        let room = room("reopened");

        let old = client
            .join(
                call_join(&alice, &room, "a"),
                None,
                "did:exec:a",
                &caller_of(&alice),
            )
            .await
            .unwrap()
            .room
            .unwrap();
        client
            .send(SfuRequest::StopRoom(room.clone()))
            .await
            .unwrap();
        assert!(hub.service().room_key_of(&room).await.is_none());

        let refused = client
            .join(
                call_join(&bob, &room, "b"),
                Some(&old),
                "did:exec:a",
                &caller_of(&bob),
            )
            .await
            .unwrap_err();
        assert_eq!(
            refused.refusal(),
            Some(SfuRefusal::UnknownRoom),
            "{refused}"
        );

        let new = client
            .join(
                call_join(&bob, &room, "b"),
                None,
                "did:exec:a",
                &caller_of(&bob),
            )
            .await
            .unwrap()
            .room
            .unwrap();
        assert_ne!(new.room_key, old.room_key, "the new room has a new key");
        assert_eq!(Some(new.room_key), hub.service().room_key_of(&room).await);
        hub.service().shutdown().await;
    }

    /// `start_room` keeps the key of the room it opens, so the first join
    /// on this executor needs no target.
    #[tokio::test]
    async fn a_started_room_takes_a_join_without_a_target() {
        let (sink, _events) = channel_sink();
        let hub = SfuHub::for_tests(sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let client = SfuClient::for_tests(hub.clone(), vec![]);
        let alice = Arc::new(TestSigner::generate());
        let room = room("started");

        client
            .start_room(SfuStartRoom {
                room: room.clone(),
                capacity: 8,
            })
            .await
            .unwrap();
        let joined = client
            .join(
                call_join(&alice, &room, "a"),
                None,
                "did:exec:a",
                &caller_of(&alice),
            )
            .await
            .unwrap();
        assert_eq!(
            joined.room.map(|target| target.room_key),
            hub.service().room_key_of(&room).await
        );
        assert_eq!(rooms_on(&hub).await, vec![("started".to_string(), 1)]);
        hub.service().shutdown().await;
    }

    /// Every caller gets the executor's ICE servers: a fixed entry as
    /// configured, and for an entry with a shared secret a credential of their
    /// own, never the secret.
    #[tokio::test]
    async fn get_config_returns_the_executors_ice_servers() {
        let fixed = IceServerSetting {
            urls: vec!["turn:turn.example.org:3478?transport=tcp".into()],
            username: Some("caller".into()),
            credential: Some("turn-password".into()),
            secret: None,
        };
        let shared = IceServerSetting {
            urls: vec!["turns:turn.example.org:443?transport=tcp".into()],
            secret: Some("shared-relay-secret".into()),
            ..Default::default()
        };
        let (sink, _events) = channel_sink();
        let hub = SfuHub::for_tests(sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let client = SfuClient::for_tests(hub.clone(), vec![fixed.clone(), shared.clone()]);
        let unix_now = || {
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_secs()
        };
        let lifetime = crate::sfu::ice_servers::TURN_CREDENTIAL_LIFETIME.as_secs();

        // A neighbourhood this node has not joined has the default policy:
        // `designated` when this process has an SFU client, which another
        // test of the process can have set.
        let default_mode = if get_sfu_client().is_some() {
            "designated"
        } else {
            "mesh"
        };
        let before = unix_now();
        let config = client
            .get_config("neighbourhood://ice-servers-config", "did:key:member")
            .await
            .unwrap();
        let after = unix_now();

        assert_eq!(config.mode, default_mode);
        assert_eq!(config.max_participants_per_node, Some(8));
        assert_eq!(config.ice_servers.len(), 2);
        assert_eq!(config.ice_servers[0].urls, fixed.urls);
        assert_eq!(config.ice_servers[0].username, fixed.username);
        assert_eq!(config.ice_servers[0].credential, fixed.credential);

        let minted = &config.ice_servers[1];
        assert_eq!(minted.urls, shared.urls);
        let username = minted.username.as_deref().unwrap();
        let (expiry, member) = username.split_once(':').unwrap();
        assert_eq!(member, "did:key:member");
        let expiry: u64 = expiry.parse().unwrap();
        assert!(
            (before + lifetime..=after + lifetime).contains(&expiry),
            "{expiry} is not {lifetime} s after {before}..={after}"
        );
        assert!(minted.credential.is_some());
        let sent = serde_json::to_string(&config).unwrap();
        assert!(!sent.contains("shared-relay-secret"), "{sent}");
        assert!(!sent.contains("\"secret\""), "{sent}");
        hub.service().shutdown().await;
    }
}
