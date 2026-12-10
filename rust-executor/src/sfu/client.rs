//! The executor side of the contract: [`SfuClient`] sends each
//! [`SfuRequest`] to the SFU service and publishes the service's events to
//! the executor's clients.
//!
//! The executor side owns what the service does not: the call policy (read
//! and written through [`config_store`]) and the ICE servers its callers use,
//! with TURN credentials of each member's own. RPC authorization stays in the
//! handlers (`api::sfu_ws`).
//!
//! The service runs in the executor's process ([`SfuTransport::InProcess`])
//! or in a child process ([`SfuTransport::Process`], `--sfu-process`). The
//! requests, replies and events are the same in both.

use std::sync::Arc;

use once_cell::sync::OnceCell;

use super::config_store;
use super::contract::{
    SfuError, SfuEvent, SfuEventSink, SfuJoinGate, SfuNodeStatus, SfuReply, SfuRequest, SfuResult,
};
use super::ice_servers::IceServerSetting;
use super::process::SfuProcess;
use super::service::{SfuService, SfuServiceConfig};
use super::types::SfuConfig;
use crate::events::Event;

static SFU_CLIENT: OnceCell<Arc<SfuClient>> = OnceCell::new();

/// The executor's SFU client, once the service has started.
pub fn get_sfu_client() -> Option<Arc<SfuClient>> {
    SFU_CLIENT.get().cloned()
}

/// How the client reaches the service.
pub enum SfuTransport {
    /// The service runs in this process. Requests are method calls, and the
    /// service calls [`publish_to_clients`] for each event, in order with the
    /// replies.
    InProcess(Arc<SfuService>),
    /// The service runs in a child process ([`super::process`]). Requests
    /// and events cross its stdin and stdout, and the events go to
    /// [`publish_to_clients`] in order with the replies.
    Process(Arc<SfuProcess>),
}

/// The executor's handle on the SFU service.
pub struct SfuClient {
    transport: SfuTransport,
    ice_servers: Vec<IceServerSetting>,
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
    /// [`publish_to_clients`], and make the client the executor's.
    pub async fn start_in_process(
        config: SfuServiceConfig,
        ice_servers: Vec<IceServerSetting>,
    ) -> Result<Arc<SfuClient>, String> {
        let events: SfuEventSink = Arc::new(publish_to_clients);
        let service = SfuService::launch(config, events).await?;
        Ok(Self::install(SfuTransport::InProcess(service), ice_servers))
    }

    /// Start the service in a child process, with its events going to
    /// [`publish_to_clients`], and make the client the executor's. Fails
    /// when the first child does not start.
    pub async fn start_process(
        config: SfuServiceConfig,
        ice_servers: Vec<IceServerSetting>,
    ) -> Result<Arc<SfuClient>, String> {
        let process = SfuProcess::start(config, Arc::new(publish_to_clients)).await?;
        Ok(Self::install(SfuTransport::Process(process), ice_servers))
    }

    fn install(transport: SfuTransport, ice_servers: Vec<IceServerSetting>) -> Arc<SfuClient> {
        let client = Arc::new(SfuClient {
            transport,
            ice_servers,
        });
        let _ = SFU_CLIENT.set(client.clone());
        client
    }

    /// Send `request` to the service. A join asks `authorised` before it
    /// changes the room: the in-process service asks it under the room lock.
    /// Over a process the gate does not cross, so the client asks it before
    /// it sends the join and again on the reply, and leaves the new session
    /// when it no longer holds.
    pub async fn request(&self, request: SfuRequest, authorised: SfuJoinGate) -> SfuResult {
        match &self.transport {
            SfuTransport::InProcess(service) => service.handle(request, authorised).await,
            SfuTransport::Process(process) => {
                let SfuRequest::Join(join) = request else {
                    return process.request(request).await;
                };
                if !authorised() {
                    return Err(SfuError::caller_revoked());
                }
                // The join and the leave that may follow it run on a task of
                // their own, so a caller that goes away cannot leave a
                // session of a revoked caller in the room.
                let process = Arc::clone(process);
                tokio::spawn(async move {
                    let room = join.room.clone();
                    let agent_did = join.agent_did.clone();
                    let reply = process.request(SfuRequest::Join(join)).await?;
                    let joined = match &reply {
                        SfuReply::Session(session) if !session.participant_id.is_empty() => {
                            Some(session.participant_id.clone())
                        }
                        _ => None,
                    };
                    if let Some(participant_id) = joined {
                        if !authorised() {
                            let left = process
                                .request(SfuRequest::Leave(super::contract::SfuSessionRef {
                                    room,
                                    agent_did,
                                    participant_id,
                                }))
                                .await;
                            if let Err(e) = left {
                                log::warn!(
                                    "SFU: could not leave the session of a revoked caller: {}",
                                    e
                                );
                            }
                            return Err(SfuError::caller_revoked());
                        }
                    }
                    Ok(reply)
                })
                .await
                .unwrap_or_else(|e| Err(SfuError::Failed(format!("The join failed: {e}"))))
            }
        }
    }

    /// Send a request that is not a join.
    pub async fn send(&self, request: SfuRequest) -> SfuResult {
        self.request(request, Arc::new(|| true)).await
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
    /// Errors when the policy cannot be read and there is no earlier one to
    /// answer (a failed membership check with nothing cached): an "unknown"
    /// never becomes a silent "mesh".
    pub async fn get_config(
        &self,
        neighbourhood_url: &str,
        member: &str,
    ) -> Result<SfuConfig, String> {
        let policy = config_store::read_policy(neighbourhood_url)
            .await
            .map_err(|e| e.to_string())?;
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
        let policy = config_store::read_policy(neighbourhood_url)
            .await
            .map_err(|e| e.to_string())?;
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
        let policy = config_store::read_policy(neighbourhood_url)
            .await
            .map_err(|e| e.to_string())?;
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
        let client = Arc::new(SfuClient::for_tests(
            super::service::fresh_test_service().await,
            vec![],
        ));
        let _ = SFU_CLIENT.set(client.clone());
        get_sfu_client().unwrap_or(client)
    }

    /// A client of a test's own on `service`. Not installed in the global slot.
    pub(crate) fn for_tests(service: Arc<SfuService>, ice_servers: Vec<IceServerSetting>) -> Self {
        SfuClient {
            transport: SfuTransport::InProcess(service),
            ice_servers,
        }
    }

    /// A client of a test's own on a service in `process`. Not installed in
    /// the global slot.
    pub(crate) fn for_process_tests(process: Arc<SfuProcess>) -> Self {
        SfuClient {
            transport: SfuTransport::Process(process),
            ice_servers: vec![],
        }
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::sfu::contract::{SfuJoin, SfuRoomRef};
    use crate::sfu::server::SfuServerConfig;
    use std::sync::Mutex;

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

    /// The in-process service answers a join request with a session, and the
    /// roster event of that join goes to the sink with the joiner as its
    /// recipient.
    #[tokio::test]
    async fn an_in_process_join_is_answered_and_its_roster_goes_to_the_joiner() {
        let events: Arc<Mutex<Vec<SfuEvent>>> = Arc::new(Mutex::new(Vec::new()));
        let sink: SfuEventSink = {
            let events = events.clone();
            Arc::new(move |event| events.lock().unwrap().push(event))
        };
        let service = SfuService::start(
            SfuServerConfig::default(),
            Arc::new(crate::sfu::NoopGossip::new("did:node".into(), 8)),
            sink,
        )
        .await
        .unwrap();
        let client = SfuClient::for_tests(service.clone(), vec![]);
        let room = SfuRoomRef {
            neighbourhood_url: "neighbourhood://contract-join".into(),
            room_name: "r".into(),
        };

        let reply = client
            .request(
                SfuRequest::Join(SfuJoin {
                    room: room.clone(),
                    agent_did: "did:joiner".into(),
                    device_id: "laptop".into(),
                    session_key: "key-1".into(),
                    sdp_offer: offer(),
                    accept_redirect: false,
                    capacity: 8,
                }),
                Arc::new(|| true),
            )
            .await
            .unwrap();
        let SfuReply::Session(session) = reply else {
            panic!("a join is answered with a session, not {reply:?}");
        };
        assert_eq!(session.neighbourhood_url, room.neighbourhood_url);
        assert!(!session.participant_id.is_empty());
        assert!(!session.sdp_answer.is_empty());

        // The service sends the roster before it answers the join.
        let rosters: Vec<(Vec<String>, Vec<String>)> = events
            .lock()
            .unwrap()
            .iter()
            .filter_map(|event| match event {
                SfuEvent::Roster { roster, recipients } => Some((
                    recipients.clone(),
                    roster
                        .participants
                        .iter()
                        .map(|p| p.participant_id.clone())
                        .collect(),
                )),
                _ => None,
            })
            .collect();
        assert_eq!(
            rosters,
            vec![(
                vec!["did:joiner".to_string()],
                vec![session.participant_id.clone()]
            )]
        );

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
        service.shutdown().await;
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
        let service = crate::sfu::service::fresh_test_service().await;
        let client = SfuClient::for_tests(service.clone(), vec![fixed.clone(), shared.clone()]);
        let unix_now = || {
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_secs()
        };
        let lifetime = crate::sfu::ice_servers::TURN_CREDENTIAL_LIFETIME.as_secs();

        // A neighbourhood this node has not joined has the default policy.
        let before = unix_now();
        let config = client
            .get_config("neighbourhood://ice-servers-config", "did:key:member")
            .await
            .unwrap();
        let after = unix_now();

        assert_eq!(config.mode, "mesh");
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
        service.shutdown().await;
    }
}
