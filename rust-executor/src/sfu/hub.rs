//! The service's side of its executor connections: [`SfuHub`] takes each
//! request from a connection, checks it, gives it to [`SfuService`], and
//! routes each event of the service to the connections whose sessions it is
//! about.
//!
//! A connection is the executor that runs the service ([`LOCAL_CONN`]: a
//! method call in process, or the child's stdin and stdout), or an executor
//! connected over the network ([`super::listener`]). Every connection gets
//! the same checks:
//! - a join or a resume carries a statement signed by its agent
//!   ([`super::statement`]), for this service's audience. The session's
//!   agent is the agent of the statement;
//! - a request about a session (leave, answer, ICE, quality, data, ICE
//!   restart) comes from the connection that owns the session. A resume
//!   from another connection, with a statement of the session's agent,
//!   moves the session to that connection.
//!
//! A network connection may also not stop rooms or read the service's
//! diagnostics (`stopRoom`, `listRooms`, `cascadeStatus`,
//! `qualityPreferences`), and has a rate limit on joins.
//!
//! **Routing.** A connection claims an agent in a room while it owns a
//! session of that agent there, or sends a join for it. Each event goes to
//! every connection that claims one of its recipients, with the recipients
//! it claims. An event about one session (an offer, a replaced session)
//! goes to the connection that owns it. The hub calls the connection's sink
//! in the order the service makes the events, before the reply of the
//! request that made them, so a roster comes before the join's reply on
//! every transport. A roster also tells which sessions are still in the
//! room: the hub drops the sessions it leaves out.
//!
//! **A session survives its connection.** When a network connection ends,
//! the hub holds the events for its sessions (at most [`HELD_EVENTS_MAX`])
//! for the resume window. The executor connects again and resumes each
//! session with a fresh statement; the session moves to the new connection
//! with the events held for it. When the window ends first, the hub leaves
//! every session of the old connection.

use std::collections::{HashMap, VecDeque};
use std::sync::{Arc, Mutex as StdMutex};
use std::time::{Duration, Instant};

use log::{info, warn};

use super::contract::{
    SfuError, SfuEvent, SfuEventSink, SfuJoinGate, SfuReply, SfuRequest, SfuResult, SfuRoomRef,
    SfuSessionRef,
};
use super::service::{SfuService, SfuServiceConfig};
use super::statement::{now_ms, SfuAction, SfuStatement, LOCAL_AUDIENCE};

/// One connection of an executor to the service.
pub type ConnId = u64;

/// The executor that runs the service.
pub const LOCAL_CONN: ConnId = 0;

/// How long the sessions of a lost connection wait for a resume. The SDK
/// retries a rebuild for the same time (`REJOIN_WINDOW_MS` in
/// `core/src/neighbourhood/SfuManager.ts`).
pub const RESUME_WINDOW: Duration = Duration::from_secs(120);

/// The most events the hub holds for one lost connection. The oldest go
/// first.
pub const HELD_EVENTS_MAX: usize = 1024;

/// Joins a network connection may send at once.
const JOIN_BURST: f64 = 20.0;
/// Joins a network connection may send each second, after the burst.
const JOINS_PER_SECOND: f64 = 5.0;

/// A token bucket for the joins of one connection.
struct JoinBucket {
    tokens: f64,
    at: Instant,
}

impl JoinBucket {
    fn new() -> Self {
        JoinBucket {
            tokens: JOIN_BURST,
            at: Instant::now(),
        }
    }

    fn take(&mut self) -> bool {
        let now = Instant::now();
        let refill = now.duration_since(self.at).as_secs_f64() * JOINS_PER_SECOND;
        self.tokens = (self.tokens + refill).min(JOIN_BURST);
        self.at = now;
        if self.tokens >= 1.0 {
            self.tokens -= 1.0;
            true
        } else {
            false
        }
    }
}

/// A session a connection owns.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Owned {
    room: SfuRoomRef,
    agent_did: String,
}

/// One connection's routes.
struct Conn {
    /// Where its events go; `None` while the connection is lost.
    sink: Option<SfuEventSink>,
    /// The events of a lost connection, oldest first.
    held: VecDeque<SfuEvent>,
    /// Participant id → the session.
    sessions: HashMap<String, Owned>,
    /// The joins in flight, by room and agent.
    pending: HashMap<(SfuRoomRef, String), usize>,
    /// Counts the losses, so a resume window that a later loss restarted
    /// does not end the connection.
    losses: u64,
    remote: bool,
    joins: JoinBucket,
}

impl Conn {
    fn new(sink: SfuEventSink, remote: bool) -> Self {
        Conn {
            sink: Some(sink),
            held: VecDeque::new(),
            sessions: HashMap::new(),
            pending: HashMap::new(),
            losses: 0,
            remote,
            joins: JoinBucket::new(),
        }
    }

    fn claims(&self, room: &SfuRoomRef, did: &str) -> bool {
        self.sessions
            .values()
            .any(|owned| owned.room == *room && owned.agent_did == did)
            || self.pending.contains_key(&(room.clone(), did.to_string()))
    }

    fn deliver(&mut self, event: SfuEvent) {
        match &self.sink {
            Some(sink) => sink(event),
            None => {
                if self.held.len() >= HELD_EVENTS_MAX {
                    self.held.pop_front();
                }
                self.held.push_back(event);
            }
        }
    }
}

/// The room an event is about.
fn event_room(event: &SfuEvent) -> SfuRoomRef {
    let (neighbourhood_url, room_name) = match event {
        SfuEvent::Renegotiation(e) => (&e.neighbourhood_url, &e.room_name),
        SfuEvent::Data { message, .. } => (&message.neighbourhood_url, &message.room_name),
        SfuEvent::Roster { roster, .. } => (&roster.neighbourhood_url, &roster.room_name),
        SfuEvent::SessionReplaced(e) => (&e.neighbourhood_url, &e.room_name),
        SfuEvent::Migrate(e) => (&e.neighbourhood_url, &e.room_name),
    };
    SfuRoomRef {
        neighbourhood_url: neighbourhood_url.clone(),
        room_name: room_name.clone(),
    }
}

/// The session an event is about, when it is about one.
fn event_session(event: &SfuEvent) -> Option<&str> {
    match event {
        SfuEvent::Renegotiation(e) => Some(&e.participant_id),
        SfuEvent::SessionReplaced(e) => Some(&e.participant_id),
        _ => None,
    }
}

/// `event` for `recipients` only.
fn narrowed(event: &SfuEvent, recipients: Vec<String>) -> SfuEvent {
    match event {
        SfuEvent::Data { message, .. } => SfuEvent::Data {
            message: message.clone(),
            recipients,
        },
        SfuEvent::Roster { roster, .. } => SfuEvent::Roster {
            roster: roster.clone(),
            recipients,
        },
        other => other.clone(),
    }
}

/// Every connection and what it owns.
pub(crate) struct Routes {
    state: StdMutex<RouteState>,
}

struct RouteState {
    conns: HashMap<ConnId, Conn>,
    next: ConnId,
}

impl Routes {
    fn new(local: SfuEventSink) -> Self {
        let mut conns = HashMap::new();
        conns.insert(LOCAL_CONN, Conn::new(local, false));
        Routes {
            state: StdMutex::new(RouteState {
                conns,
                next: LOCAL_CONN + 1,
            }),
        }
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, RouteState> {
        self.state.lock().expect("SFU routes poisoned")
    }

    /// Give `event` to the connections it is for. Called by the service in
    /// the order it makes its events.
    fn route(&self, event: SfuEvent) {
        let mut state = self.lock();
        if let Some(pid) = event_session(&event) {
            if let Some(conn) = state
                .conns
                .values_mut()
                .find(|conn| conn.sessions.contains_key(pid))
            {
                conn.deliver(event);
                return;
            }
        }
        let room = event_room(&event);
        let recipients = event.recipients();
        for conn in state.conns.values_mut() {
            let mine: Vec<String> = recipients
                .iter()
                .filter(|did| conn.claims(&room, did))
                .cloned()
                .collect();
            if !mine.is_empty() {
                conn.deliver(narrowed(&event, mine));
            }
        }
        // Every roster lists every session of the room on this node: one it
        // leaves out has ended.
        if let SfuEvent::Roster { roster, .. } = &event {
            for conn in state.conns.values_mut() {
                conn.sessions.retain(|pid, owned| {
                    owned.room != room
                        || roster.participants.iter().any(|p| p.participant_id == *pid)
                });
            }
        }
    }
}

/// The service with its executor connections.
pub struct SfuHub {
    service: Arc<SfuService>,
    audience: String,
    routes: Arc<Routes>,
    window: Duration,
}

impl SfuHub {
    /// Start the service of `config` with `local` as the sink of
    /// [`LOCAL_CONN`], and its listener when `config` has one.
    pub async fn launch(
        config: SfuServiceConfig,
        local: SfuEventSink,
    ) -> Result<Arc<SfuHub>, String> {
        let listen = config.listen.clone();
        let audience = listen
            .as_ref()
            .map(|l| l.public_url.clone())
            .unwrap_or_else(|| LOCAL_AUDIENCE.to_string());
        let hub = Self::build(local, audience, RESUME_WINDOW, |sink| {
            SfuService::launch(config, sink)
        })
        .await?;
        if let Some(listen) = listen {
            super::listener::listen(hub.clone(), &listen).await?;
        }
        Ok(hub)
    }

    async fn build<F, Fut>(
        local: SfuEventSink,
        audience: String,
        window: Duration,
        start: F,
    ) -> Result<Arc<SfuHub>, String>
    where
        F: FnOnce(SfuEventSink) -> Fut,
        Fut: std::future::Future<Output = Result<Arc<SfuService>, String>>,
    {
        let routes = Arc::new(Routes::new(local));
        let sink: SfuEventSink = {
            let routes = routes.clone();
            Arc::new(move |event| routes.route(event))
        };
        let service = start(sink).await?;
        Ok(Arc::new(SfuHub {
            service,
            audience,
            routes,
            window,
        }))
    }

    /// The service's audience: its public URL, or [`LOCAL_AUDIENCE`].
    pub fn audience(&self) -> &str {
        &self.audience
    }

    pub fn service(&self) -> &Arc<SfuService> {
        &self.service
    }

    /// Add a network connection whose events go to `sink`.
    pub fn connect(&self, sink: SfuEventSink) -> ConnId {
        let mut state = self.routes.lock();
        let id = state.next;
        state.next += 1;
        state.conns.insert(id, Conn::new(sink, true));
        id
    }

    /// The network connection `conn` ended. Its sessions wait
    /// [`RESUME_WINDOW`] for a resume from another connection; then the hub
    /// leaves them.
    pub fn disconnect(self: &Arc<Self>, conn: ConnId) {
        let losses = {
            let mut state = self.routes.lock();
            let Some(c) = state.conns.get_mut(&conn) else {
                return;
            };
            if c.sessions.is_empty() && c.pending.is_empty() {
                state.conns.remove(&conn);
                return;
            }
            c.sink = None;
            c.losses += 1;
            c.losses
        };
        let hub = Arc::clone(self);
        tokio::spawn(async move {
            tokio::time::sleep(hub.window).await;
            hub.expire(conn, losses).await;
        });
    }

    /// End the sessions of the lost connection `conn`, unless it was lost
    /// again since (`losses` differs) or is gone.
    async fn expire(&self, conn: ConnId, losses: u64) {
        let sessions: Vec<(String, Owned)> = {
            let mut state = self.routes.lock();
            match state.conns.get(&conn) {
                Some(c) if c.sink.is_none() && c.losses == losses => {}
                _ => return,
            }
            let c = state.conns.remove(&conn).expect("checked above");
            c.sessions.into_iter().collect()
        };
        if !sessions.is_empty() {
            info!(
                "SFU: connection {conn} did not come back: ending its {} sessions",
                sessions.len()
            );
        }
        for (participant_id, owned) in sessions {
            let leave = SfuRequest::Leave(SfuSessionRef {
                room: owned.room,
                agent_did: owned.agent_did,
                participant_id,
            });
            if let Err(e) = self.service.handle(leave, Arc::new(|| true)).await {
                warn!("SFU: could not end a session of a lost connection: {e}");
            }
        }
    }

    /// The connection that owns session `pid`, with the session.
    fn owner(&self, pid: &str) -> Option<(ConnId, Owned)> {
        self.routes
            .lock()
            .conns
            .iter()
            .find_map(|(id, conn)| conn.sessions.get(pid).map(|owned| (*id, owned.clone())))
    }

    /// Refuse a request about session `pid` that another connection owns.
    fn check_owner(&self, conn: ConnId, pid: &str) -> Result<(), SfuError> {
        match self.owner(pid) {
            Some((owner, _)) if owner != conn => Err(SfuError::Forbidden(format!(
                "Session {pid} belongs to another connection"
            ))),
            _ => Ok(()),
        }
    }

    fn verify(
        &self,
        action: SfuAction,
        room: &SfuRoomRef,
        agent_did: &str,
        session: &str,
        proof: &super::statement::SfuProof,
    ) -> Result<(), SfuError> {
        SfuStatement::new(action, room, agent_did, session, &self.audience).verify(proof, now_ms())
    }

    /// Answer `request` from connection `conn`. `authorised` is the join
    /// gate of [`SfuService::call_join`]; a network connection has none.
    pub async fn handle(
        &self,
        conn: ConnId,
        request: SfuRequest,
        authorised: SfuJoinGate,
    ) -> SfuResult {
        let remote = {
            let mut state = self.routes.lock();
            let Some(c) = state.conns.get_mut(&conn) else {
                return Err(SfuError::Failed("The connection has ended".into()));
            };
            if c.remote && matches!(request, SfuRequest::Join(_)) && !c.joins.take() {
                return Err(SfuError::Failed(
                    "Too many joins on this connection: wait and try again".into(),
                ));
            }
            c.remote
        };
        match &request {
            SfuRequest::StopRoom(_)
            | SfuRequest::ListRooms
            | SfuRequest::CascadeStatus
            | SfuRequest::QualityPreferences
                if remote =>
            {
                Err(SfuError::Forbidden(
                    "Only the executor that runs the SFU service may send this request".into(),
                ))
            }
            SfuRequest::Join(join) => {
                self.verify(
                    SfuAction::Join,
                    &join.room,
                    &join.agent_did,
                    &join.session_key,
                    &join.proof,
                )?;
                let claim = (join.room.clone(), join.agent_did.clone());
                self.pend(conn, &claim, true);
                let result = self.service.handle(request, authorised).await;
                if let Ok(SfuReply::Session(joined)) = &result {
                    let pid = &joined.session.participant_id;
                    if !pid.is_empty() {
                        self.own(conn, pid, &claim.0, &claim.1);
                    }
                }
                self.pend(conn, &claim, false);
                result
            }
            SfuRequest::Resume(resume) => {
                let s = &resume.session;
                self.verify(
                    SfuAction::Resume,
                    &s.room,
                    &s.agent_did,
                    &s.participant_id,
                    &resume.proof,
                )?;
                // A session of another room is not this one: the service
                // answers that it does not list it.
                let owner = self
                    .owner(&s.participant_id)
                    .filter(|(_, owned)| owned.room == s.room);
                if let Some((owner, owned)) = owner {
                    if owned.agent_did != s.agent_did {
                        return Err(SfuError::Forbidden(format!(
                            "Session {} belongs to another agent",
                            s.participant_id
                        )));
                    }
                    if owner != conn {
                        self.take_over(owner, conn, &s.participant_id);
                    }
                }
                let result = self.service.handle(request.clone(), authorised).await;
                if let Ok(SfuReply::Resume(reply)) = &result {
                    if reply.listed && self.owner(&s.participant_id).is_none() {
                        self.own(conn, &s.participant_id, &s.room, &s.agent_did);
                    }
                }
                result
            }
            SfuRequest::Leave(s) | SfuRequest::RestartIce(s) => {
                self.check_owner(conn, &s.participant_id)?;
                self.service.handle(request, authorised).await
            }
            SfuRequest::AnswerServerOffer(r) => {
                self.check_owner(conn, &r.session.participant_id)?;
                self.service.handle(request, authorised).await
            }
            SfuRequest::AddIceCandidate(r) => {
                self.check_owner(conn, &r.session.participant_id)?;
                self.service.handle(request, authorised).await
            }
            SfuRequest::SetQualityPreference(r) => {
                self.check_owner(conn, &r.session.participant_id)?;
                self.service.handle(request, authorised).await
            }
            SfuRequest::SendData(r) => {
                self.check_owner(conn, &r.session.participant_id)?;
                self.service.handle(request, authorised).await
            }
            SfuRequest::StopRoom(room) => {
                let room = room.clone();
                let result = self.service.handle(request, authorised).await;
                if result.is_ok() {
                    for c in self.routes.lock().conns.values_mut() {
                        c.sessions.retain(|_, owned| owned.room != room);
                    }
                }
                result
            }
            SfuRequest::StartRoom(_)
            | SfuRequest::ListRooms
            | SfuRequest::Status
            | SfuRequest::CascadeStatus
            | SfuRequest::QualityPreferences => self.service.handle(request, authorised).await,
        }
    }

    /// Add (`add`) or remove one join in flight of `claim` on `conn`.
    fn pend(&self, conn: ConnId, claim: &(SfuRoomRef, String), add: bool) {
        let mut state = self.routes.lock();
        let Some(c) = state.conns.get_mut(&conn) else {
            return;
        };
        if add {
            *c.pending.entry(claim.clone()).or_default() += 1;
        } else if let Some(count) = c.pending.get_mut(claim) {
            *count -= 1;
            if *count == 0 {
                c.pending.remove(claim);
            }
        }
    }

    fn own(&self, conn: ConnId, pid: &str, room: &SfuRoomRef, agent_did: &str) {
        if let Some(c) = self.routes.lock().conns.get_mut(&conn) {
            c.sessions.insert(
                pid.to_string(),
                Owned {
                    room: room.clone(),
                    agent_did: agent_did.to_string(),
                },
            );
        }
    }

    /// Move session `pid` from connection `from` to `to`, with the events
    /// `from` holds for its agent in its room. An offer is not moved: the
    /// resume sends the pending offer again.
    fn take_over(&self, from: ConnId, to: ConnId, pid: &str) {
        let mut state = self.routes.lock();
        let Some(old) = state.conns.get_mut(&from) else {
            return;
        };
        let Some(owned) = old.sessions.remove(pid) else {
            return;
        };
        let mut moved = Vec::new();
        if !old.claims(&owned.room, &owned.agent_did) {
            let held = std::mem::take(&mut old.held);
            for event in held {
                let ours = event_room(&event) == owned.room
                    && event.recipients().contains(&owned.agent_did);
                if !ours {
                    old.held.push_back(event);
                    continue;
                }
                let rest: Vec<String> = event
                    .recipients()
                    .into_iter()
                    .filter(|did| *did != owned.agent_did)
                    .collect();
                if !matches!(event, SfuEvent::Renegotiation(_)) {
                    moved.push(narrowed(&event, vec![owned.agent_did.clone()]));
                }
                if !rest.is_empty()
                    && matches!(event, SfuEvent::Data { .. } | SfuEvent::Roster { .. })
                {
                    old.held.push_back(narrowed(&event, rest));
                }
            }
        }
        let old_done = old.sink.is_none() && old.sessions.is_empty() && old.pending.is_empty();
        if old_done {
            state.conns.remove(&from);
        }
        info!("SFU: session {pid} moved from connection {from} to {to}");
        if let Some(new) = state.conns.get_mut(&to) {
            new.sessions.insert(pid.to_string(), owned);
            for event in moved {
                new.deliver(event);
            }
        }
    }

    /// The sessions `conn` owns, sorted.
    #[cfg(test)]
    pub(crate) fn owned_by(&self, conn: ConnId) -> Vec<String> {
        let mut pids: Vec<String> = self
            .routes
            .lock()
            .conns
            .get(&conn)
            .map(|c| c.sessions.keys().cloned().collect())
            .unwrap_or_default();
        pids.sort();
        pids
    }

    /// A hub on a service of the test's own, with `local` as the sink of
    /// [`LOCAL_CONN`], the audience `audience` and a resume window of
    /// `window`.
    #[cfg(test)]
    pub(crate) async fn for_tests(
        local: SfuEventSink,
        audience: &str,
        window: Duration,
    ) -> Arc<SfuHub> {
        Self::build(local, audience.to_string(), window, |sink| {
            SfuService::start(
                super::server::SfuServerConfig::default(),
                Arc::new(super::NoopGossip::new("did:node".into(), 8)),
                sink,
            )
        })
        .await
        .expect("the test service starts")
    }
}

#[cfg(test)]
#[path = "hub_tests.rs"]
mod tests;
