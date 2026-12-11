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
//!   restart) comes from the connection that owns the session. The executor
//!   that runs the service may also act on a session that nobody owns; a
//!   network connection may not, and its leave of one does nothing. A resume
//!   from another connection, with a statement of the session's agent,
//!   moves the session to that connection once the service lists it. Until
//!   then the events for it wait, and a resume that fails leaves it where
//!   it was.
//!
//! A network connection may also not start or stop rooms or read the
//! service's diagnostics (`startRoom`, `stopRoom`, `listRooms`,
//! `cascadeStatus`, `qualityPreferences`): its signed joins open their rooms.
//! It has a rate limit on joins.
//!
//! **Routing.** A connection claims an agent in a room while it owns a
//! session of that agent there, or sends a join for it. A roster or data
//! message names the room instance, and a session claims only its own; a
//! join in flight claims every instance of the name. Each event goes to
//! every connection that claims one of its recipients, with the recipients
//! it claims. An event about one session (an offer, a replaced session)
//! goes to the connection that owns it. The hub calls the connection's sink
//! in the order the service makes the events, before the reply of the
//! request that made them, so a roster comes before the join's reply on
//! every transport. A roster also tells which sessions are still in the
//! room: the hub drops the sessions it leaves out, and that first roster
//! also names their agents ([`super::room::RoomManager::note_departed`]).
//! This alone ends the route of a session whose room stopped.
//!
//! **A session survives its connection.** When a network connection ends,
//! the hub holds the events for its sessions (at most [`HELD_EVENTS_MAX`])
//! for the resume window. The executor connects again and resumes each
//! session with a fresh statement; the session moves to the new connection
//! with the events held for it. When the window ends first, the hub leaves
//! every session of the old connection. A resume and the start of that
//! leave are one transition at a time ([`SfuHub::transitions`]): a resume
//! that comes first keeps the session, and one that comes after does not
//! find it, also while the leave is under way. A leave that is slow
//! ([`LEAVE_DEADLINE`]) does not delay the next one. A session that ends
//! while the service answers its resume stays ended.
//!
//! A join that a stop of its room overtook fails and owns no session.

use std::collections::{HashMap, HashSet, VecDeque};
use std::sync::{Arc, Mutex as StdMutex};
use std::time::{Duration, Instant};

use log::{debug, info, warn};
#[cfg(test)]
use tokio::sync::oneshot;

use super::contract::{
    SfuError, SfuEvent, SfuEventSink, SfuJoinGate, SfuReply, SfuRequest, SfuResult, SfuRoomRef,
    SfuSessionGate, SfuSessionRef,
};
use super::room::RoomError;
use super::service::{SfuService, SfuServiceConfig};
use super::statement::{now_ms, SfuAction, SfuStatement};
use super::types::SfuResumeResult;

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

/// How long the end of a lost connection waits for one leave before it goes
/// on to the next session. Short in tests, which wait it out.
const LEAVE_DEADLINE: Duration = if cfg!(test) {
    Duration::from_secs(1)
} else {
    Duration::from_secs(5)
};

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
    /// Which room of that name ([`super::room::SfuRoom::public_instance`]).
    instance: String,
    agent_did: String,
}

/// A resume that moves a session between connections, while the service
/// answers it.
struct Moving {
    from: ConnId,
    to: ConnId,
    pid: String,
    session: Owned,
    /// The events for the session's owner since the resume began, oldest
    /// first, each with whether `to` got it too, through another claim. All
    /// go to `from` when the session stays there, else `to` gets those it
    /// did not.
    events: Vec<(SfuEvent, bool)>,
}

/// Ends the move of a resume that did not finish it
/// ([`SfuHub::finish_move`] does nothing once the move is done).
struct UndoMove<'a>(&'a SfuHub);

impl Drop for UndoMove<'_> {
    fn drop(&mut self) {
        self.0.finish_move(false);
    }
}

/// One join in flight.
struct PendingJoin {
    /// Its number ([`RouteState::last_join`]).
    start: u64,
    /// The session the service makes for it, named when the service asks the
    /// join's gate, before the session exists ([`Routes::name`]).
    session: Option<String>,
    /// Whether a later join of the same device replaced that session.
    replaced: bool,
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
    pending: HashMap<(SfuRoomRef, String), Vec<PendingJoin>>,
    /// Counts the losses, so a resume window that a later loss restarted
    /// does not end the connection.
    losses: u64,
    joins: JoinBucket,
}

impl Conn {
    fn new(sink: SfuEventSink) -> Self {
        Conn {
            sink: Some(sink),
            held: VecDeque::new(),
            sessions: HashMap::new(),
            pending: HashMap::new(),
            losses: 0,
            joins: JoinBucket::new(),
        }
    }

    /// Whether an event of `room` and `instance` for `did` is for this
    /// connection. Without an instance the event is about the name.
    fn claims(&self, room: &SfuRoomRef, instance: Option<&str>, did: &str) -> bool {
        self.sessions.values().any(|owned| {
            owned.room == *room
                && owned.agent_did == did
                && instance.is_none_or(|instance| owned.instance == instance)
        }) || self.pending.contains_key(&(room.clone(), did.to_string()))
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
pub(super) fn event_room(event: &SfuEvent) -> SfuRoomRef {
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
pub(super) fn event_session(event: &SfuEvent) -> Option<&str> {
    match event {
        SfuEvent::Renegotiation(e) => Some(&e.participant_id),
        SfuEvent::SessionReplaced(e) => Some(&e.participant_id),
        SfuEvent::Migrate(e) => Some(&e.participant_id),
        SfuEvent::Data { .. } | SfuEvent::Roster { .. } => None,
    }
}

/// The room instance an event names.
pub(super) fn event_instance(event: &SfuEvent) -> Option<&str> {
    match event {
        SfuEvent::Data { message, .. } => Some(&message.room_instance),
        SfuEvent::Roster { roster, .. } => Some(&roster.room_instance),
        SfuEvent::Migrate(e) => Some(&e.room_instance),
        SfuEvent::Renegotiation(_) | SfuEvent::SessionReplaced(_) => None,
    }
}

/// `event` for `recipients` only.
pub(super) fn narrowed(event: &SfuEvent, recipients: Vec<String>) -> SfuEvent {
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

impl RouteState {
    /// Whether a session's lost connection's window ended, or a join in
    /// flight named it: a resume does not take it.
    fn claimed(&self, pid: &str) -> bool {
        self.ending.contains(pid)
            || self.conns.values().any(|c| {
                c.pending
                    .values()
                    .flatten()
                    .any(|join| join.session.as_deref() == Some(pid))
            })
    }
}

/// Every connection and what it owns.
pub(crate) struct Routes {
    state: StdMutex<RouteState>,
}

struct RouteState {
    conns: HashMap<ConnId, Conn>,
    next: ConnId,
    moving: Option<Moving>,
    /// The sessions whose lost connection's window ended, until the service
    /// has left them. A resume does not take them.
    ending: HashSet<String>,
    /// The number of the last join that started.
    last_join: u64,
}

impl Routes {
    fn new(local: SfuEventSink) -> Self {
        let mut conns = HashMap::new();
        conns.insert(LOCAL_CONN, Conn::new(local));
        Routes {
            state: StdMutex::new(RouteState {
                conns,
                next: LOCAL_CONN + 1,
                moving: None,
                ending: HashSet::new(),
                last_join: 0,
            }),
        }
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, RouteState> {
        self.state.lock().expect("SFU routes poisoned")
    }

    /// Name `pid` as the session of the join of `claim` on `conn` that
    /// started at `start`. The service asks the join's gate under the room
    /// lock before the session exists, so the name is there before anything
    /// can replace the session.
    fn name(&self, conn: ConnId, claim: &(SfuRoomRef, String), start: u64, pid: &str) {
        let mut state = self.lock();
        let joins = state
            .conns
            .get_mut(&conn)
            .and_then(|c| c.pending.get_mut(claim));
        if let Some(join) = joins.into_iter().flatten().find(|join| join.start == start) {
            join.session = Some(pid.to_string());
        }
    }

    /// Give `event` to the connections it is for. Called by the service in
    /// the order it makes its events.
    fn route(&self, event: SfuEvent) {
        let mut guard = self.lock();
        let state = &mut *guard;
        // The join check of a join in flight reads whether its session was
        // replaced ([`SfuHub::handle`]).
        if let SfuEvent::SessionReplaced(e) = &event {
            let claim = (
                SfuRoomRef {
                    neighbourhood_url: e.neighbourhood_url.clone(),
                    room_name: e.room_name.clone(),
                },
                e.target_did.clone(),
            );
            for conn in state.conns.values_mut() {
                let joins = conn.pending.get_mut(&claim).into_iter().flatten();
                for join in joins.filter(|join| join.session.as_ref() == Some(&e.participant_id)) {
                    join.replaced = true;
                }
            }
        }
        if let Some(pid) = event_session(&event) {
            if let Some(moving) = state.moving.as_mut().filter(|moving| moving.pid == pid) {
                moving.events.push((event, false));
                return;
            }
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
        let instance = event_instance(&event);
        let recipients = event.recipients();
        let target_got_it = state.moving.as_ref().is_some_and(|moving| {
            state
                .conns
                .get(&moving.to)
                .is_some_and(|to| to.claims(&room, instance, &moving.session.agent_did))
        });
        for (id, conn) in state.conns.iter_mut() {
            let mut mine: Vec<String> = recipients
                .iter()
                .filter(|did| conn.claims(&room, instance, did))
                .cloned()
                .collect();
            // What is for the moving session waits for the resume, unless the
            // connection claims its agent there apart from it.
            if let Some(moving) = state.moving.as_mut().filter(|moving| {
                moving.from == *id
                    && moving.session.room == room
                    && instance.is_none_or(|instance| moving.session.instance == instance)
                    && mine.contains(&moving.session.agent_did)
            }) {
                let did = &moving.session.agent_did;
                let other = conn.pending.contains_key(&(room.clone(), did.clone()))
                    || conn.sessions.iter().any(|(pid, owned)| {
                        *pid != moving.pid
                            && owned.room == room
                            && owned.agent_did == *did
                            && instance.is_none_or(|instance| owned.instance == instance)
                    });
                if !other {
                    let held = narrowed(&event, vec![did.clone()]);
                    moving.events.push((held, target_got_it));
                    mine.retain(|mine| mine != did);
                }
            }
            if !mine.is_empty() {
                conn.deliver(narrowed(&event, mine));
            }
        }
        // Every roster lists every session of its room on this node: one it
        // leaves out has ended.
        if let SfuEvent::Roster { roster, .. } = &event {
            for conn in state.conns.values_mut() {
                conn.sessions.retain(|pid, owned| {
                    owned.room != room
                        || owned.instance != roster.room_instance
                        || roster.participants.iter().any(|p| p.participant_id == *pid)
                });
            }
        }
    }
}

/// What the end of a lost connection's window did with its sessions.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct Expired {
    /// Left.
    ended: usize,
    /// Their leave was still running at [`LEAVE_DEADLINE`].
    slow: usize,
}

/// The service with its executor connections.
pub struct SfuHub {
    service: Arc<SfuService>,
    audience: String,
    routes: Arc<Routes>,
    window: Duration,
    /// Held while a session changes hands: by a resume until the service
    /// has answered it, and by [`SfuHub::expire`] while it takes the route
    /// of a session it ends.
    transitions: tokio::sync::Mutex<()>,
    /// Taken by the next join: it tells the first sender that its route is
    /// installed, then waits for the receiver before it asks whether its
    /// session still exists.
    #[cfg(test)]
    before_join_check: StdMutex<Option<(oneshot::Sender<()>, oneshot::Receiver<()>)>>,
}

impl SfuHub {
    /// Start the service of `config` with `local` as the sink of
    /// [`LOCAL_CONN`], and its listener when `config` has one.
    pub async fn launch(
        config: SfuServiceConfig,
        local: SfuEventSink,
    ) -> Result<Arc<SfuHub>, String> {
        let listen = config.listen.clone();
        let audience = config.audience();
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
            transitions: Default::default(),
            #[cfg(test)]
            before_join_check: StdMutex::new(None),
        }))
    }

    /// [`SfuServiceConfig::audience`] of the service.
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
        state.conns.insert(id, Conn::new(sink));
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
    /// again since (`losses` differs) or is gone. One session at a time: a
    /// resume can still take each one that is not ending yet, and no resume
    /// waits for a leave. A leave that takes longer than [`LEAVE_DEADLINE`]
    /// goes on alone, and the next session ends.
    async fn expire(self: &Arc<Self>, conn: ConnId, losses: u64) -> Expired {
        let mut expired = Expired::default();
        loop {
            let (participant_id, owned) = {
                // Not in the middle of a resume, which may move the session.
                let _transition = self.transitions.lock().await;
                let mut state = self.routes.lock();
                let Some(c) = state
                    .conns
                    .get_mut(&conn)
                    .filter(|c| c.sink.is_none() && c.losses == losses)
                else {
                    break;
                };
                let Some(pid) = c.sessions.keys().next().cloned() else {
                    state.conns.remove(&conn);
                    break;
                };
                let owned = c.sessions.remove(&pid).expect("a key of the map");
                state.ending.insert(pid.clone());
                (pid, owned)
            };
            let leave = SfuRequest::Leave(SfuSessionRef {
                room: owned.room,
                agent_did: owned.agent_did,
                participant_id: participant_id.clone(),
            });
            let hub = Arc::clone(self);
            // A task of its own: past the deadline the leave still ends, and
            // the session stays closed to a resume until it did.
            let leaving = tokio::spawn(async move {
                if let Err(e) = hub.service.handle(leave, Arc::new(|_| true)).await {
                    warn!("SFU: could not end a session of a lost connection: {e}");
                }
                hub.routes.lock().ending.remove(&participant_id);
            });
            if tokio::time::timeout(LEAVE_DEADLINE, leaving).await.is_ok() {
                expired.ended += 1;
            } else {
                expired.slow += 1;
                warn!("SFU: a session of a lost connection is slow to end");
            }
        }
        let Expired { ended, slow } = expired;
        if ended + slow > 0 {
            info!("SFU: connection {conn} did not come back: ended {ended} of its sessions, still ending {slow}");
        }
        expired
    }

    /// The connection that owns session `pid`, with the session.
    fn owner(&self, pid: &str) -> Option<(ConnId, Owned)> {
        self.routes
            .lock()
            .conns
            .iter()
            .find_map(|(id, conn)| conn.sessions.get(pid).map(|owned| (*id, owned.clone())))
    }

    /// Refuse a request about session `pid` from a connection that does not
    /// own it. The executor that runs the service ([`LOCAL_CONN`]) may also
    /// act on a session that nobody owns; a network connection may not, so
    /// that it cannot reach a session that is ending.
    fn check_owner(&self, conn: ConnId, pid: &str) -> Result<(), SfuError> {
        match self.owner(pid) {
            Some((owner, _)) if owner != conn => Err(SfuError::Forbidden(format!(
                "Session {pid} belongs to another connection"
            ))),
            None if conn != LOCAL_CONN => Err(SfuError::Forbidden(format!(
                "Session {pid} does not belong to this connection"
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
        // Every other connection is from the network ([`Self::connect`]).
        let remote = conn != LOCAL_CONN;
        {
            let mut state = self.routes.lock();
            let Some(c) = state.conns.get_mut(&conn) else {
                return Err(SfuError::Failed("The connection has ended".into()));
            };
            if remote && matches!(request, SfuRequest::Join(_)) && !c.joins.take() {
                return Err(SfuError::Failed(
                    "Too many joins on this connection: wait and try again".into(),
                ));
            }
        }
        match &request {
            SfuRequest::StartRoom(_)
            | SfuRequest::StopRoom(_)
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
                let start = self.pend(conn, &claim);
                let gate: SfuSessionGate = {
                    let routes = self.routes.clone();
                    let claim = claim.clone();
                    Arc::new(move |pid| {
                        authorised() && {
                            routes.name(conn, &claim, start, pid);
                            true
                        }
                    })
                };
                let result = self.service.handle(request, gate).await;
                if let Ok(SfuReply::Session(joined)) = &result {
                    let pid = &joined.session.participant_id;
                    if !pid.is_empty() {
                        #[cfg(test)]
                        self.pause_before_join_check().await;
                        let instance = joined.session.room_instance.clone();
                        self.own(conn, pid, &claim.0, instance, &claim.1);
                        // Asked after the route is there: whatever ends the
                        // session later than this takes the route itself.
                        if !self.service.has_session(pid).await {
                            // The service tells a replaced session before it
                            // lets the rooms go, and the join named its
                            // session before it existed, so a replacement of
                            // it is marked on the join by now.
                            let replaced = {
                                let mut state = self.routes.lock();
                                let Some(c) = state.conns.get_mut(&conn) else {
                                    return Err(SfuError::Failed(
                                        "The connection has ended".into(),
                                    ));
                                };
                                c.sessions.remove(pid);
                                c.pending
                                    .get(&claim)
                                    .into_iter()
                                    .flatten()
                                    .any(|join| join.start == start && join.replaced)
                            };
                            self.settle(conn, &claim, start);
                            return Err(if replaced {
                                RoomError::Replaced.into()
                            } else {
                                SfuError::Failed(
                                    "The session ended before the join was answered".into(),
                                )
                            });
                        }
                    }
                }
                self.settle(conn, &claim, start);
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
                let _transition = self.transitions.lock().await;
                // A session whose join waits for its answer belongs to that
                // join: the join gives it its one route.
                if self.routes.lock().claimed(&s.participant_id) {
                    return Ok(SfuReply::Resume(SfuResumeResult::unlisted()));
                }
                // A session of another room is not this one: the service
                // answers that it does not list it.
                let owner = self
                    .owner(&s.participant_id)
                    .filter(|(_, owned)| owned.room == s.room);
                let was_owned = owner.is_some();
                if let Some((owner, owned)) = owner {
                    if owned.agent_did != s.agent_did {
                        return Err(SfuError::Forbidden(format!(
                            "Session {} belongs to another agent",
                            s.participant_id
                        )));
                    }
                    if owner != conn {
                        self.routes.lock().moving = Some(Moving {
                            from: owner,
                            to: conn,
                            pid: s.participant_id.clone(),
                            session: owned,
                            events: Vec::new(),
                        });
                    }
                }
                // A cancelled resume leaves the session where it was.
                let _undo = UndoMove(self);
                let result = self
                    .service
                    .handle(request.clone(), Arc::new(move |_| authorised()))
                    .await;
                let listed = match &result {
                    Ok(SfuReply::Resume(reply)) if reply.listed => reply.room_instance.clone(),
                    _ => None,
                };
                self.finish_move(listed.is_some());
                if let Some(instance) = listed {
                    let kept = if was_owned {
                        // It had an owner and has none now: it ended while
                        // the service answered.
                        self.owner(&s.participant_id).is_some()
                    } else {
                        self.adopt(conn, &s.participant_id, &s.room, instance, &s.agent_did)
                    };
                    if !kept {
                        return Ok(SfuReply::Resume(SfuResumeResult::unlisted()));
                    }
                }
                result
            }
            // Join and resume are above, so a session named here is one the
            // request acts on.
            _ => {
                if let Some(session) = request.session() {
                    // A leave of a session that nobody owns has nothing
                    // to end: the session left, or the hub leaves it now.
                    if remote
                        && matches!(request, SfuRequest::Leave(_))
                        && self.owner(&session.participant_id).is_none()
                    {
                        return Ok(SfuReply::Done(false));
                    }
                    self.check_owner(conn, &session.participant_id)?;
                }
                self.service
                    .handle(request, Arc::new(move |_| authorised()))
                    .await
            }
        }
    }

    /// Tell the test that the service answered the join, and wait for it to
    /// go on.
    #[cfg(test)]
    async fn pause_before_join_check(&self) {
        let hook = self.before_join_check.lock().expect("hook poisoned").take();
        if let Some((installed, go)) = hook {
            installed.send(()).ok();
            go.await.ok();
        }
    }

    /// A join in flight of `claim` on `conn` starts. Returns its number, to
    /// give back to [`Routes::name`] and [`Self::settle`].
    fn pend(&self, conn: ConnId, claim: &(SfuRoomRef, String)) -> u64 {
        let mut state = self.routes.lock();
        state.last_join += 1;
        let start = state.last_join;
        if let Some(c) = state.conns.get_mut(&conn) {
            c.pending
                .entry(claim.clone())
                .or_default()
                .push(PendingJoin {
                    start,
                    session: None,
                    replaced: false,
                });
        }
        start
    }

    /// The join of `claim` on `conn` that started at `start` is answered.
    fn settle(&self, conn: ConnId, claim: &(SfuRoomRef, String), start: u64) {
        let mut state = self.routes.lock();
        let Some(c) = state.conns.get_mut(&conn) else {
            return;
        };
        let Some(joins) = c.pending.get_mut(claim) else {
            return;
        };
        joins.retain(|join| join.start != start);
        if joins.is_empty() {
            c.pending.remove(claim);
        }
    }

    fn own(&self, conn: ConnId, pid: &str, room: &SfuRoomRef, instance: String, agent_did: &str) {
        if let Some(c) = self.routes.lock().conns.get_mut(&conn) {
            c.sessions.insert(
                pid.to_string(),
                Owned {
                    room: room.clone(),
                    instance,
                    agent_did: agent_did.to_string(),
                },
            );
        }
    }

    /// Give a session that had no owner when its resume began its route on
    /// `conn`, unless a connection owns it or a join claims it by now (under
    /// one lock, so a session never has two routes).
    fn adopt(
        &self,
        conn: ConnId,
        pid: &str,
        room: &SfuRoomRef,
        instance: String,
        agent_did: &str,
    ) -> bool {
        let mut state = self.routes.lock();
        if state.claimed(pid) || state.conns.values().any(|c| c.sessions.contains_key(pid)) {
            return false;
        }
        let Some(c) = state.conns.get_mut(&conn) else {
            return false;
        };
        c.sessions.insert(
            pid.to_string(),
            Owned {
                room: room.clone(),
                instance,
                agent_did: agent_did.to_string(),
            },
        );
        true
    }

    /// End the move of the resume in flight: when the service lists the
    /// session and the old connection still has it, give it to the new
    /// connection with the events the old one holds for it. The events that
    /// waited for the resume follow, to the connection that has the session
    /// now, or had it until it ended. An offer the old connection held is
    /// not moved: the resume sends the pending offer again.
    fn finish_move(&self, listed: bool) {
        let mut state = self.routes.lock();
        let Some(moving) = state.moving.take() else {
            return;
        };
        let Moving {
            from,
            to,
            pid,
            session,
            events,
        } = moving;
        let mut moved = Vec::new();
        let mut target = from;
        // A session that ended while the service answered (a roster left it
        // out, or its room stopped) stays gone, and a new connection that
        // ended meanwhile takes nothing.
        let listed = listed
            && state.conns.contains_key(&to)
            && state
                .conns
                .get(&from)
                .is_some_and(|old| old.sessions.contains_key(&pid));
        if listed {
            target = to;
            if let Some(old) = state.conns.get_mut(&from) {
                old.sessions.remove(&pid);
                let (room, did) = (&session.room, &session.agent_did);
                if !old.claims(room, Some(&session.instance), did) {
                    let held = std::mem::take(&mut old.held);
                    for event in held {
                        // A notice about one session moves with that session
                        // only; the others go by room and agent.
                        let ours = match event_session(&event) {
                            Some(about) => about == pid,
                            None => {
                                event_room(&event) == *room
                                    && event_instance(&event).is_none_or(|i| i == session.instance)
                                    && event.recipients().contains(did)
                            }
                        };
                        if !ours {
                            old.held.push_back(event);
                            continue;
                        }
                        let rest: Vec<String> = event
                            .recipients()
                            .into_iter()
                            .filter(|other| other != did)
                            .collect();
                        if !matches!(event, SfuEvent::Renegotiation(_)) {
                            moved.push(narrowed(&event, vec![did.clone()]));
                        }
                        if !rest.is_empty()
                            && matches!(event, SfuEvent::Data { .. } | SfuEvent::Roster { .. })
                        {
                            old.held.push_back(narrowed(&event, rest));
                        }
                    }
                }
                if old.sink.is_none() && old.sessions.is_empty() && old.pending.is_empty() {
                    state.conns.remove(&from);
                }
            }
            debug!("SFU: session {pid} moved from connection {from} to {to}");
        }
        if let Some(conn) = state.conns.get_mut(&target) {
            if listed {
                conn.sessions.insert(pid, session);
            }
            let waiting = events
                .into_iter()
                .filter(|(_, target_got_it)| target == from || !target_got_it)
                .map(|(event, _)| event);
            for event in moved.into_iter().chain(waiting) {
                conn.deliver(event);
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

    /// Whether `conn` ended and waits for a resume of its sessions.
    #[cfg(test)]
    pub(crate) fn is_lost(&self, conn: ConnId) -> bool {
        let state = self.routes.lock();
        state.conns.get(&conn).is_some_and(|c| c.sink.is_none())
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
