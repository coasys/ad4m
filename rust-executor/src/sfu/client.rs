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
//! ([`SfuTransport::InProcess`]), or in another process over an [`SfuLink`]
//! ([`SfuTransport::Link`]): a child process (`--sfu-process`,
//! [`super::process`]) or another executor (`sfu_service_url`,
//! [`super::remote`]). The client also reaches the services of other URLs
//! ([`SfuClient::request_to`]), with one link per URL. The requests,
//! replies and events are the same over each transport.
//!
//! **Where a session lives.** The client keeps one map ([`SfuSessions`]) of
//! each session that a join or resume of this executor made: its service,
//! its room instance and the signer of its agent. The later requests about
//! the session go to that service, and a link that opens again resumes the
//! sessions of its service with their signers. The map also decides which
//! agents an event of a service behind a link reaches
//! ([`SfuSessions::admitted`]).
//!
//! A session loses its place when this executor leaves it (also when the
//! leave fails) or its stop of the
//! room ends it, when the service says that another session replaced it, when
//! a resume is refused, and when a newer roster of its room instance leaves
//! it out. The roster reaches its agent first.
//!
//! A join or resume in flight holds a claim on its agent and room. Whatever
//! ends a session meanwhile is recorded on the claim, so the reply cannot
//! place or list a session that is over. The events that only the reply can
//! decide wait on the claim with the stream that carried them, and those of
//! a retired stream are dropped.
//!
//! **The join gate.** One rule for every transport: the client asks the
//! caller's gate before it sends a join and again when the reply comes, and
//! leaves the new session when the gate no longer holds. The in-process
//! service also asks it under the room lock, so there a revoked join changes
//! nothing at all.

use std::collections::{HashMap, HashSet};
use std::num::NonZeroUsize;
use std::sync::{Arc, Mutex as StdMutex};

use lru::LruCache;
use once_cell::sync::OnceCell;
use tokio::sync::Notify;

use super::config_store;
use super::contract::{
    SfuError, SfuEvent, SfuEventSink, SfuJoin, SfuJoinGate, SfuJoined, SfuNodeStatus, SfuReply,
    SfuRequest, SfuResult, SfuResume, SfuRoomRef, SfuSessionRef, SfuStartRoom,
};
use super::hub::{event_instance, event_room, event_session, narrowed, SfuHub, LOCAL_CONN};
use super::ice_servers::IceServerSetting;
use super::link::{EventOrigin, SfuLink};
use super::service::SfuServiceConfig;
use super::statement::{now_ms, SfuAction, SfuSigner, SfuStatement, LOCAL_AUDIENCE};
use super::types::{
    CallSessionInfo, IceServer, SfuConfig, SfuResumeResult, SfuRoomInfo, SfuRoomKey, SfuRoomRoster,
    SfuRoomTarget,
};
use super::{process, remote};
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
    /// The service runs in another process: the executor's child, or
    /// another executor. Requests and events cross the link's stream, and
    /// the events go to [`publish_to_clients`] in order with the replies.
    Link(Arc<SfuLink>),
}

impl SfuTransport {
    /// Send `request` as it is. Only the in-process service can ask `gate`
    /// under its room lock.
    async fn raw(&self, request: SfuRequest, gate: SfuJoinGate) -> SfuResult {
        match self {
            SfuTransport::InProcess(hub) => hub.handle(LOCAL_CONN, request, gate).await,
            SfuTransport::Link(link) => link.request(request).await,
        }
    }

    /// Leave `session`. A link keeps a leave that it cannot carry now
    /// ([`SfuLink::leave`], which says what `signer` is for).
    async fn leave(
        &self,
        session: SfuSessionRef,
        signer: Option<SfuSigner>,
        gate: SfuJoinGate,
    ) -> SfuResult {
        match self {
            SfuTransport::InProcess(hub) => {
                hub.handle(LOCAL_CONN, SfuRequest::Leave(session), gate)
                    .await
            }
            SfuTransport::Link(link) => link.leave(session, signer).await,
        }
    }
}

/// A session that a join or resume of this executor made.
#[derive(Clone)]
struct Placed {
    /// The service it lives on.
    service: String,
    /// Which room of that name it is in, as the reply that placed it says
    /// ([`super::link::scoped_instance`] for a service behind a link).
    instance: String,
    /// The signer of its agent; `None` for a request without a caller.
    signer: Option<SfuSigner>,
    /// The revision of the newest roster that listed it, 0 before one did.
    /// A newer roster of its room that leaves it out ends its place.
    listed_at: u64,
}

/// The sessions of this executor's agents on every service, with the
/// signer that resumes each, the joins and resumes in flight, and the leaves
/// that no service has answered. The least
/// recently used session goes first. A link publishes an event of its
/// service only to the agents that this map admits on that service
/// ([`SfuSessions::admitted`]).
pub(crate) struct SfuSessions {
    state: StdMutex<Placements>,
    /// Held while an event of a link is published, and by [`Self::place`]
    /// until the events it held are out: no event passes them. Taken before
    /// `state`.
    publishing: StdMutex<()>,
    /// Notified when a join or resume in flight ends ([`Self::settled`]).
    settled: Notify,
    /// Run once, after the next placement and before its held events go out.
    #[cfg(test)]
    after_placement: StdMutex<Option<Box<dyn FnOnce() + Send>>>,
    /// Told once, by the next caller of [`Self::publishing`] that has to wait.
    #[cfg(test)]
    on_wait_to_publish: StdMutex<Option<std::sync::mpsc::Sender<()>>>,
}

struct Placements {
    sessions: LruCache<SfuSessionRef, Placed>,
    /// The joins and resumes that wait for their reply, by agent and room.
    pending: HashMap<Claim, Attempts>,
    /// The leaves that no service has answered yet, by service and session,
    /// with the signer that resumes the session on a new stream, which a
    /// leave needs. A link makes them when it opens again. Only a session that was placed
    /// or just joined gets one, and no join starts while a link is down, so
    /// an outage does not grow this.
    departing: HashMap<(String, SfuSessionRef), Option<SfuSigner>>,
}

impl Placements {
    /// `session` of `service` ended: forget its place, and record the end for
    /// the joins and resumes in flight that may name it.
    fn end(&mut self, service: &str, session: &SfuSessionRef, ending: Ending) {
        if self
            .sessions
            .peek(session)
            .is_some_and(|placed| placed.service == service)
        {
            self.sessions.pop(session);
        }
        if let Some(attempts) = self.pending.get_mut(&Claim::of(service, session)) {
            attempts.end(&session.participant_id, ending);
        }
    }

    /// What `event` of `service` says about the life of sessions: a
    /// replacement notice ends the replaced one for each agent it names, and
    /// a roster ends each session it leaves out.
    fn note(&mut self, service: &str, event: &SfuEvent) {
        match event {
            SfuEvent::SessionReplaced(replaced) => {
                let room = event_room(event);
                for agent_did in event.recipients() {
                    let session = SfuSessionRef {
                        room: room.clone(),
                        agent_did,
                        participant_id: replaced.participant_id.clone(),
                    };
                    self.end(service, &session, Ending::Replaced);
                }
            }
            SfuEvent::Roster { roster, .. } => {
                self.note_roster(service, &event_room(event), roster)
            }
            _ => {}
        }
    }

    /// Apply the roster of `service` for `room`: it lists every session
    /// that is in that instance of the room.
    fn note_roster(&mut self, service: &str, room: &SfuRoomRef, roster: &SfuRoomRoster) {
        let mut gone = Vec::new();
        for (session, placed) in self.sessions.iter_mut() {
            if placed.service != service
                || session.room != *room
                || placed.instance != roster.room_instance
            {
                continue;
            }
            let listed = roster
                .participants
                .iter()
                .any(|p| p.participant_id == session.participant_id);
            if listed {
                placed.listed_at = placed.listed_at.max(roster.revision);
            } else if roster.revision > placed.listed_at {
                gone.push(session.clone());
            }
        }
        for session in gone {
            self.sessions.pop(&session);
        }
        for (claim, attempts) in &mut self.pending {
            if claim.service == service && claim.room == *room {
                attempts.note(roster);
            }
        }
    }
}

/// An agent in a room on a service.
#[derive(Clone, PartialEq, Eq, Hash)]
struct Claim {
    service: String,
    room: SfuRoomRef,
    agent_did: String,
}

impl Claim {
    /// The claim of `session`'s agent in its room on `service`.
    fn of(service: &str, session: &SfuSessionRef) -> Claim {
        Claim {
            service: service.to_string(),
            room: session.room.clone(),
            agent_did: session.agent_did.clone(),
        }
    }
}

/// The joins and resumes of one claim in flight, and what happened to the
/// claim while they were.
#[derive(Default)]
struct Attempts {
    joins: usize,
    /// How many resumes of each participant id are in flight.
    resumes: HashMap<String, usize>,
    /// Events that wait for a placement, at most [`HELD_EVENTS`], oldest
    /// first: those about a session that is not placed yet, and those that
    /// name a room instance, which only the reply of a join or resume tells.
    /// [`SfuSessions::place`] gives back those that may be of the placed
    /// session; the rest go with the claim.
    held: Vec<Held>,
    /// The newest roster of each instance of the room that came meanwhile, at
    /// most [`HELD_EVENTS`] instances: a session that it leaves out has ended
    /// before its reply came.
    rosters: Vec<SeenRoster>,
    /// The sessions that ended meanwhile, at most [`ENDED_KEPT`].
    ended: Vec<(String, Ending)>,
}

/// An event that waits for a placement, with the stream that carried it.
pub(crate) struct Held {
    event: SfuEvent,
    origin: EventOrigin,
}

/// How a session ended.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Ending {
    /// Left, stopped, refused or lost.
    Left,
    /// A newer join of its device took its place: the agent must stop.
    Replaced,
}

/// What [`SfuSessions::place`] did.
pub(crate) enum Placing {
    /// Placed, and the events held for it are published.
    Placed,
    /// Not placed: the session lives on another service. A service cannot
    /// take a session over by naming it.
    Taken,
    /// Not placed: the session ended before its reply came.
    Ended(Ending),
}

/// Which sessions one roster listed.
struct SeenRoster {
    instance: String,
    revision: u64,
    sessions: Vec<String>,
}

impl Attempts {
    fn note(&mut self, roster: &SfuRoomRoster) {
        let seen = SeenRoster {
            instance: roster.room_instance.clone(),
            revision: roster.revision,
            sessions: roster
                .participants
                .iter()
                .map(|p| p.participant_id.clone())
                .collect(),
        };
        match self
            .rosters
            .iter_mut()
            .find(|known| known.instance == seen.instance)
        {
            Some(known) if known.revision <= seen.revision => *known = seen,
            Some(_) => {}
            None => {
                if self.rosters.len() >= HELD_EVENTS {
                    self.rosters.remove(0);
                }
                self.rosters.push(seen);
            }
        }
    }

    fn end(&mut self, participant_id: &str, ending: Ending) {
        match self.ended.iter_mut().find(|(pid, _)| pid == participant_id) {
            // A replacement says more than the departure that follows it.
            Some((_, known)) if ending == Ending::Replaced => *known = ending,
            Some(_) => {}
            None => {
                if self.ended.len() >= ENDED_KEPT {
                    self.ended.remove(0);
                }
                self.ended.push((participant_id.to_string(), ending));
            }
        }
    }

    fn hold(&mut self, event: SfuEvent, origin: &EventOrigin) {
        let is_data = |event: &SfuEvent| matches!(event, SfuEvent::Data { .. });
        if self.held.len() >= HELD_EVENTS {
            // Data goes first: it can come in any number, and an offer or a
            // notice comes once.
            match self.held.iter().position(|held| is_data(&held.event)) {
                Some(oldest) => drop(self.held.remove(oldest)),
                None if is_data(&event) => return,
                None => drop(self.held.remove(0)),
            }
        }
        self.held.push(Held {
            event,
            origin: origin.clone(),
        });
    }
}

/// The most events that wait for a placement per claim. The oldest data goes
/// first, then the oldest of the rest.
const HELD_EVENTS: usize = 16;

/// The most ended sessions a claim in flight records: a stop names at most the
/// sessions of its rooms.
const ENDED_KEPT: usize = crate::sfu::MAX_ROOM_CAPACITY;

/// One join or resume in flight. Its claim admits events until this drops.
pub(crate) struct Pending {
    sessions: Arc<SfuSessions>,
    claim: Claim,
    /// The participant id of a resume; `None` for a join.
    resume: Option<String>,
}

impl Drop for Pending {
    fn drop(&mut self) {
        let mut state = self.sessions.lock();
        let Some(attempts) = state.pending.get_mut(&self.claim) else {
            return;
        };
        match &self.resume {
            None => attempts.joins -= 1,
            Some(pid) => {
                if let Some(count) = attempts.resumes.get_mut(pid) {
                    *count -= 1;
                    if *count == 0 {
                        attempts.resumes.remove(pid);
                    }
                }
            }
        }
        if attempts.joins == 0 && attempts.resumes.is_empty() {
            state.pending.remove(&self.claim);
        }
        drop(state);
        self.sessions.settled.notify_waiters();
    }
}

impl SfuSessions {
    pub(crate) fn new() -> Arc<SfuSessions> {
        Arc::new(SfuSessions {
            state: StdMutex::new(Placements {
                sessions: LruCache::new(KEPT),
                pending: HashMap::new(),
                departing: HashMap::new(),
            }),
            publishing: StdMutex::new(()),
            settled: Notify::new(),
            #[cfg(test)]
            after_placement: StdMutex::new(None),
            #[cfg(test)]
            on_wait_to_publish: StdMutex::new(None),
        })
    }

    fn lock(&self) -> std::sync::MutexGuard<'_, Placements> {
        self.state.lock().expect("sessions poisoned")
    }

    /// The service that `session` lives on, when this executor made it.
    pub(crate) fn service_of(&self, session: &SfuSessionRef) -> Option<String> {
        self.lock()
            .sessions
            .get(session)
            .map(|placed| placed.service.clone())
    }

    /// Record that `session` lives on `service` in the room `instance`,
    /// resumed with `signer`, unless it lives on another service or ended while
    /// the reply that named it was on the way. The events held for it are
    /// published from their streams before this returns.
    pub(crate) fn place(
        &self,
        session: SfuSessionRef,
        service: &str,
        instance: &str,
        signer: Option<SfuSigner>,
    ) -> Placing {
        let _order = self.publishing();
        let mut state = self.lock();
        if state
            .sessions
            .peek(&session)
            .is_some_and(|placed| placed.service != service)
        {
            return Placing::Taken;
        }
        let pid = session.participant_id.as_str();
        let mut listed_at = state
            .sessions
            .peek(&session)
            .map_or(0, |placed| placed.listed_at);
        let mut held = Vec::new();
        if let Some(attempts) = state.pending.get_mut(&Claim::of(service, &session)) {
            if let Some((_, ending)) = attempts.ended.iter().find(|(ended, _)| ended == pid) {
                return Placing::Ended(*ending);
            }
            if let Some(roster) = attempts.rosters.iter().find(|r| r.instance == instance) {
                if !roster.sessions.iter().any(|listed| listed == pid) {
                    return Placing::Ended(Ending::Left);
                }
                listed_at = listed_at.max(roster.revision);
            }
            let (ready, rest) = std::mem::take(&mut attempts.held)
                .into_iter()
                .partition(|held| event_session(&held.event).is_none_or(|about| about == pid));
            attempts.held = rest;
            held = ready;
        }
        state.sessions.put(
            session.clone(),
            Placed {
                service: service.to_string(),
                instance: instance.to_string(),
                signer,
                listed_at,
            },
        );
        drop(state);
        #[cfg(test)]
        {
            let hook = self.after_placement.lock().expect("hook poisoned").take();
            if let Some(hook) = hook {
                hook();
            }
        }
        for Held { event, origin } in held {
            origin.publish_in_order(self, service, event);
        }
        Placing::Placed
    }

    /// The turn to publish an event of a link. Events go out one at a time.
    pub(crate) fn publishing(&self) -> std::sync::MutexGuard<'_, ()> {
        #[cfg(test)]
        if matches!(
            self.publishing.try_lock(),
            Err(std::sync::TryLockError::WouldBlock)
        ) {
            let waits = self
                .on_wait_to_publish
                .lock()
                .expect("hook poisoned")
                .take();
            if let Some(waits) = waits {
                waits.send(()).ok();
            }
        }
        self.publishing.lock().expect("publishing poisoned")
    }

    /// A leave of `session` is on its way to `service`. It is kept until the
    /// service answered it ([`Self::departed`]), with the signer of the
    /// session's place, or else `signer`. A session that is not placed and
    /// has no signer cannot be resumed to be left: nothing is kept.
    pub(crate) fn depart(&self, service: &str, session: &SfuSessionRef, signer: Option<SfuSigner>) {
        let mut state = self.lock();
        let placed = state
            .sessions
            .peek(session)
            .filter(|placed| placed.service == service);
        if placed.is_none() && signer.is_none() {
            return;
        }
        let signer = placed.and_then(|placed| placed.signer.clone()).or(signer);
        state
            .departing
            .insert((service.to_string(), session.clone()), signer);
    }

    /// `service` answered the leave of `session`, or there is nothing left
    /// for it to do.
    pub(crate) fn departed(&self, service: &str, session: &SfuSessionRef) {
        let key = (service.to_string(), session.clone());
        self.lock().departing.remove(&key);
    }

    pub(crate) fn is_departing(&self, service: &str, session: &SfuSessionRef) -> bool {
        let key = (service.to_string(), session.clone());
        self.lock().departing.contains_key(&key)
    }

    /// The sessions that a new stream to `service` has to resume, with their
    /// signers, and whether the agent is leaving.
    pub(crate) fn to_reconcile(
        &self,
        service: &str,
    ) -> Vec<(SfuSessionRef, Option<SfuSigner>, bool)> {
        let state = self.lock();
        let placed = state
            .sessions
            .iter()
            .filter(|(session, placed)| {
                placed.service == service
                    && !state
                        .departing
                        .contains_key(&(service.to_string(), (*session).clone()))
            })
            .map(|(session, placed)| (session.clone(), placed.signer.clone(), false));
        let departing = state
            .departing
            .iter()
            .filter(|((of, _), _)| of == service)
            .map(|((_, session), signer)| (session.clone(), signer.clone(), true));
        placed.chain(departing).collect()
    }

    /// Whether a join or resume of `service` is in flight.
    pub(crate) fn is_pending(&self, service: &str) -> bool {
        self.lock()
            .pending
            .keys()
            .any(|claim| claim.service == service)
    }

    /// Resolves when a join or resume in flight ends after this was enabled.
    pub(crate) fn settled(&self) -> tokio::sync::futures::Notified<'_> {
        self.settled.notified()
    }

    /// Whether the executor has nothing to do on `service`: no session there,
    /// no join or resume in flight, no leave to make.
    pub(crate) fn is_idle(&self, service: &str) -> bool {
        self.is_reconciled(service, &HashSet::new())
    }

    /// Whether a stream that resumed `resumed` has the executor's state: no
    /// join or resume in flight, no leave to make, and no other session.
    pub(crate) fn is_reconciled(&self, service: &str, resumed: &HashSet<SfuSessionRef>) -> bool {
        let state = self.lock();
        !state.pending.keys().any(|claim| claim.service == service)
            && !state.departing.keys().any(|(of, _)| of == service)
            && state
                .sessions
                .iter()
                .filter(|(_, placed)| placed.service == service)
                .all(|(session, _)| resumed.contains(session))
    }

    /// `session` of `service` ended.
    pub(crate) fn unplace(&self, service: &str, session: &SfuSessionRef) {
        self.lock().end(service, session, Ending::Left);
    }

    /// What `event` of `service` says about the life of sessions, for a service
    /// whose events reach the executor's agents without [`Self::admitted`]: the
    /// executor's own, in this process.
    pub(crate) fn note(&self, service: &str, event: &SfuEvent) {
        self.lock().note(service, event);
    }

    /// A stop ended the sessions in `room` on `service` that `ended` names.
    fn unplace_ended(&self, service: &str, room: &SfuRoomRef, ended: &[String]) {
        let mut state = self.lock();
        let gone: Vec<SfuSessionRef> = state
            .sessions
            .iter()
            .filter(|(session, placed)| {
                placed.service == service
                    && session.room == *room
                    && ended.contains(&session.participant_id)
            })
            .map(|(session, _)| session.clone())
            .collect();
        for session in gone {
            state.sessions.pop(&session);
        }
        for (claim, attempts) in &mut state.pending {
            if claim.service == service && claim.room == *room {
                for participant_id in ended {
                    attempts.end(participant_id, Ending::Left);
                }
            }
        }
    }

    /// Record a join of `agent_did` in `room` that goes to `service`, until
    /// the returned value drops. Place the session before.
    pub(crate) fn pend_join(
        self: &Arc<Self>,
        service: &str,
        room: &SfuRoomRef,
        agent_did: &str,
    ) -> Pending {
        let claim = Claim {
            service: service.to_string(),
            room: room.clone(),
            agent_did: agent_did.to_string(),
        };
        self.lock().pending.entry(claim.clone()).or_default().joins += 1;
        Pending {
            sessions: self.clone(),
            claim,
            resume: None,
        }
    }

    /// Record a resume of `session` that goes to `service`, until the
    /// returned value drops. Place the session before.
    pub(crate) fn pend_resume(self: &Arc<Self>, service: &str, session: &SfuSessionRef) -> Pending {
        let claim = Claim::of(service, session);
        let pid = session.participant_id.clone();
        let mut state = self.lock();
        let attempts = state.pending.entry(claim.clone()).or_default();
        *attempts.resumes.entry(pid.clone()).or_default() += 1;
        drop(state);
        Pending {
            sessions: self.clone(),
            claim,
            resume: Some(pid),
        }
    }

    /// `event` of `service`, for those of its recipients that this executor
    /// admitted on that service. A call policy or a room target may name any
    /// host as the service, so its word alone reaches nobody.
    ///
    /// An event about one session (an offer, a replaced session, a
    /// migration) goes to the agent of that session when the session lives on
    /// `service`, in the room instance that the event names when it names one;
    /// a session that lives on another service takes nothing from this one,
    /// whatever is in flight. A session that is not placed takes it while a
    /// resume of exactly that session is in flight on `service`, unless the
    /// event names a room instance; that one, and one of a session that only a
    /// join in flight may name, waits for the reply ([`Self::place`]).
    ///
    /// An event about a room goes to the agents with a session on `service`
    /// in that room, in the instance that the event names. A roster also goes
    /// to an agent with a join in flight: the service sends it before the
    /// join's reply. While a join, or a resume of a session that is not placed,
    /// is in flight, any other such event waits for the reply, which names the
    /// instance.
    ///
    /// `None` when no recipient is left. The event ends the places it says
    /// have ended ([`Placements::note`]), also when it reaches nobody.
    /// `origin` is the stream that carried it, which publishes what waits.
    pub(crate) fn admitted(
        &self,
        service: &str,
        event: &SfuEvent,
        origin: &EventOrigin,
    ) -> Option<SfuEvent> {
        let room = event_room(event);
        let instance = event_instance(event);
        let about = event_session(event);
        let mut state = self.lock();
        let Placements {
            sessions, pending, ..
        } = &mut *state;
        // The agents that an event about a room reaches.
        let members: HashSet<&str> = match about {
            Some(_) => HashSet::new(),
            None => sessions
                .iter()
                .filter(|(session, placed)| {
                    placed.service == service
                        && session.room == room
                        && instance.is_none_or(|instance| placed.instance == instance)
                })
                .map(|(session, _)| session.agent_did.as_str())
                .collect(),
        };
        let mut admits = |agent_did: &String| {
            let claim = Claim {
                service: service.to_string(),
                room: room.clone(),
                agent_did: agent_did.clone(),
            };
            let session = |participant_id: &str| SfuSessionRef {
                room: room.clone(),
                agent_did: agent_did.clone(),
                participant_id: participant_id.to_string(),
            };
            let waits = match about {
                None => {
                    if members.contains(agent_did.as_str()) {
                        return true;
                    }
                    let Some(attempts) = pending.get(&claim) else {
                        return false;
                    };
                    if matches!(event, SfuEvent::Roster { .. }) && attempts.joins > 0 {
                        return true;
                    }
                    attempts.joins > 0
                        || attempts
                            .resumes
                            .keys()
                            .any(|pid| sessions.peek(&session(pid)).is_none())
                }
                Some(participant_id) => {
                    if let Some(placed) = sessions.peek(&session(participant_id)) {
                        return placed.service == service
                            && instance.is_none_or(|instance| placed.instance == instance);
                    }
                    let Some(attempts) = pending.get(&claim) else {
                        return false;
                    };
                    let resumed = attempts.resumes.contains_key(participant_id);
                    if resumed && instance.is_none() {
                        return true;
                    }
                    resumed || attempts.joins > 0
                }
            };
            if let Some(attempts) = pending.get_mut(&claim).filter(|_| waits) {
                attempts.hold(narrowed(event, vec![agent_did.clone()]), origin);
            }
            false
        };
        let recipients: Vec<String> = event
            .recipients()
            .into_iter()
            .filter(|agent_did| admits(agent_did))
            .collect();
        state.note(service, event);
        (!recipients.is_empty()).then(|| narrowed(event, recipients))
    }
}

/// The caller of a join or a resume: its gate ([`SfuJoinGate`]) and the
/// signer of its agent, with which a link resumes the session after it
/// opens again.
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
    /// One link per URL of another service, made on first use.
    links: StdMutex<HashMap<String, Arc<SfuLink>>>,
    /// Where each session of this executor lives. Shared with the links.
    sessions: Arc<SfuSessions>,
}

/// How many sessions the client keeps.
const KEPT: NonZeroUsize = match NonZeroUsize::new(4096) {
    Some(kept) => kept,
    None => panic!("the limit is not zero"),
};

/// A join as the RPC handler asks for it. The client adds the statement for
/// the service that it sends the join to, and the room key of the target.
pub struct SfuCallJoin {
    pub room: SfuRoomRef,
    pub agent_did: String,
    pub device_id: String,
    pub session_key: String,
    pub sdp_offer: String,
    pub accept_redirect: bool,
    pub capacity: usize,
}

/// A join's reply that names a session and not the key of its room is of no
/// use: no member could join it.
fn no_room_key() -> SfuError {
    SfuError::Failed("The SFU service answered a join without the room key".into())
}

fn another_services_session() -> SfuError {
    SfuError::Failed("The SFU service named a session of another service".into())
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
        let events: SfuEventSink = Arc::new(publish_to_clients);
        Ok(Self::install(
            Self::in_process(config, ice_servers, events).await?,
        ))
    }

    /// A client on a service of its own in this process, whose events go to
    /// `events`. The service routes them to this executor's agents itself; the
    /// client only notes which sessions they say have ended.
    async fn in_process(
        config: SfuServiceConfig,
        ice_servers: Vec<IceServerSetting>,
        events: SfuEventSink,
    ) -> Result<SfuClient, String> {
        let audience = config.audience();
        let sessions = SfuSessions::new();
        let sink: SfuEventSink = {
            let (sessions, audience, events) = (sessions.clone(), audience.clone(), events.clone());
            Arc::new(move |event| {
                sessions.note(&audience, &event);
                events(event);
            })
        };
        let hub = SfuHub::launch(config, sink).await?;
        Ok(Self::new(
            SfuTransport::InProcess(hub),
            ice_servers,
            audience,
            events,
            sessions,
        ))
    }

    /// Start the service in a child process, with its events going to
    /// [`publish_to_clients`], and make the client the executor's. Fails
    /// when the first child does not start.
    pub async fn start_process(
        config: SfuServiceConfig,
        ice_servers: Vec<IceServerSetting>,
    ) -> Result<Arc<SfuClient>, String> {
        let audience = config.audience();
        let events: SfuEventSink = Arc::new(publish_to_clients);
        let sessions = SfuSessions::new();
        let link = process::link(config, &audience, events.clone(), sessions.clone()).await?;
        Ok(Self::install(Self::new(
            SfuTransport::Link(link),
            ice_servers,
            audience,
            events,
            sessions,
        )))
    }

    /// Use the SFU service of another executor at `url`, run none here, and
    /// make the client the executor's. The connection opens on the first
    /// request.
    pub fn start_remote(url: &str, ice_servers: Vec<IceServerSetting>) -> Arc<SfuClient> {
        let events: SfuEventSink = Arc::new(publish_to_clients);
        let sessions = SfuSessions::new();
        let link = remote::link(url, events.clone(), sessions.clone());
        Self::install(Self::new(
            SfuTransport::Link(link),
            ice_servers,
            url.to_string(),
            events,
            sessions,
        ))
    }

    fn new(
        transport: SfuTransport,
        ice_servers: Vec<IceServerSetting>,
        audience: String,
        events: SfuEventSink,
        sessions: Arc<SfuSessions>,
    ) -> Self {
        SfuClient {
            transport,
            ice_servers,
            audience,
            events,
            links: StdMutex::new(HashMap::new()),
            sessions,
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

    /// Send `request` without a caller: one about a session (answer, ICE,
    /// quality, data, leave) goes to the service the session lives on, every
    /// other one to the executor's own service.
    pub async fn send(&self, request: SfuRequest) -> SfuResult {
        let service = request
            .session()
            .and_then(|session| self.sessions.service_of(session))
            .unwrap_or_else(|| self.audience.clone());
        self.request_to(&service, request, None).await
    }

    /// The transport to `service`.
    fn transport_to(&self, service: &str) -> SfuTransport {
        if service == self.audience {
            return self.transport.clone();
        }
        let link = self
            .links
            .lock()
            .expect("links poisoned")
            .entry(service.to_string())
            .or_insert_with(|| remote::link(service, self.events.clone(), self.sessions.clone()))
            .clone();
        SfuTransport::Link(link)
    }

    /// The service of a room target, as this executor reaches it: the
    /// target's URL, or the own service when the target is a local-only
    /// service of this executor. A local-only service of another executor is
    /// [`SfuError::Unreachable`]. Without a target: the service `named` by
    /// the call policy, else the own service.
    fn service_of(
        &self,
        target: Option<&SfuRoomTarget>,
        named: Option<String>,
        executor: &str,
    ) -> Result<String, SfuError> {
        match target {
            None => Ok(named.unwrap_or_else(|| self.audience.clone())),
            Some(SfuRoomTarget { url: Some(url), .. }) => Ok(url.clone()),
            Some(target) if target.executor == executor => Ok(self.audience.clone()),
            Some(target) => Err(SfuError::Unreachable(format!(
                "The SFU service of executor {} takes no joins from other executors",
                target.executor
            ))),
        }
    }

    /// Join a call for `caller`: in the room of `target` on its service, with
    /// the room key of the target. Without a target the join has no key and
    /// opens a room, on the service that the neighbourhood's call policy
    /// names, else on the own service. `executor` is the DID of this
    /// executor.
    ///
    /// The executor keeps no room key: an agent presents the key it holds.
    /// The answer names the room as a target, which the agent and every
    /// other member joins with.
    pub async fn join(
        &self,
        join: SfuCallJoin,
        target: Option<&SfuRoomTarget>,
        executor: &str,
        caller: &SfuCaller,
    ) -> Result<CallSessionInfo, SfuError> {
        let named = match target {
            Some(_) => None,
            None => config_store::stored_policy(&join.room.neighbourhood_url)
                .await
                .and_then(|policy| policy.service),
        };
        let service = self.service_of(target, named, executor)?;
        let key = target.map(|target| target.room_key.clone());
        let SfuJoined {
            mut session,
            room_key,
        } = self.join_on(&service, &join, key, caller).await?;
        if session.participant_id.is_empty() {
            return Ok(session);
        }
        let room_key = room_key.ok_or_else(no_room_key)?;
        session.room = Some(SfuRoomTarget {
            url: (service != LOCAL_AUDIENCE).then_some(service),
            executor: target
                .map(|target| target.executor.clone())
                .unwrap_or_else(|| executor.to_string()),
            room_key,
        });
        Ok(session)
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
        let service = match self.sessions.service_of(&session) {
            Some(service) => service,
            None => self.service_of(target, None, executor)?,
        };
        let proof = SfuStatement::new(
            SfuAction::Resume,
            &session.room,
            &session.agent_did,
            &session.participant_id,
            &service,
        )
        .sign(&caller.signer, now_ms())?;
        self.request_to(
            &service,
            SfuRequest::Resume(SfuResume { session, proof }),
            Some(caller),
        )
        .await
    }

    /// Open a room on the own service before anybody joins it. The first join
    /// without a key takes it and gets its key. A service on another executor
    /// refuses this ([`super::hub`]): there a join opens the room.
    pub async fn start_room(&self, start: SfuStartRoom) -> Result<SfuRoomInfo, SfuError> {
        match self.send(SfuRequest::StartRoom(start)).await? {
            SfuReply::Room(room) => Ok(room),
            other => Err(unexpected("startRoom", &other)),
        }
    }

    /// Send `request` to the service at `service`, a URL, over the one link
    /// of this executor to that URL: the executor's own service when it is the
    /// audience, else a link the client makes on first use and keeps. The
    /// statement of a join or resume names the URL as its audience.
    ///
    /// The gate rule: a join asks the caller's gate before it is sent and
    /// again on the reply, and leaves the new session when the gate no longer
    /// holds. Without a caller there is no gate, and a session the request
    /// makes is not resumed when a link opens again. The client records in its
    /// map of sessions each session that a join or resume placed on `service`,
    /// and removes each one that ended: by a leave, a stop, a refused resume or
    /// what the service's events say. A session that ended while the reply
    /// that names it was on the way is not placed: its join fails, and its
    /// resume answers that it is not listed.
    pub async fn request_to(
        &self,
        service: &str,
        request: SfuRequest,
        caller: Option<&SfuCaller>,
    ) -> SfuResult {
        let transport = self.transport_to(service);
        let gate: SfuJoinGate = caller
            .map(|caller| caller.authorised.clone())
            .unwrap_or_else(|| Arc::new(|| true));
        match request {
            SfuRequest::Join(join) => {
                if !gate() {
                    return Err(SfuError::caller_revoked());
                }
                let signer = caller.map(|caller| caller.signer.clone());
                let sessions = self.sessions.clone();
                let service = service.to_string();
                // The service sends the join's events before its reply.
                let pending = sessions.pend_join(&service, &join.room, &join.agent_did);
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
                    let placed = if !gate() {
                        Err(SfuError::caller_revoked())
                    } else if joined.room_key.is_none() {
                        Err(no_room_key())
                    } else {
                        let instance = &joined.session.room_instance;
                        match sessions.place(session.clone(), &service, instance, signer.clone()) {
                            Placing::Placed => Ok(()),
                            Placing::Taken => Err(another_services_session()),
                            Placing::Ended(Ending::Replaced) => Err(SfuError::Replaced(
                                "A newer join of this device replaced the session".into(),
                            )),
                            Placing::Ended(Ending::Left) => Err(SfuError::Failed(
                                "The session ended before the join was answered".into(),
                            )),
                        }
                    };
                    if let Err(refused) = placed {
                        let left = transport.leave(session, signer, Arc::new(|| true)).await;
                        if let Err(e) = left {
                            log::warn!("SFU: could not leave a session that was refused: {e}");
                        }
                        return Err(refused);
                    }
                    drop(pending);
                    Ok(reply)
                })
                .await
                .unwrap_or_else(|e| Err(SfuError::Failed(format!("The join failed: {e}"))))
            }
            SfuRequest::Resume(resume) => {
                let session = resume.session.clone();
                // The service sends the roster and the pending offer before
                // its reply: what names a room instance waits for the reply.
                let pending = self.sessions.pend_resume(service, &session);
                match transport.raw(SfuRequest::Resume(resume), gate).await {
                    Ok(SfuReply::Resume(reply)) if reply.listed => {
                        let Some(instance) = reply.room_instance.as_deref() else {
                            return Err(SfuError::Failed(
                                "The SFU service listed the session in no room".into(),
                            ));
                        };
                        let signer = caller.map(|caller| caller.signer.clone());
                        match self.sessions.place(session, service, instance, signer) {
                            Placing::Placed => {
                                drop(pending);
                                Ok(SfuReply::Resume(reply))
                            }
                            Placing::Taken => Err(another_services_session()),
                            // It ended while the service answered.
                            Placing::Ended(_) => Ok(SfuReply::Resume(SfuResumeResult::unlisted())),
                        }
                    }
                    result @ (Ok(_)
                    | Err(SfuError::Forbidden(_))
                    | Err(SfuError::Unauthorized(_))) => {
                        self.sessions.unplace(service, &session);
                        result
                    }
                    result @ Err(_) => result,
                }
            }
            SfuRequest::Leave(session) => {
                let left = session.clone();
                let result = transport.leave(session, None, gate).await;
                // The agent left, whatever the service answers.
                self.sessions.unplace(service, &left);
                result
            }
            SfuRequest::StopRoom(room) => {
                let result = transport
                    .raw(SfuRequest::StopRoom(room.clone()), gate)
                    .await;
                // By id: a session that joined while the stop was on its way
                // keeps its place.
                if let Ok(SfuReply::Stopped(ended)) = &result {
                    self.sessions.unplace_ended(service, &room, ended);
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

    /// The ICE servers of this executor for `member`, with TURN credentials of
    /// `member`'s own where an entry has a shared secret. It asks no service,
    /// so a call has them at once.
    pub fn ice_servers(&self, member: &str) -> Vec<IceServer> {
        let now = std::time::SystemTime::now();
        self.ice_servers
            .iter()
            .map(|server| server.for_member(member, now))
            .collect()
    }

    /// The neighbourhood's call config for `member`: its policy (`mode`,
    /// `maxMeshParticipants`) from its links, the SFU nodes and capacity
    /// from the executor's own service (unset when the policy names another
    /// one, and when the own one does not answer, which
    /// [`SfuConfig::service_unavailable`] says), and the ICE servers of this executor, with TURN credentials of
    /// `member`'s own where an entry has a shared secret.
    pub async fn get_config(
        &self,
        neighbourhood_url: &str,
        member: &str,
    ) -> Result<SfuConfig, String> {
        let policy = config_store::read_policy(neighbourhood_url).await;
        // The node fields describe the own service. A neighbourhood that
        // names another one does not need them, so no outage of the own
        // service stops its calls.
        let mut service_unavailable = false;
        let status = match &policy.service {
            Some(service) if *service != self.audience => None,
            // A call with a room target does not need the own service, so
            // its outage is a field of the config, not an error.
            _ => match self.status().await {
                Ok(status) => Some(status),
                Err(e) => {
                    log::debug!("SFU: the own service did not answer a config read: {e}");
                    service_unavailable = true;
                    None
                }
            },
        };
        Ok(SfuConfig {
            service_unavailable,
            executor_service: (self.audience != LOCAL_AUDIENCE).then(|| self.audience.clone()),
            max_participants_per_node: status.as_ref().map(|s| s.max_participants_per_node),
            preferred_sfu_did: status.as_ref().and_then(|s| s.preferred_node.clone()),
            sfu_peers: status.map(|s| s.cascade_peers).unwrap_or_default(),
            ice_servers: self.ice_servers(member),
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
    /// Errors when the service does not answer for its status.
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
    /// node and its configured cascade peers. Errors when the service does not
    /// answer for its status.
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
        Self::new(
            SfuTransport::InProcess(hub),
            ice_servers,
            audience,
            Arc::new(publish_to_clients),
            SfuSessions::new(),
        )
    }

    /// A client of a test's own whose service is at the other end of
    /// `link`. Not installed in the global slot.
    pub(crate) fn for_link_tests(link: Arc<SfuLink>, events: SfuEventSink) -> Self {
        let audience = link.service().to_string();
        let sessions = link.sessions().clone();
        Self::new(SfuTransport::Link(link), vec![], audience, events, sessions)
    }

    /// A client of a test's own whose service is the one at `url`, with its
    /// events going to `events`. Not installed in the global slot.
    pub(crate) fn for_remote_tests(url: &str, events: SfuEventSink) -> Self {
        let sessions = SfuSessions::new();
        let link = remote::link(url, events.clone(), sessions.clone());
        Self::new(
            SfuTransport::Link(link),
            vec![],
            url.to_string(),
            events,
            sessions,
        )
    }

    /// [`Self::for_remote_tests`] with `open` as the link's way to the
    /// service.
    pub(crate) fn for_opener_tests(
        url: &str,
        events: SfuEventSink,
        open: crate::sfu::link::Opener,
    ) -> Self {
        let sessions = SfuSessions::new();
        let link = SfuLink::new(
            url,
            open,
            events.clone(),
            sessions.clone(),
            false,
            remote::BACKOFF,
        );
        Self::new(
            SfuTransport::Link(link),
            vec![],
            url.to_string(),
            events,
            sessions,
        )
    }

    /// The link to `url`: the own one, or one the client made.
    pub(crate) fn remote_for(&self, url: &str) -> Option<Arc<SfuLink>> {
        match &self.transport {
            SfuTransport::Link(link) if url == self.audience => Some(link.clone()),
            _ => self.links.lock().unwrap().get(url).cloned(),
        }
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::sfu::contract::{SfuJoin, SfuResume, SfuRoomRef};
    use crate::sfu::hub::RESUME_WINDOW;
    use crate::sfu::link::{scoped_instance, Backoff, FromService, Opener, SfuStream, ToService};
    use crate::sfu::listener::{self, SfuListenConfig};
    use crate::sfu::statement::tests::{proof_for, signer_of};
    use crate::sfu::statement::SfuAction;
    use crate::sfu::types::{
        SfuCallRenegotiationOffer, SfuDataMessage, SfuMigrateEvent, SfuRefusal, SfuResumeRoster,
        SfuRoomRoster, SfuRosterParticipant, SfuSessionReplaced,
    };
    use crate::sfu::SfuResumeResult;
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
            .request_to(
                client.audience(),
                signed_join(&alice, &room, "key-1", client.audience()),
                Some(&caller_of(&alice)),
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
            .request_to(
                client.audience(),
                signed_join(&alice, &room, "key-2", "wss://other.example"),
                Some(&caller_of(&alice)),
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
            .request_to(
                client.audience(),
                signed_join(&alice, &room, "key-1", LOCAL_AUDIENCE),
                Some(&revoked),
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
            .request_to(
                client.audience(),
                signed_join(&alice, &room, "key-2", LOCAL_AUDIENCE),
                Some(&revoked_later),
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

        remote.drop_stream().await;
        assert_eq!(
            next_roster(&mut events, &alice.did).await,
            vec![pid.clone()]
        );
        assert_eq!(remote.opened(), 2);
        assert!(remote_hub.owned_by(1).is_empty());
        assert_eq!(remote_hub.owned_by(2), vec![pid.clone()]);

        // The roster comes before the link has the reply of its resume, and the
        // link takes requests from that reply on.
        tokio::time::timeout(std::time::Duration::from_secs(10), async {
            while client
                .request_to(&url, SfuRequest::Status, None)
                .await
                .is_err()
            {
                tokio::time::sleep(std::time::Duration::from_millis(10)).await;
            }
        })
        .await
        .expect("the link takes requests again");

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
                .request_to(
                    client.audience(),
                    signed_join(&alice, &room, "key-1", client.audience()),
                    Some(&caller_of(&alice)),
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

    /// When the link to a remote service opens again and the service no
    /// longer lists a session, the session is lost: the client forgets it,
    /// and its agent alone gets the room's roster without it, newer than the
    /// rosters before.
    #[tokio::test]
    async fn a_session_the_service_does_not_list_after_a_reconnect_is_lost() {
        let (service_sink, _service_events) = channel_sink();
        let (remote_hub, url) = listening_hub(service_sink, RESUME_WINDOW).await;
        let (sink, mut events) = channel_sink();
        // Each open of the link takes a permit: the test says when the link
        // may come back.
        let may_open = Arc::new(tokio::sync::Semaphore::new(1));
        let client = {
            let open = crate::sfu::remote::opener(&url);
            let gate = may_open.clone();
            let gated: crate::sfu::link::Opener = Arc::new(move || {
                let (gate, open) = (gate.clone(), open.clone());
                Box::pin(async move {
                    gate.acquire().await.expect("never closed").forget();
                    open().await
                })
            });
            SfuClient::for_opener_tests(&url, sink, gated)
        };
        let alice = Arc::new(TestSigner::generate());
        let room = room("lost");
        let for_alice = |event: SfuEvent| match event {
            SfuEvent::Roster { roster, recipients } if recipients == vec![alice.did.clone()] => {
                Some(roster)
            }
            _ => None,
        };

        let pid = session_of(
            client
                .request_to(
                    client.audience(),
                    signed_join(&alice, &room, "key-1", &url),
                    Some(&caller_of(&alice)),
                )
                .await
                .unwrap(),
        );
        // The roster came before the reply.
        let joined = for_alice(events.try_recv().unwrap()).expect("the join's roster");
        let session = SfuSessionRef {
            room: room.clone(),
            agent_did: alice.did.clone(),
            participant_id: pid.clone(),
        };
        assert_eq!(
            client.sessions.service_of(&session).as_deref(),
            Some(url.as_str())
        );

        // The service ends the session while the stream is down, so that the
        // client never gets its departure roster.
        client.remote_for(&url).unwrap().drop_stream().await;
        while !remote_hub.is_lost(1) {
            tokio::time::sleep(std::time::Duration::from_millis(5)).await;
        }
        remote_hub
            .handle(1, SfuRequest::Leave(session.clone()), Arc::new(|| true))
            .await
            .unwrap();
        may_open.add_permits(1);

        // The link forgets the session before it sends the roster without
        // it, so the first roster for alice after that is the link's.
        let without = loop {
            let event = events.recv().await.expect("the sink is open");
            if let Some(roster) = for_alice(event) {
                if client.sessions.service_of(&session).is_none() {
                    break roster;
                }
            }
        };
        assert!(without.participants.is_empty(), "{without:?}");
        assert!(without.revision > joined.revision, "{without:?}");
        assert_eq!(without.room_instance, joined.room_instance, "{without:?}");
        assert_eq!(client.sessions.service_of(&session), None);
        assert_eq!(client.remote_for(&url).unwrap().opened(), 2);
        remote_hub.service().shutdown().await;
    }

    /// A service that does not answer the connect refuses the join as
    /// unreachable: status 502 with the `sfu-unreachable` refusal.
    #[tokio::test]
    async fn a_join_to_a_service_that_cannot_be_reached_is_refused_as_unreachable() {
        let closed = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let url = format!("ws://{}", closed.local_addr().unwrap());
        drop(closed);
        let (sink, _events) = channel_sink();
        let local_hub = SfuHub::for_tests(sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let client = SfuClient::for_tests(local_hub.clone(), vec![]);
        let alice = Arc::new(TestSigner::generate());

        let refused = client
            .request_to(
                &url,
                signed_join(&alice, &room("unreachable"), "key-1", &url),
                Some(&caller_of(&alice)),
            )
            .await
            .unwrap_err();
        assert!(matches!(refused, SfuError::Unreachable(_)), "{refused:?}");
        assert_eq!(refused.status_code(), 502);
        assert_eq!(
            refused.refusal(),
            Some(crate::sfu::types::SfuRefusal::SfuUnreachable)
        );
        local_hub.service().shutdown().await;
    }

    /// A service the test plays: it reads what the executor sends and sends
    /// what it likes.
    struct PlayedService {
        requests: mpsc::UnboundedReceiver<ToService>,
        out: mpsc::UnboundedSender<FromService>,
    }

    impl PlayedService {
        async fn next(&mut self) -> (u64, SfuRequest) {
            match self.requests.recv().await.expect("the link is open") {
                ToService::Request { id, request } => (id, request),
                other => panic!("expected a request, got {other:?}"),
            }
        }

        fn event(&self, event: SfuEvent) {
            self.out.send(FromService::Event { event }).unwrap();
        }

        fn reply(&self, id: u64, result: SfuResult) {
            self.out.send(FromService::Reply { id, result }).unwrap();
        }
    }

    /// A stream and the service the test plays at its other end.
    fn played_stream() -> (SfuStream, PlayedService) {
        let (to_service, requests) = mpsc::unbounded_channel();
        let (out, from_service) = mpsc::unbounded_channel();
        let stream = SfuStream {
            to_service,
            from_service,
        };
        (stream, PlayedService { requests, out })
    }

    /// A link to `url` that opens `streams` in turn, and no other after.
    fn link_over(
        url: &str,
        events: SfuEventSink,
        sessions: Arc<SfuSessions>,
        streams: Vec<SfuStream>,
        pause: std::time::Duration,
    ) -> Arc<SfuLink> {
        let streams = StdMutex::new(std::collections::VecDeque::from(streams));
        let open: Opener = Arc::new(move || {
            let stream = streams.lock().unwrap().pop_front();
            Box::pin(async move { stream.ok_or_else(|| SfuError::Unreachable("gone".into())) })
        });
        let backoff = Backoff {
            first: pause,
            max: pause,
        };
        SfuLink::new(url, open, events, sessions, false, backoff)
    }

    /// A link to `url` whose one stream the test plays.
    fn played_link(
        url: &str,
        events: SfuEventSink,
        sessions: Arc<SfuSessions>,
    ) -> (Arc<SfuLink>, PlayedService) {
        let (stream, service) = played_stream();
        let pause = std::time::Duration::from_secs(60);
        let link = link_over(url, events, sessions, vec![stream], pause);
        (link, service)
    }

    /// A stream whose resume pass fails is closed before the link opens the
    /// next one, so a service never has two streams of one link.
    #[tokio::test]
    async fn a_stream_whose_resume_fails_is_closed() {
        let url = "ws://service";
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let alice = Arc::new(TestSigner::generate());
        let session = SfuSessionRef {
            room: room("retired"),
            agent_did: alice.did.clone(),
            participant_id: "p1".into(),
        };
        sessions.place(session.clone(), url, "i1", Some(signer_of(&alice)));
        let (first, first_service) = played_stream();
        let (second, mut second_service) = played_stream();
        let link = link_over(
            url,
            sink,
            sessions.clone(),
            vec![first, second],
            std::time::Duration::from_millis(5),
        );
        link.open_now().await.unwrap();

        drop(first_service);
        let (id, resume) = second_service.next().await;
        assert!(matches!(resume, SfuRequest::Resume(_)), "{resume:?}");
        second_service.reply(id, Err(SfuError::Failed("busy".into())));

        tokio::time::timeout(std::time::Duration::from_secs(10), async {
            assert!(second_service.requests.recv().await.is_none());
            second_service.out.closed().await;
        })
        .await
        .expect("the link closes the stream it gives up");
        // The session was not refused: the next stream resumes it.
        assert_eq!(sessions.service_of(&session).as_deref(), Some(url));
    }

    fn roster_event(room: &SfuRoomRef, pid: &str, recipients: &[&Arc<TestSigner>]) -> SfuEvent {
        SfuEvent::Roster {
            roster: SfuRoomRoster {
                neighbourhood_url: room.neighbourhood_url.clone(),
                room_name: room.room_name.clone(),
                room_instance: "i1".into(),
                revision: 1,
                participants: vec![SfuRosterParticipant {
                    agent_did: recipients[0].did.clone(),
                    participant_id: pid.into(),
                }],
            },
            recipients: recipients.iter().map(|agent| agent.did.clone()).collect(),
        }
    }

    /// One event of each kind about session `pid` of `agent` in `room`.
    fn events_naming(room: &SfuRoomRef, pid: &str, agent: &Arc<TestSigner>) -> Vec<SfuEvent> {
        let (neighbourhood_url, room_name) =
            (room.neighbourhood_url.clone(), room.room_name.clone());
        vec![
            roster_event(room, pid, &[agent]),
            SfuEvent::Data {
                message: SfuDataMessage {
                    neighbourhood_url: neighbourhood_url.clone(),
                    room_name: room_name.clone(),
                    room_instance: "i1".into(),
                    sender_participant_id: "sender".into(),
                    sender_did: "did:sender".into(),
                    channel_label: "chat".into(),
                    data: "hi".into(),
                    binary: false,
                },
                recipients: vec![agent.did.clone()],
            },
            SfuEvent::Renegotiation(SfuCallRenegotiationOffer {
                target_did: agent.did.clone(),
                participant_id: pid.into(),
                offer_id: "offer".into(),
                neighbourhood_url: neighbourhood_url.clone(),
                room_name: room_name.clone(),
                sdp_offer: "{}".into(),
                track_mapping: Default::default(),
            }),
            SfuEvent::SessionReplaced(SfuSessionReplaced {
                target_did: agent.did.clone(),
                neighbourhood_url: neighbourhood_url.clone(),
                room_name: room_name.clone(),
                participant_id: pid.into(),
            }),
            SfuEvent::Migrate(SfuMigrateEvent {
                target_did: agent.did.clone(),
                neighbourhood_url,
                room_name,
                participant_id: pid.into(),
                room_instance: "i1".into(),
                migrate_to_did: "did:other-node".into(),
            }),
        ]
    }

    /// Every event so far, as JSON.
    fn published(events: &mut mpsc::UnboundedReceiver<SfuEvent>) -> Vec<serde_json::Value> {
        std::iter::from_fn(|| events.try_recv().ok())
            .map(|event| serde_json::to_value(event).unwrap())
            .collect()
    }

    fn as_json(events: &[SfuEvent]) -> Vec<serde_json::Value> {
        events
            .iter()
            .map(|event| serde_json::to_value(event).unwrap())
            .collect()
    }

    /// `event` of the room instance `instance`.
    fn with_instance(mut event: SfuEvent, instance: &str) -> SfuEvent {
        match &mut event {
            SfuEvent::Data { message, .. } => message.room_instance = instance.into(),
            SfuEvent::Roster { roster, .. } => roster.room_instance = instance.into(),
            SfuEvent::Migrate(migrate) => migrate.room_instance = instance.into(),
            _ => {}
        }
        event
    }

    /// [`as_json`] of `events` of `service` as the executor publishes them: with
    /// the room instance bound to the service.
    fn as_published(service: &str, events: &[SfuEvent]) -> Vec<serde_json::Value> {
        let mut events = events.to_vec();
        for event in &mut events {
            let instance = match event {
                SfuEvent::Data { message, .. } => &mut message.room_instance,
                SfuEvent::Roster { roster, .. } => &mut roster.room_instance,
                SfuEvent::Migrate(migrate) => &mut migrate.room_instance,
                _ => continue,
            };
            *instance = scoped_instance(service, instance);
        }
        as_json(&events)
    }

    /// A join's answer of a played service: session `pid` in the room
    /// instance `instance`.
    fn joined_reply(room: &SfuRoomRef, pid: &str, instance: &str) -> SfuResult {
        Ok(SfuReply::Session(SfuJoined {
            session: CallSessionInfo {
                room_name: room.room_name.clone(),
                neighbourhood_url: room.neighbourhood_url.clone(),
                participant_id: pid.into(),
                room_instance: instance.into(),
                sdp_answer: "{}".into(),
                redirect_to: None,
                stream_mapping: vec![],
                room: None,
            },
            room_key: Some(SfuRoomKey::random()),
        }))
    }

    /// Join `room` for `agent` on the played `service` at `url`. The service
    /// sends the join's roster before its reply, and it must be published.
    async fn join_played(
        client: &SfuClient,
        url: &str,
        service: &mut PlayedService,
        events: &mut mpsc::UnboundedReceiver<SfuEvent>,
        agent: &Arc<TestSigner>,
        room: &SfuRoomRef,
        pid: &str,
    ) {
        let caller = caller_of(agent);
        let (joined, ()) = tokio::join!(
            client.request_to(url, signed_join(agent, room, "key", url), Some(&caller)),
            async {
                let (id, _) = service.next().await;
                service.event(roster_event(room, pid, &[agent]));
                let early = events.recv().await.expect("the sink is open");
                assert!(matches!(early, SfuEvent::Roster { .. }), "{early:?}");
                service.reply(id, joined_reply(room, pid, "i1"));
            }
        );
        joined.unwrap();
    }

    /// A service reaches only the agents that this executor admitted on it:
    /// with alice in a room on one service and bob in a room on another,
    /// neither service publishes to the other's agent, nor to its own agent
    /// about another room or session, nor after a join it refused. The roster
    /// it sends before the join reply is published.
    #[tokio::test]
    async fn a_service_reaches_only_the_agents_admitted_on_it() {
        const A: &str = "wss://a.sfu.example";
        const B: &str = "wss://b.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let (link_b, mut b) = played_link(B, sink.clone(), sessions);
        let client = SfuClient::for_link_tests(link_a, sink);
        client.links.lock().unwrap().insert(B.to_string(), link_b);

        let (alice, bob, carol) = (
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
        );
        let (one, two) = (room("one"), room("two"));
        join_played(&client, A, &mut a, &mut events, &alice, &one, "PA").await;
        join_played(&client, B, &mut b, &mut events, &bob, &two, "PB").await;

        // A join that the service refuses leaves no claim behind.
        let caller = caller_of(&carol);
        let (refused, ()) = tokio::join!(
            client.request_to(A, signed_join(&carol, &one, "key", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.reply(id, Err(SfuError::Failed("no".into())));
            }
        );
        refused.unwrap_err();

        // Each service forges events, then sends its own agent's, which come
        // through unchanged: the link keeps their order.
        for (url, service, own_room, own_pid, own, other_room, other_pid, other) in [
            (A, &a, &one, "PA", &alice, &two, "PB", &bob),
            (B, &b, &two, "PB", &bob, &one, "PA", &alice),
        ] {
            let forged = [
                events_naming(other_room, other_pid, other),
                events_naming(own_room, other_pid, other),
                events_naming(other_room, own_pid, own),
                events_naming(own_room, "PC", &carol),
            ];
            for event in forged.into_iter().flatten() {
                service.event(event);
            }
            // Events about one session of alice's or bob's own that the
            // executor does not hold.
            for event in events_naming(own_room, "unknown", own) {
                if event_session(&event).is_some() {
                    service.event(event);
                }
            }
            // A roster that also names the other agent reaches its own only.
            service.event(roster_event(own_room, own_pid, &[own, other]));
            let mut mine = events_naming(own_room, own_pid, own);
            // The replacement notice ends the session: nothing follows it.
            mine.sort_by_key(|event| matches!(event, SfuEvent::SessionReplaced(_)));
            for event in &mine {
                service.event(event.clone());
            }

            let mut expected = vec![roster_event(own_room, own_pid, &[own])];
            expected.extend(mine);
            let mut got = Vec::new();
            while got.len() < expected.len() {
                let event = events.recv().await.expect("the sink is open");
                got.push(serde_json::to_value(event).unwrap());
            }
            assert_eq!(got, as_published(url, &expected));
            assert!(published(&mut events).is_empty());
        }
    }

    /// The participant id and kind of each event, for events about one session.
    fn about_sessions(events: &[SfuEvent]) -> Vec<(&'static str, String)> {
        events
            .iter()
            .filter_map(|event| match event {
                SfuEvent::Renegotiation(e) => Some(("offer", e.participant_id.clone())),
                SfuEvent::SessionReplaced(e) => Some(("replaced", e.participant_id.clone())),
                _ => None,
            })
            .collect()
    }

    /// The events up to the next roster, which the test's service sends as
    /// its marker.
    async fn up_to_a_roster(events: &mut mpsc::UnboundedReceiver<SfuEvent>) -> Vec<SfuEvent> {
        let mut got = Vec::new();
        loop {
            let event = events.recv().await.expect("the sink is open");
            let done = matches!(event, SfuEvent::Roster { .. });
            got.push(event);
            if done {
                return got;
            }
        }
    }

    /// A join or a resume that waits on service B does not let B speak about
    /// alice's session on service A: its offer and its replacement notice are
    /// dropped, and the session stays on A, also after B refused.
    #[tokio::test]
    async fn a_pending_request_does_not_reach_a_session_of_another_service() {
        const A: &str = "wss://a.sfu.example";
        const B: &str = "wss://b.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let (link_b, mut b) = played_link(B, sink.clone(), sessions.clone());
        let client = SfuClient::for_link_tests(link_a, sink);
        client.links.lock().unwrap().insert(B.to_string(), link_b);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        join_played(&client, A, &mut a, &mut events, &alice, &one, "PA").await;
        let on_a = SfuSessionRef {
            room: one.clone(),
            agent_did: alice.did.clone(),
            participant_id: "PA".into(),
        };

        let caller = caller_of(&alice);
        for request in [
            signed_join(&alice, &one, "key-b", B),
            signed_resume(&alice, &one, "PB", B),
        ] {
            let (refused, ()) = tokio::join!(client.request_to(B, request, Some(&caller)), async {
                let (id, _) = b.next().await;
                for event in events_naming(&one, "PA", &alice) {
                    if event_session(&event).is_some() {
                        b.event(event);
                    }
                }
                b.event(roster_event(&one, "PB", &[&alice]));
                b.reply(id, Err(SfuError::Failed("no".into())));
            });
            refused.unwrap_err();
            // The link published what B sent before it gave the reply. A
            // pending resume holds the roster, so none marks the end.
            let got: Vec<SfuEvent> = std::iter::from_fn(|| events.try_recv().ok()).collect();
            assert_eq!(about_sessions(&got), []);
            assert_eq!(sessions.service_of(&on_a).as_deref(), Some(A));
        }
    }

    /// A pending resume admits events about its own session only. A pending
    /// join holds back an offer, as its session has no id yet, and publishes it
    /// once the reply names that session; one about another session is dropped.
    #[tokio::test]
    async fn a_pending_request_admits_events_of_its_own_session_only() {
        const A: &str = "wss://a.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions);
        let client = SfuClient::for_link_tests(link_a, sink);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let caller = caller_of(&alice);
        let offer = |pid: &str| events_naming(&one, pid, &alice).remove(2);

        let (resumed, ()) = tokio::join!(
            client.request_to(A, signed_resume(&alice, &one, "P1", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.event(offer("other"));
                a.event(offer("P1"));
                a.reply(id, Err(SfuError::Failed("no".into())));
            }
        );
        resumed.unwrap_err();
        // The link handled both offers before the reply.
        let got: Vec<SfuEvent> = std::iter::from_fn(|| events.try_recv().ok()).collect();
        assert_eq!(about_sessions(&got), [("offer", "P1".to_string())]);

        let (joined, ()) = tokio::join!(
            client.request_to(A, signed_join(&alice, &one, "key", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.event(offer("other"));
                a.event(offer("P2"));
                a.event(roster_event(&one, "P2", &[&alice]));
                assert_eq!(about_sessions(&up_to_a_roster(&mut events).await), []);
                a.reply(id, joined_reply(&one, "P2", "i1"));
            }
        );
        joined.unwrap();
        a.event(roster_event(&one, "P2", &[&alice]));
        assert_eq!(
            about_sessions(&up_to_a_roster(&mut events).await),
            [("offer", "P2".to_string())]
        );
    }

    /// A replacement notice that beats the reply of the join that made its
    /// session ends that session: the join fails as replaced, so its agent
    /// stops, and the late reply does not restore it.
    #[tokio::test]
    async fn a_replacement_that_beats_the_join_reply_leaves_no_session() {
        const A: &str = "wss://a.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let client = SfuClient::for_link_tests(link_a, sink);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let caller = caller_of(&alice);

        let (joined, ()) = tokio::join!(
            client.request_to(A, signed_join(&alice, &one, "key", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.event(roster_event(&one, "P1", &[&alice]));
                events.recv().await.expect("the join's roster");
                a.event(events_naming(&one, "P1", &alice).remove(3));
                a.reply(id, joined_reply(&one, "P1", "i1"));
                answer_leave(&mut a).await;
            }
        );
        assert!(matches!(joined, Err(SfuError::Replaced(_))), "{joined:?}");

        let session = SfuSessionRef {
            room: one,
            agent_did: alice.did.clone(),
            participant_id: "P1".into(),
        };
        assert_eq!(sessions.service_of(&session), None);
    }

    /// The room instance of each roster and data message.
    fn instances(events: &[SfuEvent]) -> Vec<String> {
        events
            .iter()
            .filter_map(|event| match event {
                SfuEvent::Data { message, .. } => Some(message.room_instance.clone()),
                SfuEvent::Roster { roster, .. } => Some(roster.room_instance.clone()),
                SfuEvent::Migrate(migrate) => Some(migrate.room_instance.clone()),
                _ => None,
            })
            .collect()
    }

    /// Alice has a device on service A and one on service B, in rooms of one
    /// name. A migration names the session it is about, so she knows which call
    /// it is for, and B cannot send one about the call on A.
    #[tokio::test]
    async fn a_migration_names_the_call_it_is_for() {
        const A: &str = "wss://a.sfu.example";
        const B: &str = "wss://b.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let (link_b, mut b) = played_link(B, sink.clone(), sessions);
        let client = SfuClient::for_link_tests(link_a, sink);
        client.links.lock().unwrap().insert(B.to_string(), link_b);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        join_played(&client, A, &mut a, &mut events, &alice, &one, "PA").await;
        join_played(&client, B, &mut b, &mut events, &alice, &one, "PB").await;

        let migrate = |pid: &str| events_naming(&one, pid, &alice).remove(4);
        for (url, service, own, other) in [(A, &a, "PA", "PB"), (B, &b, "PB", "PA")] {
            service.event(migrate(other));
            service.event(migrate(own));
            // The marker: the link keeps the order of its service's events.
            service.event(roster_event(&one, own, &[&alice]));
            let got = published(&mut events_up_to_a_roster(&mut events).await);
            assert_eq!(got.len(), 2, "{got:?}");
            assert_eq!(got[0]["body"]["participantId"], own, "{got:?}");
            assert_eq!(
                got[0]["body"]["roomInstance"],
                scoped_instance(url, "i1"),
                "{got:?}"
            );
        }
    }

    /// The events up to the next roster, in a channel of their own.
    async fn events_up_to_a_roster(
        events: &mut mpsc::UnboundedReceiver<SfuEvent>,
    ) -> mpsc::UnboundedReceiver<SfuEvent> {
        let (tx, rx) = mpsc::unbounded_channel();
        for event in up_to_a_roster(events).await {
            tx.send(event).unwrap();
        }
        rx
    }

    /// A service answers a join with a session and no room key: the join fails,
    /// the session is left there, and the executor does not hold it.
    #[tokio::test]
    async fn a_join_answered_without_a_room_key_places_nothing() {
        const A: &str = "wss://a.sfu.example";
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let client = SfuClient::for_link_tests(link_a, sink);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let join = SfuCallJoin {
            room: one.clone(),
            agent_did: alice.did.clone(),
            device_id: "laptop".into(),
            session_key: "key".into(),
            sdp_offer: offer(),
            accept_redirect: false,
            capacity: 8,
        };
        let target = SfuRoomTarget {
            url: Some(A.into()),
            executor: "did:executor".into(),
            room_key: SfuRoomKey::random(),
        };
        let caller = caller_of(&alice);

        let (joined, left) = tokio::join!(
            client.join(join, Some(&target), "did:executor", &caller),
            async {
                let (id, _) = a.next().await;
                let Ok(SfuReply::Session(mut joined)) = joined_reply(&one, "P1", "i1") else {
                    unreachable!("a join reply is a session");
                };
                joined.room_key = None;
                a.reply(id, Ok(SfuReply::Session(joined)));
                let left = tokio::time::timeout(std::time::Duration::from_secs(10), a.next()).await;
                left.ok().map(|(id, left)| {
                    a.reply(id, Ok(SfuReply::Done(true)));
                    left
                })
            }
        );
        assert!(matches!(joined, Err(SfuError::Failed(_))), "{joined:?}");
        let session = SfuSessionRef {
            room: one,
            agent_did: alice.did.clone(),
            participant_id: "P1".into(),
        };
        assert_eq!(sessions.service_of(&session), None);
        assert_eq!(left, Some(SfuRequest::Leave(session)));
    }

    /// Alice has a device on service A and one on service B, in rooms of one
    /// name. B's rosters and data reach the call of its own session only: not
    /// A's call when B names A's instance, in an event or in a join's reply.
    #[tokio::test]
    async fn a_service_cannot_reach_the_room_instance_of_another() {
        const A: &str = "wss://a.sfu.example";
        const B: &str = "wss://b.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let (link_b, mut b) = played_link(B, sink.clone(), sessions);
        let client = SfuClient::for_link_tests(link_a, sink);
        client.links.lock().unwrap().insert(B.to_string(), link_b);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let caller = caller_of(&alice);
        // The instance that the call of a session carries, as its join's
        // reply and its events give it.
        let mut calls = Vec::new();
        for (url, pid, claimed) in [(A, "PA", "ia"), (B, "PB", "ib"), (B, "PB2", "ia")] {
            let service = if url == A { &mut a } else { &mut b };
            let (joined, ()) = tokio::join!(
                client.request_to(url, signed_join(&alice, &one, pid, url), Some(&caller)),
                async {
                    let (id, _) = service.next().await;
                    service.reply(id, joined_reply(&one, pid, claimed));
                }
            );
            let SfuReply::Session(joined) = joined.unwrap() else {
                panic!("a join is answered with a session");
            };
            calls.push(joined.session.room_instance);
        }
        let (call_a, call_b, lied) = (&calls[0], &calls[1], &calls[2]);
        assert_ne!(call_a, call_b);
        assert_ne!(call_a, lied, "B named A's instance in its reply");

        // B sends events naming A's instance, its own, and one of no session:
        // rosters, data and migrations of its own sessions, and a migration of
        // A's session.
        for instance in ["ia", "ib", "nobody"] {
            // A roster lists the session that the instance holds.
            let listed = if instance == "ia" { "PB2" } else { "PB" };
            let mut events = events_naming(&one, listed, &alice);
            events.push(events_naming(&one, "PA", &alice).remove(4));
            for event in events {
                if matches!(
                    event,
                    SfuEvent::Data { .. } | SfuEvent::Roster { .. } | SfuEvent::Migrate(_)
                ) {
                    b.event(with_instance(event, instance));
                }
            }
        }
        b.event(events_naming(&one, "PB", &alice).remove(2));
        let mut got = Vec::new();
        while !matches!(got.last(), Some(SfuEvent::Renegotiation(_))) {
            got.push(events.recv().await.expect("the sink is open"));
        }
        // Per session of B, its roster, data and migration; of "nobody", where
        // no session is, nothing.
        let of_b = |instance: &str| scoped_instance(B, instance);
        assert_eq!(of_b("ia"), *lied);
        assert_eq!(of_b("ib"), *call_b);
        assert_eq!(
            instances(&got),
            [lied, lied, lied, call_b, call_b, call_b].map(Clone::clone)
        );
        let migrated: Vec<&str> = got
            .iter()
            .filter_map(|event| match event {
                SfuEvent::Migrate(migrate) => Some(migrate.participant_id.as_str()),
                _ => None,
            })
            .collect();
        assert_eq!(migrated, ["PB2", "PB"], "never A's session");
    }

    /// A join's reply that names a session of another service is refused and
    /// left there, and the session stays where it was.
    #[tokio::test]
    async fn a_join_reply_cannot_take_a_session_of_another_service() {
        const A: &str = "wss://a.sfu.example";
        const B: &str = "wss://b.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let (link_b, mut b) = played_link(B, sink.clone(), sessions.clone());
        let client = SfuClient::for_link_tests(link_a, sink);
        client.links.lock().unwrap().insert(B.to_string(), link_b);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        join_played(&client, A, &mut a, &mut events, &alice, &one, "PA").await;

        let caller = caller_of(&alice);
        let (refused, left) = tokio::join!(
            client.request_to(B, signed_join(&alice, &one, "key-b", B), Some(&caller)),
            async {
                let (id, _) = b.next().await;
                b.reply(id, joined_reply(&one, "PA", "ib"));
                let (id, left) = b.next().await;
                b.reply(id, Ok(SfuReply::Done(true)));
                left
            }
        );
        assert!(matches!(refused, Err(SfuError::Failed(_))), "{refused:?}");
        assert!(matches!(left, SfuRequest::Leave(_)), "{left:?}");
        let on_a = SfuSessionRef {
            room: one,
            agent_did: alice.did.clone(),
            participant_id: "PA".into(),
        };
        assert_eq!(sessions.service_of(&on_a).as_deref(), Some(A));
    }

    /// A resume places its session in the room instance of the reply, bound
    /// to the service as the instance of its events is: they reach the agent.
    #[tokio::test]
    async fn a_resumed_session_gets_the_events_of_its_room_instance() {
        const A: &str = "wss://a.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions);
        let client = SfuClient::for_link_tests(link_a, sink);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");

        let caller = caller_of(&alice);
        let (resumed, ()) = tokio::join!(
            client.request_to(A, signed_resume(&alice, &one, "PA", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                let roster = SfuResumeRoster {
                    revision: 1,
                    participants: vec![],
                };
                let listed = SfuResumeResult::listed(None, roster, "i1".into());
                a.reply(id, Ok(SfuReply::Resume(listed)));
            }
        );
        let Ok(SfuReply::Resume(resumed)) = resumed else {
            panic!("the resume is listed: {resumed:?}");
        };
        assert_eq!(resumed.room_instance, Some(scoped_instance(A, "i1")));
        let roster = roster_event(&one, "PA", &[&alice]);
        a.event(roster.clone());
        let got = events.recv().await.expect("the sink is open");
        assert_eq!(as_json(&[got]), as_published(A, &[roster]));
    }

    /// A session that was replaced, and the sessions of a stopped room, end the
    /// service's reach to their agents there.
    #[tokio::test]
    async fn a_replaced_session_and_a_stopped_room_end_their_admission() {
        const A: &str = "wss://a.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let client = SfuClient::for_link_tests(link_a, sink);
        let (alice, bob, carol) = (
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
        );
        let (one, two) = (room("one"), room("two"));
        join_played(&client, A, &mut a, &mut events, &alice, &one, "PA").await;
        join_played(&client, A, &mut a, &mut events, &bob, &one, "PB").await;

        let replaced = SfuEvent::SessionReplaced(SfuSessionReplaced {
            target_did: alice.did.clone(),
            neighbourhood_url: one.neighbourhood_url.clone(),
            room_name: one.room_name.clone(),
            participant_id: "PA".into(),
        });
        a.event(replaced.clone());
        // Alice's session is gone: only bob's roster comes through.
        a.event(roster_event(&one, "PA", &[&alice]));
        a.event(roster_event(&one, "PB", &[&bob]));
        for expected in [replaced, roster_event(&one, "PB", &[&bob])] {
            let got = events.recv().await.expect("the sink is open");
            assert_eq!(as_json(&[got]), as_published(A, &[expected]));
        }

        let (stopped, ()) = tokio::join!(
            client.request_to(A, SfuRequest::StopRoom(one.clone()), None),
            async {
                let (id, _) = a.next().await;
                a.reply(id, Ok(SfuReply::Stopped(vec!["PB".into()])));
            }
        );
        stopped.unwrap();
        join_played(&client, A, &mut a, &mut events, &carol, &two, "PC").await;
        a.event(roster_event(&one, "PB", &[&bob]));
        a.event(roster_event(&two, "PC", &[&carol]));
        let got = events.recv().await.expect("the sink is open");
        assert_eq!(
            as_json(&[got]),
            as_published(A, &[roster_event(&two, "PC", &[&carol])])
        );
    }

    /// A roster of `room` at `revision` that lists nobody, for `agent`: what a
    /// service tells the last session that it left.
    fn departure_event(room: &SfuRoomRef, revision: u64, agent: &Arc<TestSigner>) -> SfuEvent {
        SfuEvent::Roster {
            roster: SfuRoomRoster {
                neighbourhood_url: room.neighbourhood_url.clone(),
                room_name: room.room_name.clone(),
                room_instance: "i1".into(),
                revision,
                participants: vec![],
            },
            recipients: vec![agent.did.clone()],
        }
    }

    /// A newer roster that leaves a session out ends its admission, also when
    /// it arrives before the join's reply; an older one says nothing about it.
    #[tokio::test]
    async fn a_roster_without_a_session_ends_its_admission() {
        const A: &str = "wss://a.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let client = SfuClient::for_link_tests(link_a, sink);
        let (alice, bob) = (
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
        );
        let (one, two) = (room("one"), room("two"));
        let session = |room: &SfuRoomRef, agent: &Arc<TestSigner>, pid: &str| SfuSessionRef {
            room: room.clone(),
            agent_did: agent.did.clone(),
            participant_id: pid.into(),
        };
        join_played(&client, A, &mut a, &mut events, &alice, &one, "PA").await;
        let alices = session(&one, &alice, "PA");

        a.event(departure_event(&one, 0, &alice));
        events.recv().await.expect("the sink is open");
        assert!(sessions.service_of(&alices).is_some(), "an older roster");
        a.event(departure_event(&one, 2, &alice));
        events.recv().await.expect("the departure is told");
        assert_eq!(sessions.service_of(&alices), None);

        let caller = caller_of(&bob);
        let (joined, ()) = tokio::join!(
            client.request_to(A, signed_join(&bob, &two, "key", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.event(roster_event(&two, "PB", &[&bob]));
                events.recv().await.expect("the join's roster");
                a.event(departure_event(&two, 2, &bob));
                events.recv().await.expect("the departure is told");
                a.reply(id, joined_reply(&two, "PB", "i1"));
                answer_leave(&mut a).await;
            }
        );
        assert!(matches!(joined, Err(SfuError::Failed(_))), "{joined:?}");
        assert_eq!(sessions.service_of(&session(&two, &bob, "PB")), None);
    }

    /// A resume's reply of a listed session in the room instance `instance`.
    fn listed_reply(instance: Option<&str>) -> SfuResult {
        let roster = SfuResumeRoster {
            revision: 1,
            participants: vec![],
        };
        let mut reply = SfuResumeResult::listed(None, roster, "unused".into());
        reply.room_instance = instance.map(str::to_string);
        Ok(SfuReply::Resume(reply))
    }

    fn unlisted(result: &SfuResult) -> bool {
        matches!(result, Ok(SfuReply::Resume(reply)) if !reply.listed)
    }

    fn session_in(room: &SfuRoomRef, agent: &Arc<TestSigner>, pid: &str) -> SfuSessionRef {
        SfuSessionRef {
            room: room.clone(),
            agent_did: agent.did.clone(),
            participant_id: pid.into(),
        }
    }

    const A: &str = "wss://a.sfu.example";

    /// A client whose service on [`A`] the test plays.
    fn played_client() -> (
        SfuClient,
        PlayedService,
        Arc<SfuSessions>,
        mpsc::UnboundedReceiver<SfuEvent>,
    ) {
        let (sink, events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link, service) = played_link(A, sink.clone(), sessions.clone());
        let client = SfuClient::for_link_tests(link, sink);
        (client, service, sessions, events)
    }

    /// An event that comes while a placement publishes what it held goes
    /// out after those.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn a_later_event_does_not_overtake_the_held_ones() {
        let (client, mut a, sessions, mut events) = played_client();
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let held = events_naming(&one, "PA", &alice).remove(1);
        let mut later = held.clone();
        if let SfuEvent::Data { message, .. } = &mut later {
            message.data = "later".into();
        }
        let caller = caller_of(&alice);

        let (resumed, ()) = tokio::join!(
            client.request_to(A, signed_resume(&alice, &one, "PA", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.event(held.clone());
                let placed = sessions.clone();
                let out = a.out.clone();
                let next = FromService::Event {
                    event: later.clone(),
                };
                *sessions.after_placement.lock().unwrap() = Some(Box::new(move || {
                    let (waits, reader_waits) = std::sync::mpsc::channel();
                    *placed.on_wait_to_publish.lock().unwrap() = Some(waits);
                    // Sent off the runtime: the reader must not wait for
                    // this thread to be scheduled.
                    std::thread::spawn(move || out.send(next).unwrap())
                        .join()
                        .unwrap();
                    // The reader has `later` and waits for its turn.
                    reader_waits
                        .recv_timeout(std::time::Duration::from_secs(10))
                        .expect("the reader waits for the held events to be out");
                }));
                a.reply(id, listed_reply(Some("i1")));
            }
        );
        resumed.unwrap();
        let both = async {
            let first = events.recv().await.expect("the sink is open");
            let second = events.recv().await.expect("the sink is open");
            [first, second]
        };
        let published = tokio::time::timeout(std::time::Duration::from_secs(10), both)
            .await
            .expect("both events are published");
        assert_eq!(as_json(&published), as_published(A, &[held, later]));
    }

    /// A resume of a session that this executor has not placed knows its room
    /// instance from its reply only: what names an instance waits for it, and
    /// reaches the agent only from the instance that the reply names.
    #[tokio::test]
    async fn a_pending_resume_holds_events_of_a_room_instance_until_its_reply() {
        let (client, mut a, _sessions, mut events) = played_client();
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let data = events_naming(&one, "PA", &alice).remove(1);
        let offer = events_naming(&one, "PA", &alice).remove(2);
        let caller = caller_of(&alice);

        let (resumed, ()) = tokio::join!(
            client.request_to(A, signed_resume(&alice, &one, "PA", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.event(with_instance(data.clone(), "other"));
                a.event(data.clone());
                // An offer names the session itself: it does not wait.
                a.event(offer.clone());
                let first = events.recv().await.expect("the sink is open");
                assert_eq!(as_json(&[first]), as_published(A, &[offer.clone()]));
                a.reply(id, listed_reply(Some("i1")));
            }
        );
        resumed.unwrap();
        assert_eq!(published(&mut events), as_published(A, &[data]));
    }

    /// A join's held events are published only while the stream that carried
    /// them is not retired.
    #[tokio::test]
    async fn held_join_events_go_with_their_retired_stream() {
        for retire in [false, true] {
            let (client, mut a, _sessions, mut events) = played_client();
            let alice = Arc::new(TestSigner::generate());
            let one = room("one");
            let offer = events_naming(&one, "PA", &alice).remove(2);
            let link = client.remote_for(A).unwrap();
            // The gate is asked again between the reply and the held events.
            let asked = Arc::new(std::sync::atomic::AtomicUsize::new(0));
            let caller = SfuCaller {
                authorised: Arc::new(move || {
                    if asked.fetch_add(1, std::sync::atomic::Ordering::SeqCst) == 1 && retire {
                        link.retire_now();
                    }
                    true
                }),
                signer: signer_of(&alice),
            };

            let (joined, ()) = tokio::join!(
                client.request_to(A, signed_join(&alice, &one, "key", A), Some(&caller)),
                async {
                    let (id, _) = a.next().await;
                    a.event(offer.clone());
                    a.reply(id, joined_reply(&one, "PA", "i1"));
                }
            );
            joined.unwrap();
            let expected = if retire {
                vec![]
            } else {
                as_published(A, &[offer])
            };
            assert_eq!(published(&mut events), expected, "retired: {retire}");
        }
    }

    /// A peer can send data once the join's session is in the media loop, so
    /// before the reply. It waits for the reply, which names the room instance.
    #[tokio::test]
    async fn data_before_a_joins_reply_waits_for_its_room_instance() {
        let (client, mut a, _sessions, mut events) = played_client();
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let data = events_naming(&one, "PA", &alice).remove(1);
        let caller = caller_of(&alice);

        let (joined, ()) = tokio::join!(
            client.request_to(A, signed_join(&alice, &one, "key", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.event(with_instance(data.clone(), "other"));
                a.event(data.clone());
                a.reply(id, joined_reply(&one, "PA", "i1"));
            }
        );
        joined.unwrap();
        assert_eq!(published(&mut events), as_published(A, &[data]));
    }

    /// Data that waits for a join's reply does not push out the offer that
    /// waits for it too.
    #[tokio::test]
    async fn held_data_does_not_push_out_a_held_offer() {
        let (client, mut a, _sessions, mut events) = played_client();
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let data = events_naming(&one, "PA", &alice).remove(1);
        let offer = events_naming(&one, "PA", &alice).remove(2);
        let caller = caller_of(&alice);

        let (joined, ()) = tokio::join!(
            client.request_to(A, signed_join(&alice, &one, "key", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.event(offer.clone());
                for _ in 0..HELD_EVENTS {
                    a.event(data.clone());
                }
                a.reply(id, joined_reply(&one, "PA", "i1"));
            }
        );
        joined.unwrap();
        let mut expected = vec![offer];
        expected.resize(HELD_EVENTS, data);
        assert_eq!(published(&mut events), as_published(A, &expected));
    }

    /// The stream can end right after a join's reply. The candidates that the
    /// caller then trickles wait for the link to have resumed the session.
    #[tokio::test]
    async fn a_candidate_sent_while_the_link_resumes_its_session_arrives() {
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let session = session_in(&one, &alice, "PA");
        sessions.place(session.clone(), A, "i1", Some(signer_of(&alice)));
        let (first, first_service) = played_stream();
        let (second, mut service) = played_stream();
        let pause = std::time::Duration::from_millis(5);
        let link = link_over(A, sink.clone(), sessions, vec![first, second], pause);
        let client = SfuClient::for_link_tests(link.clone(), sink);
        link.open_now().await.unwrap();
        drop(first_service);
        let (resume, _) = service.next().await;

        let candidate = SfuRequest::AddIceCandidate(crate::sfu::contract::SfuIceCandidate {
            session,
            candidate: "candidate:1 1 udp 1 10.0.0.1 9 typ host".into(),
        });
        let mut sent = std::pin::pin!(client.request_to(A, candidate.clone(), None));
        let early = futures::poll!(sent.as_mut());
        assert!(early.is_pending(), "{early:?}");

        service.reply(resume, listed_reply(Some("i1")));
        let (sent, ()) = tokio::join!(sent, async {
            let (id, request) = service.next().await;
            assert_eq!(request, candidate);
            service.reply(id, Ok(SfuReply::Done(true)));
        });
        assert!(matches!(sent, Ok(SfuReply::Done(true))), "{sent:?}");
    }

    /// A leave whose reply did not come may never have left this executor. It
    /// is kept, and the next stream makes it.
    #[tokio::test(start_paused = true)]
    async fn a_leave_that_times_out_is_made_again_on_the_next_stream() {
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let alice = Arc::new(TestSigner::generate());
        let session = session_in(&room("one"), &alice, "PA");
        sessions.place(session.clone(), A, "i1", Some(signer_of(&alice)));
        let (first, mut first_service) = played_stream();
        let (second, mut service) = played_stream();
        let pause = std::time::Duration::from_millis(5);
        let link = link_over(A, sink.clone(), sessions, vec![first, second], pause);
        let client = SfuClient::for_link_tests(link, sink);

        let (left, _) = tokio::join!(
            client.request_to(A, SfuRequest::Leave(session.clone()), None),
            first_service.next()
        );
        assert!(matches!(left, Err(SfuError::Timeout(_))), "{left:?}");
        drop(first_service);

        let wait = std::time::Duration::from_secs(10);
        let (resume, request) = tokio::time::timeout(wait, service.next())
            .await
            .expect("the link opens again for the leave");
        assert!(matches!(request, SfuRequest::Resume(_)), "{request:?}");
        service.reply(resume, listed_reply(Some("i1")));
        let (id, request) = service.next().await;
        assert_eq!(request, SfuRequest::Leave(session));
        service.reply(id, Ok(SfuReply::Done(true)));
    }

    /// A resume is listed for its caller only when the session is placed on
    /// the service that answered.
    #[tokio::test]
    async fn a_resume_that_cannot_be_placed_is_not_listed() {
        const B: &str = "wss://b.sfu.example";
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let (link_b, mut b) = played_link(B, sink.clone(), sessions.clone());
        let client = SfuClient::for_link_tests(link_a, sink);
        client.links.lock().unwrap().insert(B.to_string(), link_b);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let caller = caller_of(&alice);
        let session = session_in(&one, &alice, "PA");

        let (first, second, ()) = tokio::join!(
            client.request_to(A, signed_resume(&alice, &one, "PA", A), Some(&caller)),
            client.request_to(B, signed_resume(&alice, &one, "PA", B), Some(&caller)),
            async {
                let (on_a, _) = a.next().await;
                let (on_b, _) = b.next().await;
                a.reply(on_a, listed_reply(Some("i1")));
                while sessions.service_of(&session).is_none() {
                    tokio::task::yield_now().await;
                }
                b.reply(on_b, listed_reply(Some("i1")));
            }
        );
        assert!(matches!(first, Ok(SfuReply::Resume(r)) if r.listed));
        assert!(matches!(second, Err(SfuError::Failed(_))), "{second:?}");
        assert_eq!(sessions.service_of(&session).as_deref(), Some(A));

        // A listed reply without a room instance places nothing.
        let (nowhere, ()) = tokio::join!(
            client.request_to(A, signed_resume(&alice, &one, "PX", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.reply(id, listed_reply(None));
            }
        );
        assert!(matches!(nowhere, Err(SfuError::Failed(_))), "{nowhere:?}");
        assert_eq!(sessions.service_of(&session_in(&one, &alice, "PX")), None);
    }

    /// A notice that replaces the session, handled after the listed reply and
    /// before the resume placed it, ends the session: the resume places
    /// nothing.
    #[tokio::test]
    async fn a_resume_does_not_restore_a_replaced_session() {
        let (client, mut a, sessions, mut events) = played_client();
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let caller = caller_of(&alice);
        let notice = events_naming(&one, "PA", &alice).remove(3);

        let (resumed, ()) = tokio::join!(
            client.request_to(A, signed_resume(&alice, &one, "PA", A), Some(&caller)),
            async {
                let (id, _) = a.next().await;
                a.reply(id, listed_reply(Some("i1")));
                a.event(notice.clone());
            }
        );
        assert!(unlisted(&resumed), "{resumed:?}");
        assert_eq!(sessions.service_of(&session_in(&one, &alice, "PA")), None);
        assert_eq!(published(&mut events), as_published(A, &[notice]));
    }

    /// A departure roster that comes while a resume is in flight ends the
    /// session, also one the executor had not placed.
    #[tokio::test]
    async fn a_departure_during_a_resume_keeps_the_session_ended() {
        for before_reply in [true, false] {
            let (client, mut a, sessions, _events) = played_client();
            let alice = Arc::new(TestSigner::generate());
            let one = room("one");
            let caller = caller_of(&alice);

            let (resumed, ()) = tokio::join!(
                client.request_to(A, signed_resume(&alice, &one, "PA", A), Some(&caller)),
                async {
                    let (id, _) = a.next().await;
                    if before_reply {
                        a.event(departure_event(&one, 2, &alice));
                    }
                    a.reply(id, listed_reply(Some("i1")));
                    if !before_reply {
                        a.event(departure_event(&one, 2, &alice));
                    }
                }
            );
            assert!(unlisted(&resumed), "before: {before_reply}: {resumed:?}");
            assert_eq!(sessions.service_of(&session_in(&one, &alice, "PA")), None);
        }
    }

    /// A join whose session ended before its reply came fails: replaced by a
    /// notice, or stopped with its room.
    #[tokio::test]
    async fn a_join_whose_session_ended_before_its_reply_fails() {
        let one = room("one");
        for replaced in [true, false] {
            let (client, mut a, sessions, _events) = played_client();
            let alice = Arc::new(TestSigner::generate());
            let caller = caller_of(&alice);
            let notice = events_naming(&one, "PA", &alice).remove(3);

            let (joined, ()) = tokio::join!(
                client.request_to(A, signed_join(&alice, &one, "key", A), Some(&caller)),
                async {
                    let (join, _) = a.next().await;
                    if replaced {
                        a.event(notice.clone());
                    } else {
                        let (stopped, ()) = tokio::join!(
                            client.request_to(A, SfuRequest::StopRoom(one.clone()), None),
                            async {
                                let (stop, _) = a.next().await;
                                a.reply(stop, Ok(SfuReply::Stopped(vec!["PA".into()])));
                            }
                        );
                        stopped.unwrap();
                    }
                    a.reply(join, joined_reply(&one, "PA", "i1"));
                    answer_leave(&mut a).await;
                }
            );
            if replaced {
                assert!(matches!(joined, Err(SfuError::Replaced(_))), "{joined:?}");
            } else {
                assert!(matches!(joined, Err(SfuError::Failed(_))), "{joined:?}");
            }
            assert_eq!(sessions.service_of(&session_in(&one, &alice, "PA")), None);
        }
    }

    /// Answer the leave that follows a refused join, when one comes.
    async fn answer_leave(service: &mut PlayedService) {
        let wait = std::time::Duration::from_secs(5);
        if let Ok((id, request)) = tokio::time::timeout(wait, service.next()).await {
            assert!(matches!(request, SfuRequest::Leave(_)), "{request:?}");
            service.reply(id, Ok(SfuReply::Done(false)));
        }
    }

    /// A client on a service in its own process, as
    /// [`SfuClient::start_in_process`] makes it, outside the global slot.
    async fn in_process_client() -> (Arc<SfuHub>, SfuClient) {
        let (sink, _events) = channel_sink();
        let client = SfuClient::in_process(SfuServiceConfig::default(), vec![], sink)
            .await
            .unwrap();
        let SfuTransport::InProcess(hub) = client.transport.clone() else {
            unreachable!("the client's own service runs in this process");
        };
        (hub, client)
    }

    /// A departure that the executor's own service tells ends the session's
    /// place, as one from a service behind a link does.
    #[tokio::test]
    async fn a_departure_on_the_own_service_ends_the_sessions_place() {
        let (hub, client) = in_process_client().await;
        let alice = Arc::new(TestSigner::generate());
        let one = room("own-departure");
        let joined = client
            .join(
                call_join(&alice, &one, "a"),
                None,
                "did:exec:a",
                &caller_of(&alice),
            )
            .await
            .unwrap();
        let session = session_in(&one, &alice, &joined.participant_id);
        assert!(client.sessions.service_of(&session).is_some());

        // Past the client, as a media peer that dies ends it.
        hub.handle(
            LOCAL_CONN,
            SfuRequest::Leave(session.clone()),
            Arc::new(|| true),
        )
        .await
        .unwrap();
        assert_eq!(client.sessions.service_of(&session), None);
        hub.service().shutdown().await;
    }

    /// A link that is open again takes no other request until it resumed its
    /// sessions: until then the service does not know them on this stream.
    #[tokio::test]
    async fn a_link_takes_no_request_until_it_resumed_its_sessions() {
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        sessions.place(
            session_in(&one, &alice, "PA"),
            A,
            "i1",
            Some(signer_of(&alice)),
        );
        let (first, first_service) = played_stream();
        let (second, mut service) = played_stream();
        let pause = std::time::Duration::from_millis(5);
        let link = link_over(A, sink, sessions, vec![first, second], pause);
        link.open_now().await.unwrap();
        drop(first_service);
        let (resume, _) = service.next().await;

        let wait = std::time::Duration::from_secs(10);
        let refused = tokio::time::timeout(wait, link.request(SfuRequest::Status))
            .await
            .expect("a request fails at once while the link resumes");
        assert!(matches!(refused, Err(SfuError::Failed(_))), "{refused:?}");

        service.reply(resume, listed_reply(Some("i1")));
        let ((), ()) = tokio::join!(
            async {
                let (id, request) = service.next().await;
                assert!(matches!(request, SfuRequest::ListRooms), "{request:?}");
                service.reply(id, Ok(SfuReply::Rooms(vec![])));
            },
            async {
                while link.request(SfuRequest::ListRooms).await.is_err() {
                    tokio::task::yield_now().await;
                }
            }
        );
    }

    /// A leave that the link refuses while it resumes still ends the session:
    /// the link leaves on the service what it resumed there meanwhile.
    #[tokio::test]
    async fn a_session_left_while_its_link_resumes_it_does_not_stay() {
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        let session = session_in(&one, &alice, "PA");
        sessions.place(session.clone(), A, "i1", Some(signer_of(&alice)));
        let (first, first_service) = played_stream();
        let (second, mut service) = played_stream();
        let pause = std::time::Duration::from_millis(5);
        let link = link_over(
            A,
            sink.clone(),
            sessions.clone(),
            vec![first, second],
            pause,
        );
        let client = SfuClient::for_link_tests(link.clone(), sink);
        link.open_now().await.unwrap();
        drop(first_service);
        let (resume, _) = service.next().await;

        client
            .request_to(A, SfuRequest::Leave(session.clone()), None)
            .await
            .unwrap_err();
        assert_eq!(sessions.service_of(&session), None);

        service.reply(resume, listed_reply(Some("i1")));
        let wait = std::time::Duration::from_secs(10);
        let (id, request) = tokio::time::timeout(wait, service.next())
            .await
            .expect("the link leaves the session that was left");
        assert_eq!(request, SfuRequest::Leave(session));
        service.reply(id, Ok(SfuReply::Done(true)));
    }

    /// A leave made after the pass resumed its session, while the pass waits
    /// for the reply to another session's leave, reaches the service too.
    #[tokio::test]
    async fn a_session_left_after_its_resume_while_another_leave_waits_does_not_stay() {
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let (alice, bob) = (
            Arc::new(TestSigner::generate()),
            Arc::new(TestSigner::generate()),
        );
        for (agent, name, pid) in [(&alice, "one", "PA"), (&bob, "two", "PB")] {
            let session = session_in(&room(name), agent, pid);
            sessions.place(session, A, "i1", Some(signer_of(agent)));
        }
        let (first, first_service) = played_stream();
        let (second, mut service) = played_stream();
        let pause = std::time::Duration::from_millis(5);
        let link = link_over(
            A,
            sink.clone(),
            sessions.clone(),
            vec![first, second],
            pause,
        );
        let client = SfuClient::for_link_tests(link.clone(), sink);
        link.open_now().await.unwrap();
        drop(first_service);

        let resumed = |request| match request {
            SfuRequest::Resume(resume) => resume.session,
            other => panic!("a resume, not {other:?}"),
        };
        let (id, request) = service.next().await;
        let early = resumed(request);
        service.reply(id, listed_reply(Some("i1")));
        let (id, request) = service.next().await;
        let late = resumed(request);
        let leave = |session: &SfuSessionRef| SfuRequest::Leave(session.clone());
        client.request_to(A, leave(&late), None).await.unwrap_err();
        service.reply(id, listed_reply(Some("i1")));
        let (id, request) = service.next().await;
        assert_eq!(request, leave(&late));

        // The other session was resumed already, and the pass still waits.
        client.request_to(A, leave(&early), None).await.unwrap_err();
        service.reply(id, Ok(SfuReply::Done(true)));
        let wait = std::time::Duration::from_secs(10);
        let (id, request) = tokio::time::timeout(wait, service.next())
            .await
            .expect("the link leaves the session that was left last");
        assert_eq!(request, leave(&early));
        service.reply(id, Ok(SfuReply::Done(true)));
    }

    /// A join answered on a stream that is lost before the session is placed
    /// is owned by the next stream: the link resumes it there.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn a_join_placed_after_its_stream_was_lost_is_resumed() {
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let (first, mut first_service) = played_stream();
        let (second, mut service) = played_stream();
        let pause = std::time::Duration::from_millis(5);
        let link = link_over(
            A,
            sink.clone(),
            sessions.clone(),
            vec![first, second],
            pause,
        );
        let client = SfuClient::for_link_tests(link.clone(), sink);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");

        // The gate is asked again between the join's reply and its placement.
        // There the stream goes, and the link decides what to do about it.
        let (hand_over, handed) = std::sync::mpsc::channel::<PlayedService>();
        let handed = std::sync::Mutex::new(handed);
        let asked = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let watched = link.clone();
        let caller = SfuCaller {
            authorised: Arc::new(move || {
                if asked.fetch_add(1, std::sync::atomic::Ordering::SeqCst) == 1 {
                    let first = handed.lock().unwrap().recv().unwrap();
                    // Dropped off the runtime: a task that this worker woke
                    // would wait behind the gate for this worker.
                    std::thread::spawn(move || drop(first)).join().unwrap();
                    let mut lost = false;
                    for _ in 0..2000 {
                        let reopening = watched.is_reopening();
                        lost |= reopening;
                        if watched.opened() == 2 || (lost && !reopening) {
                            break;
                        }
                        std::thread::sleep(std::time::Duration::from_millis(1));
                    }
                    assert!(lost || watched.opened() == 2, "the link lost no stream");
                }
                true
            }),
            signer: signer_of(&alice),
        };

        let (joined, ()) = tokio::join!(
            client.request_to(A, signed_join(&alice, &one, "key", A), Some(&caller)),
            async {
                let (id, _) = first_service.next().await;
                first_service.reply(id, joined_reply(&one, "PA", "i1"));
                hand_over.send(first_service).unwrap();
            }
        );
        joined.unwrap();

        let wait = std::time::Duration::from_secs(10);
        let (id, request) = tokio::time::timeout(wait, service.next())
            .await
            .expect("the next stream resumes the joined session");
        assert!(
            matches!(&request, SfuRequest::Resume(r) if r.session == session_in(&one, &alice, "PA")),
            "{request:?}"
        );
        service.reply(id, listed_reply(Some("i1")));
    }

    /// A join refused after its reply, when the stream is lost already: the
    /// next stream takes the session over and leaves it.
    #[tokio::test(flavor = "multi_thread", worker_threads = 4)]
    async fn a_join_refused_after_its_stream_was_lost_is_left() {
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let (first, mut first_service) = played_stream();
        let (second, mut service) = played_stream();
        let pause = std::time::Duration::from_millis(5);
        let link = link_over(
            A,
            sink.clone(),
            sessions.clone(),
            vec![first, second],
            pause,
        );
        let client = SfuClient::for_link_tests(link.clone(), sink);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");

        let (hand_over, handed) = std::sync::mpsc::channel::<PlayedService>();
        let handed = std::sync::Mutex::new(handed);
        let asked = Arc::new(std::sync::atomic::AtomicUsize::new(0));
        let watched = link.clone();
        let caller = SfuCaller {
            authorised: Arc::new(move || {
                if asked.fetch_add(1, std::sync::atomic::Ordering::SeqCst) == 0 {
                    return true;
                }
                let first = handed.lock().unwrap().recv().unwrap();
                // Dropped off the runtime, as above.
                std::thread::spawn(move || drop(first)).join().unwrap();
                let mut lost = false;
                for _ in 0..2000 {
                    lost = watched.is_reopening();
                    if lost {
                        break;
                    }
                    std::thread::sleep(std::time::Duration::from_millis(1));
                }
                assert!(lost, "the link lost no stream");
                false
            }),
            signer: signer_of(&alice),
        };

        let (joined, ()) = tokio::join!(
            client.request_to(A, signed_join(&alice, &one, "key", A), Some(&caller)),
            async {
                let (id, _) = first_service.next().await;
                first_service.reply(id, joined_reply(&one, "PA", "i1"));
                hand_over.send(first_service).unwrap();
            }
        );
        joined.unwrap_err();

        let session = session_in(&one, &alice, "PA");
        let wait = std::time::Duration::from_secs(10);
        let (id, request) = tokio::time::timeout(wait, service.next())
            .await
            .expect("the next stream takes the refused session over");
        assert!(
            matches!(&request, SfuRequest::Resume(r) if r.session == session),
            "{request:?}"
        );
        service.reply(id, listed_reply(Some("i1")));
        let (id, request) = tokio::time::timeout(wait, service.next())
            .await
            .expect("and leaves it");
        assert_eq!(request, SfuRequest::Leave(session));
        service.reply(id, Ok(SfuReply::Done(true)));
    }

    /// A stream that ends right after the last resume's reply opens again.
    #[tokio::test]
    async fn a_stream_that_ends_with_the_last_resume_reply_is_opened_again() {
        let (sink, _events) = channel_sink();
        let sessions = SfuSessions::new();
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");
        sessions.place(
            session_in(&one, &alice, "PA"),
            A,
            "i1",
            Some(signer_of(&alice)),
        );
        let (first, first_service) = played_stream();
        let (second, mut second_service) = played_stream();
        let (third, mut third_service) = played_stream();
        let pause = std::time::Duration::from_millis(5);
        let link = link_over(A, sink, sessions, vec![first, second, third], pause);
        link.open_now().await.unwrap();
        drop(first_service);
        let (resume, _) = second_service.next().await;
        // The reply and the end of the stream, with nothing between.
        second_service.reply(resume, listed_reply(Some("i1")));
        drop(second_service);

        let wait = std::time::Duration::from_secs(10);
        let (_, again) = tokio::time::timeout(wait, third_service.next())
            .await
            .expect("the link opens again");
        assert!(matches!(again, SfuRequest::Resume(_)), "{again:?}");
    }

    /// A stop ends the sessions that the service ended with it, and not one
    /// that joined while it was on its way.
    #[tokio::test]
    async fn a_stop_keeps_a_session_that_joined_after_it() {
        const A: &str = "wss://a.sfu.example";
        let (sink, mut events) = channel_sink();
        let sessions = SfuSessions::new();
        let (link_a, mut a) = played_link(A, sink.clone(), sessions.clone());
        let client = SfuClient::for_link_tests(link_a, sink);
        let alice = Arc::new(TestSigner::generate());
        let one = room("one");

        let (stopped, ()) = tokio::join!(
            client.request_to(A, SfuRequest::StopRoom(one.clone()), None),
            async {
                let (stop, _) = a.next().await;
                join_played(&client, A, &mut a, &mut events, &alice, &one, "PA").await;
                // The service ended another session than the late one.
                a.reply(stop, Ok(SfuReply::Stopped(vec!["P0".into()])));
            }
        );
        stopped.unwrap();

        let session = SfuSessionRef {
            room: one,
            agent_did: alice.did.clone(),
            participant_id: "PA".into(),
        };
        assert_eq!(sessions.service_of(&session).as_deref(), Some(A));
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

    /// A join without a target opens a room and names it as a target with the
    /// room's key. The executor keeps no key: another of its agents without the
    /// target gets a room of its own, and joins the first room only with the
    /// target. A target with another key reaches no open room: it opens one
    /// with that key. The target of a local-only service on another executor
    /// is refused with `sfu-unreachable`.
    #[tokio::test]
    async fn a_join_without_a_target_opens_a_room_that_only_its_target_reaches() {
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

        let own = client
            .join(
                call_join(&bob, &room, "b"),
                None,
                "did:exec:a",
                &caller_of(&bob),
            )
            .await
            .unwrap();
        assert_ne!(
            own.room_instance, first.room_instance,
            "bob got alice's room"
        );
        assert_ne!(own.room.unwrap().room_key, target.room_key);
        assert!(own.stream_mapping.is_empty(), "bob reached alice");

        let joined = client
            .join(
                call_join(&bob, &room, "b"),
                Some(&target),
                "did:exec:a",
                &caller_of(&bob),
            )
            .await
            .unwrap();
        assert_eq!(joined.room, Some(target.clone()));
        assert_eq!(rooms_on(&hub).await, vec![("target-own".to_string(), 2)]);

        let other = SfuRoomTarget {
            room_key: SfuRoomKey::random(),
            ..target.clone()
        };
        let apart = client
            .join(
                call_join(&carol, &room, "c"),
                Some(&other),
                "did:exec:a",
                &caller_of(&carol),
            )
            .await
            .unwrap();
        assert!(apart.stream_mapping.is_empty(), "carol reached a room");
        assert_eq!(apart.room, Some(other));
        let before = rooms_on(&hub).await;

        let dave = Arc::new(TestSigner::generate());
        let refused = client
            .join(
                call_join(&dave, &room, "d"),
                Some(&target),
                "did:exec:b",
                &caller_of(&dave),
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
            before,
            "a refused join added a session"
        );
        hub.service().shutdown().await;
    }

    /// A join without a target goes to the service that the neighbourhood's
    /// call policy names, from an executor with a service of its own, and the
    /// answer's target names that URL. `sfu.getConfig` reports the policy's
    /// service, and the executor's own public one only when it has one.
    #[tokio::test]
    async fn a_join_without_a_target_goes_to_the_service_the_policy_names() {
        use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
        use crate::types::DecoratedNeighbourhoodExpression;

        let (named_sink, _named_events) = channel_sink();
        let (named_hub, url) = listening_hub(named_sink, RESUME_WINDOW).await;
        let (own_sink, _own_events) = channel_sink();
        let own_hub = SfuHub::for_tests(own_sink, LOCAL_AUDIENCE, RESUME_WINDOW).await;
        let own = SfuClient::for_tests(own_hub.clone(), vec![]);

        let (perspective, _shapes, context) = setup_perspective_no_llm(&[]).await;
        let space = format!("neighbourhood://sfu-policy/{}", uuid::Uuid::new_v4());
        let uuid = perspective
            .persisted
            .update(|handle| {
                handle.shared_url = Some(space.clone());
                handle.neighbourhood = Some(DecoratedNeighbourhoodExpression {
                    author: crate::agent::did(),
                    ..Default::default()
                });
                handle.uuid.clone()
            })
            .await;
        crate::perspectives::register_perspective(uuid.clone(), perspective.clone());
        let policy = config_store::CallPolicy {
            service: Some(url.clone()),
            ..Default::default()
        };
        config_store::write_policy(&space, &policy, &context)
            .await
            .unwrap();

        let alice = Arc::new(TestSigner::generate());
        let room = SfuRoomRef {
            neighbourhood_url: space.clone(),
            room_name: "named".into(),
        };
        let joined = own
            .join(
                call_join(&alice, &room, "a"),
                None,
                "did:exec:a",
                &caller_of(&alice),
            )
            .await
            .unwrap();
        let target = joined.room.unwrap();
        assert_eq!(target.url.as_deref(), Some(url.as_str()));
        assert_eq!(target.executor, "did:exec:a");
        assert_eq!(rooms_on(&named_hub).await, vec![("named".to_string(), 1)]);
        assert!(rooms_on(&own_hub).await.is_empty(), "a room opened here");

        let config = own.get_config(&space, "did:key:member").await.unwrap();
        assert_eq!(config.service.as_deref(), Some(url.as_str()));
        assert_eq!(config.executor_service, None);
        let (remote_sink, _remote_events) = channel_sink();
        let using_it = SfuClient::for_remote_tests(&url, remote_sink);
        let config = using_it.get_config(&space, "did:key:member").await.unwrap();
        assert_eq!(config.executor_service.as_deref(), Some(url.as_str()));

        // The policy and the ICE servers do not need the own service. Without
        // a named one, the config says that the node fields are unknown.
        let closed = tokio::net::TcpListener::bind("127.0.0.1:0").await.unwrap();
        let down = format!("ws://{}", closed.local_addr().unwrap());
        drop(closed);
        let (down_sink, _down_events) = channel_sink();
        let cut_off = SfuClient::for_remote_tests(&down, down_sink);
        let config = cut_off.get_config(&space, "did:key:member").await.unwrap();
        assert_eq!(config.service.as_deref(), Some(url.as_str()));
        assert_eq!(config.max_participants_per_node, None);
        assert!(!config.service_unavailable);
        let config = cut_off
            .get_config("neighbourhood://no-policy", "did:key:member")
            .await
            .unwrap();
        assert!(config.service_unavailable);

        crate::perspectives::unregister_perspective(&uuid);
        named_hub.service().shutdown().await;
        own_hub.service().shutdown().await;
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
        let left = a.send(SfuRequest::Leave(session)).await.unwrap();
        assert!(matches!(left, SfuReply::Done(true)), "{left:?}");
        assert_eq!(
            rooms_on(&remote_hub).await,
            vec![("target-remote".to_string(), 1)]
        );
        remote_hub.service().shutdown().await;
        a_hub.service().shutdown().await;
    }

    /// A join with the target of a room that closed opens it again with the
    /// same key; a join without a target gets a key of its own.
    #[tokio::test]
    async fn the_target_of_a_closed_room_opens_it_again() {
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

        let again = client
            .join(
                call_join(&bob, &room, "b"),
                Some(&old),
                "did:exec:a",
                &caller_of(&bob),
            )
            .await
            .unwrap();
        assert_eq!(again.room, Some(old.clone()));
        assert_eq!(
            Some(old.room_key.clone()),
            hub.service().room_key_of(&room).await
        );

        let new = client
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
        assert_ne!(new.room_key, old.room_key, "the new room has a new key");
        hub.service().shutdown().await;
    }

    /// The first join without a target takes the room that `start_room`
    /// opened, and gets its key.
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

        // A neighbourhood this node has not joined has the default policy.
        let before = unix_now();
        let config = client
            .get_config("neighbourhood://ice-servers-config", "did:key:member")
            .await
            .unwrap();
        let after = unix_now();

        assert_eq!(config.mode, "designated");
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

    /// A join to a room target needs the executor's ICE servers, whatever the
    /// executor's own service does.
    #[tokio::test]
    async fn get_config_gives_the_ice_servers_when_the_own_service_is_down() {
        const URL: &str = "wss://down.sfu.example";
        let relay = IceServerSetting {
            urls: vec!["turn:turn.example.org:3478?transport=tcp".into()],
            username: Some("caller".into()),
            credential: Some("turn-password".into()),
            secret: None,
        };
        let (sink, _events) = channel_sink();
        let pause = std::time::Duration::from_secs(60);
        // A link that opens no stream: the service is unreachable.
        let link = link_over(URL, sink.clone(), SfuSessions::new(), vec![], pause);
        let mut client = SfuClient::for_link_tests(link, sink);
        client.ice_servers = vec![relay.clone()];

        let config = client
            .get_config("neighbourhood://down-service", "did:key:member")
            .await
            .unwrap();

        assert_eq!(config.ice_servers[0].urls, relay.urls);
        assert_eq!(config.max_participants_per_node, None);
        assert!(config.service_unavailable);
    }
}
