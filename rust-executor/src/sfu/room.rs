//! Room and session management for the SFU.
//!
//! A room is one call session within a neighbourhood, under a neighbourhood
//! URL and a room name. One name can hold several instances at once, each
//! with its own key: a join without a key never gets into a room another
//! session holds.
//!
//! A participant is one session: an agent's DID on one device. The same
//! agent on another device is another participant; a join from the same
//! device (another browser tab) replaces the earlier session.

use lru::LruCache;
use std::collections::{BTreeSet, HashMap, VecDeque};
use std::fmt;
use std::num::NonZeroUsize;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::LazyLock;
use std::time::Instant;
use std::time::SystemTime;

use super::types::{SfuRoomKey, SfuRosterParticipant};

/// A random `u64` with the high bit set (`>= 2^63`).
///
/// Process-local id counters start here. A restarted process does not hand
/// out the low ids a client may still hold from the previous one.
pub(crate) fn random_upper_half_u64() -> u64 {
    rand::random::<u64>() | (1u64 << 63)
}

static PARTICIPANT_IDS: LazyLock<AtomicU64> =
    LazyLock::new(|| AtomicU64::new(random_upper_half_u64()));

/// The process's random identities start again, as they do when it starts.
#[cfg(test)]
pub fn restart_process_ids() {
    PARTICIPANT_IDS.store(random_upper_half_u64(), Ordering::SeqCst);
}

/// Unique identifier for a participant in the SFU.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ParticipantId(pub u64);

impl ParticipantId {
    pub fn next() -> Self {
        Self(PARTICIPANT_IDS.fetch_add(1, Ordering::SeqCst))
    }

    /// Read back the `Display` form (`P{n}`) a join returned. No other
    /// spelling of the number names the session: the hub finds a session's
    /// owner by the string.
    pub fn parse(s: &str) -> Option<Self> {
        let id = Self(s.strip_prefix('P')?.parse().ok()?);
        (id.to_string() == s).then_some(id)
    }
}

/// Most sessions one DID holds in one room: one per device.
pub const MAX_DEVICES_PER_DID: usize = 4;

/// Most replaced session keys a room remembers per DID and device: the
/// tabs a user left behind on one device, newest kept.
pub const MAX_SUPERSEDED_KEYS: usize = 8;

/// Most devices whose replaced keys a call remembers: a full room's worth.
/// A call that outlives more replaced devices forgets the one replaced
/// longest ago.
pub const MAX_SUPERSEDED_DEVICES: usize = super::MAX_ROOM_CAPACITY;

impl fmt::Display for ParticipantId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "P{}", self.0)
    }
}

/// Unique identifier for a room: neighbourhood URL, room name and, for an
/// instance beside the first one of that name, its tag.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct RoomId {
    pub neighbourhood_url: String,
    pub room_name: String,
    /// `None` for the first instance of a name, the one a cascade pipes
    /// ([`RoomId::cascade_key`]).
    pub instance: Option<String>,
}

impl RoomId {
    pub fn new(neighbourhood_url: impl Into<String>, room_name: impl Into<String>) -> Self {
        Self {
            neighbourhood_url: neighbourhood_url.into(),
            room_name: room_name.into(),
            instance: None,
        }
    }

    /// The name cascade nodes know this room by, in the form
    /// [`RoomId::parse`] reads. A cascade matches rooms by neighbourhood and
    /// name, so only the first instance of a name has one: nothing about
    /// another instance goes to a pipe or comes from one.
    pub fn cascade_key(&self) -> Option<String> {
        self.instance.is_none().then(|| self.to_string())
    }

    /// Parse a `RoomId` from a [`RoomId::cascade_key`]
    /// (`{neighbourhood_url}:{room_name}`).
    ///
    /// Neighbourhood URLs contain their own `://`, so the split uses
    /// the LAST colon.  When no colon appears, the entire string
    /// becomes the neighbourhood URL and the room name defaults to
    /// `"default"`.
    pub fn parse(s: &str) -> Self {
        let (nh_url, room_name) = s.rsplit_once(':').unwrap_or((s, "default"));
        Self::new(nh_url, room_name)
    }
}

impl fmt::Display for RoomId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}:{}", self.neighbourhood_url, self.room_name)?;
        match &self.instance {
            Some(tag) => write!(f, " (instance {tag})"),
            None => Ok(()),
        }
    }
}

/// Information about a participant in a room.
#[derive(Debug, Clone)]
pub struct ParticipantInfo {
    pub id: ParticipantId,
    pub agent_did: String,
    /// The device the session joined from, as the client named it.
    pub device_id: String,
    /// The client's key for its call session: a rebuild of the session
    /// joins with it again, a new tab with a new one. Never published.
    pub session_key: String,
    pub joined_at: Instant,
    pub has_audio: bool,
    pub has_video: bool,
    pub is_active_speaker: bool,
    /// Joined with `acceptRedirect`: it can reach other cascade nodes, so a
    /// rebalance may move it. Other clients reach only this node.
    pub accepts_redirect: bool,
}

/// A call room managed by the SFU.
#[derive(Debug)]
pub struct SfuRoom {
    pub id: RoomId,
    /// The room as clients know it ([`super::types::CallSessionInfo`]):
    /// its own for as long as it is open, so a later room of the same name,
    /// here or on another service, is another instance. An instance beside
    /// the first one of its name has it as its tag.
    pub public_instance: String,
    pub participants: HashMap<ParticipantId, ParticipantInfo>,
    /// Epoch millis when the room was created.
    pub created_at: u64,
    pub max_participants: Option<usize>,
    /// The room's key: the key of the join that opened the room, else made
    /// then. Every later join must give it to get into this room.
    pub key: SfuRoomKey,
}

impl SfuRoom {
    pub fn new(id: RoomId, max_participants: Option<usize>) -> Self {
        Self {
            public_instance: id
                .instance
                .clone()
                .unwrap_or_else(|| format!("{:x}", random_upper_half_u64())),
            id,
            participants: HashMap::new(),
            created_at: SystemTime::now()
                .duration_since(SystemTime::UNIX_EPOCH)
                .unwrap_or_default()
                .as_millis() as u64,
            max_participants,
            key: SfuRoomKey::random(),
        }
    }

    /// The room's sessions as a roster lists them, sorted.
    pub fn sessions(&self) -> Vec<SfuRosterParticipant> {
        let mut sessions: Vec<_> = self
            .participants
            .values()
            .map(|p| SfuRosterParticipant {
                agent_did: p.agent_did.clone(),
                participant_id: p.id.to_string(),
            })
            .collect();
        sessions.sort();
        sessions
    }

    /// Add the session `pid` of `agent_did` on `device_id`, keyed
    /// `session_key`. A session of the same DID on the same device leaves
    /// the room for it, and its id is returned: the caller drops its peer
    /// and tells it so, with the key it held. It does not count against the
    /// room's capacity.
    ///
    /// [`RoomManager::add_session`] calls this once the rules that hold
    /// across the instances of a name let the session in.
    fn add_participant(
        &mut self,
        pid: ParticipantId,
        agent_did: String,
        device_id: String,
        session_key: String,
    ) -> Result<Option<(ParticipantId, String)>, RoomError> {
        let device = (agent_did, device_id);
        let replaced = self
            .participants
            .values()
            .find(|p| p.agent_did == device.0 && p.device_id == device.1)
            .map(|p| (p.id.clone(), p.session_key.clone()));
        if let Some(max) = self.max_participants {
            if replaced.is_none() && self.participants.len() >= max {
                return Err(RoomError::RoomFull);
            }
        }

        if let Some((old, _)) = &replaced {
            self.participants.remove(old);
        }
        let (agent_did, device_id) = device;
        self.participants.insert(
            pid.clone(),
            ParticipantInfo {
                id: pid,
                agent_did,
                device_id,
                session_key,
                joined_at: Instant::now(),
                has_audio: false,
                has_video: false,
                is_active_speaker: false,
                accepts_redirect: false,
            },
        );

        Ok(replaced)
    }

    /// Mark a participant as able to follow a redirect to another node.
    pub fn mark_redirectable(&mut self, pid: &ParticipantId) {
        if let Some(p) = self.participants.get_mut(pid) {
            p.accepts_redirect = true;
        }
    }

    /// Remove a participant from the room. Returns true if the room is now empty.
    pub fn remove_participant(&mut self, pid: &ParticipantId) -> bool {
        self.participants.remove(pid);
        self.participants.is_empty()
    }

    pub fn participant_count(&self) -> usize {
        self.participants.len()
    }

    pub fn is_empty(&self) -> bool {
        self.participants.is_empty()
    }

    /// How the caller `did` relates to the session `participant_id` names.
    pub fn session_access(&self, participant_id: &str, did: &str) -> SessionAccess {
        let Some(pid) = ParticipantId::parse(participant_id) else {
            return SessionAccess::Absent;
        };
        match self.participants.get(&pid) {
            Some(participant) if participant.agent_did == did => {
                SessionAccess::Own(participant.id.clone())
            }
            Some(_) => SessionAccess::OtherAgent,
            None => SessionAccess::Absent,
        }
    }

    /// The session `participant_id` names, when it is in the room and is
    /// `did`'s: a caller acts on its own sessions only, never on another
    /// session of its DID by accident or on someone else's.
    pub fn session_of(&self, participant_id: &str, did: &str) -> Option<ParticipantId> {
        match self.session_access(participant_id, did) {
            SessionAccess::Own(pid) => Some(pid),
            SessionAccess::Absent | SessionAccess::OtherAgent => None,
        }
    }

    /// Whether `did` is in the room, on any device.
    pub fn has_did(&self, did: &str) -> bool {
        self.participants.values().any(|p| p.agent_did == did)
    }
}

/// How a caller's DID relates to a named session. [`SfuRoom::session_of`]
/// is the own-session case.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SessionAccess {
    /// The session is in the room and is this DID's.
    Own(ParticipantId),
    /// No such session in the room, or the id does not parse.
    Absent,
    /// The session is in the room and belongs to another agent.
    OtherAgent,
}

/// Room management errors.
#[derive(Debug, Clone)]
pub enum RoomError {
    RoomFull,
    /// The DID is in the room from [`MAX_DEVICES_PER_DID`] other devices.
    TooManyDevices,
    /// The session key was replaced on this device by a later join (another
    /// tab): the session it names must stop, not rebuild.
    Replaced,
    NotFound,
}

impl fmt::Display for RoomError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RoomError::RoomFull => write!(f, "Room is full"),
            RoomError::TooManyDevices => write!(
                f,
                "Already in this call from {} devices: leave on one of them first",
                MAX_DEVICES_PER_DID
            ),
            RoomError::Replaced => write!(
                f,
                "This call session was replaced by a later join from the same device"
            ),
            RoomError::NotFound => write!(f, "Room not found"),
        }
    }
}

impl std::error::Error for RoomError {}

/// Manages all active rooms.
#[derive(Debug, Default)]
pub struct RoomManager {
    rooms: HashMap<RoomId, SfuRoom>,
    /// One revision for every roster this process publishes. It outlives
    /// every room: a later room, and a room created again, continues the
    /// sequence, so a revision never looks older than one a client applied.
    /// A map keyed by room id grew without bound as names came and went.
    roster_revision: u64,
    /// The agents of the sessions that left a room instance since its last
    /// roster ([`Self::note_departed`]).
    departed: HashMap<(RoomId, String), BTreeSet<String>>,
    /// Per call (neighbourhood URL, room name), then per DID and device, the
    /// session keys a join with another key replaced, newest last, at most
    /// [`MAX_SUPERSEDED_KEYS`], for at most [`MAX_SUPERSEDED_DEVICES`]
    /// devices, the ones replaced most recently: a session that was replaced
    /// never comes back by rebuilding itself, in whichever instance of the
    /// call. A call's record goes with its last room instance.
    superseded: HashMap<(String, String), SupersededKeys>,
}

/// The keys of a call's replaced sessions, per DID and device.
type SupersededKeys = LruCache<(String, String), VecDeque<String>>;

/// A room that [`RoomManager::stop`] ended.
pub struct StoppedRoom {
    /// [`SfuRoom::public_instance`].
    pub instance: String,
    pub sessions: Vec<ParticipantId>,
}

impl RoomManager {
    pub fn new() -> Self {
        Self {
            rooms: HashMap::new(),
            roster_revision: 0,
            departed: HashMap::new(),
            superseded: HashMap::new(),
        }
    }

    /// The next roster revision. 1 the first time this process publishes,
    /// then one more on every publish, whichever room it is. Stays at
    /// `u64::MAX` rather than wrapping to 0.
    pub fn next_roster_revision(&mut self) -> u64 {
        self.roster_revision = self.roster_revision.saturating_add(1);
        self.roster_revision
    }

    /// A session of `agent_did` left the instance `instance` of `id`: the
    /// next roster of that instance also goes to this agent. The hub ends a
    /// session's route with the first roster that leaves it out, so that
    /// roster is the agent's one notice, whichever departure published it.
    pub fn note_departed(&mut self, id: &RoomId, instance: &str, agent_did: &str) {
        self.departed
            .entry((id.clone(), instance.to_string()))
            .or_default()
            .insert(agent_did.to_string());
    }

    /// The agents [`Self::note_departed`] named for this instance, each once.
    pub fn take_departed(&mut self, id: &RoomId, instance: &str) -> BTreeSet<String> {
        self.departed
            .remove(&(id.clone(), instance.to_string()))
            .unwrap_or_default()
    }

    /// Create a new room. Returns error if room already exists.
    pub fn create_room(
        &mut self,
        id: RoomId,
        max_participants: Option<usize>,
    ) -> Result<&SfuRoom, RoomError> {
        if self.rooms.contains_key(&id) {
            // Room already exists — return it (idempotent)
            return Ok(&self.rooms[&id]);
        }
        self.rooms
            .insert(id.clone(), SfuRoom::new(id.clone(), max_participants));
        Ok(&self.rooms[&id])
    }

    /// Destroy a room, removing all participants.
    pub fn destroy_room(&mut self, id: &RoomId) -> Result<Vec<ParticipantId>, RoomError> {
        match self.rooms.remove(id) {
            Some(room) => {
                let call = (id.neighbourhood_url.clone(), id.room_name.clone());
                if self.instances(&call.0, &call.1).next().is_none() {
                    self.superseded.remove(&call);
                }
                Ok(room.participants.keys().cloned().collect())
            }
            None => Err(RoomError::NotFound),
        }
    }

    /// Remember that a later join replaced the session key `key` of `device`
    /// in `call`.
    fn supersede(&mut self, call: &(String, String), device: &(String, String), key: String) {
        let keys = self
            .superseded
            .entry(call.clone())
            .or_insert_with(|| {
                LruCache::new(NonZeroUsize::new(MAX_SUPERSEDED_DEVICES).expect("not zero"))
            })
            .get_or_insert_mut(device.clone(), VecDeque::new);
        if keys.len() >= MAX_SUPERSEDED_KEYS {
            keys.pop_front();
        }
        keys.push_back(key);
    }

    /// Destroy a room whose sessions did not leave it themselves.
    pub fn stop(&mut self, id: &RoomId) -> Result<StoppedRoom, RoomError> {
        let room = self.rooms.get(id).ok_or(RoomError::NotFound)?;
        let instance = room.public_instance.clone();
        let agents: Vec<String> = room.sessions().into_iter().map(|s| s.agent_did).collect();
        let sessions = self.destroy_room(id)?;
        for agent_did in &agents {
            self.note_departed(id, &instance, agent_did);
        }
        Ok(StoppedRoom { instance, sessions })
    }

    /// Whether a room holds the session `participant_id`. A join whose
    /// session ended before its reply settled (a stop, a leave, a
    /// replacement) has none.
    pub fn has_session(&self, participant_id: &str) -> bool {
        ParticipantId::parse(participant_id).is_some_and(|pid| {
            self.rooms
                .values()
                .any(|room| room.participants.contains_key(&pid))
        })
    }

    /// Get a room by ID.
    pub fn get_room(&self, id: &RoomId) -> Option<&SfuRoom> {
        self.rooms.get(id)
    }

    /// Get a mutable room by ID.
    pub fn get_room_mut(&mut self, id: &RoomId) -> Option<&mut SfuRoom> {
        self.rooms.get_mut(id)
    }

    /// List all active rooms.
    pub fn list_rooms(&self) -> Vec<&SfuRoom> {
        self.rooms.values().collect()
    }

    /// Every instance of the room name `neighbourhood_url`, `room_name`.
    pub fn instances<'a>(
        &'a self,
        neighbourhood_url: &'a str,
        room_name: &'a str,
    ) -> impl Iterator<Item = &'a SfuRoom> {
        self.rooms.values().filter(move |room| {
            room.id.neighbourhood_url == neighbourhood_url && room.id.room_name == room_name
        })
    }

    /// The room a join to this name goes to. The instance that has the
    /// join's key; else, with a key no instance has or with none, the first
    /// instance when it holds no session, else an instance of its own. The
    /// caller gives a room it opens, or takes empty, the join's key. So the
    /// service hands a key only to the session that opens its room, and the
    /// agents that hold one key meet in one room, also after it closed.
    pub fn join_target(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        key: Option<&SfuRoomKey>,
    ) -> RoomId {
        let keyed = key.and_then(|key| {
            self.instances(neighbourhood_url, room_name)
                .find(|room| room.key.matches(key))
        });
        if let Some(room) = keyed {
            return room.id.clone();
        }
        let mut id = RoomId::new(neighbourhood_url, room_name);
        if self.rooms.get(&id).is_some_and(|room| !room.is_empty()) {
            id.instance = Some(format!("{:x}", random_upper_half_u64()));
        }
        id
    }

    /// The instance of this name that holds the session `participant_id`.
    pub fn room_of_session<'a>(
        &'a self,
        neighbourhood_url: &'a str,
        room_name: &'a str,
        participant_id: &str,
    ) -> Option<&'a SfuRoom> {
        let pid = ParticipantId::parse(participant_id)?;
        self.instances(neighbourhood_url, room_name)
            .find(|room| room.participants.contains_key(&pid))
    }

    /// Add the session `pid` of `agent_did` on `device_id`, keyed
    /// `session_key`, to the open room `id`. The rules hold across the
    /// instances of its name: one session per device, and at most
    /// [`MAX_DEVICES_PER_DID`] devices. Returns every session this one
    /// replaced, with the room it left.
    ///
    /// A rebuild of a session joins with its key again and replaces its own
    /// dead session. A key that another key replaced on this device is
    /// refused with [`RoomError::Replaced`]: an older tab that missed its
    /// notice must not take the call back from the newer one.
    pub fn add_session(
        &mut self,
        id: &RoomId,
        pid: ParticipantId,
        agent_did: &str,
        device_id: &str,
        session_key: &str,
    ) -> Result<Vec<(RoomId, ParticipantId)>, RoomError> {
        let device = (agent_did.to_string(), device_id.to_string());
        let call = (id.neighbourhood_url.clone(), id.room_name.clone());
        if self
            .superseded
            .get(&call)
            .and_then(|devices| devices.peek(&device))
            .is_some_and(|keys| keys.iter().any(|key| key == session_key))
        {
            return Err(RoomError::Replaced);
        }
        let mut other_devices = 0;
        let mut elsewhere = Vec::new();
        for room in self.instances(&call.0, &call.1) {
            for p in room.participants.values() {
                if p.agent_did != agent_did {
                    continue;
                }
                if p.device_id != device_id {
                    other_devices += 1;
                } else if room.id != *id {
                    elsewhere.push((room.id.clone(), p.id.clone()));
                }
            }
        }
        if other_devices >= MAX_DEVICES_PER_DID {
            return Err(RoomError::TooManyDevices);
        }
        let room = self.rooms.get_mut(id).ok_or(RoomError::NotFound)?;
        let here = room.add_participant(
            pid,
            device.0.clone(),
            device.1.clone(),
            session_key.to_string(),
        )?;
        let mut replaced = Vec::new();
        if let Some((old, old_key)) = here {
            if old_key != session_key {
                self.supersede(&call, &device, old_key);
            }
            replaced.push((id.clone(), old));
        }
        for (other, old) in elsewhere {
            let Some(room) = self.rooms.get_mut(&other) else {
                continue;
            };
            let left = room.public_instance.clone();
            let gone = room.participants.remove(&old);
            if room.is_empty() {
                self.rooms.remove(&other);
            }
            if let Some(gone) = gone.filter(|gone| gone.session_key != session_key) {
                self.supersede(&call, &device, gone.session_key);
            }
            self.note_departed(&other, &left, agent_did);
            replaced.push((other, old));
        }
        Ok(replaced)
    }
}

/// Here and not beside the type in `types.rs`: the web executor compiles
/// `types.rs` without this module.
impl super::types::SfuDataMessage {
    /// Encode `data` as the wire form: base64 when `binary`, else UTF-8
    /// text (lossy).
    pub fn new(
        sender_did: String,
        sender_participant_id: String,
        room: RoomId,
        room_instance: String,
        channel_label: String,
        binary: bool,
        data: &[u8],
    ) -> Self {
        let data = if binary {
            base64::Engine::encode(&base64::engine::general_purpose::STANDARD, data)
        } else {
            String::from_utf8_lossy(data).into_owned()
        };
        Self {
            sender_did,
            sender_participant_id,
            room_instance,
            neighbourhood_url: room.neighbourhood_url,
            room_name: room.room_name,
            channel_label,
            binary,
            data,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A room manager with one open room.
    fn one_room(capacity: Option<usize>) -> (RoomManager, RoomId) {
        let mut rooms = RoomManager::new();
        let id = RoomId::new("n", "r");
        rooms.create_room(id.clone(), capacity).unwrap();
        (rooms, id)
    }

    /// A join from a new tab: a session key of its own.
    fn join(
        rooms: &mut RoomManager,
        id: &RoomId,
        did: &str,
        device: &str,
    ) -> Result<(ParticipantId, Option<ParticipantId>), RoomError> {
        let key = format!("key-{}", ParticipantId::next());
        join_keyed(rooms, id, did, device, &key)
    }

    fn join_keyed(
        rooms: &mut RoomManager,
        id: &RoomId,
        did: &str,
        device: &str,
        key: &str,
    ) -> Result<(ParticipantId, Option<ParticipantId>), RoomError> {
        let pid = ParticipantId::next();
        let replaced = rooms.add_session(id, pid.clone(), did, device, key)?;
        Ok((pid, replaced.into_iter().next().map(|(_, old)| old)))
    }

    /// A session ended by its room's stop has no room, however many other
    /// rooms stop after it: the answer comes from the rooms themselves, not
    /// from a record of stops.
    #[test]
    fn a_stopped_session_has_no_room_after_any_number_of_other_stops() {
        let (mut rooms, id) = one_room(None);
        let (pid, _) = join(&mut rooms, &id, "did:a", "phone").unwrap();
        assert!(rooms.has_session(&pid.to_string()));

        rooms.stop(&id).unwrap();
        for n in 0..2000 {
            let churn = RoomId::new("n", format!("churn-{n}"));
            rooms.create_room(churn.clone(), None).unwrap();
            rooms.stop(&churn).unwrap();
        }
        assert!(!rooms.has_session(&pid.to_string()));

        rooms.create_room(id.clone(), None).unwrap();
        let (live, _) = join(&mut rooms, &id, "did:a", "phone").unwrap();
        assert!(rooms.has_session(&live.to_string()));
    }

    /// Tab A (K1) is replaced by tab B (K2) and missed the notice: its
    /// rebuild, with K1, is refused and tab B keeps the call. Tab B's own
    /// rebuild, with K2, replaces its session as before.
    #[test]
    fn a_replaced_session_key_cannot_take_the_call_back() {
        let (mut rooms, id) = one_room(Some(8));
        let (a, _) = join_keyed(&mut rooms, &id, "did:a", "phone", "K1").unwrap();
        let (b, replaced) = join_keyed(&mut rooms, &id, "did:a", "phone", "K2").unwrap();
        assert_eq!(replaced, Some(a));

        assert!(matches!(
            join_keyed(&mut rooms, &id, "did:a", "phone", "K1"),
            Err(RoomError::Replaced)
        ));
        let held = |rooms: &RoomManager| {
            let room = rooms.get_room(&id).unwrap();
            room.participants.keys().cloned().collect::<Vec<_>>()
        };
        assert_eq!(held(&rooms), vec![b.clone()]);

        let (b2, replaced) = join_keyed(&mut rooms, &id, "did:a", "phone", "K2").unwrap();
        assert_eq!(replaced, Some(b));
        assert_eq!(held(&rooms), vec![b2]);

        // The key is refused on this device only, and only for this DID.
        join_keyed(&mut rooms, &id, "did:a", "laptop", "K1").unwrap();
        join_keyed(&mut rooms, &id, "did:b", "phone", "K1").unwrap();
    }

    /// The device limit and the replaced keys hold across the instances of one
    /// name, and a join to another instance moves the device there.
    #[test]
    fn the_session_rules_hold_across_the_instances_of_a_name() {
        let (mut rooms, first) = one_room(None);
        let mut second = first.clone();
        second.instance = Some("i".into());
        rooms.create_room(second.clone(), None).unwrap();

        for device in 0..MAX_DEVICES_PER_DID {
            join_keyed(
                &mut rooms,
                &first,
                "did:a",
                &format!("device-{device}"),
                "K1",
            )
            .unwrap();
        }
        assert!(matches!(
            join(&mut rooms, &second, "did:a", "one-too-many"),
            Err(RoomError::TooManyDevices)
        ));

        let (_, replaced) = join_keyed(&mut rooms, &second, "did:a", "device-0", "K2").unwrap();
        assert!(replaced.is_some(), "the device left the first instance");
        assert!(matches!(
            join_keyed(&mut rooms, &first, "did:a", "device-0", "K1"),
            Err(RoomError::Replaced)
        ));
    }

    /// Only the first instance of a name is known to a cascade.
    #[test]
    fn only_the_first_instance_of_a_name_has_a_cascade_key() {
        let first = RoomId::new("neighbourhood://n", "r");
        let key = first.cascade_key().unwrap();
        assert_eq!(RoomId::parse(&key), first);
        let mut other = first;
        other.instance = Some("i".into());
        assert_eq!(other.cascade_key(), None);
    }

    /// A rebuild joins with its own key again: it replaces its dead session.
    #[test]
    fn a_rebuild_with_its_key_replaces_its_own_session() {
        let (mut rooms, id) = one_room(Some(8));
        let (first, _) = join_keyed(&mut rooms, &id, "did:a", "phone", "K1").unwrap();
        let (second, replaced) = join_keyed(&mut rooms, &id, "did:a", "phone", "K1").unwrap();
        assert_eq!(replaced, Some(first));
        let (_, replaced) = join_keyed(&mut rooms, &id, "did:a", "phone", "K1").unwrap();
        assert_eq!(replaced, Some(second));
    }

    /// The replaced keys a room remembers per device are bounded; the
    /// newest are kept.
    #[test]
    fn the_replaced_keys_kept_are_bounded() {
        let (mut rooms, id) = one_room(Some(8));
        for i in 0..=MAX_SUPERSEDED_KEYS + 1 {
            join_keyed(&mut rooms, &id, "did:a", "phone", &format!("K{i}")).unwrap();
        }
        let kept = rooms.superseded[&(id.neighbourhood_url.clone(), id.room_name.clone())]
            .peek(&("did:a".to_string(), "phone".to_string()))
            .unwrap();
        assert_eq!(kept.len(), MAX_SUPERSEDED_KEYS);
        assert_eq!(kept.back().unwrap(), &format!("K{}", MAX_SUPERSEDED_KEYS));
        // The oldest fell out of the record; a newer one is still refused.
        join_keyed(&mut rooms, &id, "did:a", "phone", "K0").unwrap();
        assert!(matches!(
            join_keyed(&mut rooms, &id, "did:a", "phone", "K3"),
            Err(RoomError::Replaced)
        ));
    }

    /// A call remembers the replaced keys of at most
    /// [`MAX_SUPERSEDED_DEVICES`] devices; it forgets the device replaced
    /// longest ago.
    #[test]
    fn the_devices_a_call_remembers_replaced_keys_of_are_bounded() {
        let (mut rooms, id) = one_room(Some(8));
        let call = (id.neighbourhood_url.clone(), id.room_name.clone());
        let device = |i: usize| (format!("did:{i}"), "phone".to_string());
        for i in 0..=MAX_SUPERSEDED_DEVICES {
            rooms.supersede(&call, &device(i), "K".into());
        }
        let devices = &rooms.superseded[&call];
        assert_eq!(devices.len(), MAX_SUPERSEDED_DEVICES);
        assert!(
            devices.peek(&device(0)).is_none(),
            "the oldest device stayed"
        );
        assert!(devices.peek(&device(MAX_SUPERSEDED_DEVICES)).is_some());
    }

    /// A session leaves the way the service takes it out: its room is
    /// destroyed when it was the last.
    fn leave(rooms: &mut RoomManager, id: &RoomId, pid: &ParticipantId) {
        let room = rooms.get_room_mut(id).unwrap();
        if room.remove_participant(pid) {
            rooms.destroy_room(id).unwrap();
        }
    }

    /// K2 replaces K1 in the first instance. K2 leaves it, so it closes, and
    /// joins a sibling instance of the same call: the call still refuses K1,
    /// and K2's own rebuild still goes in.
    #[test]
    fn a_replaced_key_is_refused_after_its_room_instance_closes() {
        let (mut rooms, first) = one_room(Some(8));
        let mut sibling = first.clone();
        sibling.instance = Some("i".into());
        rooms.create_room(sibling.clone(), Some(8)).unwrap();
        join_keyed(&mut rooms, &first, "did:a", "phone", "K1").unwrap();
        let (k2, _) = join_keyed(&mut rooms, &first, "did:a", "phone", "K2").unwrap();
        // A session of another device keeps the sibling instance open.
        join_keyed(&mut rooms, &sibling, "did:b", "laptop", "B1").unwrap();
        leave(&mut rooms, &first, &k2);
        assert!(rooms.get_room(&first).is_none());
        let (k2, _) = join_keyed(&mut rooms, &sibling, "did:a", "phone", "K2").unwrap();

        assert!(matches!(
            join_keyed(&mut rooms, &sibling, "did:a", "phone", "K1"),
            Err(RoomError::Replaced)
        ));
        assert_eq!(
            rooms
                .get_room(&sibling)
                .unwrap()
                .session_of(&k2.to_string(), "did:a"),
            Some(k2.clone())
        );
        let (_, replaced) = join_keyed(&mut rooms, &sibling, "did:a", "phone", "K2").unwrap();
        assert_eq!(replaced, Some(k2));
    }

    /// A call's record of replaced keys goes with its last room instance, and
    /// no other call's record goes with it.
    #[test]
    fn the_replaced_keys_of_a_call_go_when_its_last_instance_closes() {
        let (mut rooms, first) = one_room(Some(8));
        let mut sibling = first.clone();
        sibling.instance = Some("i".into());
        rooms.create_room(sibling.clone(), Some(8)).unwrap();
        let other = RoomId::new("n", "other");
        rooms.create_room(other.clone(), Some(8)).unwrap();
        for id in [&first, &other] {
            join_keyed(&mut rooms, id, "did:a", "phone", "K1").unwrap();
            join_keyed(&mut rooms, id, "did:a", "phone", "K2").unwrap();
        }
        join_keyed(&mut rooms, &sibling, "did:b", "laptop", "B1").unwrap();
        assert_eq!(rooms.superseded.len(), 2);

        rooms.destroy_room(&first).unwrap();
        assert_eq!(
            rooms.superseded.len(),
            2,
            "the sibling instance keeps the call"
        );
        rooms.stop(&sibling).unwrap();
        assert_eq!(rooms.superseded.len(), 1);
        assert!(rooms
            .superseded
            .contains_key(&("n".to_string(), "other".to_string())));
        rooms.stop(&other).unwrap();
        assert!(rooms.superseded.is_empty());
    }

    #[test]
    fn test_room_lifecycle() {
        let (mut mgr, room_id) = one_room(Some(4));
        assert_eq!(mgr.list_rooms().len(), 1);

        let (p1, _) = join(&mut mgr, &room_id, "did:key:z6Mk1", "laptop").unwrap();
        let (p2, _) = join(&mut mgr, &room_id, "did:key:z6Mk2", "laptop").unwrap();
        let room = mgr.get_room_mut(&room_id).unwrap();
        assert_eq!(room.participant_count(), 2);

        // Remove participant
        room.remove_participant(&p1);
        assert_eq!(room.participant_count(), 1);

        // Remove last participant: the room still exists (the manager cleans up)
        room.remove_participant(&p2);
        assert!(room.is_empty());
    }

    #[test]
    fn test_room_capacity() {
        let (mut rooms, id) = one_room(Some(2));
        join(&mut rooms, &id, "did:key:z6MkA", "laptop").unwrap();
        join(&mut rooms, &id, "did:key:z6MkB", "laptop").unwrap();

        assert!(matches!(
            join(&mut rooms, &id, "did:key:z6MkC", "laptop"),
            Err(RoomError::RoomFull)
        ));
        // A join that replaces a session takes its place: a full room still takes it.
        let (_, replaced) = join(&mut rooms, &id, "did:key:z6MkA", "laptop").unwrap();
        assert!(replaced.is_some());
        assert_eq!(rooms.get_room(&id).unwrap().participant_count(), 2);
    }

    /// Another tab of one browser: the newest join wins.
    #[test]
    fn the_same_did_on_the_same_device_replaces_its_session() {
        let (mut rooms, id) = one_room(Some(8));
        let (first, _) = join(&mut rooms, &id, "did:a", "laptop").unwrap();
        let (second, replaced) = join(&mut rooms, &id, "did:a", "laptop").unwrap();

        let room = rooms.get_room(&id).unwrap();
        assert_eq!(replaced, Some(first.clone()));
        assert_eq!(room.participant_count(), 1);
        assert!(!room.participants.contains_key(&first));
        assert_eq!(room.participants[&second].device_id, "laptop");
    }

    /// A phone and a laptop: both are in the call.
    #[test]
    fn the_same_did_on_another_device_is_another_participant() {
        let (mut rooms, id) = one_room(Some(8));
        let (laptop, _) = join(&mut rooms, &id, "did:a", "laptop").unwrap();
        let (phone, replaced) = join(&mut rooms, &id, "did:a", "phone").unwrap();

        assert_eq!(replaced, None);
        let room = rooms.get_room(&id).unwrap();
        assert_eq!(room.participant_count(), 2);
        assert!(room.participants.contains_key(&laptop));
        assert!(room.participants.contains_key(&phone));
        // Another DID on a device of the same name is someone else entirely.
        let (_, replaced) = join(&mut rooms, &id, "did:b", "laptop").unwrap();
        assert_eq!(replaced, None);
        assert_eq!(rooms.get_room(&id).unwrap().participant_count(), 3);
    }

    #[test]
    fn a_did_holds_a_bounded_number_of_devices_in_a_room() {
        let (mut rooms, id) = one_room(None);
        for device in 0..MAX_DEVICES_PER_DID {
            join(&mut rooms, &id, "did:a", &format!("device-{device}")).unwrap();
        }
        assert!(matches!(
            join(&mut rooms, &id, "did:a", "one-too-many"),
            Err(RoomError::TooManyDevices)
        ));
        // Rejoining from a device already in the call still works, and others still join.
        assert!(join(&mut rooms, &id, "did:a", "device-0")
            .unwrap()
            .1
            .is_some());
        join(&mut rooms, &id, "did:b", "device-0").unwrap();
        assert_eq!(
            rooms.get_room(&id).unwrap().participant_count(),
            MAX_DEVICES_PER_DID + 1
        );
    }

    /// A call about a session acts only on that session, and only for its own DID.
    #[test]
    fn a_session_is_found_only_by_its_own_did() {
        let (mut rooms, id) = one_room(None);
        let (laptop, _) = join(&mut rooms, &id, "did:a", "laptop").unwrap();
        let (phone, _) = join(&mut rooms, &id, "did:a", "phone").unwrap();
        let (bobs, _) = join(&mut rooms, &id, "did:b", "laptop").unwrap();
        let room = rooms.get_room(&id).unwrap();

        assert_eq!(
            room.session_of(&laptop.to_string(), "did:a"),
            Some(laptop.clone())
        );
        assert_eq!(room.session_of(&phone.to_string(), "did:a"), Some(phone));
        assert_eq!(room.session_of(&bobs.to_string(), "did:a"), None);
        assert_eq!(room.session_of(&laptop.to_string(), "did:b"), None);
        assert_eq!(room.session_of("P999999999", "did:a"), None);
        assert_eq!(room.session_of("", "did:a"), None);
        assert_eq!(room.session_of(&laptop.0.to_string(), "did:a"), None);
    }

    /// Roster revisions are one sequence for the process. A second room
    /// does not start again at 1, and a room created again does not go
    /// backwards.
    #[test]
    fn roster_revisions_are_one_sequence_across_rooms() {
        let mut rooms = RoomManager::new();
        let a = RoomId::new("n", "a");
        assert_eq!(rooms.next_roster_revision(), 1);
        assert_eq!(rooms.next_roster_revision(), 2);
        rooms.create_room(a.clone(), None).unwrap();
        rooms.destroy_room(&a).unwrap();
        let b_first = rooms.next_roster_revision();
        assert!(b_first > 2, "room b restarted at {b_first}");
        let b_last = rooms.next_roster_revision();
        let again = rooms.next_roster_revision();
        assert!(
            again > b_last,
            "a recreated room went backwards to {again}, after {b_last}"
        );
    }

    #[test]
    fn a_participant_id_reads_back_from_its_display_form() {
        let pid = ParticipantId::next();
        let number = pid.0;
        assert_eq!(ParticipantId::parse(&pid.to_string()), Some(pid.clone()));
        assert_eq!(ParticipantId::parse("P"), None);
        assert_eq!(ParticipantId::parse("Q1"), None);
        assert_eq!(ParticipantId::parse("P-1"), None);
        // Spellings of a number that `u64` reads but a join never returns.
        assert_eq!(ParticipantId::parse(&format!("P0{number}")), None);
        assert_eq!(ParticipantId::parse(&format!("P+{number}")), None);
    }

    /// A fresh process does not hand out a low id. After a restart a client
    /// can still hold a session from the previous process; numbering from 1
    /// again lets that id name another device's session.
    #[test]
    fn a_fresh_participant_id_starts_in_the_upper_half_and_round_trips() {
        let first = ParticipantId::next();
        let second = ParticipantId::next();
        let n = first.0;
        assert!(n >= 1u64 << 63, "fresh participant id {n} is below 2^63");
        assert_eq!(
            second.0,
            n + 1,
            "consecutive participant ids {n} then {}",
            second.0
        );
        assert_eq!(first.to_string(), format!("P{n}"));
        assert_eq!(ParticipantId::parse(&first.to_string()), Some(first));
    }

    /// A second process start does not hand out the first process's first id.
    /// A client can still hold that id, and a new session must not take it.
    #[test]
    fn two_boots_do_not_hand_out_the_same_first_participant_id() {
        restart_process_ids();
        let first = ParticipantId::next();
        restart_process_ids();
        let second = ParticipantId::next();
        assert_ne!(
            first, second,
            "two boots handed out the same first participant id {first}"
        );
        assert!(
            first.0 >= 1u64 << 63 && second.0 >= 1u64 << 63,
            "a restarted participant id is below 2^63: {first} then {second}"
        );
    }
}
