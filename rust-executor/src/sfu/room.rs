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

use std::collections::{HashMap, VecDeque};
use std::fmt;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::LazyLock;
use std::time::Instant;
use std::time::SystemTime;

use super::types::SfuRoomKey;

/// A random `u64` with the high bit set (`>= 2^63`).
///
/// Process-local id counters start here. A restarted process does not hand
/// out the low ids a client may still hold from the previous one.
pub(crate) fn random_upper_half_u64() -> u64 {
    rand::random::<u64>() | (1u64 << 63)
}

static PARTICIPANT_IDS: LazyLock<AtomicU64> =
    LazyLock::new(|| AtomicU64::new(random_upper_half_u64()));

/// The next participant id starts again, as it does when the process starts.
#[cfg(test)]
pub fn restart_participant_ids() {
    PARTICIPANT_IDS.store(random_upper_half_u64(), Ordering::SeqCst);
}

/// Unique identifier for a participant in the SFU.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct ParticipantId(pub u64);

impl ParticipantId {
    pub fn next() -> Self {
        Self(PARTICIPANT_IDS.fetch_add(1, Ordering::SeqCst))
    }

    /// Read back the `Display` form (`P{n}`) a join returned.
    pub fn parse(s: &str) -> Option<Self> {
        s.strip_prefix('P')?.parse().ok().map(Self)
    }
}

/// Most sessions one DID holds in one room: one per device.
pub const MAX_DEVICES_PER_DID: usize = 4;

/// Most replaced session keys a room remembers per DID and device: the
/// tabs a user left behind on one device, newest kept.
pub const MAX_SUPERSEDED_KEYS: usize = 8;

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
    /// `None` for the first instance, the one `start_room` opens and a
    /// cascade pipes. Sent to clients, so they tell the instances of one
    /// name apart.
    pub instance: Option<String>,
}

/// Parts the instance tag from the name in a [`RoomId`]'s `Display` form. A
/// room name may not hold it.
pub const INSTANCE_SEPARATOR: char = '\u{1f}';

impl RoomId {
    pub fn new(neighbourhood_url: impl Into<String>, room_name: impl Into<String>) -> Self {
        Self {
            neighbourhood_url: neighbourhood_url.into(),
            room_name: room_name.into(),
            instance: None,
        }
    }

    /// Parse a `RoomId` from its `Display` format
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
            Some(tag) => write!(f, "{INSTANCE_SEPARATOR}{tag}"),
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
    pub participants: HashMap<ParticipantId, ParticipantInfo>,
    /// Epoch millis when the room was created.
    pub created_at: u64,
    pub max_participants: Option<usize>,
    /// Per DID and device, the session keys a join with another key
    /// replaced, newest last, at most [`MAX_SUPERSEDED_KEYS`]: a session
    /// that was replaced never comes back by rebuilding itself.
    superseded: HashMap<(String, String), VecDeque<String>>,
    /// The room's key: the key of the join that opened the room, else made
    /// then. Every later join must give it to get into this room.
    pub key: SfuRoomKey,
}

impl SfuRoom {
    pub fn new(id: RoomId, max_participants: Option<usize>) -> Self {
        Self {
            id,
            participants: HashMap::new(),
            created_at: SystemTime::now()
                .duration_since(SystemTime::UNIX_EPOCH)
                .unwrap_or_default()
                .as_millis() as u64,
            max_participants,
            superseded: HashMap::new(),
            key: SfuRoomKey::random(),
        }
    }

    /// Add the session `pid` of `agent_did` on `device_id`, keyed
    /// `session_key`. A session of the same DID on the same device leaves
    /// the room for it, and its id is returned: the caller drops its peer
    /// and tells it so. It does not count against the room's capacity or
    /// the DID's devices.
    ///
    /// A rebuild of a session joins with its key again and replaces its own
    /// dead session. A key that another key replaced on this device is
    /// refused with [`RoomError::Replaced`]: an older tab that missed its
    /// notice must not take the call back from the newer one.
    pub fn add_participant(
        &mut self,
        pid: ParticipantId,
        agent_did: String,
        device_id: String,
        session_key: String,
    ) -> Result<Option<ParticipantId>, RoomError> {
        let device = (agent_did, device_id);
        if self
            .superseded
            .get(&device)
            .is_some_and(|keys| keys.contains(&session_key))
        {
            return Err(RoomError::Replaced);
        }
        let replaced = self
            .participants
            .values()
            .find(|p| p.agent_did == device.0 && p.device_id == device.1)
            .map(|p| (p.id.clone(), p.session_key.clone()));
        let staying = |p: &&ParticipantInfo| Some(&p.id) != replaced.as_ref().map(|(id, _)| id);

        if let Some(max) = self.max_participants {
            if self.participants.values().filter(staying).count() >= max {
                return Err(RoomError::RoomFull);
            }
        }
        let devices = self
            .participants
            .values()
            .filter(staying)
            .filter(|p| p.agent_did == device.0)
            .count();
        if devices >= MAX_DEVICES_PER_DID {
            return Err(RoomError::TooManyDevices);
        }

        if let Some((old, old_key)) = &replaced {
            self.participants.remove(old);
            if *old_key != session_key {
                self.supersede(device.clone(), old_key.clone());
            }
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

        Ok(replaced.map(|(old, _)| old))
    }

    /// Remember that a later join replaced the session key `key` of `device`.
    fn supersede(&mut self, device: (String, String), key: String) {
        let keys = self.superseded.entry(device).or_default();
        if keys.len() >= MAX_SUPERSEDED_KEYS {
            keys.pop_front();
        }
        keys.push_back(key);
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
}

impl RoomManager {
    pub fn new() -> Self {
        Self {
            rooms: HashMap::new(),
            roster_revision: 0,
        }
    }

    /// The next roster revision. 1 the first time this process publishes,
    /// then one more on every publish, whichever room it is. `id` names the
    /// room the caller is publishing; the number is not per room. Stays at
    /// `u64::MAX` rather than wrapping to 0.
    pub fn next_roster_revision(&mut self, _id: &RoomId) -> u64 {
        self.roster_revision = self.roster_revision.saturating_add(1);
        self.roster_revision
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
            Some(room) => Ok(room.participants.keys().cloned().collect()),
            None => Err(RoomError::NotFound),
        }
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

    /// The instance of this name that holds the session `participant_id`,
    /// else the first one, where the caller finds no such session.
    pub fn room_of_session(
        &self,
        neighbourhood_url: &str,
        room_name: &str,
        participant_id: &str,
    ) -> RoomId {
        ParticipantId::parse(participant_id)
            .and_then(|pid| {
                self.instances(neighbourhood_url, room_name)
                    .find(|room| room.participants.contains_key(&pid))
            })
            .map(|room| room.id.clone())
            .unwrap_or_else(|| RoomId::new(neighbourhood_url, room_name))
    }

    /// [`SfuRoom::add_participant`] to the open room `id`, with the rules
    /// that hold across the instances of its name: one session per device, a
    /// replaced session key stays replaced, and [`MAX_DEVICES_PER_DID`].
    /// Returns every session this one replaced, with the room it left.
    pub fn add_session(
        &mut self,
        id: &RoomId,
        pid: ParticipantId,
        agent_did: &str,
        device_id: &str,
        session_key: &str,
    ) -> Result<Vec<(RoomId, ParticipantId)>, RoomError> {
        let device = (agent_did.to_string(), device_id.to_string());
        let mut other_devices = 0;
        let mut elsewhere = Vec::new();
        for room in self.instances(&id.neighbourhood_url, &id.room_name) {
            if room
                .superseded
                .get(&device)
                .is_some_and(|keys| keys.iter().any(|key| key == session_key))
            {
                return Err(RoomError::Replaced);
            }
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
        let mut replaced: Vec<_> = here.map(|old| (id.clone(), old)).into_iter().collect();
        for (other, old) in elsewhere {
            let Some(room) = self.rooms.get_mut(&other) else {
                continue;
            };
            let mut keys = room.superseded.remove(&device).unwrap_or_default();
            if let Some(gone) = room.participants.remove(&old) {
                if gone.session_key != session_key {
                    keys.push_back(gone.session_key);
                }
            }
            if room.is_empty() {
                self.rooms.remove(&other);
            }
            if let Some(room) = self.rooms.get_mut(id) {
                for key in keys {
                    room.supersede(device.clone(), key);
                }
            }
            replaced.push((other, old));
        }
        Ok(replaced)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A join from a new tab: a session key of its own.
    fn join(
        room: &mut SfuRoom,
        did: &str,
        device: &str,
    ) -> Result<(ParticipantId, Option<ParticipantId>), RoomError> {
        let pid = ParticipantId::next();
        join_keyed(room, did, device, &format!("key-{}", pid))
    }

    fn join_keyed(
        room: &mut SfuRoom,
        did: &str,
        device: &str,
        key: &str,
    ) -> Result<(ParticipantId, Option<ParticipantId>), RoomError> {
        let pid = ParticipantId::next();
        let replaced = room.add_participant(
            pid.clone(),
            did.to_string(),
            device.to_string(),
            key.to_string(),
        )?;
        Ok((pid, replaced))
    }

    /// Tab A (K1) is replaced by tab B (K2) and missed the notice: its
    /// rebuild, with K1, is refused and tab B keeps the call. Tab B's own
    /// rebuild, with K2, replaces its session as before.
    #[test]
    fn a_replaced_session_key_cannot_take_the_call_back() {
        let mut room = SfuRoom::new(RoomId::new("n", "r"), Some(8));
        let (a, _) = join_keyed(&mut room, "did:a", "phone", "K1").unwrap();
        let (b, replaced) = join_keyed(&mut room, "did:a", "phone", "K2").unwrap();
        assert_eq!(replaced, Some(a));

        assert!(matches!(
            join_keyed(&mut room, "did:a", "phone", "K1"),
            Err(RoomError::Replaced)
        ));
        assert_eq!(room.participants.keys().collect::<Vec<_>>(), vec![&b]);

        let (b2, replaced) = join_keyed(&mut room, "did:a", "phone", "K2").unwrap();
        assert_eq!(replaced, Some(b));
        assert_eq!(room.participants.keys().collect::<Vec<_>>(), vec![&b2]);

        // The key is refused on this device only, and only for this DID.
        join_keyed(&mut room, "did:a", "laptop", "K1").unwrap();
        join_keyed(&mut room, "did:b", "phone", "K1").unwrap();
    }

    /// A rebuild joins with its own key again: it replaces its dead session.
    #[test]
    fn a_rebuild_with_its_key_replaces_its_own_session() {
        let mut room = SfuRoom::new(RoomId::new("n", "r"), Some(8));
        let (first, _) = join_keyed(&mut room, "did:a", "phone", "K1").unwrap();
        let (second, replaced) = join_keyed(&mut room, "did:a", "phone", "K1").unwrap();
        assert_eq!(replaced, Some(first));
        let (_, replaced) = join_keyed(&mut room, "did:a", "phone", "K1").unwrap();
        assert_eq!(replaced, Some(second));
    }

    /// The replaced keys a room remembers per device are bounded; the
    /// newest are kept.
    #[test]
    fn the_replaced_keys_kept_are_bounded() {
        let mut room = SfuRoom::new(RoomId::new("n", "r"), Some(8));
        for i in 0..=MAX_SUPERSEDED_KEYS + 1 {
            join_keyed(&mut room, "did:a", "phone", &format!("K{i}")).unwrap();
        }
        let kept = &room.superseded[&("did:a".to_string(), "phone".to_string())];
        assert_eq!(kept.len(), MAX_SUPERSEDED_KEYS);
        assert_eq!(kept.back().unwrap(), &format!("K{}", MAX_SUPERSEDED_KEYS));
        // The oldest fell out of the record; a newer one is still refused.
        join_keyed(&mut room, "did:a", "phone", "K0").unwrap();
        assert!(matches!(
            join_keyed(&mut room, "did:a", "phone", "K3"),
            Err(RoomError::Replaced)
        ));
    }

    #[test]
    fn test_room_lifecycle() {
        let mut mgr = RoomManager::new();
        let room_id = RoomId::new("neighbourhood://test", "room1");

        // Create room
        mgr.create_room(room_id.clone(), Some(4)).unwrap();
        assert_eq!(mgr.list_rooms().len(), 1);

        let room = mgr.get_room_mut(&room_id).unwrap();
        let (p1, _) = join(room, "did:key:z6Mk1", "laptop").unwrap();
        let (p2, _) = join(room, "did:key:z6Mk2", "laptop").unwrap();
        assert_eq!(room.participant_count(), 2);

        // Remove participant
        room.remove_participant(&p1);
        assert_eq!(room.participant_count(), 1);

        // Remove last participant — room still exists (manager handles cleanup)
        let room = mgr.get_room_mut(&room_id).unwrap();
        room.remove_participant(&p2);
        assert!(room.is_empty());
    }

    #[test]
    fn test_room_capacity() {
        let mut room = SfuRoom::new(RoomId::new("neighbourhood://test", "small"), Some(2));
        join(&mut room, "did:key:z6MkA", "laptop").unwrap();
        join(&mut room, "did:key:z6MkB", "laptop").unwrap();

        assert!(matches!(
            join(&mut room, "did:key:z6MkC", "laptop"),
            Err(RoomError::RoomFull)
        ));
        // A join that replaces a session takes its place: a full room still takes it.
        let (_, replaced) = join(&mut room, "did:key:z6MkA", "laptop").unwrap();
        assert!(replaced.is_some());
        assert_eq!(room.participant_count(), 2);
    }

    /// Another tab of one browser: the newest join wins.
    #[test]
    fn the_same_did_on_the_same_device_replaces_its_session() {
        let mut room = SfuRoom::new(RoomId::new("n", "r"), Some(8));
        let (first, _) = join(&mut room, "did:a", "laptop").unwrap();
        let (second, replaced) = join(&mut room, "did:a", "laptop").unwrap();

        assert_eq!(replaced, Some(first.clone()));
        assert_eq!(room.participant_count(), 1);
        assert!(!room.participants.contains_key(&first));
        assert_eq!(room.participants[&second].device_id, "laptop");
    }

    /// A phone and a laptop: both are in the call.
    #[test]
    fn the_same_did_on_another_device_is_another_participant() {
        let mut room = SfuRoom::new(RoomId::new("n", "r"), Some(8));
        let (laptop, _) = join(&mut room, "did:a", "laptop").unwrap();
        let (phone, replaced) = join(&mut room, "did:a", "phone").unwrap();

        assert_eq!(replaced, None);
        assert_eq!(room.participant_count(), 2);
        assert!(room.participants.contains_key(&laptop));
        assert!(room.participants.contains_key(&phone));
        // Another DID on a device of the same name is someone else entirely.
        let (_, replaced) = join(&mut room, "did:b", "laptop").unwrap();
        assert_eq!(replaced, None);
        assert_eq!(room.participant_count(), 3);
    }

    #[test]
    fn a_did_holds_a_bounded_number_of_devices_in_a_room() {
        let mut room = SfuRoom::new(RoomId::new("n", "r"), None);
        for device in 0..MAX_DEVICES_PER_DID {
            join(&mut room, "did:a", &format!("device-{device}")).unwrap();
        }
        assert!(matches!(
            join(&mut room, "did:a", "one-too-many"),
            Err(RoomError::TooManyDevices)
        ));
        // Rejoining from a device already in the call still works, and others still join.
        assert!(join(&mut room, "did:a", "device-0").unwrap().1.is_some());
        join(&mut room, "did:b", "device-0").unwrap();
        assert_eq!(room.participant_count(), MAX_DEVICES_PER_DID + 1);
    }

    /// A call about a session acts only on that session, and only for its own DID.
    #[test]
    fn a_session_is_found_only_by_its_own_did() {
        let mut room = SfuRoom::new(RoomId::new("n", "r"), None);
        let (laptop, _) = join(&mut room, "did:a", "laptop").unwrap();
        let (phone, _) = join(&mut room, "did:a", "phone").unwrap();
        let (bobs, _) = join(&mut room, "did:b", "laptop").unwrap();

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
        let b = RoomId::new("n", "b");
        assert_eq!(rooms.next_roster_revision(&a), 1);
        assert_eq!(rooms.next_roster_revision(&a), 2);
        rooms.create_room(a.clone(), None).unwrap();
        rooms.destroy_room(&a).unwrap();
        let b_first = rooms.next_roster_revision(&b);
        assert!(b_first > 2, "room b restarted at {b_first}");
        let b_last = rooms.next_roster_revision(&b);
        let again = rooms.next_roster_revision(&a);
        assert!(
            again > b_last,
            "a recreated room went backwards to {again}, after {b_last}"
        );
    }

    #[test]
    fn a_participant_id_reads_back_from_its_display_form() {
        let pid = ParticipantId::next();
        assert_eq!(ParticipantId::parse(&pid.to_string()), Some(pid));
        assert_eq!(ParticipantId::parse("P"), None);
        assert_eq!(ParticipantId::parse("Q1"), None);
        assert_eq!(ParticipantId::parse("P-1"), None);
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
        restart_participant_ids();
        let first = ParticipantId::next();
        restart_participant_ids();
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
