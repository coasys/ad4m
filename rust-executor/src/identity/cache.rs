//! [`KelCache`]: the key logs this executor checked, kept in the executor database.
//!
//! The events sit in the hash-chain module's `SqliteChainStore` tables (type `coasys:kel`) in
//! `ad4m_db.sqlite`; the last signed head the cache accepted for each log sits beside them in
//! `identity_heads`. Every event passes the identity core's `import` (order, links, every rule
//! of the log) before it is stored, and the store only ever extends a log.
//!
//! Extend only: the cache accepts only events that continue its head. A different event at a
//! seq it holds that is valid on the held prefix below it ([`holding_rival`]) records a fork with
//! `record_fork`, appends nothing, keeps the cached history and calls the fork listener once per
//! new fork (the executor publishes `identity-fork`). A store that answers a shorter log never
//! truncates a held one, and is no fork by itself: over the cached event at its head's seq it is
//! behind ([`CacheError::Behind`]); over another hash it is a [`CacheError::Conflict`] unless
//! its own event there holds. Neither is recorded. Signed heads: a head from the agent language
//! counts only under a key of `identity.storeKeys`; events that arrive through
//! [`KelCache::ingest`] need none.
//! [`KelCache::reset`] (`identity.resetLog`) is the one way a held log leaves: the operator
//! drops this executor's copy, and the next read takes the store's branch.

use std::collections::{HashMap, HashSet};
use std::path::Path;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, LazyLock, Mutex as StdMutex};
use std::time::Duration;

use crate::rt::time::Instant;

use ad4m_hash_chain::store::{ChainStore, SqliteChainStore, StoredEntry};
use ad4m_hash_chain::ChainType;
use ad4m_identity_core::{
    ChainError, Event, FoldError, ForkEvidence, Head, ImportOutcome, KelChain, KeyState, Op,
};
use ad4m_ldk::identity::SignedHead;
use rusqlite::{params, Connection, OptionalExtension};
use tokio::sync::{broadcast, Mutex};

use super::backend::{IdentityBackend, IdentityError};
use super::head::verify_head;
use super::types::StoreBehind;
use super::verdict::{key_verdict, KeyVerdict, VerdictChange};

/// The chain type of key logs in the hash-chain tables.
pub const KEL_TYPE: ChainType = "coasys:kel";

/// The most events one log page holds (`identity-store`'s page size).
const PAGE: u64 = 256;
/// The most pages one read of a log takes from one source (the store's refresh here, the
/// resolver's reads too): 64 × 256 events, far past any person's log.
pub(super) const MAX_PAGES: usize = 64;
/// The most bytes a resolution's read of a foreign `src` holds over all its pages. A person's
/// key log is an incept and a few adds, revokes and rotations, about a kilobyte each (an event
/// the store takes is at most 64 KiB), so 1 MiB holds hundreds of ordinary events. The page cap
/// alone (`MAX_PAGES` × `MAX_LOG_PAGE_BYTES`, about 1 GiB) would let any `agent:READ` session
/// make the executor hold a host's choice of bytes in memory for one answer.
#[cfg(not(target_arch = "wasm32"))]
pub(super) const MAX_SRC_LOG_BYTES: usize = 1 << 20;
/// The most bytes the cache's re-read of the configured store's log from seq 0 holds over all
/// its pages ([`KelCache::store_events_to`]), copies included: one `httpFetch` reply's limit.
/// Larger than [`MAX_SRC_LOG_BYTES`] because the configured store holds every log the identity
/// store takes (up to its length cap), and a log past the cap here hides a fork; still far below
/// the page cap, so a compromised store cannot make the executor hold a gigabyte per conflict.
pub(super) const MAX_STORE_LOG_BYTES: usize = 32 << 20;
/// The most logs whose refresh time the cache remembers; past it the oldest time goes (that
/// log is stale once), never the others.
const REFRESHED_BOUND: usize = 4096;

/// How many verdict changes wait for a slow receiver before it lags.
const CHANGES_CAPACITY: usize = 1024;
/// How long a "no log lists this key" answer holds: a device-only key can gain a log later (a
/// guest's claim lists it as `d1`), so after this the next read asks the store again.
pub const NO_LOG_TTL: Duration = Duration::from_secs(15 * 60);
/// How long a pending mark holds against the bound, and how long a full set of marks makes every
/// key with no fresh answer count as pending after the last key it could not hold. The marks serve
/// the checks after the batch that made them (a later write, a re-check), and a later batch notes
/// the key again; the batch itself judges against its own hold ([`KeyMap::hold`]), which no TTL
/// or bound takes away.
pub(crate) const PENDING_TTL: Duration = Duration::from_secs(15 * 60);
/// The most logs, the most "no log" answers and the most pending marks the key map holds.
/// Past it the logs and the "no log" answers start over and fill again from the cache and the
/// store; the pending marks never do ([`KeyMap::note_pending`]). Over it stay only the logs of
/// local identities ([`KeyMap::pin`]), and the logs and "no log" answers of the keys held now
/// ([`KeyMap::hold`]).
pub(crate) const KEY_MAP_BOUND: usize = 16_384;

/// The trusted part of one log: its state and the seq of its accepted, store-signed head.
/// Nothing past `trusted` counts.
#[derive(Debug)]
pub struct TrustedLog {
    pub state: KeyState,
    pub trusted: u64,
}

/// What the key map knows about one signing key.
#[derive(Clone, Debug)]
pub enum KeyLookup {
    /// A trusted log lists the key (as a device or a master key) at or below its trusted seq.
    Listed { scid: String, log: Arc<TrustedLog> },
    /// No log lists the key, as the store said less than [`NO_LOG_TTL`] ago.
    NoLog,
    /// Nothing known.
    Unknown,
}

#[derive(Default)]
struct KeyMapInner {
    /// Signing multikey → SCID, for every key a trusted log lists at or below its trusted seq.
    keys: HashMap<String, String>,
    logs: HashMap<String, Arc<TrustedLog>>,
    /// Keys no log lists, with when the store said so. The bound keeps a held key's answer.
    no_log: HashMap<String, Instant>,
    /// Signing keys asked about and not answered yet: the key index not asked (a batch's
    /// discovery cap) or not answering, or a log that lists the key only past its
    /// store-signed head. An unanchored link by such a key is `CantCheck`, not `Valid` as
    /// one by a key no log lists: the re-check asks again. Each with when it was last noted.
    pending: HashMap<String, Instant>,
    /// While set and in the future: the pending marks were full when a key was noted, so a
    /// key with no fresh answer counts as pending ([`KeyMap::note_pending`]).
    pending_full_until: Option<Instant>,
    /// The signing keys of batches being judged now, each with how many [`PendingHold`]s name
    /// it: one of them with no answer at judgment is pending, whatever became of its mark
    /// (pruned past [`PENDING_TTL`], or never held while the marks were full), and the bound
    /// keeps a log that lists one and the "no log" answer of one. Outside the bound: it holds
    /// only the keys of batches in flight, and each batch drops its own.
    held: HashMap<String, usize>,
    /// The SCIDs of local identities (a row in `identity_agents`): the bound never drops them.
    pinned: HashSet<String>,
    /// SCID → when (unix seconds, this run) the configured store last confirmed its trusted
    /// head ([`KelCache::accept`]): what a new link is admitted against.
    confirmed: HashMap<String, u64>,
}

/// The key map: what every trusted log in the cache says, readable without `await`, so the
/// link check reads the same answer wherever it runs. The cache feeds it (each accepted head,
/// each read of a trusted log); the resolver adds the store's "no log" answers. A key never
/// leaves its log, so a listing stays for good (within the bound).
///
/// The logs of local identities are pinned ([`KeyMap::pin`]): the bound never drops them, so
/// the anchor of a link a local agent signs ([`super::anchor_for`]) is always here to read.
#[derive(Default)]
pub struct KeyMap {
    inner: StdMutex<KeyMapInner>,
}

/// The signing keys of one batch, held while its links are judged ([`KeyMap::hold`]): one with
/// no answer is pending, and the log that lists one stays in the map. Keep it until the last
/// link of the batch is judged; dropping it lets the keys go. `PendingHold::none()` holds
/// nothing (no key map to hold them in).
#[derive(Default)]
#[must_use = "the batch's keys are held only while the hold lives: keep it until its links are judged"]
pub struct PendingHold {
    map: Option<Arc<KeyMap>>,
    keys: Vec<String>,
    /// The people (DIDs) whose due refresh from the configured store failed in the prepare
    /// that made this hold: their links were judged on the cached log.
    refresh_failed: Vec<String>,
}

impl PendingHold {
    /// A hold of no key.
    pub fn none() -> Self {
        Self::default()
    }

    /// Records that the due refresh of `person`'s log failed.
    pub(crate) fn note_refresh_failed(&mut self, person: String) {
        self.refresh_failed.push(person);
    }

    /// The people whose due refresh failed: a sweep that must see their current logs is
    /// not done ([`crate::perspectives::Recheck::Logged`] runs again).
    pub fn refresh_failures(&self) -> &[String] {
        &self.refresh_failed
    }
}

impl std::fmt::Debug for PendingHold {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("PendingHold")
            .field("keys", &self.keys.len())
            .finish_non_exhaustive()
    }
}

impl Drop for PendingHold {
    fn drop(&mut self) {
        let Some(map) = self.map.take() else {
            return;
        };
        let Ok(mut inner) = map.inner.lock() else {
            return;
        };
        for key in self.keys.drain(..) {
            if let Some(count) = inner.held.get_mut(&key) {
                *count -= 1;
                if *count == 0 {
                    inner.held.remove(&key);
                }
            }
        }
    }
}

impl KeyMap {
    pub fn new() -> Self {
        Self::default()
    }

    /// What the map knows about the signing multikey `key`.
    pub fn lookup(&self, key: &str) -> KeyLookup {
        let Ok(inner) = self.inner.lock() else {
            return KeyLookup::Unknown;
        };
        if let Some(scid) = inner.keys.get(key) {
            if let Some(log) = inner.logs.get(scid) {
                return KeyLookup::Listed {
                    scid: scid.clone(),
                    log: log.clone(),
                };
            }
        }
        match inner.no_log.get(key) {
            Some(at) if at.elapsed() < NO_LOG_TTL => KeyLookup::NoLog,
            _ => KeyLookup::Unknown,
        }
    }

    /// The trusted log of `scid` the map holds.
    pub fn log(&self, scid: &str) -> Option<Arc<TrustedLog>> {
        self.inner.lock().ok()?.logs.get(scid).cloned()
    }

    /// Puts `log` in place of what the map held for `scid`, with every key it lists at or below
    /// its trusted seq; those keys lose their "no log" answers.
    pub fn publish(&self, scid: &str, log: TrustedLog) {
        if let Ok(mut inner) = self.inner.lock() {
            Self::put(&mut inner, scid, log);
        }
    }

    /// [`KeyMap::publish`] in one step with the store's confirmation of the head at
    /// `confirmed` (unix seconds), unless the map holds `scid` at a later trusted seq (an older
    /// read that finished late) or at the same one (then only the confirmation is noted). One
    /// step, so no check pairs a fresh confirmation with the log this one replaces, and an older
    /// read never puts back a key a newer head revoked. `Some(held)`: the log was put in place
    /// of `held`.
    pub fn publish_newer(
        &self,
        scid: &str,
        log: TrustedLog,
        confirmed: Option<u64>,
    ) -> Option<Option<Arc<TrustedLog>>> {
        let mut inner = self.inner.lock().ok()?;
        let held = inner.logs.get(scid).cloned();
        if let Some(h) = &held {
            if h.trusted >= log.trusted {
                if h.trusted == log.trusted {
                    if let Some(at) = confirmed {
                        inner.confirmed.insert(scid.to_string(), at);
                    }
                }
                return None;
            }
        }
        Self::put(&mut inner, scid, log);
        if let Some(at) = confirmed {
            inner.confirmed.insert(scid.to_string(), at);
        }
        Some(held)
    }

    fn put(inner: &mut KeyMapInner, scid: &str, log: TrustedLog) {
        // Room for one log per held key on top of the bound, so a hold past the bound does
        // not make every new log walk the map again.
        if inner.logs.len() >= KEY_MAP_BOUND + inner.held.len() && !inner.logs.contains_key(scid) {
            let KeyMapInner {
                keys,
                logs,
                held,
                pinned,
                confirmed,
                ..
            } = inner;
            logs.retain(|scid, log| {
                pinned.contains(scid)
                    || log
                        .state
                        .masters
                        .iter()
                        .chain(log.state.keys.values())
                        .any(|record| held.contains_key(&record.sign))
            });
            keys.retain(|_, scid| logs.contains_key(scid));
            confirmed.retain(|scid, _| pinned.contains(scid) || logs.contains_key(scid));
        }
        let trusted = log.trusted;
        for record in log.state.masters.iter().chain(log.state.keys.values()) {
            if record.added <= trusted {
                inner.no_log.remove(&record.sign);
                inner.pending.remove(&record.sign);
                inner.keys.insert(record.sign.clone(), scid.to_string());
            }
        }
        inner.logs.insert(scid.to_string(), Arc::new(log));
    }

    /// The store's answer that no log lists `key`. A full map first drops the expired answers,
    /// then every other one; a held key's answer ([`KeyMap::hold`]) stays through both.
    pub fn note_no_log(&self, key: &str) {
        let Ok(mut inner) = self.inner.lock() else {
            return;
        };
        if inner.keys.contains_key(key) {
            return;
        }
        // Room for one answer per held key on top of the bound, as for logs ([`KeyMap::put`]).
        let bound = KEY_MAP_BOUND + inner.held.len();
        if inner.no_log.len() >= bound {
            let KeyMapInner { no_log, held, .. } = &mut *inner;
            no_log.retain(|key, at| held.contains_key(key) || at.elapsed() < NO_LOG_TTL);
            if no_log.len() >= bound {
                no_log.retain(|key, _| held.contains_key(key));
            }
        }
        inner.pending.remove(key);
        inner.no_log.insert(key.to_string(), Instant::now());
    }

    /// Test-only: the store's "no log" for `key`, given at `at` (an answer that has expired).
    #[cfg(test)]
    pub(crate) fn note_no_log_at(&self, key: &str, at: Instant) {
        if let Ok(mut inner) = self.inner.lock() {
            inner.pending.remove(key);
            inner.no_log.insert(key.to_string(), at);
        }
    }

    /// Notes that `key` was asked about and has no answer yet ([`KeyMapInner::pending`]);
    /// cleared by the log that lists it or the store's "no log".
    ///
    /// The bound never drops a fresh mark: that would turn the unanchored link of a key it
    /// noted from `cantCheck` into `valid` with no person, and nothing re-checks a `valid` link
    /// of a key no log lists. A full set first drops the marks older than [`PENDING_TTL`] (a
    /// new batch notes its keys again; a batch still judging holds its keys itself,
    /// [`KeyMap::hold`], so a slow batch loses nothing to the prune).
    /// When it is still full, the key is not held, and for [`PENDING_TTL`] from then every
    /// key with no fresh answer is pending ([`KeyMap::is_pending`]): the map cannot tell the
    /// keys it could not hold from the others.
    pub fn note_pending(&self, key: &str) {
        if let Ok(mut inner) = self.inner.lock() {
            // An expired "no log" answer is none: `lookup` already reads it
            // as `Unknown`, so it must not keep the key out of `pending` —
            // the key was asked about and has no fresh answer.
            if inner
                .no_log
                .get(key)
                .is_some_and(|at| at.elapsed() >= NO_LOG_TTL)
            {
                inner.no_log.remove(key);
            }
            if inner.keys.contains_key(key) || inner.no_log.contains_key(key) {
                return;
            }
            let now = Instant::now();
            if inner.pending.len() >= KEY_MAP_BOUND && !inner.pending.contains_key(key) {
                inner
                    .pending
                    .retain(|_, at| now.duration_since(*at) < PENDING_TTL);
                if inner.pending.len() >= KEY_MAP_BOUND {
                    inner.pending_full_until = Some(now + PENDING_TTL);
                    return;
                }
            }
            inner.pending.insert(key.to_string(), now);
        }
    }

    /// Whether `key` is asked about and unanswered ([`KeyMap::note_pending`]): a batch being
    /// judged holds it ([`KeyMap::hold`]), it holds a mark, or the marks were full within
    /// [`PENDING_TTL`] and the map has no answer for it (no log lists it, no fresh "no log").
    pub fn is_pending(&self, key: &str) -> bool {
        let Ok(inner) = self.inner.lock() else {
            return false;
        };
        if inner.held.contains_key(key) || inner.pending.contains_key(key) {
            return true;
        }
        inner
            .pending_full_until
            .is_some_and(|until| Instant::now() < until)
            && !inner.keys.contains_key(key)
            && inner
                .no_log
                .get(key)
                .is_none_or(|at| at.elapsed() >= NO_LOG_TTL)
    }

    /// Holds `keys` (signing multikeys) for one batch until the returned hold drops. A key of
    /// them the map has no answer for when the batch's links are judged is pending
    /// ([`KeyMap::is_pending`]), so its unanchored link is `CantCheck`, not `Valid` as one by a
    /// key no log lists. A log that lists a key of them and the "no log" answer of one stay
    /// past [`KEY_MAP_BOUND`], so what the batch read is there to judge by; a newer head still
    /// replaces it. The marks of [`KeyMap::note_pending`] are bounded and age out after
    /// [`PENDING_TTL`]; nothing bounds how long a batch takes between its prepare and its
    /// judgment (each signer's refresh waits on the store), so the batch keeps its own.
    pub fn hold(self: &Arc<Self>, keys: impl IntoIterator<Item = String>) -> PendingHold {
        let keys: Vec<String> = keys
            .into_iter()
            .collect::<HashSet<String>>()
            .into_iter()
            .collect();
        if let Ok(mut inner) = self.inner.lock() {
            for key in &keys {
                *inner.held.entry(key.clone()).or_insert(0) += 1;
            }
        }
        PendingHold {
            map: Some(self.clone()),
            keys,
            refresh_failed: Vec::new(),
        }
    }

    /// Test-only: ages the pending mark of `key` to `at` (as if noted then).
    #[cfg(test)]
    pub(crate) fn note_pending_at(&self, key: &str, at: Instant) {
        if let Ok(mut inner) = self.inner.lock() {
            if let Some(mark) = inner.pending.get_mut(key) {
                *mark = at;
            }
        }
    }

    /// Test-only: whether `key` holds a pending mark of its own (not a batch's hold).
    #[cfg(test)]
    pub(crate) fn has_pending_mark(&self, key: &str) -> bool {
        self.inner
            .lock()
            .is_ok_and(|inner| inner.pending.contains_key(key))
    }

    /// The keys of `state` (listed at or below `trusted`) that hold a "no log" answer, fresh or
    /// not, or a pending lookup: their links were judged without this log.
    fn no_log_keys(&self, state: &KeyState, trusted: u64) -> Vec<String> {
        let Ok(inner) = self.inner.lock() else {
            return vec![];
        };
        state
            .masters
            .iter()
            .chain(state.keys.values())
            .filter(|r| {
                r.added <= trusted
                    && (inner.no_log.contains_key(&r.sign) || inner.pending.contains_key(&r.sign))
            })
            .map(|r| r.sign.clone())
            .collect()
    }

    /// Every signing key a log in the map lists.
    pub fn listed_keys(&self) -> Vec<String> {
        self.inner
            .lock()
            .map(|inner| inner.keys.keys().cloned().collect())
            .unwrap_or_default()
    }

    /// Keeps the log of the local identity `scid` through the bound, from now on (an agent of
    /// this executor speaks for it). The pin outlives [`KeyMap::forget`].
    pub fn pin(&self, scid: &str) {
        if let Ok(mut inner) = self.inner.lock() {
            inner.pinned.insert(scid.to_string());
        }
    }

    /// Drops the log of `scid` and its keys (`identity.resetLog`). A pin stays: the next
    /// accepted head of the log puts it back for good.
    pub fn forget(&self, scid: &str) {
        if let Ok(mut inner) = self.inner.lock() {
            inner.logs.remove(scid);
            inner.confirmed.remove(scid);
            inner.keys.retain(|_, held| held != scid);
        }
    }

    /// Notes that the configured store confirmed the trusted head of `scid` at `at` (unix
    /// seconds): it signed that head in an answer this executor just read.
    pub fn note_confirmed(&self, scid: &str, at: u64) {
        if let Ok(mut inner) = self.inner.lock() {
            inner.confirmed.insert(scid.to_string(), at);
        }
    }

    /// Whether a new link listed in the log of `scid` may be admitted on the map's answer at
    /// `now`: the store confirmed that log's trusted head less than `window` seconds before.
    /// Which key signed it does not enter: a link this executor signs itself is exempt by
    /// where it is written, not by its key ([`crate::identity::check_signed_own`]), since the
    /// same key, copied and revoked, may sign a link that arrives from a peer.
    pub fn admits(&self, scid: &str, now: u64, window: u64) -> bool {
        let Ok(inner) = self.inner.lock() else {
            return false;
        };
        inner
            .confirmed
            .get(scid)
            .is_some_and(|at| now.saturating_sub(*at) < window)
    }
}

static KEY_MAP: LazyLock<Arc<KeyMap>> = LazyLock::new(|| Arc::new(KeyMap::new()));

/// The executor's key map: the one the cache of [`super::init`] feeds and every link check
/// reads.
pub fn global_key_map() -> Arc<KeyMap> {
    KEY_MAP.clone()
}

/// Why the cache refused or could not answer.
#[derive(Debug, thiserror::Error)]
pub enum CacheError {
    /// Two different events at one seq, the other one valid on the held prefix below it
    /// ([`holding_rival`]): recorded. Nothing was appended; the cached history stays.
    #[error("fork at seq {}: ours {}, theirs {}", .0.seq, .0.ours, .0.theirs)]
    Fork(ForkEvidence),
    /// The store's signed head names another hash at a seq the cache holds, and no event of
    /// the store's that holds there came with it: a signed head names a hash, not an event, so
    /// this is no fork. Nothing recorded, nobody alerted; the cached log answers.
    #[error(
        "the store's head names {} at seq {}, the cached log holds {} there, and no valid event of the store's shows it",
        .0.theirs, .0.seq, .0.ours
    )]
    Conflict(ForkEvidence),
    /// The store answered less than the cache holds on the same branch: a signed head below the
    /// cached one over the cached event at its seq (`store`), or no log (`None`) of one it
    /// signed a head of. A store restored from a backup, or not caught up. Nothing recorded,
    /// nobody alerted; the cached log and its accepted head stay, and the next refresh tries
    /// again.
    #[error(
        "the store is behind the cache: its head is at seq {}, the cached log's at {ours}",
        .store.map_or_else(|| "none (no log)".to_string(), |s| s.to_string())
    )]
    Behind { store: Option<u64>, ours: u64 },
    /// The events do not continue the log, or break one of its rules.
    #[error("the events do not fold: {0}")]
    Fold(ChainError<FoldError>),
    /// The events start past the cached head (`have`: the cached head's seq, if any).
    #[error("the events start at seq {first}, after a gap")]
    Gap { have: Option<u64>, first: u64 },
    /// The agent language holds no log of the identity and the cache holds none either.
    #[error("no log of this identity")]
    NotFound,
    #[error("the store's head is not signed by a key of identity.storeKeys")]
    BadHeadSignature,
    #[error("the identity store is unavailable: {0}")]
    Unavailable(String),
    /// The cache's own storage failed.
    #[error("the key-log cache: {0}")]
    Storage(String),
}

impl CacheError {
    /// `Some((seq, format))` when the store's events name a later format of this identity's log
    /// ([`FormatError::later_format`]): this build cannot read the log past `seq`.
    pub fn later_format(&self) -> Option<(u64, String)> {
        match self {
            CacheError::Fold(ChainError::Policy(FoldError::Format(f))) => f.later_format(),
            _ => None,
        }
    }
}

impl From<IdentityError> for CacheError {
    fn from(e: IdentityError) -> Self {
        match e {
            IdentityError::BadHeadSignature => CacheError::BadHeadSignature,
            IdentityError::NotFound => CacheError::NotFound,
            other => CacheError::Unavailable(other.to_string()),
        }
    }
}

fn storage(e: impl std::fmt::Display) -> CacheError {
    CacheError::Storage(e.to_string())
}

/// What [`KelCache::ingest`] did.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Ingested {
    /// New events continued the log; its head now.
    Appended(Head),
    /// The cache held every event already.
    AlreadyHave,
}

/// Called once for each fork the cache records for the first time: `(did, evidence)`.
pub type ForkListener = Box<dyn Fn(&str, &ForkEvidence) + Send + Sync>;

/// Called with an SCID each time the cache takes new state for its log: events appended, a
/// head accepted that changed the trusted seq, or the log dropped (`reset`). It runs while the
/// cache holds its locks: it must not wait on the cache (spawn instead).
pub type ChangeListener = Box<dyn Fn(&str) + Send + Sync>;

/// One identity's fetch gate: one fetch at a time, and which of them succeeded.
#[derive(Default)]
struct Gate {
    one_fetch: Mutex<()>,
    /// The fetches begun under this gate.
    begun: AtomicU64,
    /// The number (counted in `begun`) of the last fetch that succeeded.
    succeeded: AtomicU64,
    /// When (Unix seconds) that fetch's store read succeeded: the time a reuse of its result
    /// counts as read, not the time the reuser got the chains lock.
    succeeded_at: AtomicU64,
}

/// A caller's hold on one identity's fetch gate ([`KelCache::fetching`]). Its
/// drop — the fetch answered, or the caller's future was cancelled — removes
/// the map's entry, but only while the map still holds this very handle and no
/// other caller does ([`Arc::strong_count`] `== 2`: the map's and the handle the
/// drop took out of this guard): a stale generation's drop removes no newer
/// caller's entry. The drop takes the handle before it counts and lets it go
/// while the map's mutex is still held, so two guards dropped at once can never
/// both count their own holds: the second one's check sees the first one's
/// handle already gone.
struct FetchGate<'a> {
    fetching: &'a StdMutex<HashMap<String, Arc<Gate>>>,
    scid: String,
    gate: Option<Arc<Gate>>,
}

impl Drop for FetchGate<'_> {
    fn drop(&mut self) {
        let mut fetching = self
            .fetching
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        let Some(gate) = self.gate.take() else {
            return;
        };
        if fetching
            .get(&self.scid)
            .is_some_and(|held| Arc::ptr_eq(held, &gate))
            && Arc::strong_count(&gate) == 2
        {
            fetching.remove(&self.scid);
        }
    }
}

/// Test seam: [`KelCache::fetch`] stores the time of the store's answer in `at` and notifies
/// right after it takes that time, for the log `id`.
#[cfg(test)]
type AnsweredAtSlot = Option<(String, Arc<AtomicU64>, Arc<tokio::sync::Notify>)>;
#[cfg(test)]
static ANSWERED_AT: StdMutex<AnsweredAtSlot> = StdMutex::new(None);

/// One log's refresh state ([`KelCache::refresh_check`]): the throttle time of its last
/// attempt and the outcome `(attempt number, failed)` of its latest-started refresh. One
/// entry, so evicting it forgets both at once.
#[derive(Clone, Copy, Debug, Default)]
struct RefreshState {
    at: Option<u64>,
    outcome: Option<(u64, bool)>,
    /// Write order, for the bound's eviction (least recently written goes).
    touched: u64,
}

/// What a link's read does about a log's refresh ([`KelCache::refresh_check`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RefreshCheck {
    /// Read from the store: no entry, no outcome, or the throttle window passed.
    Refetch,
    /// Throttled after a successful refresh.
    Fresh,
    /// Throttled after a failed refresh: no refetch, the failure stands.
    FreshFailed,
}

fn refresh_check_of(state: Option<&RefreshState>, now: u64, window: u64) -> RefreshCheck {
    let Some(state) = state else {
        return RefreshCheck::Refetch;
    };
    let fresh = state.at.is_some_and(|at| now.saturating_sub(at) < window);
    match (fresh, state.outcome) {
        (true, Some((_, false))) => RefreshCheck::Fresh,
        (true, Some((_, true))) => RefreshCheck::FreshFailed,
        _ => RefreshCheck::Refetch,
    }
}

/// Test hook: runs once inside [`KelCache::refresh_check`]'s lock, before the decision, to
/// place a concurrent eviction exactly between the read and the decision.
#[cfg(test)]
#[allow(clippy::type_complexity)]
static REFRESH_CHECK_HOOK: StdMutex<
    Option<Box<dyn FnOnce(&mut HashMap<String, RefreshState>) + Send>>,
> = StdMutex::new(None);

/// Test hook: evicts `scid`'s entry inside the next [`KelCache::refresh_check`], between
/// the read's lock and the decision.
#[cfg(test)]
pub(crate) fn evict_at_next_refresh_check(scid: &str) {
    let scid = scid.to_string();
    *REFRESH_CHECK_HOOK.lock().unwrap() = Some(Box::new(move |states| {
        states.remove(&scid);
    }));
}

/// The verified key logs, by SCID.
pub struct KelCache {
    store: SqliteChainStore,
    /// `identity_heads`: the last signed head accepted per log.
    meta: StdMutex<Connection>,
    chains: Mutex<HashMap<String, KelChain>>,
    /// One fetch per identity at a time, so concurrent callers share store round
    /// trips. Each caller holds the gate through a guard ([`FetchGate`]) whose
    /// drop removes the entry once no other caller holds the handle — a refresh
    /// cancelled mid-fetch leaves no gate a later refresh would find stale, and
    /// the map holds exactly the identities with a fetch in flight.
    fetching: StdMutex<HashMap<String, Arc<Gate>>>,
    /// Each log's refresh state, in memory only (after a restart every log counts as stale):
    /// the throttle time of its last refresh attempt and the outcome of its latest-started
    /// refresh, in ONE entry under ONE lock ([`RefreshState`]). Reads, transitions and the
    /// bound's eviction see and change both together, so no reader can combine a "fresh"
    /// throttle with an outcome that was evicted meanwhile ([`KelCache::refresh_check`]).
    refresh_state: StdMutex<HashMap<String, RefreshState>>,
    /// When the store last answered each log's read (unix seconds), in memory only: what a
    /// session admission's freshness counts ([`KelCache::read_ok_within`]). A failed refresh
    /// never notes one, so an outage cannot age-stamp a stale head as fresh.
    read_ok: StdMutex<HashMap<String, u64>>,
    /// Attempt numbers, taken when a refresh starts (before any await), so a failure of a
    /// later-started refresh is never hidden by an earlier one's success, even when that
    /// success's store-answer time is equal or newer. Also orders the bound's eviction.
    attempt_seq: AtomicU64,
    /// The logs the configured store answers behind the cache ([`CacheError::Behind`]), in
    /// memory only, until a refresh succeeds ([`KelCache::store_behind`]).
    behind: StdMutex<HashMap<String, StoreBehind>>,
    store_keys: Vec<String>,
    on_fork: Option<ForkListener>,
    on_change: Option<ChangeListener>,
    /// What every trusted log says, for synchronous readers (the link check).
    key_map: Arc<KeyMap>,
    /// Key verdicts that an accepted head changed ([`KelCache::subscribe`]).
    changes: broadcast::Sender<VerdictChange>,
}

const META_SCHEMA: &str = "CREATE TABLE IF NOT EXISTS identity_heads (
    scid TEXT PRIMARY KEY,
    head TEXT NOT NULL,
    accepted_at INTEGER NOT NULL
);
CREATE TABLE IF NOT EXISTS identity_fork_signers (
    scid TEXT NOT NULL,
    signer TEXT NOT NULL,
    seq INTEGER NOT NULL,
    theirs TEXT NOT NULL,
    PRIMARY KEY (scid, signer)
);
-- One row per key-verdict change an accepted head publishes, so the re-check recovers from
-- a change its receiver lagged past, after the log left the bounded key map too.
CREATE TABLE IF NOT EXISTS identity_key_marks (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    multikey TEXT NOT NULL,
    scid TEXT NOT NULL,
    UNIQUE (multikey, scid)
);";

fn now() -> u64 {
    super::now()
}

/// The SCID of `did` (`did:scid:coasys:1:<scid>`), or `did` itself when it is a bare SCID.
pub fn scid_from(did: &str) -> &str {
    did.strip_prefix(ad4m_identity_core::DID_PREFIX)
        .unwrap_or(did)
}

/// The log that `events` start (from seq 0, in any order, repeats dropped), checked to be
/// `scid`'s; with the events in seq order.
pub fn fold_log(scid: &str, events: &[Event]) -> Result<(KelChain, Vec<Event>), CacheError> {
    #[cfg(test)]
    tests::FOLDS.with(|folds| folds.set(folds.get() + 1));
    let mut sorted: Vec<Event> = events.to_vec();
    sorted.sort_by_key(|e| e.seq);
    sorted.dedup_by(|a, b| a.seq == b.seq && a == b);
    match sorted.first() {
        None => return Err(CacheError::NotFound),
        Some(first) if first.seq != 0 => {
            return Err(CacheError::Gap {
                have: None,
                first: first.seq,
            })
        }
        Some(_) => {}
    }
    let chain = ad4m_identity_core::fold(&sorted).map_err(CacheError::Fold)?;
    if chain.id() != scid {
        return Err(CacheError::Fold(ChainError::WrongChain {
            want: scid.to_string(),
            got: chain.id().clone(),
        }));
    }
    Ok((chain, sorted))
}

/// The fold of `held`'s events below `seq`: the log a rival at `seq` steps on.
fn prefix_below(scid: &str, held: &[Event], seq: u64) -> Result<KelChain, CacheError> {
    let prefix: Vec<Event> = held.iter().filter(|e| e.seq < seq).cloned().collect();
    fold_log(scid, &prefix).map(|(chain, _)| chain)
}

/// Whether `rival` steps on `below` (its seq, prev, chain id, every rule of `KelPolicy`, the
/// proofs): what a fold of `below`'s events and the rival checks, without folding them again.
/// The module's `import` compares hashes only and checks no proof of an event at a held seq, so
/// a hash-only conflict is no evidence until the rival steps here: without it anybody could
/// raise forks with no key. `Err` says why the rival does not hold.
fn rival_steps(below: KelChain, rival: &Event) -> Result<(), CacheError> {
    #[cfg(test)]
    tests::STEPS.with(|steps| steps.set(steps.get() + 1));
    below
        .appended(&ad4m_identity_core::KelPolicy, rival)
        .map(|_| ())
        .map_err(CacheError::Fold)
}

/// The master of `chain` (a log holding `rival.seq`) that signed `rival`, as the identity store
/// charges a fork: the master current before `rival.seq`, or for a `rotate` the key it names
/// (the log's successor there, or the committed next key). `None` for an `incept`, or unless
/// `rival` carries exactly one proof and it verifies under that key. One proof check, no fold: a
/// body no master of the log signed alone is refused before the prefix is read, and a fork is
/// charged to one master.
pub fn rival_signer(chain: &KelChain, rival: &Event) -> Option<String> {
    let seq = rival.seq;
    let masters = &chain.state().masters;
    let at = masters
        .iter()
        .position(|m| m.added < seq && m.revoked.is_none_or(|r| r >= seq))?;
    let signer = match &rival.op {
        Op::Rotate { master, salt, .. } => match masters.get(at + 1) {
            Some(successor) => (successor.sign == *master).then(|| master.clone())?,
            None => (chain.state().next.as_ref()
                == Some(&ad4m_identity_core::commitment(master, salt)))
            .then(|| master.clone())?,
        },
        Op::Incept { .. } => return None,
        _ => masters[at].sign.clone(),
    };
    // A later event has one signer, so `KelPolicy` takes exactly one proof, and it must verify
    // (K4, K10): a copy with any other proof fails there and is refused here, before it costs a
    // copy of the prefix's fold.
    matches!(rival.proof.as_slice(), [only]
        if ad4m_hash_chain::verify_proof(rival, only, &signer, ad4m_identity_core::KEL_DOMAIN).is_ok())
    .then_some(signer)
}

/// The rival of `fork` among `served` that a master of `chain` signed and that holds on `held`
/// ([`rival_signer`], [`rival_steps`]), with its signer. Every copy at the fork's seq with its
/// hash is tried, as `import` tries every copy: one with its proofs stripped hashes the same as
/// the signed one. Else why none holds.
pub fn holding_rival<'a>(
    scid: &str,
    chain: &KelChain,
    held: &[Event],
    fork: &ForkEvidence,
    served: &'a [Event],
) -> Result<(&'a Event, String), CacheError> {
    let rivals = signed_rivals(chain, fork, served);
    if rivals.is_empty() {
        return Err(unsigned_rival(fork));
    }
    // The prefix folds once and each distinct signed copy steps on a copy of it: a host can
    // serve a thousand copies of one event in one answer (the same hash), and a fold per copy
    // would cost copies × prefix. A copy with a junk proof beside the master's is refused by
    // `rival_signer`, and repeats are dropped, so only a body the master signed is stepped.
    let below = prefix_below(scid, held, fork.seq)?;
    let mut why = None;
    for (rival, signer) in rivals {
        match rival_steps(below.clone(), rival) {
            Ok(()) => return Ok((rival, signer)),
            Err(e) => why = why.or(Some(e)),
        }
    }
    Err(why.unwrap_or_else(|| unsigned_rival(fork)))
}

/// The copies in `served` of the event at `fork.seq` with the hash `fork.theirs` that a master of
/// `chain` signed, with that master; each distinct copy once (a host can repeat one in an answer).
fn signed_rivals<'a>(
    chain: &KelChain,
    fork: &ForkEvidence,
    served: &'a [Event],
) -> Vec<(&'a Event, String)> {
    let mut copies: Vec<&'a Event> = Vec::new();
    for e in served.iter().filter(|e| {
        e.seq == fork.seq && ad4m_identity_core::event_hash(e).is_ok_and(|h| h == fork.theirs)
    }) {
        if !copies.contains(&e) {
            copies.push(e);
        }
    }
    copies
        .into_iter()
        .filter_map(|e| rival_signer(chain, e).map(|signer| (e, signer)))
        .collect()
}

fn unsigned_rival(fork: &ForkEvidence) -> CacheError {
    CacheError::Fold(ChainError::Malformed(format!(
        "no event at seq {} with the hash {} is signed by a master of the log",
        fork.seq, fork.theirs
    )))
}

impl KelCache {
    /// The events of a store's page, each checked by `Event::from_json`. The page's head
    /// signature is checked before its events are read, so a later format is named only from a
    /// page a store key signed. A later format at a seq the cached log (head at `cached_seq`)
    /// already holds as a valid event contradicts that log: no later format, a broken page.
    fn page_events(
        page: &ad4m_ldk::identity::LogPage,
        store_keys: &[String],
        cached_seq: Option<u64>,
    ) -> Result<Vec<Event>, CacheError> {
        if !verify_head(&page.head, store_keys) {
            return Err(CacheError::BadHeadSignature);
        }
        page.events
            .iter()
            .map(Event::from_json)
            .collect::<Result<Vec<_>, _>>()
            .map_err(|e| {
                let e = CacheError::Fold(ChainError::Policy(e));
                match e.later_format() {
                    Some((seq, format)) if cached_seq.is_some_and(|held| seq <= held) => {
                        CacheError::Fold(ChainError::Malformed(format!(
                            "the store's page names {format} at seq {seq}, which the cached log holds as coasys/1"
                        )))
                    }
                    _ => e,
                }
            })
    }

    /// The cache in the database file at `path` (the executor's `ad4m_db.sqlite`), trusting
    /// heads signed by `store_keys` (multikeys).
    pub fn open(path: impl AsRef<Path>, store_keys: Vec<String>) -> Result<Self, CacheError> {
        let store = SqliteChainStore::open(path.as_ref()).map_err(storage)?;
        let meta = Connection::open(path.as_ref()).map_err(storage)?;
        // The store's connection writes the same file; `reset` deletes through this one.
        meta.busy_timeout(std::time::Duration::from_secs(5))
            .map_err(storage)?;
        Self::with(store, meta, store_keys, global_key_map())
    }

    /// [`KelCache::open`] feeding `key_map` (tests: a restart with a fresh key map).
    #[cfg(test)]
    pub(crate) fn open_with_map(
        path: impl AsRef<Path>,
        store_keys: Vec<String>,
        key_map: Arc<KeyMap>,
    ) -> Result<Self, CacheError> {
        let store = SqliteChainStore::open(path.as_ref()).map_err(storage)?;
        let meta = Connection::open(path.as_ref()).map_err(storage)?;
        Self::with(store, meta, store_keys, key_map)
    }

    fn with(
        store: SqliteChainStore,
        meta: Connection,
        store_keys: Vec<String>,
        key_map: Arc<KeyMap>,
    ) -> Result<Self, CacheError> {
        meta.execute_batch(META_SCHEMA).map_err(storage)?;
        Ok(KelCache {
            store,
            meta: StdMutex::new(meta),
            chains: Mutex::new(HashMap::new()),
            fetching: StdMutex::new(HashMap::new()),
            refresh_state: StdMutex::new(HashMap::new()),
            read_ok: StdMutex::new(HashMap::new()),
            attempt_seq: AtomicU64::new(0),
            behind: StdMutex::new(HashMap::new()),
            store_keys,
            on_fork: None,
            on_change: None,
            key_map,
            changes: broadcast::channel(CHANGES_CAPACITY).0,
        })
    }

    /// The key map this cache feeds.
    pub fn key_map(&self) -> &Arc<KeyMap> {
        &self.key_map
    }

    /// Fires when an accepted head changes a key's verdict at the trusted seq (a revocation,
    /// a key a log lists for the first time after the key map answered "no log" for it). A receiver that lags misses changes: it re-checks everything
    /// it holds then.
    pub fn subscribe(&self) -> broadcast::Receiver<VerdictChange> {
        self.changes.subscribe()
    }

    /// Puts the trusted part of `state` (up to `trusted`) into the key map, with the store's
    /// confirmation at `confirmed` in the same step ([`KeyMap::publish_newer`]: never in place
    /// of a later trusted seq), and fires a [`VerdictChange`] for each key whose verdict differs
    /// from what the map held. For a log the map did not hold: each key it had answered "no
    /// log" for or was still asking about, and each device key that no longer counts.
    fn publish_trusted(&self, scid: &str, state: &KeyState, trusted: u64, confirmed: Option<u64>) {
        let had_no_log = self.key_map.no_log_keys(state, trusted);
        let Some(held) = self.key_map.publish_newer(
            scid,
            TrustedLog {
                state: state.clone(),
                trusted,
            },
            confirmed,
        ) else {
            return;
        };
        let keys = state
            .masters
            .iter()
            .chain(state.keys.values())
            .map(|r| r.sign.clone());
        let mut changed_keys = Vec::new();
        for key in keys {
            let verdict = key_verdict(state, trusted, &key);
            let changed = match &held {
                Some(h) => key_verdict(&h.state, h.trusted, &key) != verdict,
                // A log the map did not hold (loaded after a restart, or evicted and read
                // again): its device keys that no longer count may have stored links judged
                // while the log was away, a revocation among them.
                None => {
                    had_no_log.contains(&key)
                        || (verdict != KeyVerdict::Valid && state.device_key_id_of(&key).is_some())
                }
            };
            if changed {
                changed_keys.push(key.clone());
                // No receiver is not an error: nothing re-checks then.
                let _ = self.changes.send(VerdictChange {
                    key,
                    scid: scid.to_string(),
                    verdict,
                });
            }
        }
        self.journal_marks(scid, &changed_keys);
    }

    /// Writes one `identity_key_marks` row per changed key of this publish. A change the
    /// re-check's bounded receiver lags past is still found in the journal after the log left
    /// the bounded key map ([`KelCache::marked_since`]). A failed write only logs.
    fn journal_marks(&self, scid: &str, changed_keys: &[String]) {
        let Ok(meta) = self.meta.lock() else {
            return;
        };
        for key in changed_keys {
            if let Err(e) = meta.execute(
                "INSERT INTO identity_key_marks (multikey, scid) VALUES (?1, ?2)
                 ON CONFLICT DO NOTHING",
                params![key, scid],
            ) {
                log::warn!("identity: could not journal the change of {key} in {scid}: {e}");
                return;
            }
        }
    }

    /// The `(key, scid)` journaled past mark `id` ([`KelCache::journal_marks`]): every
    /// verdict change the re-check's receiver may have missed, with the log that can be
    /// read back for it even after the key map dropped it.
    pub(crate) fn marked_since(&self, id: u64) -> Result<Vec<(String, String)>, CacheError> {
        let meta = self.meta.lock().map_err(storage)?;
        let mut statement = meta
            .prepare("SELECT DISTINCT multikey, scid FROM identity_key_marks WHERE id > ?1")
            .map_err(storage)?;
        let rows = statement
            .query_map(params![id as i64], |row| Ok((row.get(0)?, row.get(1)?)))
            .map_err(storage)?;
        rows.collect::<Result<_, _>>().map_err(storage)
    }

    /// Retires the marks nothing reads again: [`KelCache::marked_since`] only reads ids past
    /// the lag recovery's `swept` mark, and a repeated change writes a fresh row. Returns the
    /// rows deleted.
    pub(crate) fn retire_marks(&self, swept: u64) -> Result<usize, CacheError> {
        let meta = self.meta.lock().map_err(storage)?;
        meta.execute(
            "DELETE FROM identity_key_marks WHERE id <= ?1",
            params![swept as i64],
        )
        .map_err(storage)
    }

    /// Every journal row as `(id, multikey, scid)`, for tests.
    #[cfg(test)]
    pub(crate) fn mark_rows(&self) -> Vec<(i64, String, String)> {
        let meta = self.meta.lock().unwrap();
        let mut statement = meta
            .prepare("SELECT id, multikey, scid FROM identity_key_marks ORDER BY id")
            .unwrap();
        statement
            .query_map([], |r| Ok((r.get(0)?, r.get(1)?, r.get(2)?)))
            .unwrap()
            .collect::<Result<_, _>>()
            .unwrap()
    }

    /// The id of the last journaled mark (0 for none): the recovery's next `since`.
    pub(crate) fn last_mark(&self) -> Result<u64, CacheError> {
        let meta = self.meta.lock().map_err(storage)?;
        meta.query_row(
            "SELECT COALESCE(MAX(id), 0) FROM identity_key_marks",
            [],
            |row| row.get::<_, i64>(0),
        )
        .map(|id| id as u64)
        .map_err(storage)
    }

    /// Pins the local identity `scid` in the key map ([`KeyMap::pin`]) and loads its trusted
    /// log there, so a link its agents sign carries its anchor with no read of the cache. At
    /// startup for every bound identity, and when an agent binds to one. `Ok(false)`: the
    /// cache holds no trusted log of it yet; its next accepted head puts it in the map.
    pub async fn keep_local(&self, scid: &str) -> Result<bool, CacheError> {
        self.key_map.pin(scid);
        Ok(self.trusted(scid).await?.is_some())
    }

    /// Whether `identity.storeKeys` names at least one key: without one the cache accepts no
    /// head, so no log ever has a trusted seq and no publish or claim can bind an agent.
    pub fn trusts_a_store(&self) -> bool {
        !self.store_keys.is_empty()
    }

    /// `identity.storeKeys` (multikeys): the keys a store head counts under. A pre-join read,
    /// which has no head to name its store, names one of them.
    pub fn store_keys(&self) -> &[String] {
        &self.store_keys
    }

    /// Calls `listener` for each fork recorded for the first time.
    pub fn set_fork_listener(&mut self, listener: ForkListener) {
        self.on_fork = Some(listener);
    }

    /// Calls `listener` with the SCID each time the cache takes new state for a log (see
    /// [`ChangeListener`]): the one place every refresh, ingest and accepted head goes through.
    pub fn set_change_listener(&mut self, listener: ChangeListener) {
        self.on_change = Some(listener);
    }

    fn changed(&self, scid: &str) {
        if let Some(listener) = &self.on_change {
            listener(scid);
        }
    }

    /// The cached log of `scid` (memory, else rebuilt from the database with `fold`).
    pub async fn chain(&self, scid: &str) -> Result<Option<KelChain>, CacheError> {
        let mut chains = self.chains.lock().await;
        self.chain_locked(&mut chains, scid).await
    }

    async fn chain_locked(
        &self,
        chains: &mut HashMap<String, KelChain>,
        scid: &str,
    ) -> Result<Option<KelChain>, CacheError> {
        if let Some(chain) = chains.get(scid) {
            return Ok(Some(chain.clone()));
        }
        let events = self.stored_events(scid, 0).await?;
        if events.is_empty() {
            return Ok(None);
        }
        let chain = ad4m_identity_core::fold(&events).map_err(CacheError::Fold)?;
        chains.insert(scid.to_string(), chain.clone());
        Ok(Some(chain))
    }

    /// The cached events of `scid` from seq `from` on.
    pub async fn stored_events(&self, scid: &str, from: u64) -> Result<Vec<Event>, CacheError> {
        let entries = self
            .store
            .range(KEL_TYPE, &scid.to_string(), from, u32::MAX)
            .await
            .map_err(storage)?;
        entries
            .iter()
            .map(|e| e.entry::<Event>().map_err(storage))
            .collect()
    }

    /// The cached event of `scid` at `seq`, if cached.
    pub async fn stored_event(&self, scid: &str, seq: u64) -> Result<Option<Event>, CacheError> {
        let entries = self
            .store
            .range(KEL_TYPE, &scid.to_string(), seq, 1)
            .await
            .map_err(storage)?;
        entries
            .first()
            .map(|e| e.entry::<Event>().map_err(storage))
            .transpose()
            .map(|event| event.filter(|e| e.seq == seq))
    }

    /// The last signed head accepted for `scid`.
    pub fn accepted_head(&self, scid: &str) -> Result<Option<SignedHead>, CacheError> {
        let meta = self.meta.lock().map_err(storage)?;
        let row: Option<String> = meta
            .query_row(
                "SELECT head FROM identity_heads WHERE scid = ?1",
                params![scid],
                |row| row.get(0),
            )
            .optional()
            .map_err(storage)?;
        drop(meta);
        #[cfg(test)]
        {
            let next = tests::ADVANCE_AFTER_HEAD_READ
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .take();
            if let Some(next) = next {
                self.accept_head(&next)?;
            }
        }
        row.map(|head| serde_json::from_str(&head).map_err(storage))
            .transpose()
    }

    /// Reads the trusted part of every log the cache holds a head for into the key map, so the
    /// map fires a [`VerdictChange`] for each key that no longer counts (a revocation) and
    /// the signer re-check re-judges the links
    /// stored `valid` by it ([`KelCache::publish_trusted`] on a log the map did not hold).
    /// Called once, at start, once the perspectives are open. A log that fails to read is
    /// logged and skipped: its next read fires the same changes. The number of logs read.
    pub async fn load_held(&self) -> Result<usize, CacheError> {
        let scids: Vec<String> = {
            let meta = self.meta.lock().map_err(storage)?;
            let mut statement = meta
                .prepare("SELECT scid FROM identity_heads")
                .map_err(storage)?;
            let rows = statement.query_map([], |row| row.get(0)).map_err(storage)?;
            rows.collect::<Result<_, _>>().map_err(storage)?
        };
        let mut read = 0;
        for scid in scids {
            match self.trusted(&scid).await {
                Ok(Some(_)) => read += 1,
                Ok(None) => {}
                Err(e) => log::warn!("identity: could not read the log of {scid} at start: {e}"),
            }
        }
        Ok(read)
    }

    /// The cached log of `scid` with its trusted seq: the seq of the accepted head, while that
    /// head still verifies under `identity.storeKeys` (heads persist across a change of the
    /// keys) and the cached log reaches it with the same hash. `None` when the cache holds no
    /// log or no such head.
    ///
    /// A listing proves nothing about the listed key's holder (an `add` carries only the
    /// master's signature; the store checks the claim behind it), so every read that maps a key
    /// to its person reads the log only up to this seq. Events past it (from a foreign `src`,
    /// or not yet under a store head) are for resolution display only.
    pub async fn trusted(&self, scid: &str) -> Result<Option<(KelChain, u64)>, CacheError> {
        Ok(self
            .trusted_head(scid)
            .await?
            .map(|(chain, head)| (chain, head.seq)))
    }

    /// [`KelCache::trusted`] with the accepted head itself, for a caller that signs over it:
    /// both come from one read, so a head accepted meanwhile cannot split them.
    pub async fn trusted_head(
        &self,
        scid: &str,
    ) -> Result<Option<(KelChain, SignedHead)>, CacheError> {
        #[cfg(test)]
        if tests::FAIL_TRUSTED.swap(false, std::sync::atomic::Ordering::SeqCst) {
            return Err(CacheError::Storage("the read was made to fail".into()));
        }
        let Some(head) = self.accepted_head(scid)? else {
            return Ok(None);
        };
        if !verify_head(&head, &self.store_keys) {
            return Ok(None);
        }
        let Some(chain) = self.chain(scid).await? else {
            return Ok(None);
        };
        let held = self
            .store
            .range(KEL_TYPE, &scid.to_string(), head.seq, 1)
            .await
            .map_err(storage)?;
        let matches = held
            .first()
            .is_some_and(|entry| entry.seq == head.seq && entry.hash == head.hash);
        if matches {
            self.publish_trusted(scid, chain.state(), head.seq, None);
        }
        Ok(matches.then_some((chain, head)))
    }

    fn accept_head(&self, head: &SignedHead) -> Result<(), CacheError> {
        let text = serde_json::to_string(head).map_err(storage)?;
        let meta = self.meta.lock().map_err(storage)?;
        let rows = meta
            .execute(
                "INSERT INTO identity_heads (scid, head, accepted_at) VALUES (?1, ?2, ?3)
                 ON CONFLICT(scid) DO UPDATE SET head = ?2, accepted_at = ?3
                 WHERE excluded.head != identity_heads.head",
                params![head.scid, text, now() as i64],
            )
            .map_err(storage)?;
        if rows > 0 {
            self.changed(&head.scid);
        }
        Ok(())
    }

    /// Every fork recorded for `scid`, in seq order.
    pub async fn forks(&self, scid: &str) -> Result<Vec<ForkEvidence>, CacheError> {
        self.store
            .forks(KEL_TYPE, &scid.to_string())
            .await
            .map_err(storage)
    }

    /// Drops this executor's copy of `scid`'s log: its events, its accepted head, its recorded
    /// forks and the log in memory (`identity.resetLog`). The cache never leaves a branch it
    /// holds by itself, so this is the way out of a fork: the next read refreshes from the
    /// configured store and takes the store's branch. The rows sit in the hash-chain tables of
    /// this executor's own database; the shared stores never drop a log.
    pub async fn reset(&self, scid: &str) -> Result<(), CacheError> {
        let mut chains = self.chains.lock().await;
        {
            let mut meta = self.meta.lock().map_err(storage)?;
            let tx = meta.transaction().map_err(storage)?;
            for table in ["chain_entries", "chain_heads", "chain_forks"] {
                tx.execute(
                    &format!("DELETE FROM {table} WHERE type = ?1 AND chain = ?2"),
                    params![KEL_TYPE, scid],
                )
                .map_err(storage)?;
            }
            for table in [
                "identity_heads",
                "identity_fork_signers",
                "identity_key_marks",
            ] {
                tx.execute(
                    &format!("DELETE FROM {table} WHERE scid = ?1"),
                    params![scid],
                )
                .map_err(storage)?;
            }
            tx.commit().map_err(storage)?;
        }
        chains.remove(scid);
        if let Ok(mut state) = self.refresh_state.lock() {
            state.remove(scid);
        }
        if let Ok(mut read_ok) = self.read_ok.lock() {
            read_ok.remove(scid);
        }
        self.note_behind(scid, None);
        self.key_map.forget(scid);
        self.changed(scid);
        Ok(())
    }

    /// Whether a fork of `scid` whose rival `signer` signed is recorded.
    fn signer_has_fork(&self, scid: &str, signer: &str) -> Result<bool, CacheError> {
        let meta = self.meta.lock().map_err(storage)?;
        meta.query_row(
            "SELECT 1 FROM identity_fork_signers WHERE scid = ?1 AND signer = ?2",
            params![scid, signer],
            |_| Ok(()),
        )
        .optional()
        .map(|found| found.is_some())
        .map_err(storage)
    }

    /// Records `fork` (its rival signed by the master `signer`) unless the same fork, or a fork
    /// by the same master, is recorded already; calls the listener for a new one.
    async fn record_fork(
        &self,
        fork: &ForkEvidence,
        theirs_json: &str,
        signer: &str,
    ) -> Result<(), CacheError> {
        let known = self.forks(&fork.chain).await?;
        if self.signer_has_fork(&fork.chain, signer)?
            || known
                .iter()
                .any(|k| k.seq == fork.seq && k.theirs == fork.theirs)
        {
            return Ok(());
        }
        self.store
            .record_fork(KEL_TYPE, fork, theirs_json)
            .await
            .map_err(storage)?;
        self.meta
            .lock()
            .map_err(storage)?
            .execute(
                "INSERT OR IGNORE INTO identity_fork_signers (scid, signer, seq, theirs)
                 VALUES (?1, ?2, ?3, ?4)",
                params![fork.chain, signer, fork.seq as i64, fork.theirs],
            )
            .map_err(storage)?;
        log::warn!(
            "identity: fork in the log of {} at seq {} (ours {}, theirs {}); the cache keeps its history",
            fork.chain,
            fork.seq,
            fork.ours,
            fork.theirs
        );
        if let Some(listener) = &self.on_fork {
            listener(&ad4m_identity_core::did_of(&fork.chain), fork);
        }
        Ok(())
    }

    /// Events with no head that counts: the same checks, no head signature. `events` are of one
    /// log and may come in any order. The resolver takes the configured store's events this way
    /// when its head is not signed under `identity.storeKeys`; a foreign `src`'s events never
    /// reach the cache (the resolver folds them in memory for its one answer).
    pub async fn ingest(&self, scid: &str, events: &[Event]) -> Result<Ingested, CacheError> {
        let mut chains = self.chains.lock().await;
        self.ingest_locked(&mut chains, scid, events).await
    }

    async fn ingest_locked(
        &self,
        chains: &mut HashMap<String, KelChain>,
        scid: &str,
        events: &[Event],
    ) -> Result<Ingested, CacheError> {
        if events.is_empty() {
            return Ok(Ingested::AlreadyHave);
        }
        if let Some(other) = events.iter().find(|e| e.scid != scid && e.seq > 0) {
            return Err(CacheError::Fold(ChainError::WrongChain {
                want: scid.to_string(),
                got: other.scid.clone(),
            }));
        }
        let Some(cached) = self.chain_locked(chains, scid).await? else {
            return self.start_log(chains, scid, events).await;
        };
        let mut next = cached.clone();
        let before = cached.head();
        match ad4m_identity_core::import(&mut next, events).map_err(CacheError::Fold)? {
            ImportOutcome::AlreadyHave => Ok(Ingested::AlreadyHave),
            ImportOutcome::Gap { have, first } => Err(CacheError::Gap {
                have: Some(have),
                first,
            }),
            ImportOutcome::Fork(fork) => {
                // A fork counts only when the competing event is one the log's own rules admit
                // on the held prefix; an unsigned or otherwise invalid body is refused as an
                // event that does not fold, records nothing and alerts nobody. One fork is kept
                // per signing master, as the identity store keeps: a further rival by a master
                // with a recorded fork adds no row and no alert, and is neither read nor folded
                // again (a body no master signed is refused by its proof alone).
                let signers: Vec<String> = signed_rivals(&cached, &fork, events)
                    .into_iter()
                    .map(|(_, signer)| signer)
                    .collect();
                if signers.is_empty() {
                    return Err(unsigned_rival(&fork));
                }
                for signer in &signers {
                    if self.signer_has_fork(scid, signer)? {
                        return Err(CacheError::Fork(fork));
                    }
                }
                let held = self.stored_events(scid, 0).await?;
                let (rival, signer) = holding_rival(scid, &cached, &held, &fork, events)?;
                let theirs = rival.to_canonical_json().unwrap_or_default();
                self.record_fork(&fork, &theirs, &signer).await?;
                Err(CacheError::Fork(fork))
            }
            ImportOutcome::Appended { head, entries } => {
                // Store the copies the import appended, never a pick of our own from the batch:
                // a copy with its proofs stripped hashes the same as the signed one.
                let fresh: Vec<&Event> = entries.iter().collect();
                self.persist(scid, Some(&before), &fresh).await?;
                chains.insert(scid.to_string(), next);
                self.changed(scid);
                Ok(Ingested::Appended(head))
            }
        }
    }

    async fn start_log(
        &self,
        chains: &mut HashMap<String, KelChain>,
        scid: &str,
        events: &[Event],
    ) -> Result<Ingested, CacheError> {
        let (chain, sorted) = fold_log(scid, events)?;
        let head = chain.head();
        let refs: Vec<&Event> = sorted.iter().collect();
        self.persist(scid, None, &refs).await?;
        chains.insert(scid.to_string(), chain);
        self.changed(scid);
        Ok(Ingested::Appended(head))
    }

    async fn persist(
        &self,
        scid: &str,
        expect: Option<&Head>,
        events: &[&Event],
    ) -> Result<(), CacheError> {
        let at = now();
        let entries = events
            .iter()
            .map(|e| StoredEntry::from_entry(*e, at).map_err(storage))
            .collect::<Result<Vec<_>, _>>()?;
        self.store
            .append(KEL_TYPE, &scid.to_string(), expect, &entries)
            .await
            .map_err(storage)?;
        Ok(())
    }

    /// Takes a signed head and the events that reach it from the agent language: the head must
    /// verify under `identity.storeKeys`; the events must continue the cached log up to the
    /// head. Then the head is the log's accepted head.
    ///
    /// A head below the cached one is never taken (a shorter log never truncates a held one).
    /// When the cached event at the head's seq has the head's hash, the store is behind on the
    /// cached branch (restored from a backup, or not caught up): [`CacheError::Behind`], nothing
    /// recorded. When it has another hash, the head alone names a hash, not an event, so it is no
    /// fork: the store's `events` at or below the head's seq go through the same comparison as
    /// [`KelCache::ingest`], which records a fork only for a rival event that holds on the held
    /// prefix ([`holding_rival`]); without one the answer is [`CacheError::Conflict`], nothing
    /// recorded. A head at the cached seq with another hash than the cached event is a
    /// `Conflict` too.
    pub async fn accept(
        &self,
        scid: &str,
        head: &SignedHead,
        events: &[Event],
    ) -> Result<Option<Head>, CacheError> {
        if !verify_head(head, &self.store_keys) {
            return Err(CacheError::BadHeadSignature);
        }
        if head.scid != scid {
            return Err(CacheError::Fold(ChainError::WrongChain {
                want: scid.to_string(),
                got: head.scid.clone(),
            }));
        }
        let mut chains = self.chains.lock().await;
        if let Some(cached) = self.chain_locked(&mut chains, scid).await? {
            let ours = cached.head();
            if head.seq < ours.seq {
                let held = cached.hash_at(head.seq).cloned().unwrap_or_default();
                if held == head.hash {
                    return Err(CacheError::Behind {
                        store: Some(head.seq),
                        ours: ours.seq,
                    });
                }
                let conflict = ForkEvidence {
                    chain: scid.to_string(),
                    seq: head.seq,
                    ours: held,
                    theirs: head.hash.clone(),
                };
                let below: Vec<Event> = events
                    .iter()
                    .filter(|e| e.seq <= head.seq)
                    .cloned()
                    .collect();
                return match self.ingest_locked(&mut chains, scid, &below).await {
                    Err(e @ (CacheError::Fork(_) | CacheError::Storage(_))) => Err(e),
                    _ => Err(CacheError::Conflict(conflict)),
                };
            }
        }
        self.ingest_locked(&mut chains, scid, events).await?;
        let Some(chain) = chains.get(scid) else {
            return Ok(None);
        };
        let ours = chain.head();
        if ours.seq == head.seq && ours.hash != head.hash {
            return Err(CacheError::Conflict(ForkEvidence {
                chain: scid.to_string(),
                seq: ours.seq,
                ours: ours.hash.clone(),
                theirs: head.hash.clone(),
            }));
        }
        if ours.seq == head.seq {
            self.accept_head(head)?;
            // The confirmation with the log, in one step: a re-check the new head starts
            // admits on it, and no check pairs it with the log this head replaces.
            self.publish_trusted(scid, chain.state(), head.seq, Some(now()));
        }
        Ok(Some(ours))
    }

    /// The gate one caller's [`KelCache::refresh`] runs under: the map's entry
    /// for `scid` or a new one, handed back in a guard whose drop removes it
    /// once no other caller holds the handle.
    fn fetch_gate(&self, scid: &str) -> FetchGate<'_> {
        let mut fetching = self
            .fetching
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        let gate = fetching
            .entry(scid.to_string())
            .or_insert_with(|| Arc::new(Gate::default()))
            .clone();
        FetchGate {
            fetching: &self.fetching,
            scid: scid.to_string(),
            gate: Some(gate),
        }
    }

    /// Refreshes `did`'s log from the agent language: reads the pages from the cached head on
    /// (the head's own event included, so a different event there shows as a fork) and accepts
    /// them with [`KelCache::accept`]. One fetch per identity at a time; a caller that waited
    /// on the gate takes the cached log when a fetch that began after it called succeeded
    /// meanwhile (one that began earlier may predate what it asks for, such as an append it
    /// just made). The identity's gate is dropped when no other fetch waits on it, so looking
    /// up many identities keeps no state.
    pub async fn refresh(
        &self,
        backend: &dyn IdentityBackend,
        did: &str,
    ) -> Result<KelChain, CacheError> {
        let scid = scid_from(did).to_string();
        // Numbered before any await: the order attempts started in, not when they ended.
        let attempt = self.attempt_seq.fetch_add(1, Ordering::SeqCst) + 1;
        let one_fetch = self.fetch_gate(&scid);
        let gate = one_fetch.gate.as_ref().unwrap();
        let asked = gate.begun.load(Ordering::SeqCst);
        // The chain and the time the store answered the read that produced it: a fetch and a
        // reuse of it both take that time, never one taken after a wait on the chains lock.
        let result = {
            let _one_fetch = gate.one_fetch.lock().await;
            let reused = if gate.succeeded.load(Ordering::SeqCst) > asked {
                let at = gate.succeeded_at.load(Ordering::SeqCst);
                self.chain(&scid)
                    .await
                    .ok()
                    .flatten()
                    .map(|chain| (chain, at))
            } else {
                None
            };
            match reused {
                Some(found) => Ok(found),
                None => {
                    let number = gate.begun.fetch_add(1, Ordering::SeqCst) + 1;
                    self.fetch(backend, &scid).await.map(|(chain, at)| {
                        gate.succeeded_at.store(at, Ordering::SeqCst);
                        gate.succeeded.store(number, Ordering::SeqCst);
                        (chain, at)
                    })
                }
            }
        };
        let result = match result {
            Ok((chain, at)) => {
                self.note_refreshed(&scid, at);
                self.note_read(&scid, at);
                self.note_behind(&scid, None);
                Ok(chain)
            }
            // A head the store signed below the cache's is no read of the cached head:
            // it does not mark it fresh (no `note_read`), so a session is not admitted
            // on a head the store has not confirmed. The cached log stays the newer one.
            Err(e) => {
                if let CacheError::Behind { store, .. } = &e {
                    self.note_behind(&scid, Some(*store));
                }
                Err(e)
            }
        };
        self.note_outcome(&scid, attempt, result.is_err());
        // `one_fetch`'s drop removes the map's entry once no other caller waits
        // on the gate — the same cleanup a cancelled refresh's drop runs.
        result
    }

    /// Marks `scid`'s log as read from the store (or tried) at `at`: its throttle time. The
    /// entry's outcome stays as it is; an entry without one reads as unknown, so it refetches
    /// ([`KelCache::refresh_check`]). At [`REFRESHED_BOUND`] logs the least recently written
    /// entry goes, throttle and outcome together, so many SCIDs (each failing read notes one)
    /// cannot make every log stale at once.
    pub(crate) fn note_refreshed(&self, scid: &str, at: u64) {
        let touched = self.attempt_seq.fetch_add(1, Ordering::SeqCst) + 1;
        self.with_state(scid, touched, |state| state.at = Some(at));
    }

    /// Runs `change` on `scid`'s entry under the one lock, creating it (and evicting the least
    /// recently written entry at the bound) when absent. `touched` orders the eviction.
    fn with_state(&self, scid: &str, touched: u64, change: impl FnOnce(&mut RefreshState)) {
        let Ok(mut states) = self.refresh_state.lock() else {
            return;
        };
        if states.len() >= REFRESHED_BOUND && !states.contains_key(scid) {
            let oldest = states
                .iter()
                .min_by_key(|(_, state)| state.touched)
                .map(|(scid, _)| scid.clone());
            if let Some(oldest) = oldest {
                states.remove(&oldest);
            }
        }
        let state = states.entry(scid.to_string()).or_default();
        state.touched = state.touched.max(touched);
        change(state);
    }

    /// Marks `scid`'s log as answered by the store at `at`: a refresh that folded. A
    /// head the store signed behind the cache's is no read of the cached head — it
    /// is noted `Behind`, never here. Sessions count these, never a failed attempt.
    pub(crate) fn note_read(&self, scid: &str, at: u64) {
        if let Ok(mut read_ok) = self.read_ok.lock() {
            if read_ok.len() >= REFRESHED_BOUND && !read_ok.contains_key(scid) {
                let oldest = read_ok
                    .iter()
                    .min_by_key(|(_, at)| **at)
                    .map(|(scid, _)| scid.clone());
                if let Some(oldest) = oldest {
                    read_ok.remove(&oldest);
                }
            }
            read_ok.insert(scid.to_string(), at);
        }
    }

    /// Whether the store answered `scid`'s log within `window` seconds before `now` (in this
    /// run of the executor). Session admission uses this, never
    /// [`KelCache::refreshed_within`]: a failed refresh marks an attempt, not a read.
    pub fn read_ok_within(&self, scid: &str, now: u64, window: u64) -> bool {
        self.read_ok_at(scid)
            .is_some_and(|at| now.saturating_sub(at) < window)
    }

    /// When (Unix seconds) the store last answered `scid`'s log in this run of the executor:
    /// the time of the last successful check, which a verdict read from the cache carries.
    pub fn read_ok_at(&self, scid: &str) -> Option<u64> {
        self.read_ok
            .lock()
            .ok()
            .and_then(|read_ok| read_ok.get(scid).copied())
    }

    /// Whether the latest-started refresh of `scid`'s log recorded a failure. Test-only view:
    /// `false` here does NOT mean success (a missing outcome is unknown); the resolver decides
    /// with [`KelCache::refresh_check`].
    #[cfg(test)]
    pub fn last_refresh_failed(&self, scid: &str) -> bool {
        self.refresh_state
            .lock()
            .ok()
            .and_then(|states| states.get(scid).and_then(|state| state.outcome))
            .is_some_and(|(_, failed)| failed)
    }

    /// One coherent read of `scid`'s throttle and outcome under the one lock: whether a link's
    /// read may skip the store. [`RefreshCheck::Fresh`] only when the entry has BOTH a throttle
    /// time within `window` before `now` AND a successful latest outcome;
    /// [`RefreshCheck::FreshFailed`] when throttled after a failed one (no refetch, but the
    /// failure stands). A missing entry, a missing outcome or an old throttle time is unknown:
    /// [`RefreshCheck::Refetch`]. Missing never reads as success.
    pub fn refresh_check(&self, scid: &str, now: u64, window: u64) -> RefreshCheck {
        let Ok(states) = self.refresh_state.lock() else {
            return RefreshCheck::Refetch;
        };
        #[cfg(test)]
        let states = {
            let mut states = states;
            if let Some(hook) = REFRESH_CHECK_HOOK.lock().unwrap().take() {
                hook(&mut states);
            }
            states
        };
        refresh_check_of(states.get(scid), now, window)
    }

    /// Records attempt `attempt`'s outcome for `scid` unless a later-started attempt already
    /// recorded one, in the same entry as the throttle time ([`KelCache::note_refreshed`]).
    fn note_outcome(&self, scid: &str, attempt: u64, failed: bool) {
        let touched = self.attempt_seq.fetch_add(1, Ordering::SeqCst) + 1;
        self.with_state(scid, touched, |state| {
            if state.outcome.is_some_and(|(latest, _)| latest > attempt) {
                return;
            }
            state.outcome = Some((attempt, failed));
        });
    }

    pub fn refreshed_within(&self, scid: &str, now: u64, window: u64) -> bool {
        self.refresh_state
            .lock()
            .ok()
            .and_then(|states| states.get(scid).and_then(|state| state.at))
            .is_some_and(|at| now.saturating_sub(at) < window)
    }

    /// Test fixture: `scid`'s log was read successfully at `at` (throttle, read time and a
    /// successful outcome), as a completed [`KelCache::refresh`] leaves it.
    #[cfg(test)]
    pub(crate) fn note_answered(&self, scid: &str, at: u64) {
        let attempt = self.attempt_seq.fetch_add(1, Ordering::SeqCst) + 1;
        self.note_refreshed(scid, at);
        self.note_read(scid, at);
        self.note_outcome(scid, attempt, false);
    }

    /// Notes the configured store's answer for `scid`: `Some(seq)` behind the cache (the first
    /// time stays `since`), `None` caught up.
    fn note_behind(&self, scid: &str, store: Option<Option<u64>>) {
        let Ok(mut behind) = self.behind.lock() else {
            return;
        };
        match store {
            Some(seq) => {
                behind
                    .entry(scid.to_string())
                    .and_modify(|b| b.seq = seq)
                    .or_insert(StoreBehind { since: now(), seq });
            }
            None => {
                behind.remove(scid);
            }
        }
    }

    /// Whether the configured store answered `scid`'s log behind the cache at the last refresh
    /// (in this run of the executor), and since when; `None` once a refresh succeeds.
    pub fn store_behind(&self, scid: &str) -> Option<StoreBehind> {
        self.behind.lock().ok()?.get(scid).copied()
    }

    /// The store's events of `did` from seq 0 to `seq`, page after page (at most
    /// [`MAX_PAGES`] and [`MAX_STORE_LOG_BYTES`] of events served, copies included; past that the
    /// store is unavailable): the events a head at `seq` names. Fewer when the store's pages end
    /// first.
    async fn store_events_to(
        backend: &dyn IdentityBackend,
        did: &str,
        seq: u64,
        store_keys: &[String],
        cached_seq: Option<u64>,
    ) -> Result<Vec<Event>, CacheError> {
        let mut events: Vec<Event> = Vec::new();
        let mut from = 0;
        let mut budget = MAX_STORE_LOG_BYTES;
        for _ in 0..MAX_PAGES {
            let Some(page) = backend.log(did, from).await? else {
                return Err(CacheError::NotFound);
            };
            let bytes = serde_json::to_vec(&page.events).map_or(usize::MAX, |b| b.len());
            budget = budget.checked_sub(bytes).ok_or_else(|| {
                CacheError::Unavailable(format!(
                    "the store's log of {did} up to seq {seq} passes {MAX_STORE_LOG_BYTES} bytes"
                ))
            })?;
            let page = Self::page_events(&page, store_keys, cached_seq)?;
            let Some(last) = page.iter().map(|e| e.seq).max() else {
                break;
            };
            events.extend(page.into_iter().filter(|e| e.seq >= from && e.seq <= seq));
            if last >= seq || last < from {
                break;
            }
            from = last + 1;
        }
        Ok(events)
    }

    /// The pages of [`KelCache::refresh`], under the identity's gate. Answers the chain and
    /// the time the store answered the page whose head it accepted: taken before the waits on
    /// the chains lock that follow, so a wait there cannot make the read look newer.
    async fn fetch(
        &self,
        backend: &dyn IdentityBackend,
        scid: &str,
    ) -> Result<(KelChain, u64), CacheError> {
        let did = ad4m_identity_core::did_of(scid);
        for _ in 0..MAX_PAGES {
            let cached = self.chain(scid).await?;
            let from = cached.as_ref().map_or(0, |c| c.head().seq);
            let page = backend.log(&did, from).await?;
            let mut answered = now();
            #[cfg(test)]
            if let Some((id, at, notify)) = ANSWERED_AT.lock().unwrap().as_ref() {
                if id == scid {
                    at.store(answered, Ordering::SeqCst);
                    notify.notify_one();
                }
            }
            let Some(page) = page else {
                return match cached {
                    // The store answers no log of one it signed a head of: it is behind (a
                    // store restored from a backup older than the log). No event names a rival,
                    // so it is no fork. A log only another host served is no evidence about the
                    // store at all, nor is a head no key of `identity.storeKeys` verifies now
                    // (a former store's).
                    Some(chain)
                        if self
                            .accepted_head(scid)?
                            .is_some_and(|head| verify_head(&head, &self.store_keys)) =>
                    {
                        Err(CacheError::Behind {
                            store: None,
                            ours: chain.head().seq,
                        })
                    }
                    _ => Err(CacheError::NotFound),
                };
            };
            let cached_seq = cached.as_ref().map(|c| c.head().seq);
            let events = Self::page_events(&page, &self.store_keys, cached_seq)?;
            let reached = match self.accept(scid, &page.head, &events).await {
                // The head disagrees with the cached log below this page: read the store's log
                // from seq 0 up to the head's seq once, so a rival event of its that holds is
                // recorded as a fork wherever it sits.
                Err(CacheError::Conflict(_)) if page.head.seq < from => {
                    let events = Self::store_events_to(
                        backend,
                        &did,
                        page.head.seq,
                        &self.store_keys,
                        cached_seq,
                    )
                    .await?;
                    answered = now();
                    self.accept(scid, &page.head, &events).await?
                }
                other => other?,
            };
            match reached {
                Some(head) if head.seq >= page.head.seq => {
                    let chain = self.chain(scid).await?.ok_or(CacheError::NotFound)?;
                    return Ok((chain, answered));
                }
                // A page holds at most PAGE events: read on from where it ended.
                Some(head) if head.seq > from || cached.is_none() => continue,
                _ => {
                    return Err(CacheError::Unavailable(format!(
                        "the store's page from seq {from} does not reach its head {} (page of at most {PAGE})",
                        page.head.seq
                    )))
                }
            }
        }
        Err(CacheError::Unavailable(format!(
            "the store's log of {did} runs past {MAX_PAGES} pages"
        )))
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::identity::head::test_store_key::TestStoreKey;
    use ad4m_identity_core::build::{cosign, incept_human, revoke, Signer};
    use ad4m_identity_core::{DeviceKey, KeyLife};
    use ad4m_ldk::identity::{
        AgentRecord, AppendRequest, Claim, ClaimReceipt, DeviceRequest, InboxAddress, InboxAuth,
        InboxMessage, InboxStored, InboxWrite, KeyIndexEntry, LogPage, OfferListing, OfferOpened,
        OfferProgress, PostedRequest, RecordReceipt, RecordStored, RequestPosted, SealedRecord,
        SignedOffer, SignedRequest, StoredRecord,
    };
    use async_trait::async_trait;
    use ed25519_dalek::SigningKey;
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
    use tokio::sync::Notify;

    thread_local! {
        /// How many times [`fold_log`] ran on this thread: a test bounds the folds of one call.
        pub(crate) static FOLDS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
        /// How many rivals stepped on a copy of a prefix's fold ([`rival_steps`]) on this
        /// thread: one copy of the fold each.
        pub(crate) static STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    }

    fn folds() -> usize {
        FOLDS.with(|folds| folds.get())
    }

    fn steps() -> usize {
        STEPS.with(|steps| steps.get())
    }

    /// A cache in memory, trusting heads signed by `store_keys`.
    pub(crate) fn in_memory(store_keys: Vec<String>) -> KelCache {
        // One in-memory database for both connections, as `open` shares one file.
        let name = format!(
            "file:kel-cache-{}?mode=memory&cache=shared",
            uuid::Uuid::new_v4().simple()
        );
        let flags = rusqlite::OpenFlags::SQLITE_OPEN_READ_WRITE
            | rusqlite::OpenFlags::SQLITE_OPEN_CREATE
            | rusqlite::OpenFlags::SQLITE_OPEN_URI;
        let store =
            SqliteChainStore::from_connection(Connection::open_with_flags(&name, flags).unwrap())
                .unwrap();
        let meta = Connection::open_with_flags(&name, flags).unwrap();
        KelCache::with(store, meta, store_keys, Arc::new(KeyMap::new())).unwrap()
    }

    /// A cache on the database file at `path`, as [`KelCache::open`] but with a key map of its
    /// own: a new one is what a restart of the executor sees.
    pub(crate) fn on_file(path: &Path, store_keys: Vec<String>) -> KelCache {
        let store = SqliteChainStore::open(path).unwrap();
        let meta = Connection::open(path).unwrap();
        meta.busy_timeout(Duration::from_secs(5)).unwrap();
        KelCache::with(store, meta, store_keys, Arc::new(KeyMap::new())).unwrap()
    }

    /// `trusted` answers only while the cached event at the accepted head's seq has the head's
    /// hash: a store-signed head over another event at that seq trusts nothing.
    #[tokio::test]
    async fn a_head_whose_hash_is_not_the_cached_events_trusts_nothing() {
        let log = TestLog::new(94);
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        let scid = log.scid();
        assert_eq!(
            cache.trusted(&scid).await.unwrap().map(|(_, seq)| seq),
            Some(0)
        );

        let other = TestLog::new(95).chain().head().hash.clone();
        assert_ne!(other, log.chain().head().hash);
        let signed = store_key().sign_head(&scid, 0, &other, 2);
        cache.accept_head(&signed).unwrap();
        assert!(cache.trusted(&scid).await.unwrap().is_none());
    }

    /// At the bound the oldest refresh time goes and every other log stays fresh: many SCIDs
    /// (failing reads note one each) never make every log stale at once.
    #[test]
    fn past_the_bound_only_the_oldest_refresh_time_goes() {
        let cache = trusting();
        let now = 1_000_000;
        cache.note_refreshed("oldest", now - 50);
        for i in 0..REFRESHED_BOUND - 2 {
            cache.note_refreshed(&format!("junk{i}"), now - 10);
        }
        cache.note_refreshed("real", now);
        cache.note_refreshed("another", now);
        assert!(
            !cache.refreshed_within("oldest", now, 60),
            "the oldest went"
        );
        assert!(
            cache.refreshed_within("real", now, 60),
            "the others stay fresh"
        );
        assert!(cache.refreshed_within("junk0", now, 60));
        assert!(cache.refreshed_within("another", now, 60));
        assert_eq!(cache.refresh_state.lock().unwrap().len(), REFRESHED_BOUND);
    }

    /// At the bound, L's one entry goes as a whole: throttle and outcome together. Every
    /// other entry is written later with a distinct, newer timestamp, and only outcomes are
    /// churned for them (as direct refresh failures do), so L is the least recently written
    /// entry by construction and no tie can pick it by accident. L's throttle time is also the
    /// newest, so a timestamp-ordered throttle map would have kept it: only the coupling drops
    /// it. Afterwards L refetches.
    #[test]
    fn an_evicted_entry_takes_throttle_and_outcome_together() {
        let cache = trusting();
        let now = 1_000_000;
        cache.note_outcome("L", 1, true);
        cache.note_refreshed("L", now + 10);
        assert_eq!(
            cache.refresh_check("L", now + 10, 60),
            RefreshCheck::FreshFailed
        );
        for i in 0..REFRESHED_BOUND as u64 - 1 {
            let scid = format!("other{i}");
            cache.note_outcome(&scid, 2 + i, false);
            assert_eq!(
                cache.refresh_check("L", now + 10, 60),
                RefreshCheck::FreshFailed
            );
        }
        // The map is full; one more new log evicts the least recently written: L.
        cache.note_outcome("newcomer", 1_000_000, true);
        let states = cache.refresh_state.lock().unwrap();
        assert_eq!(states.len(), REFRESHED_BOUND);
        assert!(!states.contains_key("L"), "L's whole entry went");
        assert!(states.contains_key("other0"));
        drop(states);
        assert!(!cache.refreshed_within("L", now + 10, 60));
        assert_eq!(
            cache.refresh_check("L", now + 10, 60),
            RefreshCheck::Refetch
        );
    }

    /// Only an entry with BOTH a recent throttle time AND a successful latest outcome skips
    /// the store. A throttle without an outcome is unknown, never success.
    #[test]
    fn a_missing_outcome_is_unknown_and_refetches() {
        let cache = trusting();
        let now = 1_000_000;
        assert_eq!(cache.refresh_check("L", now, 60), RefreshCheck::Refetch);
        cache.note_refreshed("L", now);
        assert_eq!(
            cache.refresh_check("L", now, 60),
            RefreshCheck::Refetch,
            "a throttle without an outcome is unknown"
        );
        cache.note_outcome("L", 1, false);
        assert_eq!(cache.refresh_check("L", now, 60), RefreshCheck::Fresh);
        assert_eq!(
            cache.refresh_check("L", now + 60, 60),
            RefreshCheck::Refetch
        );
        cache.note_outcome("M", 2, false);
        assert_eq!(
            cache.refresh_check("M", now, 60),
            RefreshCheck::Refetch,
            "an outcome without a throttle time is not fresh"
        );
    }

    /// Interleaving (a): a reader would see L "fresh", then a concurrent eviction removes L's
    /// outcome, then the reader decides. The hook places that eviction exactly between the
    /// read's lock and the decision: the result is a refetch, never "fresh, not failed".
    #[test]
    fn an_eviction_between_read_and_decision_refetches() {
        let cache = trusting();
        let now = 1_000_000;
        cache.note_answered("L", now);
        assert_eq!(cache.refresh_check("L", now, 60), RefreshCheck::Fresh);
        *REFRESH_CHECK_HOOK.lock().unwrap() = Some(Box::new(|states| {
            states.remove("L");
        }));
        assert_eq!(cache.refresh_check("L", now, 60), RefreshCheck::Refetch);
        // Even an eviction that left the throttle half behind (the old two-map shape) refetches.
        cache.note_answered("L", now);
        *REFRESH_CHECK_HOOK.lock().unwrap() = Some(Box::new(|states| {
            states.get_mut("L").unwrap().outcome = None;
        }));
        assert_eq!(cache.refresh_check("L", now, 60), RefreshCheck::Refetch);
    }

    /// Interleaving (b): a refresh of L fails and records its outcome; another thread's
    /// write evicts L's entry before the failed caller writes its throttle time. The throttle
    /// write then makes an entry without an outcome, so the next access refetches instead of
    /// reading "fresh, not failed".
    #[tokio::test]
    async fn a_failure_evicted_before_the_throttle_write_refetches() {
        let log = TestLog::new(2);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let cache = in_memory(vec![store.key.multikey()]);
        let scid = scid_from(&log.scid()).to_string();
        let now = 1_000_000;
        store.store_down.store(true, Ordering::SeqCst);
        assert!(cache.refresh(store.as_ref(), &log.scid()).await.is_err());
        assert!(cache.last_refresh_failed(&scid));
        // Concurrent writes fill the bound and evict L, the least recently written.
        for i in 0..REFRESHED_BOUND as u64 {
            cache.note_outcome(&format!("other{i}"), 1_000 + i, true);
        }
        assert!(!cache.refresh_state.lock().unwrap().contains_key(&scid));
        // The failed caller's post-error throttle write lands now.
        cache.note_refreshed(&scid, now);
        assert_eq!(
            cache.refresh_check(&scid, now + 1, 60),
            RefreshCheck::Refetch
        );
        // The refetch runs; once the store answers, L is fresh and not failed.
        store.store_down.store(false, Ordering::SeqCst);
        cache.refresh(store.as_ref(), &log.scid()).await.unwrap();
        assert_eq!(cache.refresh_check(&scid, now + 1, 60), RefreshCheck::Fresh);
    }

    /// An expired "no log" answer is no answer — `lookup` already reads the
    /// entry as Unknown once `NO_LOG_TTL` passes — so it must not keep a key
    /// out of `pending`: the key was asked about and has no fresh answer. An
    /// unanchored link by it is `cantCheck`, never `valid` with no person.
    #[test]
    fn an_expired_no_log_answer_does_not_block_a_pending_note() {
        use crate::agent::signatures::TestSigner;
        use crate::identity::resolver::check_signed_with;
        use crate::identity::verdict::LinkVerdict;
        use crate::types::Link;

        let signer = TestSigner::generate();
        let key = signer.multikey();
        let map = KeyMap::new();
        map.inner.lock().unwrap().no_log.insert(
            key.clone(),
            Instant::now() - NO_LOG_TTL - Duration::from_secs(1),
        );
        map.note_pending(&key);
        assert!(map.is_pending(&key), "an expired no_log entry is absent");

        // And the link check agrees: a `valid`-with-no-person the unanchored
        // link would otherwise earn becomes `cantCheck` while the key waits.
        let expr = signer.sign(Link {
            source: "ad4m://s".into(),
            predicate: Some("ad4m://p".into()),
            target: "ad4m://t".into(),
        });
        assert_eq!(
            check_signed_with(&expr, &map, None, 1_000).verdict,
            LinkVerdict::CantCheck
        );
    }

    /// The bound on pending marks never drops one a batch just made. At capacity a key noted
    /// before keeps its mark; one noted past the bound is pending too, as is any key with no
    /// fresh answer while the set stays full; a key with a fresh "no log" is not. A full set
    /// first makes room by dropping marks older than `PENDING_TTL`.
    #[test]
    fn a_full_set_of_pending_marks_drops_no_fresh_mark() {
        let map = KeyMap::new();
        map.note_pending("z6MkFirst");
        for i in 1..KEY_MAP_BOUND {
            map.note_pending(&format!("z6MkFill{i}"));
        }
        assert_eq!(map.inner.lock().unwrap().pending.len(), KEY_MAP_BOUND);
        map.note_pending("z6MkPast");
        assert!(map.is_pending("z6MkFirst"), "noted before the set filled");
        assert!(map.is_pending("z6MkPast"), "noted once it was full");
        assert!(
            map.is_pending("z6MkNeverNoted"),
            "no fresh answer while full"
        );
        map.note_no_log("z6MkAnswered");
        assert!(!map.is_pending("z6MkAnswered"), "a fresh no-log answer");
        assert_eq!(map.inner.lock().unwrap().pending.len(), KEY_MAP_BOUND);

        // Marks older than the TTL make room; the fresh ones stay.
        let map = KeyMap::new();
        {
            let mut inner = map.inner.lock().unwrap();
            let old = Instant::now() - PENDING_TTL - Duration::from_secs(1);
            for i in 0..KEY_MAP_BOUND - 1 {
                inner.pending.insert(format!("z6MkOld{i}"), old);
            }
        }
        map.note_pending("z6MkFresh");
        map.note_pending("z6MkNext");
        assert!(map.is_pending("z6MkFresh") && map.is_pending("z6MkNext"));
        assert!(!map.is_pending("z6MkOld0"), "a stale mark went");
        assert_eq!(map.inner.lock().unwrap().pending.len(), 2);
    }

    /// A batch's hold keeps its keys pending whatever the marks do: a key noted once the set
    /// was full holds no mark, and when the full window lapses before the batch judges, the
    /// hold still answers pending. Two batches holding a key keep it until both drop; a hold of
    /// a key with an answer changes nothing.
    #[test]
    fn a_batch_hold_keeps_its_keys_pending_past_the_full_window() {
        let map = Arc::new(KeyMap::new());
        {
            let mut inner = map.inner.lock().unwrap();
            for i in 0..KEY_MAP_BOUND {
                inner.pending.insert(format!("z6MkFill{i}"), Instant::now());
            }
        }
        let first = map.hold(["z6MkOverflow".to_string(), "z6MkOverflow".to_string()]);
        let second = map.hold(["z6MkOverflow".to_string()]);
        map.note_pending("z6MkOverflow");
        assert!(!map.has_pending_mark("z6MkOverflow"), "the set was full");
        // The full window lapses before the batch judges.
        map.inner.lock().unwrap().pending_full_until =
            Some(Instant::now() - Duration::from_secs(1));
        assert!(
            !map.is_pending("z6MkNeverHeld"),
            "no hold, no mark, no full set"
        );
        assert!(map.is_pending("z6MkOverflow"), "held by both batches");
        drop(first);
        assert!(map.is_pending("z6MkOverflow"), "still held by the second");
        drop(second);
        assert!(!map.is_pending("z6MkOverflow"), "both batches are done");
        assert!(map.inner.lock().unwrap().held.is_empty());

        map.note_no_log("z6MkAnswered");
        let _hold = map.hold(["z6MkAnswered".to_string()]);
        assert!(matches!(map.lookup("z6MkAnswered"), KeyLookup::NoLog));
    }

    /// A held key's "no log" answer stays past the bound, as a held key's log does: an
    /// import asks about many unknown signers before it reads their answers.
    #[test]
    fn a_held_keys_no_log_answer_stays_past_the_bound() {
        let map = Arc::new(KeyMap::new());
        let _hold = map.hold(["z6MkA".to_string(), "z6MkB".to_string()]);
        for i in 0..KEY_MAP_BOUND {
            map.note_no_log(&format!("z6MkFill{i}"));
        }
        map.note_no_log("z6MkA");
        map.note_no_log("z6MkB");
        assert!(matches!(map.lookup("z6MkA"), KeyLookup::NoLog));
        assert!(matches!(map.lookup("z6MkB"), KeyLookup::NoLog));

        // A full map of fresh answers still drops the unheld ones.
        for i in 0..KEY_MAP_BOUND {
            map.note_no_log(&format!("z6MkMore{i}"));
        }
        assert!(matches!(map.lookup("z6MkA"), KeyLookup::NoLog));
        assert!(matches!(map.lookup("z6MkB"), KeyLookup::NoLog));
        assert!(matches!(map.lookup("z6MkFill0"), KeyLookup::Unknown));
        assert!(map.inner.lock().unwrap().no_log.len() <= KEY_MAP_BOUND + 2);
    }

    /// The store key [`FakeStore`] signs its heads with.
    pub(crate) fn store_key() -> TestStoreKey {
        TestStoreKey::new(9)
    }

    /// A cache in memory trusting [`store_key`] (and so [`FakeStore`]'s heads).
    pub(crate) fn trusting() -> KelCache {
        in_memory(vec![store_key().multikey()])
    }

    /// Test seam: the next `trusted` fails as a cache whose storage cannot be read.
    pub(crate) static FAIL_TRUSTED: AtomicBool = AtomicBool::new(false);

    /// Test seam: the head accepted right after the next `accepted_head` read, as a refresh
    /// that runs between two reads would.
    pub(crate) static ADVANCE_AFTER_HEAD_READ: StdMutex<Option<SignedHead>> = StdMutex::new(None);

    /// Takes `events` (a log from seq 0) into `cache` as the configured store would answer
    /// them: with a head signed by [`store_key`] at their last event, so that event is the log's
    /// trusted seq. The events may continue what the cache holds.
    pub(crate) async fn accept_signed(cache: &KelCache, events: &[Event]) {
        let chain = ad4m_identity_core::fold(events).unwrap();
        let head = chain.head();
        let signed = store_key().sign_head(chain.id(), head.seq, &head.hash, 1);
        cache.accept(chain.id(), &signed, events).await.unwrap();
    }

    /// A person's log built with the core's builders: master m0 and one device d1.
    pub(crate) struct TestLog {
        pub master: SigningKey,
        pub device: SigningKey,
        /// The key the log's `next` commits to: [`TestLog::rotate_master`] reveals it.
        pub next_master: SigningKey,
        pub events: Vec<Event>,
    }

    impl TestLog {
        pub fn new(seed: u8) -> Self {
            let device = SigningKey::from_bytes(&[seed.wrapping_add(100); 32]);
            Self::with_device(seed, device)
        }

        /// [`TestLog::new`] with `d1`'s key given: a test identity that lists a key the test
        /// did not mint here (this executor's own device key).
        pub(crate) fn with_device(seed: u8, device: SigningKey) -> Self {
            let master = SigningKey::from_bytes(&[seed; 32]);
            let next_master = SigningKey::from_bytes(&[seed.wrapping_add(200); 32]);
            let next = ad4m_identity_core::commitment(&next_master.key(), &Self::salt());
            let enc = crate::identity::device::enc_key_of(&device.key()).unwrap();
            let mut incept = incept_human(
                &master,
                next,
                vec![DeviceKey {
                    id: "d1".into(),
                    sign: device.key(),
                    enc,
                    life: KeyLife::Standing,
                }],
            )
            .unwrap();
            cosign(&mut incept, "d1", &device).unwrap();
            TestLog {
                master,
                device,
                next_master,
                events: vec![incept],
            }
        }

        pub fn scid(&self) -> String {
            self.events[0].scid.clone()
        }

        pub fn chain(&self) -> KelChain {
            ad4m_identity_core::fold(&self.events).unwrap()
        }

        /// Appends a `revoke` of d1 signed by m0.
        pub fn revoke_d1(&mut self) {
            self.revoke_d1_since(None);
        }

        /// The salt of the log's `next` commitments: base58 of 16 bytes, as a `rotate` reveals it.
        fn salt() -> String {
            bs58::encode([7u8; ad4m_identity_core::SALT_LEN]).into_string()
        }

        /// Appends the `rotate` that reveals [`TestLog::next_master`] (m1), which ends m0, and
        /// makes it the log's `master`. Its own `next` is a key nobody holds.
        pub fn rotate_master(&mut self) {
            let after = ad4m_identity_core::commitment(
                &SigningKey::from_bytes(&[250; 32]).key(),
                &Self::salt(),
            );
            let event = ad4m_identity_core::build::rotate(
                &self.chain(),
                &self.next_master,
                &Self::salt(),
                Some(after),
                &[],
            )
            .unwrap();
            self.events.push(event);
        }

        /// [`TestLog::revoke_d1`] with the `since` (ms) of the revoke.
        pub fn revoke_d1_since(&mut self, since: Option<u64>) {
            let event = revoke(&self.chain(), &self.master, &["d1".to_string()], since).unwrap();
            self.events.push(event);
        }
    }

    /// Two messages and a deleted one never share an id.
    #[tokio::test]
    async fn the_fake_store_gives_each_message_its_own_id() {
        let world = crate::identity::record::tests::Bound::new(74).await;
        let position = world.service.bound_position(&world.agent).await.unwrap();
        let signed = position.request("PUT", "/v1/inbox/a", b"").unwrap();
        let request: SignedRequest = crate::identity::types::convert(&signed).unwrap();
        let store = FakeStore::new(vec![]);
        let address = InboxAddress::Pre { pre: "a".into() };
        let write = InboxWrite {
            sealed: "s".into(),
            bind: None,
            ttl: None,
        };
        let first = store
            .inbox_put(&address, &write, &request)
            .await
            .unwrap()
            .id;
        store.inbox_put(&address, &write, &request).await.unwrap();
        store.inbox.lock().unwrap().retain(|(_, m)| m.id != first);
        store.inbox_put(&address, &write, &request).await.unwrap();
        let held = store.inbox.lock().unwrap();
        assert_ne!(held[0].1.id, held[1].1.id);
    }

    /// A store that serves one log through the backend interface and signs its heads.
    pub(crate) struct FakeStore {
        pub key: TestStoreKey,
        pub events: StdMutex<Vec<Event>>,
        /// Further logs it holds besides `events` (each a log from seq 0): `log` serves the
        /// one whose DID is asked for, `key_owner` the one listing the key.
        pub more_logs: StdMutex<Vec<Vec<Event>>>,
        pub log_calls: AtomicUsize,
        /// The key index's answer for every key, when set: a did:scid that need not list it.
        pub key_owner_override: StdMutex<Option<String>>,
        /// When set, the first `log` call notifies `.0`, then waits for `.1`.
        pub pause_store: StdMutex<Option<(Arc<Notify>, Arc<Notify>)>>,
        /// A `log` call for one of these DIDs notifies the paired `Notify` once and never
        /// answers: a store that stalls for that log only.
        pub stall_for: StdMutex<HashMap<String, Arc<Notify>>>,
        /// A `log` call fails as unavailable.
        pub store_down: AtomicBool,
        /// A `key_owner` call fails as unavailable.
        pub key_index_down: AtomicBool,
        /// A `key_owner` call for one of these multikeys fails as unavailable.
        pub key_index_down_for: StdMutex<HashSet<String>>,
        /// A `key_owner` call fails as an agent language without the key index does.
        pub key_index_not_served: AtomicBool,
        pub key_owner_calls: AtomicUsize,
        /// The agent records written, with their signed requests.
        pub puts: StdMutex<Vec<(AgentRecord, Option<SignedRequest>)>>,
        /// A `put_agent` call fails as unavailable.
        pub put_down: AtomicBool,
        /// A `claim_offer` call is recorded, then fails as unavailable.
        pub claim_down: AtomicBool,
        /// A `claim_offer` call for one of these offer ids is recorded, then fails as unavailable.
        pub claim_down_for: StdMutex<HashSet<String>>,
        /// The inbox messages it holds, with their address.
        pub inbox: StdMutex<Vec<(InboxAddress, InboxMessage)>>,
        /// The id the next inbox write gets: never one given before.
        next_inbox_id: AtomicUsize,
        /// The ids of the inbox messages acknowledged, in order.
        pub acks: StdMutex<Vec<String>>,
        /// Each inbox read's and acknowledgement's authentication.
        pub inbox_auths: StdMutex<Vec<InboxAuth>>,
        /// The most messages an inbox read answers, when set (the store's page size).
        pub inbox_page_limit: StdMutex<Option<usize>>,
        /// The `after` of each inbox read, in order.
        pub inbox_afters: StdMutex<Vec<u64>>,
        /// The claims made, with their offer id.
        pub claims: StdMutex<Vec<(String, Claim)>>,
        /// The state an offer reads as, by offer id, instead of `claimed`.
        pub offer_states: StdMutex<HashMap<String, String>>,
        /// The private record it holds, with the receipt it signed for it.
        pub record: StdMutex<Option<StoredRecord>>,
        /// The signed requests of the record and request-box calls, by call name.
        pub requests: StdMutex<Vec<(&'static str, SignedRequest)>>,
        /// The most events a page holds, when set (the head stays the log's).
        pub page_limit: StdMutex<Option<usize>>,
        /// How many times a page serves each of its events (1: once), as a store that pads its
        /// answers with copies.
        pub repeat: AtomicUsize,
        /// A raw event the last page ends with: one the format-1 reader cannot fold (a later
        /// format), under the head of the events before it.
        pub raw_tail: StdMutex<Option<serde_json::Value>>,
    }

    impl FakeStore {
        pub fn new(events: Vec<Event>) -> Self {
            FakeStore {
                key: store_key(),
                events: StdMutex::new(events),
                more_logs: StdMutex::new(vec![]),
                log_calls: AtomicUsize::new(0),
                key_owner_override: StdMutex::new(None),
                pause_store: StdMutex::new(None),
                stall_for: StdMutex::new(HashMap::new()),
                store_down: AtomicBool::new(false),
                key_index_down: AtomicBool::new(false),
                key_index_down_for: StdMutex::new(HashSet::new()),
                key_index_not_served: AtomicBool::new(false),
                key_owner_calls: AtomicUsize::new(0),
                puts: StdMutex::new(vec![]),
                put_down: AtomicBool::new(false),
                claim_down: AtomicBool::new(false),
                claim_down_for: StdMutex::new(HashSet::new()),
                inbox: StdMutex::new(vec![]),
                next_inbox_id: AtomicUsize::new(0),
                acks: StdMutex::new(vec![]),
                inbox_auths: StdMutex::new(vec![]),
                inbox_page_limit: StdMutex::new(None),
                inbox_afters: StdMutex::new(vec![]),
                claims: StdMutex::new(vec![]),
                offer_states: StdMutex::new(HashMap::new()),
                record: StdMutex::new(None),
                requests: StdMutex::new(vec![]),
                page_limit: StdMutex::new(None),
                repeat: AtomicUsize::new(1),
                raw_tail: StdMutex::new(None),
            }
        }

        /// Holds `sealed` at `address` as the store would keep it.
        pub fn deliver(&self, address: InboxAddress, id: &str, sealed: String) {
            let writer = match &address {
                InboxAddress::Pre { .. } => ad4m_ldk::identity::InboxWriter::Offer {
                    scid: "Qm".into(),
                    offer_id: "o".into(),
                },
                InboxAddress::Joined { scid, .. } => ad4m_ldk::identity::InboxWriter::Master {
                    scid: scid.clone(),
                    key_id: "m0".into(),
                },
            };
            let mut inbox = self.inbox.lock().unwrap();
            // Above every message it holds, as the store's seq.
            let seq = inbox.iter().map(|(_, m)| m.seq).max().unwrap_or(0) + 1;
            inbox.push((
                address,
                InboxMessage {
                    seq,
                    id: id.into(),
                    sealed,
                    writer,
                    stored_at: 1,
                    expires: u64::MAX / 2,
                },
            ));
        }

        /// A pre-join read names the store it is for; one that names another is refused, as
        /// the identity store refuses it.
        fn check_pre_store(&self, auth: &InboxAuth) -> Result<(), IdentityError> {
            match auth {
                InboxAuth::Pre(pre) if pre.store != format!("did:key:{}", self.key.multikey()) => {
                    Err(IdentityError::Forbidden(
                        ad4m_ldk::identity::ForbiddenReason::Store,
                    ))
                }
                _ => Ok(()),
            }
        }

        /// The page from seq `from` with a signed head; `None` while it holds no log. Also
        /// what the resolver's HTTP test hosts serve.
        pub fn page(&self, from: u64) -> Option<LogPage> {
            let events = self.events.lock().unwrap().clone();
            self.page_of(events, from)
        }

        /// The log of `did` among `more_logs`, else the main one.
        fn events_of_did(&self, did: &str) -> Vec<Event> {
            self.more_logs
                .lock()
                .unwrap()
                .iter()
                .find(|log| ad4m_identity_core::did_of(&log[0].scid) == did || log[0].scid == did)
                .cloned()
                .unwrap_or_else(|| self.events.lock().unwrap().clone())
        }

        /// The log among `more_logs` that lists `multikey`, else the main one.
        fn events_listing(&self, multikey: &str) -> Vec<Event> {
            self.more_logs
                .lock()
                .unwrap()
                .iter()
                .find(|log| {
                    ad4m_identity_core::fold(log)
                        .unwrap()
                        .state()
                        .keys
                        .values()
                        .any(|r| r.sign == multikey)
                })
                .cloned()
                .unwrap_or_else(|| self.events.lock().unwrap().clone())
        }

        fn page_of(&self, events: Vec<Event>, from: u64) -> Option<LogPage> {
            if events.is_empty() {
                return None;
            }
            let chain = ad4m_identity_core::fold(&events).unwrap();
            let head = chain.head();
            let limit = self.page_limit.lock().unwrap().unwrap_or(usize::MAX);
            let last_page = events.iter().filter(|e| e.seq >= from).count() <= limit;
            let mut page: Vec<serde_json::Value> = events
                .iter()
                .filter(|e| e.seq >= from)
                .take(limit)
                .flat_map(|e| {
                    std::iter::repeat_n(
                        serde_json::to_value(e).unwrap(),
                        self.repeat.load(Ordering::SeqCst),
                    )
                })
                .collect();
            if let Some(tail) = self.raw_tail.lock().unwrap().clone() {
                if last_page && tail["seq"].as_u64().is_some_and(|s| s >= from) {
                    page.push(tail);
                }
            }
            Some(LogPage {
                appended_at: vec![0; page.len()],
                events: page,
                head: self.key.sign_head(chain.id(), head.seq, &head.hash, 1),
                note: None,
                vouched: false,
            })
        }
    }

    #[async_trait]
    impl IdentityBackend for FakeStore {
        async fn log(&self, _did: &str, from: u64) -> Result<Option<LogPage>, IdentityError> {
            self.log_calls.fetch_add(1, Ordering::SeqCst);
            let stalled = self.stall_for.lock().unwrap().get(_did).cloned();
            if let Some(entered) = stalled {
                entered.notify_one();
                std::future::pending::<()>().await;
            }
            let pause = self.pause_store.lock().unwrap().take();
            if let Some((entered, release)) = pause {
                entered.notify_one();
                release.notified().await;
            }
            if self.store_down.load(Ordering::SeqCst) {
                return Err(IdentityError::Unavailable("down".into()));
            }
            Ok(self.page_of(self.events_of_did(_did), from))
        }
        /// The index of the one log it holds (every device key, revoked ones too), unless
        /// `key_owner_override` names another identity.
        async fn key_owner(
            &self,
            multikey: &str,
            _wait_s: u8,
        ) -> Result<Option<KeyIndexEntry>, IdentityError> {
            self.key_owner_calls.fetch_add(1, Ordering::SeqCst);
            if self.key_index_not_served.load(Ordering::SeqCst) {
                return Err(IdentityError::NotServed("identity.keyOwner".into()));
            }
            if self.key_index_down.load(Ordering::SeqCst)
                || self.key_index_down_for.lock().unwrap().contains(multikey)
            {
                return Err(IdentityError::Unavailable("down".into()));
            }
            let events = self.events_listing(multikey);
            if events.is_empty() {
                return Ok(None);
            }
            let chain = ad4m_identity_core::fold(&events).unwrap();
            let head = chain.head();
            let signed = self.key.sign_head(chain.id(), head.seq, &head.hash, 1);
            let overridden = self.key_owner_override.lock().unwrap().clone();
            let record = chain
                .state()
                .keys
                .values()
                .find(|r| r.sign == multikey)
                .cloned();
            Ok(match (overridden, record) {
                (Some(did), _) => Some(KeyIndexEntry {
                    did,
                    key_id: "d1".into(),
                    added: 0,
                    revoked: None,
                    unlinked: None,
                    bot: false,
                    head: signed,
                }),
                (None, Some(record)) => Some(KeyIndexEntry {
                    did: chain.state().did.clone(),
                    key_id: record.id,
                    added: record.added,
                    revoked: record.revoked,
                    unlinked: record.unlinked,
                    bot: record.bot,
                    head: signed,
                }),
                (None, None) => None,
            })
        }
        async fn append(&self, _: &str, _: &AppendRequest) -> Result<SignedHead, IdentityError> {
            unimplemented_call("append")
        }
        async fn put_agent(
            &self,
            record: &AgentRecord,
            req: Option<&SignedRequest>,
        ) -> Result<(), IdentityError> {
            if self.put_down.load(Ordering::SeqCst) {
                return Err(IdentityError::Unavailable("down".into()));
            }
            // As the store: only a greater version replaces the record.
            if self
                .agent_version(&record.did)
                .await?
                .is_some_and(|stored| record.version <= stored)
            {
                return Err(IdentityError::Invalid("version".into()));
            }
            self.puts
                .lock()
                .unwrap()
                .push((record.clone(), req.cloned()));
            Ok(())
        }
        async fn agent_version(&self, did: &str) -> Result<Option<u64>, IdentityError> {
            Ok(self
                .puts
                .lock()
                .unwrap()
                .iter()
                .rev()
                .find(|(r, _)| r.did == did)
                .map(|(r, _)| r.version))
        }
        async fn open_offer(&self, _: &SignedOffer) -> Result<OfferOpened, IdentityError> {
            unimplemented_call("open_offer")
        }
        async fn list_offers(
            &self,
            _: &str,
            _: &SignedRequest,
            _: u8,
        ) -> Result<Vec<OfferListing>, IdentityError> {
            unimplemented_call("list_offers")
        }
        async fn claim_offer(
            &self,
            _: &str,
            offer_id: &str,
            claim: &Claim,
        ) -> Result<ClaimReceipt, IdentityError> {
            self.claims
                .lock()
                .unwrap()
                .push((offer_id.to_string(), claim.clone()));
            if self.claim_down.load(Ordering::SeqCst)
                || self.claim_down_for.lock().unwrap().contains(offer_id)
            {
                return Err(IdentityError::Unavailable("down".into()));
            }
            Ok(ClaimReceipt {
                state: "claimed".into(),
                kind: ad4m_ldk::identity::OfferKind::Device,
                expires: u64::MAX / 2,
            })
        }
        /// A claimed offer reads `claimed` unless `offer_states` names another state; any
        /// other offer is not found.
        async fn offer_state(
            &self,
            _: &str,
            offer_id: &str,
            _: &str,
            _: u8,
        ) -> Result<OfferProgress, IdentityError> {
            if !self
                .claims
                .lock()
                .unwrap()
                .iter()
                .any(|(id, _)| id == offer_id)
            {
                return Err(IdentityError::NotFound);
            }
            let state = self.offer_states.lock().unwrap().get(offer_id).cloned();
            Ok(OfferProgress {
                state: state.unwrap_or_else(|| "claimed".into()),
                seq: None,
            })
        }
        async fn inbox_put(
            &self,
            address: &InboxAddress,
            write: &InboxWrite,
            _: &SignedRequest,
        ) -> Result<InboxStored, IdentityError> {
            let id = format!("m{}", self.next_inbox_id.fetch_add(1, Ordering::SeqCst));
            self.deliver(address.clone(), &id, write.sealed.clone());
            Ok(InboxStored {
                id,
                expires: u64::MAX / 2,
            })
        }
        async fn inbox_list(
            &self,
            address: &InboxAddress,
            auth: &InboxAuth,
            _: u8,
            after: u64,
        ) -> Result<Vec<InboxMessage>, IdentityError> {
            // Answers after a yield, as a store over the network does: reads at once interleave.
            tokio::task::yield_now().await;
            self.inbox_auths.lock().unwrap().push(auth.clone());
            self.check_pre_store(auth)?;
            self.inbox_afters.lock().unwrap().push(after);
            let page = self.inbox_page_limit.lock().unwrap().unwrap_or(usize::MAX);
            Ok(self
                .inbox
                .lock()
                .unwrap()
                .iter()
                .filter(|(at, m)| at == address && m.seq > after)
                .map(|(_, m)| m.clone())
                .take(page)
                .collect())
        }
        async fn inbox_ack(
            &self,
            address: &InboxAddress,
            id: &str,
            auth: &InboxAuth,
        ) -> Result<(), IdentityError> {
            self.inbox_auths.lock().unwrap().push(auth.clone());
            self.check_pre_store(auth)?;
            let mut inbox = self.inbox.lock().unwrap();
            let before = inbox.len();
            inbox.retain(|(at, m)| !(at == address && m.id == id));
            if inbox.len() == before {
                return Err(IdentityError::NotFound);
            }
            self.acks.lock().unwrap().push(id.to_string());
            Ok(())
        }
        async fn get_record(
            &self,
            _: &str,
            req: &SignedRequest,
        ) -> Result<Option<StoredRecord>, IdentityError> {
            self.requests
                .lock()
                .unwrap()
                .push(("get_record", req.clone()));
            Ok(self.record.lock().unwrap().clone())
        }
        async fn put_record(
            &self,
            _: &str,
            record: &SealedRecord,
            req: &SignedRequest,
        ) -> Result<RecordStored, IdentityError> {
            self.requests
                .lock()
                .unwrap()
                .push(("put_record", req.clone()));
            // The receipt the identity store signs: over the envelope, at the log's head.
            let events = self.events.lock().unwrap().clone();
            let chain = ad4m_identity_core::fold(&events).unwrap();
            let sealed: ad4m_identity_core::record::SealedRecord =
                serde_json::from_value(serde_json::to_value(record).unwrap()).unwrap();
            let receipt = ad4m_identity_core::record::sign_receipt(
                chain.id(),
                &sealed,
                &chain.head(),
                chrono::Utc::now().timestamp() as u64,
                &self.key.0,
            )
            .unwrap();
            let receipt: RecordReceipt =
                serde_json::from_value(serde_json::to_value(&receipt).unwrap()).unwrap();
            *self.record.lock().unwrap() = Some(StoredRecord {
                record: record.clone(),
                receipt: receipt.clone(),
            });
            Ok(RecordStored {
                version: record.version,
                receipt,
            })
        }
        async fn post_request(
            &self,
            _: &str,
            _: &PostedRequest,
            req: &SignedRequest,
        ) -> Result<RequestPosted, IdentityError> {
            self.requests
                .lock()
                .unwrap()
                .push(("post_request", req.clone()));
            Ok(RequestPosted { id: "r1".into() })
        }
        async fn list_requests(
            &self,
            _: &str,
            _: u64,
            req: &SignedRequest,
        ) -> Result<Vec<DeviceRequest>, IdentityError> {
            self.requests
                .lock()
                .unwrap()
                .push(("list_requests", req.clone()));
            Ok(vec![])
        }
        async fn delete_request(
            &self,
            _: &str,
            _: &str,
            req: &SignedRequest,
        ) -> Result<(), IdentityError> {
            self.requests
                .lock()
                .unwrap()
                .push(("delete_request", req.clone()));
            Ok(())
        }
    }

    /// The fake store serves logs only; a cache test that reaches another call is wrong.
    fn unimplemented_call<T>(name: &str) -> Result<T, IdentityError> {
        Err(IdentityError::Unavailable(format!(
            "the cache tests' store has no {name}"
        )))
    }

    fn counting_cache(cache: &mut KelCache) -> Arc<AtomicUsize> {
        let forks = Arc::new(AtomicUsize::new(0));
        let seen = forks.clone();
        cache.set_fork_listener(Box::new(move |_, _| {
            seen.fetch_add(1, Ordering::SeqCst);
        }));
        forks
    }

    /// The change listener hears every way the cache takes new state: events appended, a head
    /// accepted, the log dropped; and nothing when a refresh finds nothing new.
    #[tokio::test]
    async fn the_change_listener_hears_appended_events_accepted_heads_and_a_reset() {
        let mut log = TestLog::new(3);
        let seen = Arc::new(std::sync::Mutex::new(Vec::<String>::new()));
        let heard = seen.clone();
        let mut cache = in_memory(vec![store_key().multikey()]);
        cache.set_change_listener(Box::new(move |scid| {
            heard.lock().unwrap().push(scid.into())
        }));
        let scid = log.scid();
        let count = || seen.lock().unwrap().len();

        cache.ingest(&scid, &log.events).await.unwrap();
        assert_eq!(count(), 1, "a new log");
        cache.ingest(&scid, &log.events).await.unwrap();
        assert_eq!(count(), 1, "events it holds");

        let head = log.chain().head();
        let signed = store_key().sign_head(&scid, head.seq, &head.hash, 1);
        cache.accept(&scid, &signed, &log.events).await.unwrap();
        assert_eq!(count(), 2, "a head that makes the incept trusted");
        cache.accept(&scid, &signed, &log.events).await.unwrap();
        assert_eq!(count(), 2, "the same head again");

        log.revoke_d1();
        accept_signed(&cache, &log.events).await;
        assert_eq!(count(), 4, "the revocation and its head");
        cache.reset(&scid).await.unwrap();
        assert_eq!(count(), 5, "a reset");
        assert!(seen.lock().unwrap().iter().all(|s| *s == scid));
    }

    /// A "no log" answer holds for `NO_LOG_TTL`, then the key counts as unknown again, so a
    /// later claim of the key shows.
    #[test]
    fn a_no_log_answer_expires() {
        let map = KeyMap::new();
        map.note_no_log("z6MkGuest");
        assert!(matches!(map.lookup("z6MkGuest"), KeyLookup::NoLog));
        let Some(old) = Instant::now().checked_sub(NO_LOG_TTL) else {
            return;
        };
        map.inner
            .lock()
            .unwrap()
            .no_log
            .insert("z6MkGuest".into(), old);
        assert!(matches!(map.lookup("z6MkGuest"), KeyLookup::Unknown));
    }

    /// An accepted head puts its log's keys in the key map; a listing stays until the log is
    /// reset (`identity.resetLog`).
    #[tokio::test]
    async fn the_key_map_lists_keys_up_to_the_trusted_seq() {
        let log = TestLog::new(2);
        let cache = trusting();
        accept_signed(&cache, &log.events).await;
        let device = log.device.key();
        match cache.key_map().lookup(&device) {
            KeyLookup::Listed { scid, log: trusted } => {
                assert_eq!(scid, log.scid());
                assert_eq!(trusted.trusted, 0);
            }
            other => panic!("not listed: {other:?}"),
        }
        cache.key_map().note_no_log(&device);
        assert!(
            matches!(cache.key_map().lookup(&device), KeyLookup::Listed { .. }),
            "a listed key never turns into no log"
        );
        cache.reset(&log.scid()).await.unwrap();
        assert!(matches!(
            cache.key_map().lookup(&device),
            KeyLookup::Unknown
        ));
    }

    /// Past the bound the key map starts over, but keeps the logs (and keys) of the pinned
    /// local identities; a reset drops a pinned log, not its pin.
    #[test]
    fn the_bound_keeps_pinned_logs_and_drops_the_others() {
        let local = TestLog::new(3);
        let other = TestLog::new(4);
        let map = KeyMap::new();
        let trusted = |log: &TestLog| TrustedLog {
            state: log.chain().state().clone(),
            trusted: 0,
        };
        map.pin(&local.scid());
        map.publish(&local.scid(), trusted(&local));
        map.publish(&other.scid(), trusted(&other));
        let fill = |map: &KeyMap| {
            let filler = TestLog::new(5).chain().state().clone();
            for i in 0..KEY_MAP_BOUND {
                map.publish(
                    &format!("QmFiller{i}"),
                    TrustedLog {
                        state: filler.clone(),
                        trusted: 0,
                    },
                );
            }
        };
        fill(&map);
        assert!(map.log(&local.scid()).is_some(), "the pinned log stays");
        assert!(matches!(
            map.lookup(&local.device.key()),
            KeyLookup::Listed { scid, .. } if scid == local.scid()
        ));
        assert!(map.log(&other.scid()).is_none(), "an unpinned log goes");
        assert!(matches!(
            map.lookup(&other.device.key()),
            KeyLookup::Unknown
        ));

        map.forget(&local.scid());
        assert!(map.log(&local.scid()).is_none());
        map.publish(&local.scid(), trusted(&local));
        fill(&map);
        assert!(map.log(&local.scid()).is_some(), "the pin outlives a reset");
    }

    /// `keep_local` pins the identity and puts its trusted log in the key map.
    #[tokio::test]
    async fn keep_local_pins_and_loads_the_trusted_log() {
        let log = TestLog::new(6);
        let cache = trusting();
        assert!(!cache.keep_local(&log.scid()).await.unwrap(), "no log yet");
        accept_signed(&cache, &log.events).await;
        cache.key_map().forget(&log.scid());
        assert!(cache.keep_local(&log.scid()).await.unwrap());
        assert_eq!(cache.key_map().log(&log.scid()).unwrap().trusted, 0);
        assert!(cache
            .key_map()
            .inner
            .lock()
            .unwrap()
            .pinned
            .contains(&log.scid()));
    }

    #[tokio::test]
    async fn a_refresh_imports_the_log_and_its_head() {
        let mut log = TestLog::new(1);
        log.revoke_d1();
        let store = FakeStore::new(log.events.clone());
        let cache = in_memory(vec![store.key.multikey()]);
        let chain = cache.refresh(&store, &log.scid()).await.unwrap();
        assert_eq!(chain.head(), log.chain().head());
        assert_eq!(chain.state().keys["d1"].revoked, Some(1));
        let head = cache.accepted_head(&log.scid()).unwrap().unwrap();
        assert_eq!(head.seq, 1);
        // Up to date: a second refresh changes nothing.
        cache.refresh(&store, &log.scid()).await.unwrap();
        assert_eq!(cache.stored_events(&log.scid(), 0).await.unwrap().len(), 2);
    }

    #[tokio::test]
    async fn a_head_under_an_unknown_key_is_refused() {
        let log = TestLog::new(1);
        let store = FakeStore::new(log.events.clone());
        let cache = in_memory(vec![TestStoreKey::new(3).multikey()]);
        assert!(matches!(
            cache.refresh(&store, &log.scid()).await,
            Err(CacheError::BadHeadSignature)
        ));
        assert!(cache.chain(&log.scid()).await.unwrap().is_none());
        // Events from another source need no head.
        assert_eq!(
            cache.ingest(&log.scid(), &log.events).await.unwrap(),
            Ingested::Appended(log.chain().head())
        );
    }

    /// A store restored from a backup answers a shorter log on the cached branch: its signed
    /// head is below the cached one, over the cached event at its seq. It is behind, not a fork:
    /// nothing is recorded, nobody is alerted, and the cached log and its accepted head stay.
    #[tokio::test]
    async fn a_store_behind_on_the_same_branch_records_no_fork() {
        let mut log = TestLog::new(1);
        log.revoke_d1();
        let store = FakeStore::new(log.events.clone());
        let mut cache = in_memory(vec![store.key.multikey()]);
        let forks = counting_cache(&mut cache);
        cache.refresh(&store, &log.scid()).await.unwrap();

        // The store loses the revoke.
        store.events.lock().unwrap().truncate(1);
        for _ in 0..2 {
            match cache.refresh(&store, &log.scid()).await {
                Err(CacheError::Behind {
                    store: Some(0),
                    ours: 1,
                }) => {}
                other => panic!("expected the store behind, got {other:?}"),
            }
        }
        assert_eq!(forks.load(Ordering::SeqCst), 0, "no identity-fork");
        let behind = cache
            .store_behind(&log.scid())
            .expect("the store shows as behind");
        assert_eq!(behind.seq, Some(0));
        assert!(cache.forks(&log.scid()).await.unwrap().is_empty());
        let kept = cache.chain(&log.scid()).await.unwrap().unwrap();
        assert_eq!(kept.head(), log.chain().head(), "the cached history stays");
        assert_eq!(cache.accepted_head(&log.scid()).unwrap().unwrap().seq, 1);
        assert_eq!(
            cache
                .trusted(&log.scid())
                .await
                .unwrap()
                .map(|(_, seq)| seq),
            Some(1)
        );

        // The store catches up: the next refresh takes it, as ever.
        *store.events.lock().unwrap() = log.events.clone();
        cache.refresh(&store, &log.scid()).await.unwrap();
        assert_eq!(cache.store_behind(&log.scid()), None, "caught up");
    }

    /// An `add` of a new device (seed `seed`) on `chain`, signed by `master` (m0).
    pub(crate) fn add_device(chain: &KelChain, master: &SigningKey, seed: u8) -> Event {
        add_device_from(chain, master, [seed; 32])
    }

    /// [`add_device`] with the device's whole 32-byte seed, for logs of more than 256 devices.
    fn add_device_from(chain: &KelChain, master: &SigningKey, seed: [u8; 32]) -> Event {
        let device = SigningKey::from_bytes(&seed);
        let mut event = ad4m_identity_core::build::add_unsigned(
            chain,
            DeviceKey {
                id: chain.state().next_device_id(),
                sign: device.key(),
                enc: crate::identity::device::enc_key_of(&device.key()).unwrap(),
                life: KeyLife::Standing,
            },
            "offer",
            "coSig",
        )
        .unwrap();
        cosign(&mut event, "m0", master).unwrap();
        event
    }

    /// A signed head below the cached one naming another hash at its seq, with no event of the
    /// store's there: a head names a hash, not an event, so it is a conflict, not a fork. The
    /// evidence is at the head's own seq: our hash there against the head's.
    #[tokio::test]
    async fn a_lower_head_with_another_hash_and_no_rival_is_an_unrecorded_conflict() {
        let mut log = TestLog::new(1);
        let at_incept = log.chain();
        log.events.push(add_device(&at_incept, &log.master, 40));
        log.events.push(add_device(&log.chain(), &log.master, 41));
        let mut cache = trusting();
        let forks = counting_cache(&mut cache);
        accept_signed(&cache, &log.events).await;
        let scid = log.scid();

        let theirs =
            ad4m_identity_core::event_hash(&add_device(&at_incept, &log.master, 42)).unwrap();
        let head = store_key().sign_head(&scid, 1, &theirs, 2);
        match cache.accept(&scid, &head, &[]).await {
            Err(CacheError::Conflict(evidence)) => {
                assert_eq!(evidence.seq, 1);
                assert_eq!(&evidence.ours, log.chain().hash_at(1).unwrap());
                assert_eq!(evidence.theirs, theirs);
            }
            other => panic!("expected a conflict, got {other:?}"),
        }
        assert_eq!(forks.load(Ordering::SeqCst), 0);
        assert!(cache.forks(&scid).await.unwrap().is_empty());
        assert_eq!(
            cache.trusted(&scid).await.unwrap().map(|(_, seq)| seq),
            Some(2)
        );
    }

    /// A signed head at the cached head's seq naming another hash, with no event of the
    /// store's there: a conflict, recorded nowhere. The accepted head stays the one over the
    /// cached event, so the cached log stays trusted.
    #[tokio::test]
    async fn a_head_at_the_cached_seq_with_another_hash_is_an_unrecorded_conflict() {
        let mut log = TestLog::new(1);
        let at_incept = log.chain();
        log.events.push(add_device(&at_incept, &log.master, 40));
        let mut cache = trusting();
        let forks = counting_cache(&mut cache);
        accept_signed(&cache, &log.events).await;
        let scid = log.scid();

        let theirs =
            ad4m_identity_core::event_hash(&add_device(&at_incept, &log.master, 42)).unwrap();
        let head = store_key().sign_head(&scid, 1, &theirs, 2);
        match cache.accept(&scid, &head, &[]).await {
            Err(CacheError::Conflict(evidence)) => {
                assert_eq!(evidence.seq, 1);
                assert_eq!(&evidence.ours, log.chain().hash_at(1).unwrap());
                assert_eq!(evidence.theirs, theirs);
            }
            other => panic!("expected a conflict, got {other:?}"),
        }
        assert_eq!(forks.load(Ordering::SeqCst), 0);
        assert!(cache.forks(&scid).await.unwrap().is_empty());
        assert_eq!(
            cache.accepted_head(&scid).unwrap().unwrap().hash,
            log.chain().head().hash
        );
        assert_eq!(
            cache.trusted(&scid).await.unwrap().map(|(_, seq)| seq),
            Some(1)
        );
    }

    /// A store on another branch whose head is below the cached one: the refresh reads the
    /// store's log from seq 0, and its event at the head's seq holds on the held prefix, so the
    /// fork is recorded once, with evidence at that one seq.
    #[tokio::test]
    async fn a_lower_head_on_another_branch_with_a_valid_rival_records_one_fork() {
        let mut log = TestLog::new(1);
        let at_incept = log.chain();
        log.events.push(add_device(&at_incept, &log.master, 40));
        log.events.push(add_device(&log.chain(), &log.master, 41));
        let rival = add_device(&at_incept, &log.master, 42);
        let store = FakeStore::new(vec![log.events[0].clone(), rival.clone()]);
        let mut cache = trusting();
        let forks = counting_cache(&mut cache);
        accept_signed(&cache, &log.events).await;
        let scid = log.scid();

        let theirs = ad4m_identity_core::event_hash(&rival).unwrap();
        for _ in 0..2 {
            match cache.refresh(&store, &scid).await {
                Err(CacheError::Fork(fork)) => {
                    assert_eq!(fork.seq, 1);
                    assert_eq!(&fork.ours, log.chain().hash_at(1).unwrap());
                    assert_eq!(fork.theirs, theirs);
                }
                other => panic!("expected a fork, got {other:?}"),
            }
        }
        assert_eq!(
            forks.load(Ordering::SeqCst),
            1,
            "one identity-fork per fork"
        );
        let recorded = cache.forks(&scid).await.unwrap();
        assert_eq!(recorded.len(), 1);
        assert_eq!(recorded[0].seq, 1);
        assert_eq!(
            cache.chain(&scid).await.unwrap().unwrap().head(),
            log.chain().head(),
            "the cached history stays"
        );
    }

    /// The store's lower head names another branch that splits from ours past its first page:
    /// the re-read pages from seq 0 up to the head's seq, so the store's rival there is found
    /// and recorded as a fork (one page from seq 0 holds only the shared prefix).
    #[tokio::test]
    async fn a_split_past_the_first_page_is_found_by_the_re_read() {
        let mut log = TestLog::new(1);
        let mut chain = log.chain();
        let device = |n: u32| {
            let mut seed = [7u8; 32];
            seed[..4].copy_from_slice(&n.to_be_bytes());
            seed
        };
        // A shared prefix up to seq 299, then ours goes on to 302; the store's rival is at 300.
        for n in 1..300u32 {
            let event = add_device_from(&chain, &log.master, device(n));
            chain
                .append(&ad4m_identity_core::KelPolicy, &event)
                .unwrap();
            log.events.push(event);
        }
        let at_split = chain.clone();
        let rival = add_device_from(&at_split, &log.master, device(1000));
        let mut theirs_log = log.events.clone();
        theirs_log.push(rival.clone());
        for n in 300..303u32 {
            let event = add_device_from(&chain, &log.master, device(n));
            chain
                .append(&ad4m_identity_core::KelPolicy, &event)
                .unwrap();
            log.events.push(event);
        }
        let store = FakeStore::new(theirs_log);
        *store.page_limit.lock().unwrap() = Some(PAGE as usize);
        let mut cache = trusting();
        let forks = counting_cache(&mut cache);
        accept_signed(&cache, &log.events).await;
        let scid = log.scid();

        match cache.refresh(&store, &scid).await {
            Err(CacheError::Fork(fork)) => {
                assert_eq!(fork.seq, 300);
                assert_eq!(fork.theirs, ad4m_identity_core::event_hash(&rival).unwrap());
            }
            other => panic!("expected a fork, got {other:?}"),
        }
        assert_eq!(forks.load(Ordering::SeqCst), 1);
        assert_eq!(
            cache.chain(&scid).await.unwrap().unwrap().head(),
            chain.head()
        );
    }

    /// The re-read from seq 0 holds every page until the head's seq: a store that pads its pages
    /// with copies of its events (each page still under the per-page cap) would make the cache hold
    /// up to `MAX_PAGES` of them. Past [`MAX_STORE_LOG_BYTES`] in all the store is unavailable:
    /// nothing recorded, nobody alerted, the cached log stays.
    #[tokio::test]
    async fn a_re_read_past_the_byte_cap_is_unavailable() {
        let mut log = TestLog::new(1);
        let mut chain = log.chain();
        let device = |n: u32| {
            let mut seed = [7u8; 32];
            seed[..4].copy_from_slice(&n.to_be_bytes());
            seed
        };
        for n in 1..300u32 {
            let event = add_device_from(&chain, &log.master, device(n));
            chain
                .append(&ad4m_identity_core::KelPolicy, &event)
                .unwrap();
            log.events.push(event);
        }
        let rival = add_device_from(&chain, &log.master, device(1000));
        let mut theirs_log = log.events.clone();
        theirs_log.push(rival);
        for n in 300..303u32 {
            let event = add_device_from(&chain, &log.master, device(n));
            chain
                .append(&ad4m_identity_core::KelPolicy, &event)
                .unwrap();
            log.events.push(event);
        }
        let one_copy = serde_json::to_vec(&theirs_log).unwrap().len();
        assert!(one_copy < MAX_STORE_LOG_BYTES, "the log alone fits");
        let store = FakeStore::new(theirs_log);
        *store.page_limit.lock().unwrap() = Some(PAGE as usize);
        store
            .repeat
            .store(MAX_STORE_LOG_BYTES / one_copy + 1, Ordering::SeqCst);
        let mut cache = trusting();
        let forks = counting_cache(&mut cache);
        accept_signed(&cache, &log.events).await;
        let scid = log.scid();

        match cache.refresh(&store, &scid).await {
            Err(CacheError::Unavailable(why)) => assert!(why.contains("bytes"), "{why}"),
            other => panic!("expected the store unavailable, got {other:?}"),
        }
        assert_eq!(forks.load(Ordering::SeqCst), 0);
        assert!(cache.forks(&scid).await.unwrap().is_empty());
        assert_eq!(
            cache.chain(&scid).await.unwrap().unwrap().head(),
            chain.head()
        );
    }

    #[tokio::test]
    async fn an_unsigned_event_at_a_held_seq_raises_no_fork() {
        let mut log = TestLog::new(1);
        log.revoke_d1();
        let store = FakeStore::new(log.events.clone());
        let mut cache = in_memory(vec![store.key.multikey()]);
        let forks = counting_cache(&mut cache);
        cache.refresh(&store, &log.scid()).await.unwrap();

        // Another body at the held seq 1 that no key signed: `import` sees a hash-only
        // conflict, but the rival does not step through the log's rules, so it is refused as
        // an event that does not fold. A store with no key raises no fork, however many bodies.
        for extra in ["d1", "d2"] {
            let mut other = log.events[1].clone();
            other.proof.clear();
            if let ad4m_identity_core::Op::Revoke { revoke, .. } = &mut other.op {
                revoke.push(extra.into());
            }
            assert!(matches!(
                cache.ingest(&log.scid(), &[other]).await,
                Err(CacheError::Fold(_))
            ));
        }
        assert_eq!(forks.load(Ordering::SeqCst), 0);
        assert!(cache.forks(&log.scid()).await.unwrap().is_empty());
        assert_eq!(
            cache.chain(&log.scid()).await.unwrap().unwrap().head(),
            log.chain().head()
        );
    }

    #[tokio::test]
    async fn a_signed_competing_event_at_a_held_seq_raises_one_fork() {
        let mut log = TestLog::new(1);
        let at_incept = log.chain();
        log.revoke_d1();
        let store = FakeStore::new(log.events.clone());
        let mut cache = in_memory(vec![store.key.multikey()]);
        let forks = counting_cache(&mut cache);
        cache.refresh(&store, &log.scid()).await.unwrap();

        // The master signs another event at seq 1: an `add` instead of the revoke. It holds on
        // the incept, so the conflict is a fork.
        let other_device = SigningKey::from_bytes(&[42; 32]);
        let mut other = ad4m_identity_core::build::add_unsigned(
            &at_incept,
            DeviceKey {
                id: at_incept.state().next_device_id(),
                sign: other_device.key(),
                enc: ad4m_identity_core::encode_x25519_multikey(&[42; 32]),
                life: KeyLife::Standing,
            },
            "offer",
            "coSig",
        )
        .unwrap();
        cosign(&mut other, "m0", &log.master).unwrap();
        rival_steps(
            prefix_below(&log.scid(), &log.events, other.seq).unwrap(),
            &other,
        )
        .unwrap();
        let theirs_hash = ad4m_identity_core::event_hash(&other).unwrap();
        for _ in 0..2 {
            match cache.ingest(&log.scid(), &[other.clone()]).await {
                Err(CacheError::Fork(fork)) => {
                    assert_eq!(fork.seq, 1);
                    assert_eq!(fork.theirs, theirs_hash);
                }
                other => panic!("expected a fork, got {other:?}"),
            }
        }
        assert_eq!(forks.load(Ordering::SeqCst), 1);
        assert_eq!(cache.forks(&log.scid()).await.unwrap().len(), 1);
        assert_eq!(
            cache.chain(&log.scid()).await.unwrap().unwrap().head(),
            log.chain().head()
        );
    }

    /// One fork per signing master, as the identity store keeps: a second rival body by the
    /// same master adds no row and no alert. A copy with its proofs stripped ahead of the signed
    /// copy in the same batch does not hide the fork: every copy is tried.
    #[tokio::test]
    async fn rivals_by_one_master_record_one_fork_and_every_copy_is_tried() {
        let mut log = TestLog::new(1);
        let at_incept = log.chain();
        log.revoke_d1();
        let store = FakeStore::new(log.events.clone());
        let mut cache = in_memory(vec![store.key.multikey()]);
        let forks = counting_cache(&mut cache);
        cache.refresh(&store, &log.scid()).await.unwrap();

        let first = add_device(&at_incept, &log.master, 42);
        let mut stripped = first.clone();
        stripped.proof.clear();
        assert!(matches!(
            cache.ingest(&log.scid(), &[stripped, first]).await,
            Err(CacheError::Fork(_))
        ));
        let second = add_device(&at_incept, &log.master, 43);
        assert!(matches!(
            cache.ingest(&log.scid(), &[second]).await,
            Err(CacheError::Fork(_))
        ));
        assert_eq!(forks.load(Ordering::SeqCst), 1, "one alert per master");
        assert_eq!(cache.forks(&log.scid()).await.unwrap().len(), 1);

        // A reset forgets the master's fork with the rest of the log.
        cache.reset(&log.scid()).await.unwrap();
        assert!(!cache
            .signer_has_fork(&log.scid(), &log.master.key())
            .unwrap());
    }

    /// Many signed copies of one rival, each with another junk proof (all hash the same): the
    /// prefix below the rival folds once, not once per copy, and a copy whose proofs do not all
    /// verify is refused before it costs a copy of that fold. Exact copies step once.
    #[test]
    fn every_copy_of_a_rival_steps_on_one_fold_of_the_prefix() {
        let mut log = TestLog::new(1);
        let at_incept = log.chain();
        log.revoke_d1();
        let rival = add_device(&at_incept, &log.master, 42);
        let theirs = ad4m_identity_core::event_hash(&rival).unwrap();
        let mut served: Vec<Event> = (0..200)
            .map(|i| {
                let mut copy = rival.clone();
                let mut junk = copy.proof[0].clone();
                junk.verification_method = format!("m{}", i + 7);
                copy.proof.push(junk);
                copy
            })
            .collect();
        assert_eq!(ad4m_identity_core::event_hash(&served[0]).unwrap(), theirs);
        assert!(rival_steps(
            prefix_below(&log.scid(), &log.events, served[0].seq).unwrap(),
            &served[0]
        )
        .is_err());
        served.push(rival.clone());
        let fork = ForkEvidence {
            chain: log.scid(),
            seq: 1,
            ours: ad4m_identity_core::event_hash(&log.events[1]).unwrap(),
            theirs,
        };

        let (scid, chain) = (log.scid(), log.chain());
        let (folds_before, steps_before) = (folds(), steps());
        let (found, signer) = holding_rival(&scid, &chain, &log.events, &fork, &served).unwrap();
        assert_eq!(
            folds() - folds_before,
            1,
            "one fold of the prefix for every copy"
        );
        assert_eq!(
            steps() - steps_before,
            1,
            "no copy of the fold for a junk copy"
        );
        assert!(std::ptr::eq(found, served.last().unwrap()));
        assert_eq!(signer, log.master.key());

        // No copy is signed alone: refused before the prefix is read.
        served.pop();
        let (folds_before, steps_before) = (folds(), steps());
        assert!(matches!(
            holding_rival(&scid, &chain, &log.events, &fork, &served),
            Err(CacheError::Fold(_))
        ));
        assert_eq!(folds() - folds_before, 0);
        assert_eq!(steps() - steps_before, 0);

        // A rival the master signed that breaks a rule of the log (it revokes no key the log
        // holds), served 200 times over: one step, and why it does not hold.
        let broken = revoke(&at_incept, &log.master, &["d9".to_string()], None).unwrap();
        let fork = ForkEvidence {
            theirs: ad4m_identity_core::event_hash(&broken).unwrap(),
            ..fork
        };
        let served = vec![broken; 200];
        let (folds_before, steps_before) = (folds(), steps());
        assert!(matches!(
            holding_rival(&scid, &chain, &log.events, &fork, &served),
            Err(CacheError::Fold(ChainError::Policy(_)))
        ));
        assert_eq!(folds() - folds_before, 1);
        assert_eq!(steps() - steps_before, 1, "exact copies step once");
    }

    #[tokio::test]
    async fn events_that_do_not_fold_are_refused_and_change_nothing() {
        let mut log = TestLog::new(1);
        let cache = in_memory(vec![]);
        cache.ingest(&log.scid(), &log.events[..1]).await.unwrap();
        log.revoke_d1();
        let mut forged = log.events[1].clone();
        forged.proof.clear();
        assert!(matches!(
            cache.ingest(&log.scid(), &[forged]).await,
            Err(CacheError::Fold(_))
        ));
        // A gap: an event two past the head.
        let mut ahead = log.events[1].clone();
        ahead.seq = 5;
        assert!(matches!(
            cache.ingest(&log.scid(), &[ahead]).await,
            Err(CacheError::Gap {
                have: Some(0),
                first: 5
            }) | Err(CacheError::Fold(_))
        ));
        assert_eq!(cache.stored_events(&log.scid(), 0).await.unwrap().len(), 1);
    }

    #[tokio::test]
    async fn a_page_with_a_later_format_event_appends_nothing_and_names_the_format() {
        let log = TestLog::new(1);
        let store = FakeStore::new(log.events.clone());
        let cache = in_memory(vec![store.key.multikey()]);
        cache.refresh(&store, &log.scid()).await.unwrap();
        // The store now serves event 1 in a format this build does not read.
        *store.raw_tail.lock().unwrap() =
            Some(serde_json::json!({"format": "coasys/2", "seq": 1, "kind": "unknown"}));
        let err = cache.refresh(&store, &log.scid()).await.unwrap_err();
        assert_eq!(err.later_format(), Some((1, "coasys/2".to_string())));
        // The log it holds is unchanged and still readable.
        assert_eq!(cache.stored_events(&log.scid(), 0).await.unwrap().len(), 1);
        assert_eq!(
            cache.chain(&log.scid()).await.unwrap().unwrap().head().seq,
            0
        );
        // A broken event of format 1 is no later format.
        *store.raw_tail.lock().unwrap() = Some(serde_json::json!({"format": "coasys/1", "seq": 1}));
        let err = cache.refresh(&store, &log.scid()).await.unwrap_err();
        assert!(matches!(err, CacheError::Fold(_)));
        assert_eq!(err.later_format(), None);
    }

    /// A later format is named only from a signed page, and only above the cached head.
    #[tokio::test]
    async fn a_later_format_needs_a_signed_head_and_a_seq_above_the_cached_head() {
        let mut log = TestLog::new(1);
        let chain = log.chain();
        let event = add_device_from(&chain, &log.master, [9u8; 32]);
        log.events.push(event);
        let store = FakeStore::new(log.events.clone());
        let cache = in_memory(vec![store.key.multikey()]);
        cache.refresh(&store, &log.scid()).await.unwrap();
        assert_eq!(
            cache.chain(&log.scid()).await.unwrap().unwrap().head().seq,
            1
        );
        // Seq 1 is held as a valid coasys/1 event: no later format there.
        *store.raw_tail.lock().unwrap() =
            Some(serde_json::json!({"format": "coasys/2", "seq": 1, "kind": "unknown"}));
        let err = cache.refresh(&store, &log.scid()).await.unwrap_err();
        assert!(matches!(err, CacheError::Fold(_)), "{err:?}");
        assert_eq!(err.later_format(), None);
        // A page whose head no store key signed names nothing.
        *store.raw_tail.lock().unwrap() =
            Some(serde_json::json!({"format": "coasys/2", "seq": 2, "kind": "unknown"}));
        let other = in_memory(vec![TestStoreKey::new(3).multikey()]);
        let err = other.refresh(&store, &log.scid()).await.unwrap_err();
        assert!(matches!(err, CacheError::BadHeadSignature), "{err:?}");
        // Signed and above the head: the later format is named.
        let err = cache.refresh(&store, &log.scid()).await.unwrap_err();
        assert_eq!(err.later_format(), Some((2, "coasys/2".to_string())));
        assert_eq!(
            cache.chain(&log.scid()).await.unwrap().unwrap().head().seq,
            1
        );
    }

    /// The reread a conflicting lower head triggers is read like the first page: a later format
    /// at a seq the cached log holds is a broken page (no `newer-format`), and a page no store
    /// key signed names no later format.
    #[tokio::test]
    async fn a_conflict_reread_names_no_later_format_at_a_cached_seq_or_from_an_unsigned_page() {
        let mut log = TestLog::new(1);
        for seed in [40, 41] {
            let event = add_device(&log.chain(), &log.master, seed);
            log.events.push(event);
        }
        let scid = log.scid();
        let did = ad4m_identity_core::did_of(&scid);
        // The store's log forks at seq 1: its head is a signed one below the cached seq 2.
        let mut forked = log.events[..1].to_vec();
        let at_incept = ad4m_identity_core::fold(&forked).unwrap();
        forked.push(add_device(&at_incept, &log.master, 42));
        let store = FakeStore::new(forked);
        let cache = in_memory(vec![store.key.multikey()]);
        accept_signed(&cache, &log.events).await;
        *store.raw_tail.lock().unwrap() =
            Some(serde_json::json!({"format": "coasys/2", "seq": 1, "kind": "unknown"}));

        let err = cache.refresh(&store, &scid).await.unwrap_err();
        assert_eq!(err.later_format(), None, "{err:?}");
        assert!(matches!(err, CacheError::Fold(_)), "{err:?}");

        // The reread alone: a page whose head no store key signed is refused before its
        // events are read, so it names no later format.
        let other = vec![TestStoreKey::new(3).multikey()];
        let err = KelCache::store_events_to(&store, &did, 1, &other, Some(2))
            .await
            .unwrap_err();
        assert!(matches!(err, CacheError::BadHeadSignature), "{err:?}");
    }

    /// The pages before the one that holds a later-format event were accepted already; that
    /// page appends nothing, and the head does not move past what was read.
    #[tokio::test]
    async fn an_earlier_page_stays_accepted_when_a_later_page_holds_a_later_format() {
        let mut log = TestLog::new(1);
        let mut chain = log.chain();
        // One event more than a page holds, so the later format sits on the second page.
        for n in 0..PAGE as u32 {
            let mut seed = [7u8; 32];
            seed[..4].copy_from_slice(&n.to_be_bytes());
            let event = add_device_from(&chain, &log.master, seed);
            chain
                .append(&ad4m_identity_core::KelPolicy, &event)
                .unwrap();
            log.events.push(event);
        }
        let accepted = log.events.len() as u64;
        let store = FakeStore::new(log.events.clone());
        *store.page_limit.lock().unwrap() = Some(PAGE as usize);
        *store.raw_tail.lock().unwrap() =
            Some(serde_json::json!({"format": "coasys/2", "seq": accepted, "kind": "unknown"}));
        let cache = in_memory(vec![store.key.multikey()]);

        let err = cache.refresh(&store, &log.scid()).await.unwrap_err();

        assert_eq!(
            err.later_format(),
            Some((accepted, "coasys/2".to_string())),
            "{err:?}"
        );
        assert!(
            store.log_calls.load(Ordering::SeqCst) >= 2,
            "the later format was on a later page"
        );
        let head = cache.chain(&log.scid()).await.unwrap().unwrap().head();
        assert!(
            head.seq >= PAGE - 1 && head.seq < accepted,
            "the pages before the later format stay accepted: head {}",
            head.seq
        );
    }

    #[tokio::test]
    async fn a_restart_keeps_the_cache() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let mut log = TestLog::new(1);
        log.revoke_d1();
        let store = FakeStore::new(log.events.clone());
        {
            let cache = KelCache::open(&path, vec![store.key.multikey()]).unwrap();
            cache.refresh(&store, &log.scid()).await.unwrap();
        }
        // A new cache on the same file serves the log with no call to the store.
        let cache = KelCache::open(&path, vec![store.key.multikey()]).unwrap();
        let calls = store.log_calls.load(Ordering::SeqCst);
        let chain = cache.chain(&log.scid()).await.unwrap().unwrap();
        assert_eq!(chain.head(), log.chain().head());
        assert_eq!(cache.accepted_head(&log.scid()).unwrap().unwrap().seq, 1);
        assert_eq!(store.log_calls.load(Ordering::SeqCst), calls);
    }

    /// A batch whose first copy of a new event has its proofs stripped (it hashes the same as the
    /// signed one) stores the signed copy: the cache keeps what `import` appended, so a restart
    /// still folds the log.
    #[tokio::test]
    async fn a_stripped_twin_ahead_of_the_signed_event_is_never_stored() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let mut log = TestLog::new(1);
        log.revoke_d1();
        let mut stripped = log.events[1].clone();
        stripped.proof.clear();
        {
            let cache = KelCache::open(&path, vec![]).unwrap();
            cache.ingest(&log.scid(), &log.events[..1]).await.unwrap();
            let appended = cache
                .ingest(&log.scid(), &[stripped, log.events[1].clone()])
                .await
                .unwrap();
            assert!(matches!(appended, Ingested::Appended(_)), "{appended:?}");
            assert_eq!(
                cache.stored_events(&log.scid(), 1).await.unwrap(),
                vec![log.events[1].clone()]
            );
        }
        let cache = KelCache::open(&path, vec![]).unwrap();
        let chain = cache.chain(&log.scid()).await.unwrap().unwrap();
        assert_eq!(chain.head(), log.chain().head());
    }

    /// Callers that wait on one identity's gate share fetches: the first fetch began before
    /// they called, so the next one runs, and every later waiter takes its answer.
    #[tokio::test]
    async fn concurrent_refreshes_of_one_identity_share_the_fetch_after_theirs_began() {
        let log = TestLog::new(1);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let cache = Arc::new(in_memory(vec![store.key.multikey()]));
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let refresh = || {
            let (cache, store, did) = (cache.clone(), store.clone(), log.scid());
            tokio::spawn(async move { cache.refresh(store.as_ref(), &did).await.map(|c| c.head()) })
        };
        let mut tasks = vec![refresh()];
        tokio::time::timeout(std::time::Duration::from_secs(60), entered.notified())
            .await
            .expect("the read reached the paused store");
        for _ in 0..19 {
            tasks.push(refresh());
        }
        // Every caller holds the gate's handle, with the map's: all of them wait on it.
        while cache
            .fetching
            .lock()
            .unwrap()
            .get(&log.scid())
            .map(Arc::strong_count)
            != Some(21)
        {
            tokio::task::yield_now().await;
        }
        release.notify_one();
        for task in tasks {
            assert_eq!(task.await.unwrap().unwrap(), log.chain().head());
        }
        // The fetches ran one after another, so no fetch saw another's half-written state.
        assert_eq!(store.log_calls.load(Ordering::SeqCst), 2);
        assert_eq!(cache.stored_events(&log.scid(), 0).await.unwrap().len(), 1);
        assert!(cache.forks(&log.scid()).await.unwrap().is_empty());
        assert!(
            cache.fetching.lock().unwrap().is_empty(),
            "the last fetch drops the gate"
        );
    }

    /// Looking up identities the store does not hold (any caller can name any DID) leaves no
    /// state behind.
    #[tokio::test]
    async fn refreshes_of_unknown_identities_keep_no_gate() {
        let store = FakeStore::new(vec![]);
        let cache = in_memory(vec![store.key.multikey()]);
        for seed in 1..=5 {
            assert!(matches!(
                cache.refresh(&store, &TestLog::new(seed).scid()).await,
                Err(CacheError::NotFound)
            ));
        }
        assert!(cache.fetching.lock().unwrap().is_empty());
    }

    /// Two overlapping refreshes in the same second: the earlier-started one succeeds, the
    /// later-started one (waiting on the gate behind it) fails. The failure stands although
    /// the success's read time is equal to the failed attempt's time, so a throttled retry
    /// still reports it, and only a real refetch clears it.
    #[tokio::test]
    async fn an_earlier_success_does_not_hide_a_later_overlapping_failure() {
        let log = TestLog::new(1);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let cache = Arc::new(in_memory(vec![store.key.multikey()]));
        let scid = scid_from(&log.scid()).to_string();
        let (entered_a, release_a) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((entered_a.clone(), release_a.clone()));
        let first = tokio::spawn({
            let (cache, store, did) = (cache.clone(), store.clone(), log.scid());
            async move { cache.refresh(store.as_ref(), &did).await }
        });
        entered_a.notified().await;
        // The second fetch pauses too, so its failure is set after the first succeeded.
        let (entered_b, release_b) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((entered_b.clone(), release_b.clone()));
        let second = tokio::spawn({
            let (cache, store, did) = (cache.clone(), store.clone(), log.scid());
            async move { cache.refresh(store.as_ref(), &did).await }
        });
        for _ in 0..20 {
            tokio::task::yield_now().await;
        }
        release_a.notify_one();
        first.await.unwrap().unwrap();
        let read_at = cache.read_ok_at(&scid).unwrap();
        entered_b.notified().await;
        store.store_down.store(true, Ordering::SeqCst);
        release_b.notify_one();
        assert!(second.await.unwrap().is_err());
        // The resolver notes the failed attempt at its pre-await time: the same second.
        cache.note_refreshed(&scid, read_at);
        assert!(
            cache.last_refresh_failed(&scid),
            "the later-started failure stands over the earlier success"
        );
        // A throttled retry (no refetch) still sees it; only a real refetch clears it.
        let calls = store.log_calls.load(Ordering::SeqCst);
        assert!(cache.last_refresh_failed(&scid));
        assert_eq!(store.log_calls.load(Ordering::SeqCst), calls);
        store.store_down.store(false, Ordering::SeqCst);
        cache.refresh(store.as_ref(), &log.scid()).await.unwrap();
        assert!(!cache.last_refresh_failed(&scid));
    }

    /// A refresh that reuses a fetch another caller's store read made counts the log as read
    /// at that read's time, not at the time it got the chains lock.
    #[tokio::test]
    async fn a_reused_fetch_stamps_the_time_of_its_store_read() {
        let log = TestLog::new(1);
        let store = FakeStore::new(log.events.clone());
        let cache = in_memory(vec![store.key.multikey()]);
        cache.refresh(&store, &log.scid()).await.unwrap();
        let calls = store.log_calls.load(Ordering::SeqCst);
        let scid = scid_from(&log.scid()).to_string();
        // A fetch that began after this caller asked succeeded at second 100.
        let held = cache.fetch_gate(&scid);
        let gate = held.gate.as_ref().unwrap();
        gate.succeeded.store(1, Ordering::SeqCst);
        gate.succeeded_at.store(100, Ordering::SeqCst);
        cache.refresh(&store, &log.scid()).await.unwrap();
        assert_eq!(
            store.log_calls.load(Ordering::SeqCst),
            calls,
            "the result was reused, not read again"
        );
        assert_eq!(cache.read_ok_at(&scid), Some(100));
    }

    /// A fresh fetch whose accept waits on the chains lock after the store answered stamps the
    /// time of the answer, not the time it got the lock: a wait there cannot make the read
    /// look newer. The test releases the lock only after the clock passed the answer's second.
    #[tokio::test]
    async fn a_fetch_that_waits_for_the_chains_lock_stamps_the_stores_answer() {
        let log = TestLog::new(1);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let cache = Arc::new(in_memory(vec![store.key.multikey()]));
        let scid = scid_from(&log.scid()).to_string();
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let (answered_at, answered) = (Arc::new(AtomicU64::new(0)), Arc::new(Notify::new()));
        *ANSWERED_AT.lock().unwrap() = Some((scid.clone(), answered_at.clone(), answered.clone()));
        let refreshing = tokio::spawn({
            let (cache, store, did) = (cache.clone(), store.clone(), log.scid());
            async move { cache.refresh(store.as_ref(), &did).await }
        });
        entered.notified().await;
        let held = cache.chains.lock().await;
        release.notify_one();
        // The fetch took the answer's time; its accept now waits on the lock.
        answered.notified().await;
        *ANSWERED_AT.lock().unwrap() = None;
        let at = answered_at.load(Ordering::SeqCst);
        while now() <= at {
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
        drop(held);
        refreshing.await.unwrap().unwrap();
        assert_eq!(
            cache.read_ok_at(&scid),
            Some(at),
            "the read is stamped when the store answered, not after the lock wait"
        );
    }

    /// A refresh dropped mid-fetch — the caller's timeout cancelled it, as a
    /// renewal's read bound does — leaves no gate behind: the next refresh of the
    /// same identity reads the store again, not a stale gate, and the map holds
    /// no entry for it once it is done.
    #[tokio::test]
    async fn a_refresh_dropped_mid_fetch_leaves_no_gate() {
        let log = TestLog::new(1);
        let store = Arc::new(FakeStore::new(log.events.clone()));
        let cache = Arc::new(in_memory(vec![store.key.multikey()]));
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let first = tokio::spawn({
            let (cache, store, did) = (cache.clone(), store.clone(), log.scid());
            async move { cache.refresh(store.as_ref(), &did).await }
        });
        tokio::time::timeout(std::time::Duration::from_secs(60), entered.notified())
            .await
            .expect("the read reached the paused store");
        first.abort();
        assert!(first.await.is_err(), "the caller went away");
        release.notify_one();
        assert!(
            cache.fetching.lock().unwrap().is_empty(),
            "a dropped fetch leaves no gate in fetching"
        );
        let chain = tokio::time::timeout(
            std::time::Duration::from_secs(60),
            cache.refresh(store.as_ref(), &log.scid()),
        )
        .await
        .expect("a later refresh reads again")
        .unwrap();
        assert_eq!(chain.head(), log.chain().head());
        assert!(
            cache.fetching.lock().unwrap().is_empty(),
            "the map holds no entry for it afterwards"
        );
    }

    /// The trusted seq is the accepted, store-signed head's: events from `ingest` (any source)
    /// extend the log but not that seq.
    #[tokio::test]
    async fn only_a_store_signed_head_moves_the_trusted_seq() {
        let mut log = TestLog::new(1);
        let cache = trusting();
        cache.ingest(&log.scid(), &log.events).await.unwrap();
        assert!(
            cache.trusted(&log.scid()).await.unwrap().is_none(),
            "no head"
        );

        accept_signed(&cache, &log.events).await;
        let (_, seq) = cache.trusted(&log.scid()).await.unwrap().unwrap();
        assert_eq!(seq, 0);

        log.revoke_d1();
        cache.ingest(&log.scid(), &log.events[1..]).await.unwrap();
        let (chain, seq) = cache.trusted(&log.scid()).await.unwrap().unwrap();
        assert_eq!(
            (chain.head().seq, seq),
            (1, 0),
            "the log holds more than is trusted"
        );

        accept_signed(&cache, &log.events).await;
        assert_eq!(cache.trusted(&log.scid()).await.unwrap().unwrap().1, 1);
    }

    /// An accepted head persists; once its key leaves `identity.storeKeys` it is trusted no
    /// more.
    #[tokio::test]
    async fn a_head_under_a_key_no_longer_configured_is_not_trusted() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let log = TestLog::new(1);
        let store = FakeStore::new(log.events.clone());
        {
            let cache = KelCache::open(&path, vec![store.key.multikey()]).unwrap();
            cache.refresh(&store, &log.scid()).await.unwrap();
            assert!(cache.trusted(&log.scid()).await.unwrap().is_some());
        }
        let cache = KelCache::open(&path, vec![TestStoreKey::new(3).multikey()]).unwrap();
        assert!(cache.accepted_head(&log.scid()).unwrap().is_some());
        assert!(cache.trusted(&log.scid()).await.unwrap().is_none());
    }

    /// A store that answers no log records a fork only against a head the configured store
    /// keys verify: a former store's head is no evidence against this one.
    #[tokio::test]
    async fn no_log_from_a_new_store_records_no_fork_against_a_former_stores_head() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ad4m_db.sqlite");
        let log = TestLog::new(1);
        let former = FakeStore::new(log.events.clone());
        {
            let cache = KelCache::open(&path, vec![former.key.multikey()]).unwrap();
            cache.refresh(&former, &log.scid()).await.unwrap();
        }
        let new = FakeStore::new(vec![]);
        let cache = KelCache::open(&path, vec![TestStoreKey::new(3).multikey()]).unwrap();
        assert!(matches!(
            cache.refresh(&new, &log.scid()).await,
            Err(CacheError::NotFound)
        ));
        assert!(cache.forks(&log.scid()).await.unwrap().is_empty());

        // Under the key that signed the held head, the same answer is a store behind the cache
        // (restored from a backup older than the log): no fork either.
        let cache = KelCache::open(&path, vec![former.key.multikey()]).unwrap();
        assert!(matches!(
            cache.refresh(&new, &log.scid()).await,
            Err(CacheError::Behind {
                store: None,
                ours: 0
            })
        ));
        assert!(cache.forks(&log.scid()).await.unwrap().is_empty());
        assert!(cache.trusted(&log.scid()).await.unwrap().is_some());
    }

    /// A trusted read that finishes after a newer head was published does not put its older
    /// log back (that log may still list a key the newer head revoked), and it brings no
    /// confirmation; the head the map holds, read again, brings one. The log and its
    /// confirmation land in one step.
    #[test]
    fn an_older_trusted_read_does_not_replace_a_newer_one() {
        let log = TestLog::new(9);
        let scid = log.scid();
        let map = KeyMap::new();
        let at = |trusted| TrustedLog {
            state: log.chain().state().clone(),
            trusted,
        };
        assert!(map.publish_newer(&scid, at(2), None).is_some());
        assert!(!map.admits(&scid, 100, 30), "no confirmation yet");
        assert!(map.publish_newer(&scid, at(1), Some(100)).is_none());
        assert_eq!(map.log(&scid).unwrap().trusted, 2, "the newer log stays");
        assert!(
            !map.admits(&scid, 100, 30),
            "an older read confirms nothing"
        );
        assert!(map.publish_newer(&scid, at(2), Some(100)).is_none());
        assert!(map.admits(&scid, 100, 30), "the held head is confirmed");
        let replaced = map.publish_newer(&scid, at(3), Some(200)).unwrap();
        assert_eq!(replaced.unwrap().trusted, 2);
        assert_eq!(map.log(&scid).unwrap().trusted, 3);
        assert!(map.admits(&scid, 200, 30));
    }

    /// A log the map did not hold yet (loaded after a restart, or evicted and read again)
    /// may list a device revoked meanwhile. The stored links of such a key were judged
    /// before, so the publish must fire a verdict change for it, as it does for a head that
    /// newly revokes a key.
    #[tokio::test]
    async fn a_log_first_published_fires_for_its_keys_that_no_longer_count() {
        use crate::identity::verdict::KeyVerdict;
        let mut log = TestLog::new(76);
        log.revoke_d1();

        let cache = trusting();
        let mut changes = cache.subscribe();
        accept_signed(&cache, &log.events).await;
        let fired: Vec<VerdictChange> = std::iter::from_fn(|| changes.try_recv().ok()).collect();
        assert!(
            fired
                .iter()
                .any(|c| c.key == log.device.key() && c.verdict == KeyVerdict::Revoked),
            "the revoked device: {fired:?}"
        );
    }
}
