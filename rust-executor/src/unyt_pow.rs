//! Solving the hosting index's proof of work for this executor's Unyt agent key.
//!
//! Before the index issues a membrane proof for a join it may require a proof of
//! work (`POST /hosts/:id/pow-challenge`): hash nonces `0, 1, 2, ...` under a salt
//! derived from the challenge until `solutions` distinct nonces pass the
//! difficulty test, then submit `{challenge, nonces}` with the proof request. The
//! byte-exact rules live in the index's `src/host-pow.ts`; this module is the
//! solver half — the client that starts it fetches the challenge and carries the
//! result itself.
//!
//! - Salt: SHA-256 over `"coasys:host-pow:1"`, the challenge string, the subject
//!   and the agent key, each written as a 4-byte big-endian length followed by
//!   its UTF-8 bytes (`pow_salt`).
//! - Try: `argon2id` v1.3 raw hash of the nonce as 8 big-endian bytes, `lanes` 1,
//!   32 bytes out (`pow_hash`).
//! - Pass: the first 8 bytes of the hash as a big-endian `u64`, multiplied by
//!   `difficulty`, is less than 2^64 (`meets_difficulty`).
//!
//! Bounds, checked by [`check_challenge`] before any hashing: `memory_kib`,
//! `passes`, `difficulty`, `solutions` and the expected tries of the whole
//! challenge each have a named `MAX_*` constant, and
//! a malformed, expired or foreign-key challenge is refused the same way. A run
//! hashes on dedicated threads — never on the async runtime: `worker_threads`
//! leaves one core free for the executor, caps the count at `MAX_POW_THREADS`,
//! and cuts it further so `threads * memory_kib` stays under
//! `POW_MEMORY_BUDGET_KIB` (one run holds at most 1 GiB of worker buffers).
//! [`solvers`] holds one run per agent key: a second
//! start while one runs is refused, and `cancel` drops every worker at its next
//! nonce. A start runs its `admission` check under the registry lock just
//! before the run lands: `runtime.unytPowStart` re-reads the stored Unyt agent
//! key there, so a start that waited out a wallet reset is refused instead of
//! hashing for a key the wallet no longer has.

use argon2::{Algorithm, Argon2, Version};
use chrono::{DateTime, Utc};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex, OnceLock, RwLock};
use std::time::{Duration, Instant};
use ts_rs::TS;

// ── Bounds a challenge may ask for ───────────────────────────────────────────

/// The `algorithm` tag of a challenge this solver runs. The index issues
/// `argon2id-v1`; anything else is a different scheme and is refused.
pub const POW_ALGORITHM: &str = "argon2id-v1";

/// Argon2's own floor on memory cost (two blocks per `SYNC_POINTS` lane): a
/// challenge below it cannot hash at all.
pub const MIN_POW_MEMORY_KIB: u32 = 8;

/// Most memory a challenge may cost one try: 256 MiB, four times the index's
/// default of 64 MiB. More means a misconfigured or hostile index; the run would
/// have to keep `threads` buffers of it alive at once.
pub const MAX_POW_MEMORY_KIB: u32 = 256 * 1024;

/// Most Argon2 passes a challenge may cost one try. The index default is 1;
/// passes scale the time of every try linearly.
pub const MAX_POW_PASSES: u32 = 4;

/// Most `difficulty` a challenge may set. Expected tries per solution is
/// `difficulty`; the index default is 6000.
pub const MAX_POW_DIFFICULTY: u64 = 1_000_000;

/// Most solutions a challenge may ask for. The index default is 8.
pub const MAX_POW_SOLUTIONS: u32 = 64;

/// Most tries a whole challenge may be expected to cost (`difficulty * solutions`):
/// about 20 times the index's default of 48,000. The two limits above multiply to
/// 64 million, which would keep the machine busy for weeks.
pub const MAX_POW_EXPECTED_TRIES: u64 = 1_000_000;

/// Most worker threads a run may use. Each holds one Argon2 memory buffer.
/// `worker_threads` also leaves one core to the executor's other work
/// (Holochain, languages): a run can take minutes.
pub const MAX_POW_THREADS: usize = 8;

/// Most memory all worker buffers of one run may hold at once: 1 GiB. The index
/// sets `memory_kib`, so without this a hard challenge could push a small host
/// into swap. A challenge of 256 MiB runs on at most 4 threads.
pub const POW_MEMORY_BUDGET_KIB: u64 = 1024 * 1024;

/// Largest nonce a worker may hash: the proof carries nonces as JSON numbers and
/// the index refuses non-safe-integers, so a nonce past 2^53 - 1 could never be
/// submitted.
pub const MAX_POW_NONCE: u64 = (1 << 53) - 1;

/// Longest challenge string fields may be. The index's are short tokens; the cap
/// keeps a hostile challenge from making the salt input unbounded.
pub const MAX_POW_STRING_LEN: usize = 512;

const POW_SALT_PREFIX: &str = "coasys:host-pow:1";

/// Longest a `start` waits for the run it replaces to drain its workers. A
/// worker exits within one Argon2 hash of `stop`, so this only bounds a worker
/// that never got going.
const POW_DRAIN_TIMEOUT: Duration = Duration::from_secs(5);

// ── Contracts ────────────────────────────────────────────────────────────────

/// The challenge the index's `POST /hosts/:id/pow-challenge` answers, passed to
/// `runtime.unytPowStart` verbatim. Field names are the index's (snake_case).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
#[ts(export)]
pub struct UnytPowChallenge {
    pub algorithm: String,
    pub challenge: String,
    pub subject: String,
    pub agent_key: String,
    #[ts(type = "number")]
    pub difficulty: u64,
    pub solutions: u32,
    pub memory_kib: u32,
    pub passes: u32,
    /// RFC 3339 timestamp the index gives the challenge.
    pub expires_at: String,
}

/// The proof body of `POST /hosts/:id/request-membrane-proof`: field names are
/// the index's. `nonces` is strictly rising with `solutions` entries.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
#[ts(export)]
pub struct UnytPowProof {
    pub challenge: String,
    #[ts(type = "Array<number>")]
    pub nonces: Vec<u64>,
}

/// Where a run stands.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, TS)]
#[ts(export)]
#[serde(rename_all = "camelCase")]
pub enum UnytPowState {
    Running,
    Solved,
    Cancelled,
    Expired,
    Failed,
}

/// `runtime.unytPowStatus`'s answer, also `unytPowStart`'s and `unytPowCancel`'s.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[ts(export)]
#[serde(rename_all = "camelCase")]
pub struct UnytPowStatus {
    pub state: UnytPowState,
    pub agent_key: String,
    /// The `challenge` string of the challenge being solved.
    pub challenge: String,
    pub solutions_found: u32,
    pub solutions_total: u32,
    /// Argon2 hashes computed so far.
    #[ts(type = "number")]
    pub tries: u64,
    /// Worker threads of this run.
    pub threads: u32,
    /// RFC 3339 timestamp the run started.
    pub started_at: String,
    /// Time since the start, or the whole run's time once it ended.
    #[ts(type = "number")]
    pub elapsed_ms: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub proof: Option<UnytPowProof>,
    #[serde(skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub error: Option<String>,
}

/// The refusal a PoW call reports. The WS layer maps each variant onto its code:
/// [`UnytPowError::BadRequest`] 400, [`UnytPowError::Expired`] 400 with
/// `error.data.code` `pow_expired`, [`UnytPowError::NotFound`] 404,
/// [`UnytPowError::Conflict`] 409, [`UnytPowError::Internal`] 500.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum UnytPowError {
    /// Malformed, over-limit or foreign-key input.
    BadRequest(String),
    /// The challenge's deadline already passed. It is its own variant, not a
    /// `BadRequest`, so a client can map exactly it to a fresh challenge: the
    /// expiry is an expected race, the other refusals are not.
    Expired(String),
    /// No run (or none running) for the agent key.
    NotFound(String),
    /// A run for this agent key is already underway.
    Conflict(String),
    /// Worker or hashing failure inside a run.
    Internal(String),
}

impl std::fmt::Display for UnytPowError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            UnytPowError::BadRequest(m)
            | UnytPowError::Expired(m)
            | UnytPowError::NotFound(m)
            | UnytPowError::Conflict(m)
            | UnytPowError::Internal(m) => f.write_str(m),
        }
    }
}

impl std::error::Error for UnytPowError {}

// ── The index's format, byte for byte ────────────────────────────────────────

/// The Argon2 salt of a challenge: SHA-256 over the four tagged strings, each as
/// a 4-byte big-endian length followed by its UTF-8 bytes.
pub fn pow_salt(challenge: &str, subject: &str, agent_key: &str) -> [u8; 32] {
    let mut sha = Sha256::new();
    for part in [POW_SALT_PREFIX, challenge, subject, agent_key] {
        sha.update((part.len() as u32).to_be_bytes());
        sha.update(part.as_bytes());
    }
    sha.finalize().into()
}

fn pow_params(memory_kib: u32, passes: u32) -> Result<argon2::Params, argon2::Error> {
    argon2::Params::new(memory_kib, passes, 1, Some(32))
}

/// The Argon2id v1.3 raw hash of one nonce under `salt`: `nonce` as 8 big-endian
/// bytes, `lanes` 1, 32 bytes out. Workers keep one buffer and call
/// `hash_password_into_with_memory` on it.
pub fn pow_hash(salt: &[u8], nonce: u64, memory_kib: u32, passes: u32) -> [u8; 32] {
    let params = pow_params(memory_kib, passes).expect("pow params are within argon2's bounds");
    let argon = Argon2::new(Algorithm::Argon2id, Version::V0x13, params);
    let mut out = [0u8; 32];
    argon
        .hash_password_into(&nonce.to_be_bytes(), salt, &mut out)
        .expect("pow hash on checked params");
    out
}

/// The index's difficulty test: the hash's first 8 bytes as a big-endian `u64`,
/// times `difficulty`, below 2^64.
pub fn meets_difficulty(hash: &[u8; 32], difficulty: u64) -> bool {
    let head = u64::from_be_bytes(hash[..8].try_into().unwrap());
    (head as u128) * (difficulty as u128) < (1u128 << 64)
}

/// The checks a challenge passes before any hashing: shape, the `MAX_POW_*`
/// bounds and not-yet-expired. It does not check `agent_key` — that belongs to
/// the key the run starts for (`PowSolvers::start`).
pub fn check_challenge(challenge: &UnytPowChallenge) -> Result<(), UnytPowError> {
    let bad = |m: String| UnytPowError::BadRequest(m);
    if challenge.algorithm != POW_ALGORITHM {
        return Err(bad(format!(
            "pow algorithm must be {POW_ALGORITHM}, not {:?}",
            challenge.algorithm
        )));
    }
    for (name, value) in [
        ("challenge", &challenge.challenge),
        ("subject", &challenge.subject),
        ("agent_key", &challenge.agent_key),
    ] {
        if value.is_empty() {
            return Err(bad(format!("pow {name} is empty")));
        }
        if value.len() > MAX_POW_STRING_LEN {
            return Err(bad(format!(
                "pow {name} is {} bytes, over the {MAX_POW_STRING_LEN} limit",
                value.len()
            )));
        }
    }
    if !(MIN_POW_MEMORY_KIB..=MAX_POW_MEMORY_KIB).contains(&challenge.memory_kib) {
        return Err(bad(format!(
            "pow memory_kib {} is outside {MIN_POW_MEMORY_KIB}..={MAX_POW_MEMORY_KIB}",
            challenge.memory_kib
        )));
    }
    if challenge.passes == 0 || challenge.passes > MAX_POW_PASSES {
        return Err(bad(format!(
            "pow passes {} is outside 1..={MAX_POW_PASSES}",
            challenge.passes
        )));
    }
    if challenge.difficulty == 0 || challenge.difficulty > MAX_POW_DIFFICULTY {
        return Err(bad(format!(
            "pow difficulty {} is outside 1..={MAX_POW_DIFFICULTY}",
            challenge.difficulty
        )));
    }
    if challenge.solutions == 0 || challenge.solutions > MAX_POW_SOLUTIONS {
        return Err(bad(format!(
            "pow solutions {} is outside 1..={MAX_POW_SOLUTIONS}",
            challenge.solutions
        )));
    }
    let expected_tries = challenge.difficulty * challenge.solutions as u64;
    if expected_tries > MAX_POW_EXPECTED_TRIES {
        return Err(bad(format!(
            "pow difficulty * solutions is {expected_tries}, over the {MAX_POW_EXPECTED_TRIES} limit"
        )));
    }
    challenge_expiry(challenge)?;
    Ok(())
}

/// `expires_at` parsed and still ahead: refused as malformed when it does not
/// parse and as expired when the challenge's window is over.
fn challenge_expiry(challenge: &UnytPowChallenge) -> Result<DateTime<Utc>, UnytPowError> {
    let expires = DateTime::parse_from_rfc3339(&challenge.expires_at)
        .map_err(|_| {
            UnytPowError::BadRequest(format!(
                "pow expires_at {:?} is not RFC 3339",
                challenge.expires_at
            ))
        })?
        .with_timezone(&Utc);
    if expires <= now() {
        return Err(UnytPowError::Expired(format!(
            "pow challenge expired at {}",
            challenge.expires_at
        )));
    }
    Ok(expires)
}

/// The wall clock the challenge deadline checks read: `Utc::now()` everywhere
/// but in tests, which pin it through `TEST_NOW`.
fn now() -> DateTime<Utc> {
    #[cfg(test)]
    match TEST_NOW.load(Ordering::Relaxed) {
        0 => {}
        millis => return DateTime::from_timestamp_millis(millis as i64).unwrap(),
    }
    Utc::now()
}

/// The test clock: when set (millis since epoch), `now()` answers it instead of
/// the real time. Tests are serial, so one global clock is enough; `TestClock`
/// resets it on drop.
#[cfg(test)]
static TEST_NOW: AtomicU64 = AtomicU64::new(0);

#[cfg(test)]
struct TestClock;

#[cfg(test)]
impl TestClock {
    fn freeze(t: DateTime<Utc>) -> Self {
        TEST_NOW.store(t.timestamp_millis() as u64, Ordering::Relaxed);
        TestClock
    }
    fn advance(&self, t: DateTime<Utc>) {
        TEST_NOW.store(t.timestamp_millis() as u64, Ordering::Relaxed);
    }
}

#[cfg(test)]
impl Drop for TestClock {
    fn drop(&mut self) {
        TEST_NOW.store(0, Ordering::Relaxed);
    }
}

/// The test worker gate: [`arm_worker_gate`] makes the next worker to enter
/// its loop signal `entered` and then wait on `release`, so a test holds one
/// worker — and the run's `alive` count — exactly where it needs it. Tests
/// are serial, so one armed gate is enough.
#[cfg(test)]
struct WorkerGate {
    entered: std::sync::mpsc::Sender<()>,
    release: std::sync::mpsc::Receiver<()>,
}

#[cfg(test)]
static WORKER_GATE: Mutex<Option<WorkerGate>> = Mutex::new(None);

/// Arms the next worker's gate. `entered` fires once the worker is inside its
/// loop; sending on `release` (or dropping it) lets it through.
#[cfg(test)]
pub(crate) fn arm_worker_gate() -> (std::sync::mpsc::Receiver<()>, std::sync::mpsc::Sender<()>) {
    let (entered_tx, entered_rx) = std::sync::mpsc::channel();
    let (release_tx, release_rx) = std::sync::mpsc::channel();
    *WORKER_GATE.lock().unwrap_or_else(|e| e.into_inner()) = Some(WorkerGate {
        entered: entered_tx,
        release: release_rx,
    });
    (entered_rx, release_tx)
}

/// The test drain signal: [`arm_drain_pulse`] makes a start that is waiting
/// for the run it replaces to finish its workers report each pass of the
/// wait — the explicit signal that the start is inside the drain.
#[cfg(test)]
static DRAIN_PULSE: Mutex<Option<std::sync::mpsc::Sender<()>>> = Mutex::new(None);

#[cfg(test)]
pub(crate) fn arm_drain_pulse() -> std::sync::mpsc::Receiver<()> {
    let (tx, rx) = std::sync::mpsc::channel();
    *DRAIN_PULSE.lock().unwrap_or_else(|e| e.into_inner()) = Some(tx);
    rx
}

// ── One run ──────────────────────────────────────────────────────────────────

/// What a run's workers write to and a status read reports.
struct RunShared {
    /// Set by `cancel`, by the worker that finds the last solution and by a
    /// worker that sees the challenge expire: every worker stops at its next
    /// nonce.
    stop: AtomicBool,
    tries: AtomicU64,
    found: Mutex<Vec<u64>>,
    phase: RwLock<Phase>,
    started: Instant,
    /// How long the run took, set once when it leaves `Running`.
    ended_after: OnceLock<Duration>,
    /// Workers still inside their loop. The last to leave settles the phase if
    /// nothing else did (all nonce space spent, or a poisoned lock).
    alive: AtomicUsize,
}

#[derive(Debug)]
enum Phase {
    Running,
    Solved(Vec<u64>),
    Cancelled,
    Expired,
    Failed(String),
}

/// Take the phase from `Running` to `phase`; a terminal state already written
/// (say a cancel that landed first) is kept. True when this call ended the run.
fn settle(shared: &RunShared, phase: Phase) -> bool {
    let mut p = shared.phase.write().unwrap_or_else(|e| e.into_inner());
    if !matches!(*p, Phase::Running) {
        return false;
    }
    let _ = shared.ended_after.set(shared.started.elapsed());
    *p = phase;
    true
}

/// Stops the run's workers and leaves `phase` as the run's state. True when this
/// call ended the run.
fn stop_with(shared: &RunShared, phase: Phase) -> bool {
    shared.stop.store(true, Ordering::SeqCst);
    settle(shared, phase)
}

/// One strided nonce space: worker `idx` of `threads` hashes `idx, idx+threads,
/// idx+2*threads, ...` until the run stops, it finds the last nonce the
/// challenge needs, or the nonce space runs out.
fn worker_loop(
    idx: usize,
    threads: usize,
    salt: [u8; 32],
    expires: DateTime<Utc>,
    challenge: UnytPowChallenge,
    shared: Arc<RunShared>,
) {
    // Decrementing `alive` runs on panic too: the last worker out settles the
    // run so it can never be reported Running forever.
    struct Alive(Arc<RunShared>);
    impl Drop for Alive {
        fn drop(&mut self) {
            if self.0.alive.fetch_sub(1, Ordering::SeqCst) == 1 {
                settle(
                    &self.0,
                    Phase::Failed("pow workers stopped without a proof".into()),
                );
            }
        }
    }
    let _alive = Alive(shared.clone());
    // A test can pin the worker here through `WORKER_GATE` before it hashes.
    #[cfg(test)]
    if let Some(gate) = WORKER_GATE.lock().unwrap_or_else(|e| e.into_inner()).take() {
        let _ = gate.entered.send(());
        let _ = gate.release.recv();
    }
    let run = || -> Result<(), String> {
        let params = pow_params(challenge.memory_kib, challenge.passes)
            .map_err(|e| format!("pow params: {e}"))?;
        // The one buffer this worker costs: `block_count` 1 KiB blocks, held for
        // the whole run and reused by every try.
        let mut blocks = vec![argon2::Block::default(); params.block_count()];
        let argon = Argon2::new(Algorithm::Argon2id, Version::V0x13, params);
        let mut out = [0u8; 32];
        let mut nonce = idx as u64;
        while !shared.stop.load(Ordering::Relaxed) {
            if now() >= expires {
                // The index would refuse a proof started now; stop spending.
                shared.stop.store(true, Ordering::SeqCst);
                settle(&shared, Phase::Expired);
                return Ok(());
            }
            if nonce > MAX_POW_NONCE {
                return Ok(()); // the last worker out settles `Failed`
            }
            argon
                .hash_password_into_with_memory(&nonce.to_be_bytes(), &salt, &mut out, &mut blocks)
                .map_err(|e| format!("argon2: {e}"))?;
            shared.tries.fetch_add(1, Ordering::Relaxed);
            if meets_difficulty(&out, challenge.difficulty) {
                let mut found = shared.found.lock().unwrap_or_else(|e| e.into_inner());
                found.push(nonce);
                if found.len() as u32 >= challenge.solutions {
                    shared.stop.store(true, Ordering::SeqCst);
                    // The hash may have ended after the deadline it started
                    // under: the index refuses the proof, so the run ends
                    // expired, not solved.
                    let outcome = if now() >= expires {
                        Phase::Expired
                    } else {
                        let mut nonces = found.clone();
                        nonces.sort_unstable();
                        nonces.truncate(challenge.solutions as usize);
                        Phase::Solved(nonces)
                    };
                    drop(found);
                    settle(&shared, outcome);
                    return Ok(());
                }
            }
            nonce = nonce.saturating_add(threads as u64);
        }
        Ok(())
    };
    if let Err(e) = run() {
        stop_with(&shared, Phase::Failed(e));
    }
}

struct Run {
    agent_key: String,
    challenge: UnytPowChallenge,
    shared: Arc<RunShared>,
    threads: usize,
    started_at: DateTime<Utc>,
}

impl Run {
    fn status(&self) -> UnytPowStatus {
        let phase = self.shared.phase.read().unwrap_or_else(|e| e.into_inner());
        let (state, nonces, error) = match &*phase {
            Phase::Running => (UnytPowState::Running, None, None),
            Phase::Solved(nonces) => (UnytPowState::Solved, Some(nonces.clone()), None),
            Phase::Cancelled => (UnytPowState::Cancelled, None, None),
            Phase::Expired => (UnytPowState::Expired, None, None),
            Phase::Failed(e) => (UnytPowState::Failed, None, Some(e.clone())),
        };
        // Solved reports its proof's count: a worker can push into `found`
        // past the stop flag, so the vector and the phase never move as one.
        let found = match &*phase {
            Phase::Solved(nonces) => nonces.len() as u32,
            _ => self
                .shared
                .found
                .lock()
                .unwrap_or_else(|e| e.into_inner())
                .len() as u32,
        };
        let proof = nonces.map(|nonces| UnytPowProof {
            challenge: self.challenge.challenge.clone(),
            nonces,
        });
        let elapsed = match self.shared.ended_after.get() {
            Some(ended_after) => *ended_after,
            None => self.shared.started.elapsed(),
        };
        UnytPowStatus {
            state,
            agent_key: self.agent_key.clone(),
            challenge: self.challenge.challenge.clone(),
            solutions_found: found.min(self.challenge.solutions),
            solutions_total: self.challenge.solutions,
            tries: self.shared.tries.load(Ordering::Relaxed),
            threads: self.threads as u32,
            started_at: self.started_at.to_rfc3339(),
            elapsed_ms: elapsed.as_millis() as u64,
            proof,
            error,
        }
    }
}

// ── The registry: one run per agent key ──────────────────────────────────────

/// Every run in flight or finished, keyed by agent key. [`solvers`] is the one
/// instance; runs are held nowhere else.
pub struct PowSolvers {
    runs: Mutex<HashMap<String, Arc<Run>>>,
}

/// How many workers a run gets on a machine with `cpus` cores: one core stays
/// free for the executor, at most `MAX_POW_THREADS`, and few enough that
/// `threads * memory_kib` stays within `POW_MEMORY_BUDGET_KIB`. Never fewer
/// than one.
fn worker_threads(cpus: usize, memory_kib: u32) -> usize {
    let by_cpu = cpus.saturating_sub(1).clamp(1, MAX_POW_THREADS);
    let by_memory = (POW_MEMORY_BUDGET_KIB / u64::from(memory_kib.max(1))) as usize;
    by_cpu.min(by_memory).max(1)
}

/// The registry of running and finished solves.
pub fn solvers() -> &'static PowSolvers {
    static SOLVERS: OnceLock<PowSolvers> = OnceLock::new();
    SOLVERS.get_or_init(|| PowSolvers {
        runs: Mutex::new(HashMap::new()),
    })
}

impl PowSolvers {
    /// `start` with the thread count `worker_threads` gives for this machine.
    ///
    /// `admission` runs under the registry lock just before the run is
    /// inserted — after any wait for the run being replaced to drain its
    /// workers — and `false` refuses the start. `runtime.unytPowStart` passes
    /// a re-read of the stored Unyt agent key: a start left pending across a
    /// wallet reset sees the key changed and is refused, instead of hashing
    /// for a key the wallet no longer has. A run admitted before the reset's
    /// write is caught by the reset's own `cancel`.
    pub fn start(
        &self,
        agent_key: &str,
        challenge: UnytPowChallenge,
        admission: impl FnOnce(&str) -> bool,
    ) -> Result<UnytPowStatus, UnytPowError> {
        let cpus = std::thread::available_parallelism()
            .map(|n| n.get())
            .unwrap_or(1);
        let threads = worker_threads(cpus, challenge.memory_kib);
        self.start_with_threads(agent_key, challenge, threads, admission)
    }

    /// Start a run for `agent_key` on `threads` workers. Refuses a malformed,
    /// over-limit or expired challenge, one not made for `agent_key`, a second
    /// run while one is already running, and a start `admission` refuses (the
    /// check runs under the registry lock directly before the insert).
    pub(crate) fn start_with_threads(
        &self,
        agent_key: &str,
        challenge: UnytPowChallenge,
        threads: usize,
        admission: impl FnOnce(&str) -> bool,
    ) -> Result<UnytPowStatus, UnytPowError> {
        check_challenge(&challenge)?;
        if challenge.agent_key != agent_key {
            return Err(UnytPowError::BadRequest(format!(
                "pow challenge is for agent key {:?}, not {:?}",
                challenge.agent_key, agent_key
            )));
        }
        let expires = challenge_expiry(&challenge)?;
        let salt = pow_salt(&challenge.challenge, &challenge.subject, agent_key);

        let run = Arc::new(Run {
            agent_key: agent_key.to_string(),
            challenge: challenge.clone(),
            shared: Arc::new(RunShared {
                stop: AtomicBool::new(false),
                tries: AtomicU64::new(0),
                found: Mutex::new(Vec::new()),
                phase: RwLock::new(Phase::Running),
                started: Instant::now(),
                ended_after: OnceLock::new(),
                alive: AtomicUsize::new(threads),
            }),
            threads,
            started_at: Utc::now(),
        });

        {
            let mut runs = self.runs.lock().unwrap_or_else(|e| e.into_inner());
            let deadline = Instant::now() + POW_DRAIN_TIMEOUT;
            while let Some(existing) = runs.get(agent_key) {
                if matches!(
                    *existing
                        .shared
                        .phase
                        .read()
                        .unwrap_or_else(|e| e.into_inner()),
                    Phase::Running
                ) {
                    return Err(UnytPowError::Conflict(format!(
                        "a pow solve is already running for {agent_key}"
                    )));
                }
                if existing.shared.alive.load(Ordering::SeqCst) == 0 {
                    break;
                }
                // The run being replaced still has workers in their loop,
                // each holding its Argon2 buffer. The new run is admitted
                // only once they are out, so the per-run memory bound is not
                // overlapped. Bounded wait, out of the registry lock.
                let existing = existing.clone();
                drop(runs);
                while existing.shared.alive.load(Ordering::SeqCst) > 0 {
                    #[cfg(test)]
                    if let Some(pulse) = DRAIN_PULSE
                        .lock()
                        .unwrap_or_else(|e| e.into_inner())
                        .as_ref()
                    {
                        let _ = pulse.send(());
                    }
                    if Instant::now() >= deadline {
                        return Err(UnytPowError::Conflict(format!(
                            "the previous pow run for {agent_key} is still stopping; try again"
                        )));
                    }
                    std::thread::sleep(Duration::from_millis(10));
                }
                runs = self.runs.lock().unwrap_or_else(|e| e.into_inner());
            }
            // The wait above dropped the lock: the wallet this run is for may
            // be gone. The caller's binding is checked again under the same
            // lock that inserts.
            if !admission(agent_key) {
                return Err(UnytPowError::Conflict(format!(
                    "the Unyt agent key changed while a pow start for {agent_key} was waiting"
                )));
            }
            runs.insert(agent_key.to_string(), run.clone());
        }

        for idx in 0..threads {
            let (shared, challenge) = (run.shared.clone(), run.challenge.clone());
            if let Err(e) = std::thread::Builder::new()
                .name(format!("unyt-pow-{idx}"))
                .spawn(move || worker_loop(idx, threads, salt, expires, challenge, shared))
            {
                // The workers never spawned never decrement `alive` on exit.
                run.shared.alive.fetch_sub(threads - idx, Ordering::SeqCst);
                stop_with(&run.shared, Phase::Failed(format!("pow worker: {e}")));
                return Err(UnytPowError::Internal(format!(
                    "cannot spawn pow worker: {e}"
                )));
            }
        }
        Ok(run.status())
    }

    /// The status of `agent_key`'s run, or `None` when none was ever started.
    pub fn status(&self, agent_key: &str) -> Option<UnytPowStatus> {
        self.runs
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .get(agent_key)
            .map(|run| run.status())
    }

    /// Stop `agent_key`'s run at every worker's next nonce.
    pub fn cancel(&self, agent_key: &str) -> Result<UnytPowStatus, UnytPowError> {
        let run = self
            .runs
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .get(agent_key)
            .cloned();
        let Some(run) = run else {
            return Err(UnytPowError::NotFound(format!(
                "no pow run for {agent_key}"
            )));
        };
        if !stop_with(&run.shared, Phase::Cancelled) {
            return Err(UnytPowError::NotFound(format!(
                "no pow run in progress for {agent_key}"
            )));
        }
        Ok(run.status())
    }
}

// ── Tests ────────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;

    /// The server spec's vector for `pow_salt` (`src/host-pow.spec.ts`):
    /// SHA-256 over the tagged strings.
    /// One core stays free, and a hard challenge gets fewer workers instead of
    /// more memory.
    #[test]
    fn worker_threads_leave_a_core_free_and_stay_within_the_memory_budget() {
        assert_eq!(worker_threads(1, 1024), 1);
        assert_eq!(worker_threads(2, 1024), 1);
        assert_eq!(worker_threads(4, 1024), 3);
        assert_eq!(worker_threads(64, 1024), MAX_POW_THREADS);
        assert_eq!(worker_threads(16, MAX_POW_MEMORY_KIB), 4);
        // Out of range values are refused later; they must not give 0 workers.
        assert_eq!(worker_threads(0, 0), 1);
        assert_eq!(worker_threads(8, u32::MAX), 1);
    }

    #[test]
    fn salt_matches_the_index_vector() {
        assert_eq!(
            hex(pow_salt("challenge", "subject", "key")),
            "193e313819c6e64def8ba8c7518a70c328edd23cbc924333e487e3e94b1b2935"
        );
        // A second vector derived from the index's salt code with an
        // independent SHA-256 (Python's hashlib).
        assert_eq!(
            hex(pow_salt("idx-ch-7", "index-account:h7", "uhCAkAgentB")),
            "fd704b10b808ed510aba33023ab00b6c751876ceb4c443cbd58253bdc2fc6a08"
        );
    }

    /// The server spec's vector for `powHash` plus three computed with the
    /// reference C library, libargon2. Together they pin the nonce encoding
    /// (8 big-endian bytes), Argon2id v1.3, lanes 1 and 32 bytes out.
    #[test]
    fn hash_matches_the_index_and_libargon2_vectors() {
        // The server's own vector: 16-byte salt, nonce 0x01020304050607.
        assert_eq!(
            hex(pow_hash(b"0123456789abcdef", 0x0001_0203_0405_0607, 64, 1)),
            "907a5fbec2e846726e163a4aa949b02aa0527c4a103077bbf67b72b67d273670"
        );
        assert_eq!(
            hex(pow_hash(b"0123456789abcdef", 0, 8, 1)),
            "9a08a5e17423ba4fca2bf2a6087992d485f462d0ba67db64dcea341de02f9248"
        );

        let salt2 = pow_salt("idx-ch-7", "index-account:h7", "uhCAkAgentB");
        assert_eq!(
            hex(pow_hash(&salt2, 0, 8, 1)),
            "8aac1a9ee9145e77b4436b4e34ae48381daf2d50d5c436f3eb1da66e1a8b68a9"
        );
        // The largest nonce the index's proof JSON may carry (2^53 - 1).
        assert_eq!(
            hex(pow_hash(&salt2, (1 << 53) - 1, 64, 2)),
            "1298e8b76cd1cd908533cf90f6125ec11e057a756588b7e88ebbfad2f9f3b0e5"
        );
    }

    /// `meets_difficulty` is `head * difficulty < 2^64`: the boundary is exact.
    #[test]
    fn difficulty_boundary_is_exact() {
        let head = |n: u64| -> [u8; 32] {
            let mut h = [0u8; 32];
            h[..8].copy_from_slice(&n.to_be_bytes());
            h
        };
        assert!(!meets_difficulty(&head(u64::MAX), 2));
        assert!(!meets_difficulty(&head(1 << 63), 2)); // == 2^64, not below
        assert!(meets_difficulty(&head((1 << 63) - 1), 2));
        assert!(meets_difficulty(&head(u64::MAX), 1));
        assert!(meets_difficulty(&head(0), MAX_POW_DIFFICULTY));
    }

    fn challenge() -> UnytPowChallenge {
        UnytPowChallenge {
            algorithm: POW_ALGORITHM.into(),
            challenge: "idx-ch-7".into(),
            subject: "index-account:h7".into(),
            agent_key: "uhCAkAgentB".into(),
            difficulty: 4,
            solutions: 2,
            memory_kib: 8,
            passes: 1,
            expires_at: (Utc::now() + chrono::Duration::hours(1)).to_rfc3339(),
        }
    }

    /// libargon2 gives nonces 7 and 8 for this challenge. One worker tries nonces
    /// in order, so its proof is exactly these.
    #[test]
    fn solve_finds_the_reference_nonces() {
        solvers()
            .start_with_threads("uhCAkAgentB", challenge(), 1, |_| true)
            .unwrap();
        let status = wait_done("uhCAkAgentB");
        assert_eq!(status.state, UnytPowState::Solved, "{status:?}");
        let proof = status.proof.unwrap();
        assert_eq!(proof.challenge, "idx-ch-7");
        assert_eq!(proof.nonces, vec![7, 8]);
        assert!(status.tries >= 8);
        assert_eq!(status.solutions_found, 2);
    }

    /// Several workers race, so which passing nonces they find first varies. The
    /// proof must always hold `solutions` rising nonces that each pass.
    #[test]
    fn solve_on_several_threads_gives_a_valid_proof() {
        let mut c = challenge();
        c.challenge = "other".into();
        c.subject = "did:scid:coasys:1:zQmEx".into();
        c.agent_key = "uhCAkKeyC".into();
        c.difficulty = 16;
        c.solutions = 3;
        let salt = pow_salt(&c.challenge, &c.subject, &c.agent_key);
        solvers()
            .start_with_threads("uhCAkKeyC", c, 3, |_| true)
            .unwrap();
        let status = wait_done("uhCAkKeyC");
        assert_eq!(status.state, UnytPowState::Solved, "{status:?}");
        let nonces = status.proof.unwrap().nonces;
        assert_eq!(nonces.len(), 3);
        assert!(nonces.windows(2).all(|w| w[0] < w[1]), "{nonces:?}");
        for nonce in nonces {
            assert!(
                meets_difficulty(&pow_hash(&salt, nonce, 8, 1), 16),
                "{nonce}"
            );
        }
    }

    /// Every limit refuses before the run exists, so nothing hashes.
    #[test]
    fn limits_are_refused_before_any_hashing() {
        let key = "uhCAkLimits";
        let mut c = challenge();
        c.agent_key = key.into();
        for mutate in [
            Box::new(|c: &mut UnytPowChallenge| c.memory_kib = MAX_POW_MEMORY_KIB + 1)
                as Box<dyn Fn(&mut UnytPowChallenge)>,
            Box::new(|c| c.passes = MAX_POW_PASSES + 1),
            Box::new(|c| c.solutions = MAX_POW_SOLUTIONS + 1),
            Box::new(|c| {
                c.solutions = 1;
                c.difficulty = MAX_POW_DIFFICULTY + 1;
            }),
            // Each value is within its own limit; the product is not.
            Box::new(|c| {
                c.solutions = 2;
                c.difficulty = MAX_POW_EXPECTED_TRIES / 2 + 1;
            }),
        ] {
            let mut c = c.clone();
            mutate(&mut c);
            let err = solvers().start(key, c, |_| true).unwrap_err();
            assert!(matches!(err, UnytPowError::BadRequest(_)), "{err}");
        }
        // No run was registered: hashing never began.
        assert!(solvers().status(key).is_none());
    }

    /// The limits themselves admit the index's production defaults.
    #[test]
    fn the_index_defaults_are_within_limits() {
        let mut c = challenge();
        c.difficulty = 6000;
        c.solutions = 8;
        c.memory_kib = 65536;
        c.passes = 1;
        check_challenge(&c).unwrap();
    }

    /// Malformed inputs: wrong algorithm tag, empty or over-long fields, zero
    /// values, unparseable expiry.
    #[test]
    fn malformed_challenges_are_refused() {
        for (name, mutate) in [
            (
                "algorithm",
                Box::new(|c: &mut UnytPowChallenge| c.algorithm = "argon2i".into())
                    as Box<dyn Fn(&mut UnytPowChallenge)>,
            ),
            ("challenge", Box::new(|c| c.challenge.clear())),
            ("subject", Box::new(|c| c.subject.clear())),
            ("agent_key", Box::new(|c| c.agent_key.clear())),
            (
                "challenge_len",
                Box::new(|c| c.challenge = "x".repeat(MAX_POW_STRING_LEN + 1)),
            ),
            (
                "subject_len",
                Box::new(|c| c.subject = "x".repeat(MAX_POW_STRING_LEN + 1)),
            ),
            (
                "agent_key_len",
                Box::new(|c| c.agent_key = "x".repeat(MAX_POW_STRING_LEN + 1)),
            ),
            ("solutions", Box::new(|c| c.solutions = 0)),
            ("memory_kib", Box::new(|c| c.memory_kib = 0)),
            (
                "memory_kib_min",
                Box::new(|c| c.memory_kib = MIN_POW_MEMORY_KIB - 1),
            ),
            ("passes", Box::new(|c| c.passes = 0)),
            ("difficulty", Box::new(|c| c.difficulty = 0)),
            ("expires_at", Box::new(|c| c.expires_at = "soon".into())),
        ] {
            let mut c = challenge();
            mutate(&mut c);
            assert!(
                matches!(check_challenge(&c), Err(UnytPowError::BadRequest(_))),
                "{name} must be refused"
            );
        }
    }

    /// An expired challenge is refused before hashing — and the refusal is the
    /// typed `Expired`, not `BadRequest`, so the client can ask for a fresh
    /// challenge. A deadline that does not parse is malformed, not expired.
    #[test]
    fn an_expired_challenge_is_refused() {
        let mut c = challenge();
        c.expires_at = (Utc::now() - chrono::Duration::seconds(1)).to_rfc3339();
        assert!(matches!(check_challenge(&c), Err(UnytPowError::Expired(_))));
        let mut unparsable = challenge();
        unparsable.expires_at = "soon".into();
        assert!(matches!(
            check_challenge(&unparsable),
            Err(UnytPowError::BadRequest(_))
        ));
        let key = "uhCAkExpired";
        let c = {
            let mut c = c;
            c.agent_key = key.into();
            c
        };
        assert!(matches!(
            solvers().start(key, c, |_| true).unwrap_err(),
            UnytPowError::Expired(_)
        ));
        assert!(solvers().status(key).is_none());
    }

    /// A challenge whose deadline passes while workers hash ends the run as
    /// expired — the index would not take the proof anyway.
    #[test]
    fn a_run_expires_at_the_challenge_deadline() {
        let key = "uhCAkExpiring";
        let mut c = challenge();
        c.agent_key = key.into();
        c.challenge = "expiring-ch".into();
        c.solutions = 1;
        c.difficulty = MAX_POW_DIFFICULTY; // does not finish before the deadline
        let t0 = Utc::now();
        c.expires_at = (t0 + chrono::Duration::minutes(5)).to_rfc3339();
        let clock = TestClock::freeze(t0);
        solvers().start_with_threads(key, c, 2, |_| true).unwrap();
        let run = solvers().runs.lock().unwrap().get(key).cloned().unwrap();
        // The workers are hashing; the deadline lands while they work.
        wait_until(|| run.shared.tries.load(Ordering::Relaxed) > 0);
        clock.advance(t0 + chrono::Duration::minutes(6));
        let status = wait_done(key);
        assert_eq!(status.state, UnytPowState::Expired, "{status:?}");
    }

    /// A challenge is bound to `agent_key`: it will not run for another key.
    #[test]
    fn a_challenge_for_another_key_is_refused() {
        let err = solvers()
            .start("uhCAkOtherKey", challenge(), |_| true)
            .unwrap_err();
        assert!(matches!(err, UnytPowError::BadRequest(_)), "{err}");
    }

    /// The running solve counts tries while it works and reports its state.
    #[test]
    fn progress_is_reported() {
        let key = "uhCAkProgress";
        let mut c = challenge();
        c.agent_key = key.into();
        c.challenge = "progress-ch".into();
        c.difficulty = 8;
        c.solutions = 1;
        solvers()
            .start_with_threads(key, c.clone(), 2, |_| true)
            .unwrap();
        let status = wait_done(key);
        assert_eq!(status.state, UnytPowState::Solved);
        assert!(status.elapsed_ms < 60_000);
        assert_eq!(status.solutions_found, 1);
        assert!(status.tries > 0);
        assert_eq!(status.threads, 2);
        assert!(!status.started_at.is_empty());
    }

    /// A running solve stops at cancel; every worker leaves its loop and no more
    /// tries are counted.
    #[test]
    fn cancel_stops_every_worker() {
        let key = "uhCAkCancel";
        let mut c = challenge();
        c.agent_key = key.into();
        c.challenge = "cancel-ch".into();
        c.solutions = 1;
        c.difficulty = MAX_POW_DIFFICULTY; // effectively never finishes
        let run_status = solvers().start_with_threads(key, c, 2, |_| true).unwrap();
        assert_eq!(run_status.state, UnytPowState::Running);

        let status = solvers().cancel(key).unwrap();
        assert_eq!(status.state, UnytPowState::Cancelled);

        // Prompt: every worker exits; `tries` does not move once they are gone.
        let deadline = Instant::now() + Duration::from_secs(10);
        loop {
            let run = solvers().runs.lock().unwrap().get(key).cloned().unwrap();
            if run.shared.alive.load(Ordering::SeqCst) == 0 {
                break;
            }
            assert!(Instant::now() < deadline, "workers did not exit promptly");
            std::thread::sleep(Duration::from_millis(10));
        }
        // Only workers add tries and none is left: the count stays put.
        let tries = solvers().status(key).unwrap().tries;
        assert_eq!(solvers().status(key).unwrap().tries, tries);

        // Cancelling a cancelled run is a 404.
        assert!(matches!(
            solvers().cancel(key).unwrap_err(),
            UnytPowError::NotFound(_)
        ));
    }

    /// The time of an ended run stays what the run took.
    #[test]
    fn elapsed_stops_when_the_run_ends() {
        let key = "uhCAkElapsed";
        let mut c = challenge();
        c.agent_key = key.into();
        solvers().start_with_threads(key, c, 1, |_| true).unwrap();
        let ended = wait_done(key).elapsed_ms;
        // The status reports the duration the run froze at its end, not the
        // time since it started.
        let run = solvers().runs.lock().unwrap().get(key).cloned().unwrap();
        let frozen = run.shared.ended_after.get().unwrap().as_millis() as u64;
        assert_eq!(ended, frozen);
        assert_eq!(solvers().status(key).unwrap().elapsed_ms, frozen);
    }

    /// A cancelled run's workers can still be inside their loop, each holding
    /// its Argon2 buffer: a replacement run is admitted only once they are out,
    /// or the per-run memory bound would be doubled.
    #[test]
    fn a_start_waits_for_the_previous_workers_to_exit() {
        let key = "uhCAkDrain";
        let mut c = challenge();
        c.agent_key = key.into();
        c.challenge = "drain-ch".into();
        c.solutions = 1;
        c.difficulty = MAX_POW_DIFFICULTY; // does not finish on its own
                                           // The gate pins the run's worker inside its loop: its `alive` count
                                           // cannot drop while the test holds it, whatever the timing is.
        let (entered_rx, release_tx) = arm_worker_gate();
        solvers()
            .start_with_threads(key, c.clone(), 1, |_| true)
            .unwrap();
        entered_rx
            .recv_timeout(Duration::from_secs(10))
            .expect("the worker never entered its loop");
        solvers().cancel(key).unwrap();

        let mut next = c;
        next.challenge = "drain-ch-2".into();
        let (tx, rx) = std::sync::mpsc::channel();
        std::thread::spawn(move || {
            let _ = tx.send(
                solvers()
                    .start_with_threads(key, next, 1, |_| true)
                    .map(|_| ()),
            );
        });
        // Explicit signal: the start is inside the drain wait while the gated
        // worker still holds its buffer, so no run may be admitted.
        let drain_rx = arm_drain_pulse();
        drain_rx
            .recv_timeout(Duration::from_secs(10))
            .expect("the start never waited for the previous workers");
        assert!(
            matches!(rx.try_recv(), Err(std::sync::mpsc::TryRecvError::Empty)),
            "a run was replaced while its workers still held their buffers"
        );
        assert_eq!(solvers().status(key).unwrap().challenge, "drain-ch");
        drop(release_tx);
        rx.recv_timeout(Duration::from_secs(30))
            .expect("the start did not finish after the workers exited")
            .expect("the start failed");
        assert_eq!(solvers().status(key).unwrap().challenge, "drain-ch-2");
        solvers().cancel(key).unwrap();
        let new = solvers().runs.lock().unwrap().get(key).cloned().unwrap();
        wait_until(|| new.shared.alive.load(Ordering::SeqCst) == 0);
    }

    /// One run per agent key; a different key may solve at the same time.
    #[test]
    fn one_run_per_agent_key() {
        let busy = "uhCAkBusy";
        let mut c = challenge();
        c.agent_key = busy.into();
        c.challenge = "busy-ch".into();
        c.solutions = 1;
        c.difficulty = MAX_POW_DIFFICULTY;
        solvers()
            .start_with_threads(busy, c.clone(), 1, |_| true)
            .unwrap();
        let err = solvers().start(busy, c, |_| true).unwrap_err();
        assert!(matches!(err, UnytPowError::Conflict(_)), "{err}");

        let other = "uhCAkOther";
        let mut easy = challenge();
        easy.agent_key = other.into();
        easy.challenge = "other-ch".into();
        easy.difficulty = 4;
        solvers()
            .start_with_threads(other, easy, 1, |_| true)
            .unwrap();
        assert_eq!(wait_done(other).state, UnytPowState::Solved);

        solvers().cancel(busy).unwrap();
    }

    /// The proof serialises as the index's `{challenge, nonces}` body.
    #[test]
    fn the_proof_serialises_for_the_index() {
        let proof = UnytPowProof {
            challenge: "abc".into(),
            nonces: vec![7, 8],
        };
        assert_eq!(
            serde_json::to_value(&proof).unwrap(),
            serde_json::json!({"challenge": "abc", "nonces": [7, 8]})
        );
    }

    /// Poll `status` (≤100 ms apart) until the run leaves `Running`.
    fn wait_done(agent_key: &str) -> UnytPowStatus {
        let deadline = Instant::now() + Duration::from_secs(30);
        loop {
            let status = solvers().status(agent_key).expect("run exists");
            if status.state != UnytPowState::Running {
                return status;
            }
            assert!(Instant::now() < deadline, "{agent_key} never finished");
            std::thread::sleep(Duration::from_millis(20));
        }
    }

    /// Poll `condition` (≤100 ms apart) until it holds, bounded at 10 s.
    fn wait_until(mut condition: impl FnMut() -> bool) {
        let deadline = Instant::now() + Duration::from_secs(10);
        while !condition() {
            assert!(Instant::now() < deadline, "condition never held");
            std::thread::sleep(Duration::from_millis(5));
        }
    }

    /// A solved run's `solutions_found` is the stored proof's length — `found`
    /// may still be behind it (a worker pushes on past the stop flag).
    #[test]
    fn a_solved_status_reports_the_proofs_count() {
        let shared = RunShared {
            stop: AtomicBool::new(true),
            tries: AtomicU64::new(12),
            found: Mutex::new(vec![1]),
            phase: RwLock::new(Phase::Solved(vec![7, 8])),
            started: Instant::now(),
            ended_after: OnceLock::new(),
            alive: AtomicUsize::new(0),
        };
        let run = Run {
            agent_key: "uhCAkSolved".into(),
            challenge: challenge(),
            shared: Arc::new(shared),
            threads: 1,
            started_at: Utc::now(),
        };
        let status = run.status();
        assert_eq!(status.solutions_found, 2);
        assert_eq!(status.proof.unwrap().nonces, vec![7, 8]);
    }

    /// A nonce whose hash finishes after the deadline is no proof the index
    /// accepts: the run ends expired, not solved.
    #[test]
    fn a_solution_that_finishes_after_the_deadline_ends_the_run_expired() {
        let key = "uhCAkLateSolve";
        let mut c = challenge();
        c.agent_key = key.into();
        c.challenge = "late-solve-ch".into();
        c.solutions = 1;
        c.difficulty = 1; // every nonce passes
        let t0 = Utc::now();
        c.expires_at = (t0 + chrono::Duration::minutes(5)).to_rfc3339();
        let expires = DateTime::parse_from_rfc3339(&c.expires_at)
            .unwrap()
            .with_timezone(&Utc);

        let clock = TestClock::freeze(t0);
        // The gate pins the worker before its first hash: `found` is held
        // before the worker can finish — no reliance on how long a hash takes.
        let (entered_rx, release_tx) = arm_worker_gate();
        solvers().start_with_threads(key, c, 1, |_| true).unwrap();
        let run = solvers().runs.lock().unwrap().get(key).cloned().unwrap();
        entered_rx
            .recv_timeout(Duration::from_secs(10))
            .expect("the worker never entered its loop");
        let held = run.shared.found.lock().unwrap();
        drop(release_tx);
        // The one solution's hash is under way; its recording waits on `found`
        // while the deadline lands, then it goes through.
        wait_until(|| run.shared.tries.load(Ordering::Relaxed) >= 1);
        clock.advance(expires + chrono::Duration::seconds(1));
        drop(held);
        let status = wait_done(key);
        assert_eq!(status.state, UnytPowState::Expired, "{status:?}");
        assert!(status.proof.is_none());
    }

    fn hex(bytes: [u8; 32]) -> String {
        bytes.iter().map(|b| format!("{b:02x}")).collect()
    }
}
