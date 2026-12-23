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
//! `passes`, `difficulty` and `solutions` each have a named `MAX_*` constant, and
//! a malformed, expired or foreign-key challenge is refused the same way. A run
//! hashes on `min(cpus, MAX_POW_THREADS)` dedicated threads — never on the async
//! runtime — bounded so that `threads * memory_kib` stays under
//! `POW_MEMORY_BUDGET_KIB`. [`solvers`] holds one run per agent key: a second
//! start while one runs is refused, and `cancel` drops every worker at its next
//! nonce.

use chrono::{DateTime, Utc};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, AtomicU64, AtomicUsize};
use std::sync::{Arc, Mutex, RwLock};
use std::time::Instant;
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

/// Most worker threads a run may use. Each holds one Argon2 memory buffer, so
/// the bound is `MAX_POW_THREADS * MAX_POW_MEMORY_KIB`; it also leaves the
/// executor's other work (Holochain, languages) CPU to run on.
pub const MAX_POW_THREADS: usize = 8;

/// Most memory all worker buffers of one run may hold at once: 4 GiB. With the
/// constants above the product is 2 GiB, so the budget binds only if the
/// constants are ever raised.
pub const POW_MEMORY_BUDGET_KIB: u64 = 4 * 1024 * 1024;

/// Largest nonce a worker may hash: the proof carries nonces as JSON numbers and
/// the index refuses non-safe-integers, so a nonce past 2^53 - 1 could never be
/// submitted.
pub const MAX_POW_NONCE: u64 = (1 << 53) - 1;

/// Longest challenge string fields may be. The index's are short tokens; the cap
/// keeps a hostile challenge from making the salt input unbounded.
pub const MAX_POW_STRING_LEN: usize = 512;

#[allow(dead_code)] // Skeleton commit: the implementation lands with the solver.
const POW_SALT_PREFIX: &str = "coasys:host-pow:1";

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
    pub tries: u64,
    /// Worker threads of this run.
    pub threads: u32,
    /// RFC 3339 timestamp the run started.
    pub started_at: String,
    pub elapsed_ms: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub proof: Option<UnytPowProof>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
}

/// The refusal a PoW call reports. The WS layer maps each variant onto its code:
/// [`UnytPowError::BadRequest`] 400, [`UnytPowError::NotFound`] 404,
/// [`UnytPowError::Conflict`] 409, [`UnytPowError::Internal`] 500.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum UnytPowError {
    /// Malformed, expired, over-limit or foreign-key input.
    BadRequest(String),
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
pub fn pow_salt(_challenge: &str, _subject: &str, _agent_key: &str) -> [u8; 32] {
    unimplemented!()
}

/// The Argon2id v1.3 raw hash of one nonce under `salt`: `nonce` as 8 big-endian
/// bytes, `lanes` 1, 32 bytes out. Workers keep one buffer and call
/// `hash_password_into_with_memory` on it.
pub fn pow_hash(_salt: &[u8], _nonce: u64, _memory_kib: u32, _passes: u32) -> [u8; 32] {
    unimplemented!()
}

/// The index's difficulty test: the hash's first 8 bytes as a big-endian `u64`,
/// times `difficulty`, below 2^64.
pub fn meets_difficulty(_hash: &[u8; 32], _difficulty: u64) -> bool {
    unimplemented!()
}

/// The checks a challenge passes before any hashing: shape, the `MAX_POW_*`
/// bounds and not-yet-expired. It does not check `agent_key` — that belongs to
/// the key the run starts for (`PowSolvers::start`).
pub fn check_challenge(_challenge: &UnytPowChallenge) -> Result<(), UnytPowError> {
    unimplemented!()
}

// ── One run ──────────────────────────────────────────────────────────────────

/// What a run's workers write to and a status read reports.
#[allow(dead_code)] // Skeleton commit: the implementation lands with the solver.
struct RunShared {
    /// Set by `cancel`, by the worker that finds the last solution and by a
    /// worker that sees the challenge expire: every worker stops at its next
    /// nonce.
    stop: AtomicBool,
    tries: AtomicU64,
    found: Mutex<Vec<u64>>,
    phase: RwLock<Phase>,
    /// Workers still inside their loop. The last to leave settles the phase if
    /// nothing else did (all nonce space spent).
    alive: AtomicUsize,
}

#[derive(Debug)]
#[allow(dead_code)] // Skeleton commit: the implementation lands with the solver.
enum Phase {
    Running,
    Solved(Vec<u64>),
    Cancelled,
    Expired,
    Failed(String),
}

#[allow(dead_code)] // Skeleton commit: the implementation lands with the solver.
struct Run {
    agent_key: String,
    challenge: UnytPowChallenge,
    shared: Arc<RunShared>,
    threads: usize,
    started: Instant,
    started_at: DateTime<Utc>,
}

#[allow(dead_code)] // Skeleton commit: the implementation lands with the solver.
impl Run {
    fn status(&self) -> UnytPowStatus {
        unimplemented!()
    }
}

// ── The registry: one run per agent key ──────────────────────────────────────

/// Every run in flight or finished, keyed by agent key. [`solvers`] is the one
/// instance; runs are held nowhere else.
#[allow(dead_code)] // Skeleton commit: the implementation lands with the solver.
pub struct PowSolvers {
    runs: Mutex<HashMap<String, Arc<Run>>>,
}

/// The registry of running and finished solves.
pub fn solvers() -> &'static PowSolvers {
    static SOLVERS: std::sync::OnceLock<PowSolvers> = std::sync::OnceLock::new();
    SOLVERS.get_or_init(|| PowSolvers {
        runs: Mutex::new(HashMap::new()),
    })
}

#[allow(dead_code)] // Skeleton commit: the implementation lands with the solver.
impl PowSolvers {
    /// `start` with the bounded default thread count.
    pub fn start(
        &self,
        _agent_key: &str,
        _challenge: UnytPowChallenge,
    ) -> Result<UnytPowStatus, UnytPowError> {
        unimplemented!()
    }

    /// Start a run for `agent_key` on `threads` workers. Refuses a malformed,
    /// over-limit or expired challenge, one not made for `agent_key`, and a
    /// second run while one is already running.
    fn start_with_threads(
        &self,
        _agent_key: &str,
        _challenge: UnytPowChallenge,
        _threads: usize,
    ) -> Result<UnytPowStatus, UnytPowError> {
        unimplemented!()
    }

    /// The status of `agent_key`'s run, or `None` when none was ever started.
    pub fn status(&self, _agent_key: &str) -> Option<UnytPowStatus> {
        unimplemented!()
    }

    /// Stop `agent_key`'s run at every worker's next nonce.
    pub fn cancel(&self, _agent_key: &str) -> Result<UnytPowStatus, UnytPowError> {
        unimplemented!()
    }
}

// ── Tests ────────────────────────────────────────────────────────────────────

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::Ordering;
    use std::time::Duration;

    /// The server spec's vector for `pow_salt` (`src/host-pow.spec.ts`):
    /// SHA-256 over the tagged strings.
    #[test]
    fn salt_matches_the_index_vector() {
        assert_eq!(
            hex(pow_salt("challenge", "subject", "key")),
            "193e313819c6e64def8ba8c7518a70c328edd23cbc924333e487e3e94b1b2935"
        );
        // A second vector derived from the index's salt code with independent
        // SHA-256 (REPORT.md has the derivation).
        assert_eq!(
            hex(pow_salt("idx-ch-7", "index-account:h7", "uhCAkAgentB")),
            "fd704b10b808ed510aba33023ab00b6c751876ceb4c443cbd58253bdc2fc6a08"
        );
    }

    /// The server spec's vector for `powHash` plus three derived with libargon2
    /// 1.3 (REPORT.md has the derivation). Together they pin the nonce encoding
    /// (8 big-endian bytes), Argon2id v1.3, lanes 1 and 32 bytes out.
    #[test]
    fn hash_matches_the_index_and_libargon2_vectors() {
        // The server's own vector: 16-byte salt, nonce 0x01020304050607.
        assert_eq!(
            hex(pow_hash(b"0123456789abcdef", 0x0102_0304_0506_07, 64, 1)),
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

    /// libargon2 gives nonces 7 and 8 for this challenge (REPORT.md), and a run
    /// must return them in rising order.
    #[test]
    fn solve_finds_the_reference_nonces() {
        let status = solvers()
            .start_with_threads("uhCAkAgentB", challenge(), 1)
            .unwrap();
        assert_eq!(status.state, UnytPowState::Running);
        let status = wait_done("uhCAkAgentB");
        assert_eq!(status.state, UnytPowState::Solved, "{status:?}");
        let proof = status.proof.unwrap();
        assert_eq!(proof.challenge, "idx-ch-7");
        assert_eq!(proof.nonces, vec![7, 8]);
        assert!(status.tries >= 8);
        assert_eq!(status.solutions_found, 2);
    }

    /// Strides split the nonce space between workers; the proof is still the
    /// sorted set of the first passing nonces.
    #[test]
    fn solve_on_several_threads_gives_the_same_proof() {
        let mut c = challenge();
        c.challenge = "other".into();
        c.subject = "did:scid:coasys:1:zQmEx".into();
        c.agent_key = "uhCAkKeyC".into();
        c.difficulty = 16;
        c.solutions = 3;
        solvers().start_with_threads("uhCAkKeyC", c, 3).unwrap();
        let status = wait_done("uhCAkKeyC");
        assert_eq!(status.state, UnytPowState::Solved, "{status:?}");
        assert_eq!(status.proof.unwrap().nonces, vec![24, 30, 34]);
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
            Box::new(|c| c.difficulty = MAX_POW_DIFFICULTY + 1),
        ] {
            let mut c = c.clone();
            mutate(&mut c);
            let err = solvers().start(key, c).unwrap_err();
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
            ("subject_len", Box::new(|c| c.subject = "x".repeat(MAX_POW_STRING_LEN + 1))),
            ("agent_key_len", Box::new(|c| c.agent_key = "x".repeat(MAX_POW_STRING_LEN + 1))),
            ("solutions", Box::new(|c| c.solutions = 0)),
            ("memory_kib", Box::new(|c| c.memory_kib = 0)),
            ("memory_kib_min", Box::new(|c| c.memory_kib = MIN_POW_MEMORY_KIB - 1)),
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

    /// An expired challenge is refused before hashing.
    #[test]
    fn an_expired_challenge_is_refused() {
        let mut c = challenge();
        c.expires_at = (Utc::now() - chrono::Duration::seconds(1)).to_rfc3339();
        assert!(matches!(
            check_challenge(&c),
            Err(UnytPowError::BadRequest(_))
        ));
        let key = "uhCAkExpired";
        let c = {
            let mut c = c;
            c.agent_key = key.into();
            c
        };
        assert!(matches!(
            solvers().start(key, c).unwrap_err(),
            UnytPowError::BadRequest(_)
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
        c.difficulty = MAX_POW_DIFFICULTY; // does not finish before the deadline
        c.expires_at = (Utc::now() + chrono::Duration::milliseconds(300)).to_rfc3339();
        solvers().start_with_threads(key, c, 2).unwrap();
        let status = wait_done(key);
        assert_eq!(status.state, UnytPowState::Expired, "{status:?}");
    }

    /// A challenge is bound to `agent_key`: it will not run for another key.
    #[test]
    fn a_challenge_for_another_key_is_refused() {
        let err = solvers().start("uhCAkOtherKey", challenge()).unwrap_err();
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
        solvers().start_with_threads(key, c.clone(), 2).unwrap();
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
        c.difficulty = MAX_POW_DIFFICULTY; // effectively never finishes
        let run_status = solvers().start_with_threads(key, c, 2).unwrap();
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
        let tries = solvers().status(key).unwrap().tries;
        std::thread::sleep(Duration::from_millis(100));
        assert_eq!(solvers().status(key).unwrap().tries, tries);

        // Cancelling a cancelled run is a 404.
        assert!(matches!(
            solvers().cancel(key).unwrap_err(),
            UnytPowError::NotFound(_)
        ));
    }

    /// One run per agent key; a different key may solve at the same time.
    #[test]
    fn one_run_per_agent_key() {
        let busy = "uhCAkBusy";
        let mut c = challenge();
        c.agent_key = busy.into();
        c.challenge = "busy-ch".into();
        c.difficulty = MAX_POW_DIFFICULTY;
        solvers().start_with_threads(busy, c.clone(), 1).unwrap();
        let err = solvers().start(busy, c).unwrap_err();
        assert!(matches!(err, UnytPowError::Conflict(_)), "{err}");

        let other = "uhCAkOther";
        let mut easy = challenge();
        easy.agent_key = other.into();
        easy.challenge = "other-ch".into();
        easy.difficulty = 4;
        solvers().start_with_threads(other, easy, 1).unwrap();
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

    fn hex(bytes: [u8; 32]) -> String {
        bytes.iter().map(|b| format!("{b:02x}")).collect()
    }
}
