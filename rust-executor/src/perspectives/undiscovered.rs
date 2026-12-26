//! Signers a re-check could not discover yet.
//!
//! A re-check judges a page of up to `RECHECK_BATCH` links, but the resolver asks the key
//! index about at most [`crate::identity::resolver::DISCOVERY_PER_BATCH`] unknown signers per
//! page, and a lookup can fail (the index or the store not answering). A link the store
//! counted keeps its `valid` while its signer is unknown (no `cantCheck` over a stored
//! `valid`), so the periodic `cantCheck` re-check never selects it again: without this set,
//! a deferred or failed signer would stay unattributed for good.
//!
//! The re-check records each such signer here; every `cantCheck` tick takes up to
//! [`TAKE_PER_TICK`] signers that are due and re-checks their links, which asks the index
//! about them again. A signer still not discovered goes back with a longer wait
//! ([`backoff`]). So does every selected signer a tick did not settle or defer (its scan
//! failed, or found only links it cannot judge): a batch that keeps failing goes to the back
//! and does not hold later signers out. A definitive answer (listed, or no log) is not "undiscovered" and never
//! enters the set.
//!
//! The set lives in memory and is bounded ([`BOUND`]). It is durable in the sense that
//! matters: what it stands for — a `valid` row with no person — is in the stored links
//! themselves, so a restart's boot `Logged` sweep finds the same signers again. A signer
//! that does not fit marks the set overflowed; the `Logged` sweep that recorded it then
//! answers failure, so the identity loop runs it again on its next tick, which re-derives
//! the signers from the stored rows.

use crate::rt::time::Instant;
use std::collections::HashMap;
use std::time::Duration;

/// At most this many signers are kept; past it the set reports an overflow instead.
pub(crate) const BOUND: usize = 4096;

/// At most this many due signers are re-checked per tick: one resolver discovery batch.
pub(crate) const TAKE_PER_TICK: usize = crate::identity::resolver::DISCOVERY_PER_BATCH;

/// The longest wait between two attempts at one signer.
const MAX_BACKOFF: Duration = Duration::from_secs(30 * 60);

/// How long to wait after the `attempts`-th attempt at a signer failed to discover it: the
/// first two retries go on the next tick (a signer the discovery cap deferred, or one met by
/// a short outage), then 30 s, doubling, up to [`MAX_BACKOFF`].
pub(crate) fn backoff(attempts: u32) -> Duration {
    if attempts <= 2 {
        return Duration::ZERO;
    }
    let doublings = (attempts - 3).min(16);
    Duration::from_secs(30)
        .saturating_mul(1 << doublings)
        .min(MAX_BACKOFF)
}

#[derive(Debug)]
struct Entry {
    attempts: u32,
    due: Instant,
}

/// The signers (`did:key`) still to discover, each with its attempts and when it is due.
#[derive(Debug, Default)]
pub(crate) struct Undiscovered {
    signers: HashMap<String, Entry>,
    overflowed: bool,
}

impl Undiscovered {
    /// Records that a re-check could not discover `signer` (one more attempt).
    pub(crate) fn defer(&mut self, signer: &str) {
        self.defer_at(signer, Instant::now());
    }

    pub(crate) fn defer_at(&mut self, signer: &str, now: Instant) {
        if let Some(entry) = self.signers.get_mut(signer) {
            entry.attempts = entry.attempts.saturating_add(1);
            entry.due = now + backoff(entry.attempts);
            return;
        }
        if self.signers.len() >= BOUND {
            self.overflowed = true;
            return;
        }
        self.signers.insert(
            signer.to_string(),
            Entry {
                attempts: 1,
                due: now + backoff(1),
            },
        );
    }

    /// The signer was discovered (or answered for good): forget it.
    pub(crate) fn settle(&mut self, signer: &str) {
        self.signers.remove(signer);
    }

    /// Up to [`TAKE_PER_TICK`] signers due at `now`, longest-waiting first. They stay in the
    /// set (with their attempts) until a re-check settles or defers them again.
    pub(crate) fn due_at(&self, now: Instant) -> Vec<String> {
        let mut due: Vec<(&String, &Entry)> =
            self.signers.iter().filter(|(_, e)| e.due <= now).collect();
        due.sort_by(|a, b| a.1.due.cmp(&b.1.due).then_with(|| a.0.cmp(b.0)));
        due.into_iter()
            .take(TAKE_PER_TICK)
            .map(|(signer, _)| signer.clone())
            .collect()
    }

    pub(crate) fn due(&self) -> Vec<String> {
        self.due_at(Instant::now())
    }

    /// Each of `signers` still in the set, with its attempts so far: what
    /// [`Self::reschedule_untouched`] compares against after a tick.
    pub(crate) fn attempts_of(&self, signers: &[String]) -> Vec<(String, u32)> {
        signers
            .iter()
            .filter_map(|s| self.signers.get(s).map(|e| (s.clone(), e.attempts)))
            .collect()
    }

    /// Defers (one more attempt, the usual backoff) each signer of `before` that is still in
    /// the set with the attempts it had then: the tick neither settled nor deferred it. A
    /// signer the tick settled is gone and stays gone; one it deferred is not deferred twice.
    pub(crate) fn reschedule_untouched_at(&mut self, before: &[(String, u32)], now: Instant) {
        for (signer, attempts) in before {
            if self
                .signers
                .get(signer)
                .is_some_and(|e| e.attempts == *attempts)
            {
                self.defer_at(signer, now);
            }
        }
    }

    pub(crate) fn reschedule_untouched(&mut self, before: &[(String, u32)]) {
        self.reschedule_untouched_at(before, Instant::now());
    }

    /// Whether a signer did not fit since the last call (and clears the mark).
    pub(crate) fn take_overflow(&mut self) -> bool {
        std::mem::take(&mut self.overflowed)
    }

    #[cfg(test)]
    pub(crate) fn len(&self) -> usize {
        self.signers.len()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_first_retries_are_immediate_then_the_wait_doubles_to_a_cap() {
        assert_eq!(backoff(1), Duration::ZERO);
        assert_eq!(backoff(2), Duration::ZERO);
        assert_eq!(backoff(3), Duration::from_secs(30));
        assert_eq!(backoff(4), Duration::from_secs(60));
        assert_eq!(backoff(100), MAX_BACKOFF);
    }

    #[test]
    fn a_tick_takes_a_bounded_batch_of_due_signers_and_a_full_set_reports_overflow() {
        let now = Instant::now();
        let mut set = Undiscovered::default();
        for i in 0..(TAKE_PER_TICK + 5) {
            set.defer_at(&format!("did:key:z{i}"), now);
        }
        assert_eq!(set.due_at(now).len(), TAKE_PER_TICK);
        // A signer failing again waits once past the immediate retries.
        let mut one = Undiscovered::default();
        for _ in 0..3 {
            one.defer_at("did:key:z0", now);
        }
        assert!(one.due_at(now).is_empty());
        assert_eq!(
            one.due_at(now + Duration::from_secs(31)),
            vec!["did:key:z0"]
        );
        set.settle("did:key:z0");
        assert_eq!(set.len(), TAKE_PER_TICK + 4);

        for i in 0..BOUND {
            set.defer_at(&format!("did:key:y{i}"), now);
        }
        assert!(set.take_overflow());
        assert!(!set.take_overflow());
    }

    /// Turns red on: a tick leaving its untouched signers at their old deadlines, deferring a
    /// deferred signer twice, or putting back one it settled.
    #[test]
    fn an_untouched_signer_goes_to_the_back_and_a_settled_one_stays_gone() {
        let start = Instant::now();
        let mut set = Undiscovered::default();
        for s in ["did:key:za", "did:key:zb", "did:key:zc"] {
            set.defer_at(s, start);
        }
        let later = start + Duration::from_secs(1);
        set.defer_at("did:key:zlater", later);
        let before = set.attempts_of(&[
            "did:key:za".into(),
            "did:key:zb".into(),
            "did:key:zc".into(),
        ]);
        set.settle("did:key:za");
        set.defer_at("did:key:zb", later);
        let tick = start + Duration::from_secs(2);
        set.reschedule_untouched_at(&before, tick);
        assert_eq!(set.len(), 3, "a settled signer came back");
        assert_eq!(
            set.attempts_of(&["did:key:zb".into()]),
            vec![("did:key:zb".to_string(), 2)]
        );
        assert_eq!(
            set.attempts_of(&["did:key:zc".into()]),
            vec![("did:key:zc".to_string(), 2)]
        );
        assert_eq!(
            set.due_at(tick),
            vec!["did:key:zb", "did:key:zlater", "did:key:zc"]
        );
    }
}
