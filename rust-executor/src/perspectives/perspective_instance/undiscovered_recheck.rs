//! The `cantCheck` tick's continuation: the links of signers a re-check left undiscovered
//! ([`crate::perspectives::undiscovered`]) are re-checked, so each is eventually attributed.

use super::PerspectiveInstance;
use anyhow::Error as AnyError;
use std::sync::PoisonError;

impl PerspectiveInstance {
    /// Re-checks the links of up to [`crate::perspectives::undiscovered::TAKE_PER_TICK`] due
    /// signers, `page` links at a time, and answers how many changed. Every inconclusive
    /// outcome (the scan failed, a signer's emptiness could not be read, a write moved the
    /// generation, or its links stay unjudgeable) reschedules each selected signer the tick
    /// did not settle or defer, with the usual backoff, so a batch that keeps failing goes to
    /// the back instead of holding later signers out. A signer it settled stays settled.
    pub(super) async fn recheck_undiscovered(&self, page: usize) -> Result<usize, AnyError> {
        let (due, before) = {
            let undiscovered = self
                .undiscovered
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            let due = undiscovered.due();
            let before = undiscovered.attempts_of(&due);
            (due, before)
        };
        if due.is_empty() {
            return Ok(0);
        }
        // Read before the scan: a write landing during it shows as a newer one.
        let generation = self.sparql_store.write_generation();
        let scope = crate::perspectives::Recheck::Signers(due.iter().cloned().collect());
        let scanned = Box::pin(self.recheck_links_paged(&scope, page)).await;
        if scanned.is_ok() {
            self.retire_empty_signers(&due, generation);
        }
        self.undiscovered
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .reschedule_untouched(&before);
        scanned
    }

    /// After a complete, successful scan of `signers`: forgets each that has no stored link
    /// left (its links were deleted, so no re-check can settle it and it would be picked
    /// every tick, starving later signers). When any write landed since `generation` was read,
    /// the signer is uncertain: it is kept and rescheduled, and judged on a later tick.
    pub(super) fn retire_empty_signers(&self, signers: &[String], generation: u64) {
        let mut empty = Vec::new();
        for signer in signers {
            match self
                .sparql_store
                .links_by_authors(std::slice::from_ref(signer), None, 1)
            {
                Ok(rows) if rows.is_empty() => empty.push(signer),
                _ => {}
            }
        }
        if empty.is_empty() {
            return;
        }
        let mut undiscovered = self
            .undiscovered
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if self.sparql_store.write_generation() != generation {
            // Uncertain: a write may have just given the author a link. Keep it, but push its
            // deadline back (the usual backoff) so it does not hold the batch ahead of later
            // signers on every tick while unrelated writes keep moving the generation.
            for signer in empty {
                undiscovered.defer(signer);
            }
            return;
        }
        for signer in empty {
            undiscovered.settle(signer);
        }
    }
}
