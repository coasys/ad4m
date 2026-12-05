//! The wait a re-check of a key's or a log's links (`Recheck::Signers`, `Recheck::Logged`) makes
//! for the write in progress, so its pages hold that write's links. The `CantCheck` sweep does
//! not wait: it re-reads every `cantCheck` link on its next round anyway.

use std::sync::PoisonError;

use deno_core::error::AnyError;

use super::PerspectiveInstance;

impl PerspectiveInstance {
    /// Waits until no write holds `persist_lock`. A write judges and commits its links under
    /// that lock. One that judged by the key map as it was before a re-check's cause (a long
    /// bulk import) may not have committed yet: a re-check that reads its pages before the
    /// commit misses those links, and nothing revisits a `valid` link. A write that takes the
    /// lock later judges by the map as it is now.
    pub(super) async fn wait_for_write_in_progress(&self) -> Result<(), AnyError> {
        let this = self.clone();
        tokio::task::spawn_blocking(move || {
            drop(
                this.persist_lock
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner),
            );
        })
        .await?;
        Ok(())
    }
}
