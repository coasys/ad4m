//! Committing one queued pending-diff row through the link language, a batch of at most
//! `MAX_COMMIT_BYTES` at a time, so a row above the cap never goes in one commit.

use super::{PerspectiveInstance, MAX_COMMIT_BYTES};
use crate::languages::language::Language;
use crate::types::PerspectiveDiff;
use anyhow::Error as AnyError;

/// Whether a failed commit got no answer: the host's `httpFetch` (js_core/host.js) timed
/// out or failed on the network. Such a failure says nothing about the diff, so it never
/// parks one. A language passes the host's error on as text, so the text is all there is
/// to read. Any other error counts as a refusal.
pub(super) fn is_transport_failure(error: &AnyError) -> bool {
    let text = format!("{error:#}");
    text.split_once("httpFetch ")
        .is_some_and(|(_, rest)| rest.contains(" timed out after ") || rest.contains(" failed: "))
}

impl PerspectiveInstance {
    /// Send queued row `id` to the language: the whole row when it fits the cap, else
    /// its first batch. `Ok(Some(rest))` is the part not sent yet, `Ok(None)` a row sent
    /// whole. `Err` is the language's failure (a diff that does not serialize fails as
    /// the language call would). Writes nothing: `checkpoint_pending_row` does.
    pub(super) async fn send_pending_row(
        &self,
        link_language: &mut Language,
        id: u64,
        diff: &PerspectiveDiff,
    ) -> Result<Option<PerspectiveDiff>, AnyError> {
        let (batch, rest) = match crate::db::split_off_commit_batch(diff, MAX_COMMIT_BYTES)? {
            Some((batch, rest)) => (batch, Some(rest)),
            None => (diff.clone(), None),
        };
        let links = batch.additions.len() + batch.removals.len();
        self.commit_to_language(link_language, batch)
            .await
            .map_err(|e| e.context(format!("{} links of pending diff {}", links, id)))?;
        if let Some(rest) = &rest {
            log::debug!(
                "✅ 💾 committed {} links of pending diff {}, {} left",
                links,
                id,
                rest.additions.len() + rest.removals.len()
            );
        }
        Ok(rest)
    }

    /// Record what `send_pending_row` sent of row `id`: the row keeps only `rest`, so a
    /// failure costs one batch and a sent batch is never sent again; a row sent whole is
    /// cleared. `Err` is a failed database write, not a refusal.
    pub(super) fn checkpoint_pending_row(
        uuid: &str,
        id: u64,
        rest: Option<PerspectiveDiff>,
    ) -> Result<(), AnyError> {
        let db = crate::db_backend::db_backend();
        match rest {
            Some(rest) => db.replace_pending_diff(uuid, id, &rest)?,
            None => db.clear_pending_diffs(uuid, vec![id])?,
        }
        Ok(())
    }
}
