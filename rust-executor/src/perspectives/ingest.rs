//! What a link language's diff may change in this perspective (#1146).
//!
//! A diff from a neighbourhood is untrusted: the link language does not bind
//! `LinkExpression.author` to whoever committed it. `diff_from_link_language`
//! passes every diff through [`retain_ingestible`] and then writes it with
//! [`SparqlStore::add_remote_link`] / [`SparqlStore::remove_remote_link`],
//! and decorates and publishes only what those applied, so no reader
//! (model_query, Prolog, raw SPARQL, `query_links`, flows) sees what is
//! dropped:
//!
//! ```text
//! link language ─► dedup ─► retain_ingestible ─► add/remove_remote_link ─► prolog / pubsub
//!                           └ addition: verdict   └ addition or removal: link not
//!                             not `invalid`         stored as Local (checked and
//!                                                   written under one store lock)
//! ```
//!
//! Removals of Shared links are not checked for authority here.

use super::monotonic::RetractionEffects;
use super::perspective_instance::{touches_shape, PerspectiveInstance};
use super::sparql_store::RemoteWrite;
#[cfg(doc)]
use super::sparql_store::SparqlStore;
use crate::identity::verdict::LinkVerdict;
use crate::types::{LinkExpression, PerspectiveDiff};
use deno_core::error::AnyError;
use std::sync::PoisonError;

/// Drop from a remote diff every addition whose verdict is `invalid`: its
/// proof does not verify against its own `author`, or the signer's key log
/// rules the key out. A `cantCheck` link stays (its signer's log is not
/// known yet; the store re-checks it once it is), and so does a `flagged`
/// one: both are stored with that verdict, and logic reads count neither.
/// The caller fills the key map first ([`crate::identity::prepare_link_signers`]).
pub(crate) fn retain_ingestible(additions: &mut Vec<LinkExpression>) {
    additions.retain(|link| {
        let verdict = link.check().verdict;
        let invalid = matches!(verdict, LinkVerdict::Invalid(_));
        if invalid {
            log::warn!(
                "Dropping remote link whose verdict is {}: {} -[{}]-> {} by {}",
                verdict.stored(),
                link.data.source,
                link.data.predicate.as_deref().unwrap_or(""),
                link.data.target,
                link.author
            );
        }
        !invalid
    });
}

impl PerspectiveInstance {
    /// Write a link language's diff, removals first like
    /// [`Self::persist_link_diff`] and under the same `persist_lock`,
    /// skipping every link this store holds as `Local` (#1146), and counts the
    /// links it added and removed (`metrics::record_link_writes`). Returns what
    /// was applied, and what the diff's `ad4m://retracted` tombstones did
    /// (`monotonic::RetractionEffects`): the links they end are removed, and
    /// additions they cover are not written. A link whose write fails, or
    /// whose stored status cannot be read, is dropped rather than applied
    /// blind.
    pub(super) fn persist_remote_diff(
        &self,
        diff: PerspectiveDiff,
    ) -> Result<(PerspectiveDiff, RetractionEffects), AnyError> {
        let _persisting = self
            .persist_lock
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        let effects = self.retraction_effects(&diff.additions)?;
        // Only a write that changed the links held counts: the room sends an
        // agent's own commit back, and that write changes nothing.
        let changed = std::cell::Cell::new(0);
        let applied =
            |kind: &str, link: &LinkExpression, result: Result<RemoteWrite, AnyError>| match result
            {
                Ok(RemoteWrite::Local) => false,
                Ok(write) => {
                    changed.set(changed.get() + usize::from(write == RemoteWrite::Changed));
                    true
                }
                Err(e) => {
                    log::warn!(
                        "Dropping remote {kind} of {} -[{}]-> {}: {e:?}",
                        link.data.source,
                        link.data.predicate.as_deref().unwrap_or(""),
                        link.data.target
                    );
                    false
                }
            };
        // A tombstone ends only a Shared link (`monotonic::ends`), so its
        // removals need no Local check; `fold_into` publishes them.
        let mut retracted = 0;
        for link in &effects.retracted {
            match self
                .sparql_store
                .remove_link(&LinkExpression::from(link.clone()))
            {
                Ok(held) => retracted += usize::from(held),
                Err(e) => log::warn!("Failed to remove retracted link from SPARQL store: {:?}", e),
            }
        }
        let removals = diff
            .removals
            .into_iter()
            .filter(|l| applied("removal", l, self.sparql_store.remove_remote_link(l)))
            .collect();
        let removed = changed.replace(0);
        let additions = diff
            .additions
            .into_iter()
            .filter(|l| !effects.covers(l))
            .filter(|l| applied("addition", l, self.sparql_store.add_remote_link(l)))
            .collect();
        // Synced links count like a local write, for no caller: the
        // perspective's added/removed counters, no user's.
        crate::metrics::record_link_writes(&self.metrics, changed.get(), removed + retracted);
        let applied = PerspectiveDiff {
            additions,
            removals,
        };
        // The same rule as `write_link_diff`: a write that touches a shape
        // own link drops the cached shapes before it returns, so a peer that
        // never registered a class still reads it the moment its SHACL
        // arrives, and no await sits between the write and the clear.
        if touches_shape(
            applied
                .additions
                .iter()
                .chain(applied.removals.iter())
                .map(|l| &l.data)
                .chain(effects.retracted.iter().map(|l| &l.data)),
        ) {
            self.clear_shape_cache();
        }
        Ok((applied, effects))
    }
}
