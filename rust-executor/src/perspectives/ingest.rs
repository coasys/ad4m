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
use anyhow::Error as AnyError;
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
        let mut retracted_removed = Vec::with_capacity(effects.retracted.len());
        for link in &effects.retracted {
            let link = LinkExpression::from(link.clone());
            match self.sparql_store.remove_link(&link) {
                Ok(held) => {
                    retracted += usize::from(held);
                    // Only a link the store held has rows for the mirror to drop.
                    if held {
                        retracted_removed.push(link);
                    }
                }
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
        // The durable copy on wasm32 (no-op on native): what the store took, and the links
        // a tombstone retracted that the store did remove. A row write that failed rolls the
        // store back to its rows and is latched for `web::db::flush` (and logged); the diff
        // is then not applied, so it is not published either (error below).
        let removed: Vec<LinkExpression> = retracted_removed
            .into_iter()
            .chain(applied.removals.iter().cloned())
            .collect();
        let mirrored = super::link_rows::mirror(
            &self.persisted.load().uuid,
            &self.sparql_store,
            &removed,
            &applied.additions,
            false,
        );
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
        mirrored?;
        Ok((applied, effects))
    }
}

#[cfg(test)]
mod tests {
    use crate::agent::signatures::TestSigner;
    use crate::perspectives::interpretation_test_support::setup_perspective_no_llm;
    use crate::types::{Link, LinkExpression, PerspectiveDiff};
    use std::sync::mpsc;
    use std::time::Duration;

    /// The store write of a synced diff (`persist_remote_diff`) runs on the blocking pool, not
    /// on a runtime worker: while it waits for `persist_lock`, the runtime's one worker still
    /// runs another task. A write on the worker would hold it, and the probe would never run.
    #[tokio::test(flavor = "multi_thread", worker_threads = 1)]
    async fn the_store_write_of_a_synced_diff_holds_no_runtime_worker() {
        let (perspective, _, _) = setup_perspective_no_llm(&[]).await;
        let link: LinkExpression = TestSigner::generate()
            .sign(Link {
                source: "worker://s".into(),
                predicate: Some("worker://p".into()),
                target: "worker://t".into(),
            })
            .into();
        let (at_write, write_is_next) = mpsc::channel();
        *perspective.ingest_gap_hook.lock().unwrap() = Some(Box::new(move || {
            let _ = at_write.send(());
        }));

        let persisting = perspective.persist_lock.lock().unwrap();
        let ingest = tokio::spawn({
            let perspective = perspective.clone();
            async move {
                perspective
                    .diff_from_link_language(PerspectiveDiff::from_additions(vec![link]))
                    .await
            }
        });
        write_is_next
            .recv_timeout(Duration::from_secs(10))
            .expect("the ingest reaches its store write");
        let (ran, probe_ran) = mpsc::channel();
        tokio::spawn(async move {
            let _ = ran.send(());
        });
        let probe = probe_ran.recv_timeout(Duration::from_secs(10));
        drop(persisting);
        probe.expect("a task runs while the store write waits for its lock");
        ingest.await.unwrap().unwrap();
        assert_eq!(
            perspective
                .sparql_store
                .get_all_links(&crate::perspectives::sparql_store::EvalStop::none())
                .unwrap()
                .len(),
            1,
            "the write applies once the lock is free"
        );
    }
}
