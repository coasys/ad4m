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
#[cfg(doc)]
use super::sparql_store::SparqlStore;
use super::sparql_store::{is_link_metadata, RemoteWrite};
use crate::identity::verdict::LinkVerdict;
use crate::types::{LinkExpression, PerspectiveDiff};
use anyhow::Error as AnyError;
use std::sync::PoisonError;

/// Test-only: perspectives (by uuid) whose next remote-diff writes fail as a
/// store transaction that cannot start or commit would, so a test can see that
/// the failure reaches the link language instead of being logged away.
#[cfg(test)]
pub(crate) static FAIL_REMOTE_WRITES: std::sync::Mutex<Vec<String>> =
    std::sync::Mutex::new(Vec::new());

#[cfg(test)]
fn induced_store_failure(uuid: &str) -> Result<(), AnyError> {
    if FAIL_REMOTE_WRITES.lock().unwrap().iter().any(|u| u == uuid) {
        return Err(deno_core::anyhow::anyhow!("induced store failure"));
    }
    Ok(())
}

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
    /// additions they cover are not written. A write that fails, or a stored
    /// status that cannot be read, fails the whole diff (an `Err`): the link
    /// language then does not confirm it and delivers it again.
    pub(super) fn persist_remote_diff(
        &self,
        diff: PerspectiveDiff,
    ) -> Result<(PerspectiveDiff, RetractionEffects), AnyError> {
        let _persisting = self
            .persist_lock
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        let effects = self.retraction_effects(&diff.additions)?;
        // A link in the store's own metadata vocabulary is never stored
        // (`refuse_link_metadata`): skipped here as policy, like a `Local`
        // link or one a tombstone covers. Anything else that fails is the
        // store failing, and goes back to the link language, so it does not
        // move its revision past a diff that was not stored (p-diff-sync
        // `confirm_revision`) and the diff comes again. A replay is
        // idempotent: reifier ids are deterministic.
        let storable = |kind: &str, link: &LinkExpression| {
            let refused = is_link_metadata(link.data.predicate.as_deref().unwrap_or(""));
            if refused {
                log::warn!(
                    "Dropping remote {kind} in the store's metadata vocabulary: {} -[{}]-> {}",
                    link.data.source,
                    link.data.predicate.as_deref().unwrap_or(""),
                    link.data.target
                );
            }
            !refused
        };
        // Only a write that changed the links held counts: the room sends an
        // agent's own commit back, and that write changes nothing.
        let changed = std::cell::Cell::new(0);
        let applied = |write: RemoteWrite| {
            changed.set(changed.get() + usize::from(write == RemoteWrite::Changed));
            write != RemoteWrite::Local
        };
        // A tombstone ends only a Shared link (`monotonic::ends`), so its
        // removals need no Local check; `fold_into` publishes them.
        let mut retracted = 0;
        for link in &effects.retracted {
            retracted += usize::from(self.remote_write(|| {
                self.sparql_store
                    .remove_link(&LinkExpression::from(link.clone()))
            })?);
        }
        let mut removals = Vec::new();
        for link in diff.removals {
            if storable("removal", &link)
                && applied(self.remote_write(|| self.sparql_store.remove_remote_link(&link))?)
            {
                removals.push(link);
            }
        }
        let removed = changed.replace(0);
        let mut additions = Vec::new();
        for link in diff.additions {
            if !effects.covers(&link)
                && storable("addition", &link)
                && applied(self.remote_write(|| self.sparql_store.add_remote_link(&link))?)
            {
                additions.push(link);
            }
        }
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

    fn remote_write<T>(&self, write: impl FnOnce() -> Result<T, AnyError>) -> Result<T, AnyError> {
        #[cfg(test)]
        induced_store_failure(&self.uuid)?;
        write()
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
