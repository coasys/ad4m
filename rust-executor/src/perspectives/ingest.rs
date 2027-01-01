//! What a link language's diff may change in this perspective (#1146).
//!
//! A diff from a neighbourhood is untrusted: the link language does not bind
//! `LinkExpression.author` to whoever committed it. `diff_from_link_language`
//! passes every diff through [`retain_ingestible`] and then writes it with
//! [`SparqlStore::apply_remote_diff`] — one transaction per diff, so a store
//! failure mid-diff stores none of it and the link language's redelivery
//! applies it whole — and decorates and publishes only what the write
//! applied, so no reader (model_query, Prolog, raw SPARQL, `query_links`,
//! flows) sees what is dropped:
//!
//! ```text
//! link language ─► dedup ─► retain_ingestible ─► apply_remote_diff ─► prolog / pubsub
//!                           └ addition: verdict   └ addition: author's private
//!                             not `invalid`         store holds it as Local;
//!                                                   removal: shared store does
//!                                                   not hold it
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
    /// Write a link language's diff under `persist_lock`, in one store
    /// transaction (`SparqlStore::apply_remote_diff`): the links the diff's
    /// tombstones end, then its removals, then its additions, skipping every
    /// link whose statement the author's private store holds as `Local`
    /// (#1146). Counts the links it added and removed
    /// (`metrics::record_link_writes`) and returns what was applied plus what
    /// the diff's `ad4m://retracted` tombstones did
    /// (`monotonic::RetractionEffects`): the links they end are removed, and
    /// additions they cover are not written. A write that fails, or a store
    /// read that cannot be answered, fails the whole diff (an `Err`) and
    /// keeps none of it: the link language does not confirm it and delivers
    /// it again, to a store the failed call did not change.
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
        // A tombstone ends only a Shared link (`monotonic::ends`), so its
        // removals need no Local check; `fold_into` publishes them.
        let retracted: Vec<LinkExpression> = effects
            .retracted
            .iter()
            .cloned()
            .map(LinkExpression::from)
            .collect();
        let removals: Vec<LinkExpression> = diff
            .removals
            .into_iter()
            .filter(|link| storable("removal", link))
            .collect();
        let additions: Vec<LinkExpression> = diff
            .additions
            .into_iter()
            .filter(|link| !effects.covers(link) && storable("addition", link))
            .collect();
        let (retracted_len, removals_len) = (retracted.len(), removals.len());
        let outcomes = self.remote_write(|| {
            self.sparql_store
                .apply_remote_diff(&retracted, &removals, &additions)
        })?;
        // Only a write that changed the links held counts: the room sends an
        // agent's own commit back, and that write changes nothing.
        let changed = |writes: &[RemoteWrite]| {
            writes
                .iter()
                .filter(|write| **write == RemoteWrite::Changed)
                .count()
        };
        let (retracted_w, writes) = outcomes.split_at(retracted_len);
        let (removal_w, addition_w) = writes.split_at(removals_len);
        // Synced links count like a local write, for no caller: the
        // perspective's added/removed counters, no user's.
        crate::metrics::record_link_writes(
            &self.metrics,
            changed(addition_w),
            changed(removal_w) + changed(retracted_w),
        );
        let applied = PerspectiveDiff {
            additions: additions
                .into_iter()
                .zip(addition_w)
                .filter(|(_, write)| **write != RemoteWrite::Local)
                .map(|(link, _)| link)
                .collect(),
            removals: removals
                .into_iter()
                .zip(removal_w)
                .filter(|(_, write)| **write != RemoteWrite::Local)
                .map(|(link, _)| link)
                .collect(),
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
    use crate::perspectives::perspective_instance::PerspectiveInstance;
    use crate::types::{
        DecoratedLinkExpression, Link, LinkExpression, LinkStatus, PerspectiveDiff,
    };
    use std::sync::mpsc;
    use std::time::Duration;

    fn signed(signer: &TestSigner, source: &str, predicate: &str, target: &str) -> LinkExpression {
        let mut link = LinkExpression::from(signer.sign(Link {
            source: source.to_string(),
            predicate: Some(predicate.to_string()),
            target: target.to_string(),
        }));
        link.status = Some(LinkStatus::Shared);
        link
    }

    /// `link`'s author ending it: the retraction names the link's signature.
    fn retraction_of(signer: &TestSigner, link: &LinkExpression) -> LinkExpression {
        let tombstone = crate::perspectives::monotonic::retraction_for(link).expect("tombstone");
        let mut tombstone = LinkExpression::from(signer.sign(tombstone.normalize()));
        tombstone.status = Some(LinkStatus::Shared);
        tombstone
    }

    fn present(p: &PerspectiveInstance, link: &LinkExpression) -> bool {
        p.sparql_store
            .get_link(
                &crate::perspectives::sparql_store::EvalStop::none(),
                &link.data.source,
                link.data.predicate.as_deref(),
                &link.data.target,
                &link.author,
                &link.timestamp,
            )
            .expect("get_link")
            .is_some()
    }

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

    /// A remote diff whose store write fails partway stores none of it: the
    /// whole diff is one transaction, so the link language's redelivery (its
    /// revision was not confirmed) applies it whole then — tombstone, the
    /// link it ended and every other link — and every event goes out with
    /// that write. A removal committed before the failure would be lost for
    /// good instead: the publish was skipped, and the retry cannot re-derive
    /// a `LinkRemoved` from a link that is already gone.
    #[tokio::test(flavor = "multi_thread")]
    async fn a_failing_remote_diff_loses_no_retraction_event() {
        let (perspective, _, _) = setup_perspective_no_llm(&[]).await;
        let alice = TestSigner::generate();
        // A Shared link under a retractable predicate, stored as a peer's diff.
        let vote = signed(
            &alice,
            "ad4m://flow/proposal/p1",
            "ad4m://acceptedBy",
            &alice.did,
        );
        perspective
            .diff_from_link_language(PerspectiveDiff::from_additions(vec![vote.clone()]))
            .await
            .expect("the vote is stored");

        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();

        // The tombstone's removal of the vote is the diff's first write; the
        // next link's write fails — the mid-diff store failure this guards.
        let tombstone = retraction_of(&alice, &vote);
        let other = signed(&alice, "test://s", "test://p", "test://t");
        let diff = || PerspectiveDiff::from_additions(vec![tombstone.clone(), other.clone()]);
        *crate::perspectives::sparql_store::FAIL_REMOTE_TX_AFTER
            .lock()
            .unwrap() = Some(1);
        let failed = perspective.diff_from_link_language(diff()).await;
        *crate::perspectives::sparql_store::FAIL_REMOTE_TX_AFTER
            .lock()
            .unwrap() = None;
        assert!(
            failed.is_err(),
            "the store failure reaches the link language"
        );
        assert!(present(&perspective, &vote), "the rollback keeps the vote");
        assert!(!present(&perspective, &tombstone));
        assert!(!present(&perspective, &other));

        perspective
            .diff_from_link_language(diff())
            .await
            .expect("the redelivery applies the diff whole");
        assert!(!present(&perspective, &vote), "the tombstone ends the vote");
        assert!(present(&perspective, &tombstone));
        assert!(present(&perspective, &other));

        let mut removed = Vec::new();
        while let Ok(event) = events.try_recv() {
            if event.topic == crate::events::Topic::LinkRemoved
                && event.perspective.as_deref() == Some(perspective.uuid.as_str())
            {
                removed.push(
                    serde_json::from_value::<DecoratedLinkExpression>(
                        event.payload["link"].clone(),
                    )
                    .expect("a link event"),
                );
            }
        }
        assert!(
            removed
                .iter()
                .any(|l| l.proof.signature == vote.proof.signature),
            "the vote's LinkRemoved goes out when the diff stores for real"
        );
    }
}
