//! The memory stats of one perspective (`perspectives::memory_diagnostics` logs them).

use super::{PerspectiveInstance, SubscribedQuery, TimestampedBatch};
use std::collections::HashMap;

/// Diagnostic stats for a single perspective's memory-relevant data structures.
pub struct PerspectiveMemoryStats {
    pub uuid: String,
    pub name: String,
    pub subscriptions: usize,
    pub sub_result_bytes: usize,
    pub batches: usize,
    pub batch_links: usize,
    pub quad_count: usize,
}

impl PerspectiveInstance {
    /// The subscriptions in `subs`, and the bytes they hold (`last_result` + `query` each).
    fn subscription_totals(subs: &HashMap<String, SubscribedQuery>) -> (usize, usize) {
        let bytes: usize = subs
            .values()
            .map(|q| q.last_result.len() + q.query.len())
            .sum();
        (subs.len(), bytes)
    }

    /// The batches in `bs`, and the links they stage (additions + removals each).
    fn batch_totals(bs: &HashMap<String, TimestampedBatch>) -> (usize, usize) {
        let links: usize = bs
            .values()
            .map(|b| b.diff.additions.len() + b.diff.removals.len())
            .sum();
        (bs.len(), links)
    }

    /// The stats of the totals the caller collected. Reads quad count and name only here, so
    /// the caller's subscription and batch locks are already released.
    fn memory_stats(
        &self,
        subscriptions: usize,
        sub_result_bytes: usize,
        batches: usize,
        batch_links: usize,
    ) -> PerspectiveMemoryStats {
        let quad_count = self.sparql_store.quad_count();
        let name = self.persisted.load().name.clone().unwrap_or_default();
        PerspectiveMemoryStats {
            uuid: self.uuid.clone(),
            name,
            subscriptions,
            sub_result_bytes,
            batches,
            batch_links,
            quad_count,
        }
    }

    /// Return diagnostic stats for this perspective's memory-relevant data structures.
    pub async fn memory_diagnostics(&self) -> PerspectiveMemoryStats {
        let (subscriptions, sub_result_bytes) = {
            let subs = self.subscribed_queries.lock().await;
            Self::subscription_totals(&subs)
        };
        let (batches, batch_links) = {
            let bs = self.batch_store.read().await;
            Self::batch_totals(&bs)
        };
        self.memory_stats(subscriptions, sub_result_bytes, batches, batch_links)
    }

    /// Synchronous version of memory_diagnostics for use from sync contexts
    /// (e.g. when holding the sync PERSPECTIVES RwLock).
    pub fn memory_diagnostics_sync(&self) -> PerspectiveMemoryStats {
        let (subscriptions, sub_result_bytes) = {
            let subs = self.subscribed_queries.blocking_lock();
            Self::subscription_totals(&subs)
        };
        let (batches, batch_links) = {
            let bs = self.batch_store.blocking_read();
            Self::batch_totals(&bs)
        };
        self.memory_stats(subscriptions, sub_result_bytes, batches, batch_links)
    }
}

#[cfg(test)]
mod tests {
    use super::super::tests::{create_link, setup};
    use super::super::*;
    use crate::agent::create_signed_expression;
    /// The async and the blocking diagnostics read the same structures: the
    /// two paths report identical stats, quiescent and with a subscription, a
    /// staged batch and a stored link in place.
    #[tokio::test]
    async fn memory_diagnostics_agrees_between_the_async_and_blocking_paths() {
        let instance = setup().await;
        let fields = |s: &PerspectiveMemoryStats| {
            (
                s.uuid.clone(),
                s.name.clone(),
                s.subscriptions,
                s.sub_result_bytes,
                s.batches,
                s.batch_links,
                s.quad_count,
            )
        };
        let blocking = |i: PerspectiveInstance| async move {
            tokio::task::spawn_blocking(move || i.memory_diagnostics_sync())
                .await
                .unwrap()
        };

        let async_stats = instance.memory_diagnostics().await;
        let sync_stats = blocking(instance.clone()).await;
        assert_eq!(fields(&async_stats), fields(&sync_stats));
        assert_eq!(
            fields(&async_stats),
            (
                instance.uuid.clone(),
                "Test Perspective".to_string(),
                0,
                0,
                0,
                0,
                0
            )
        );

        // One subscription holding bytes, one staged batch of two links, one stored link.
        {
            let mut subs = instance.subscribed_queries.lock().await;
            let mut query = SubscribedQuery::new("SELECT * WHERE {}".into(), "conn".into(), None);
            query.last_result = "a result".into();
            subs.insert("sub".into(), query);
        }
        let link = || LinkExpression {
            author: "did:key:diagnostics".into(),
            timestamp: "2026-01-01T00:00:00.000Z".into(),
            data: create_link(),
            proof: ExpressionProof {
                key: "did:key:diagnostics#key".into(),
                signature: "00".repeat(64),
                anchor: None,
            },
            status: None,
        };
        instance.batch_store.write().await.insert(
            "batch".into(),
            TimestampedBatch {
                diff: PerspectiveDiff {
                    additions: vec![link()],
                    removals: vec![link()],
                },
                updates: Vec::new(),
                reads: Vec::new(),
                created_at: Instant::now(),
            },
        );
        let mut stored: LinkExpression =
            create_signed_expression(create_link(), &AgentContext::main_agent())
                .unwrap()
                .into();
        stored.status = Some(LinkStatus::Shared);
        instance.sparql_store.add_link(&stored).unwrap();
        let quads = instance.sparql_store.quad_count();
        assert!(quads > 0, "a stored link adds quads");

        let async_stats = instance.memory_diagnostics().await;
        let sync_stats = blocking(instance.clone()).await;
        assert_eq!(fields(&async_stats), fields(&sync_stats));
        assert_eq!(
            fields(&async_stats),
            (
                instance.uuid.clone(),
                "Test Perspective".to_string(),
                1,
                "SELECT * WHERE {}".len() + "a result".len(),
                1,
                2,
                quads
            )
        );
    }
}
