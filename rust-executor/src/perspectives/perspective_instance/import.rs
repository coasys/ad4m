//! Bulk-import of a perspective-export file straight into the SPARQL store:
//! the path `runtime.importData {type:"perspective"}` takes. Unlike the
//! neighbourhood sync and the normal write path, an import sends no link to
//! the link language and publishes no per-link diff or Prolog update — the
//! store gains the file's links in one commit, then anything that derived
//! state from the old graph is told to re-check once.

use std::path::Path;
use std::sync::atomic::Ordering;
use std::sync::Arc;

use anyhow::Error;

use super::{notification_pool_name, ChangedPredicates, PerspectiveInstance};
use crate::identity::resolver::{ImportSigners, Resolver};
use crate::perspectives::sparql_store::{import_file_signers, LinkImportStats};
use crate::prolog_service::{get_prolog_service, PrologMode, PROLOG_MODE};

impl PerspectiveInstance {
    /// Load `path` — the shape `runtime.exportData {type:"perspective"}`
    /// writes — into this perspective's store, returning the counts
    /// [`SparqlStore::import_links_file`] reports. An import adds links
    /// that are new to the perspective, in one commit; a file the store
    /// refuses commits nothing. The store holds its writer lock for the
    /// whole load: a concurrent `add_link` waits, and nothing sees a
    /// half-imported graph on the write side (reads use snapshots and see
    /// the load once committed).
    ///
    /// The import publishes nothing to the link language. In a
    /// neighbourhood perspective the imported Shared links sit in the
    /// store like links written while offline. A load that wrote links
    /// bumps the fallback generation, so the next sync
    /// (`ensure_public_links_are_shared`) publishes the Shared ones peers
    /// lack. Local links never leave the store.
    ///
    /// The file's signers are read first ([`Resolver::read_import_signers`]),
    /// so a link is judged by its signer's log as a written or synced one is.
    /// That costs one more pass over the file and, under no lock, one key
    /// index call per signer the key map does not know.
    ///
    /// A task of its own runs the load and everything after it: the RPC that
    /// asked may be cancelled (the socket drops the handler's future), and a
    /// committed import must still clear the caches and queue its checks.
    pub(crate) async fn import_links_file(&self, path: &Path) -> Result<LinkImportStats, Error> {
        let this = self.clone();
        let path = path.to_path_buf();
        // Taken here: a test's resolver is local to the calling task.
        let resolver = crate::identity::current_resolver();
        crate::rt::spawn(async move { this.import_and_refresh(&path, resolver).await })
            .await
            .map_err(|e| anyhow::anyhow!("import task join: {}", e))?
    }

    async fn import_and_refresh(
        &self,
        path: &Path,
        resolver: Option<Arc<Resolver>>,
    ) -> Result<LinkImportStats, Error> {
        // Before any lock: reading a signer's log may wait on the key index.
        let signers = match resolver {
            Some(resolver) => {
                let file = path.to_path_buf();
                let pairs = crate::rt::spawn_blocking(move || import_file_signers(&file))
                    .await
                    .map_err(|e| anyhow::anyhow!("import task join: {}", e))??;
                resolver.read_import_signers(&pairs).await
            }
            None => ImportSigners::default(),
        };
        let this = self.clone();
        let path = path.to_path_buf();
        let stats = crate::rt::spawn_blocking(move || {
            // `persist_lock` first, as `persist_link_diff` takes it: a diff's tombstone
            // effects and `commit_batch_if`'s expectations are read and written under it,
            // and the load must land before or after them, never between.
            let _persisting = this
                .persist_lock
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            let stats = this.sparql_store.import_links_file(&path, &signers)?;
            // In the write itself, with no await after the store write: a shape cached
            // from the old graph must not outlive the load.
            this.clear_shape_cache();
            Ok::<_, Error>(stats)
        })
        .await
        .map_err(|e| anyhow::anyhow!("import task join: {}", e))??;

        if stats.imported > 0 {
            // No pending row is written, and the counters do not split Shared
            // from Local (a missing status imports as Shared). An idle
            // fallback would keep the last compare and never publish them.
            // Inbound sync is not this path: those links are already remote.
            // The ordinary write path commits, so its Shared links are queued.
            // The boot-time rusqlite migration and `sync_existing_links_to_sparql`
            // run on a new instance, before any compare.
            self.fallback_generation.fetch_add(1, Ordering::AcqRel);
        }

        // The load wrote no diff, so nothing downstream knows the graph
        // changed. Invalidate first — every cached or pooled view of the
        // old graph must be stale before a re-check runs against it —
        // then raise the checks.
        //
        // Prolog engines must see the imported links on their next query,
        // but replaying the file's links as a diff would cost what the
        // import was built to avoid. Simple mode marks its engines dirty
        // for the lazy reload; SdnaOnly already compares SDNA links on
        // every query; Pooled drops the pools so the next query's ensure
        // step rebuilds them from the store. The SHACL shapes were
        // flushed with the load itself (`clear_shape_cache`).
        self.mark_prolog_engine_dirty().await;
        // The store is committed: a failed pool removal must not skip the
        // checks below, so its error is held until they are raised.
        let mut pools = Ok(());
        if PROLOG_MODE == PrologMode::Pooled {
            let service = get_prolog_service().await;
            let uuid = self.uuid.clone();
            for pool in [uuid.clone(), notification_pool_name(&uuid)] {
                if let Err(e) = service._remove_perspective_pool(pool).await {
                    pools = pools.and(Err(e));
                }
            }
        }

        // Mark every predicate changed so the next subscription pass
        // re-checks all live queries against the new graph rather than
        // matching against a diff that never ran, and queue the
        // subscription and notification checks.
        *self.changed_predicates.lock().await = ChangedPredicates::CheckAll;
        self.trigger_subscription_check
            .store(true, Ordering::Release);
        self.request_notification_check();

        pools.map_err(|e| {
            anyhow::anyhow!(
                "imported {} links, but a Prolog pool of the old graph was not dropped: {}",
                stats.imported,
                e
            )
        })?;
        Ok(stats)
    }
}
