//! The web executor's durable links (phase A3).
//!
//! On wasm32 a perspective's Oxigraph store is in memory: a Worker restart (a page reload)
//! would bring the perspective back from SQLite without a single link. So every link write
//! that reaches the store is also written to SQLite's `link` table, one transaction per write
//! ([`mirror`]), and a booting executor rebuilds each perspective's store from those rows
//! ([`restore`]). The rows are the durable copy; Oxigraph is the index rebuilt from them.
//!
//! A row keeps what the store needs to judge the link again as it did: the signed
//! expression, its status, the proof's anchor, and whether the write signed it (`own`).
//! What the store derived beyond that (the person, a wire target, a later re-check's verdict)
//! is derived again after the rebuild, as for a link that has just arrived.
//!
//! On native builds the store is RocksDB on disk and is its own durable copy: [`mirror`] does
//! nothing and [`restore`] is not called.

use crate::perspectives::sparql_store::SparqlStore;
use crate::types::LinkExpression;

/// Write one store write's links to the perspective's rows: `removals` deleted, `additions`
/// written (replacing a row of the same link). A failure is logged: the store already holds
/// the write, and the next write of the same link writes its row again.
pub fn mirror(perspective_uuid: &str, removals: &[LinkExpression], additions: &[LinkExpression], own: bool) {
    #[cfg(target_arch = "wasm32")]
    {
        if removals.is_empty() && additions.is_empty() {
            return;
        }
        if let Err(e) = crate::db_backend::db_backend().apply_link_rows(
            perspective_uuid,
            removals,
            additions,
            own,
        ) {
            log::error!(
                "Links of perspective {} not written to SQLite ({} removed, {} added); they are lost at the next restart: {}",
                perspective_uuid,
                removals.len(),
                additions.len(),
                e
            );
        }
    }
    #[cfg(not(target_arch = "wasm32"))]
    let _ = (perspective_uuid, removals, additions, own);
}

/// Rebuild `store` from the perspective's rows; answers how many links it read.
pub fn restore(perspective_uuid: &str, store: &SparqlStore) -> Result<usize, anyhow::Error> {
    let rows = crate::db_backend::db_backend().get_link_rows(perspective_uuid)?;
    let count = rows.len();
    store.reload_rows(rows)?;
    Ok(count)
}

/// Drop every row of a perspective (it was removed, or its store was replaced wholesale).
pub fn forget(perspective_uuid: &str) {
    if let Err(e) = crate::db_backend::db_backend().delete_all_links_for_perspective(perspective_uuid) {
        log::error!("Link rows of perspective {} not deleted: {}", perspective_uuid, e);
    }
}
