//! The web executor's durable links (phase A3).
//!
//! On wasm32 a perspective's Oxigraph store is in memory: a Worker restart (a page reload)
//! would bring the perspective back from SQLite without a single link. So every link write
//! that lands in the store is also written to SQLite's `link` table, one transaction per write
//! ([`mirror`]), and a booting executor rebuilds each perspective's store from those rows
//! ([`restore`]). The rows are the durable copy; Oxigraph is the index rebuilt from them.
//!
//! A row holds the link as the store kept it ([`SparqlStore::kept_link`]): the proof the
//! store accepted (a resubmission with another proof does not replace a kept one), the signed
//! target bytes, the status, the proof's anchor, and whether the write that stored that proof
//! signed it (`own`, never downgraded by a later write of the same proof). A row is keyed on
//! the target as the store normalises it, so a removal by any spelling of the target finds
//! it. The verdict is not stored: the rebuild judges the kept proof again with the same `own`,
//! as for a link that has just arrived, so it can differ from the live one when what the
//! verdict reads (the signer's log, the fresh-head window) changed in between.
//!
//! A row write that fails is returned to the caller and latched: the next
//! [`crate::web::db::flush`] (the host's `files.flush`, which `terminate` runs) reports it,
//! once. Before it returns, the perspective's live store is rebuilt from its committed rows
//! ([`restore`]), so the failed write is undone in memory too and reads, Prolog, live queries
//! and the neighbourhood (which the caller skips on the error) all agree with the rows. Only
//! when that rebuild fails too does the live store keep the write until the next restart.
//!
//! On native builds the store is RocksDB on disk and is its own durable copy: [`mirror`] does
//! nothing and [`restore`] is not called.

use crate::perspectives::sparql_store::SparqlStore;
use crate::types::LinkExpression;

#[cfg(target_arch = "wasm32")]
thread_local! {
    /// The first row write that failed since the last flush reported one.
    static FIRST_ERROR: std::cell::RefCell<Option<String>> = const { std::cell::RefCell::new(None) };
}

/// The first latched row-write failure, taken (each is reported once).
pub fn take_error() -> Option<String> {
    #[cfg(target_arch = "wasm32")]
    {
        FIRST_ERROR.with(|e| e.borrow_mut().take())
    }
    #[cfg(not(target_arch = "wasm32"))]
    None
}

#[cfg(target_arch = "wasm32")]
fn latched<T>(
    perspective_uuid: &str,
    store: &SparqlStore,
    what: &str,
    result: Result<T, anyhow::Error>,
) -> Result<T, anyhow::Error> {
    result.map_err(|e| {
        // The store already took the write; put it back to the committed rows so it serves
        // what a restart would, and the caller's early return leaves nothing half-published.
        let rolled_back = match restore(perspective_uuid, store) {
            Ok(_) => "the live store was rolled back to the stored rows".to_string(),
            Err(r) => format!(
                "rolling the live store back to the stored rows also failed, so it holds the write until the next restart: {r}"
            ),
        };
        let text = format!(
            "links of perspective {perspective_uuid} not written to SQLite ({what}); {rolled_back}: {e}"
        );
        log::error!("{text}");
        FIRST_ERROR.with(|first| {
            first.borrow_mut().get_or_insert_with(|| text.clone());
        });
        anyhow::anyhow!(text)
    })
}

/// The row of `link` as `store` keeps it; `None` when the store does not hold it.
#[cfg(target_arch = "wasm32")]
fn row(
    store: &SparqlStore,
    link: &LinkExpression,
    own: bool,
) -> Result<Option<crate::db::LinkRow>, anyhow::Error> {
    Ok(store.kept_link(link)?.map(|kept| crate::db::LinkRow {
        target_key: crate::perspectives::sparql_store::canonical_target(&kept.data.target),
        // `own` belongs to the proof this write signed; a kept older proof is not it.
        own: own && kept.proof == link.proof,
        link: kept,
    }))
}

#[cfg(target_arch = "wasm32")]
fn key(link: &LinkExpression) -> crate::db::LinkRowKey {
    crate::db::LinkRowKey {
        source: link.data.source.clone(),
        predicate: link.data.predicate.clone().unwrap_or_default(),
        target_key: crate::perspectives::sparql_store::canonical_target(&link.data.target),
        author: link.author.clone(),
        timestamp: link.timestamp.clone(),
    }
}

/// Write one store write to the perspective's rows, after `store` committed it: `removals`
/// deleted, `additions` written as `store` now keeps them (replacing the row of the same
/// link). `own`: as the store write took it. A failure rolls `store` back to the stored rows
/// and is returned and latched for [`crate::web::db::flush`].
pub fn mirror(
    perspective_uuid: &str,
    store: &SparqlStore,
    removals: &[LinkExpression],
    additions: &[LinkExpression],
    own: bool,
) -> Result<(), anyhow::Error> {
    #[cfg(target_arch = "wasm32")]
    {
        if removals.is_empty() && additions.is_empty() {
            return Ok(());
        }
        let what = format!("{} removed, {} added", removals.len(), additions.len());
        let result = (|| {
            let keys: Vec<_> = removals.iter().map(key).collect();
            let mut rows = Vec::with_capacity(additions.len());
            for link in additions {
                rows.extend(row(store, link, own)?);
            }
            crate::db_backend::db_backend().apply_link_rows(perspective_uuid, &keys, &rows)?;
            Ok(())
        })();
        latched(perspective_uuid, store, &what, result)
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let _ = (perspective_uuid, store, removals, additions, own);
        Ok(())
    }
}

/// Replace every row of the perspective with the links `store` holds (an import), in one
/// transaction, keeping `own` where the stored row has it for the same proof. A failure
/// leaves the rows as they were, rolls `store` back to them, and is returned and latched.
pub fn resync(perspective_uuid: &str, store: &SparqlStore) -> Result<(), anyhow::Error> {
    #[cfg(target_arch = "wasm32")]
    {
        let result = (|| {
            let links = store.get_all_links(&crate::perspectives::sparql_store::EvalStop::none())?;
            let mut rows = Vec::with_capacity(links.len());
            for link in links {
                rows.extend(row(store, &LinkExpression::from(link), false)?);
            }
            crate::db_backend::db_backend().replace_link_rows(perspective_uuid, &rows)?;
            Ok(())
        })();
        latched(perspective_uuid, store, "an import", result)
    }
    #[cfg(not(target_arch = "wasm32"))]
    {
        let _ = (perspective_uuid, store);
        Ok(())
    }
}

/// Rebuild `store` from the perspective's rows; answers how many links it read.
pub fn restore(perspective_uuid: &str, store: &SparqlStore) -> Result<usize, anyhow::Error> {
    let rows = crate::db_backend::db_backend().get_link_rows(perspective_uuid)?;
    let count = rows.len();
    store.reload_rows(rows)?;
    Ok(count)
}

/// Drop every row of a perspective (it was removed).
pub fn forget(perspective_uuid: &str) -> Result<(), anyhow::Error> {
    crate::db_backend::db_backend().delete_all_links_for_perspective(perspective_uuid)?;
    Ok(())
}
