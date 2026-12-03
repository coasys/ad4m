//! The read of a page from the ordered index, as both readers of the index use it: the id
//! phase of a model query (`model_query::index_path`) and the SPARQL queries the store answers
//! from the index (`sparql_store::ordered`).

use deno_core::anyhow::Error;

use crate::perspectives::sparql_store::SparqlStore;

/// The largest offset the index serves. A read with an offset scans the entries it skips, so
/// its cost grows with the offset. A query with a larger offset uses SPARQL.
pub(crate) const MAX_INDEX_OFFSET: usize = 1000;

/// The most entries one millisecond may add past the window. See [`with_ties`].
pub(crate) const MAX_TIE_READ: usize = 10_000;

/// The most entries [`with_ties`] reserves room for before it reads: a larger window grows the
/// list as it reads.
const MAX_RESERVE: usize = 1024;

#[cfg(test)]
thread_local! {
    /// Set by a test that wants the SPARQL answer of a store that has an index.
    pub(crate) static INDEX_OFF: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// The state of the index before a page is read. Both are read before the rule is checked,
/// and compared after the reads. Installing a rule (and building it) raises the epoch and not
/// the write generation. Every index write raises the generation before the writer lock is
/// released (see `SparqlStore::settled_write_generation`); a clear raises it before it empties
/// the index, after it marks every class not ready, so a clear the reads can see changes the
/// generation after this.
#[derive(Clone, Copy)]
pub(crate) struct Guard {
    epoch: u64,
    generation: u64,
}

impl Guard {
    /// `None` while the type rules change.
    pub(crate) fn open(store: &SparqlStore) -> Option<Self> {
        #[cfg(test)]
        if INDEX_OFF.with(|off| off.get()) {
            return None;
        }
        let epoch = store.scope_index_epoch()?;
        Some(Guard {
            epoch,
            generation: store.write_generation(),
        })
    }

    /// Whether no write ran and no rule changed since [`Guard::open`].
    pub(crate) fn holds(self, store: &SparqlStore) -> Result<bool, Error> {
        Ok(store.settled_write_generation()? == Some(self.generation)
            && store.scope_index_epoch() == Some(self.epoch))
    }
}

/// The first `need` entries of `entries` (an index list in time order), plus every later entry
/// in the millisecond of the last one. The index orders the entries of one millisecond in its
/// own way, and SPARQL in another: with all of them, the caller can apply the order of the
/// query. `None` when that millisecond holds more than [`MAX_TIE_READ`] entries past `need`.
///
/// Each entry is an IRI and its time in milliseconds.
pub(crate) fn with_ties(
    entries: impl Iterator<Item = Result<(String, u64), Error>>,
    need: usize,
) -> Result<Option<Vec<(String, u64)>>, Error> {
    // `need` comes from the caller's limit: reserve for a page, not for it.
    let mut out: Vec<(String, u64)> = Vec::with_capacity(need.min(MAX_RESERVE));
    for item in entries {
        let (id, t_ms) = item?;
        if out.len() >= need {
            if out.last().map(|(_, t)| *t) != Some(t_ms) {
                break;
            }
            if out.len() >= need.saturating_add(MAX_TIE_READ) {
                return Ok(None);
            }
        }
        out.push((id, t_ms));
    }
    Ok(Some(out))
}
