//! The link scopes: the admitted links of one source and one predicate, in time order.
//!
//! A scope of members ([`super::Scope`]) answers "the newest instances of a class". This
//! index answers "the newest links `<source> <predicate> ?target`", for example the messages
//! of a channel by the time of the link that puts each one there. It needs no class and no
//! type rule.
//!
//! **One entry for each admitted reifier.** The reifier is in the `Shared` links graph or in
//! the `Local` links graph, and its entry is in the scope of that graph. A read of both graphs
//! merges two scopes. A link that is not admitted has no entry.
//!
//! **Key.** `S | scope:16 | t_ms:8 | reifier IRI`, with no value. The key has no sequence
//! number: the reifier IRI is a hash of the link, so the same link gives the same key. A write
//! of an entry that exists changes nothing.
//!
//! **Counts.** `T | scope:16` counts the entries. `T | noncanonical:16` counts the entries
//! whose time the key does not hold exactly (see [`super::parse_timestamp`]). While that count
//! is not 0, a time-ordered read of the scope uses SPARQL.
//!
//! **One commit.** [`set`] runs in the transaction that places the link's quads
//! (`sparql_store::datasets::place`), so the quads and the entry agree.

use deno_core::anyhow::{anyhow, Error};
use oxigraph::store::{Store, Transaction};

use super::{hash16, parse_timestamp, prefix_end, ScopeId};

/// Key prefix of a link entry.
pub(crate) const LINK_ENTRY: u8 = b'S';
/// Key prefix of a link scope's counters.
pub(crate) const LINK_COUNT: u8 = b'T';

/// The admitted links of `source` and `predicate` that one links graph holds.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct LinkScope<'a> {
    /// The `Local` links graph, else the `Shared` links graph.
    pub local: bool,
    pub source: &'a str,
    pub predicate: &'a str,
}

impl LinkScope<'_> {
    fn hash(&self, kind: &str) -> ScopeId {
        let graph = if self.local { "local" } else { "shared" };
        ScopeId(hash16(&[kind, graph, self.source, self.predicate]))
    }

    fn entry_prefix(&self) -> Vec<u8> {
        let mut key = vec![LINK_ENTRY];
        key.extend_from_slice(&self.hash("links").0);
        key
    }

    fn count_key(&self, kind: &str) -> Vec<u8> {
        let mut key = vec![LINK_COUNT];
        key.extend_from_slice(&self.hash(kind).0);
        key
    }

    /// The number of admitted links of the scope.
    pub fn count(&self, store: &Store) -> Result<usize, Error> {
        Ok(store.aux_count(&self.count_key("links"))?.max(0) as usize)
    }

    /// The number of links of the scope whose time the key does not hold exactly.
    pub fn noncanonical(&self, store: &Store) -> Result<i64, Error> {
        Ok(store.aux_count(&self.count_key("links-noncanonical"))?)
    }

    /// The links of the scope as `(reifier, t_ms)`, newest first when `newest_first`.
    pub fn entries<'s>(
        &self,
        store: &'s Store,
        newest_first: bool,
    ) -> impl Iterator<Item = Result<(String, u64), Error>> + 's {
        let prefix = self.entry_prefix();
        store
            .aux_scan(&prefix, &prefix_end(&prefix), newest_first)
            .map(|item| {
                let (key, _) = item?;
                let t_ms = key
                    .get(17..25)
                    .and_then(|b| b.try_into().ok())
                    .map(u64::from_be_bytes)
                    .ok_or_else(|| anyhow!("link index: malformed key"))?;
                let reifier = String::from_utf8(key[25..].to_vec())
                    .map_err(|_| anyhow!("link index: the reifier is not UTF-8"))?;
                Ok((reifier, t_ms))
            })
    }
}

/// Put the reifier `reifier` of a link `<source> <predicate> ?target`, signed at `timestamp`,
/// in the scope of the links graph it is in (`local`: `Some(true)` for the `Local` graph,
/// `Some(false)` for the `Shared` graph), and in no other. `None`: the link is not admitted, or
/// it goes: it has no entry.
pub(crate) fn set(
    tx: &mut Transaction<'_>,
    source: &str,
    predicate: &str,
    reifier: &str,
    timestamp: &str,
    local: Option<bool>,
) -> Result<(), Error> {
    let (t_ms, canonical) = parse_timestamp(timestamp);
    for graph in [false, true] {
        let scope = LinkScope {
            local: graph,
            source,
            predicate,
        };
        let mut key = scope.entry_prefix();
        key.extend_from_slice(&t_ms.to_be_bytes());
        key.extend_from_slice(reifier.as_bytes());
        let wanted = local == Some(graph);
        if wanted == tx.aux_get(&key)?.is_some() {
            continue;
        }
        let step = if wanted {
            tx.aux_put(&key, &[]);
            1
        } else {
            tx.aux_delete(&key);
            -1
        };
        tx.aux_merge_add(&scope.count_key("links"), step);
        if !canonical {
            tx.aux_merge_add(&scope.count_key("links-noncanonical"), step);
        }
    }
    Ok(())
}

/// Remove every entry and count of the link scopes. The caller holds the writer lock.
pub(crate) fn clear_tx(store: &Store, tx: &mut Transaction<'_>) -> Result<(), Error> {
    for prefix in [LINK_ENTRY, LINK_COUNT] {
        for item in store.aux_scan(&[prefix], &[prefix + 1], false) {
            let (key, _) = item?;
            tx.aux_delete(&key);
        }
    }
    Ok(())
}
