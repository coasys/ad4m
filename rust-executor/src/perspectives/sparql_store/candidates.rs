//! The lists of the scope index, read as the dataset of a caller holds them.
//!
//! The scope index ([`crate::perspectives::scope_index`]) lists the members of a class that the
//! admitted links of the shared store make: the subjects of the class's flag link, by the time of
//! their earliest flag link, in the class (`Scope::Class`) and under each parent
//! (`Scope::Under`). A caller's dataset can hold more links: the caller's private store (its
//! `Local` links, [`SparqlStore::view_private`]) and, when the read includes them, the
//! unadmitted links of the shared store ([`SparqlStore::with_unadmitted`]).
//!
//! # Members the index does not list
//!
//! These other links only add to the dataset, so they cannot take a member out of a scope. They
//! can add a member (a flag link, or a link from the parent with the scope's relation) and make a
//! member's earliest flag time earlier (a flag link). The unindexed nodes are the nodes such
//! links name: the subjects of their flag links of the class, and the nodes their links from each
//! scope's parent with that scope's relation point at ([`SparqlStore::unindexed_ends`]). They are
//! read from those links alone; another agent's private store is never read. Every other member
//! of the dataset has the place the index gives it.
//!
//! The caller places the unindexed nodes with its own query over them alone, [`PLACE_CHUNK`]
//! nodes per read (see [`super::ordered`]): that gives the ones the query selects, with their
//! earliest flag times in the dataset. [`Reader::window`] then reads each scope past the
//! unindexed nodes, drops their entries, and adds the placed members. More than
//! [`MAX_UNINDEXED_NODES`] unindexed nodes, private and unadmitted together, go to SPARQL.
//!
//! # Order and ties
//!
//! The index orders the members of a scope by the millisecond of their time, then by a sequence
//! number. A read takes the entries a page needs and then every entry of the last one's
//! millisecond, so the window ends at the end of a millisecond. An instant that holds more than
//! [`MAX_TIE_READ`] entries past the window goes to SPARQL. A class with a member whose time is
//! not a whole millisecond (or not a time at all) goes to SPARQL: the index orders by the
//! millisecond, SPARQL by the instant.
//!
//! # Guards
//!
//! A read is exact only when the index agrees with the quads it reads. [`Guard`] reads the rule
//! epoch of the index and the write generation of the store before the reads, and again after
//! the caller's query ran.

use super::{EvalStop, SparqlStore};
use crate::perspectives::scope_index::writer::ClassRule;
use crate::perspectives::scope_index::{MemberKey, Scope};
use anyhow::Error;
use std::collections::{HashMap, HashSet};

/// The most a page read takes beyond the entries it asked for (the page's `offset` and `limit`)
/// while a filter of the query drops candidates, and the largest `limit` it serves. Past that,
/// the query runs without the index.
pub(crate) const MAX_SCAN: usize = 20_000;

/// The largest `offset` the index serves. An index read with an offset scans the skipped
/// entries, so its cost grows with the offset. Up to this bound that scan is still far cheaper
/// than SPARQL; past it the query goes to SPARQL, which costs the same at any offset.
pub(crate) const MAX_INDEX_OFFSET: usize = 1000;

/// The most entries one millisecond may add past the window.
pub(crate) const MAX_TIE_READ: usize = 10_000;

/// The most unindexed nodes (of private links and of unadmitted links together) a read places
/// by a query of their own.
pub(crate) const MAX_UNINDEXED_NODES: usize = 20_000;

/// The unindexed nodes one placing query binds. The store's join planner estimates a `VALUES`
/// block by its rows and a pattern with a bound subject and predicate
/// (`<parent> <relation> ?member`) at 10, and starts from the smallest: below 10 rows the read
/// starts from the nodes and costs tens of microseconds per node; from 10 rows on it may start
/// from the parent and scan its whole scope in every read.
pub(crate) const PLACE_CHUNK: usize = 8;

/// The most entries a scope read reserves room for before it reads: a larger window grows the
/// list as it reads.
const MAX_RESERVE: usize = 1024;

/// When set, a scope read cancels its query's stop after 128 entries, as a caller that gives up
/// during a long scan does.
#[cfg(test)]
pub(crate) static CANCEL_SCAN: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// The rule of the ready class whose flag link is `<predicate> <value>`, when the index can
/// answer a read of it on `store`'s dataset: the dataset holds the shared store (the index lists
/// its links), and no member of the class has a time that is not a whole millisecond.
pub(crate) fn flag_rule(
    store: &SparqlStore,
    predicate: &str,
    value: &str,
) -> Result<Option<ClassRule>, Error> {
    if store.reads_private_only() {
        return Ok(None);
    }
    let Some(rule) = store
        .scope_index
        .ready_rules()
        .into_iter()
        .find(|rule| rule.flag_predicate == predicate && rule.flag_value == value)
    else {
        return Ok(None);
    };
    let noncanonical = store.scope_reader().noncanonical(&rule.class)?;
    if noncanonical != 0 {
        if store.scope_index_first_noncanonical(&rule) {
            log::warn!(
                "Scope index: class '{}' has {noncanonical} member(s) whose flag timestamp is \
                 not in the executor's form; its queries use the SPARQL path",
                rule.class
            );
        }
        return Ok(None);
    }
    Ok(Some(rule))
}

/// What a read of the index checks again after the caller's query ran: no rule was installed
/// and no write to the store landed.
pub(crate) struct Guard {
    epoch: u64,
    generation: u64,
}

/// What [`Guard::check`] found.
pub(crate) enum Check {
    /// What the read saw still holds.
    Holds,
    /// A write landed or is in flight: the read can be made again.
    Written,
    /// A rule was installed (even one replaced and installed again): the read is not repeated.
    Changed,
}

impl Guard {
    /// The guard of a read that starts now, or `None` when the index is off. Installing a rule
    /// (and building it) raises the epoch and not the write generation. Every index write raises
    /// the generation before the writer lock is released; a clear raises it before it empties
    /// the index, after it marks every class not ready.
    pub(crate) fn open(store: &SparqlStore) -> Option<Self> {
        Some(Guard {
            epoch: store.scope_index_epoch()?,
            generation: store.write_generation(),
        })
    }

    pub(crate) fn check(&self, store: &SparqlStore) -> Result<Check, Error> {
        if store.scope_index_epoch() != Some(self.epoch) {
            return Ok(Check::Changed);
        }
        Ok(
            if store.settled_write_generation()? == Some(self.generation) {
                Check::Holds
            } else {
                Check::Written
            },
        )
    }
}

/// The candidates of a page: every member of the scopes that comes up to the window's last
/// millisecond in the order asked, that millisecond included. `complete` when that is every
/// member of the scopes.
pub(crate) struct Window {
    pub names: Vec<String>,
    pub complete: bool,
}

/// The scopes of one class in a caller's dataset, with the nodes the index does not place.
pub(crate) struct Reader<'a> {
    store: &'a SparqlStore,
    scopes: Vec<Scope>,
    unindexed: HashSet<String>,
}

impl<'a> Reader<'a> {
    /// The reader of `scopes` (all of `rule`'s class) on `store`'s dataset, or `None` when the
    /// links the index does not list name more than [`MAX_UNINDEXED_NODES`] nodes.
    pub(crate) fn open(
        store: &'a SparqlStore,
        rule: &ClassRule,
        scopes: Vec<Scope>,
    ) -> Result<Option<Self>, Error> {
        let mut unindexed = HashSet::new();
        if !store.unindexed_ends(
            None,
            &rule.flag_predicate,
            Some(&rule.flag_value),
            MAX_UNINDEXED_NODES,
            &mut unindexed,
        )? {
            return Ok(None);
        }
        for scope in &scopes {
            if let Scope::Under {
                parent, relation, ..
            } = scope
            {
                if !store.unindexed_ends(
                    Some(parent),
                    relation,
                    None,
                    MAX_UNINDEXED_NODES,
                    &mut unindexed,
                )? {
                    return Ok(None);
                }
            }
        }
        Ok(Some(Reader {
            store,
            scopes,
            unindexed,
        }))
    }

    /// The nodes whose place the index does not give (see the module documentation).
    pub(crate) fn unindexed(&self) -> &HashSet<String> {
        &self.unindexed
    }

    /// The members of the scopes that come first in the order asked: at least `need` of them
    /// (fewer when the scopes hold fewer), and every one in the millisecond of the last.
    /// `placed` are the unindexed nodes the query selects, with their times in the dataset.
    /// `None` when a millisecond holds more than [`MAX_TIE_READ`] entries past the window.
    pub(crate) fn window(
        &self,
        stop: &EvalStop,
        newest_first: bool,
        need: usize,
        placed: &[(String, u64)],
    ) -> Result<Option<Window>, Error> {
        // An unindexed node's entry gives way to its place in the dataset, so each scope is read
        // past them.
        let read_need = need.saturating_add(self.unindexed.len());
        let mut found: HashMap<String, u64> = HashMap::new();
        // The millisecond every scope read up to: a member past it may be missing from a list.
        let mut bound: Option<u64> = None;
        for scope in &self.scopes {
            if let Some(err) = stop.stopped_err("query") {
                return Err(err);
            }
            let Some((entries, reached)) = self.read_scope(stop, scope, newest_first, read_need)?
            else {
                return Ok(None);
            };
            if let Some(time) = reached {
                bound = Some(match bound {
                    None => time,
                    Some(have) if newest_first => have.max(time),
                    Some(have) => have.min(time),
                });
            }
            found.extend(
                entries
                    .into_iter()
                    .filter(|(id, _)| !self.unindexed.contains(id))
                    .map(|(id, key)| (id, key.t_ms())),
            );
        }
        found.extend(placed.iter().cloned());
        let reaches = |time: u64| match bound {
            None => true,
            Some(bound) if newest_first => time >= bound,
            Some(bound) => time <= bound,
        };
        Ok(Some(Window {
            complete: bound.is_none(),
            names: found
                .into_iter()
                .filter(|(_, time)| reaches(*time))
                .map(|(name, _)| name)
                .collect(),
        }))
    }

    /// The number of members of the one scope in the dataset: the scope's counter, and the
    /// placed members it does not list. `placed` are the unindexed nodes the query selects.
    /// `None` for a union of scopes.
    pub(crate) fn count(&self, placed: &[String]) -> Result<Option<usize>, Error> {
        let [scope] = self.scopes.as_slice() else {
            return Ok(None);
        };
        let reader = self.store.scope_reader();
        let mut total = reader.count(scope)?.max(0) as usize;
        for id in placed {
            total += !reader.contains(scope, id)? as usize;
        }
        Ok(Some(total))
    }

    /// The first `need` entries of `scope` in the order asked, plus every later entry in the
    /// last one's millisecond, and that millisecond when entries are left past it (`None`: the
    /// scope was read whole). `None` when that millisecond holds more than [`MAX_TIE_READ`]
    /// entries past `need`.
    #[allow(clippy::type_complexity)]
    fn read_scope(
        &self,
        stop: &EvalStop,
        scope: &Scope,
        newest_first: bool,
        need: usize,
    ) -> Result<Option<(Vec<(String, MemberKey)>, Option<u64>)>, Error> {
        let reader = self.store.scope_reader();
        // `need` comes from the caller's limit: reserve for a page, not for it.
        let mut out: Vec<(String, MemberKey)> = Vec::with_capacity(need.min(MAX_RESERVE));
        for item in reader.entries(scope.id(), None, None, newest_first) {
            if out.len().is_multiple_of(128) {
                #[cfg(test)]
                if out.len() == 128 && CANCEL_SCAN.swap(false, std::sync::atomic::Ordering::SeqCst)
                {
                    stop.cancel();
                }
                if let Some(err) = stop.stopped_err("query") {
                    return Err(err);
                }
            }
            let (member, key) = item?;
            if out.len() >= need {
                let boundary = out.last().map(|(_, k)| k.t_ms());
                if boundary != Some(key.t_ms()) {
                    return Ok(Some((out, boundary)));
                }
                if out.len() >= need.saturating_add(MAX_TIE_READ) {
                    return Ok(None);
                }
            }
            out.push((member, key));
        }
        Ok(Some((out, None)))
    }
}
