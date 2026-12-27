//! The lists of the scope index, read as the dataset of a caller holds them.
//!
//! A caller's dataset is the shared store, with the caller's private store beside it when that
//! holds a link ([`SparqlStore::view_private`]). Each store keeps its own scope index, so the
//! members of a scope in the dataset are the shared list and a private part:
//!
//! - **The shared list** is read in order, a scan of the entries a page needs.
//! - **The private part** is small (one agent's `Local` links) and is read whole, with the time
//!   each of its names has in the dataset: the earlier of the two stores' records of the member.
//!   A name of the private part is left out of the shared list, so it counts once.
//!
//! The private part holds the names that no shared list can give. A member by a `Local`
//! constraint link is in the dataset's class though no shared entry lists it. The link `<X> <R> <m>` may be in
//! one store and the class of `m` in the other, and neither store's `Under` list has `m` then.
//! So the private part of an `Under` scope is every private member of the class and every
//! target of a private `<X> <R>` link, each checked against the links of both stores and the
//! records of both indexes.
//!
//! A read declines (`None`) when it cannot be exact: a store whose index does not agree with its
//! quads, a class whose rows a scoped rebuild of the type index is rewriting
//! ([`Guard::reads_dirty`]), a scope with a time that is not an instant, a private part past [`MAX_PRIVATE`], an
//! instant that holds more than [`MAX_TIE_READ`] entries past the window, and a dataset that
//! reads the links that are not admitted (their evidence is in no index) or the private store
//! alone.

use super::type_index::TypeRules;
use super::{DirtSnapshot, EvalStop, SparqlStore};
use crate::perspectives::scope_index::Scope;
use anyhow::Error;
use oxigraph::model::{GraphNameRef, NamedNode, Term};
use std::collections::{BTreeSet, HashMap, HashSet};
use std::sync::Arc;

/// The most a page read takes beyond the entries it asked for (the page's `offset` and `limit`)
/// while a filter of the query drops candidates, and the largest `limit` it serves. Past that,
/// the query runs without the index.
pub(crate) const MAX_SCAN: usize = 20_000;

/// The most entries one instant may add past the window.
const MAX_TIE_READ: usize = 10_000;

/// The most names a private part holds.
pub(crate) const MAX_PRIVATE: usize = 10_000;

/// The most names a count of several lists reads.
const MAX_COUNT_SCAN: usize = 100_000;

/// A list a query selects from.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) enum Target {
    /// The members of `class`, under `(parent, relation)` when set.
    Members {
        class: String,
        parent: Option<(String, String)>,
    },
    /// The admitted links of `source` with `predicate`; the names are reifiers.
    Links { source: String, predicate: String },
}

impl Target {
    fn scope(&self) -> Scope {
        match self {
            Target::Members {
                class,
                parent: None,
            } => Scope::Class {
                class: class.clone(),
            },
            Target::Members {
                class,
                parent: Some((parent, relation)),
            } => Scope::Under {
                class: class.clone(),
                parent: parent.clone(),
                relation: relation.clone(),
            },
            Target::Links { source, predicate } => Scope::Links {
                source: source.clone(),
                predicate: predicate.clone(),
            },
        }
    }
}

/// The candidates of a page: every name of the targets that comes up to `bound` in the order
/// asked, `bound` included. `complete` when that is every name of the targets.
pub(crate) struct Window {
    pub names: Vec<String>,
    pub complete: bool,
}

/// What a read of the index checks again after it has read: no write to the dataset landed, no
/// rules were installed, the dirt of the type index did not move, and the indexes still agree
/// with the quads. The dataset is the one the reader reads
/// ([`SparqlStore::dataset_generation`]): a write to the private store of another agent does not
/// move it.
pub(crate) struct Guard {
    generation: u64,
    rules: Arc<TypeRules>,
    dirt: DirtSnapshot,
}

/// What [`Guard::check`] found.
pub(crate) enum Check {
    /// What the read saw still holds.
    Holds,
    /// A write to the dataset landed or is in flight: the read can be made again.
    Written,
    /// Rules were installed (even ones replaced and installed again), or an index no longer
    /// agrees with its store: the read is not repeated.
    Changed,
}

impl Guard {
    pub(crate) fn open(store: &SparqlStore) -> Self {
        Guard {
            generation: store.dataset_generation(),
            rules: store.type_rules(),
            dirt: store.type_dirt(),
        }
    }

    /// Whether a class of `targets` has index rows that a rebuild is rewriting. Such a read
    /// runs without the index; a read of any other class keeps it. A scoped rebuild does not
    /// move the generation, so the dirt is the guard's account of it.
    pub(crate) fn reads_dirty(&self, targets: &[Target]) -> bool {
        targets.iter().any(|target| match target {
            Target::Members { class, .. } => self.dirt.stale(class),
            Target::Links { .. } => false,
        })
    }

    /// The rules the guard was opened with.
    pub(crate) fn rules(&self) -> &TypeRules {
        &self.rules
    }

    /// Whether what a read saw since [`Guard::open`] still holds. Every index write raises the
    /// generation before the writer lock is released, and installing rules rebuilds under that
    /// lock and then swaps them.
    pub(crate) fn check(&self, store: &SparqlStore) -> Result<Check, Error> {
        if !Arc::ptr_eq(&self.rules, &store.type_rules())
            || !store.scope_index.is_ready()
            || store
                .view_private()
                .is_some_and(|private| !private.scope_index.is_ready())
        {
            return Ok(Check::Changed);
        }
        // A rebuild started or ended while the read ran: its chunks changed rows the read may
        // have crossed. The read is made again against the dirt as it is then.
        if store.type_dirt() != self.dirt {
            return Ok(Check::Written);
        }
        Ok(
            if store.settled_dataset_generation()? == Some(self.generation) {
                Check::Holds
            } else {
                Check::Written
            },
        )
    }
}

/// The index of the dataset a handle reads.
pub(crate) struct Reader<'a> {
    shared: &'a SparqlStore,
    private: Option<SparqlStore>,
}

impl<'a> Reader<'a> {
    /// The reader of `store`'s dataset, or `None` when the index cannot answer a read of it: the
    /// default graph holds links that are not admitted, or the shared store is left out, or an
    /// index does not agree with its store.
    pub(crate) fn open(store: &'a SparqlStore) -> Option<Self> {
        if store.reads_unadmitted() || store.private_only || !store.scope_index.is_ready() {
            return None;
        }
        let private = store.view_private();
        if private.as_ref().is_some_and(|p| !p.scope_index.is_ready()) {
            return None;
        }
        Some(Reader {
            shared: store,
            private,
        })
    }

    /// The names of the union of `targets` that come first in the order asked: at least `need`
    /// of them (fewer when the targets hold fewer), and every name at the time of the last one.
    /// `None` when the read cannot be exact.
    pub(crate) fn window(
        &self,
        stop: &EvalStop,
        targets: &[Target],
        newest_first: bool,
        need: usize,
    ) -> Result<Option<Window>, Error> {
        let mut found: HashMap<String, u64> = HashMap::new();
        // The last time every target read up to: a name past it may be missing from its list.
        let mut bound: Option<u64> = None;
        for target in targets {
            if !self.instants(target)? {
                return Ok(None);
            }
            let Some(private) = self.private_part(target)? else {
                return Ok(None);
            };
            let skip: HashSet<&str> = private.iter().map(|(name, _)| name.as_str()).collect();
            let entries = self
                .shared
                .scope_reader()
                .entries(&target.scope(), newest_first)
                .filter(|item| {
                    item.as_ref()
                        .map_or(true, |(name, _)| !skip.contains(name.as_str()))
                });
            let Some((list, reached)) = with_ties(stop, entries, need)? else {
                return Ok(None);
            };
            if let Some(time) = reached {
                bound = Some(match bound {
                    None => time,
                    Some(have) if newest_first => have.max(time),
                    Some(have) => have.min(time),
                });
            }
            found.extend(list);
            found.extend(private);
        }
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

    /// The number of names in the union of `targets`. `None` when the read cannot be exact.
    pub(crate) fn count(&self, targets: &[Target]) -> Result<Option<usize>, Error> {
        if let [target] = targets {
            if !self.instants(target)? {
                return Ok(None);
            }
            let Some(private) = self.private_part(target)? else {
                return Ok(None);
            };
            // The shared counter, and the private names no shared entry lists.
            let mut total = self.shared.scope_reader().count(&target.scope())?.max(0) as usize;
            total += private.len() - self.shared_listed(target, &private)?;
            return Ok(Some(total));
        }
        let mut names: HashSet<String> = HashSet::new();
        for target in targets {
            if !self.instants(target)? {
                return Ok(None);
            }
            let Some(private) = self.private_part(target)? else {
                return Ok(None);
            };
            names.extend(private.into_iter().map(|(name, _)| name));
            for item in self.shared.scope_reader().entries(&target.scope(), false) {
                names.insert(item?.0);
                if names.len() > MAX_COUNT_SCAN {
                    return Ok(None);
                }
            }
        }
        Ok(Some(names.len()))
    }

    /// Whether every time of `target`'s list is an instant, in both stores.
    fn instants(&self, target: &Target) -> Result<bool, Error> {
        let scope = target.scope();
        for store in std::iter::once(self.shared).chain(self.private.as_ref()) {
            if store.scope_reader().noncanonical(&scope)? != 0 {
                log::debug!(
                    "Scope index: a time of {scope:?} is not an instant; the query reads the store"
                );
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// How many of `private`'s names the shared list of `target` holds. A member is a point read
    /// of its record; the entries of a link scope are read once for all the names.
    fn shared_listed(&self, target: &Target, private: &[(String, u64)]) -> Result<usize, Error> {
        if private.is_empty() {
            return Ok(0);
        }
        let reader = self.shared.scope_reader();
        match target {
            Target::Members { class, parent } => {
                let mut listed = 0;
                for (name, _) in private {
                    let Some(record) = reader.record(name, class)? else {
                        continue;
                    };
                    listed += match parent {
                        None => true,
                        Some(_) => reader.has_entry(&target.scope(), record.time_ns, name)?,
                    } as usize;
                }
                Ok(listed)
            }
            Target::Links { .. } => {
                let names: HashSet<&str> = private.iter().map(|(name, _)| name.as_str()).collect();
                let mut listed = 0;
                for item in reader.entries(&target.scope(), false) {
                    listed += names.contains(item?.0.as_str()) as usize;
                }
                Ok(listed)
            }
        }
    }

    /// The answer of a private part past [`MAX_PRIVATE`]: the read declines, and the first
    /// decline of each scope of a private store is logged.
    fn over_private_limit(private: &SparqlStore, target: &Target) -> Option<Vec<(String, u64)>> {
        let scope = target.scope();
        if private.scope_index.first_over_private_limit(&scope) {
            log::warn!(
                "Scope index: the private part of {scope:?} holds more than {MAX_PRIVATE} names; queries of this scope by the viewer read the store, not the index"
            );
        }
        None
    }

    /// The names of `target` that the dataset holds through its private store, each with its time
    /// in the dataset (see the module documentation). Empty without a private store. `None` when
    /// the part is past [`MAX_PRIVATE`].
    fn private_part(&self, target: &Target) -> Result<Option<Vec<(String, u64)>>, Error> {
        let Some(private) = &self.private else {
            return Ok(Some(Vec::new()));
        };
        let reader = private.scope_reader();
        match target {
            Target::Links { .. } => {
                let mut out = Vec::new();
                for item in reader.entries(&target.scope(), false) {
                    out.push(item?);
                    if out.len() > MAX_PRIVATE {
                        return Ok(Self::over_private_limit(private, target));
                    }
                }
                Ok(Some(out))
            }
            Target::Members { class, parent } => {
                let mut names: BTreeSet<String> = BTreeSet::new();
                let class_scope = Scope::Class {
                    class: class.clone(),
                };
                for item in reader.entries(&class_scope, false) {
                    names.insert(item?.0);
                    if names.len() > MAX_PRIVATE {
                        return Ok(Self::over_private_limit(private, target));
                    }
                }
                if let Some((x, r)) = parent {
                    let (Ok(x), Ok(r)) = (NamedNode::new(x), NamedNode::new(r)) else {
                        return Ok(Some(Vec::new()));
                    };
                    for quad in private.store.quads_for_pattern(
                        Some(x.as_ref().into()),
                        Some(r.as_ref()),
                        None,
                        Some(GraphNameRef::DefaultGraph),
                    ) {
                        if let Term::NamedNode(m) = quad?.object {
                            names.insert(m.into_string());
                            if names.len() > MAX_PRIVATE {
                                return Ok(Self::over_private_limit(private, target));
                            }
                        }
                    }
                }
                let mut out = Vec::with_capacity(names.len());
                for name in names {
                    if let Some((x, r)) = parent {
                        if !self.links(x, r, &name)? {
                            continue;
                        }
                    }
                    let mut time: Option<u64> = None;
                    for store in [self.shared, private] {
                        if let Some(record) = store.scope_reader().record(&name, class)? {
                            time = Some(time.map_or(record.time_ns, |t| t.min(record.time_ns)));
                        }
                    }
                    if let Some(time) = time {
                        out.push((name, time));
                    }
                }
                Ok(Some(out))
            }
        }
    }

    /// Whether either store's default graph holds the link `<x> <r> <m>`.
    fn links(&self, x: &str, r: &str, m: &str) -> Result<bool, Error> {
        let (Ok(x), Ok(r), Ok(m)) = (NamedNode::new(x), NamedNode::new(r), NamedNode::new(m))
        else {
            return Ok(false);
        };
        for store in std::iter::once(self.shared).chain(self.private.as_ref()) {
            let mut quads = store.store.quads_for_pattern(
                Some(x.as_ref().into()),
                Some(r.as_ref()),
                Some(m.as_ref().into()),
                Some(GraphNameRef::DefaultGraph),
            );
            if quads.next().transpose()?.is_some() {
                return Ok(true);
            }
        }
        Ok(false)
    }
}

// Test seam: the next scan of a list cancels its query after 128 entries.
#[cfg(test)]
thread_local! {
    pub(crate) static CANCEL_SCAN: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// The entries a read of one list gives, and the time it stopped at when entries remain.
type TiedRead = (Vec<(String, u64)>, Option<u64>);

/// The first `need` entries of `entries`, and every later one at the time of the last one; the
/// time the read stopped at when entries remain (`None` when `entries` ended). `None` when one
/// instant holds more than [`MAX_TIE_READ`] entries past `need`.
fn with_ties(
    stop: &EvalStop,
    entries: impl Iterator<Item = Result<(String, u64), Error>>,
    need: usize,
) -> Result<Option<TiedRead>, Error> {
    let mut out: Vec<(String, u64)> = Vec::with_capacity(need.min(1024));
    for item in entries {
        // A scan of a large list checks the stop every 128 entries.
        if out.len().is_multiple_of(128) {
            #[cfg(test)]
            if out.len() == 128 && CANCEL_SCAN.with(|c| c.replace(false)) {
                stop.cancel();
            }
            if let Some(err) = stop.stopped_err("query") {
                return Err(err);
            }
        }
        let (name, time_ns) = item?;
        if out.len() >= need {
            let boundary = out.last().map(|(_, t)| *t);
            if boundary != Some(time_ns) {
                return Ok(Some((out, boundary)));
            }
            if out.len() >= need.saturating_add(MAX_TIE_READ) {
                return Ok(None);
            }
        }
        out.push((name, time_ns));
    }
    Ok(Some((out, None)))
}

/// Whether `class` has a rule with a constraint: the type index lists its members, with a `since`.
pub(crate) fn is_indexed(rules: &TypeRules, class: &str) -> bool {
    rules
        .classes
        .iter()
        .any(|rule| rule.class == class && rule.constrains())
}

/// The concrete classes whose members are the members of `class`, when each is indexed (so the
/// index lists all its members): `class` itself when it is a concrete class, else the classes
/// that conform to it.
pub(crate) fn concrete_classes(rules: &TypeRules, class: &str) -> Option<Vec<String>> {
    let concrete = match rules.abstracts.iter().find(|(a, _)| a == class) {
        Some((_, classes)) => classes.clone(),
        None => vec![class.to_string()],
    };
    concrete
        .iter()
        .all(|c| is_indexed(rules, c))
        .then_some(concrete)
}
