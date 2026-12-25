//! The write side of the scope index: [`Upkeep`] keeps the entries, records
//! and counters for one transaction's changes. It runs in the transaction that
//! writes the link quads and the type index, so the three commit together.
//!
//! What the writer is told is what changed, not what is true:
//!
//! - [`Upkeep::set_member`] gets a member's new [`Record`] for a class (or
//!   none) from the type index, and diffs it against the stored record. Only a
//!   change of time or membership moves entries; a change of author rewrites
//!   the record alone.
//! - [`Upkeep::sync_pair`] gets a link `<parent> <relation> <member>` that was
//!   written or removed, and makes the `Under` entries of the member's classes
//!   agree with the link triple in the transaction.
//! - [`Upkeep::set_link`] gets a link and makes its entry in the link scope
//!   agree with the link's reifier in the transaction.
//!
//! Each of them decides from the transaction's state and the stored keys, and
//! writes only what differs, so calling one twice for one change changes
//! nothing the second time. A key is put only when absent and single-deleted
//! only when present, which is what RocksDB's `SingleDelete` needs.
//!
//! Order inside a transaction: the quads first, then
//! [`Upkeep::apply_links`] (it reads the member's classes and records as they
//! were before the transaction), then the type index refresh (it moves each
//! member's entries over the links as they are after). Every entry is then
//! written exactly once.

use anyhow::{anyhow, Error};
use oxigraph::model::*;
use oxigraph::store::{Store, Transaction};

use super::{
    class_hash, count_key, entry_key, member_hash, parse_time_ns, record_key, Scope, ScopeId,
    COUNT, ENTRY, RECORD, VERSION, VERSION_KEY,
};
use crate::perspectives::sparql_store::is_link_metadata;
use crate::perspectives::sparql_store::type_index::{ALL_GRAPH, RDF_TYPE};

/// What a committed change did to one entry.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ScopeChange {
    Added,
    Removed,
}

/// One entry written or removed, for the compactor.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ScopeDelta {
    pub scope: ScopeId,
    /// The entry's time in milliseconds since the epoch.
    pub time_ms: u64,
    pub change: ScopeChange,
}

/// What the index stores about one member of one class.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Record {
    /// The member's `since` of the class, in nanoseconds since the epoch; 0 when it is
    /// not exact.
    pub time_ns: u64,
    /// Whether the stored timestamp is an instant the key holds.
    pub exact: bool,
    /// The author of that evidence (the smallest, when several share the time).
    pub author: String,
}

impl Record {
    /// The record of evidence stamped `timestamp` by `author`.
    pub fn of(timestamp: &str, author: &str) -> Record {
        let (time_ns, exact) = time_of(timestamp);
        Record {
            time_ns,
            exact,
            author: author.to_string(),
        }
    }

    pub(crate) fn encode(&self) -> Vec<u8> {
        let mut out = Vec::with_capacity(9 + self.author.len());
        out.extend_from_slice(&self.time_ns.to_be_bytes());
        out.push(self.exact as u8);
        out.extend_from_slice(self.author.as_bytes());
        out
    }

    pub(crate) fn decode(bytes: &[u8]) -> Result<Record, Error> {
        let bad = || anyhow!("scope index: malformed member record");
        let time_ns = bytes
            .get(..8)
            .and_then(|b| b.try_into().ok())
            .map(u64::from_be_bytes)
            .ok_or_else(bad)?;
        let exact = *bytes.get(8).ok_or_else(bad)? != 0;
        let author = String::from_utf8(bytes[9..].to_vec())
            .map_err(|_| anyhow!("scope index: record author is not UTF-8"))?;
        Ok(Record {
            time_ns,
            exact,
            author,
        })
    }

    /// What the entries' keys depend on.
    fn position(&self) -> (u64, bool) {
        (self.time_ns, self.exact)
    }
}

/// The key time of `timestamp` and whether it is exact. A timestamp that is
/// no instant sits at time 0.
pub(crate) fn time_of(timestamp: &str) -> (u64, bool) {
    match parse_time_ns(timestamp) {
        Some(t) => (t, true),
        None => (0, false),
    }
}

/// What one transaction did to the index.
#[derive(Default)]
pub struct Upkeep {
    deltas: Vec<ScopeDelta>,
}

impl Upkeep {
    /// The entries the transaction wrote or removed.
    pub fn deltas(&self) -> &[ScopeDelta] {
        &self.deltas
    }

    /// Whether the transaction removed an entry.
    pub fn removed_any(&self) -> bool {
        self.deltas.iter().any(|d| d.change == ScopeChange::Removed)
    }

    fn has(tx: &Transaction<'_>, scope: &Scope, time_ns: u64, name: &str) -> Result<bool, Error> {
        Ok(tx.aux_get(&entry_key(scope.id(), time_ns, name))?.is_some())
    }

    fn add(&mut self, tx: &mut Transaction<'_>, scope: &Scope, time_ns: u64, name: &str) {
        let id = scope.id();
        tx.aux_put(&entry_key(id, time_ns, name), &[]);
        tx.aux_merge_add(&count_key(id), 1);
        self.deltas.push(ScopeDelta {
            scope: id,
            time_ms: time_ns / 1_000_000,
            change: ScopeChange::Added,
        });
    }

    fn remove(&mut self, tx: &mut Transaction<'_>, scope: &Scope, time_ns: u64, name: &str) {
        let id = scope.id();
        tx.aux_single_delete(&entry_key(id, time_ns, name));
        tx.aux_merge_add(&count_key(id), -1);
        self.deltas.push(ScopeDelta {
            scope: id,
            time_ms: time_ns / 1_000_000,
            change: ScopeChange::Removed,
        });
    }

    /// Make `member`'s entries for `class` agree with `new`, its record for
    /// the class from the type index (`None`: not a member).
    pub(crate) fn set_member(
        &mut self,
        tx: &mut Transaction<'_>,
        member: &NamedNode,
        class: &str,
        new: Option<Record>,
    ) -> Result<(), Error> {
        let rkey = record_key(&member_hash(member.as_str()), &class_hash(class));
        let old = tx.aux_get(&rkey)?.map(|v| Record::decode(&v)).transpose()?;
        if old == new {
            return Ok(());
        }
        if old.as_ref().map(Record::position) != new.as_ref().map(Record::position) {
            let parents = parents_of(tx, member)?;
            if let Some(old) = &old {
                self.leave(tx, member, class, old, &parents)?;
            }
            if let Some(new) = &new {
                self.join(tx, member, class, new, &parents)?;
            }
        }
        match &new {
            Some(record) => tx.aux_put(&rkey, &record.encode()),
            None => tx.aux_delete(&rkey),
        }
        Ok(())
    }

    fn join(
        &mut self,
        tx: &mut Transaction<'_>,
        member: &NamedNode,
        class: &str,
        record: &Record,
        parents: &[(String, String)],
    ) -> Result<(), Error> {
        let name = member.as_str();
        let scope = Scope::Class {
            class: class.to_string(),
        };
        if !Self::has(tx, &scope, record.time_ns, name)? {
            self.add(tx, &scope, record.time_ns, name);
            if !record.exact {
                tx.aux_merge_add(&count_key(scope.noncanonical_id()), 1);
            }
        }
        for (parent, relation) in parents {
            let under = Scope::Under {
                class: class.to_string(),
                parent: parent.clone(),
                relation: relation.clone(),
            };
            if !Self::has(tx, &under, record.time_ns, name)? {
                self.add(tx, &under, record.time_ns, name);
            }
        }
        Ok(())
    }

    fn leave(
        &mut self,
        tx: &mut Transaction<'_>,
        member: &NamedNode,
        class: &str,
        record: &Record,
        parents: &[(String, String)],
    ) -> Result<(), Error> {
        let name = member.as_str();
        let scope = Scope::Class {
            class: class.to_string(),
        };
        if Self::has(tx, &scope, record.time_ns, name)? {
            self.remove(tx, &scope, record.time_ns, name);
            if !record.exact {
                tx.aux_merge_add(&count_key(scope.noncanonical_id()), -1);
            }
        }
        for (parent, relation) in parents {
            let under = Scope::Under {
                class: class.to_string(),
                parent: parent.clone(),
                relation: relation.clone(),
            };
            if Self::has(tx, &under, record.time_ns, name)? {
                self.remove(tx, &under, record.time_ns, name);
            }
        }
        Ok(())
    }

    /// Make the `Under` entries of `member` below `parent` through `relation`
    /// agree with the link triple in `tx`, for every class the type index
    /// holds `member` in (it has not run its refresh for this change yet).
    pub(crate) fn sync_pair(
        &mut self,
        tx: &mut Transaction<'_>,
        parent: &NamedNode,
        relation: &NamedNode,
        member: &NamedNode,
    ) -> Result<(), Error> {
        let linked = tx
            .quads_for_pattern(
                Some(parent.as_ref().into()),
                Some(relation.as_ref()),
                Some(TermRef::from(member.as_ref())),
                Some(GraphNameRef::DefaultGraph),
            )
            .next()
            .transpose()?
            .is_some();
        let mut classes: Vec<String> = Vec::new();
        for quad in tx.quads_for_pattern(
            Some(member.as_ref().into()),
            Some(NamedNodeRef::new_unchecked(RDF_TYPE)),
            None,
            Some(GraphNameRef::NamedNode(NamedNodeRef::new_unchecked(
                ALL_GRAPH,
            ))),
        ) {
            if let Term::NamedNode(class) = quad?.object {
                classes.push(class.into_string());
            }
        }
        let mh = member_hash(member.as_str());
        for class in classes {
            let Some(bytes) = tx.aux_get(&record_key(&mh, &class_hash(&class)))? else {
                continue;
            };
            let record = Record::decode(&bytes)?;
            let under = Scope::Under {
                class,
                parent: parent.as_str().to_string(),
                relation: relation.as_str().to_string(),
            };
            let present = Self::has(tx, &under, record.time_ns, member.as_str())?;
            match (linked, present) {
                (true, false) => self.add(tx, &under, record.time_ns, member.as_str()),
                (false, true) => self.remove(tx, &under, record.time_ns, member.as_str()),
                _ => {}
            }
        }
        Ok(())
    }

    /// Make the entry of the link `reifier` (`source`, `predicate`, stamped
    /// `timestamp`) in its link scope agree with the reifier in `tx`: there
    /// when its `rdf:reifies` statement is in the default graph (the link is
    /// admitted), else not.
    pub(crate) fn set_link(
        &mut self,
        tx: &mut Transaction<'_>,
        source: &NamedNode,
        predicate: &NamedNode,
        reifier: &NamedNode,
        timestamp: &str,
    ) -> Result<(), Error> {
        let admitted = tx
            .quads_for_pattern(
                Some(reifier.as_ref().into()),
                Some(NamedNodeRef::new_unchecked(
                    crate::perspectives::sparql_store::RDF_REIFIES,
                )),
                None,
                Some(GraphNameRef::DefaultGraph),
            )
            .next()
            .transpose()?
            .is_some();
        let scope = Scope::Links {
            source: source.as_str().to_string(),
            predicate: predicate.as_str().to_string(),
        };
        let (time_ns, exact) = time_of(timestamp);
        let present = Self::has(tx, &scope, time_ns, reifier.as_str())?;
        match (admitted, present) {
            (true, false) => self.put_link(tx, &scope, time_ns, exact, reifier),
            (false, true) => {
                self.remove(tx, &scope, time_ns, reifier.as_str());
                if !exact {
                    tx.aux_merge_add(&count_key(scope.noncanonical_id()), -1);
                }
            }
            _ => {}
        }
        Ok(())
    }

    /// Put the entry of an admitted link that has none.
    pub(crate) fn put_link(
        &mut self,
        tx: &mut Transaction<'_>,
        scope: &Scope,
        time_ns: u64,
        exact: bool,
        reifier: &NamedNode,
    ) {
        self.add(tx, scope, time_ns, reifier.as_str());
        if !exact {
            tx.aux_merge_add(&count_key(scope.noncanonical_id()), 1);
        }
    }
}

/// The `(parent, relation)` pairs of the links `<parent> <relation> <member>`
/// in the default graph of `tx`: the `Under` scopes `member` is in.
fn parents_of(tx: &Transaction<'_>, member: &NamedNode) -> Result<Vec<(String, String)>, Error> {
    let mut out = Vec::new();
    for quad in tx.quads_for_pattern(
        None,
        None,
        Some(TermRef::from(member.as_ref())),
        Some(GraphNameRef::DefaultGraph),
    ) {
        let quad = quad?;
        let NamedOrBlankNode::NamedNode(parent) = quad.subject else {
            continue;
        };
        if is_link_metadata(quad.predicate.as_str()) {
            continue;
        }
        out.push((parent.into_string(), quad.predicate.into_string()));
    }
    Ok(out)
}

/// Remove every entry, record and counter from `tx`: the keys a rebuild
/// writes again. The layout version stays.
pub(crate) fn wipe(store: &Store, tx: &mut Transaction<'_>) -> Result<(), Error> {
    for item in store.aux_scan(&[], &[], false) {
        wipe_key(tx, &item?.0);
    }
    Ok(())
}

/// [`wipe`] in committed transactions of at most `chunk` keys each, for a store whose index is
/// too large for one.
pub(crate) fn wipe_committed(store: &Store, chunk: usize) -> Result<(), Error> {
    let mut tx = store.start_transaction()?;
    let mut pending = 0;
    for item in store.aux_scan(&[], &[], false) {
        wipe_key(&mut tx, &item?.0);
        pending += 1;
        if pending == chunk {
            tx.commit()?;
            tx = store.start_transaction()?;
            pending = 0;
        }
    }
    tx.commit()?;
    Ok(())
}

/// Remove `key` from `tx` if it is an entry, a record or a counter, each with the delete its
/// kind needs.
fn wipe_key(tx: &mut Transaction<'_>, key: &[u8]) {
    match key.first() {
        Some(&ENTRY) => tx.aux_single_delete(key),
        Some(&RECORD) | Some(&COUNT) => tx.aux_delete(key),
        _ => {}
    }
}

/// Remove every key of the previous layout from `tx`, each with the delete its
/// kind needs there: entries, member records and flags with a single delete;
/// counters, build marks and the sequence counter with a delete. The layout
/// version key stays, for the caller to write over.
pub(crate) fn wipe_legacy(store: &Store, tx: &mut Transaction<'_>) -> Result<(), Error> {
    for item in store.aux_scan(&[], &[], false) {
        let (key, _) = item?;
        match key.first() {
            Some(b'E') | Some(b'M') | Some(b'F') => tx.aux_single_delete(&key),
            Some(b'C') | Some(b'B') => tx.aux_delete(&key),
            Some(&VERSION) if key != VERSION_KEY => tx.aux_delete(&key),
            _ => {}
        }
    }
    Ok(())
}
