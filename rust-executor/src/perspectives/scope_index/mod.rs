//! The scope index: ordered member lists of model classes, kept in the
//! store's auxiliary key-value space (oxigraph feature `aux-kv`).
//!
//! It is an index of the type index
//! ([`crate::perspectives::sparql_store::type_index`]). A class's member list is
//! the set of subjects the type index holds for the class's IRI, each at the
//! `since` of the class that the type index derives for it. The type index and this index are written in one transaction,
//! so they always agree. Each store keeps its own index: the shared store's,
//! and one per private store.
//!
//! A **scope** is a set of entries read in time order:
//!
//! - [`Scope::Class`]: every member of class C.
//! - [`Scope::Under`]: every member of C that a node X links to with predicate
//!   R (`<X> <R> <member>`, an admitted link), for example the messages of a
//!   channel.
//! - [`Scope::Links`]: the admitted links of one source and predicate, each
//!   entry a reifier. It needs no class and no type rule.
//!
//! **The key of an entry** is `E | scope | time_ns | name` ([`entry_key`]).
//! `time_ns` is the time in nanoseconds since the epoch, exact (the store keeps
//! times to the nanosecond, see [`parse_time_ns`]), and `name` is the member's
//! IRI (the link's reifier IRI in a link scope). The key is a function of the
//! entry, so no counter and no per-entry record is needed to find it again.
//! Ascending keys are oldest first, ties by name; newest first is a reverse
//! scan. A time that is not an RFC 3339 instant has no exact key: the entry is
//! at time 0 and counts in the scope's non-canonical counter
//! ([`Scope::noncanonical_id`]). While the counter is not 0, a read that orders
//! by time uses SPARQL.
//!
//! **One record per member and class.** `R | member | class` holds the member's
//! time and the author of the link that gives it ([`writer::Record`]). The
//! writer diffs a member's new record against it, so a member's entries move
//! only when its time moves, and two authors asserting one triple change
//! nothing.
//!
//! **One commit.** [`writer::Upkeep`] runs in the transaction that writes the
//! link quads and the type index, so they commit together or not at all. A
//! change of the type rules rebuilds the type index and this index in one
//! transaction ([`writer::wipe`] and a pass over every subject and link),
//! which also records the fingerprint of the rules ([`BUILT_FROM_KEY`]): a
//! store that records the rules it is given is not rebuilt, so a restart
//! costs no rebuild. An index of another layout version is emptied when the
//! store opens, with that record, and the next rebuild fills it.
//!
//! # Key layout in the auxiliary space
//!
//! | Key | Value | Removed with |
//! |---|---|---|
//! | `E` scope:16 time:8 (big-endian) name | empty | single delete |
//! | `R` member:16 class:16 | time:8 exact:1 author | delete |
//! | `C` scope:16 | i64 counter (merge) | delete |
//! | `V` 0 | layout version | delete |
//! | `V` 1 | fingerprint of the rules of the last rebuild | delete |
//!
//! RocksDB does not allow a `SingleDelete` and a `Delete` on one key, so each
//! kind of key uses one of them only. An `E` key has one put per membership, so
//! it goes with a single delete. Records change in place, and counters and the
//! version too, so they go with a delete.
//!
//! `scope`, `member` and `class` are 128-bit BLAKE3 hashes of their canonical
//! descriptions ([`Scope::id`], [`member_hash`], [`class_hash`]).

pub mod compact;
pub mod links;
pub mod writer;

#[cfg(test)]
mod keys_tests;
#[cfg(test)]
mod links_tests;
#[cfg(test)]
pub(crate) mod test_support;
#[cfg(test)]
mod writer_tests;

use anyhow::{anyhow, Error};
use oxigraph::store::Store;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;

use compact::Compactor;

/// Key prefix of a scope entry: `E | scope | time | name`.
pub(crate) const ENTRY: u8 = b'E';
/// Key prefix of a member's record: `R | member | class` → [`writer::Record`].
pub(crate) const RECORD: u8 = b'R';
/// Key prefix of a scope's counters: `C | scope` → i64 counter.
pub(crate) const COUNT: u8 = b'C';
/// Key prefix of the layout version and of the rules fingerprint.
pub(crate) const VERSION: u8 = b'V';

/// The layout this code reads and writes. A store with another version is
/// emptied when it opens (see [`ScopeIndex::open`]).
pub(crate) const LAYOUT_VERSION: u8 = 2;
pub(crate) const VERSION_KEY: [u8; 2] = [VERSION, 0];
/// The key of what the derived state was built from: the fingerprint of the type rules of the
/// last rebuild ([`TypeRules::fingerprint`]). A write that does not keep the derived state up
/// to date removes it.
///
/// [`TypeRules::fingerprint`]: crate::perspectives::sparql_store::type_index::TypeRules::fingerprint
pub(crate) const BUILT_FROM_KEY: [u8; 2] = [VERSION, 1];

/// 128-bit BLAKE3 hash of `parts`, each followed by a NUL, so that
/// `["ab", "c"]` and `["a", "bc"]` hash differently.
fn hash16(parts: &[&str]) -> [u8; 16] {
    let mut hasher = blake3::Hasher::new();
    for part in parts {
        hasher.update(part.as_bytes());
        hasher.update(&[0]);
    }
    let mut out = [0u8; 16];
    out.copy_from_slice(&hasher.finalize().as_bytes()[..16]);
    out
}

/// The identity of a scope: a 128-bit hash of its canonical description.
#[derive(Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord, Debug)]
pub struct ScopeId(pub [u8; 16]);

/// A set of entries in time order. `class` is a class IRI of the type index.
#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub enum Scope {
    /// Every member of `class`.
    Class { class: String },
    /// Every member of `class` that `parent` links to with `relation`.
    Under {
        class: String,
        parent: String,
        relation: String,
    },
    /// The admitted links of `source` with `predicate`.
    Links { source: String, predicate: String },
}

impl Scope {
    /// The hash of the scope's canonical description.
    pub fn id(&self) -> ScopeId {
        match self {
            Scope::Class { class } => ScopeId(hash16(&["class", class])),
            Scope::Under {
                class,
                parent,
                relation,
            } => ScopeId(hash16(&["under", class, parent, relation])),
            Scope::Links { source, predicate } => ScopeId(hash16(&["links", source, predicate])),
        }
    }

    /// The counter of the entries whose time the key does not hold exactly.
    /// A class and its `Under` scopes share one counter, of the class's
    /// members (a member is at the same time in each of them); a link scope
    /// has its own, of its entries.
    pub fn noncanonical_id(&self) -> ScopeId {
        match self {
            Scope::Class { class } | Scope::Under { class, .. } => {
                ScopeId(hash16(&["noncanonical", class]))
            }
            Scope::Links { source, predicate } => {
                ScopeId(hash16(&["links-noncanonical", source, predicate]))
            }
        }
    }
}

/// The 128-bit hash of a member IRI in `R` keys.
pub(crate) fn member_hash(member: &str) -> [u8; 16] {
    hash16(&["member", member])
}

/// The 128-bit hash of a class IRI in `R` keys.
pub(crate) fn class_hash(class: &str) -> [u8; 16] {
    hash16(&["class-id", class])
}

pub(crate) fn entry_prefix(scope: ScopeId) -> Vec<u8> {
    let mut k = Vec::with_capacity(17);
    k.push(ENTRY);
    k.extend_from_slice(&scope.0);
    k
}

pub(crate) fn entry_key(scope: ScopeId, time_ns: u64, name: &str) -> Vec<u8> {
    let mut k = entry_prefix(scope);
    k.extend_from_slice(&time_ns.to_be_bytes());
    k.extend_from_slice(name.as_bytes());
    k
}

pub(crate) fn record_key(member: &[u8; 16], class: &[u8; 16]) -> Vec<u8> {
    let mut k = Vec::with_capacity(33);
    k.push(RECORD);
    k.extend_from_slice(member);
    k.extend_from_slice(class);
    k
}

pub(crate) fn count_key(scope: ScopeId) -> Vec<u8> {
    let mut k = Vec::with_capacity(17);
    k.push(COUNT);
    k.extend_from_slice(&scope.0);
    k
}

/// The first key after every key that starts with `prefix`, as the exclusive
/// upper bound of a scan. Empty (no upper bound) when `prefix` is all `0xff`.
pub(crate) fn prefix_end(prefix: &[u8]) -> Vec<u8> {
    let mut end = prefix.to_vec();
    while let Some(last) = end.pop() {
        if last < 0xff {
            end.push(last + 1);
            return end;
        }
    }
    Vec::new()
}

/// The time of a stored timestamp in nanoseconds since the epoch, or `None`
/// when it is no RFC 3339 instant in `[1970, 2262]` (a leap second is none: SPARQL orders it).
///
/// The store keeps a link's time as the `xsd:dateTime` of its instant, to the
/// nanosecond ([`timestamp_text`]), so this is the instant SPARQL orders by.
///
/// [`timestamp_text`]: crate::perspectives::sparql_store::facts::timestamp_text
pub fn parse_time_ns(timestamp: &str) -> Option<u64> {
    let parsed = chrono::DateTime::parse_from_rfc3339(timestamp).ok()?;
    // A leap second has no place of its own in nanoseconds since the epoch; SPARQL orders it.
    if parsed.timestamp_subsec_nanos() >= 1_000_000_000 {
        return None;
    }
    u64::try_from(parsed.timestamp_nanos_opt()?).ok()
}

/// Reads scopes from a store's auxiliary space. Every read is a seek and a
/// scan of the entries it returns; none depends on the size of the scope.
pub struct ScopeReader<'a> {
    store: &'a Store,
}

impl<'a> ScopeReader<'a> {
    pub fn new(store: &'a Store) -> Self {
        ScopeReader { store }
    }

    /// The entries of `scope` as `(name, time_ns)`, newest first when
    /// `reverse`, ties by name (descending when `reverse`).
    pub(crate) fn entries(
        &self,
        scope: &Scope,
        reverse: bool,
    ) -> impl Iterator<Item = Result<(String, u64), Error>> + 'a {
        let prefix = entry_prefix(scope.id());
        self.store
            .aux_scan(&prefix, &prefix_end(&prefix), reverse)
            .map(|item| {
                let (key, _) = item?;
                let time_ns = key
                    .get(17..25)
                    .and_then(|b| b.try_into().ok())
                    .map(u64::from_be_bytes)
                    .ok_or_else(|| anyhow!("scope index: malformed entry key"))?;
                let name = String::from_utf8(key[25..].to_vec())
                    .map_err(|_| anyhow!("scope index: entry name is not UTF-8"))?;
                Ok((name, time_ns))
            })
    }

    /// The number of entries of `scope`.
    pub fn count(&self, scope: &Scope) -> Result<i64, Error> {
        Ok(self.store.aux_count(&count_key(scope.id()))?)
    }

    /// How many entries have a time the key does not hold exactly (see
    /// [`Scope::noncanonical_id`]).
    pub fn noncanonical(&self, scope: &Scope) -> Result<i64, Error> {
        Ok(self.store.aux_count(&count_key(scope.noncanonical_id()))?)
    }

    /// The record of `member` for `class`: its time and author, when the index lists it.
    pub(crate) fn record(
        &self,
        member: &str,
        class: &str,
    ) -> Result<Option<writer::Record>, Error> {
        self.store
            .aux_get(&record_key(&member_hash(member), &class_hash(class)))?
            .map(|bytes| writer::Record::decode(&bytes))
            .transpose()
    }

    /// Whether `scope` holds the entry `name` at `time_ns`.
    pub(crate) fn has_entry(&self, scope: &Scope, time_ns: u64, name: &str) -> Result<bool, Error> {
        Ok(self
            .store
            .aux_get(&entry_key(scope.id(), time_ns, name))?
            .is_some())
    }
}

/// What a store keeps in memory about its scope index: the compaction
/// tracker, and whether the index agrees with the store's quads. Shared by
/// every clone of a [`super::sparql_store::SparqlStore`].
pub struct ScopeIndex {
    pub(crate) compactor: Arc<Compactor>,
    /// Whether every key of the index is written for the quads the store holds. An index of
    /// another layout (emptied at open) and a store that took a bulk load are not, until a
    /// rebuild writes the index again. A read from the index declines while this is false.
    ready: AtomicBool,
    /// Whether the store was given type rules since it opened. Until then a write of links
    /// cannot bring the type index up to date.
    has_rules: AtomicBool,
    /// The scopes whose private part a read declined for passing its limit, so each is logged
    /// once ([`Self::first_over_private_limit`]).
    over_private_limit: std::sync::Mutex<std::collections::HashSet<ScopeId>>,
    /// The rebuilds of this store's type index and scope index that ran.
    #[cfg(test)]
    pub(crate) rebuilds: std::sync::atomic::AtomicUsize,
    /// Test seam: while set, a commit of links fails before it brings the derived state that
    /// follows it up to date, as a process that stops there leaves it.
    #[cfg(test)]
    pub(crate) stop_before_refresh: AtomicBool,
}

impl ScopeIndex {
    /// Open the index of `store`: write the layout version into a new store.
    /// A store with another layout version loses every index key first, so
    /// no key of another layout is read; the next rebuild of the type index
    /// fills the index again.
    pub fn open(store: &Store) -> Result<Self, Error> {
        // An index with the current version is complete. A store with no version key is new
        // (its index is complete while it holds no quad) or older than the version key.
        let ready = match store.aux_get(&VERSION_KEY)? {
            Some(v) if v == [LAYOUT_VERSION] => true,
            found => {
                let mut tx = store.start_transaction()?;
                if found.is_some() {
                    writer::wipe_legacy(store, &mut tx)?;
                }
                tx.aux_put(&VERSION_KEY, &[LAYOUT_VERSION]);
                tx.commit()?;
                store.is_empty()?
            }
        };
        Ok(ScopeIndex {
            compactor: Arc::new(Compactor::default()),
            ready: AtomicBool::new(ready),
            has_rules: AtomicBool::new(false),
            over_private_limit: Default::default(),
            #[cfg(test)]
            rebuilds: Default::default(),
            #[cfg(test)]
            stop_before_refresh: Default::default(),
        })
    }

    /// Whether this is the first time a read declined because the private part of `scope` is
    /// past its limit, so the caller logs it once.
    pub(crate) fn first_over_private_limit(&self, scope: &Scope) -> bool {
        self.over_private_limit
            .lock()
            .map(|mut logged| logged.insert(scope.id()))
            .unwrap_or(false)
    }

    /// Whether the index agrees with the store's quads (see the field).
    pub(crate) fn is_ready(&self) -> bool {
        self.ready.load(Ordering::Acquire)
    }

    /// Record that the index agrees with the quads (a rebuild committed), or that it does not
    /// (a bulk load is about to write quads without entries).
    pub(crate) fn set_ready(&self, ready: bool) {
        self.ready.store(ready, Ordering::Release);
    }

    /// Whether the store was given type rules (see the field).
    pub(crate) fn has_rules(&self) -> bool {
        self.has_rules.load(Ordering::Acquire)
    }

    /// Record that the store was given type rules.
    pub(crate) fn set_has_rules(&self) {
        self.has_rules.store(true, Ordering::Release);
    }

    /// Remove every entry, record and counter, in one transaction. The caller
    /// holds the writer lock.
    pub(crate) fn clear(&self, store: &Store) -> Result<(), Error> {
        let mut tx = store.start_transaction()?;
        writer::wipe(store, &mut tx)?;
        tx.commit()?;
        Ok(())
    }
}
