//! The write side of the scope index: how the state of one member, as the
//! type index computed it, updates the scopes ([`Apply::set_member`]).
//!
//! `set_member` does not trust a diff for what is true. The caller gives the
//! whole state of the member in each view (its classes with their times, and
//! the parents that link to it). `set_member` reads the entries the index
//! holds for the member and moves them to agree:
//!
//! - an entry is added only when it is absent and removed only when nothing
//!   supports it any more, so two authors asserting one triple, or a link
//!   removed while another still asserts its triple, change nothing;
//! - a count changes only when an entry does;
//! - a member's key moves only when its time moves.
//!
//! Applying the same state twice changes nothing the second time, and the
//! order links arrive in does not matter.

use deno_core::anyhow::{anyhow, Error};
use oxigraph::store::{Store, Transaction};
use std::collections::HashSet;

use super::{
    class_key, count_key, entry_key, flag_key, member_hash, member_scope_key, noncanonical_scope,
    parse_timestamp, prefix_end, ClassId, MemberKey, Scope, ScopeId, FLAG, MAX_T_MS, MEMBER,
    SEQ_BITS, SEQ_KEY,
};

/// Whether an entry came or went.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ScopeChange {
    Added,
    Removed,
}

/// One entry that [`Apply`] added to or removed from a scope.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct ScopeDelta {
    pub scope: ScopeId,
    pub member: String,
    pub key: MemberKey,
    pub change: ScopeChange,
}

/// What the type index says about one member in one view (one derived
/// graph).
#[derive(Clone, Debug)]
pub struct ViewState<'a> {
    /// The name of the derived graph.
    pub graph: &'a str,
    /// The classes of the member in the view, with the timestamp that orders
    /// the class (the string, as the store holds it): the probe time of a
    /// concrete class, the creation time of an abstract class. `None` when no
    /// exact time exists: the member then counts as noncanonical.
    pub classes: Vec<(String, Option<String>)>,
    /// `(parent, relation)` of every link `<parent> <relation> <member>` that
    /// counts in the view.
    pub parents: Vec<(String, String)>,
}

/// The time of a member's key, and whether the key is not exact: the timestamp is not
/// canonical, or the type index gave none.
fn time_of(ts: &Option<String>) -> (u64, bool) {
    match ts {
        Some(ts) => {
            let (t, canonical) = parse_timestamp(ts);
            (t, !canonical)
        }
        None => (0, true),
    }
}

/// What the index holds for a member in one class.
struct FlagState {
    key: MemberKey,
    noncanonical: bool,
}

fn decode_flag(value: &[u8]) -> Option<FlagState> {
    Some(FlagState {
        key: MemberKey::from_bytes(value.get(..8)?)?,
        noncanonical: value.get(8).copied() == Some(1),
    })
}

fn encode_flag(key: MemberKey, noncanonical: bool) -> [u8; 9] {
    let mut v = [0u8; 9];
    v[..8].copy_from_slice(&key.to_bytes());
    v[8] = u8::from(noncanonical);
    v
}

fn encode_member(key: MemberKey, class: ClassId) -> [u8; 24] {
    let mut v = [0u8; 24];
    v[..8].copy_from_slice(&key.to_bytes());
    v[8..].copy_from_slice(&class.0);
    v
}

/// One run of index writes on one transaction.
pub struct Apply<'a, 'tx> {
    tx: &'a mut Transaction<'tx>,
    store: &'a Store,
    /// True when the caller removed every entry in `tx` before: then the
    /// committed index holds nothing that still counts, and no scan of it is
    /// needed.
    fresh: bool,
    pub(crate) deltas: Vec<ScopeDelta>,
}

impl<'a, 'tx> Apply<'a, 'tx> {
    /// `store` is the store of `tx`: a transaction cannot scan the auxiliary
    /// space, so a member that leaves a class finds its scopes by a scan of
    /// the committed index. The caller holds the store's writer lock, so the
    /// committed state is the state `tx` started from, and calls
    /// `set_member` once for each member.
    pub fn new(tx: &'a mut Transaction<'tx>, store: &'a Store, fresh: bool) -> Self {
        Apply {
            tx,
            store,
            fresh,
            deltas: Vec::new(),
        }
    }

    /// The transaction, for the type index to read and write its triples in.
    pub fn tx(&mut self) -> &mut Transaction<'tx> {
        self.tx
    }

    /// Whether the committed index holds an entry of `member` in any class.
    pub fn has_entries(&self, member: &str) -> Result<bool, Error> {
        if self.fresh {
            return Ok(false);
        }
        let mut prefix = vec![FLAG];
        prefix.extend_from_slice(&member_hash(member));
        Ok(self
            .store
            .aux_scan(&prefix, &prefix_end(&prefix), false)
            .next()
            .transpose()?
            .is_some())
    }

    /// The latest time `member` has in `classes` of the committed index. `None` when it is in
    /// none of them; `Some(None)` when one of them has no exact time.
    pub fn latest_time(
        &self,
        member: &str,
        classes: &[ClassId],
    ) -> Result<Option<Option<u64>>, Error> {
        if self.fresh {
            return Ok(None);
        }
        let mut prefix = vec![FLAG];
        prefix.extend_from_slice(&member_hash(member));
        let mut latest: Option<u64> = None;
        for item in self.store.aux_scan(&prefix, &prefix_end(&prefix), false) {
            let (k, v) = item?;
            if !classes
                .iter()
                .any(|class| k.get(17..33) == Some(&class.0[..]))
            {
                continue;
            }
            let state = decode_flag(&v).ok_or_else(|| anyhow!("scope index: a bad flag value"))?;
            if state.noncanonical {
                return Ok(Some(None));
            }
            latest = latest.max(Some(state.key.t_ms()));
        }
        Ok(latest.map(Some))
    }

    pub fn into_deltas(self) -> Vec<ScopeDelta> {
        self.deltas
    }

    /// Bring every entry of `member` in line with `views`: for each class of
    /// each view its class scope and its `Under` scopes, and none other.
    pub fn set_member(&mut self, member: &str, views: &[ViewState<'_>]) -> Result<(), Error> {
        let mh = member_hash(member);
        // The classes the member has entries for now.
        let mut old_classes: HashSet<ClassId> = HashSet::new();
        if !self.fresh {
            let mut prefix = vec![FLAG];
            prefix.extend_from_slice(&mh);
            for item in self.store.aux_scan(&prefix, &prefix_end(&prefix), false) {
                let (k, _) = item?;
                if let Some(id) = k.get(17..33).and_then(|b| b.try_into().ok()) {
                    old_classes.insert(ClassId(id));
                }
            }
        }
        let mut wanted: HashSet<ClassId> = HashSet::new();
        for view in views {
            for (class, ts) in &view.classes {
                let ck = class_key(view.graph, class);
                let id = ClassId::of(&ck);
                wanted.insert(id);
                self.set_class(&mh, member, &ck, id, ts, &view.parents)?;
            }
        }
        for gone in old_classes.difference(&wanted) {
            self.drop_class(&mh, member, *gone)?;
        }
        Ok(())
    }

    /// The member is in no scope of `class` any more.
    fn drop_class(&mut self, mh: &[u8; 16], member: &str, class: ClassId) -> Result<(), Error> {
        let fkey = flag_key(mh, class);
        let Some(old) = self.tx.aux_get(&fkey)?.as_deref().and_then(decode_flag) else {
            return Ok(());
        };
        for scope in self.current_scopes(mh, class)? {
            self.sync_entry(scope, mh, member, class, None)?;
        }
        self.tx.aux_single_delete(&fkey);
        if old.noncanonical {
            self.tx
                .aux_merge_add(&count_key(noncanonical_scope(class)), -1);
        }
        Ok(())
    }

    fn set_class(
        &mut self,
        mh: &[u8; 16],
        member: &str,
        ck: &str,
        class: ClassId,
        ts: &Option<String>,
        parents: &[(String, String)],
    ) -> Result<(), Error> {
        let fkey = flag_key(mh, class);
        let old = self.tx.aux_get(&fkey)?.as_deref().and_then(decode_flag);
        let (t_ms, time_bad) = time_of(ts);
        let nc_key = count_key(noncanonical_scope(class));
        let (key, displaced) = match &old {
            Some(o) if o.key.t_ms() == t_ms.min(MAX_T_MS) => (o.key, false),
            _ => self.alloc_key(ck, t_ms)?,
        };
        let noncanonical = time_bad || displaced;
        let changed = old
            .as_ref()
            .is_none_or(|o| o.key != key || o.noncanonical != noncanonical);
        if changed {
            if old.is_some() {
                self.tx.aux_single_delete(&fkey);
            }
            self.tx.aux_put(&fkey, &encode_flag(key, noncanonical));
            let was = old.as_ref().is_some_and(|o| o.noncanonical);
            if was != noncanonical {
                self.tx
                    .aux_merge_add(&nc_key, if noncanonical { 1 } else { -1 });
            }
        }
        let mut desired: HashSet<ScopeId> = HashSet::new();
        desired.insert(
            Scope::Class {
                class: ck.to_string(),
            }
            .id(),
        );
        for (parent, relation) in parents {
            desired.insert(
                Scope::Under {
                    class: ck.to_string(),
                    parent: parent.clone(),
                    relation: relation.clone(),
                }
                .id(),
            );
        }
        let mut targets: Vec<ScopeId> = desired.iter().copied().collect();
        for scope in self.current_scopes(mh, class)? {
            if !desired.contains(&scope) {
                targets.push(scope);
            }
        }
        for scope in targets {
            let want = desired.contains(&scope).then_some(key);
            self.sync_entry(scope, mh, member, class, want)?;
        }
        Ok(())
    }

    /// The scopes the index lists for `member` in `class`.
    fn current_scopes(&self, mh: &[u8; 16], class: ClassId) -> Result<Vec<ScopeId>, Error> {
        if self.fresh {
            return Ok(Vec::new());
        }
        let mut found: HashSet<ScopeId> = HashSet::new();
        let mut prefix = vec![MEMBER];
        prefix.extend_from_slice(mh);
        for item in self.store.aux_scan(&prefix, &prefix_end(&prefix), false) {
            let (k, v) = item?;
            if v.get(8..24) != Some(&class.0[..]) {
                continue;
            }
            if let Some(id) = k.get(17..33).and_then(|b| b.try_into().ok()) {
                found.insert(ScopeId(id));
            }
        }
        Ok(found.into_iter().collect())
    }

    /// A new key for a member of class `ck` at `t_ms`. See [`pick_key`].
    fn alloc_key(&mut self, ck: &str, t_ms: u64) -> Result<(MemberKey, bool), Error> {
        let class_scope = Scope::Class {
            class: ck.to_string(),
        }
        .id();
        let last = self.tx.aux_count(&SEQ_KEY)? as u64;
        let mut used = 0;
        let tx = &*self.tx;
        let picked = pick_key(ck, t_ms, last, &mut used, |key| {
            Ok(tx.aux_get(&entry_key(class_scope, key))?.is_some())
        });
        // A plain value, not a merge: the counter is read for every allocation, and a read
        // of a key with merge operands waits for all of them.
        self.tx
            .aux_put(&SEQ_KEY, &((last + used) as i64).to_le_bytes());
        picked
    }

    /// Make the entry of `member` in `scope` be `want`.
    fn sync_entry(
        &mut self,
        scope: ScopeId,
        mh: &[u8; 16],
        member: &str,
        class: ClassId,
        want: Option<MemberKey>,
    ) -> Result<(), Error> {
        let mkey = member_scope_key(mh, scope);
        let have = self
            .tx
            .aux_get(&mkey)?
            .and_then(|v| MemberKey::from_bytes(v.get(..8)?));
        if have == want {
            return Ok(());
        }
        let ckey = count_key(scope);
        if let Some(old) = have {
            self.tx.aux_single_delete(&entry_key(scope, old));
            self.tx.aux_single_delete(&mkey);
            self.tx.aux_merge_add(&ckey, -1);
            self.deltas.push(ScopeDelta {
                scope,
                member: member.to_string(),
                key: old,
                change: ScopeChange::Removed,
            });
        }
        if let Some(new) = want {
            put_membership(self.tx, scope, mh, member, class, new);
            self.tx.aux_merge_add(&ckey, 1);
            self.deltas.push(ScopeDelta {
                scope,
                member: member.to_string(),
                key: new,
                change: ScopeChange::Added,
            });
        }
        Ok(())
    }
}

/// A new key for a member of `class` at `t_ms`: the next `seq` after
/// `last + *used`, and the one after while `taken` says the class scope has
/// that key (only after 2^20 members in one millisecond). Every attempt adds
/// one to `used`: the caller adds it to the store's `seq` counter.
///
/// When the class scope holds every key of `t_ms`, the key is the first
/// free one in a near millisecond, and the second value is `true`: the
/// key is not at the member's time, so the caller marks the member
/// noncanonical and the class's queries use the SPARQL path while it is a
/// member. Its next reconcile looks for a key at its time again.
pub(crate) fn pick_key(
    class: &str,
    t_ms: u64,
    last: u64,
    used: &mut u64,
    mut taken: impl FnMut(MemberKey) -> Result<bool, Error>,
) -> Result<(MemberKey, bool), Error> {
    let t_ms = t_ms.min(MAX_T_MS);
    // Every `seq` of `t_ms`, then one key in each millisecond near it.
    let slots = 1u64 << SEQ_BITS;
    for attempt in 0..2 * slots {
        let t = if attempt < slots {
            t_ms
        } else {
            let d = attempt - slots + 1;
            match t_ms.checked_add(d).filter(|t| *t <= MAX_T_MS) {
                Some(t) => t,
                None => match t_ms.checked_sub(d) {
                    Some(t) => t,
                    None => break,
                },
            }
        };
        *used += 1;
        let key = MemberKey::new(t, last.wrapping_add(*used));
        if !taken(key)? {
            return Ok((key, t != t_ms));
        }
    }
    Err(anyhow!(
        "scope index: no free key for a member of '{class}' near {t_ms}"
    ))
}

/// Put `member` in `scope` at `key`: the entry and the member's key for the
/// scope. The caller counts it.
pub(crate) fn put_membership(
    tx: &mut Transaction<'_>,
    scope: ScopeId,
    mh: &[u8; 16],
    member: &str,
    class: ClassId,
    key: MemberKey,
) {
    tx.aux_put(&entry_key(scope, key), member.as_bytes());
    tx.aux_put(&member_scope_key(mh, scope), &encode_member(key, class));
}
