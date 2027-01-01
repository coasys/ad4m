//! Whose key an author's is, for an agent that reads what others wrote: the root identity
//! (`did:scid`) whose log lists the key, whether the key is a bot's, and whether it is the
//! reading agent's own identity. The MCP tools give them in one `authors` map by DID beside the
//! records they list, and `resolve_authors` for any DID.
//!
//! They come from the key map, so from logs up to their store-signed head, never from a profile
//! or from the key index's word alone. They say what holds now, not when a message was signed:
//! a message states its own time, so a key that was revoked (a lost laptop, a stolen bot) could
//! date new messages back. What it signed before stays valid and keeps its person in the link
//! store ([`super::verdict`]); it only no longer reads as the same identity here.

use std::collections::BTreeMap;
use std::sync::Arc;
use std::time::Duration;

use ad4m_identity_core::did_of;
use serde::{Serialize, Serializer};

use super::cache::{KeyLookup, KeyMap, TrustedLog};
use super::resolver::{device_key_id, multikey_of, Resolver, ADMIT_FRESHNESS};

/// How long one answer waits for the store's reads (not the whole call). Past it the answer says
/// `"unknown"` where it has to; the reads go on and fill the key map for the next answer.
pub const AUTHORS_WAIT: Duration = Duration::from_secs(2);

/// Whether an author's key and the reading agent's key speak for one identity now.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SameIdentity {
    Yes,
    No,
    /// No log was read yet for a key the answer needs, the store did not confirm the reader's log
    /// in the last [`ADMIT_FRESHNESS`] (the rule a link is admitted by), or a fork of that log is
    /// recorded.
    Unknown,
}

impl Serialize for SameIdentity {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        match self {
            SameIdentity::Yes => serializer.serialize_bool(true),
            SameIdentity::No => serializer.serialize_bool(false),
            SameIdentity::Unknown => serializer.serialize_str("unknown"),
        }
    }
}

/// What the key logs say about one author.
#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct AuthorFacts {
    /// The `did:scid` whose log lists the key; `None` while no log could be read for it.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub identity: Option<String>,
    /// The log marks the key as a bot's. Beside `identity`.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub bot: Option<bool>,
    /// The key was revoked or unlinked, or its identity ended: it speaks for `identity` no more.
    #[serde(skip_serializing_if = "std::ops::Not::not")]
    pub key_removed: bool,
    pub same_identity_as_you: SameIdentity,
}

/// The facts about `dids` for the agent `me`, by DID, from the running identity module. A DID
/// no log lists (a guest's `did:key`, a master or sign-in key) has no entry.
pub async fn authors_of(me: &str, dids: &[&str]) -> BTreeMap<String, AuthorFacts> {
    match super::current_resolver() {
        Some(resolver) => {
            authors_at(&resolver, me, dids, super::service::now(), AUTHORS_WAIT).await
        }
        None => BTreeMap::new(),
    }
}

/// [`authors_of`] through `resolver` at the unix time `now`, waiting at most `wait` for it.
///
/// Reads what a link verdict reads ([`Resolver::prepare_at`]): the keys the key map does not know
/// (`me` among them, each once, at most [`super::resolver::DISCOVERY_PER_BATCH`] in one answer),
/// and a listed author's log again once its head is older than [`ADMIT_FRESHNESS`], `me`'s own
/// log first. A `true`
/// holds by the rule that admits a link: the store confirmed `me`'s log less than
/// [`ADMIT_FRESHNESS`] ago, and no fork of it is recorded. So for up to that long after a
/// revocation the revoked key can still read as the same identity, as its links are still
/// admitted.
pub(crate) async fn authors_at(
    resolver: &Arc<Resolver>,
    me: &str,
    dids: &[&str],
    now: u64,
    wait: Duration,
) -> BTreeMap<String, AuthorFacts> {
    let map = resolver.key_map().clone();
    let mut facts = BTreeMap::new();
    if dids.iter().all(|did| multikey_of(did).is_none()) {
        return facts;
    }
    let listed = |key: &str| match map.lookup(key) {
        KeyLookup::Listed { scid, .. } => Some(scid),
        _ => None,
    };
    let my_log = multikey_of(me).and_then(listed);
    let me_unknown =
        multikey_of(me).is_some_and(|key| matches!(map.lookup(key), KeyLookup::Unknown));
    let mut asked: Vec<(String, Option<u64>)> = Vec::new();
    for did in dids.iter().copied().chain(me_unknown.then_some(me)) {
        if multikey_of(did).is_some() && !asked.iter().any(|(known, _)| known == did) {
            asked.push((did.to_string(), None));
        }
    }
    // The stale logs are read one after the other: the agent's own log goes first, so a slow
    // read of another log cannot use up `wait` before it.
    if my_log.is_some() {
        asked.sort_by_key(|(did, _)| multikey_of(did).and_then(listed) != my_log);
    }
    // In a task of its own: a read that outlasts `wait` still ends in the key map.
    let reads = crate::rt::spawn({
        let resolver = resolver.clone();
        async move { resolver.prepare_at(&asked, now).await }
    });
    // The hold keeps what was read in the map until the answer is made.
    let _hold = crate::rt::time::timeout(wait, reads).await;
    let mut mine = multikey_of(me)
        .and_then(listed)
        .filter(|scid| map.admits(scid, now, ADMIT_FRESHNESS));
    if let Some(scid) = &mine {
        let an_author_is_mine = dids
            .iter()
            .any(|did| multikey_of(did).and_then(listed).as_ref() == Some(scid));
        if an_author_is_mine && resolver.forked(scid).await {
            mine = None;
        }
    }
    for did in dids {
        if let Some(found) = facts_of(&map, me, did, mine.as_deref()) {
            facts.insert(did.to_string(), found);
        }
    }
    facts
}

/// Whether the device key `key` of `log` is a bot's, and whether it is valid at the trusted
/// head. `None` for a key that signs no content: a master or a sign-in key.
fn device_in(log: &TrustedLog, key: &str) -> Option<(bool, bool)> {
    let id = device_key_id(&log.state, key)?;
    (!log.state.is_sign_in(&id)).then(|| {
        (
            log.state.is_bot(&id),
            log.state.key_valid_at(&id, log.trusted),
        )
    })
}

/// The facts about `did` by what `map` holds, with no I/O. `confirmed`: `me`'s log when its head
/// is fresh enough for a `true` and no fork of it is recorded.
fn facts_of(map: &KeyMap, me: &str, did: &str, confirmed: Option<&str>) -> Option<AuthorFacts> {
    let (scid, log) = match map.lookup(multikey_of(did)?) {
        KeyLookup::Listed { scid, log } => (scid, log),
        KeyLookup::NoLog => return None,
        KeyLookup::Unknown => {
            return Some(AuthorFacts {
                identity: None,
                bot: None,
                key_removed: false,
                same_identity_as_you: SameIdentity::Unknown,
            })
        }
    };
    let (bot, valid) = device_in(&log, multikey_of(did)?)?;
    // A key is in one log only, so `me` is judged in the author's.
    let same_identity_as_you = match multikey_of(me).filter(|_| valid) {
        None => SameIdentity::No,
        Some(key) => match device_in(&log, key) {
            Some((_, true)) if confirmed == Some(scid.as_str()) => SameIdentity::Yes,
            // A head the store did not confirm lately may miss a revocation of either key.
            Some((_, true)) => SameIdentity::Unknown,
            Some(_) => SameIdentity::No,
            None if matches!(map.lookup(key), KeyLookup::Unknown) => SameIdentity::Unknown,
            None => SameIdentity::No,
        },
    };
    Some(AuthorFacts {
        identity: Some(did_of(&scid)),
        bot: Some(bot),
        key_removed: !valid,
        same_identity_as_you,
    })
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use crate::agent::signatures::TestSigner;
    use crate::identity::backend::IdentityBackend;
    use crate::identity::cache::tests::{accept_signed, trusting, FakeStore, TestLog};
    use crate::identity::resolver::tests::add_bot;
    use crate::identity::service::now;
    use ad4m_identity_core::build::{revoke, unlink_self};
    use serde_json::{json, Value};
    use std::sync::atomic::Ordering;

    fn did(key: &ed25519_dalek::SigningKey) -> String {
        use ad4m_identity_core::build::Signer;
        format!("did:key:{}", key.key())
    }

    /// A person's log with a device (d1), the reading agent (a bot, d2) and a second bot (d3),
    /// on a store that serves it. `seed` up to 125: the bots' encryption keys are made of it.
    pub(crate) struct Family {
        pub log: TestLog,
        pub person: String,
        pub me: String,
        pub other_bot: String,
        pub store: Arc<FakeStore>,
        pub resolver: Arc<Resolver>,
    }

    impl Family {
        pub(crate) fn new(seed: u8) -> Family {
            let mut log = TestLog::new(seed);
            let me = did(&add_bot(&mut log, seed.wrapping_add(1)));
            let other_bot = did(&add_bot(&mut log, seed.wrapping_add(2)));
            let store = Arc::new(FakeStore::new(log.events.clone()));
            let backend: Arc<dyn IdentityBackend> = store.clone();
            Family {
                person: did(&log.device),
                me,
                other_bot,
                store,
                resolver: Arc::new(Resolver::new(Arc::new(trusting()), backend, None, false)),
                log,
            }
        }

        pub(crate) fn identity(&self) -> String {
            did_of(&self.log.scid())
        }

        fn resolver_cache(&self) -> Arc<crate::identity::cache::KelCache> {
            self.resolver.cache_for_test()
        }

        /// What the agent is told about `author`, as JSON (`null`: nothing).
        async fn told_at(&self, author: &str, now: u64) -> Value {
            let facts = authors_at(&self.resolver, &self.me, &[author], now, AUTHORS_WAIT).await;
            facts
                .get(author)
                .map_or(Value::Null, |facts| serde_json::to_value(facts).unwrap())
        }

        async fn told(&self, author: &str) -> Value {
            self.told_at(author, now()).await
        }

        /// Makes the family's log as old as a log last read more than [`ADMIT_FRESHNESS`] ago:
        /// its head no longer admits, and the next answer reads it again.
        fn age(&self) {
            let (scid, then) = (self.log.scid(), now() - ADMIT_FRESHNESS - 5);
            self.resolver.key_map().note_confirmed(&scid, then);
            self.resolver_cache().note_refreshed(&scid, then);
        }

        /// Appends the `revoke` of the key `id` to the log the store serves.
        fn revoke(&mut self, id: &str) {
            let event =
                revoke(&self.log.chain(), &self.log.master, &[id.to_string()], None).unwrap();
            self.push(event);
        }

        fn push(&mut self, event: ad4m_identity_core::Event) {
            self.log.events.push(event);
            *self.store.events.lock().unwrap() = self.log.events.clone();
        }
    }

    #[tokio::test]
    async fn the_agents_person_is_the_same_identity_and_no_bot() {
        let family = Family::new(20);
        let person = json!({
            "identity": family.identity(),
            "bot": false,
            "same_identity_as_you": true,
        });
        assert_eq!(family.told(&family.person).await, person);
    }

    #[tokio::test]
    async fn the_agent_and_its_persons_other_bot_are_marked_as_bots() {
        let family = Family::new(23);
        let bot = json!({
            "identity": family.identity(),
            "bot": true,
            "same_identity_as_you": true,
        });
        assert_eq!(family.told(&family.other_bot).await, bot);
        assert_eq!(family.told(&family.me).await, bot);
    }

    #[tokio::test]
    async fn another_person_is_named_and_is_not_the_same_identity() {
        let family = Family::new(26);
        let other = TestLog::new(29);
        accept_signed(&family.resolver_cache(), &other.events).await;
        assert_eq!(
            family.told(&did(&other.device)).await,
            json!({
                "identity": did_of(&other.scid()),
                "bot": false,
                "same_identity_as_you": false,
            })
        );
    }

    /// The reading agent is no key of any identity: a person is still named, never as its own.
    #[tokio::test]
    async fn an_agent_without_an_identity_shares_none() {
        let family = Family::new(30);
        let guest = TestSigner::generate().did;
        let facts = authors_at(
            &family.resolver,
            &guest,
            &[&family.person, &guest],
            now(),
            AUTHORS_WAIT,
        )
        .await;
        assert_eq!(facts.len(), 1, "nothing about the guest: {facts:?}");
        assert_eq!(facts[&family.person].same_identity_as_you, SameIdentity::No);
    }

    /// A revocation counts from the read that brings it in, for a bot too, and the answer still
    /// names the identity the key was removed from.
    #[tokio::test]
    async fn a_revoked_key_is_not_the_same_identity_any_more() {
        let mut family = Family::new(33);
        family.revoke("d1");
        family.revoke("d3");
        for (author, bot) in [(&family.person, false), (&family.other_bot, true)] {
            assert_eq!(
                family.told(author).await,
                json!({
                    "identity": family.identity(),
                    "bot": bot,
                    "key_removed": true,
                    "same_identity_as_you": false,
                })
            );
        }
    }

    #[tokio::test]
    async fn an_unlinked_key_is_not_the_same_identity_any_more() {
        let mut family = Family::new(36);
        let event = unlink_self(&family.log.chain(), &"d1".into(), &family.log.device).unwrap();
        family.push(event);
        let told = family.told(&family.person).await;
        assert_eq!(told["key_removed"], true, "{told}");
        assert_eq!(told["same_identity_as_you"], false, "{told}");
    }

    /// Once the reading agent's own key is removed, its former person is nobody of its own.
    #[tokio::test]
    async fn a_removed_agent_has_no_person() {
        let mut family = Family::new(39);
        family.revoke("d2");
        let told = family.told(&family.person).await;
        assert_eq!(told["same_identity_as_you"], false, "{told}");
        assert!(told.get("key_removed").is_none(), "{told}");
    }

    /// Nothing about keys no log lists, nor about keys that sign no content.
    #[tokio::test]
    async fn an_author_no_log_lists_has_no_facts() {
        let family = Family::new(42);
        for author in [
            TestSigner::generate().did,
            did(&family.log.master),
            "did:web:example.com".to_string(),
            "Nico".to_string(),
        ] {
            assert_eq!(family.told(&author).await, Value::Null, "{author}");
        }
    }

    /// The key index only points at a log: one that names the person for a key their log does
    /// not list says nothing about that key.
    #[tokio::test]
    async fn the_key_indexs_word_alone_is_no_identity() {
        let family = Family::new(45);
        *family.store.key_owner_override.lock().unwrap() = Some(family.identity());
        let impostor = TestSigner::generate().did;
        assert_eq!(family.told(&impostor).await, Value::Null);
    }

    /// With no store the agent is told `unknown`, never `false`, about a key it never read.
    #[tokio::test]
    async fn an_unreachable_store_answers_unknown_for_a_new_key() {
        let family = Family::new(48);
        family.store.key_index_down.store(true, Ordering::SeqCst);
        family.store.store_down.store(true, Ordering::SeqCst);
        assert_eq!(
            family.told(&family.person).await,
            json!({ "same_identity_as_you": "unknown" })
        );
    }

    /// A cached log the store does not confirm may miss a revocation, so it says no `true`;
    /// what a later head cannot change (whose key, a bot's, not another identity) it still says.
    #[tokio::test]
    async fn an_unreachable_store_ends_a_true_but_keeps_what_the_cached_log_proves() {
        let family = Family::new(51);
        let other = TestLog::new(54);
        accept_signed(&family.resolver_cache(), &other.events).await;
        assert_eq!(
            family.told(&family.person).await["same_identity_as_you"],
            true
        );
        family.store.key_index_down.store(true, Ordering::SeqCst);
        family.store.store_down.store(true, Ordering::SeqCst);
        family.age();
        assert_eq!(
            family.told(&family.person).await,
            json!({
                "identity": family.identity(),
                "bot": false,
                "same_identity_as_you": "unknown",
            })
        );
        let told = family.told(&did(&other.device)).await;
        assert_eq!(told["same_identity_as_you"], false, "{told}");
    }

    /// A `true` holds as long as a link verdict's admission: the confirmation is seconds old, so
    /// the next answer reads no log, and a store gone meanwhile changes nothing.
    #[tokio::test]
    async fn a_true_inside_the_freshness_window_reads_no_log() {
        let family = Family::new(63);
        assert_eq!(
            family.told(&family.person).await["same_identity_as_you"],
            true
        );
        let reads = family.store.log_calls.load(Ordering::SeqCst);
        family.store.store_down.store(true, Ordering::SeqCst);
        for author in [&family.person, &family.other_bot] {
            let told = family.told(author).await;
            assert_eq!(told["same_identity_as_you"], true, "{told}");
        }
        assert_eq!(family.store.log_calls.load(Ordering::SeqCst), reads);
    }

    /// A revocation the store holds ends a `true` once the window of the last read has passed:
    /// the next answer reads the log again. Until then the key reads as before, as its links are
    /// still admitted.
    #[tokio::test]
    async fn a_revocation_ends_a_true_when_the_window_has_passed() {
        let mut family = Family::new(69);
        assert_eq!(
            family.told(&family.person).await["same_identity_as_you"],
            true
        );
        family.revoke("d1");
        let told = family.told(&family.person).await;
        assert_eq!(told["same_identity_as_you"], true, "{told}");
        family.age();
        assert_eq!(
            family.told(&family.person).await,
            json!({
                "identity": family.identity(),
                "bot": false,
                "key_removed": true,
                "same_identity_as_you": false,
            })
        );
    }

    /// The store serves another event at a seq the cache holds: the cached branch still lists the
    /// person's key, and nothing says which branch is theirs. It stays so once the store serves
    /// the cached branch again: the recorded fork says so, with no read.
    #[tokio::test]
    async fn a_forked_log_is_never_true() {
        let mut family = Family::new(66);
        let before = family.log.events.clone();
        family.revoke("d3");
        let ours = family.log.events.clone();
        assert_eq!(
            family.told(&family.person).await["same_identity_as_you"],
            true
        );
        family.log.events = before;
        family.revoke("d1");
        family.age();
        let told = family.told(&family.person).await;
        assert_eq!(told["same_identity_as_you"], "unknown", "{told}");
        *family.store.events.lock().unwrap() = ours;
        family.age();
        let told = family.told(&family.person).await;
        assert_eq!(told["same_identity_as_you"], "unknown", "{told}");
        assert!(
            family
                .resolver
                .key_map()
                .admits(&family.log.scid(), now(), ADMIT_FRESHNESS),
            "the store confirmed the cached branch again"
        );
    }

    /// Another identity's cached log is re-read once it is stale, so its removed key says so.
    #[tokio::test]
    async fn a_stale_log_of_another_identity_is_read_again() {
        let mut family = Family::new(81);
        family.me = TestSigner::generate().did;
        let told = family.told(&family.person).await;
        assert!(told.get("key_removed").is_none(), "{told}");
        family.revoke("d1");
        let told = family
            .told_at(&family.person, now() + ADMIT_FRESHNESS + 5)
            .await;
        assert_eq!(told["key_removed"], true, "{told}");
    }

    /// A store that takes the call and never answers holds the answer for `wait` at most.
    #[tokio::test]
    async fn a_store_that_stalls_does_not_hold_the_answer() {
        let family = Family::new(57);
        accept_signed(&family.resolver_cache(), &family.log.events).await;
        let stalled = Arc::new(tokio::sync::Notify::new());
        family
            .store
            .stall_for
            .lock()
            .unwrap()
            .insert(family.identity(), stalled.clone());
        let facts = authors_at(
            &family.resolver,
            &family.me,
            &[&family.person],
            now() + ADMIT_FRESHNESS + 5,
            Duration::from_millis(50),
        )
        .await;
        // The store has the call: the answer came without its reply.
        stalled.notified().await;
        assert_eq!(
            facts[&family.person].same_identity_as_you,
            SameIdentity::Unknown
        );
    }

    /// With both logs stale and another identity's read stalled, the agent's own log is read
    /// first, so the agent's person still reads as the same identity.
    #[tokio::test]
    async fn the_agents_own_log_is_read_before_a_slow_other_log() {
        let family = Family::new(90);
        let other = TestLog::new(93);
        accept_signed(&family.resolver_cache(), &family.log.events).await;
        accept_signed(&family.resolver_cache(), &other.events).await;
        family.age();
        let then = now() - ADMIT_FRESHNESS - 5;
        family
            .resolver
            .key_map()
            .note_confirmed(&other.scid(), then);
        family.resolver_cache().note_refreshed(&other.scid(), then);
        let stalled = Arc::new(tokio::sync::Notify::new());
        family
            .store
            .stall_for
            .lock()
            .unwrap()
            .insert(did_of(&other.scid()), stalled.clone());
        let stranger = did(&other.device);
        let facts = authors_at(
            &family.resolver,
            &family.me,
            &[&stranger, &family.person],
            now(),
            Duration::from_millis(500),
        )
        .await;
        assert_eq!(
            facts[&family.person].same_identity_as_you,
            SameIdentity::Yes
        );
    }

    /// One answer about many links costs one lookup for each author, and the next one none.
    #[tokio::test]
    async fn an_author_costs_one_lookup_however_often_asked() {
        let family = Family::new(60);
        let guest = TestSigner::generate().did;
        for _ in 0..3 {
            authors_at(
                &family.resolver,
                &family.me,
                &[&family.person, &guest, &guest, &family.other_bot],
                now(),
                AUTHORS_WAIT,
            )
            .await;
        }
        let asked = family.store.key_owner_calls.load(Ordering::SeqCst);
        assert!(asked <= 4, "{asked} key index calls for 4 keys");
        // The first read of the log only: the answers after it rest on it for the window.
        assert_eq!(family.store.log_calls.load(Ordering::SeqCst), 1);
    }

    /// The store holds a stale log's read and then fails it. Answers queued behind that read
    /// share its failure: one store read for them all, not one each (each up to the store's
    /// timeout).
    #[tokio::test]
    async fn answers_that_waited_for_a_failed_read_share_it() {
        const ANSWERS: usize = 4;
        let family = Arc::new(Family::new(90));
        assert_eq!(
            family.told(&family.person).await["same_identity_as_you"],
            true
        );
        family.age();
        let reads = family.store.log_calls.load(Ordering::SeqCst);
        let (entered, release) = (
            Arc::new(tokio::sync::Notify::new()),
            Arc::new(tokio::sync::Notify::new()),
        );
        *family.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        family.store.store_down.store(true, Ordering::SeqCst);

        let answers: Vec<_> = (0..ANSWERS)
            .map(|_| {
                let family = family.clone();
                tokio::spawn(async move { family.told(&family.person).await })
            })
            .collect();
        entered.notified().await;
        // Every answer is queued on the read before it fails.
        let (cache, scid) = (family.resolver_cache(), family.log.scid());
        while cache.refreshes_on_gate(&scid) < ANSWERS {
            tokio::time::sleep(Duration::from_millis(10)).await;
        }
        release.notify_one();
        for answer in answers {
            let told = answer.await.unwrap();
            assert_eq!(told["same_identity_as_you"], "unknown", "{told}");
        }
        assert_eq!(
            family.store.log_calls.load(Ordering::SeqCst) - reads,
            1,
            "one store read for {ANSWERS} answers"
        );
    }
}
