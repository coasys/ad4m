//! Whose key an author's is, for an agent that reads what others wrote: the root identity
//! (`did:scid`) whose log lists the key, whether the key is a bot's, and whether it is the
//! reading agent's own identity. The MCP tools give these facts beside each author.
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
use super::resolver::{device_key_id, multikey_of, Resolver};

/// How long one answer waits for the store's reads (not the whole call). Past it the answer says
/// `"unknown"` where it has to; the reads go on and fill the key map for the next answer.
pub const AUTHORS_WAIT: Duration = Duration::from_secs(2);

/// Whether an author's key and the reading agent's key speak for one identity now.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SameIdentity {
    Yes,
    No,
    /// The store did not confirm the log for this answer: it did not answer in time, answered
    /// less or another branch, or a fork of the log is recorded.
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
/// Asks the store only for what an answer needs: the keys the key map does not know (`me` among
/// them, each once, at most [`super::resolver::DISCOVERY_PER_BATCH`] in one answer), another
/// identity's log once it is older than [`super::resolver::ADMIT_FRESHNESS`], and one read
/// of `me`'s own log when an author is listed in it, the only thing a `true` rests on. A
/// confirmation from an earlier read does not serve: the store may be gone or forked since. A key
/// never leaves its log, so another identity's cached log is enough for `false`; it is re-read
/// for `key_removed`.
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
    let mut asked: Vec<&str> = Vec::new();
    for did in std::iter::once(&me).chain(dids) {
        if !asked.contains(did) {
            asked.push(did);
        }
    }
    let unknown: Vec<(String, Option<u64>)> = asked
        .iter()
        .filter(|did| {
            multikey_of(did).is_some_and(|key| matches!(map.lookup(key), KeyLookup::Unknown))
        })
        .map(|did| (did.to_string(), None))
        .collect();
    let me_key = multikey_of(me).map(str::to_string);
    let author_keys: Vec<String> = dids
        .iter()
        .filter_map(|did| multikey_of(did))
        .map(str::to_string)
        .collect();
    // In a task of its own: a read that outlasts `wait` still ends in the key map.
    let reads = crate::rt::spawn({
        let (resolver, map) = (resolver.clone(), map.clone());
        async move {
            let hold = resolver.prepare_at(&unknown, now).await;
            let listed = |key: &str| match map.lookup(key) {
                KeyLookup::Listed { scid, .. } => Some(scid),
                _ => None,
            };
            let mine = me_key.as_deref().and_then(listed);
            // The other identities' logs: a removed key shows once its log is read again.
            let mut others: Vec<String> = author_keys
                .iter()
                .filter_map(|key| listed(key))
                .filter(|scid| Some(scid) != mine.as_ref())
                .collect();
            others.sort_unstable();
            others.dedup();
            let confirm = async {
                let mine = mine.clone()?;
                if !author_keys
                    .iter()
                    .any(|k| listed(k).as_ref() == Some(&mine))
                {
                    return None;
                }
                let log = resolver.confirmed_log(&mine).await;
                log.map(|log| (mine, log))
            };
            let ((), confirmed) = tokio::join!(resolver.reread_stale(&others, now), confirm);
            // The hold keeps what was read in the map until the answer is made.
            (hold, confirmed)
        }
    });
    let read = crate::rt::time::timeout(wait, reads).await;
    let confirmed = match &read {
        Ok(Ok((_, confirmed))) => confirmed.as_ref(),
        _ => None,
    };
    for did in dids {
        if let Some(found) = facts_of(&map, me, did, confirmed) {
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

/// The facts about `did` by what `map` holds, with no I/O. `confirmed`: `me`'s log as the store
/// answered it for this answer. Both keys of a `true` are read from that one log.
fn facts_of(
    map: &KeyMap,
    me: &str,
    did: &str,
    confirmed: Option<&(String, TrustedLog)>,
) -> Option<AuthorFacts> {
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
    let confirmed = confirmed.filter(|(mine, _)| *mine == scid);
    let log: &TrustedLog = confirmed.map_or(&*log, |(_, log)| log);
    let (bot, valid) = device_in(log, multikey_of(did)?)?;
    #[cfg(test)]
    tests::after_author_lookup();
    // A key is in one log only, so `me` is judged in the author's.
    let same_identity_as_you = match multikey_of(me).filter(|_| valid) {
        None => SameIdentity::No,
        Some(key) => match device_in(log, key) {
            Some((_, true)) if confirmed.is_some() => SameIdentity::Yes,
            // An unconfirmed head may miss a revocation of either key.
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
    use crate::identity::resolver::ADMIT_FRESHNESS;
    use crate::identity::service::now;
    use ad4m_identity_core::build::{revoke, unlink_self};
    use serde_json::{json, Value};
    use std::sync::atomic::Ordering;
    use tokio::sync::Notify;

    thread_local! {
        /// Runs once, after [`facts_of`] read the author's log.
        static AFTER_AUTHOR_LOOKUP: std::cell::RefCell<Option<Box<dyn FnOnce()>>> = Default::default();
    }

    pub(super) fn after_author_lookup() {
        if let Some(run) = AFTER_AUTHOR_LOOKUP.take() {
            run();
        }
    }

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
        let later = now() + ADMIT_FRESHNESS + 5;
        assert_eq!(
            family.told_at(&family.person, later).await,
            json!({
                "identity": family.identity(),
                "bot": false,
                "same_identity_as_you": "unknown",
            })
        );
        let told = family.told_at(&did(&other.device), later).await;
        assert_eq!(told["same_identity_as_you"], false, "{told}");
    }

    /// The confirmation is seconds old, and the store is gone: the key may be removed there.
    #[tokio::test]
    async fn an_outage_inside_the_freshness_window_is_never_true() {
        let family = Family::new(63);
        assert_eq!(
            family.told(&family.person).await["same_identity_as_you"],
            true
        );
        family.store.store_down.store(true, Ordering::SeqCst);
        let told = family.told(&family.person).await;
        assert_eq!(told["same_identity_as_you"], "unknown", "{told}");
        assert_eq!(told["identity"], family.identity(), "{told}");
    }

    /// The store serves another event at a seq the cache holds: the cached branch still lists the
    /// person's key, and nothing says which branch is theirs. It stays so once the fork is recorded.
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
        let told = family.told(&family.person).await;
        assert_eq!(told["same_identity_as_you"], "unknown", "{told}");
        *family.store.events.lock().unwrap() = ours;
        let told = family.told(&family.person).await;
        assert_eq!(told["same_identity_as_you"], "unknown", "{told}");
    }

    /// The read times out, and a newer head revoking the author lands while the answer is made:
    /// the author's validity from before and the confirmation from after make no `true`.
    #[tokio::test]
    async fn a_revocation_published_while_the_answer_is_made_is_not_true() {
        let mut family = Family::new(69);
        assert_eq!(
            family.told(&family.person).await["same_identity_as_you"],
            true
        );
        let later = now() + ADMIT_FRESHNESS + 5;
        family.revoke("d1");
        let chain = family.log.chain();
        let revoked = TrustedLog {
            state: chain.state().clone(),
            trusted: chain.head().seq,
        };
        let (map, scid) = (family.resolver.key_map().clone(), family.log.scid());
        AFTER_AUTHOR_LOOKUP.set(Some(Box::new(move || {
            assert!(map.publish_newer(&scid, revoked, Some(later)).is_some());
        })));
        family
            .store
            .stall_for
            .lock()
            .unwrap()
            .insert(family.identity(), Default::default());
        let facts = authors_at(
            &family.resolver,
            &family.me,
            &[&family.person],
            later,
            Duration::from_millis(50),
        )
        .await;
        assert_ne!(
            facts[&family.person].same_identity_as_you,
            SameIdentity::Yes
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

    /// Answers that wait on a failing read share the failure of the next one: the queue ends
    /// after two reads, however many wait.
    #[tokio::test]
    async fn answers_waiting_on_a_failing_store_do_not_read_it_one_by_one() {
        let family = Family::new(84);
        accept_signed(&family.resolver_cache(), &family.log.events).await;
        let (entered, release) = (Arc::new(Notify::new()), Arc::new(Notify::new()));
        *family.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let scid = family.log.scid();
        let ask = || {
            let (resolver, scid) = (family.resolver.clone(), scid.clone());
            tokio::spawn(async move { resolver.confirmed_log(&scid).await.is_some() })
        };
        let first = ask();
        entered.notified().await;
        let waiting = [ask(), ask(), ask()];
        // One thread: each runs up to the gate before this task goes on.
        tokio::task::yield_now().await;
        family.store.store_down.store(true, Ordering::SeqCst);
        release.notify_one();
        for answer in std::iter::once(first).chain(waiting) {
            assert!(!answer.await.unwrap());
        }
        assert_eq!(family.store.log_calls.load(Ordering::SeqCst), 2);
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
        // The first read of the log, and one confirmation for each answer.
        assert_eq!(family.store.log_calls.load(Ordering::SeqCst), 4);
    }
}
