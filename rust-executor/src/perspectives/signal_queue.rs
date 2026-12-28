//! Order and load of the telepresence signals that wait for a key log.
//!
//! A signal whose signature holds but whose signer's key log this executor has not read (a
//! person on another executor) is judged only after the log is read
//! ([`PerspectiveExpression::signers_to_prepare`]). Delivering each such signal from a task of
//! its own would let a later signal of the same sender (which finds the log in the key map
//! already) overtake an earlier one, and start one read of the log per signal. So the signals
//! of a sender that has one waiting go through one queue and one drain task:
//!
//! - **Who joins.** Only a signal whose own signature holds
//!   ([`PerspectiveExpression::signature_holds`], no key log read). The queue is keyed by the
//!   author the signal names, so a signal that fails it is judged invalid and delivered at once
//!   outside every queue: otherwise a forger naming a person would take that person's places
//!   and push out the real signals. A failing link inside a validly signed envelope does not
//!   change this: the author signed the envelope, so the signal is the author's own.
//! - **Order.** While a sender has a queue, every later signal of that sender joins it, also
//!   one that would verify at once. The drain task publishes them in arrival order. A sender
//!   with no queue and a signal that verifies at once publishes it on the spot, as before.
//! - **One read.** The drain task asks for the logs of the signers it has not tried yet, at
//!   most once each, and judges the queued signals on what the key map then holds. The read
//!   itself runs in a task of its own that nothing aborts, so it ends (and caches the log, or
//!   notes the failure in the resolver) whatever the drain does. One read per signer is in
//!   flight at a time for the whole executor: a drain that needs a signer already being read
//!   waits on that read instead of starting another.
//! - **Limits.** [`MAX_QUEUED_PER_SENDER`] signals wait per sender, [`MAX_WAITING_SENDERS_PER_SPACE`]
//!   senders per link language and [`MAX_WAITING_SENDERS`] senders at once: a signal over a
//!   limit is dropped (a signal that stays unverified is dropped by the mesh anyway, and
//!   publishing it out of order could break a call).
//! - **Timeout.** [`LOG_READ_TIMEOUT`] bounds only the drain's wait: past it the signals still
//!   waiting are published in order, as the key map judges them, and the read keeps running.
//!   A later signal of the signer finds the log in the key map (or waits on the same read).
//!   The [`PendingHold`] of a read goes to every drain that waited for it, which keeps it
//!   while it judges its signal; the read task drops its own end when it finishes, so the
//!   hold lives exactly as long as someone still judges by it, and a drain that timed out
//!   judges by the key map and the resolver's pending marks, as a batch with no hold does.

use crate::identity::cache::PendingHold;
use crate::types::PerspectiveExpression;
use futures::future::join_all;
use std::collections::{HashMap, HashSet, VecDeque};
use std::future::Future;
use std::sync::{Arc, Mutex};
use std::time::Duration;
use tokio::sync::watch;

/// The signals one sender may have waiting. A sender is one tenant of a neighbourhood: a call
/// sends tens of signals a second (ICE candidates, offers), and a read of a log is bounded by
/// [`LOG_READ_TIMEOUT`], so a longer queue is a sender that floods, not one that waits.
pub(crate) const MAX_QUEUED_PER_SENDER: usize = 64;

/// The senders of one link language (one space) that may have signals waiting at once. A
/// space has a few dozen tenants at most, each sending through one device at a time; the limit
/// keeps a space that floods with new senders (each costing a drain task and a read) from using
/// up the room of every other space.
pub(crate) const MAX_WAITING_SENDERS_PER_SPACE: usize = 64;

/// The senders that may have signals waiting at once over all spaces: each costs one drain task
/// and a queue of at most [`MAX_QUEUED_PER_SENDER`] signals, so this bounds the memory the
/// queues use. It is well above one space's limit, so a few busy spaces do not crowd out
/// others, but a flood over many spaces still stops.
pub(crate) const MAX_WAITING_SENDERS: usize = 1024;

/// How long a drain waits for the key logs of one signal's signers. Past it the waiting signals
/// are published as the key map judges them (unverified), and no signal of the drain waits
/// again. The read itself is not cut: it runs on, so the log is in the key map for the next
/// signal (a store that needs longer than this for each of its two calls still gets read).
pub(crate) const LOG_READ_TIMEOUT: Duration = Duration::from_secs(3);

/// A `(did:key, anchor)` signer whose log is to be read.
pub(crate) type Signer = (String, Option<u64>);

/// Who sent a signal: the link language it came through and the DID of its author.
#[derive(Clone, PartialEq, Eq, Hash)]
pub(crate) struct SenderKey {
    language_address: String,
    author: String,
}

impl SenderKey {
    pub(crate) fn new(language_address: &str, author: &str) -> Self {
        Self {
            language_address: language_address.to_string(),
            author: author.to_string(),
        }
    }
}

struct Waiting {
    signal: PerspectiveExpression,
    recipient_did: Option<String>,
}

/// What [`SignalQueues::enqueue`] did with a signal.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum Enqueued {
    Queued,
    /// Over [`MAX_QUEUED_PER_SENDER`], [`MAX_WAITING_SENDERS_PER_SPACE`] or
    /// [`MAX_WAITING_SENDERS`] (or the limits of the queues).
    Dropped,
}

/// The queues of the senders that have a signal waiting. A sender's entry exists from its first
/// waiting signal until its drain task has published the last one.
pub(crate) struct SignalQueues {
    senders: Mutex<HashMap<SenderKey, VecDeque<Waiting>>>,
    /// The reads running now, by the signer's DID: each ends by handing its hold (or nothing,
    /// when it panicked) to whoever waits on the receiver. An entry exists from the read's
    /// start until its task ends.
    in_flight: Mutex<HashMap<String, ReadEnd>>,
    max_per_sender: usize,
    max_per_space: usize,
    max_senders: usize,
    read_timeout: Duration,
}

/// The end of a read: `None` while it runs, then the hold it made.
type ReadEnd = watch::Receiver<Option<Arc<PendingHold>>>;

impl SignalQueues {
    pub(crate) fn new() -> Arc<Self> {
        Self::with_limits(
            MAX_QUEUED_PER_SENDER,
            MAX_WAITING_SENDERS_PER_SPACE,
            MAX_WAITING_SENDERS,
            LOG_READ_TIMEOUT,
        )
    }

    pub(crate) fn with_limits(
        max_per_sender: usize,
        max_per_space: usize,
        max_senders: usize,
        read_timeout: Duration,
    ) -> Arc<Self> {
        Arc::new(Self {
            senders: Mutex::new(HashMap::new()),
            in_flight: Mutex::new(HashMap::new()),
            max_per_sender,
            max_per_space,
            max_senders,
            read_timeout,
        })
    }

    /// How many reads run now (tests wait for them to end).
    #[cfg(test)]
    pub(crate) fn reads_in_flight(&self) -> usize {
        self.in_flight.lock().map(|reads| reads.len()).unwrap_or(0)
    }

    /// Starts a read for each signer of `fresh` that has none running (one task for all of
    /// them, which nothing aborts) and returns the ends of the reads that cover `fresh`: the
    /// new one and the running ones. Checked and registered under one lock, so two drains
    /// that need the same signer start one read.
    fn start_reads<R, RF>(self: &Arc<Self>, fresh: Vec<Signer>, read: &R) -> Vec<ReadEnd>
    where
        R: Fn(Vec<Signer>) -> RF,
        RF: Future<Output = PendingHold> + Send + 'static,
    {
        let Ok(mut reads) = self.in_flight.lock() else {
            return Vec::new();
        };
        let mut ends = Vec::new();
        let mut mine = Vec::new();
        for signer in fresh {
            match reads.get(&signer.0) {
                Some(end) => ends.push(end.clone()),
                None => mine.push(signer),
            }
        }
        if mine.is_empty() {
            return ends;
        }
        let (done, end) = watch::channel(None);
        let keys: Vec<String> = mine.iter().map(|(did, _)| did.clone()).collect();
        for key in &keys {
            reads.insert(key.clone(), end.clone());
        }
        ends.push(end);
        let read = read(mine);
        let clear = ClearRead {
            queues: self.clone(),
            keys,
        };
        crate::rt::spawn(async move {
            // Cleared when the task ends, also by a panic (the receivers then see no hold).
            let _clear = clear;
            done.send_replace(Some(Arc::new(read.await)));
        });
        ends
    }

    /// Whether `sender` has signals waiting: a later signal of it must queue behind them.
    pub(crate) fn is_waiting(&self, sender: &SenderKey) -> bool {
        self.senders
            .lock()
            .map(|senders| senders.contains_key(sender))
            .unwrap_or(false)
    }

    /// Queues `signal` behind the signals `sender` has waiting, or starts a drain task with it
    /// as the head. The task reads the logs of the signers it names with `read` (the hold it
    /// returns is kept while the signal is judged) and hands each signal, in order, to
    /// `publish`.
    pub(crate) fn enqueue<R, RF, P, PF>(
        self: &Arc<Self>,
        sender: SenderKey,
        signal: PerspectiveExpression,
        recipient_did: Option<String>,
        read: R,
        publish: P,
    ) -> Enqueued
    where
        R: Fn(Vec<Signer>) -> RF + Send + 'static,
        RF: Future<Output = PendingHold> + Send + 'static,
        P: Fn(PerspectiveExpression, Option<String>) -> PF + Send + 'static,
        PF: Future<Output = ()> + Send + 'static,
    {
        let waiting = Waiting {
            signal,
            recipient_did,
        };
        let Ok(mut senders) = self.senders.lock() else {
            return Enqueued::Dropped;
        };
        if let Some(queue) = senders.get_mut(&sender) {
            if queue.len() >= self.max_per_sender {
                log::warn!(
                    "telepresence signal dropped: {} signals of one sender wait for a key log",
                    self.max_per_sender
                );
                return Enqueued::Dropped;
            }
            queue.push_back(waiting);
            return Enqueued::Queued;
        }
        let in_space = senders
            .keys()
            .filter(|key| key.language_address == sender.language_address)
            .count();
        if in_space >= self.max_per_space {
            log::warn!(
                "telepresence signal dropped: {} senders of one space wait for a key log",
                self.max_per_space
            );
            return Enqueued::Dropped;
        }
        if senders.len() >= self.max_senders {
            log::warn!(
                "telepresence signal dropped: {} senders wait for a key log",
                self.max_senders
            );
            return Enqueued::Dropped;
        }
        senders.insert(sender.clone(), VecDeque::from([waiting]));
        drop(senders);
        crate::rt::spawn(self.clone().drain(sender, read, publish));
        Enqueued::Queued
    }

    async fn drain<R, RF, P, PF>(self: Arc<Self>, sender: SenderKey, read: R, publish: P)
    where
        R: Fn(Vec<Signer>) -> RF,
        RF: Future<Output = PendingHold> + Send + 'static,
        P: Fn(PerspectiveExpression, Option<String>) -> PF,
        PF: Future<Output = ()>,
    {
        // A drain that ends by a panic still frees its sender.
        let mut guard = Release {
            queues: &self,
            sender: &sender,
            armed: true,
        };
        let mut tried: HashSet<String> = HashSet::new();
        let mut gave_up = false;
        loop {
            // Popped and, when none is left, removed under one lock: a signal that arrives
            // later finds the entry (and queues) or finds none (and publishes after all
            // before it).
            let next = {
                let Ok(mut senders) = self.senders.lock() else {
                    return;
                };
                match senders.get_mut(&sender).and_then(VecDeque::pop_front) {
                    Some(next) => next,
                    None => {
                        senders.remove(&sender);
                        guard.armed = false;
                        return;
                    }
                }
            };
            let Waiting {
                mut signal,
                recipient_did,
            } = next;
            signal.verify_signatures();
            if !gave_up && signal.awaits_signer_logs() {
                // Only signers this drain has not asked about: the first signal reads the log,
                // the ones behind it find it in the key map.
                let fresh: Vec<Signer> = signal
                    .signers_to_prepare()
                    .into_iter()
                    .filter(|(did, _)| tried.insert(did.clone()))
                    .collect();
                if !fresh.is_empty() {
                    let ends = self.start_reads(fresh, &read);
                    // Only the wait has a limit; the reads go on. The holds stay here while
                    // the signal is judged.
                    match crate::rt::time::timeout(
                        self.read_timeout,
                        join_all(ends.into_iter().map(wait_for_read)),
                    )
                    .await
                    {
                        Ok(_holds) => signal.verify_signatures(),
                        Err(_) => {
                            gave_up = true;
                            log::warn!(
                                "telepresence signals published unverified: a key log was not read within {:?} (the read goes on)",
                                self.read_timeout
                            );
                        }
                    }
                }
            }
            publish(signal, recipient_did).await;
        }
    }
}

/// Waits for a read to end: the hold it made, `None` when its task died without one.
async fn wait_for_read(mut end: ReadEnd) -> Option<Arc<PendingHold>> {
    let done = end.wait_for(Option::is_some).await.ok()?;
    done.clone()
}

/// Takes a read's signers out of the in-flight map when its task ends.
struct ClearRead {
    queues: Arc<SignalQueues>,
    keys: Vec<String>,
}

impl Drop for ClearRead {
    fn drop(&mut self) {
        if let Ok(mut reads) = self.queues.in_flight.lock() {
            for key in &self.keys {
                reads.remove(key);
            }
        }
    }
}

/// Removes a sender's queue when its drain task ends without having emptied it.
struct Release<'a> {
    queues: &'a SignalQueues,
    sender: &'a SenderKey,
    armed: bool,
}

impl Drop for Release<'_> {
    fn drop(&mut self) {
        if self.armed {
            if let Ok(mut senders) = self.queues.senders.lock() {
                senders.remove(self.sender);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::identity::cache::tests::{store_key, FakeStore, TestLog};
    use crate::identity::cache::KelCache;
    use crate::identity::resolver::Resolver;
    use crate::types::domain::Perspective;
    use crate::types::DecoratedExpressionProof;
    use ad4m_identity_core::build::Signer as _;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use tokio::sync::{mpsc, Notify};

    /// What a test's publish step saw: the timestamp that names the signal, and its verdict.
    type Published = (String, Option<bool>);

    struct World {
        log: TestLog,
        store: Arc<FakeStore>,
        resolver: Arc<Resolver>,
        reads: Arc<AtomicUsize>,
        out: mpsc::UnboundedSender<Published>,
        published: mpsc::UnboundedReceiver<Published>,
        _dir: tempfile::TempDir,
    }

    impl World {
        /// A resolver on a fake store that holds the log of `seed`, whose device key signs the
        /// signals: a person this executor has not read yet.
        fn new(seed: u8) -> Self {
            let log = TestLog::new(seed);
            let dir = tempfile::tempdir().unwrap();
            let cache = Arc::new(
                KelCache::open(
                    dir.path().join("ad4m_db.sqlite"),
                    vec![store_key().multikey()],
                )
                .unwrap(),
            );
            let store = Arc::new(FakeStore::new(log.events.clone()));
            let resolver = Arc::new(Resolver::new(cache, store.clone(), None, false));
            let (out, published) = mpsc::unbounded_channel();
            World {
                log,
                store,
                resolver,
                reads: Arc::new(AtomicUsize::new(0)),
                out,
                published,
                _dir: dir,
            }
        }

        /// The `n`th signal of the device key; `n` names it (its timestamp).
        fn signal(&self, n: u32) -> PerspectiveExpression {
            let key = self.log.device.key();
            let timestamp = format!("2026-01-01T00:00:00.{n:03}Z");
            let data = Perspective { links: vec![] };
            let bytes =
                crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
            PerspectiveExpression {
                author: format!("did:key:{key}"),
                data,
                proof: DecoratedExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(self.log.device.sign(&bytes)),
                    valid: None,
                    invalid: None,
                    anchor: Some(0),
                },
                timestamp,
            }
        }

        /// The `n`th signal of the device key with one link of the device key, as the sender
        /// builds it: the link carries the verdict, person and validity this executor put on it,
        /// and the signature of the signal covers the links in their plain form.
        fn signal_with_link(&self, n: u32) -> PerspectiveExpression {
            use crate::identity::verdict::LinkVerdict;
            let key = self.log.device.key();
            let author = format!("did:key:{key}");
            let timestamp = format!("2026-01-01T00:00:00.{n:03}Z");
            let data = crate::types::Link {
                predicate: Some("ad4m://test".to_string()),
                source: "test://source".to_string(),
                target: format!("test://target/{n}"),
            };
            let link_bytes =
                crate::agent::signatures::anchored_signing_bytes(&data, &timestamp, 0).unwrap();
            let link = crate::types::DecoratedLinkExpression {
                author: author.clone(),
                timestamp: timestamp.clone(),
                data,
                proof: DecoratedExpressionProof {
                    key: format!("{author}#{key}"),
                    signature: hex::encode(self.log.device.sign(&link_bytes)),
                    valid: Some(true),
                    invalid: Some(false),
                    anchor: Some(0),
                },
                status: Some(crate::types::LinkStatus::Shared),
                verdict: Some(LinkVerdict::Valid),
                person: Some("did:scid:coasys:test".to_string()),
                by_bot: Some(true),
            };
            let data = Perspective { links: vec![link] };
            let bytes =
                crate::agent::signatures::anchored_signing_bytes(&data.plain(), &timestamp, 0)
                    .unwrap();
            PerspectiveExpression {
                author,
                data,
                proof: DecoratedExpressionProof {
                    key: format!("did:key:{key}#{key}"),
                    signature: hex::encode(self.log.device.sign(&bytes)),
                    valid: None,
                    invalid: None,
                    anchor: Some(0),
                },
                timestamp,
            }
        }

        fn sender(&self) -> SenderKey {
            self.sender_in("language")
        }

        /// The device key as a sender through the link language `language`.
        fn sender_in(&self, language: &str) -> SenderKey {
            SenderKey::new(language, &format!("did:key:{}", self.log.device.key()))
        }

        /// Queues `signal` with a read through this world's resolver and a publish step that
        /// reports to `published`.
        fn enqueue(&self, queues: &Arc<SignalQueues>, signal: PerspectiveExpression) -> Enqueued {
            self.enqueue_as(queues, self.sender(), signal)
        }

        /// [`World::enqueue`] for another sender (another space, the same signer).
        fn enqueue_as(
            &self,
            queues: &Arc<SignalQueues>,
            sender: SenderKey,
            signal: PerspectiveExpression,
        ) -> Enqueued {
            let (resolver, reads, out) =
                (self.resolver.clone(), self.reads.clone(), self.out.clone());
            queues.enqueue(
                sender,
                signal,
                None,
                move |signers| {
                    let (resolver, reads) = (resolver.clone(), reads.clone());
                    async move {
                        reads.fetch_add(1, Ordering::SeqCst);
                        crate::identity::with_test_resolver(resolver, async move {
                            crate::identity::prepare_signers(&signers).await
                        })
                        .await
                    }
                },
                move |signal, _| {
                    let out = out.clone();
                    async move {
                        let _ = out.send((signal.timestamp.clone(), signal.proof.valid));
                    }
                },
            )
        }

        async fn next(&mut self) -> Published {
            tokio::time::timeout(Duration::from_secs(30), self.published.recv())
                .await
                .expect("a signal is published")
                .expect("the channel is open")
        }
    }

    async fn wait_until_free(queues: &SignalQueues, sender: &SenderKey) {
        tokio::time::timeout(Duration::from_secs(30), async {
            while queues.is_waiting(sender) {
                tokio::task::yield_now().await;
            }
        })
        .await
        .expect("the sender's queue is removed once drained");
    }

    /// Signals A (an unknown signer, its read held), B and C (B bad, so it needs no read) of
    /// one sender are published in order A, B, C, and the queue is gone after.
    #[tokio::test]
    async fn signals_of_a_sender_are_published_in_arrival_order() {
        let mut world = World::new(173);
        let queues = SignalQueues::new();
        let entered = Arc::new(Notify::new());
        let release = Arc::new(Notify::new());
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));

        let a = world.signal(1);
        let mut b = world.signal(2);
        b.proof.signature = hex::encode([0u8; 64]);
        let c = world.signal(3);
        assert_eq!(world.enqueue(&queues, a), Enqueued::Queued);
        entered.notified().await;
        assert!(queues.is_waiting(&world.sender()));
        assert_eq!(world.enqueue(&queues, b), Enqueued::Queued);
        assert_eq!(world.enqueue(&queues, c), Enqueued::Queued);
        release.notify_one();

        assert_eq!(
            world.next().await,
            ("2026-01-01T00:00:00.001Z".into(), Some(true))
        );
        assert_eq!(
            world.next().await,
            ("2026-01-01T00:00:00.002Z".into(), Some(false))
        );
        assert_eq!(
            world.next().await,
            ("2026-01-01T00:00:00.003Z".into(), Some(true))
        );
        wait_until_free(&queues, &world.sender()).await;
    }

    /// Many signals of one unknown signer cost one read of the store, by the drain's single
    /// call to the resolver.
    #[tokio::test]
    async fn signals_of_one_unknown_signer_cause_one_read() {
        let mut world = World::new(174);
        let queues = SignalQueues::new();
        let entered = Arc::new(Notify::new());
        let release = Arc::new(Notify::new());
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        for n in 1..=10 {
            let signal = world.signal(n);
            assert_eq!(world.enqueue(&queues, signal), Enqueued::Queued);
            if n == 1 {
                entered.notified().await;
            }
        }
        release.notify_one();
        for n in 1..=10 {
            let (timestamp, valid) = world.next().await;
            assert_eq!(timestamp, format!("2026-01-01T00:00:00.{n:03}Z"));
            assert_eq!(valid, Some(true));
        }
        assert_eq!(world.reads.load(Ordering::SeqCst), 1);
        assert_eq!(world.store.log_calls.load(Ordering::SeqCst), 1);
        assert_eq!(world.store.key_owner_calls.load(Ordering::SeqCst), 1);
        wait_until_free(&queues, &world.sender()).await;
    }

    async fn wait_for_reads_to_end(queues: &SignalQueues) {
        tokio::time::timeout(Duration::from_secs(30), async {
            while queues.reads_in_flight() > 0 {
                tokio::task::yield_now().await;
            }
        })
        .await
        .expect("the read ends");
    }

    /// A store that answers after the timeout: the signals waiting go out unverified at the
    /// timeout, the read still ends and caches the log, and a later signal of the sender is
    /// verified with no second read.
    #[tokio::test]
    async fn a_read_that_ends_after_the_timeout_serves_the_next_signal() {
        let mut world = World::new(177);
        let queues = SignalQueues::with_limits(8, 8, 8, Duration::from_millis(50));
        let entered = Arc::new(Notify::new());
        let release = Arc::new(Notify::new());
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let first = world.signal(1);
        assert_eq!(world.enqueue(&queues, first), Enqueued::Queued);
        entered.notified().await;
        let second = world.signal(2);
        assert_eq!(world.enqueue(&queues, second), Enqueued::Queued);
        for n in 1..=2 {
            let (timestamp, valid) = world.next().await;
            assert_eq!(timestamp, format!("2026-01-01T00:00:00.{n:03}Z"));
            assert_ne!(valid, Some(true));
        }
        wait_until_free(&queues, &world.sender()).await;
        // The drain is gone and the read still waits on the store.
        assert_eq!(queues.reads_in_flight(), 1);
        release.notify_one();
        wait_for_reads_to_end(&queues).await;

        let third = world.signal(3);
        assert_eq!(world.enqueue(&queues, third), Enqueued::Queued);
        assert_eq!(
            world.next().await,
            ("2026-01-01T00:00:00.003Z".into(), Some(true))
        );
        assert_eq!(world.reads.load(Ordering::SeqCst), 1);
        assert_eq!(world.store.log_calls.load(Ordering::SeqCst), 1);
        assert_eq!(world.store.key_owner_calls.load(Ordering::SeqCst), 1);
        wait_until_free(&queues, &world.sender()).await;
    }

    /// Two drains (two senders of one signer, in two spaces) that need the signer while its read
    /// runs cause one read, and both are verified by it.
    #[tokio::test]
    async fn two_drains_for_one_unknown_signer_cause_one_read() {
        let mut world = World::new(178);
        let queues = SignalQueues::new();
        let entered = Arc::new(Notify::new());
        let release = Arc::new(Notify::new());
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let (first, second) = (world.signal(1), world.signal(2));
        let other = SenderKey::new("other language", &world.signal(2).author);
        assert_eq!(world.enqueue(&queues, first), Enqueued::Queued);
        entered.notified().await;
        assert_eq!(world.enqueue_as(&queues, other, second), Enqueued::Queued);
        release.notify_one();
        let mut seen = vec![world.next().await, world.next().await];
        seen.sort();
        assert_eq!(
            seen,
            vec![
                ("2026-01-01T00:00:00.001Z".to_string(), Some(true)),
                ("2026-01-01T00:00:00.002Z".to_string(), Some(true)),
            ]
        );
        assert_eq!(world.reads.load(Ordering::SeqCst), 1);
        assert_eq!(world.store.log_calls.load(Ordering::SeqCst), 1);
        assert_eq!(world.store.key_owner_calls.load(Ordering::SeqCst), 1);
        wait_until_free(&queues, &world.sender()).await;
        wait_for_reads_to_end(&queues).await;
    }

    /// One space that fills its limit of waiting senders does not stop a sender of another
    /// space; the overall limit still holds.
    #[tokio::test]
    async fn a_space_at_its_sender_limit_leaves_room_for_other_spaces() {
        let world = World::new(179);
        let queues = SignalQueues::with_limits(8, 2, 3, Duration::from_secs(30));
        let entered = Arc::new(Notify::new());
        // Never released: the senders stay waiting.
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), Arc::new(Notify::new())));
        let signal = world.signal(1);
        let sender = |space: &str, n: u8| SenderKey::new(space, &format!("{}-{n}", signal.author));
        for n in 0..2 {
            assert_eq!(
                world.enqueue_as(&queues, sender("busy", n), signal.clone()),
                Enqueued::Queued
            );
        }
        entered.notified().await;
        assert_eq!(
            world.enqueue_as(&queues, sender("busy", 2), signal.clone()),
            Enqueued::Dropped
        );
        assert_eq!(
            world.enqueue_as(&queues, sender("quiet", 0), signal.clone()),
            Enqueued::Queued
        );
        // The overall limit of 3: a fourth waiting sender of any space is dropped.
        assert_eq!(
            world.enqueue_as(&queues, sender("third", 0), signal.clone()),
            Enqueued::Dropped
        );
    }

    /// A store that never answers: the waiting signals are published in order, unverified,
    /// once the wait times out, with one read in flight (not one per signal), and a signal of
    /// the sender that comes later waits on that read instead of starting another.
    #[tokio::test]
    async fn a_store_that_never_answers_delivers_the_signals_unverified_in_order() {
        let mut world = World::new(175);
        let queues = SignalQueues::with_limits(8, 8, 8, Duration::from_millis(50));
        let entered = Arc::new(Notify::new());
        // Never released.
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), Arc::new(Notify::new())));
        let first = world.signal(1);
        assert_eq!(world.enqueue(&queues, first), Enqueued::Queued);
        entered.notified().await;
        for n in 2..=4 {
            let signal = world.signal(n);
            assert_eq!(world.enqueue(&queues, signal), Enqueued::Queued);
        }
        for n in 1..=4 {
            let (timestamp, valid) = world.next().await;
            assert_eq!(timestamp, format!("2026-01-01T00:00:00.{n:03}Z"));
            assert_ne!(valid, Some(true));
        }
        assert_eq!(world.reads.load(Ordering::SeqCst), 1);
        assert_eq!(world.store.log_calls.load(Ordering::SeqCst), 1);
        wait_until_free(&queues, &world.sender()).await;
        assert_eq!(queues.reads_in_flight(), 1);
        let later = world.signal(5);
        assert_eq!(world.enqueue(&queues, later), Enqueued::Queued);
        let (timestamp, valid) = world.next().await;
        assert_eq!(timestamp, "2026-01-01T00:00:00.005Z");
        assert_ne!(valid, Some(true));
        assert_eq!(world.reads.load(Ordering::SeqCst), 1);
        assert_eq!(world.store.log_calls.load(Ordering::SeqCst), 1);
    }

    /// Over the limit of a sender's queue, the newest signal is dropped and the others keep
    /// their order; over the limit of waiting senders, a new sender's signal is dropped.
    #[tokio::test]
    async fn a_signal_over_a_limit_is_dropped() {
        let mut world = World::new(176);
        let queues = SignalQueues::with_limits(2, 8, 1, LOG_READ_TIMEOUT);
        let entered = Arc::new(Notify::new());
        let release = Arc::new(Notify::new());
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let first = world.signal(1);
        assert_eq!(world.enqueue(&queues, first), Enqueued::Queued);
        // The head is popped and its read held: two more may wait.
        entered.notified().await;
        let (second, third, fourth) = (world.signal(2), world.signal(3), world.signal(4));
        assert_eq!(world.enqueue(&queues, second), Enqueued::Queued);
        assert_eq!(world.enqueue(&queues, third), Enqueued::Queued);
        assert_eq!(world.enqueue(&queues, fourth), Enqueued::Dropped);
        // Another sender, over the limit of one waiting sender.
        let other = world.signal(5);
        let dropped = queues.enqueue(
            SenderKey::new("other", &other.author),
            other,
            None,
            |_| async { PendingHold::none() },
            |_, _| async {},
        );
        assert_eq!(dropped, Enqueued::Dropped);
        release.notify_one();
        for n in 1..=3 {
            let (timestamp, _) = world.next().await;
            assert_eq!(timestamp, format!("2026-01-01T00:00:00.{n:03}Z"));
        }
        wait_until_free(&queues, &world.sender()).await;
        assert!(
            world.published.try_recv().is_err(),
            "the fourth was dropped"
        );
    }

    /// A perspective of a neighbourhood whose link language is `language`, registered as the
    /// handler of that language, with one owner. Returns its uuid.
    fn register_space(language: &str) -> String {
        use crate::perspectives::perspective_instance::PerspectiveInstance;
        let mut handle = crate::types::PerspectiveHandle {
            uuid: format!("{language}-perspective"),
            owners: Some(vec!["did:key:owner".to_string()]),
            ..Default::default()
        };
        let mut neighbourhood = crate::types::DecoratedNeighbourhoodExpression::default();
        neighbourhood.data.link_language = language.to_string();
        handle.neighbourhood = Some(neighbourhood);
        let uuid = handle.uuid.clone();
        crate::perspectives::register_link_language_perspective(
            language.to_string(),
            handle.clone(),
        );
        crate::perspectives::register_perspective(
            uuid.clone(),
            PerspectiveInstance::new(handle, None),
        );
        uuid
    }

    /// The `(timestamp, valid)` of a published signal event of `perspective`.
    fn signal_of(event: &crate::events::Event, perspective: &str) -> Option<Published> {
        if event.perspective.as_deref() != Some(perspective) {
            return None;
        }
        let signal = &event.payload["signal"];
        Some((
            signal["timestamp"].as_str()?.to_string(),
            signal["proof"]["valid"].as_bool(),
        ))
    }

    /// A signal naming a sender whose signature does not hold never takes a place of that
    /// sender's queue: with the queue of one sender full of forged signals' worth, the real
    /// sender's next signals still queue and are published in order, and the forged ones are
    /// published at once as invalid.
    #[tokio::test]
    async fn forged_signals_do_not_take_the_places_of_the_sender_they_name() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let world = World::new(180);
        let language = format!("forged-fill-{}", uuid::Uuid::new_v4());
        let perspective = register_space(&language);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        // Room for the head's drain and three waiting signals; a forged signal that took a
        // place would push a real one out.
        let queues = SignalQueues::with_limits(3, 8, 8, LOG_READ_TIMEOUT);
        let entered = Arc::new(Notify::new());
        let release = Arc::new(Notify::new());
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));
        let handle = |signal: PerspectiveExpression| {
            let (resolver, reads) = (world.resolver.clone(), world.reads.clone());
            crate::perspectives::handle_telepresence_signal_on(
                &queues,
                signal,
                language.clone(),
                None,
                move |signers| {
                    let (resolver, reads) = (resolver.clone(), reads.clone());
                    async move {
                        reads.fetch_add(1, Ordering::SeqCst);
                        crate::identity::with_test_resolver(resolver, async move {
                            crate::identity::prepare_signers(&signers).await
                        })
                        .await
                    }
                },
            )
        };

        handle(world.signal(1));
        entered.notified().await;
        assert!(queues.is_waiting(&world.sender_in(&language)));
        let forged = |n: u32| {
            let mut signal = world.signal(n);
            signal.proof.signature = hex::encode([7u8; 64]);
            signal
        };
        for n in 100..100 + 3 * MAX_QUEUED_PER_SENDER as u32 {
            handle(forged(n));
        }
        for n in 2..=4 {
            handle(world.signal(n));
        }
        // A fifth would be over the limit of 3 waiting: the limit still holds for real ones.
        handle(world.signal(5));

        // The forged signals were published at once, invalid, before the read ends.
        let mut forged_seen = 0;
        while let Ok(event) = events.try_recv() {
            if let Some((timestamp, valid)) = signal_of(&event, &perspective) {
                assert_eq!(valid, Some(false), "{timestamp}");
                assert!(timestamp.as_str() >= "2026-01-01T00:00:00.100Z");
                forged_seen += 1;
            }
        }
        assert_eq!(forged_seen, 3 * MAX_QUEUED_PER_SENDER);

        release.notify_one();
        let mut real = Vec::new();
        tokio::time::timeout(Duration::from_secs(30), async {
            while real.len() < 4 {
                let event = events.recv().await.expect("the channel is open");
                if let Some(seen) = signal_of(&event, &perspective) {
                    real.push(seen);
                }
            }
        })
        .await
        .expect("the real signals are published");
        assert_eq!(
            real,
            (1..=4)
                .map(|n| (format!("2026-01-01T00:00:00.{n:03}Z"), Some(true)))
                .collect::<Vec<_>>(),
            "the head and the three waiting signals, in order, the fifth dropped"
        );
        wait_until_free(&queues, &world.sender_in(&language)).await;
        assert!(
            events
                .try_recv()
                .map_or(true, |event| signal_of(&event, &perspective).is_none()),
            "nothing else is published"
        );
        assert_eq!(world.reads.load(Ordering::SeqCst), 1);
        crate::perspectives::unregister_perspective(&perspective);
    }

    /// A forged signal starts no read of a key log and leaves no queue behind, whether or not
    /// a perspective handle is cached for its link language.
    #[tokio::test]
    async fn a_forged_signal_starts_no_key_log_read() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let world = World::new(181);
        let language = format!("forged-alone-{}", uuid::Uuid::new_v4());
        let queues = SignalQueues::new();
        let mut forged = world.signal(1);
        forged.proof.signature = hex::encode([7u8; 64]);
        let (resolver, reads) = (world.resolver.clone(), world.reads.clone());
        let read = move |signers: Vec<Signer>| {
            let (resolver, reads) = (resolver.clone(), reads.clone());
            async move {
                reads.fetch_add(1, Ordering::SeqCst);
                crate::identity::with_test_resolver(resolver, async move {
                    crate::identity::prepare_signers(&signers).await
                })
                .await
            }
        };
        // No handle cached: the lookup path finds no perspective and drops it, unqueued.
        let lookup = crate::perspectives::handle_telepresence_signal_on(
            &queues,
            forged.clone(),
            language.clone(),
            None,
            read.clone(),
        )
        .expect("the lookup of the perspective runs as a task");
        tokio::time::timeout(Duration::from_secs(30), lookup)
            .await
            .expect("the lookup ends")
            .expect("the lookup does not panic");
        assert!(!queues.is_waiting(&world.sender_in(&language)));
        // A handle cached: published at once.
        let perspective = register_space(&language);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        crate::perspectives::handle_telepresence_signal_on(
            &queues,
            forged,
            language.clone(),
            None,
            read,
        );
        let event = events.try_recv().expect("published at once");
        assert_eq!(
            signal_of(&event, &perspective),
            Some(("2026-01-01T00:00:00.001Z".to_string(), Some(false)))
        );
        assert!(!queues.is_waiting(&world.sender_in(&language)));
        assert_eq!(queues.reads_in_flight(), 0);
        assert_eq!(world.reads.load(Ordering::SeqCst), 0);
        assert_eq!(world.store.log_calls.load(Ordering::SeqCst), 0);
        assert_eq!(world.store.key_owner_calls.load(Ordering::SeqCst), 0);
        crate::perspectives::unregister_perspective(&perspective);
    }

    /// A signal as p-diff-sync's zome hands it over: its links are plain link expressions, with
    /// no verdict, person or bot mark, and `valid` and `invalid` null.
    fn through_the_zome(signal: &PerspectiveExpression) -> PerspectiveExpression {
        let mut value = serde_json::to_value(signal).unwrap();
        value["data"] = serde_json::to_value(signal.data.plain()).unwrap();
        for link in value["data"]["links"].as_array_mut().unwrap() {
            link["proof"]["valid"] = serde_json::Value::Null;
            link["proof"]["invalid"] = serde_json::Value::Null;
        }
        let received: PerspectiveExpression = serde_json::from_value(value).unwrap();
        let link = &received.data.links[0];
        assert_eq!(
            (&link.verdict, &link.person, &link.by_bot, &link.proof.valid),
            (&None, &None, &None, &None),
            "what the zome does not carry is gone"
        );
        received
    }

    /// Handles `signal` of `language` on `queues` with a read through this world's resolver.
    fn handle(
        world: &World,
        queues: &Arc<SignalQueues>,
        language: &str,
        signal: PerspectiveExpression,
    ) -> Option<crate::rt::JoinHandle<()>> {
        let (resolver, reads) = (world.resolver.clone(), world.reads.clone());
        crate::perspectives::handle_telepresence_signal_on(
            queues,
            signal,
            language.to_string(),
            None,
            move |signers| {
                let (resolver, reads) = (resolver.clone(), reads.clone());
                async move {
                    reads.fetch_add(1, Ordering::SeqCst);
                    crate::identity::with_test_resolver(resolver, async move {
                        crate::identity::prepare_signers(&signers).await
                    })
                    .await
                }
            },
        )
    }

    /// The first call messages of a person from another executor: the signal carries a link,
    /// the zome strips it to its plain form, and the signer's log is not read yet. The signal's
    /// own signature holds, so it is queued, starts one log read and comes out valid.
    #[tokio::test]
    async fn a_signal_with_a_link_through_the_zome_is_queued_and_verified_after_the_log_read() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let world = World::new(182);
        let language = format!("zome-one-{}", uuid::Uuid::new_v4());
        let perspective = register_space(&language);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let queues = SignalQueues::new();
        let entered = Arc::new(Notify::new());
        let release = Arc::new(Notify::new());
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));

        let received = through_the_zome(&world.signal_with_link(1));
        assert!(
            received.signature_holds(),
            "the envelope holds on the plain links"
        );
        assert!(handle(&world, &queues, &language, received).is_none());
        entered.notified().await;
        assert!(queues.is_waiting(&world.sender_in(&language)), "queued");
        release.notify_one();

        let seen = tokio::time::timeout(Duration::from_secs(30), async {
            loop {
                let event = events.recv().await.expect("the channel is open");
                if let Some(seen) = signal_of(&event, &perspective) {
                    return seen;
                }
            }
        })
        .await
        .expect("the signal is published");
        assert_eq!(seen, ("2026-01-01T00:00:00.001Z".to_string(), Some(true)));
        assert_eq!(world.reads.load(Ordering::SeqCst), 1, "one log read");
        assert_eq!(world.store.log_calls.load(Ordering::SeqCst), 1);
        wait_until_free(&queues, &world.sender_in(&language)).await;
        crate::perspectives::unregister_perspective(&perspective);
    }

    /// The same signal behind an earlier one of its sender that waits for the log: it queues
    /// behind it, and they come out in arrival order.
    #[tokio::test]
    async fn a_signal_with_a_link_through_the_zome_keeps_its_place_behind_an_earlier_one() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let world = World::new(183);
        let language = format!("zome-order-{}", uuid::Uuid::new_v4());
        let perspective = register_space(&language);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let queues = SignalQueues::new();
        let entered = Arc::new(Notify::new());
        let release = Arc::new(Notify::new());
        *world.store.pause_store.lock().unwrap() = Some((entered.clone(), release.clone()));

        assert!(handle(&world, &queues, &language, world.signal(1)).is_none());
        entered.notified().await;
        for n in 2..=3 {
            let received = through_the_zome(&world.signal_with_link(n));
            assert!(handle(&world, &queues, &language, received).is_none());
        }
        release.notify_one();

        let mut seen = Vec::new();
        tokio::time::timeout(Duration::from_secs(30), async {
            while seen.len() < 3 {
                let event = events.recv().await.expect("the channel is open");
                if let Some(one) = signal_of(&event, &perspective) {
                    seen.push(one);
                }
            }
        })
        .await
        .expect("the signals are published");
        assert_eq!(
            seen,
            (1..=3)
                .map(|n| (format!("2026-01-01T00:00:00.{n:03}Z"), Some(true)))
                .collect::<Vec<_>>()
        );
        assert_eq!(world.reads.load(Ordering::SeqCst), 1);
        wait_until_free(&queues, &world.sender_in(&language)).await;
        crate::perspectives::unregister_perspective(&perspective);
    }

    /// A forged envelope that reuses a real link of the person is forged: a link that holds
    /// is no pass for the signal. Neither a made-up signature nor the real signature of another
    /// signal over other links holds, and neither joins a queue or starts a read.
    #[tokio::test]
    async fn a_forged_envelope_that_reuses_a_real_link_of_the_person_is_forged() {
        crate::test_utils::setup_wallet();
        crate::test_utils::setup_agent();
        let world = World::new(184);
        let language = format!("zome-forged-{}", uuid::Uuid::new_v4());
        let perspective = register_space(&language);
        let mut events = crate::pubsub::get_global_pubsub().await.subscribe_events();
        let queues = SignalQueues::new();

        let real = world.signal_with_link(1);
        let mut made_up = through_the_zome(&real);
        made_up.proof.signature = hex::encode([7u8; 64]);
        // The real signature of a signal, over its own link, around another link of the person.
        let mut swapped = through_the_zome(&real);
        swapped.data.links = through_the_zome(&world.signal_with_link(2)).data.links;
        for forged in [made_up, swapped] {
            assert!(!forged.signature_holds());
            assert!(
                crate::types::LinkExpression::from(forged.data.links[0].clone()).signature_holds(),
                "the link is a real one"
            );
            assert!(handle(&world, &queues, &language, forged).is_none());
            let event = events.try_recv().expect("published at once");
            assert_eq!(
                signal_of(&event, &perspective).map(|(_, valid)| valid),
                Some(Some(false))
            );
        }
        assert!(!queues.is_waiting(&world.sender_in(&language)));
        assert_eq!(queues.reads_in_flight(), 0);
        assert_eq!(world.reads.load(Ordering::SeqCst), 0);
        crate::perspectives::unregister_perspective(&perspective);
    }
}
