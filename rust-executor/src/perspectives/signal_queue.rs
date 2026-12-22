//! Order and load of the telepresence signals that wait for a key log.
//!
//! A signal whose signature holds but whose signer's key log this executor has not read (a
//! person on another executor) is judged only after the log is read
//! ([`PerspectiveExpression::signers_to_prepare`]). Delivering each such signal from a task of
//! its own would let a later signal of the same sender (which finds the log in the key map
//! already) overtake an earlier one, and start one read of the log per signal. So the signals
//! of a sender that has one waiting go through one queue and one drain task:
//!
//! - **Order.** While a sender has a queue, every later signal of that sender joins it, also
//!   one that would verify at once. The drain task publishes them in arrival order. A sender
//!   with no queue and a signal that verifies at once publishes it on the spot, as before.
//! - **One read.** The drain task reads the logs of the signers it has not tried yet, at most
//!   once each, and judges the queued signals on what the key map then holds.
//! - **Limits.** [`MAX_QUEUED_PER_SENDER`] signals wait per sender and [`MAX_WAITING_SENDERS`]
//!   senders at once: a signal over a limit is dropped (a signal that stays unverified is
//!   dropped by the mesh anyway, and publishing it out of order could break a call).
//!   A read that does not answer within [`LOG_READ_TIMEOUT`] ends all reads of that drain:
//!   the signals still waiting are published in order, as the key map judges them.

use crate::identity::cache::PendingHold;
use crate::types::PerspectiveExpression;
use std::collections::{HashMap, HashSet, VecDeque};
use std::future::Future;
use std::sync::{Arc, Mutex};
use std::time::Duration;

/// The signals one sender may have waiting. A sender is one tenant of a neighbourhood: a call
/// sends tens of signals a second (ICE candidates, offers), and a read of a log is bounded by
/// [`LOG_READ_TIMEOUT`], so a longer queue is a sender that floods, not one that waits.
pub(crate) const MAX_QUEUED_PER_SENDER: usize = 64;

/// The senders that may have signals waiting at once: each costs one drain task and at most one
/// read of the store at a time.
pub(crate) const MAX_WAITING_SENDERS: usize = 256;

/// How long a drain waits for the key logs of one signal's signers. Past it the waiting signals
/// are published as the key map judges them (unverified), and no signal of the drain reads
/// again: the resolver's breaker and pending marks decide the next read.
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
    /// Over [`MAX_QUEUED_PER_SENDER`] or [`MAX_WAITING_SENDERS`] (or the limits of the queues).
    Dropped,
}

/// The queues of the senders that have a signal waiting. A sender's entry exists from its first
/// waiting signal until its drain task has published the last one.
pub(crate) struct SignalQueues {
    senders: Mutex<HashMap<SenderKey, VecDeque<Waiting>>>,
    max_per_sender: usize,
    max_senders: usize,
    read_timeout: Duration,
}

impl SignalQueues {
    pub(crate) fn new() -> Arc<Self> {
        Self::with_limits(MAX_QUEUED_PER_SENDER, MAX_WAITING_SENDERS, LOG_READ_TIMEOUT)
    }

    pub(crate) fn with_limits(
        max_per_sender: usize,
        max_senders: usize,
        read_timeout: Duration,
    ) -> Arc<Self> {
        Arc::new(Self {
            senders: Mutex::new(HashMap::new()),
            max_per_sender,
            max_senders,
            read_timeout,
        })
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
        RF: Future<Output = PendingHold>,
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
                    match crate::rt::time::timeout(self.read_timeout, read(fresh)).await {
                        Ok(_hold) => signal.verify_signatures(),
                        Err(_) => {
                            gave_up = true;
                            log::warn!(
                                "telepresence signals published unverified: a key log was not read within {:?}",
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

        fn sender(&self) -> SenderKey {
            SenderKey::new("language", &format!("did:key:{}", self.log.device.key()))
        }

        /// Queues `signal` with a read through this world's resolver and a publish step that
        /// reports to `published`.
        fn enqueue(&self, queues: &Arc<SignalQueues>, signal: PerspectiveExpression) -> Enqueued {
            let (resolver, reads, out) =
                (self.resolver.clone(), self.reads.clone(), self.out.clone());
            queues.enqueue(
                self.sender(),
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

    /// A store that never answers: the waiting signals are published in order, unverified,
    /// once the read times out, and no later signal of the drain reads again.
    #[tokio::test]
    async fn a_store_that_never_answers_delivers_the_signals_unverified_in_order() {
        let mut world = World::new(175);
        let queues = SignalQueues::with_limits(8, 8, Duration::from_millis(50));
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
    }

    /// Over the limit of a sender's queue, the newest signal is dropped and the others keep
    /// their order; over the limit of waiting senders, a new sender's signal is dropped.
    #[tokio::test]
    async fn a_signal_over_a_limit_is_dropped() {
        let mut world = World::new(176);
        let queues = SignalQueues::with_limits(2, 1, LOG_READ_TIMEOUT);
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
}
