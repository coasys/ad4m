//! Two agents that commit without pause end with the same head and hold every link.
//!
//! The 3 s sync tick of the language is `tick` here: each tick an agent reads the peer's
//! revision (the signal of the language) and pulls it. Only the scribe merges, the other agent
//! follows the merge with its next commit (`pull`, `commit`).
//!
//! The executor of an agent hears of a link in two ways: in the result of its own `pull`, and in
//! the signals of the cell. A revision that announces itself on the head of the receiver
//! (`handle_broadcast`) fast-forwards the receiver and reaches its executor by signal alone; a
//! `pull` that applies a diff emits it as a signal too, so a link of a pull is signalled once and
//! returned once.

use std::collections::HashSet;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::time::Duration;

use holochain::sweettest::{SweetCell, SweetConductor};
use holochain_types::prelude::{ActionHash, ExternIO, Signal};
use perspective_diff_sync_integrity::{
    CommitInput, LinkExpression, Perspective, PerspectiveDiff, PullResult,
};
use tokio::sync::broadcast::{error::TryRecvError, Receiver};
use tokio::sync::Mutex;
use tokio::time::Instant;

use crate::utils::*;

/// One agent of the test: its conductor and cell, and what the language would have told its
/// executor.
struct Agent<'a> {
    name: &'static str,
    conductor: &'a SweetConductor,
    cell: &'a SweetCell,
    is_scribe: bool,
    /// Serialises this agent's zome calls that write: the executor's calls to one cell do not
    /// overlap either (a write behind a moved chain head fails).
    write: Mutex<()>,
    written: Mutex<Vec<LinkExpression>>,
    /// Every link a pull handed to the executor, in order.
    emitted: Mutex<Vec<LinkExpression>>,
    /// Every link the cell signalled to the executor, in order.
    signalled: Mutex<Vec<LinkExpression>>,
    /// The heads of the peer this agent has read, with the time it read them.
    seen: Mutex<Vec<(Instant, ActionHash)>>,
    /// How many pulls in a row failed on a revision the DHT does not hold or has not validated.
    missing_dependency_pulls: AtomicUsize,
    /// How many commits of this agent failed on a parent its DHT has not validated yet.
    commit_dependency_failures: AtomicUsize,
}

impl<'a> Agent<'a> {
    fn new(
        name: &'static str,
        conductor: &'a SweetConductor,
        cell: &'a SweetCell,
        is_scribe: bool,
    ) -> Self {
        Agent {
            name,
            conductor,
            cell,
            is_scribe,
            write: Mutex::new(()),
            written: Mutex::new(vec![]),
            emitted: Mutex::new(vec![]),
            signalled: Mutex::new(vec![]),
            seen: Mutex::new(vec![]),
            missing_dependency_pulls: AtomicUsize::new(0),
            commit_dependency_failures: AtomicUsize::new(0),
        }
    }

    async fn commit_one(&self) {
        let link = generate_link_expression(self.name);
        let input = CommitInput {
            diff: PerspectiveDiff {
                additions: vec![link.clone()],
                removals: vec![],
            },
            my_did: format!("did:test:{}", self.name),
        };
        // The language retries a commit that lost the chain head.
        // A parent written by the other agent may need a moment to reach the DHT: the commit
        // fails with a missing dependency until then.
        for attempt in 0..60 {
            let _guard = self.write.lock().await;
            match call_zome_fallible::<_, ActionHash>(self.conductor, self.cell, "commit", &input)
                .await
            {
                Ok(_) => {
                    self.written.lock().await.push(link);
                    return;
                }
                Err(e) if attempt == 59 => {
                    panic!("{} could not commit: {:?}, its head is {:?}", self.name, e, self.head().await)
                }
                Err(e) => {
                    if format!("{:?}", e).contains("DepMissingFromDht") {
                        self.commit_dependency_failures.fetch_add(1, Ordering::Relaxed);
                    }
                }
            }
            drop(_guard);
            tokio::time::sleep(Duration::from_millis(250)).await;
        }
    }

    async fn head(&self) -> Option<ActionHash> {
        current_revision(self.conductor, self.cell).await
    }

    /// One sync tick: pull the peer's head when it differs from ours. The signal of a revision
    /// reaches the peer after the revision is published, so the tick pulls the newest head it
    /// read a second ago, not the one the peer committed a moment ago.
    async fn tick(&self, peer: &Agent<'_>) {
        let Some(newest) = peer.head().await else {
            return;
        };
        let theirs = {
            let mut seen = self.seen.lock().await;
            if seen.last().map(|(_, hash)| hash) != Some(&newest) {
                seen.push((Instant::now(), newest));
            }
            let old = seen.iter().rev().find(|(at, _)| at.elapsed() >= Duration::from_secs(1));
            match old {
                Some((_, hash)) => hash.clone(),
                None => return,
            }
        };
        if self.head().await.as_ref() == Some(&theirs) {
            return;
        }
        let _guard = self.write.lock().await;
        let pulled: Result<PullResult, _> = call_zome_fallible(
            self.conductor,
            self.cell,
            "pull",
            serde_json::json!({ "hash": theirs, "is_scribe": self.is_scribe }),
        )
        .await;
        // A revision that has not reached the network yet fails to load, or is not valid on the
        // DHT yet: the next tick retries.
        match pulled {
            Ok(result) => {
                self.missing_dependency_pulls.store(0, Ordering::Relaxed);
                self.emitted.lock().await.extend(result.diff.additions)
            }
            Err(e) => {
                let message = format!("{:?}", e);
                if ["Could not find entry", "not valid on the DHT yet", "DepMissingFromDht"]
                    .iter()
                    .any(|missing| message.contains(missing))
                {
                    self.missing_dependency_pulls.fetch_add(1, Ordering::Relaxed);
                }
                eprintln!("{} pull failed: {}", self.name, message);
            }
        }
    }

    /// How many of `links` the executor has heard of, by pull result or by signal.
    async fn heard_of(&self, links: &HashSet<LinkExpression>) -> usize {
        let emitted = self.emitted.lock().await;
        let signalled = self.signalled.lock().await;
        let heard: HashSet<&LinkExpression> = emitted.iter().chain(signalled.iter()).collect();
        links.iter().filter(|link| heard.contains(link)).count()
    }

    async fn wrote(&self) -> HashSet<LinkExpression> {
        self.written.lock().await.iter().cloned().collect()
    }

    async fn rendered(&self) -> HashSet<LinkExpression> {
        // A render walks the history over the network: it fails while an entry has not reached
        // this agent yet, and the executor renders again.
        let started = Instant::now();
        loop {
            match call_zome_fallible::<_, Perspective>(self.conductor, self.cell, "render", ()).await {
                Ok(perspective) => return perspective.links.into_iter().collect(),
                Err(e) if started.elapsed() > Duration::from_secs(70) => {
                    panic!("{} could not render: {:?}", self.name, e)
                }
                Err(_) => tokio::time::sleep(Duration::from_millis(250)).await,
            }
        }
    }
}

/// Records the links the cell signals to the executor until `stop` is set and the stream is
/// empty.
async fn collect_signals(agent: &Agent<'_>, mut signals: Receiver<Signal>, stop: &AtomicBool) {
    loop {
        let stopping = stop.load(Ordering::Relaxed);
        loop {
            match signals.try_recv() {
                Ok(Signal::App { signal, .. }) => {
                    let io: ExternIO = signal.into_inner();
                    // Other signals (the revision broadcast) are not a diff.
                    if let Ok(diff) = io.decode::<PerspectiveDiff>() {
                        agent.signalled.lock().await.extend(diff.additions);
                    }
                }
                Ok(_) => {}
                Err(TryRecvError::Empty) => break,
                Err(TryRecvError::Lagged(n)) => {
                    panic!("{}: the signal stream dropped {} signals", agent.name, n)
                }
                Err(TryRecvError::Closed) => return,
            }
        }
        if stopping {
            return;
        }
        tokio::time::sleep(Duration::from_millis(20)).await;
    }
}

async fn commit_loop(agent: &Agent<'_>, stop: &AtomicBool) {
    while !stop.load(Ordering::Relaxed) {
        agent.commit_one().await;
        tokio::time::sleep(Duration::from_millis(5)).await;
    }
}

async fn tick_loop(agent: &Agent<'_>, peer: &Agent<'_>, stop: &AtomicBool, tick: Duration) {
    while !stop.load(Ordering::Relaxed) {
        agent.tick(peer).await;
        tokio::time::sleep(tick).await;
    }
}

/// Both agents commit for `busy`, then only tick until the heads are equal. Then both hold
/// every link written by either agent, and the executor of each agent got every link of the
/// other agent exactly once.
async fn run(scribe_is_first: bool) {
    let (mut conductors, cells) = setup_conductors(2, true).await;
    create_did_link(&conductors[0], &cells[0], "did:test:alice").await;
    create_did_link(&conductors[1], &cells[1], "did:test:bob").await;

    let alice = Agent::new("alice", &conductors[0], &cells[0], scribe_is_first);
    let bob = Agent::new("bob", &conductors[1], &cells[1], !scribe_is_first);
    let alice_signals = conductors[0].subscribe_to_app_signals("test-app".to_string());
    let bob_signals = conductors[1].subscribe_to_app_signals("test-app".to_string());
    let stop_signals = AtomicBool::new(false);

    let scenario = async {
        // A common start: bob takes alice's first revision. His first pull (no head yet) reaches
        // his executor by signal.
        alice.commit_one().await;
        let first = alice.head().await.expect("alice committed");
        for _ in 0..300 {
            bob.tick(&alice).await;
            if bob.head().await.as_ref() == Some(&first) {
                break;
            }
            tokio::time::sleep(Duration::from_millis(200)).await;
        }
        assert_eq!(bob.head().await, Some(first), "bob did not get the first revision");

        let tick = Duration::from_millis(400);
        let stop_commits = AtomicBool::new(false);
        let stop_ticks = AtomicBool::new(false);
        let busy = async {
            tokio::time::sleep(Duration::from_secs(8)).await;
            // Both agents still commit. Each executor must already have the other's links: an
            // agent that only gets them once the other stops is stalled.
            // An agent whose pulls fail on a revision the DHT has not delivered or validated
            // yet, or whose peer's commits fail on one, cannot hear of anything: that is the
            // network's delay, not a stall.
            let during = (
                alice.heard_of(&bob.wrote().await).await > 0
                    || alice.missing_dependency_pulls.load(Ordering::Relaxed) > 0
                    || bob.commit_dependency_failures.load(Ordering::Relaxed) > 0,
                bob.heard_of(&alice.wrote().await).await > 0
                    || bob.missing_dependency_pulls.load(Ordering::Relaxed) > 0
                    || alice.commit_dependency_failures.load(Ordering::Relaxed) > 0,
            );
            tokio::time::sleep(Duration::from_secs(2)).await;
            stop_commits.store(true, Ordering::Relaxed);
            during
        };
        let settle = async {
            // The ticks run on until the heads are equal and each executor has heard of every
            // link of the other (or the limit of 70 s).
            let started = Instant::now();
            while !stop_commits.load(Ordering::Relaxed) {
                tokio::time::sleep(Duration::from_millis(50)).await;
            }
            loop {
                let (a, b) = (alice.head().await, bob.head().await);
                let (alice_wrote, bob_wrote) = (alice.wrote().await, bob.wrote().await);
                let heard = alice.heard_of(&bob_wrote).await == bob_wrote.len()
                    && bob.heard_of(&alice_wrote).await == alice_wrote.len();
                if (a == b && heard) || started.elapsed() > Duration::from_secs(70) {
                    break;
                }
                tokio::time::sleep(Duration::from_millis(100)).await;
            }
            stop_ticks.store(true, Ordering::Relaxed);
        };
        let (_, _, _, _, during, _) = tokio::join!(
            commit_loop(&alice, &stop_commits),
            commit_loop(&bob, &stop_commits),
            tick_loop(&alice, &bob, &stop_ticks, tick),
            tick_loop(&bob, &alice, &stop_ticks, tick),
            busy,
            settle,
        );
        stop_signals.store(true, Ordering::Relaxed);
        during
    };
    let (during, _, _) = tokio::join!(
        scenario,
        collect_signals(&alice, alice_signals, &stop_signals),
        collect_signals(&bob, bob_signals, &stop_signals),
    );

    assert!(during.0, "alice got no link of bob while both commit, and her pulls did not fail on a missing revision");
    assert!(during.1, "bob got no link of alice while both commit, and his pulls did not fail on a missing revision");

    let (alice_head, bob_head) = (alice.head().await, bob.head().await);
    assert_eq!(alice_head, bob_head, "the heads did not converge");

    let alice_wrote = alice.wrote().await;
    let bob_wrote = bob.wrote().await;
    assert!(alice_wrote.len() > 5 && bob_wrote.len() > 5, "the agents committed too little");
    let everything: HashSet<LinkExpression> = alice_wrote.union(&bob_wrote).cloned().collect();

    // Every link is in both renders.
    for agent in [&alice, &bob] {
        let rendered = agent.rendered().await;
        let missing = everything.difference(&rendered).count();
        assert_eq!(missing, 0, "{} lacks {} of {} links", agent.name, missing, everything.len());
    }

    // The executor of each agent got every link of the other, once: signalled once, and returned
    // by a pull at most once (a pull both returns and signals what it applies).
    for (agent, others) in [(&alice, &bob_wrote), (&bob, &alice_wrote)] {
        let emitted = agent.emitted.lock().await;
        let signalled = agent.signalled.lock().await;
        let mut never = 0;
        let mut twice = 0;
        let mut tally = std::collections::BTreeMap::new();
        for link in others {
            let returned = emitted.iter().filter(|l| *l == link).count();
            let signals = signalled.iter().filter(|l| *l == link).count();
            *tally.entry((returned, signals)).or_insert(0) += 1;
            if returned == 0 && signals == 0 {
                never += 1;
            } else if returned > 1 || signals > 1 {
                twice += 1;
            }
        }
        assert_eq!(
            (never, twice),
            (0, 0),
            "{}: of {} links of the other agent, {} never reached the executor and {} reached it twice; (returned, signalled) -> links: {:?}",
            agent.name,
            others.len(),
            never,
            twice,
            tally
        );
    }

    for conductor in conductors.into_inner().iter_mut() {
        conductor.shutdown().await;
    }
}

/// The agent that commits all the time is not the scribe: the late stall.
#[tokio::test(flavor = "multi_thread")]
async fn test_both_commit_without_pause_scribe_first() {
    run(true).await;
}

/// The roles swapped.
#[tokio::test(flavor = "multi_thread")]
async fn test_both_commit_without_pause_scribe_second() {
    run(false).await;
}
