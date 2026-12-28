//! Two agents that commit without pause end with the same head and hold every link.
//!
//! The 3 s sync tick of the language is `tick` here: each tick an agent reads the peer's
//! revision (the signal of the language) and pulls it. Only the scribe merges, the other agent
//! follows the merge with its next commit (`pull`, `commit`).

use std::collections::HashSet;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Duration;

use holochain::sweettest::{SweetCell, SweetConductor};
use holochain_types::prelude::ActionHash;
use perspective_diff_sync_integrity::{
    CommitInput, LinkExpression, Perspective, PerspectiveDiff, PullResult,
};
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
    /// The heads of the peer this agent has read, with the time it read them.
    seen: Mutex<Vec<(Instant, ActionHash)>>,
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
            seen: Mutex::new(vec![]),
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
                Err(_) => {}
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
        // A revision that has not reached the network yet fails to load: the next tick retries.
        match pulled {
            Ok(result) => self.emitted.lock().await.extend(result.diff.additions),
            Err(e) => eprintln!("{} pull failed: {:?}", self.name, e),
        }
    }

    async fn rendered(&self) -> HashSet<LinkExpression> {
        let perspective: Perspective = call_zome(self.conductor, self.cell, "render", ()).await;
        perspective.links.into_iter().collect()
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

    // A common start: bob takes alice's first revision.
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
    // The first pull (no head yet) reaches bob's executor by signal, not in `emitted`: it is
    // alice's first link, which the checks below leave out.

    let tick = Duration::from_millis(400);
    let stop_commits = AtomicBool::new(false);
    let stop_ticks = AtomicBool::new(false);
    let busy = async {
        tokio::time::sleep(Duration::from_secs(8)).await;
        // Both agents still commit. Each executor must already have the other's links: an agent
        // that only gets them once the other stops is stalled.
        let during = (alice.emitted.lock().await.len(), bob.emitted.lock().await.len());
        tokio::time::sleep(Duration::from_secs(2)).await;
        stop_commits.store(true, Ordering::Relaxed);
        during
    };
    let settle = async {
        // The ticks run on until the heads are equal (or the limit of 60 s).
        let started = Instant::now();
        while !stop_commits.load(Ordering::Relaxed) {
            tokio::time::sleep(Duration::from_millis(50)).await;
        }
        loop {
            let (a, b) = (alice.head().await, bob.head().await);
            if a == b || started.elapsed() > Duration::from_secs(70) {
                break;
            }
            tokio::time::sleep(Duration::from_millis(200)).await;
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

    assert!(during.0 > 0, "alice got no link of bob while both commit");
    assert!(during.1 > 0, "bob got no link of alice while both commit");

    let (alice_head, bob_head) = (alice.head().await, bob.head().await);
    assert_eq!(alice_head, bob_head, "the heads did not converge");

    let alice_wrote: HashSet<LinkExpression> = alice.written.lock().await.iter().cloned().collect();
    let bob_wrote: HashSet<LinkExpression> = bob.written.lock().await.iter().cloned().collect();
    assert!(alice_wrote.len() > 5 && bob_wrote.len() > 5, "the agents committed too little");
    let everything: HashSet<LinkExpression> = alice_wrote.union(&bob_wrote).cloned().collect();

    // Every link is in both renders.
    for agent in [&alice, &bob] {
        let rendered = agent.rendered().await;
        let missing = everything.difference(&rendered).count();
        assert_eq!(missing, 0, "{} lacks {} of {} links", agent.name, missing, everything.len());
    }

    // The executor of each agent got the other's links, each once.
    for (agent, others) in [(&alice, &bob_wrote), (&bob, &alice_wrote)] {
        let emitted = agent.emitted.lock().await;
        let unique: HashSet<&LinkExpression> = emitted.iter().collect();
        assert_eq!(unique.len(), emitted.len(), "{} got a link twice", agent.name);
        let first_link_is_alices = agent.name == "bob";
        let expected = others.len() - if first_link_is_alices { 1 } else { 0 };
        let got = unique.iter().filter(|link| others.contains(**link)).count();
        assert_eq!(
            got, expected,
            "{}: {} of {} links of the other agent reached the executor",
            agent.name, got, expected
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
