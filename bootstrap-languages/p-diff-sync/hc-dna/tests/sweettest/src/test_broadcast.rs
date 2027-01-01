//! Tests for the revision a commit announces to the other agents.

use crate::utils::*;
use futures::future;
use holochain_types::prelude::{ActionHash, ExternIO, Signal};
use perspective_diff_sync_integrity::HashBroadcast;
use std::collections::HashSet;
use std::time::Duration;

/// A commit announces only a revision that exists on its author's chain.
///
/// Concurrent commits on one chain start at the same chain head. One flush wins; the others
/// fail with a moved head and their actions are dropped. A commit that announced its fresh
/// revision before the flush leaves the receivers with a hash nobody can serve: Bob's pull of
/// it, and his later syncs after he fast-forwards onto it, fail with "Could not find entry".
#[tokio::test(flavor = "multi_thread")]
async fn test_commit_announces_only_flushed_revisions() {
    let (mut conductors, cells) = setup_conductors(2, true).await;
    let alice_cell = &cells[0];
    let bob_cell = &cells[1];
    create_did_link(&conductors[0], alice_cell, "did:test:alice").await;
    create_did_link(&conductors[1], bob_cell, "did:test:bob").await;

    // Alice's commits reach Bob only once she sees his active-agent link.
    let mut sees_bob = false;
    for _ in 0..300 {
        let agents: Vec<holochain_types::prelude::AgentPubKey> =
            call_zome(&conductors[0], alice_cell, "get_active_agents", ()).await;
        if agents.contains(bob_cell.agent_pubkey()) {
            sees_bob = true;
            break;
        }
        tokio::time::sleep(Duration::from_millis(100)).await;
    }
    assert!(sees_bob, "Alice never saw Bob as an active agent");

    let mut bob_signals = conductors[1].subscribe_to_app_signals("test-app".to_string());

    let mut committed: HashSet<ActionHash> = HashSet::new();
    let mut announced: HashSet<ActionHash> = HashSet::new();
    let mut failed_commits = 0;
    for round in 0..6 {
        let calls = (0..6).map(|_| {
            call_zome_fallible::<_, ActionHash>(
                &conductors[0],
                alice_cell,
                "commit",
                create_commit_input("alice"),
            )
        });
        for result in future::join_all(calls).await {
            match result {
                Ok(hash) => {
                    committed.insert(hash);
                }
                // Only a commit that lost the race for the chain head may fail.
                Err(e) if format!("{e:?}").contains("HeadMoved") => failed_commits += 1,
                Err(e) => panic!("a commit failed for another reason: {e:?}"),
            }
        }

        // Collect what Bob is told about until his signal stream is quiet. Every signal of a
        // round is sent before its call returns, so one that arrives late still lands in a later
        // round's collection.
        loop {
            let signal =
                match tokio::time::timeout(Duration::from_secs(3), bob_signals.recv()).await {
                    Err(_) => break,
                    Ok(Err(e)) => panic!("Bob's signal stream failed: {e}"),
                    Ok(Ok(signal)) => signal,
                };
            if let Signal::App { signal, .. } = signal {
                let io: ExternIO = signal.into_inner();
                if let Ok(broadcast) = io.decode::<HashBroadcast>() {
                    announced.insert(broadcast.reference_hash);
                }
            }
        }
        println!(
            "round {}: committed {}, announced {}, failed commits {}",
            round,
            committed.len(),
            announced.len(),
            failed_commits
        );
    }

    // The test needs the case it is about: commits that lost the race for the chain head.
    assert!(
        failed_commits > 0,
        "no commit failed, so no flush was dropped"
    );
    assert!(!announced.is_empty(), "Bob received no revision broadcast");
    let ghosts: Vec<&ActionHash> = announced.difference(&committed).collect();
    assert!(
        ghosts.is_empty(),
        "Bob was told {} revisions that Alice's chain does not hold ({} commits failed)",
        ghosts.len(),
        failed_commits
    );

    for conductor in conductors.into_inner().iter_mut() {
        conductor.shutdown().await;
    }
}
