//! Links a node is told about, but does not store, must come again on the next pull.
//!
//! The scale test of 2026-12-03 lost whole 1000-link diffs on some nodes for good.
//! The DNA moved `current_revision` forward before the executor had stored the links:
//! in `pull()` (the links go back as the return value and a signal), and in
//! `handle_broadcast()` (the links go only as a signal). If the executor drops
//! that result (the language is busy, the call passes its deadline, the signal
//! cannot be routed), the node counts as having the diff, and later pulls skip it.
//!
//! In sweettest nobody reads the emitted signals, and a pull result the test
//! ignores is a dropped result. So these tests drop the result on purpose and
//! then check that a later pull gives the links again.

use crate::utils::*;
use holochain_serialized_bytes::SerializedBytes;
use holochain_types::prelude::ActionHash;
use perspective_diff_sync_integrity::{HashBroadcast, PerspectiveDiffEntryReference, PullResult};

/// Tells the DNA that the caller has stored the diff up to `revision`.
/// Pulls do not move `current_revision`; the caller confirms after it has
/// stored the links.
async fn confirm(
    conductors: &holochain::sweettest::SweetConductorBatch,
    i: usize,
    cell: &holochain::sweettest::SweetCell,
    base: Option<ActionHash>,
    revision: ActionHash,
) -> bool {
    call_zome_fallible::<_, bool>(
        &conductors[i],
        cell,
        "confirm_revision",
        serde_json::json!({ "base": base, "revision": revision }),
    )
    .await
    .expect("confirm_revision")
}

async fn pull_until_links(
    conductors: &holochain::sweettest::SweetConductorBatch,
    i: usize,
    cell: &holochain::sweettest::SweetCell,
    hash: &ActionHash,
) -> PullResult {
    retry_until_success(
        &conductors[i],
        cell,
        "pull",
        serde_json::json!({ "hash": hash, "is_scribe": false }),
        30,
        1000,
        |r: &PullResult| !r.diff.additions.is_empty(),
    )
    .await
    .unwrap_or_else(|_| {
        panic!("pull of {hash:?} never returned the links: they are lost for this node")
    })
}

async fn connected_pair() -> (
    holochain::sweettest::SweetConductorBatch,
    Vec<holochain::sweettest::SweetCell>,
) {
    let (conductors, cells) = setup_conductors(2, false).await;
    create_did_link(&conductors[0], &cells[0], "did:test:alice").await;
    create_did_link(&conductors[1], &cells[1], "did:test:bob").await;
    conductors.exchange_peer_info().await;
    (conductors, cells)
}

/// A node with no revision yet pulls a revision. The links must be in the
/// result, not only in a signal.
#[tokio::test(flavor = "multi_thread")]
async fn test_first_pull_returns_the_links() {
    let (mut conductors, cells) = connected_pair().await;
    let (alice, bob) = (&cells[0], &cells[1]);

    let a1: ActionHash = call_zome(
        &conductors[0],
        alice,
        "commit",
        create_commit_input("alice"),
    )
    .await;
    await_consistency(2000).await;

    let res = pull_until_links(&conductors, 1, bob, &a1).await;
    assert_eq!(res.diff.additions.len(), 1);

    for c in conductors.into_inner().iter_mut() {
        c.shutdown().await;
    }
}

/// Bob pulls Alice's new revision and drops the result (the executor did not
/// store it). The next pull of the same revision must give the links again.
#[tokio::test(flavor = "multi_thread")]
async fn test_dropped_pull_result_is_delivered_again() {
    let (mut conductors, cells) = connected_pair().await;
    let (alice, bob) = (&cells[0], &cells[1]);

    let a1: ActionHash = call_zome(
        &conductors[0],
        alice,
        "commit",
        create_commit_input("alice"),
    )
    .await;
    await_consistency(2000).await;
    let _ = retry_until_success(
        &conductors[1],
        bob,
        "pull",
        serde_json::json!({ "hash": a1, "is_scribe": false }),
        30,
        1000,
        |_: &PullResult| true,
    )
    .await
    .expect("first pull");
    assert!(confirm(&conductors, 1, bob, None, a1.clone()).await);
    assert_eq!(
        current_revision(&conductors[1], bob).await,
        Some(a1.clone())
    );

    let a2: ActionHash = call_zome(
        &conductors[0],
        alice,
        "commit",
        create_commit_input("alice"),
    )
    .await;
    await_consistency(2000).await;

    // First pull: the result is dropped.
    let dropped = pull_until_links(&conductors, 1, bob, &a2).await;
    assert_eq!(dropped.diff.additions.len(), 1);

    // Second pull: the links must come again.
    let again: PullResult = pull(&conductors[1], bob, a2.clone(), false).await;
    assert_eq!(
        again.diff.additions.len(),
        1,
        "a pull whose result was not stored must not count as stored"
    );

    // After a confirm, the node is at a2 and a pull gives nothing new.
    assert!(confirm(&conductors, 1, bob, Some(a1), a2.clone()).await);
    assert_eq!(
        current_revision(&conductors[1], bob).await,
        Some(a2.clone())
    );
    let after: PullResult = pull(&conductors[1], bob, a2, false).await;
    assert!(after.diff.additions.is_empty());

    for c in conductors.into_inner().iter_mut() {
        c.shutdown().await;
    }
}

/// Bob gets a broadcast of Alice's a2, and the signal with its
/// links is dropped. A later pull of a2 must give the links.
#[tokio::test(flavor = "multi_thread")]
async fn test_broadcast_with_dropped_signal_is_pulled_again() {
    let (mut conductors, cells) = connected_pair().await;
    let (alice, bob) = (&cells[0], &cells[1]);

    let a1: ActionHash = call_zome(
        &conductors[0],
        alice,
        "commit",
        create_commit_input("alice"),
    )
    .await;
    await_consistency(2000).await;
    let _ = retry_until_success(
        &conductors[1],
        bob,
        "pull",
        serde_json::json!({ "hash": a1, "is_scribe": false }),
        30,
        1000,
        |_: &PullResult| true,
    )
    .await
    .expect("first pull");
    assert!(confirm(&conductors, 1, bob, None, a1.clone()).await);
    assert_eq!(
        current_revision(&conductors[1], bob).await,
        Some(a1.clone())
    );

    let a2: ActionHash = call_zome(
        &conductors[0],
        alice,
        "commit",
        create_commit_input("alice"),
    )
    .await;
    await_consistency(2000).await;
    let reference: PerspectiveDiffEntryReference = call_zome(
        &conductors[0],
        alice,
        "get_diff_entry_reference",
        a2.clone(),
    )
    .await;

    // Cross the holo_hash version boundary through JSON (see
    // test_chunked_broadcast_does_not_update_revision_on_failure).
    let broadcast: HashBroadcast = serde_json::from_value(serde_json::json!({
        "reference_hash": serde_json::to_value(&a2).unwrap(),
        "reference": serde_json::to_value(&reference).unwrap(),
        "broadcast_author": "did:test:alice",
    }))
    .expect("HashBroadcast");
    let signal = SerializedBytes::try_from(broadcast).expect("serialize broadcast");
    // Nobody reads the signals this emits: the links in them are dropped.
    call_zome_fallible::<_, ()>(&conductors[1], bob, "recv_remote_signal", signal)
        .await
        .expect("recv_remote_signal");
    // A broadcast is only an advertisement: it does not move the revision.
    assert_eq!(
        current_revision(&conductors[1], bob).await,
        Some(a1.clone())
    );

    let res = pull_until_links(&conductors, 1, bob, &a2).await;
    assert_eq!(res.diff.additions.len(), 1);

    for c in conductors.into_inner().iter_mut() {
        c.shutdown().await;
    }
}

/// Bob pulls Alice's a2, and before he confirms it he commits b1 himself
/// (its parent is a1). The confirm is refused: moving to a2 would drop b1.
/// b1 stays the revision, and Alice's links come again through the scribe's
/// merge of a2 into b1.
#[tokio::test(flavor = "multi_thread")]
async fn test_local_commit_before_confirm_keeps_the_sibling() {
    let (mut conductors, cells) = connected_pair().await;
    let (alice, bob) = (&cells[0], &cells[1]);

    let a1: ActionHash = call_zome(
        &conductors[0],
        alice,
        "commit",
        create_commit_input("alice"),
    )
    .await;
    await_consistency(2000).await;
    let _ = retry_until_success(
        &conductors[1],
        bob,
        "pull",
        serde_json::json!({ "hash": a1, "is_scribe": false }),
        30,
        1000,
        |_: &PullResult| true,
    )
    .await
    .expect("first pull");
    assert!(confirm(&conductors, 1, bob, None, a1.clone()).await);

    let a2: ActionHash = call_zome(
        &conductors[0],
        alice,
        "commit",
        create_commit_input("alice"),
    )
    .await;
    await_consistency(2000).await;
    let pulled = pull_until_links(&conductors, 1, bob, &a2).await;
    assert_eq!(pulled.current_revision, Some(a2.clone()));

    // Bob commits between the pull and the confirm.
    let b1: ActionHash = call_zome(&conductors[1], bob, "commit", create_commit_input("bob")).await;
    assert_eq!(
        current_revision(&conductors[1], bob).await,
        Some(b1.clone())
    );

    assert!(
        !confirm(&conductors, 1, bob, Some(a1), a2.clone()).await,
        "the confirm must not move past a local commit"
    );
    assert_eq!(
        current_revision(&conductors[1], bob).await,
        Some(b1.clone()),
        "the local sibling is kept"
    );

    // As scribe, Bob merges a2 into b1 and gets Alice's links again.
    let merged: PullResult = pull(&conductors[1], bob, a2.clone(), true).await;
    assert_eq!(
        merged.diff.additions.len(),
        1,
        "Alice's links come back through the merge"
    );
    let merge = merged.current_revision.clone().expect("a merge revision");
    assert_ne!(merge, b1);
    assert_ne!(merge, a2);
    assert!(confirm(&conductors, 1, bob, Some(b1), merge.clone()).await);
    assert_eq!(current_revision(&conductors[1], bob).await, Some(merge));

    for c in conductors.into_inner().iter_mut() {
        c.shutdown().await;
    }
}
