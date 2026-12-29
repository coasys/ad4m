//! `missing`: which of the asked links this cell's source chain does not hold as
//! additions (the zome side of `perspectiveSyncMissing`).

use crate::utils::*;
use chrono::{Duration, Utc};
use holochain_types::prelude::*;
use perspective_diff_sync_integrity::{CommitInput, LinkExpression, PerspectiveDiff};

async fn commit(
    conductor: &holochain::sweettest::SweetConductor,
    cell: &holochain::sweettest::SweetCell,
    additions: Vec<LinkExpression>,
    removals: Vec<LinkExpression>,
) {
    let _: ActionHash = call_zome(
        conductor,
        cell,
        "commit",
        CommitInput {
            diff: PerspectiveDiff {
                additions,
                removals,
            },
            my_did: "did:test:alice".to_string(),
        },
    )
    .await;
}

async fn missing(
    conductor: &holochain::sweettest::SweetConductor,
    cell: &holochain::sweettest::SweetCell,
    asked: Vec<LinkExpression>,
) -> Vec<LinkExpression> {
    call_zome(conductor, cell, "missing", asked).await
}

/// The links the cell holds are not returned; the ones it does not hold are.
/// A link of another local agent (the same cell, so the same chain) is held
/// too; a link removed later still is: the question is whether it was committed.
#[tokio::test(flavor = "multi_thread")]
async fn test_missing_returns_only_links_not_committed() {
    let (mut conductor, cell) = setup_1_conductor().await;
    create_did_link(&conductor, &cell, "did:test:alice").await;

    let alice = generate_link_expression("alice");
    let other_member = generate_link_expression("bob");
    let removed_later = generate_link_expression("alice");
    let never_committed = generate_link_expression("alice");
    commit(&conductor, &cell, vec![alice.clone()], vec![]).await;
    commit(
        &conductor,
        &cell,
        vec![other_member.clone(), removed_later.clone()],
        vec![],
    )
    .await;
    commit(&conductor, &cell, vec![], vec![removed_later.clone()]).await;

    let answer = missing(
        &conductor,
        &cell,
        vec![alice, never_committed.clone(), other_member, removed_later],
    )
    .await;

    assert_eq!(answer, vec![never_committed]);
    conductor.shutdown().await;
}

/// A link that was only ever committed as a removal is not held.
#[tokio::test(flavor = "multi_thread")]
async fn test_missing_a_link_only_removed_is_not_held() {
    let (mut conductor, cell) = setup_1_conductor().await;
    create_did_link(&conductor, &cell, "did:test:alice").await;
    let link = generate_link_expression("alice");
    commit(&conductor, &cell, vec![], vec![link.clone()]).await;

    assert_eq!(
        missing(&conductor, &cell, vec![link.clone()]).await,
        vec![link]
    );
    conductor.shutdown().await;
}

/// A chunked commit (above the chunking threshold) writes its links in chunk
/// entries: every one is held, and one never committed is not.
#[tokio::test(flavor = "multi_thread")]
async fn test_missing_finds_links_of_chunked_commits() {
    let (mut conductor, cell) = setup_1_conductor().await;
    create_did_link(&conductor, &cell, "did:test:alice").await;
    let input = create_commit_input_multi("alice", 600);
    let committed = input.diff.additions.clone();
    let _: ActionHash = call_zome(&conductor, &cell, "commit", input).await;
    let never_committed = generate_link_expression("alice");
    let mut asked = committed.clone();
    asked.push(never_committed.clone());

    let answer = missing(&conductor, &cell, asked).await;

    assert_eq!(answer, vec![never_committed]);
    conductor.shutdown().await;
}

/// The chain is read back until it passes the oldest asked timestamp, however
/// many entries that takes: a link committed well before the head (past the
/// first window of the read) is found.
#[tokio::test(flavor = "multi_thread")]
async fn test_missing_finds_a_link_far_below_the_chain_head() {
    let (mut conductor, cell) = setup_1_conductor().await;
    create_did_link(&conductor, &cell, "did:test:alice").await;
    let first = generate_link_expression("alice");
    commit(&conductor, &cell, vec![first.clone()], vec![]).await;
    for _ in 0..90 {
        commit_link(&conductor, &cell, "alice").await;
    }
    let never_committed = generate_link_expression("alice");

    let answer = missing(&conductor, &cell, vec![first, never_committed.clone()]).await;

    assert_eq!(answer, vec![never_committed]);
    conductor.shutdown().await;
}

/// The read stops once a window holds an entry older than the oldest asked
/// timestamp, so its cost does not grow with the chain: a link committed
/// beyond that window, whose timestamp claims a time after its own commit, is
/// not found. (Links written by this executor carry the time before their
/// commit, so this does not happen to them.)
#[tokio::test(flavor = "multi_thread")]
async fn test_missing_does_not_read_entries_older_than_the_asked_timestamps() {
    let (mut conductor, cell) = setup_1_conductor().await;
    create_did_link(&conductor, &cell, "did:test:alice").await;
    let mut early = generate_link_expression("alice");
    early.timestamp = (Utc::now() + Duration::hours(1)).to_rfc3339();
    commit(&conductor, &cell, vec![early.clone()], vec![]).await;
    for _ in 0..90 {
        commit_link(&conductor, &cell, "alice").await;
    }

    let answer = missing(&conductor, &cell, vec![early.clone()]).await;

    assert_eq!(answer, vec![early], "the entry is below the first window");
    conductor.shutdown().await;
}

/// Nothing asked, nothing returned.
#[tokio::test(flavor = "multi_thread")]
async fn test_missing_of_no_links_is_empty() {
    let (mut conductor, cell) = setup_1_conductor().await;
    assert!(missing(&conductor, &cell, vec![]).await.is_empty());
    conductor.shutdown().await;
}

/// A chain of many commits, asked about in batches as the executor does: every
/// committed link is held, whatever its distance from the chain head.
#[tokio::test(flavor = "multi_thread")]
async fn test_missing_finds_every_link_of_a_long_chain_in_batches() {
    let (mut conductor, cell) = setup_1_conductor().await;
    create_did_link(&conductor, &cell, "did:test:alice").await;
    let mut committed = Vec::new();
    for _ in 0..150 {
        let input = create_commit_input_multi("alice", 20);
        committed.extend(input.diff.additions.clone());
        let _: ActionHash = call_zome(&conductor, &cell, "commit", input).await;
    }

    let mut lacking = Vec::new();
    for batch in committed.chunks(500) {
        lacking.extend(missing(&conductor, &cell, batch.to_vec()).await);
    }

    assert_eq!(lacking.len(), 0, "of {} committed links", committed.len());
    conductor.shutdown().await;
}
