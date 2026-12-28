//! The cost of `get_online_status` must not grow with the commits since the status was set.
//!
//! The status is set once, then the agent commits in rounds. After each round the test times
//! `get_online_status` (`STATUS ... ` lines) and fails when the last measurement is much slower
//! than the first, or when the lookup returns another status than the one set.

use std::time::{Duration, Instant};

use chrono::Utc;
use perspective_diff_sync_integrity::{
    ExpressionProof, OnlineAgentAndAction, Perspective, PerspectiveExpression,
};

use crate::utils::*;

const ROUNDS: [usize; 4] = [0, 200, 800, 1000];
const SAMPLES: usize = 5;

#[tokio::test(flavor = "multi_thread")]
async fn test_get_online_status_cost_does_not_grow_with_commits() {
    let (mut conductor, cell) = setup_1_conductor().await;
    create_did_link(&conductor, &cell, "did:test:alice").await;

    let status = PerspectiveExpression {
        author: "did:test:alice".to_string(),
        timestamp: Utc::now().to_rfc3339(),
        data: Perspective { links: vec![] },
        proof: ExpressionProof {
            signature: "sig".to_string(),
            key: "key".to_string(),
            anchor: None,
        },
    };
    call_zome::<_, ()>(&conductor, &cell, "set_online_status", status.clone()).await;

    let mut costs: Vec<(usize, Duration)> = vec![];
    let mut commits = 0;
    for round in ROUNDS {
        for _ in 0..round {
            commit_link(&conductor, &cell, "did:test:alice").await;
            commits += 1;
        }
        let mut best = Duration::MAX;
        for _ in 0..SAMPLES {
            let start = Instant::now();
            let got: OnlineAgentAndAction =
                call_zome(&conductor, &cell, "get_online_status", ()).await;
            best = best.min(start.elapsed());
            assert_eq!(got.did, "did:test:alice");
            assert_eq!(got.status.expect("status is set").timestamp, status.timestamp);
            assert!(got.status_action.is_some());
        }
        println!("STATUS commits_since_set={} get_online_status={:?}", commits, best);
        costs.push((commits, best));
    }
    conductor.shutdown().await;

    let early = costs.first().unwrap().1;
    let late = costs.last().unwrap().1;
    assert!(
        late <= early * 3 + Duration::from_millis(15),
        "get_online_status grew with the commits since the status was set: {:?}",
        costs
    );
}

fn status_at(stamp: &str) -> PerspectiveExpression {
    PerspectiveExpression {
        author: "did:test:alice".to_string(),
        timestamp: stamp.to_string(),
        data: Perspective { links: vec![] },
        proof: ExpressionProof {
            signature: "sig".to_string(),
            key: "key".to_string(),
            anchor: None,
        },
    }
}

async fn status_stamp(
    conductor: &holochain::sweettest::SweetConductor,
    cell: &holochain::sweettest::SweetCell,
) -> Option<String> {
    let got: OnlineAgentAndAction = call_zome(conductor, cell, "get_online_status", ()).await;
    got.status.map(|status| status.timestamp)
}

/// A status set before the first commit, one set between commits, and the newest of several
/// are all found; an agent that never set one has none.
#[tokio::test(flavor = "multi_thread")]
async fn test_get_online_status_follows_the_newest_status() {
    let (mut conductor, cell) = setup_1_conductor().await;
    create_did_link(&conductor, &cell, "did:test:alice").await;
    assert_eq!(status_stamp(&conductor, &cell).await, None);

    call_zome::<_, ()>(&conductor, &cell, "set_online_status", status_at("first")).await;
    assert_eq!(status_stamp(&conductor, &cell).await.as_deref(), Some("first"));

    commit_link(&conductor, &cell, "did:test:alice").await;
    assert_eq!(status_stamp(&conductor, &cell).await.as_deref(), Some("first"));

    call_zome::<_, ()>(&conductor, &cell, "set_online_status", status_at("second")).await;
    assert_eq!(status_stamp(&conductor, &cell).await.as_deref(), Some("second"));

    for _ in 0..3 {
        commit_link(&conductor, &cell, "did:test:alice").await;
    }
    assert_eq!(status_stamp(&conductor, &cell).await.as_deref(), Some("second"));
    conductor.shutdown().await;
}
