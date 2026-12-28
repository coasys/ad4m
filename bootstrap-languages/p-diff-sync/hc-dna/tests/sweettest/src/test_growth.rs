//! The cost of a pull must not grow with the time two agents have committed.
//!
//! The host writes rounds of links (`HOST_GAP_MS` apart), the remote writes one link every
//! 2 s, and both pull the other's head every 3 s, as the sync loop of the language does. The
//! test prints the duration of each pull (`GROWTH pull ...`) and fails when the pulls of the
//! last third of the run are much slower than those of the first third.

use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Duration;

use holochain::sweettest::{SweetCell, SweetConductor};
use holochain_types::prelude::ActionHash;
use perspective_diff_sync_integrity::{CommitInput, PerspectiveDiff, PullResult};
use tokio::sync::Mutex;
use tokio::time::Instant;

use crate::utils::*;

struct Peer<'a> {
    name: &'static str,
    conductor: &'a SweetConductor,
    cell: &'a SweetCell,
    is_scribe: bool,
    write: Mutex<()>,
    /// (seconds since start, pull duration in ms, links the pull returned)
    pulls: Mutex<Vec<(f64, u128, usize)>>,
}

impl<'a> Peer<'a> {
    async fn commit_one(&self) {
        let input = CommitInput {
            diff: PerspectiveDiff {
                additions: vec![generate_link_expression(self.name)],
                removals: vec![],
            },
            my_did: format!("did:test:{}", self.name),
        };
        for _ in 0..60 {
            let guard = self.write.lock().await;
            if call_zome_fallible::<_, ActionHash>(self.conductor, self.cell, "commit", &input)
                .await
                .is_ok()
            {
                return;
            }
            drop(guard);
            tokio::time::sleep(Duration::from_millis(250)).await;
        }
        panic!("{} could not commit", self.name);
    }

    async fn head(&self) -> Option<ActionHash> {
        current_revision(self.conductor, self.cell).await
    }

    async fn tick(&self, peer: &Peer<'_>, start: Instant) {
        let Some(theirs) = peer.head().await else {
            return;
        };
        if self.head().await.as_ref() == Some(&theirs) {
            return;
        }
        let _guard = self.write.lock().await;
        let at = start.elapsed().as_secs_f64();
        let began = Instant::now();
        let pulled: Result<PullResult, _> = call_zome_fallible(
            self.conductor,
            self.cell,
            "pull",
            serde_json::json!({ "hash": theirs, "is_scribe": self.is_scribe }),
        )
        .await;
        let ms = began.elapsed().as_millis();
        if let Ok(result) = pulled {
            let links = result.diff.additions.len();
            eprintln!("GROWTH pull {} t={:.1} ms={} links={}", self.name, at, ms, links);
            self.pulls.lock().await.push((at, ms, links));
        }
    }
}

async fn commit_loop(peer: &Peer<'_>, stop: &AtomicBool, gap: Duration, per_round: usize) {
    while !stop.load(Ordering::Relaxed) {
        for _ in 0..per_round {
            peer.commit_one().await;
        }
        tokio::time::sleep(gap).await;
    }
}

async fn tick_loop(peer: &Peer<'_>, other: &Peer<'_>, stop: &AtomicBool, start: Instant) {
    while !stop.load(Ordering::Relaxed) {
        peer.tick(other, start).await;
        tokio::time::sleep(Duration::from_secs(3)).await;
    }
}

fn mean(values: impl Iterator<Item = u128>) -> f64 {
    let all: Vec<u128> = values.collect();
    all.iter().sum::<u128>() as f64 / all.len().max(1) as f64
}

/// Fails today: a pull loads every entry since the start while both agents commit, so its cost
/// grows (planning/pds-pull-stall-2026-12-28.md). The cost drops now and then, when a merge
/// makes one entry that all later entries pass through; a run of 150 s shows both.
#[tokio::test(flavor = "multi_thread")]
#[ignore = "pull walks the whole history while both agents commit"]
async fn test_pull_cost_does_not_grow_with_time() {
    let seconds: u64 = std::env::var("GROWTH_SECS")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(120);
    let host_gap: u64 = std::env::var("HOST_GAP_MS")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(500);
    let host_round: usize = std::env::var("HOST_ROUND")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(5);

    let (mut conductors, cells) = setup_conductors(2, true).await;
    create_did_link(&conductors[0], &cells[0], "did:test:host").await;
    create_did_link(&conductors[1], &cells[1], "did:test:remote").await;
    let host = Peer {
        name: "host",
        conductor: &conductors[0],
        cell: &cells[0],
        is_scribe: true,
        write: Mutex::new(()),
        pulls: Mutex::new(vec![]),
    };
    let remote = Peer {
        name: "remote",
        conductor: &conductors[1],
        cell: &cells[1],
        is_scribe: false,
        write: Mutex::new(()),
        pulls: Mutex::new(vec![]),
    };

    host.commit_one().await;
    let first = host.head().await.expect("host committed");
    let start = Instant::now();
    for _ in 0..300 {
        remote.tick(&host, start).await;
        if remote.head().await.as_ref() == Some(&first) {
            break;
        }
        tokio::time::sleep(Duration::from_millis(200)).await;
    }
    host.pulls.lock().await.clear();
    remote.pulls.lock().await.clear();

    let start = Instant::now();
    let stop = AtomicBool::new(false);
    let timer = async {
        tokio::time::sleep(Duration::from_secs(seconds)).await;
        stop.store(true, Ordering::Relaxed);
    };
    tokio::join!(
        commit_loop(&host, &stop, Duration::from_millis(host_gap), host_round),
        commit_loop(&remote, &stop, Duration::from_millis(2000), 1),
        tick_loop(&host, &remote, &stop, start),
        tick_loop(&remote, &host, &stop, start),
        timer,
    );

    let third = seconds as f64 / 3.0;
    for peer in [&host, &remote] {
        let pulls = peer.pulls.lock().await;
        let early = mean(pulls.iter().filter(|p| p.0 < third).map(|p| p.1));
        let late = mean(pulls.iter().filter(|p| p.0 >= 2.0 * third).map(|p| p.1));
        eprintln!(
            "GROWTH summary {} pulls={} early_ms={:.0} late_ms={:.0}",
            peer.name,
            pulls.len(),
            early,
            late
        );
        assert!(
            late < 3.0 * early.max(50.0),
            "{}: pulls of the last third take {:.0} ms, of the first third {:.0} ms",
            peer.name,
            late,
            early
        );
    }
    for conductor in conductors.into_inner().iter_mut() {
        conductor.shutdown().await;
    }
}
