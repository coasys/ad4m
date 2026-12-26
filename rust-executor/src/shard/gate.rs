//! The write gate of one perspective.
//!
//! A shard move closes the gate of the one perspective it moves. A call that changes state of
//! that perspective is refused (`503`, [`MOVING`]) from then on; the calls of other
//! perspectives, and every read, go on. [`close`] returns when the calls that the gate admitted
//! before it closed have ended, so everything acknowledged is in the checkpoint that follows.
//!
//! The gate stands in `HandlerMap::dispatch`, which knows the perspective a method names from
//! its guard (`Guard::Owns` on a `Perspective`). A write that does not come through the RPC
//! (a link language, a flow pass) does not pass it; a local perspective has none.

use std::collections::HashMap;
use std::sync::Mutex;
use std::time::{Duration, Instant};

/// The text of the refusal: the gateway holds a call that gets it.
pub const MOVING: &str = "perspective-moving: the perspective is being moved, try again";

#[derive(Default)]
struct Gate {
    closed: bool,
    writes: usize,
}

static GATES: Mutex<Option<HashMap<String, Gate>>> = Mutex::new(None);

/// The writes admitted for each perspective since this executor started: the heat the
/// balancer reads ([`crate::shard::stats`]). A refused write (the gate was closed) is not counted.
static ADMITTED: Mutex<Option<HashMap<String, u64>>> = Mutex::new(None);

/// How many writes of each perspective were admitted since this executor started.
pub fn admitted_writes() -> HashMap<String, u64> {
    ADMITTED
        .lock()
        .unwrap_or_else(|e| e.into_inner())
        .clone()
        .unwrap_or_default()
}

fn with_gates<T>(f: impl FnOnce(&mut HashMap<String, Gate>) -> T) -> T {
    let mut guard = GATES.lock().unwrap_or_else(|e| e.into_inner());
    f(guard.get_or_insert_with(HashMap::new))
}

/// A write of one perspective, being served. Dropping it ends the write.
pub struct ShardWrite(String);

impl Drop for ShardWrite {
    fn drop(&mut self) {
        with_gates(|gates| {
            if let Some(gate) = gates.get_mut(&self.0) {
                gate.writes = gate.writes.saturating_sub(1);
                if gate.writes == 0 && !gate.closed {
                    gates.remove(&self.0);
                }
            }
        });
    }
}

/// Admits a write of `uuid`, or `None` while its gate is closed.
pub fn admit_write(uuid: &str) -> Option<ShardWrite> {
    with_gates(|gates| {
        let gate = gates.entry(uuid.to_string()).or_default();
        if gate.closed {
            return None;
        }
        gate.writes += 1;
        *ADMITTED
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .get_or_insert_with(HashMap::new)
            .entry(uuid.to_string())
            .or_default() += 1;
        Some(ShardWrite(uuid.to_string()))
    })
}

/// Whether the gate of `uuid` is closed.
pub fn is_closed(uuid: &str) -> bool {
    with_gates(|gates| gates.get(uuid).is_some_and(|g| g.closed))
}

/// Closes the gate of `uuid` and waits until the writes admitted before it have ended, or
/// `limit` is over (then the gate opens again and the error says so).
pub async fn close(uuid: &str, limit: Duration) -> Result<(), String> {
    let already = with_gates(|gates| {
        let gate = gates.entry(uuid.to_string()).or_default();
        std::mem::replace(&mut gate.closed, true)
    });
    if already {
        return Err(format!("the gate of {uuid} is closed already: a move runs"));
    }
    let end = Instant::now() + limit;
    loop {
        if with_gates(|gates| gates.get(uuid).map_or(0, |g| g.writes)) == 0 {
            return Ok(());
        }
        if Instant::now() >= end {
            reopen(uuid);
            return Err(format!("writes of {uuid} did not end within {limit:?}"));
        }
        tokio::time::sleep(Duration::from_millis(2)).await;
    }
}

/// Opens the gate of `uuid`.
pub fn reopen(uuid: &str) {
    with_gates(|gates| {
        if let Some(gate) = gates.get_mut(uuid) {
            gate.closed = false;
            if gate.writes == 0 {
                gates.remove(uuid);
            }
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn admitted_writes_are_counted_and_refused_ones_are_not() {
        let before = admitted_writes().get("gate-count").copied().unwrap_or(0);
        drop(admit_write("gate-count").unwrap());
        drop(admit_write("gate-count").unwrap());
        close("gate-count", Duration::from_secs(5)).await.unwrap();
        assert!(admit_write("gate-count").is_none());
        reopen("gate-count");
        assert_eq!(admitted_writes()["gate-count"], before + 2);
    }

    #[tokio::test]
    async fn a_closed_gate_refuses_its_perspective_only_and_waits_for_writes_in_flight() {
        let in_flight = admit_write("gate-a").unwrap();
        let closing = tokio::spawn(async { close("gate-a", Duration::from_secs(5)).await });
        // The gate closes at once, while the admitted write still runs.
        let end = Instant::now() + Duration::from_secs(5);
        while !is_closed("gate-a") {
            assert!(Instant::now() < end);
            tokio::time::sleep(Duration::from_millis(1)).await;
        }
        assert!(admit_write("gate-a").is_none(), "a new write is refused");
        assert!(
            admit_write("gate-b").is_some(),
            "another perspective goes on"
        );
        assert!(
            !closing.is_finished(),
            "close waits for the write in flight"
        );
        drop(in_flight);
        closing.await.unwrap().unwrap();
        reopen("gate-a");
        assert!(admit_write("gate-a").is_some());
    }

    #[tokio::test]
    async fn close_gives_up_and_opens_the_gate_when_a_write_does_not_end() {
        let stuck = admit_write("gate-c").unwrap();
        let err = close("gate-c", Duration::from_millis(30))
            .await
            .unwrap_err();
        assert!(err.contains("did not end"), "{err}");
        assert!(!is_closed("gate-c"));
        drop(stuck);
    }
}
