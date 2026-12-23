//! The pauses before something that failed starts again.

use serde::{Deserialize, Serialize};
use std::time::Duration;

/// `first_ms`, doubling per failure in a row, up to `max_ms`. A run that lasted `stable_run_ms`
/// or more was stable: the next failure counts as the first one again.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct Backoff {
    pub first_ms: u32,
    pub max_ms: u32,
    pub stable_run_ms: u32,
}

impl Backoff {
    /// The pause after `failures` failures in a row (1 is the first).
    pub fn delay(&self, failures: u32) -> Duration {
        let doublings = failures.saturating_sub(1).min(20);
        let ms = u64::from(self.first_ms) << doublings;
        Duration::from_millis(ms.min(u64::from(self.max_ms)))
    }

    /// Whether a run of this length ends the failures in a row.
    pub fn is_stable(&self, ran_for: Duration) -> bool {
        ran_for >= Duration::from_millis(u64::from(self.stable_run_ms))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const B: Backoff = Backoff {
        first_ms: 100,
        max_ms: 700,
        stable_run_ms: 5_000,
    };

    #[test]
    fn the_backoff_doubles_and_stops_at_its_maximum() {
        let delays: Vec<u64> = (1..=5).map(|n| B.delay(n).as_millis() as u64).collect();
        assert_eq!(delays, vec![100, 200, 400, 700, 700]);
        assert_eq!(B.delay(0), Duration::from_millis(100));
        assert_eq!(B.delay(u32::MAX), Duration::from_millis(700));
    }

    #[test]
    fn a_run_is_stable_from_its_stable_length() {
        assert!(!B.is_stable(Duration::from_millis(4_999)));
        assert!(B.is_stable(Duration::from_millis(5_000)));
    }
}
