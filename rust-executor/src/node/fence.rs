//! The node's side of the directory's lease: the fence.
//!
//! A node in a directory serves a tenant only while it holds a lease and the directory says the
//! tenant is its own. The node renews the lease by heartbeat ([`crate::directory::client`]).
//! A renewal counts from the moment the node *sent* the heartbeat, on the node's monotonic
//! clock, so the node's lease ends no later than the directory's (which counts from the moment
//! it received it). No clock needs to agree between the two machines, and a node that was
//! paused (SIGSTOP, a long garbage collection, a suspended laptop) finds its lease over when
//! it runs again, before it answers any client.
//!
//! The supervisor asks the fence before it serves a client connection or starts a tenant, and
//! a task of the supervisor stops what the fence does not admit.

use super::NodeError;
use std::collections::{BTreeMap, BTreeSet};
use std::sync::Mutex;
use std::time::{Duration, Instant};

#[derive(Default)]
struct State {
    /// `None` until the first renewal: a node that never had a lease serves nothing.
    valid_until: Option<Instant>,
    /// The tenants the directory said are this node's, at the last renewal.
    owned: BTreeSet<String>,
    /// The tenants an `ensure` granted, and when. A renewal sent before the grant does not
    /// know about it and does not take it away.
    granted: BTreeMap<String, Instant>,
}

#[derive(Default)]
pub struct Fence {
    state: Mutex<State>,
}

impl Fence {
    pub fn new() -> Fence {
        Fence::default()
    }

    /// The directory renewed the lease for `lease`, as of the heartbeat sent at `sent_at`, and
    /// says `owned` are this node's tenants.
    pub fn renew(&self, sent_at: Instant, lease: Duration, owned: &[String]) {
        let mut state = self.state.lock().unwrap();
        let until = sent_at + lease;
        state.valid_until = Some(state.valid_until.map_or(until, |old| old.max(until)));
        let granted_since = state.granted.clone();
        state.owned = owned.iter().cloned().collect();
        for (tenant, at) in granted_since {
            if at > sent_at {
                state.owned.insert(tenant);
            } else {
                state.granted.remove(&tenant);
            }
        }
    }

    fn valid(state: &State) -> bool {
        state
            .valid_until
            .is_some_and(|until| Instant::now() < until)
    }

    /// Whether the lease is over (or was never held).
    pub fn lapsed(&self) -> bool {
        !Self::valid(&self.state.lock().unwrap())
    }

    /// An `ensure` for `tenant` came from the directory: the node may serve it while the lease
    /// lasts. Refused when it does not.
    pub fn grant(&self, tenant: &str) -> Result<(), NodeError> {
        let mut state = self.state.lock().unwrap();
        if !Self::valid(&state) {
            return Err(NodeError::Fenced(format!(
                "the node holds no lease, so it does not start {tenant}"
            )));
        }
        state.owned.insert(tenant.to_string());
        state.granted.insert(tenant.to_string(), Instant::now());
        Ok(())
    }

    /// Whether the node may serve `tenant` now.
    pub fn admits(&self, tenant: &str) -> Result<(), NodeError> {
        let state = self.state.lock().unwrap();
        if !Self::valid(&state) {
            return Err(NodeError::Fenced(format!(
                "the node's lease is over, so it does not serve {tenant}"
            )));
        }
        if !state.owned.contains(tenant) {
            return Err(NodeError::Fenced(format!(
                "the directory does not place {tenant} on this node"
            )));
        }
        Ok(())
    }

    /// Of `held`, the tenants the directory does not place here. Empty while the lease is over:
    /// then every tenant is stopped, not dropped.
    pub fn not_owned<'a>(&self, held: impl Iterator<Item = &'a str>) -> Vec<String> {
        let state = self.state.lock().unwrap();
        if !Self::valid(&state) {
            return Vec::new();
        }
        held.filter(|t| !state.owned.contains(*t))
            .map(str::to_string)
            .collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_node_that_never_had_a_lease_serves_nothing() {
        let fence = Fence::new();
        assert!(fence.lapsed());
        assert!(fence.admits("acme").is_err());
        assert!(fence.grant("acme").is_err());
    }

    #[test]
    fn the_lease_counts_from_the_heartbeat_was_sent() {
        let fence = Fence::new();
        let sent = Instant::now() - Duration::from_millis(900);
        fence.renew(sent, Duration::from_secs(1), &["acme".into()]);
        assert!(fence.admits("acme").is_ok());
        assert!(fence.admits("other").is_err(), "not the node's tenant");
        std::thread::sleep(Duration::from_millis(150));
        assert!(fence.lapsed(), "100 ms of lease were left");
        assert!(matches!(fence.admits("acme"), Err(NodeError::Fenced(_))));
    }

    #[test]
    fn a_renewal_sent_before_a_grant_does_not_take_the_tenant_away() {
        let fence = Fence::new();
        let sent = Instant::now();
        fence.renew(sent, Duration::from_secs(5), &[]);
        std::thread::sleep(Duration::from_millis(5));
        fence.grant("acme").unwrap();
        // The reply of a heartbeat sent before the grant: it does not list the tenant.
        fence.renew(sent, Duration::from_secs(5), &[]);
        assert!(fence.admits("acme").is_ok());
        // A heartbeat sent after the grant that does not list it does take it away.
        std::thread::sleep(Duration::from_millis(5));
        fence.renew(Instant::now(), Duration::from_secs(5), &[]);
        assert!(fence.admits("acme").is_err());
        assert_eq!(
            fence.not_owned(["acme", "b"].into_iter()),
            vec!["acme", "b"]
        );
    }
}
