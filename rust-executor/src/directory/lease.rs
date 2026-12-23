//! The leases of the nodes: who is alive, until when, and what they have free.
//!
//! A lease lasts `lease` from the moment the directory received a heartbeat. The node counts
//! the same time from the moment it sent it ([`crate::node::fence`]), so the node's lease
//! ends first. The leases are in memory: after a restart of the directory every node it knew
//! gets one lease time to heartbeat before its tenants move.

use super::placer::Candidate;
use crate::node::NodeStatus;
use std::collections::BTreeMap;
use std::sync::Mutex;
use std::time::{Duration, Instant};

struct NodeLease {
    expires: Instant,
    control_url: String,
    /// Where the node's proxy listens (`None` until the node's first heartbeat after a restart
    /// of the directory): a gateway connects clients there.
    proxy_url: Option<String>,
    /// The memory the last heartbeat said is free.
    free_mb: u32,
    /// What the directory placed on the node since that heartbeat.
    placed_since_mb: u32,
}

pub struct Leases {
    lease: Duration,
    nodes: Mutex<BTreeMap<String, NodeLease>>,
}

impl Leases {
    pub fn new(lease: Duration) -> Leases {
        Leases {
            lease,
            nodes: Mutex::new(BTreeMap::new()),
        }
    }

    pub fn lease(&self) -> Duration {
        self.lease
    }

    /// A node the directory knew before it restarted: it lives one lease time from now unless
    /// it heartbeats.
    pub fn assume(&self, node: &str, control_url: &str) {
        self.nodes
            .lock()
            .unwrap()
            .entry(node.to_string())
            .or_insert_with(|| NodeLease {
                expires: Instant::now() + self.lease,
                control_url: control_url.to_string(),
                proxy_url: None,
                free_mb: 0,
                placed_since_mb: 0,
            });
    }

    /// A heartbeat arrived. The lease runs from `received`.
    pub fn renew(
        &self,
        node: &str,
        control_url: &str,
        proxy_url: &str,
        status: &NodeStatus,
        received: Instant,
    ) {
        self.nodes.lock().unwrap().insert(
            node.to_string(),
            NodeLease {
                expires: received + self.lease,
                control_url: control_url.to_string(),
                proxy_url: Some(proxy_url.to_string()),
                free_mb: status.memory_free_mb,
                placed_since_mb: 0,
            },
        );
    }

    pub fn is_live(&self, node: &str) -> bool {
        self.nodes
            .lock()
            .unwrap()
            .get(node)
            .is_some_and(|l| Instant::now() < l.expires)
    }

    pub fn proxy_url(&self, node: &str) -> Option<String> {
        self.nodes
            .lock()
            .unwrap()
            .get(node)
            .and_then(|l| l.proxy_url.clone())
    }

    pub fn control_url(&self, node: &str) -> Option<String> {
        self.nodes
            .lock()
            .unwrap()
            .get(node)
            .map(|l| l.control_url.clone())
    }

    /// Takes the nodes whose lease is over out of the table and returns them with the time
    /// their lease ended. A node that heartbeats later gets a new lease.
    pub fn take_expired(&self) -> Vec<(String, Instant)> {
        let now = Instant::now();
        let mut nodes = self.nodes.lock().unwrap();
        let expired: Vec<String> = nodes
            .iter()
            .filter(|(_, l)| now >= l.expires)
            .map(|(n, _)| n.clone())
            .collect();
        expired
            .into_iter()
            .filter_map(|n| nodes.remove(&n).map(|l| (n, l.expires)))
            .collect()
    }

    /// A node left: its lease ends now. `true` when it had one.
    pub fn remove(&self, node: &str) -> bool {
        self.nodes.lock().unwrap().remove(node).is_some()
    }

    /// The nodes with a lease, with the memory each has free after what was placed on it since
    /// its heartbeat. `except` is left out.
    pub fn candidates(&self, except: Option<&str>) -> Vec<Candidate> {
        let now = Instant::now();
        self.nodes
            .lock()
            .unwrap()
            .iter()
            .filter(|(n, l)| now < l.expires && Some(n.as_str()) != except)
            .map(|(n, l)| Candidate {
                node: n.clone(),
                free_mb: l.free_mb.saturating_sub(l.placed_since_mb),
            })
            .collect()
    }

    /// The directory placed a tenant needing `mb` on the node.
    pub fn reserve(&self, node: &str, mb: u32) {
        if let Some(l) = self.nodes.lock().unwrap().get_mut(node) {
            l.placed_since_mb = l.placed_since_mb.saturating_add(mb);
        }
    }

    /// A placement did not come to pass.
    pub fn release(&self, node: &str, mb: u32) {
        if let Some(l) = self.nodes.lock().unwrap().get_mut(node) {
            l.placed_since_mb = l.placed_since_mb.saturating_sub(mb);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::node::limits::Enforcement;

    pub(crate) fn status(free_mb: u32) -> NodeStatus {
        NodeStatus {
            memory_free_mb: free_mb,
            running: 0,
            suspended: 0,
            disk_free_mb: 0,
            limits: Enforcement::default(),
            tenants: Vec::new(),
        }
    }

    #[test]
    fn a_lease_runs_from_the_heartbeat_and_a_late_node_is_taken_out_once() {
        let leases = Leases::new(Duration::from_millis(300));
        leases.renew("a", "http://a", "http://pa", &status(1000), Instant::now());
        leases.renew(
            "b",
            "http://b",
            "http://pb",
            &status(500),
            Instant::now() - Duration::from_millis(350),
        );
        assert!(leases.is_live("a"));
        assert!(
            !leases.is_live("b"),
            "b's heartbeat is older than the lease"
        );
        let expired = leases.take_expired();
        assert_eq!(expired.len(), 1);
        assert_eq!(expired[0].0, "b");
        assert!(leases.take_expired().is_empty(), "taken out once");
        std::thread::sleep(Duration::from_millis(320));
        assert_eq!(leases.take_expired()[0].0, "a");
    }

    #[test]
    fn what_was_placed_since_the_heartbeat_is_not_free_and_a_heartbeat_resets_it() {
        let leases = Leases::new(Duration::from_secs(10));
        leases.renew("a", "http://a", "http://pa", &status(1000), Instant::now());
        leases.reserve("a", 300);
        leases.reserve("a", 300);
        assert_eq!(leases.candidates(None)[0].free_mb, 400);
        leases.release("a", 300);
        assert_eq!(leases.candidates(None)[0].free_mb, 700);
        leases.renew("a", "http://a", "http://pa", &status(900), Instant::now());
        assert_eq!(leases.candidates(None)[0].free_mb, 900);
        assert!(leases.candidates(Some("a")).is_empty());
    }

    #[test]
    fn a_node_known_before_a_restart_gets_one_lease_time() {
        let leases = Leases::new(Duration::from_millis(200));
        leases.assume("a", "http://a");
        assert!(leases.is_live("a"));
        assert_eq!(leases.control_url("a").as_deref(), Some("http://a"));
        assert_eq!(
            leases.proxy_url("a"),
            None,
            "the proxy is known from a heartbeat"
        );
        leases.renew("a", "http://a", "http://pa", &status(1), Instant::now());
        assert_eq!(leases.proxy_url("a").as_deref(), Some("http://pa"));
        std::thread::sleep(Duration::from_millis(220));
        assert_eq!(leases.take_expired().len(), 1);
    }
}
