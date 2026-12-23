//! Which node gets a tenant.

use super::TenantNeed;
use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, Default)]
#[serde(rename_all = "kebab-case")]
pub enum Strategy {
    /// The node with the most free memory that has room for the tenant. The default.
    #[default]
    MostFreeMemory,
    /// The first node, in name order, that has room. Kept to measure against.
    FirstFit,
}

impl Strategy {
    pub fn parse(text: &str) -> Option<Strategy> {
        match text {
            "most-free-memory" => Some(Strategy::MostFreeMemory),
            "first-fit" => Some(Strategy::FirstFit),
            _ => None,
        }
    }
}

/// A node with a lease, and the memory it has free after what the directory placed on it since
/// its last heartbeat.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Candidate {
    pub node: String,
    pub free_mb: u32,
}

/// The node for a tenant that needs `need`, or `None` when no node has room. `Strategy` says
/// which one of the nodes with room; a tie goes to the lower node name, so the same
/// candidates always give the same node.
pub fn pick(strategy: Strategy, candidates: &[Candidate], need: &TenantNeed) -> Option<String> {
    let mut room: Vec<&Candidate> = candidates
        .iter()
        .filter(|c| c.free_mb >= need.memory_mb)
        .collect();
    room.sort_by(|a, b| a.node.cmp(&b.node));
    match strategy {
        Strategy::FirstFit => room.first().map(|c| c.node.clone()),
        Strategy::MostFreeMemory => room
            .iter()
            .fold(None::<&&Candidate>, |best, c| match best {
                Some(b) if b.free_mb >= c.free_mb => Some(b),
                _ => Some(c),
            })
            .map(|c| c.node.clone()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn c(node: &str, free_mb: u32) -> Candidate {
        Candidate {
            node: node.into(),
            free_mb,
        }
    }

    const NEED: TenantNeed = TenantNeed { memory_mb: 300 };

    #[test]
    fn most_free_memory_takes_the_emptiest_node_with_room() {
        let nodes = [c("a", 1000), c("b", 4000), c("c", 100)];
        assert_eq!(
            pick(Strategy::MostFreeMemory, &nodes, &NEED).as_deref(),
            Some("b")
        );
        assert_eq!(
            pick(Strategy::FirstFit, &nodes, &NEED).as_deref(),
            Some("a")
        );
    }

    #[test]
    fn a_node_without_room_is_never_picked_and_a_tie_goes_to_the_lower_name() {
        let nodes = [c("b", 2000), c("a", 2000), c("c", 299)];
        assert_eq!(
            pick(Strategy::MostFreeMemory, &nodes, &NEED).as_deref(),
            Some("a")
        );
        assert_eq!(
            pick(Strategy::FirstFit, &[c("a", 10), c("b", 300)], &NEED).as_deref(),
            Some("b")
        );
        assert_eq!(pick(Strategy::MostFreeMemory, &[c("a", 299)], &NEED), None);
        assert_eq!(pick(Strategy::FirstFit, &[], &NEED), None);
    }
}
