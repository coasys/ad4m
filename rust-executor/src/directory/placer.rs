//! Which node gets a tenant.

use super::TenantNeed;

/// A node with a lease, and the memory it has free after what the directory placed on it since
/// its last heartbeat.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Candidate {
    pub node: String,
    pub free_mb: u32,
}

/// The node for a tenant that needs `need`: the node with the most free memory that has room,
/// or `None` when no node has room. A tie goes to the lower node name, so the same candidates
/// always give the same node.
pub fn pick(candidates: &[Candidate], need: &TenantNeed) -> Option<String> {
    candidates
        .iter()
        .filter(|c| c.free_mb >= need.memory_mb)
        .fold(None::<&Candidate>, |best, c| match best {
            Some(b) if b.free_mb > c.free_mb || (b.free_mb == c.free_mb && b.node < c.node) => {
                Some(b)
            }
            _ => Some(c),
        })
        .map(|c| c.node.clone())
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
    fn the_emptiest_node_with_room_is_taken() {
        let nodes = [c("a", 1000), c("b", 4000), c("c", 100)];
        assert_eq!(pick(&nodes, &NEED).as_deref(), Some("b"));
    }

    #[test]
    fn a_node_without_room_is_never_picked_and_a_tie_goes_to_the_lower_name() {
        let nodes = [c("b", 2000), c("a", 2000), c("c", 299)];
        assert_eq!(pick(&nodes, &NEED).as_deref(), Some("a"));
        assert_eq!(pick(&[c("a", 299)], &NEED), None);
        assert_eq!(pick(&[], &NEED), None);
    }
}
