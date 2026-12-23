//! Which caller a bearer token belongs to.
//!
//! The directory takes calls from two kinds of caller: a node (it renews its lease and says
//! it leaves) and the control side, the gateway and the mover (they resolve, activate and
//! move tenants). A node must not be able to place or move a tenant, and the gateway must
//! not be able to renew a lease for a node, so each kind has its own token.

use crate::utils::constant_time_eq;
use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum Caller {
    Node,
    Gateway,
}

/// The tokens of the callers of one service. No `Debug`: it holds credentials.
#[derive(Clone)]
pub struct CallerProof {
    node: String,
    gateway: String,
}

impl CallerProof {
    /// The two tokens must differ and be set: an empty token proves nothing.
    pub fn new(node: String, gateway: String) -> Result<CallerProof, String> {
        if node.is_empty() || gateway.is_empty() {
            return Err("a caller token is empty".into());
        }
        if node == gateway {
            return Err("the node token and the gateway token are the same".into());
        }
        Ok(CallerProof { node, gateway })
    }

    /// The caller that the `Authorization` header's value belongs to.
    pub fn who(&self, authorization: Option<&str>) -> Option<Caller> {
        let presented = authorization?.strip_prefix("Bearer ")?;
        if constant_time_eq(presented, &self.node) {
            Some(Caller::Node)
        } else if constant_time_eq(presented, &self.gateway) {
            Some(Caller::Gateway)
        } else {
            None
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_token_names_its_caller_and_no_other() {
        let proof = CallerProof::new("node-t".into(), "gateway-t".into()).unwrap();
        assert_eq!(proof.who(Some("Bearer node-t")), Some(Caller::Node));
        assert_eq!(proof.who(Some("Bearer gateway-t")), Some(Caller::Gateway));
        assert_eq!(proof.who(Some("Bearer node-")), None);
        assert_eq!(proof.who(Some("node-t")), None);
        assert_eq!(proof.who(None), None);
    }

    #[test]
    fn two_equal_or_empty_tokens_are_refused() {
        assert!(CallerProof::new("a".into(), "a".into()).is_err());
        assert!(CallerProof::new("".into(), "a".into()).is_err());
    }
}
