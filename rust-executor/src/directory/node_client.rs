//! The directory's client of a node agent's control socket (`POST /node`).

use crate::node::{NodeReply, NodeRequest};
use crate::svc_kit::{Call, CallError, ServiceClient};

pub struct NodeClient {
    token: String,
}

impl NodeClient {
    /// `token` is the control token the nodes of this fleet share.
    pub fn new(token: &str) -> NodeClient {
        NodeClient {
            token: token.to_string(),
        }
    }

    async fn send(
        &self,
        control_url: &str,
        request: NodeRequest,
        deadline_ms: u32,
    ) -> Result<NodeReply, CallError> {
        ServiceClient::new(control_url, &self.token)
            .call("/node", &Call::new(request, deadline_ms))
            .await
    }

    /// Has the node run the tenant at `epoch`; answers the executor's loopback port.
    pub async fn ensure(
        &self,
        control_url: &str,
        tenant: &str,
        epoch: u64,
        deadline_ms: u32,
    ) -> Result<u16, CallError> {
        let request = NodeRequest::Ensure {
            tenant: tenant.to_string(),
            epoch,
        };
        match self.send(control_url, request, deadline_ms).await? {
            NodeReply::Ready { api_port } => Ok(api_port),
            other => Err(CallError::Failed(format!(
                "the node answered ensure with {other:?}"
            ))),
        }
    }
}
