//! The directory's client of a node agent's control socket (`POST /node`).

use crate::hosting::tenant_unit::SnapshotRef;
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
        self.ensure_from(control_url, tenant, epoch, None, deadline_ms)
            .await
    }

    /// [`Self::ensure`], and with `from` the node receives the tenant from that snapshot.
    pub async fn ensure_from(
        &self,
        control_url: &str,
        tenant: &str,
        epoch: u64,
        from: Option<SnapshotRef>,
        deadline_ms: u32,
    ) -> Result<u16, CallError> {
        let request = NodeRequest::Ensure {
            tenant: tenant.to_string(),
            epoch,
            from,
        };
        match self.send(control_url, request, deadline_ms).await? {
            NodeReply::Ready { api_port } => Ok(api_port),
            other => Err(CallError::Failed(format!(
                "the node answered ensure with {other:?}"
            ))),
        }
    }

    /// Has the node stop the tenant and snapshot it; answers the snapshot.
    pub async fn drain(
        &self,
        control_url: &str,
        tenant: &str,
        epoch: u64,
        deadline_ms: u32,
    ) -> Result<SnapshotRef, CallError> {
        let request = NodeRequest::Drain {
            tenant: tenant.to_string(),
            epoch,
        };
        match self.send(control_url, request, deadline_ms).await? {
            NodeReply::Drained(snapshot) => Ok(snapshot),
            other => Err(CallError::Failed(format!(
                "the node answered drain with {other:?}"
            ))),
        }
    }

    /// Has the node remove the folder of a tenant it drained.
    pub async fn release(
        &self,
        control_url: &str,
        tenant: &str,
        epoch: u64,
        deadline_ms: u32,
    ) -> Result<(), CallError> {
        let request = NodeRequest::Release {
            tenant: tenant.to_string(),
            epoch,
        };
        match self.send(control_url, request, deadline_ms).await? {
            NodeReply::Released => Ok(()),
            other => Err(CallError::Failed(format!(
                "the node answered release with {other:?}"
            ))),
        }
    }
}
