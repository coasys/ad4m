//! The tenant directory: which node runs each tenant, guarded by leases and epochs. (A
//! "tenant" here is an instance: one multi-user executor that serves a team.)
//!
//! Hosted executors run one persistent executor per instance, and node agents ([`crate::node`])
//! run those executors on machines. The directory is the one place that says which node an
//! instance is on. It knows only the instances registered with it: asking after another is
//! [`DirectoryReply::NotFound`], and nothing is placed for it. It runs only when `ad4m-executor directory` runs, as one process with one
//! SQLite file ([`store`]); it is not replicated.
//!
//! - A node holds a **lease** ([`lease`]). It renews it with a heartbeat that carries its
//!   [`NodeStatus`]. A node that does not renew for the lease time has lost it.
//! - A tenant has an **epoch**. Every change of where a tenant is placed raises it. The node
//!   agent refuses a request with an epoch below the one it holds, and the directory refuses a
//!   `FinishMove` with an epoch that is not the tenant's.
//! - The **fence** is the node's half of the lease ([`crate::node::fence`]): a node stops
//!   serving its tenants when it cannot renew within the lease time. The directory therefore
//!   moves the tenants of a node only after the lease time, and never has two nodes serving one
//!   tenant.
//! - The **placer** ([`placer`]) picks the node for a tenant.
//!
//! The requests come in as `POST /directory` (JSON, bearer token). A node's token may only send
//! heartbeats and leave; the gateway's token registers, resolves, activates, holds, releases and moves tenants
//! ([`crate::svc_kit::CallerProof`]).

pub mod client;
pub mod hold;
pub mod lease;
pub mod mover;
pub mod node_client;
pub mod placer;
pub mod server;
pub mod shards;
pub mod store;

use crate::node::NodeStatus;
use serde::{Deserialize, Serialize};

/// Where a tenant is. The directory keeps it as text ([`TenantPlacement::as_str`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum TenantPlacement {
    /// No node holds the tenant.
    Unplaced,
    /// The node it is placed on runs its executor.
    Running,
    /// Placed on a node, whose executor the node has not yet reported running.
    Starting,
    /// A move began: the tenant is still on its node, and goes to the one the move names.
    Moving,
    /// Its node lost the lease while the tenant ran, and no other node holds it yet.
    FailedOver,
    /// The platform put the instance on hold: its executor is stopped, its data stays, and the
    /// directory places it nowhere until a `Release`. The node is the one that holds the data
    /// (none when the node was lost at the hold).
    Held,
}

impl TenantPlacement {
    pub fn as_str(self) -> &'static str {
        match self {
            TenantPlacement::Unplaced => "unplaced",
            TenantPlacement::Running => "running",
            TenantPlacement::Starting => "starting",
            TenantPlacement::Moving => "moving",
            TenantPlacement::FailedOver => "failed_over",
            TenantPlacement::Held => "held",
        }
    }

    pub fn parse(text: &str) -> Option<TenantPlacement> {
        Some(match text {
            "unplaced" => TenantPlacement::Unplaced,
            "running" => TenantPlacement::Running,
            "starting" => TenantPlacement::Starting,
            "moving" => TenantPlacement::Moving,
            "failed_over" => TenantPlacement::FailedOver,
            "held" => TenantPlacement::Held,
            _ => return None,
        })
    }
}

/// What a caller sees of a tenant.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TenantRecordView {
    pub tenant: String,
    /// The node that holds the tenant. `Resolve` answers `None` for a tenant that is
    /// unplaced or failed over, also when its node's lease has run out and the directory
    /// has not yet moved it. `BeginMove` answers the node the tenant moves *to*.
    pub node: Option<String>,
    pub state: TenantPlacement,
    pub epoch: u64,
    /// Which version of the tenant's data the node holds; a mover raises it with `FinishMove`.
    pub data_version: u64,
    /// Where the proxy of `node` listens (`/t/<tenant>/<path>`), when the directory knows it:
    /// the node's last heartbeat said so. A gateway connects clients there.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub proxy_url: Option<String>,
}

/// What a finished move reports: the tenant's new placement and where the time went, in
/// milliseconds.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct MoveReport {
    pub placement: TenantRecordView,
    pub from: String,
    /// The source stopped the executor and stored the snapshot.
    pub drain_ms: u64,
    /// The target downloaded the snapshot and started the executor.
    pub restore_ms: u64,
    /// The target answered a call through its proxy.
    pub probe_ms: u64,
    /// From the begin of the move to the release of the source's copy.
    pub total_ms: u64,
    /// The size of the snapshot.
    pub snapshot_bytes: u64,
}

/// What a tenant needs of the node that runs it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct TenantNeed {
    pub memory_mb: u32,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(
    tag = "type",
    rename_all = "camelCase",
    rename_all_fields = "camelCase"
)]
pub enum DirectoryRequest {
    /// Where is the tenant? Answers [`DirectoryReply::Placement`], or
    /// [`DirectoryReply::NotFound`] for a tenant the directory does not know.
    Resolve { tenant: String },
    /// Add the tenant to the directory (an existing one keeps the need it has), place it and
    /// have the node run it: answers [`DirectoryReply::Placed`] when the node's executor is
    /// ready. The only request that makes a tenant known.
    Register { tenant: String, need: TenantNeed },
    /// Place a known tenant if it is not placed, and have the node run it: answers
    /// [`DirectoryReply::Placed`] when the node's executor is ready, [`DirectoryReply::NotFound`]
    /// for a tenant the directory does not know.
    Activate { tenant: String },
    /// A mover starts to move the tenant to `to` (any node with room when `None`). Raises the
    /// epoch. The mover drains the node the tenant is on and ensures it on the target, both at
    /// the new epoch, then finishes the move.
    BeginMove { tenant: String, to: Option<String> },
    FinishMove {
        tenant: String,
        epoch: u64,
        data_version: u64,
    },
    /// The directory moves the tenant to `to` (any node with room when `None`) itself: it
    /// begins the move, has the node the tenant is on drain it, has the target restore it,
    /// finishes the move once the target answered a call, and has the old node release its
    /// copy. Answers [`DirectoryReply::Moved`], or `Refused` with the tenant back where it
    /// was ([`mover`]).
    MoveTenant { tenant: String, to: Option<String> },
    /// Stop the instance's executor and keep its data; the instance is `held` and no call
    /// reaches it until a `Release`. Answers [`DirectoryReply::Ok`], also for an instance that
    /// is held already, and [`DirectoryReply::NotFound`] for one the directory does not know.
    /// Refused while a move is under way.
    Hold { tenant: String },
    /// Run a held instance again, on its node (any node with room when that node is gone), and
    /// answer [`DirectoryReply::Ok`] when its executor is ready. An instance that is not held
    /// is activated: a repeat answers `Ok` too.
    Release { tenant: String },
    /// A node renews its lease. `control_url` is where the directory reaches its control socket;
    /// `proxy_url` is where gateways reach its proxy.
    NodeHeartbeat {
        node: String,
        control_url: String,
        proxy_url: String,
        status: NodeStatus,
    },
    /// A node that stopped its tenants gives up its lease: they are placed again at once.
    NodeLeaving { node: String },
    /// Records that the perspective lives on the instance `instance`, a member's `home`
    /// instance being where their other calls go. An existing record is left as it is and
    /// answered ([`shards`]).
    PlaceShard {
        perspective: String,
        home: String,
        instance: String,
    },
    /// Which instance holds the perspective? [`DirectoryReply::Shard`] or `NotFound`.
    ResolveShard { perspective: String },
    /// The shards of the member whose home is `home`: [`DirectoryReply::Shards`].
    ListShards { home: String },
    /// A mover starts to move the shard to the instance `to`. The shard is `moving`, at the
    /// next epoch; one move at a time.
    BeginShardMove { perspective: String, to: String },
    /// The shard is on its target, at the next epoch. Refused when `epoch` is not the move's.
    FinishShardMove { perspective: String, epoch: u64 },
    /// The move failed: the shard is placed where it was, at the next epoch.
    AbandonShardMove { perspective: String, epoch: u64 },
    /// The shards the directory records on `instance`, in any state: [`DirectoryReply::Shards`].
    ShardsOn { instance: String },
    /// A restored instance does not hold the shard the directory places on it at `epoch` (it
    /// was made after the snapshot): the shard is `lost`, at the next epoch. Refused when the
    /// shard is not placed on `instance` at `epoch` any more.
    LoseShard {
        perspective: String,
        instance: String,
        epoch: u64,
    },
    /// The perspective was removed: its record goes.
    RemoveShard { perspective: String },
}

/// Where a shard is in a move.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub enum ShardState {
    Placed,
    Moving,
    /// No instance holds the shard (its instance was restored from a snapshot older than the
    /// shard's arrival). Calls to it answer `410`; removing the perspective clears the record.
    Lost,
}

/// What a caller sees of a shard (one perspective).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ShardView {
    pub perspective: String,
    /// The member's home instance: where calls that name no perspective go.
    pub home: String,
    /// The instance that holds the perspective; while `moving` still the source.
    pub instance: String,
    pub state: ShardState,
    pub epoch: u64,
    /// The instance a `moving` shard goes to.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub moving_to: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "type", content = "value", rename_all = "camelCase")]
pub enum DirectoryReply {
    Placement(TenantRecordView),
    Placed(TenantRecordView),
    /// A move finished.
    Moved(MoveReport),
    Ok,
    Shard(ShardView),
    Shards(Vec<ShardView>),
    /// The directory does not know the tenant.
    NotFound,
    /// The answer to a heartbeat: the lease holds for `lease_ms` from the heartbeat, and
    /// `owned` are the tenants the directory places on the node.
    #[serde(rename_all = "camelCase")]
    Lease {
        lease_ms: u32,
        owned: Vec<String>,
    },
    Refused(String),
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_wire_is_json_a_gateway_can_write() {
        let request = DirectoryRequest::Register {
            tenant: "acme".into(),
            need: TenantNeed { memory_mb: 256 },
        };
        let json = serde_json::to_string(&request).unwrap();
        assert_eq!(
            json,
            r#"{"type":"register","tenant":"acme","need":{"memoryMb":256}}"#
        );
        assert_eq!(
            serde_json::to_string(&DirectoryRequest::Activate {
                tenant: "acme".into()
            })
            .unwrap(),
            r#"{"type":"activate","tenant":"acme"}"#
        );
        assert_eq!(
            serde_json::to_string(&DirectoryReply::NotFound).unwrap(),
            r#"{"type":"notFound"}"#
        );
        assert_eq!(
            serde_json::from_str::<DirectoryRequest>(&json).unwrap(),
            request
        );
        let reply = DirectoryReply::Placed(TenantRecordView {
            tenant: "acme".into(),
            node: Some("n1".into()),
            state: TenantPlacement::Running,
            epoch: 3,
            data_version: 0,
            proxy_url: Some("http://127.0.0.1:9".into()),
        });
        let json = serde_json::to_string(&reply).unwrap();
        assert!(json.starts_with(r#"{"type":"placed","value":{"tenant":"acme""#));
        assert!(json.contains(r#""proxyUrl":"http://127.0.0.1:9""#));
        assert_eq!(
            serde_json::from_str::<DirectoryReply>(&json).unwrap(),
            reply
        );
        let refused = serde_json::to_string(&DirectoryReply::Refused("no room".into())).unwrap();
        assert_eq!(refused, r#"{"type":"refused","value":"no room"}"#);
    }

    #[test]
    fn hold_and_release_are_the_wire_the_platform_sends() {
        for (text, request) in [
            (
                r#"{"type":"hold","tenant":"acme"}"#,
                DirectoryRequest::Hold {
                    tenant: "acme".into(),
                },
            ),
            (
                r#"{"type":"release","tenant":"acme"}"#,
                DirectoryRequest::Release {
                    tenant: "acme".into(),
                },
            ),
        ] {
            assert_eq!(
                serde_json::from_str::<DirectoryRequest>(text).unwrap(),
                request
            );
            assert_eq!(serde_json::to_string(&request).unwrap(), text);
        }
        assert_eq!(
            serde_json::to_string(&DirectoryReply::Ok).unwrap(),
            r#"{"type":"ok"}"#
        );
    }

    #[test]
    fn a_move_is_one_request_and_one_report() {
        let request = DirectoryRequest::MoveTenant {
            tenant: "acme".into(),
            to: Some("b".into()),
        };
        let json = serde_json::to_string(&request).unwrap();
        assert_eq!(json, r#"{"type":"moveTenant","tenant":"acme","to":"b"}"#);
        assert_eq!(
            serde_json::from_str::<DirectoryRequest>(&json).unwrap(),
            request
        );
        let reply = DirectoryReply::Moved(MoveReport {
            placement: TenantRecordView {
                tenant: "acme".into(),
                node: Some("b".into()),
                state: TenantPlacement::Running,
                epoch: 4,
                data_version: 1,
                proxy_url: None,
            },
            from: "a".into(),
            drain_ms: 30,
            restore_ms: 70,
            probe_ms: 3,
            total_ms: 110,
            snapshot_bytes: 1000,
        });
        let json = serde_json::to_string(&reply).unwrap();
        assert!(json.starts_with(r#"{"type":"moved","value":{"placement":{"tenant":"acme""#));
        assert!(json.contains(r#""drainMs":30"#) && json.contains(r#""snapshotBytes":1000"#));
        assert_eq!(
            serde_json::from_str::<DirectoryReply>(&json).unwrap(),
            reply
        );
    }

    #[test]
    fn a_placement_keeps_its_name_in_the_store() {
        for p in [
            TenantPlacement::Unplaced,
            TenantPlacement::Running,
            TenantPlacement::Starting,
            TenantPlacement::Moving,
            TenantPlacement::FailedOver,
            TenantPlacement::Held,
        ] {
            assert_eq!(TenantPlacement::parse(p.as_str()), Some(p));
        }
        assert_eq!(TenantPlacement::parse("lost"), None);
    }
}
