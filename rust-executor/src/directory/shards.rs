//! Where each perspective is: the directory's record of a space shard, beside the record of an
//! instance. A shard is placed on an instance (a tenant of the directory), and a move changes
//! that in two steps that carry an epoch, as a tenant's move does. The record is one row, and
//! every change is one conditional SQL update, so no lock is needed: of two movers of one
//! shard only one begins.

use super::server::Directory;
use super::{DirectoryReply, DirectoryRequest, ShardView, TenantPlacement};
use crate::node::valid_tenant_name;

/// A perspective uuid as the executor writes it: letters, digits and dashes.
fn valid_perspective(uuid: &str) -> bool {
    !uuid.is_empty()
        && uuid.len() <= 64
        && uuid.chars().all(|c| c.is_ascii_alphanumeric() || c == '-')
}

impl Directory {
    /// Answers a shard request; any other request is not one.
    pub(super) fn handle_shard(&self, request: DirectoryRequest) -> DirectoryReply {
        match request {
            DirectoryRequest::PlaceShard {
                perspective,
                home,
                instance,
            } => self.place_shard(&perspective, &home, &instance),
            DirectoryRequest::ResolveShard { perspective } => self.resolve_shard(&perspective),
            DirectoryRequest::ListShards { home } => match self.store.shards_of(&home) {
                Ok(shards) => DirectoryReply::Shards(shards),
                Err(e) => Self::refused(e),
            },
            DirectoryRequest::BeginShardMove { perspective, to } => {
                self.begin_shard_move(&perspective, &to)
            }
            DirectoryRequest::FinishShardMove { perspective, epoch } => {
                match self.store.finish_shard_move(&perspective, epoch) {
                    Ok(true) => self.resolve_shard(&perspective),
                    Ok(false) => Self::refused(format!(
                        "shard {perspective}: no move at epoch {epoch} to finish"
                    )),
                    Err(e) => Self::refused(e),
                }
            }
            DirectoryRequest::AbandonShardMove { perspective, epoch } => {
                match self.store.abandon_shard_move(&perspective, epoch) {
                    Ok(true) => self.resolve_shard(&perspective),
                    Ok(false) => Self::refused(format!(
                        "shard {perspective}: no move at epoch {epoch} to abandon"
                    )),
                    Err(e) => Self::refused(e),
                }
            }
            DirectoryRequest::ShardsOn { instance } => match self.store.shards_on(&instance) {
                Ok(shards) => DirectoryReply::Shards(shards),
                Err(e) => Self::refused(e),
            },
            DirectoryRequest::LoseShard {
                perspective,
                instance,
                epoch,
            } => match self.store.lose_shard(&perspective, &instance, epoch) {
                Ok(true) => self.resolve_shard(&perspective),
                Ok(false) => Self::refused(format!(
                    "shard {perspective}: not placed on {instance} at epoch {epoch}"
                )),
                Err(e) => Self::refused(e),
            },
            DirectoryRequest::RemoveShard { perspective } => {
                match self.store.remove_shard(&perspective) {
                    Ok(_) => DirectoryReply::Ok,
                    Err(e) => Self::refused(e),
                }
            }
            _ => Self::refused("not a shard request"),
        }
    }

    /// The instances that run on a node, and every shard the directory records (the balancer's
    /// view of the fleet). A shard is listed under its member's home, which is always a known
    /// instance ([`Self::place_shard`]).
    pub fn fleet(&self) -> Result<(Vec<String>, Vec<ShardView>), String> {
        let tenants = self.store.tenants()?;
        let mut shards = Vec::new();
        for tenant in &tenants {
            shards.extend(self.store.shards_of(&tenant.tenant)?);
        }
        let running = tenants
            .into_iter()
            .filter(|t| t.state == TenantPlacement::Running && t.node.is_some())
            .map(|t| t.tenant)
            .collect();
        Ok((running, shards))
    }

    fn known_instance(&self, instance: &str) -> Result<(), DirectoryReply> {
        if !valid_tenant_name(instance) {
            return Err(Self::refused(format!(
                "{instance:?} is not an instance name"
            )));
        }
        match self.store.tenant(instance) {
            Ok(Some(_)) => Ok(()),
            Ok(None) => Err(Self::refused(format!(
                "the directory does not know the instance {instance}"
            ))),
            Err(e) => Err(Self::refused(e)),
        }
    }

    fn place_shard(&self, perspective: &str, home: &str, instance: &str) -> DirectoryReply {
        if !valid_perspective(perspective) {
            return Self::refused(format!("{perspective:?} is not a perspective uuid"));
        }
        for name in [home, instance] {
            if let Err(refusal) = self.known_instance(name) {
                return refusal;
            }
        }
        match self.store.add_shard(perspective, home, instance) {
            Ok(_) => self.resolve_shard(perspective),
            Err(e) => Self::refused(e),
        }
    }

    fn resolve_shard(&self, perspective: &str) -> DirectoryReply {
        match self.store.shard(perspective) {
            Ok(Some(view)) => DirectoryReply::Shard(view),
            Ok(None) => DirectoryReply::NotFound,
            Err(e) => Self::refused(e),
        }
    }

    fn begin_shard_move(&self, perspective: &str, to: &str) -> DirectoryReply {
        if let Err(refusal) = self.known_instance(to) {
            return refusal;
        }
        match self.store.begin_shard_move(perspective, to) {
            Ok(true) => self.resolve_shard(perspective),
            Ok(false) => match self.store.shard(perspective) {
                Ok(None) => DirectoryReply::NotFound,
                Ok(Some(view)) => Self::refused(format!(
                    "shard {perspective} is {:?} on {}: it cannot begin a move to {to}",
                    view.state, view.instance
                )),
                Err(e) => Self::refused(e),
            },
            Err(e) => Self::refused(e),
        }
    }
}
