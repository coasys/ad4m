//! Holding an instance and releasing it again: the platform stops an instance whose account has
//! no balance (`hold`) and starts it when the account pays (`release`).
//!
//! A hold stops the executor and keeps the data. The node drains the instance at the next
//! epoch ([`crate::node::NodeRequest::Drain`]): it stops the executor, stores a snapshot and
//! refuses the instance from then on, so its supervisor does not restart it. The folder stays
//! on the node. The record is `held`, still on that node, so the node's lease keeps listing the
//! instance as its own and the fence does not drop the folder. A held record is never failed
//! over, moved or placed; the gateway answers a call to it `423 held`.
//!
//! A release starts the instance on the node that holds the folder, at the next epoch (which
//! clears the node's drain), from that folder. When that node is gone the instance is placed on
//! any node with room and starts from its last snapshot, as a failover does.
//!
//! Both requests are safe to repeat, and both run under the instance's lock, so a hold waits
//! for a move that runs ([`super::mover`]) and holds the instance where the move landed. A move
//! that an outside mover began and has not finished ([`State::Moving`]) is refused.

use super::server::Directory;
use super::{DirectoryReply, TenantPlacement as State};
use crate::node::valid_tenant_name;
use std::sync::Arc;

impl Directory {
    pub(super) async fn hold(self: &Arc<Self>, tenant: &str) -> DirectoryReply {
        if !valid_tenant_name(tenant) {
            return Self::refused(format!("{tenant:?} is not a tenant name"));
        }
        let lock = self.lock_of(tenant);
        let _held = lock.lock().await;
        let mut rec = match self.store.tenant(tenant) {
            Ok(Some(rec)) => rec,
            Ok(None) => return DirectoryReply::NotFound,
            Err(e) => return Self::refused(e),
        };
        match rec.state {
            State::Held => DirectoryReply::Ok,
            State::Moving => Self::refused(format!("tenant {tenant} is moving")),
            State::Unplaced | State::FailedOver => {
                // No node runs it: the record only has to say that nothing may place it.
                rec.epoch += 1;
                rec.node = None;
                rec.moving_to = None;
                rec.state = State::Held;
                self.stored_ok(&rec)
            }
            State::Running | State::Starting => {
                let node = rec.node.clone();
                let url = node
                    .as_deref()
                    .filter(|n| self.leases.is_live(n))
                    .and_then(|n| self.leases.control_url(n));
                rec.epoch += 1;
                let Some(url) = url else {
                    // The node is lost: it stops the instance when its own lease ends, and the
                    // record no longer lists the instance as its own, so it does not start it
                    // again. The instance restarts from its last snapshot on a release.
                    rec.node = None;
                    rec.state = State::Held;
                    return self.stored_ok(&rec);
                };
                match self
                    .nodes
                    .drain(&url, tenant, rec.epoch, self.cfg.ensure_deadline_ms)
                    .await
                {
                    Ok(_) => {
                        rec.state = State::Held;
                        self.stored_ok(&rec)
                    }
                    Err(e) => {
                        // The node may have raised its epoch: the record follows it.
                        let _ = self.store.put(&rec);
                        Self::refused(format!(
                            "node {} did not stop {tenant}: {e}",
                            node.unwrap_or_default()
                        ))
                    }
                }
            }
        }
    }

    pub(super) async fn release_hold(self: &Arc<Self>, tenant: &str) -> DirectoryReply {
        if !valid_tenant_name(tenant) {
            return Self::refused(format!("{tenant:?} is not a tenant name"));
        }
        let lock = self.lock_of(tenant);
        let _held = lock.lock().await;
        let mut rec = match self.store.tenant(tenant) {
            Ok(Some(rec)) => rec,
            Ok(None) => return DirectoryReply::NotFound,
            Err(e) => return Self::refused(e),
        };
        if rec.state != State::Held {
            // Not held: make sure it runs, which is what a repeat of a release asks.
            return match self.activate_locked(rec).await {
                DirectoryReply::Placed(_) => DirectoryReply::Ok,
                other => other,
            };
        }
        let same_node = rec
            .node
            .clone()
            .filter(|n| self.leases.is_live(n))
            .and_then(|n| self.leases.control_url(&n).map(|url| (n, url)));
        let Some((node, url)) = same_node else {
            rec.node = None;
            return match self.place_and_ensure(rec, State::Held).await {
                Ok(_) => DirectoryReply::Ok,
                Err(e) => Self::refused(e),
            };
        };
        self.leases.reserve(&node, rec.need.memory_mb);
        rec.epoch += 1;
        rec.state = State::Starting;
        if let Err(e) = self.store.put(&rec) {
            self.leases.release(&node, rec.need.memory_mb);
            return Self::refused(e);
        }
        match self
            .nodes
            .ensure(&url, tenant, rec.epoch, self.cfg.ensure_deadline_ms)
            .await
        {
            Ok(_) => {
                rec.state = State::Running;
                self.stored_ok(&rec)
            }
            Err(e) => {
                self.leases.release(&node, rec.need.memory_mb);
                rec.state = State::Held;
                let _ = self.store.put(&rec);
                Self::refused(format!("node {node} did not start {tenant}: {e}"))
            }
        }
    }

    fn stored_ok(&self, rec: &super::store::TenantRecord) -> DirectoryReply {
        match self.store.put(rec) {
            Ok(()) => DirectoryReply::Ok,
            Err(e) => Self::refused(e),
        }
    }
}
