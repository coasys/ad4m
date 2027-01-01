//! Who may change the mounts of a neighbourhood, and which entries count
//! (mount design §2.6). Two hooks, so governance plugs in at one place:
//!
//! - H1 [`PerspectiveInstance::authorise_mount_change`]: called before a
//!   mount or unmount writes its entry. Today: the caller is an owner of
//!   this perspective (any member may mount, as any member may register
//!   shapes). With governance: ask the evaluator whether this DID may add
//!   this link under `ad4m://dna`.
//! - H2 [`PerspectiveInstance::entry_counts`]: called by the log rule
//!   (`mount_entry::mounts_in_force`) on every node for every entry. Today:
//!   only Shared entries with a verified proof count. With governance draft 4 step 1: the
//!   same "DNA link counts" predicate as the shape readers.

#[cfg(not(target_arch = "wasm32"))]
use anyhow::anyhow;
#[cfg(not(target_arch = "wasm32"))]
use anyhow::Error as AnyError;

#[cfg(not(target_arch = "wasm32"))]
use super::mount_entry::SharedMount;
#[cfg(not(target_arch = "wasm32"))]
use super::mounts::owner_context_of;
use super::PerspectiveInstance;
#[cfg(not(target_arch = "wasm32"))]
use crate::agent::AgentContext;
use crate::types::{DecoratedLinkExpression, LinkStatus};

impl PerspectiveInstance {
    /// H1: may `ctx` write `change`? Refused unless `ctx` owns this
    /// perspective: one of its owners, or the main agent of a perspective
    /// with no owner. The RPC guard has already checked the capability.
    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) async fn authorise_mount_change(
        &self,
        ctx: &AgentContext,
        change: &SharedMount,
    ) -> Result<(), AnyError> {
        let owners = self.persisted.load().get_owners();
        let owns = if owners.is_empty() {
            ctx.is_main_agent()
        } else {
            owners
                .into_iter()
                .any(|owner| &owner_context_of(Some(owner)) == ctx)
        };
        if owns {
            Ok(())
        } else {
            Err(anyhow!(
                "only an owner of perspective {} may change its mounts (purpose {})",
                self.uuid,
                change.purpose
            ))
        }
    }

    /// H2: does this entry link count for the log rule? Every entry with a
    /// valid signature counts until governance lands.
    pub(crate) fn entry_counts(&self, link: &DecoratedLinkExpression) -> bool {
        link.status == Some(LinkStatus::Shared) && link.proof.valid == Some(true)
    }
}
