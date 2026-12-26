//! The flows a surface runs with the master key: each opens the vault once.

pub mod approve;
pub mod cancel;
pub mod create;
pub mod guardians;
pub mod link;
pub mod master;
pub mod recover;
pub mod requests;
pub mod restore;
pub mod revoke;
pub mod rotate;
pub mod unlink;
pub mod vouch;

use crate::executor::{ExecutorRpc, ViaExecutor};
use crate::vault::Vault;
use crate::{Clock, Random};

/// What the recovery flows (`guardians`, `approve`, `recover`, `cancel`) run on: the executor of
/// the device, the vault of the app, and the surface's clock and randomness.
pub struct FlowCtx<'a, R: ExecutorRpc> {
    pub executor: &'a ViaExecutor<R>,
    pub vault: &'a dyn Vault,
    pub clock: &'a dyn Clock,
    pub random: &'a dyn Random,
}
