//! `ad4m-custody`: the desktop app's master-key custody.
//!
//! - [`vault::DesktopVault`] keeps master keys in this computer's store ([`store`]): the macOS
//!   keychain behind Touch ID, or sealed under a passphrase ([`seal`]) in the Linux Secret
//!   Service, or in a 0600 file — on Linux where there is no Secret Service, and on macOS where
//!   the build lacks the keychain entitlement.
//! - [`enc::CustodyEncKey`] is the X25519 key the key log lists beside this computer's executor
//!   device key, kept in the same store with no unlock: the holder seals the master key and wraps
//!   the record key to it, and the service opens both, so the executor only passes sealed text on.
//! - [`pending`] keeps the incept of an identity made here until its publish is confirmed, so a
//!   create the app did not see finish is completed on the next start rather than stranded.
//! - [`hosted`] is what the add-a-host step asks of a host (`host.info`, `host.join`,
//!   `host.joinStatus`) and how it words the answers.
//! - [`service`] runs the identity client's flows — create, add a device, unlink or revoke one — for the identity
//!   window, and reaches the executor only over its RPC with the custody credential, behind
//!   [`enc::CustodyEncKey`]'s adapter.
//! - [`email_page`] opens the identity services' email page in the system browser and listens on
//!   the loopback for the page's answer, the token that vouches for a new identity.
//! - [`window`] says which Tauri window may call which command.
//! - [`host`] is what every desktop host starts the service with: the custody folder. Which
//!   identity store the executor uses, and whether it trusts it, the service asks the executor.
//! - [`sidecar`] serves the service over stdin and stdout, as the `ad4m-custody` binary, for the
//!   Electron app.
//!
//! No Windows: the desktop app does not ship there. Nothing here links the executor;
//! `tests/boundary.rs` keeps it so.

pub mod email_page;
pub mod enc;
pub mod host;
pub mod hosted;
pub mod keylog;
pub mod pending;
pub mod seal;
pub mod service;
pub mod sidecar;
pub mod store;
pub mod vault;
pub mod window;

pub use pending::PendingIncepts;
pub use service::{
    spawn, CustodyError, CustodyHandle, CustodyPublic, ExecutorAddress, IdentityStep, Screen,
    StepInput, StepOutcome,
};
pub use vault::DesktopVault;
