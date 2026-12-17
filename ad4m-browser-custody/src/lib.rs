//! A browser as a linked device of a person's identity. See `AGENTS.md`.
//!
//! [`custody::Custody`] is the whole of it, over three ports ([`ports`]) and the identity
//! store's HTTP; on wasm32 `js` wires the ports to `fetch`, IndexedDB and WebCrypto and exports
//! the calls with wasm-bindgen.

pub mod custody;
pub mod error;
pub mod ports;
pub mod session;
pub mod vault;

#[cfg(target_arch = "wasm32")]
mod js;

pub use custody::Custody;
pub use error::Error;
