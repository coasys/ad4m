//! The service client kit: what a caller and a server of a local service share.
//!
//! A service here is a process on a loopback socket that answers JSON over HTTP (the node
//! agent's control socket, the tenant directory). The kit has the parts that more than one of
//! them use, and no part that none of them uses:
//!
//! - [`request`]: [`Call`] (a request with an id, a deadline and an optional idempotency key),
//!   [`CallError`], the [`ServiceClient`] that sends one, and the server's [`Admission`] and
//!   [`Idempotent`] guards;
//! - [`backoff`]: [`Backoff`], the pauses before a failed link or child starts again;
//! - [`proof`]: [`CallerProof`], which of the service's callers a bearer token belongs to.

pub mod backoff;
pub mod proof;
pub mod request;

pub use backoff::Backoff;
pub use proof::{Caller, CallerProof};
pub use request::{Admission, Call, CallError, Idempotent, ServiceClient};
