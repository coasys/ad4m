//! What one API listener bounds on its WebSocket RPC sockets, so that the memory they hold
//! stays bounded however many clients connect.
//!
//! - A socket that presented no token may send frames and messages up to
//!   [`PRE_AUTH_MAX_MESSAGE_BYTES`]. The largest call such a socket makes is a login
//!   statement or a capability request, a few KiB; 64 KiB leaves ample room. A larger frame
//!   closes the socket with 1009 before any of it is parsed. A socket with a token keeps the
//!   WebSocket library's own limits.
//! - The sockets without a token are counted: [`MAX_ANONYMOUS_SOCKETS`] together and
//!   [`MAX_ANONYMOUS_SOCKETS_PER_ADDRESS`] for one client address. A socket past either is
//!   closed with 1013 and a reason.
//! - The text of the frames that are being parsed, over all sockets, is bounded by
//!   [`PARSE_BUDGET_BYTES`]: a frame waits for room before it becomes a JSON value.
//!
//! The values are constants: the executor config has no section for API limits.

use std::collections::HashMap;
use std::sync::{Arc, Mutex};

use tokio::sync::{OwnedSemaphorePermit, Semaphore};

/// Largest frame and message, in bytes, a socket without a token may send.
pub(crate) const PRE_AUTH_MAX_MESSAGE_BYTES: usize = 64 * 1024;

/// Sockets without a token that one listener holds open at once.
pub(crate) const MAX_ANONYMOUS_SOCKETS: usize = 1024;

/// Sockets without a token that one client address may hold open at once.
pub(crate) const MAX_ANONYMOUS_SOCKETS_PER_ADDRESS: usize = 128;

/// Bytes of frame text that one listener parses at once. A frame larger than the budget
/// takes all of it.
pub(crate) const PARSE_BUDGET_BYTES: usize = 64 * 1024 * 1024;

/// Why a socket without a token was refused.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Refusal {
    Total,
    PerAddress,
}

impl Refusal {
    /// The close reason the client reads.
    pub(crate) fn reason(self) -> &'static str {
        match self {
            Refusal::Total => "Too many open sockets without a token; try again later",
            Refusal::PerAddress => {
                "Too many open sockets without a token from this address; try again later"
            }
        }
    }
}

#[derive(Default)]
struct Anonymous {
    total: usize,
    by_address: HashMap<String, usize>,
}

/// The limits of one API listener.
pub struct SocketLimits {
    total_cap: usize,
    per_address_cap: usize,
    anonymous: Mutex<Anonymous>,
    parse: Arc<Semaphore>,
}

impl SocketLimits {
    pub(crate) fn new(total_cap: usize, per_address_cap: usize, parse_budget: usize) -> Self {
        Self {
            total_cap,
            per_address_cap,
            anonymous: Mutex::default(),
            parse: Arc::new(Semaphore::new(parse_budget)),
        }
    }

    /// The listener's limits at their default values.
    pub(crate) fn standard() -> Arc<Self> {
        Arc::new(Self::new(
            MAX_ANONYMOUS_SOCKETS,
            MAX_ANONYMOUS_SOCKETS_PER_ADDRESS,
            PARSE_BUDGET_BYTES,
        ))
    }

    /// A slot for a socket without a token from `address`, held until it is dropped.
    pub(crate) fn admit_anonymous(
        self: &Arc<Self>,
        address: &str,
    ) -> Result<AnonymousSlot, Refusal> {
        let mut held = self.anonymous.lock().unwrap_or_else(|e| e.into_inner());
        if held.total >= self.total_cap {
            return Err(Refusal::Total);
        }
        let from_address = held.by_address.get(address).copied().unwrap_or(0);
        if from_address >= self.per_address_cap {
            return Err(Refusal::PerAddress);
        }
        held.total += 1;
        held.by_address
            .insert(address.to_string(), from_address + 1);
        Ok(AnonymousSlot {
            limits: self.clone(),
            address: address.to_string(),
        })
    }

    /// The shared budget of bytes being parsed.
    pub(crate) fn parse_budget(&self) -> Arc<Semaphore> {
        self.parse.clone()
    }
}

/// One open socket without a token; dropping it frees its place.
pub(crate) struct AnonymousSlot {
    limits: Arc<SocketLimits>,
    address: String,
}

impl Drop for AnonymousSlot {
    fn drop(&mut self) {
        let mut held = self
            .limits
            .anonymous
            .lock()
            .unwrap_or_else(|e| e.into_inner());
        held.total = held.total.saturating_sub(1);
        if let Some(count) = held.by_address.get_mut(&self.address) {
            *count -= 1;
            if *count == 0 {
                held.by_address.remove(&self.address);
            }
        }
    }
}

/// Waits for room to parse `bytes` of frame text. The permit frees the room when dropped.
/// A frame larger than the whole budget takes all of it.
pub(crate) async fn reserve_parse(budget: &Arc<Semaphore>, bytes: usize) -> OwnedSemaphorePermit {
    let wanted = bytes.clamp(1, PARSE_BUDGET_BYTES.min(u32::MAX as usize)) as u32;
    // The semaphore is never closed, so acquiring cannot fail.
    budget
        .clone()
        .acquire_many_owned(wanted)
        .await
        .expect("the parse budget is never closed")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_total_cap_refuses_a_socket_from_any_address() {
        let limits = Arc::new(SocketLimits::new(2, 2, 1024));
        let _a = limits.admit_anonymous("192.0.2.1").unwrap();
        let _b = limits.admit_anonymous("192.0.2.2").unwrap();
        assert_eq!(
            limits.admit_anonymous("192.0.2.3").err(),
            Some(Refusal::Total)
        );
    }

    #[test]
    fn the_per_address_cap_leaves_other_addresses_alone() {
        let limits = Arc::new(SocketLimits::new(10, 2, 1024));
        let _a = limits.admit_anonymous("192.0.2.1").unwrap();
        let _b = limits.admit_anonymous("192.0.2.1").unwrap();
        assert_eq!(
            limits.admit_anonymous("192.0.2.1").err(),
            Some(Refusal::PerAddress)
        );
        assert!(limits.admit_anonymous("192.0.2.2").is_ok());
    }

    #[test]
    fn a_dropped_slot_frees_its_place() {
        let limits = Arc::new(SocketLimits::new(1, 1, 1024));
        let slot = limits.admit_anonymous("192.0.2.1").unwrap();
        assert!(limits.admit_anonymous("192.0.2.1").is_err());
        drop(slot);
        let again = limits.admit_anonymous("192.0.2.1");
        assert!(again.is_ok());
        assert_eq!(limits.anonymous.lock().unwrap().total, 1);
    }

    #[tokio::test]
    async fn a_frame_waits_for_budget_that_other_frames_hold() {
        let budget = Arc::new(Semaphore::new(100));
        let first = reserve_parse(&budget, 80).await;
        let mut second = Box::pin(reserve_parse(&budget, 40));
        assert!(futures::poll!(&mut second).is_pending());
        drop(first);
        let _second = second.await;
        assert_eq!(budget.available_permits(), 60);
    }
}
