//! Recovering the `neighbourhood` field of a neighbourhood handle that
//! restored without one, from the handle's `shared_url`.

use super::PerspectiveInstance;
use crate::languages::LanguageController;
use crate::perspectives::update_perspective_with;
use crate::rt::time::sleep;
use std::time::Duration;

/// How long one `recover_neighbourhood` pass waits on the language's
/// `expressionGet` before the pass gives up. A read still running then keeps
/// running — it is the perspective's one outstanding read — so this bounds
/// the pass, not the fetch.
const RECOVER_READ_WAIT: Duration = Duration::from_secs(5);

impl PerspectiveInstance {
    /// Try to fill `self.persisted.neighbourhood` from the `shared_url` already on the
    /// restored handle. Returns true when the handle is now complete — the caller loop
    /// proceeds to attaching the language. The read runs while the perspective lives:
    /// a language that never answers leaves it parked in `recovery_read` — a started
    /// language call resolves no sooner than the language ends it — where later passes
    /// keep polling it instead of stacking another read, and where teardown aborts it.
    /// Teardown also ends this wait at once.
    pub(super) async fn recover_neighbourhood(&self) -> bool {
        let Some(url) = self.persisted.load().shared_url.clone() else {
            return false;
        };
        let address = match crate::neighbourhoods::neighbourhood_address(&url) {
            Ok(address) => address,
            Err(e) => {
                log::warn!(
                    "ensure_link_language: neighbourhood url {} for perspective {} is invalid: {}",
                    url,
                    self.uuid,
                    e
                );
                return false;
            }
        };
        // The slot is held through the wait, so a second caller queues behind
        // it rather than starting a second read; the read it carries stays
        // the perspective's one outstanding read.
        let mut slot = self.recovery_read.lock().await;
        if slot.is_none() {
            *slot = Some(crate::rt::spawn(LanguageController::get_neighbourhood(
                address,
            )));
        }
        let result = tokio::select! {
            biased;
            // `wakes.teardown` fires only on teardown, which aborts the parked
            // read itself (`teardown_background_tasks`).
            _ = self.wakes.teardown.notified() => return false,
            result = slot.as_mut().unwrap() => result,
            _ = sleep(RECOVER_READ_WAIT) => return false,
        };
        // The read resolved: its output is out, the parked handle is spent.
        *slot = None;
        let neighbourhood = match result {
            Ok(Ok(Some(neighbourhood))) => neighbourhood,
            Ok(Ok(None)) => {
                log::warn!(
                    "ensure_link_language: neighbourhood {} for perspective {} not found, waiting for publish",
                    url,
                    self.uuid
                );
                return false;
            }
            Ok(Err(e)) => {
                log::warn!(
                    "ensure_link_language: neighbourhood fetch {} for perspective {} failed: {}",
                    url,
                    self.uuid,
                    e
                );
                return false;
            }
            // The read's own task ended abnormally: aborted or panicked.
            Err(e) => {
                log::warn!(
                    "ensure_link_language: neighbourhood fetch {} for perspective {} failed: {}",
                    url,
                    self.uuid,
                    e
                );
                return false;
            }
        };
        if let Err(e) = update_perspective_with(&self.uuid, |h| {
            fill_recovered_neighbourhood(h, neighbourhood);
        })
        .await
        {
            log::warn!(
                "ensure_link_language: writing the recovered neighbourhood for perspective {} failed: {}",
                self.uuid,
                e
            );
            return false;
        }
        true
    }
}

/// Writes a recovered neighbourhood into the stored handle, inside the serialized mutation.
/// Fills only a missing neighbourhood: one that arrived by another path (a publish) wins.
/// Keeps `NeighbourhoodCreationInitiated`: a restored creator still has to queue its unsent
/// Shared links on attach (`attach_link_language` checks that state), so recovery must not
/// turn it into a join. Any other state becomes `NeighbourhoodJoinInitiated`.
fn fill_recovered_neighbourhood(
    h: &mut crate::types::PerspectiveHandle,
    neighbourhood: crate::types::DecoratedNeighbourhoodExpression,
) {
    if h.neighbourhood.is_some() {
        return;
    }
    h.neighbourhood = Some(neighbourhood);
    if h.state != crate::types::PerspectiveState::NeighbourhoodCreationInitiated {
        h.state = crate::types::PerspectiveState::NeighbourhoodJoinInitiated;
    }
}

#[cfg(test)]
mod tests {
    use super::fill_recovered_neighbourhood;
    use crate::types::{
        DecoratedNeighbourhoodExpression as Neighbourhood, PerspectiveHandle, PerspectiveState,
    };

    fn handle(state: PerspectiveState) -> PerspectiveHandle {
        PerspectiveHandle {
            state,
            shared_url: Some("neighbourhood://x".to_string()),
            ..Default::default()
        }
    }

    #[test]
    fn a_recovered_creator_keeps_creation_initiated() {
        let mut h = handle(PerspectiveState::NeighbourhoodCreationInitiated);
        fill_recovered_neighbourhood(&mut h, Neighbourhood::default());
        assert!(h.neighbourhood.is_some());
        assert_eq!(h.state, PerspectiveState::NeighbourhoodCreationInitiated);
    }

    #[test]
    fn a_recovered_joiner_becomes_join_initiated() {
        let mut h = handle(PerspectiveState::Synced);
        fill_recovered_neighbourhood(&mut h, Neighbourhood::default());
        assert!(h.neighbourhood.is_some());
        assert_eq!(h.state, PerspectiveState::NeighbourhoodJoinInitiated);
    }

    #[test]
    fn a_neighbourhood_already_present_is_left_alone() {
        let mut h = handle(PerspectiveState::Synced);
        h.neighbourhood = Some(Neighbourhood::default());
        fill_recovered_neighbourhood(&mut h, Neighbourhood::default());
        assert_eq!(h.state, PerspectiveState::Synced);
    }
}
