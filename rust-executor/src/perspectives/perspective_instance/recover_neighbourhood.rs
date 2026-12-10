//! Recovering the `neighbourhood` field of a neighbourhood handle that
//! restored without one, from the handle's `shared_url`.

use super::PerspectiveInstance;
use crate::languages::LanguageController;
use crate::perspectives::update_perspective_with;

impl PerspectiveInstance {
    /// The `neighbourhood` field of a neighbourhood handle that restored
    /// without one (a NULL or unparseable column, a synthetic handle): the
    /// handle's `shared_url` still names it — a join's `neighbourhood://<expr>`
    /// refetches the expression through the neighbourhood language and the
    /// handle writes it back, waking this loop to attach. Answers whether the
    /// handle holds a neighbourhood after the call; a fetch that fails or finds
    /// none logs at warn so the caller retries on its backoff.
    pub(super) async fn recover_neighbourhood(&self) -> bool {
        let Some(url) = self.persisted.load().shared_url.clone() else {
            return false;
        };
        let address = match crate::neighbourhoods::neighbourhood_address(&url) {
            Ok(address) => address,
            Err(e) => {
                // Permanently invalid: no backoff will fix a URL that does not parse.
                log::error!(
                    "ensure_link_language: shared_url {} of perspective {} is not a neighbourhood URL: {}",
                    url,
                    self.uuid,
                    e
                );
                return false;
            }
        };
        let neighbourhood = match LanguageController::get_neighbourhood(address).await {
            Ok(Some(neighbourhood)) => neighbourhood,
            Ok(None) => {
                log::warn!(
                    "ensure_link_language: neighbourhood {} of perspective {} is not fetchable; the link language stays unattached",
                    url,
                    self.uuid
                );
                return false;
            }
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
        match update_perspective_with(&self.uuid, |h| {
            if h.neighbourhood.is_none() {
                h.neighbourhood = Some(neighbourhood.clone());
            }
        })
        .await
        {
            Ok(_) => {
                log::info!(
                    "ensure_link_language: recovered neighbourhood {} of perspective {}",
                    url,
                    self.uuid
                );
                true
            }
            Err(e) => {
                log::warn!(
                    "ensure_link_language: neighbourhood write-back for perspective {} failed: {}",
                    self.uuid,
                    e
                );
                false
            }
        }
    }
}
