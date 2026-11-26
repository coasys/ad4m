//! The `link_language` slot read through the handle: after a detach or a
//! re-attach, the slot still holds the language the perspective left until
//! the attach loop's next pass clears or replaces it — and every caller that
//! clones the slot before an `await` races that same window. These accessors
//! answer only the language the handle's neighbourhood still names.

use super::PerspectiveInstance;
use crate::languages::language::Language;

impl PerspectiveInstance {
    /// Whether the handle's neighbourhood still names `language`: a detach
    /// or a re-attach can land while a call into a cloned slot language is
    /// in flight, and that call's result belongs to the language the
    /// perspective left — it must not mark or send anything then.
    pub(crate) async fn link_language_is_current(&self, language: &Language) -> bool {
        self.persisted
            .lock()
            .await
            .neighbourhood
            .as_ref()
            .is_some_and(|nh| nh.data.link_language == language.address())
    }

    /// The attached language the handle's neighbourhood still names, `None`
    /// while the slot holds one it left (a detach or a re-attach the attach
    /// loop has not cleared or replaced yet): no call goes to a language the
    /// perspective is not on any more.
    pub(crate) async fn current_link_language(&self) -> Option<Language> {
        match self.link_language.read().await.clone() {
            Some(language) if self.link_language_is_current(&language).await => Some(language),
            _ => None,
        }
    }
}
