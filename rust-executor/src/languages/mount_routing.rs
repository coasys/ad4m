//! The mounted-language → perspectives routing record the `mountDelta`
//! router reads (design §1.5).
use std::collections::{HashMap, HashSet};
use std::sync::{Arc, RwLock};

use super::LanguageController;

/// Mounted language address → the uuids of the perspectives holding that
/// mount. `mount`/`unmount`/`restore_mounts` keep it current; the mount
/// link in the perspective's store is the persisted record this mirrors,
/// so it is rebuilt at every start (design §2.3). The link-language
/// signal router reads it to send `mountDelta`s to the mounting
/// perspectives — a uuid may name a perspective `PERSPECTIVES` does not
/// hold (a reopened instance restores its mounts before it registers).
/// Owned by `LanguageController` (its `mount_routing` field), not a
/// process-wide static.
#[derive(Clone, Default)]
pub(crate) struct MountRouting {
    by_language: Arc<RwLock<HashMap<String, HashSet<String>>>>,
}

impl MountRouting {
    /// Record that perspective `uuid` mounts `lang`.
    pub(crate) fn register(&self, lang: &str, uuid: &str) {
        self.by_language
            .write()
            .unwrap()
            .entry(lang.to_string())
            .or_default()
            .insert(uuid.to_string());
    }

    /// Drop `uuid` from `lang`'s mount set; an empty set loses its key.
    pub(crate) fn unregister(&self, lang: &str, uuid: &str) {
        let mut mounts = self.by_language.write().unwrap();
        if let Some(uuids) = mounts.get_mut(lang) {
            uuids.remove(uuid);
            if uuids.is_empty() {
                mounts.remove(lang);
            }
        }
    }

    /// The uuids of every perspective mounting `lang` — the signal
    /// router's delivery list for that language's `mountDelta`s.
    pub(crate) fn perspectives(&self, lang: &str) -> Vec<String> {
        self.by_language
            .read()
            .unwrap()
            .get(lang)
            .map(|uuids| uuids.iter().cloned().collect())
            .unwrap_or_default()
    }

    /// Drop every mount registration perspective `uuid` held.
    pub(crate) fn forget_perspective(&self, uuid: &str) {
        self.by_language.write().unwrap().retain(|_, uuids| {
            uuids.remove(uuid);
            !uuids.is_empty()
        });
    }
}

impl LanguageController {
    /// The routing record of which perspectives mount each language —
    /// the mounts the signal router delivers a language's `mountDelta`s
    /// to.
    pub(crate) fn mount_routing(&self) -> MountRouting {
        self.mount_routing.clone()
    }
}
