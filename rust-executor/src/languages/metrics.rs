//! The language call counters `GET /metrics` reads (`crate::metrics::LanguageRow`), and the
//! runtime of one loaded language that `perspective.status` reads.

use super::language_runtime_handle::LanguageRuntimeHandle;
use super::LanguageController;

impl LanguageController {
    /// The call counters of every loaded language (`GET /metrics`). An unloaded language is
    /// not in the runtimes map, so it is not here.
    pub async fn call_stats(&self) -> Vec<crate::metrics::LanguageRow> {
        self.runtimes
            .lock()
            .await
            .iter()
            .map(|(address, handle)| {
                crate::metrics::LanguageRow::of(
                    address,
                    handle.language_name.as_deref(),
                    &handle.call_stats,
                )
            })
            .collect()
    }

    /// The runtime of the language at `address` when it is loaded now. Loads nothing.
    pub async fn loaded_runtime(&self, address: &str) -> Option<LanguageRuntimeHandle> {
        self.runtimes.lock().await.get(address).cloned()
    }
}
