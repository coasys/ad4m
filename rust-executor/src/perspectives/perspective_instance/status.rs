//! `perspective.status`: the state of one perspective and what its neighbourhood costs, read
//! from what the executor holds. The sync loop, the commit path and the inbound path record
//! their last outcome here, in memory: the records start empty at every executor start.

use super::PerspectiveInstance;
use crate::languages::language::Language;
use crate::languages::report::{LanguageHeap, LanguageLog, LanguageLogLevel, SyncReport};
#[cfg(not(target_arch = "wasm32"))]
use crate::languages::LanguageController;
use crate::metrics::now_unix_ms;
use crate::perspectives::sparql_store::EvalStop;
use crate::types::{PerspectiveDiff, PerspectiveState};
use anyhow::Error as AnyError;
use serde::{Deserialize, Serialize};
#[cfg(not(target_arch = "wasm32"))]
use std::path::PathBuf;
use std::sync::atomic::Ordering;
use std::time::Duration;
use ts_rs::TS;

/// How long the status waits for the language's heap figures and for its report. A
/// language busy in a long call answers late, and the status leaves those fields out.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) const LANGUAGE_ANSWER_DEADLINE: Duration = Duration::from_secs(1);

/// How long the status reuses the measured size of the link language's storage directory.
/// The walk costs a `stat` per file, the size changes slowly, and a UI polls the status every
/// few seconds.
#[cfg(not(target_arch = "wasm32"))]
pub(crate) const STORAGE_SIZE_MAX_AGE: Duration = Duration::from_secs(60);

/// The state of one perspective. Times are Unix milliseconds; counters run from the
/// executor's start.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct PerspectiveStatus {
    pub uuid: String,
    pub state: PerspectiveState,
    pub sync: SyncStatus,
    pub outbound: OutboundStatus,
    pub inbound: InboundStatus,
    pub store: StoreStatus,
    /// The link language; absent for a private perspective. Its figures are the
    /// neighbourhood's, shared by every local agent in it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub language: Option<LanguageStatus>,
    /// The local agents that own this perspective.
    #[ts(type = "number")]
    pub shared_with: u64,
    /// The last client query on it, local link write, or inbound diff.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "number")]
    pub last_activity_at: Option<u64>,
}

/// The link language's `sync()`, as the sync loop last ran it.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct SyncStatus {
    /// The last sync that succeeded.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "number")]
    pub last_at: Option<u64>,
    /// The last sync that failed, and its error. Later than `lastAt` while sync fails.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "number")]
    pub last_error_at: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub last_error: Option<String>,
    /// When the loop syncs next, at the latest.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "number")]
    pub next_at: Option<u64>,
}

/// Local writes on their way to the link language.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct OutboundStatus {
    /// Diffs waiting in the queue, and their stored bytes.
    #[ts(type = "number")]
    pub queued_diffs: u64,
    #[ts(type = "number")]
    pub queued_bytes: u64,
    /// Diffs taken out of the queue after the language refused them: never sent again.
    #[ts(type = "number")]
    pub parked_diffs: u64,
    /// The last commit the language accepted.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "number")]
    pub last_commit_at: Option<u64>,
    /// The error of the last commit the language failed, until one is accepted again.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub last_commit_error: Option<String>,
}

/// What the link language delivered.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct InboundStatus {
    /// The last diff the language delivered.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "number")]
    pub last_diff_at: Option<u64>,
}

/// The links the store holds, and the store's link writes since the executor started.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct StoreStatus {
    #[ts(type = "number")]
    pub links: u64,
    /// Of `links`, the ones shared with the neighbourhood.
    #[ts(type = "number")]
    pub shared_links: u64,
    /// Links added to and removed from the store by local writes and inbound diffs. A write
    /// counts only the links it changed: not a link the store held already, nor a removal
    /// of a link it did not hold.
    #[ts(type = "number")]
    pub links_added: u64,
    #[ts(type = "number")]
    pub links_removed: u64,
}

/// The neighbourhood's link language and what it costs.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct LanguageStatus {
    pub address: String,
    /// Whether the language's runtime is in memory now. When it is not, `heap` and
    /// `report` are absent and the call counters are 0.
    pub loaded: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub heap: Option<LanguageHeap>,
    /// The size of the language's storage directory on disk. Absent when the read stopped
    /// before the size was measured.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "number")]
    pub storage_bytes: Option<u64>,
    /// Calls into the language since its runtime started. The status's own read of the
    /// language (`report`) is not one of them.
    #[ts(type = "number")]
    pub calls: u64,
    #[ts(type = "number")]
    pub errors: u64,
    #[ts(type = "number")]
    pub in_flight: i64,
    pub mean_call_ms: f64,
    /// The language's own report (`perspectiveSyncStatus`), when it exports one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional, type = "Record<string, string | number | boolean>")]
    pub report: Option<SyncReport>,
}

/// A measured size of a language's storage directory (`PerspectiveInstance::language_storage`).
#[cfg(not(target_arch = "wasm32"))]
#[derive(Debug)]
pub(crate) struct StorageSize {
    address: String,
    measured: std::time::Instant,
    bytes: u64,
}

/// The last outcomes the loops recorded (`PerspectiveInstance::status_records`).
#[derive(Debug, Default)]
pub(crate) struct StatusRecords {
    sync: SyncStatus,
    last_commit_at: Option<u64>,
    last_commit_error: Option<String>,
    last_diff_at: Option<u64>,
}

impl PerspectiveInstance {
    fn records(&self) -> std::sync::MutexGuard<'_, StatusRecords> {
        self.status_records
            .lock()
            .unwrap_or_else(|e| e.into_inner())
    }

    /// Records a `sync()` of the sync loop and when the loop syncs next.
    pub(super) fn record_sync(&self, result: &Result<(), AnyError>, next_in: Duration) {
        let now = now_unix_ms();
        let mut records = self.records();
        match result {
            Ok(()) => records.sync.last_at = Some(now),
            Err(e) => {
                records.sync.last_error_at = Some(now);
                records.sync.last_error = Some(format!("{e:#}"));
            }
        }
        records.sync.next_at = Some(now.saturating_add(next_in.as_millis() as u64));
    }

    /// Records a diff the link language delivered.
    pub(super) fn record_inbound_diff(&self) {
        self.records().last_diff_at = Some(now_unix_ms());
    }

    /// `link_language.commit(diff)`, with its outcome recorded: every commit to the link
    /// language goes through here.
    pub(crate) async fn commit_to_language(
        &self,
        link_language: &mut Language,
        diff: PerspectiveDiff,
    ) -> Result<Option<String>, AnyError> {
        let result = link_language.commit(diff).await;
        let mut records = self.records();
        match &result {
            Ok(_) => {
                records.last_commit_at = Some(now_unix_ms());
                records.last_commit_error = None;
            }
            Err(e) => records.last_commit_error = Some(format!("{e:#}")),
        }
        result
    }

    /// The status of this perspective. Reads memory, the pending-diff table and the store
    /// (its link counts, under `stop`); asks the language only for its heap and report, each
    /// bounded by [`LANGUAGE_ANSWER_DEADLINE`]. Never waits for the network.
    pub async fn status(&self, stop: &EvalStop) -> Result<PerspectiveStatus, AnyError> {
        let handle = self.persisted.snapshot();
        let queue = crate::db_backend::db_backend().pending_diff_counts(&self.uuid)?;
        let (links, shared_links) = self.sparql_store.link_counts(stop).await?;
        let (sync, last_commit_at, last_commit_error, last_diff_at) = {
            let records = self.records();
            (
                records.sync.clone(),
                records.last_commit_at,
                records.last_commit_error.clone(),
                records.last_diff_at,
            )
        };
        let language = match &handle.neighbourhood {
            Some(neighbourhood) => Some(
                self.language_status(stop, &neighbourhood.data.link_language)
                    .await,
            ),
            None => None,
        };
        let mut last_activity_at = self.metrics.last_activity_at().max(last_diff_at);
        if let Some(overlay) = &self.overlay_metrics {
            last_activity_at = last_activity_at.max(overlay.last_activity_at());
        }
        let overlay_added = self
            .overlay_metrics
            .as_ref()
            .map(|metrics| metrics.links_added.load(Ordering::Relaxed))
            .unwrap_or(0);
        let overlay_removed = self
            .overlay_metrics
            .as_ref()
            .map(|metrics| metrics.links_removed.load(Ordering::Relaxed))
            .unwrap_or(0);
        Ok(PerspectiveStatus {
            uuid: handle.uuid,
            state: handle.state,
            sync,
            outbound: OutboundStatus {
                queued_diffs: queue.queued,
                queued_bytes: queue.queued_bytes,
                parked_diffs: queue.parked,
                last_commit_at,
                last_commit_error,
            },
            inbound: InboundStatus { last_diff_at },
            store: StoreStatus {
                links,
                shared_links,
                links_added: self.metrics.links_added.load(Ordering::Relaxed) + overlay_added,
                links_removed: self.metrics.links_removed.load(Ordering::Relaxed) + overlay_removed,
            },
            language,
            shared_with: handle
                .owners
                .as_ref()
                .map(|owners| owners.len() as u64)
                .filter(|&n| n > 0)
                // A perspective without owners belongs to the main agent.
                .unwrap_or(1),
            last_activity_at,
        })
    }

    /// The web executor runs no language and keeps no storage directory: the link
    /// language is never loaded.
    #[cfg(target_arch = "wasm32")]
    async fn language_status(&self, _stop: &EvalStop, address: &str) -> LanguageStatus {
        LanguageStatus {
            address: address.to_string(),
            ..Default::default()
        }
    }

    /// The link language at `address`: its runtime figures when it is loaded, and the size
    /// of its storage directory, unless `stop` fires first.
    #[cfg(not(target_arch = "wasm32"))]
    async fn language_status(&self, stop: &EvalStop, address: &str) -> LanguageStatus {
        let storage_bytes = self
            .language_storage_bytes(
                stop,
                address,
                crate::utils::language_storage_directory(address),
            )
            .await;
        let runtime = LanguageController::global_instance()
            .loaded_runtime(address)
            .await;
        let Some(runtime) = runtime else {
            return LanguageStatus {
                address: address.to_string(),
                storage_bytes,
                ..Default::default()
            };
        };
        let attached = self.link_language.read().await.clone();
        let heap = tokio::time::timeout(LANGUAGE_ANSWER_DEADLINE, runtime.heap());
        let report = async {
            let language = attached?;
            tokio::time::timeout(LANGUAGE_ANSWER_DEADLINE, language.sync_status(&runtime))
                .await
                .ok()?
                .ok()?
        };
        let (heap, report) = tokio::join!(heap, report);
        let row = crate::metrics::LanguageRow::of(address, None, &runtime.call_stats);
        LanguageStatus {
            address: address.to_string(),
            loaded: true,
            heap: heap.ok().and_then(Result::ok),
            storage_bytes,
            calls: row.calls,
            errors: row.errors,
            in_flight: row.in_flight,
            mean_call_ms: if row.calls == 0 {
                0.0
            } else {
                row.call_micros as f64 / row.calls as f64 / 1000.0
            },
            report,
        }
    }

    /// The size of `dir`, the storage directory of the language at `address`: measured at
    /// most once per [`STORAGE_SIZE_MAX_AGE`], one walk at a time; 0 when the walk fails.
    /// `None` when `stop` fires first: a walk already started finishes and keeps its size
    /// for the next read.
    #[cfg(not(target_arch = "wasm32"))]
    pub(super) async fn language_storage_bytes(
        &self,
        stop: &EvalStop,
        address: &str,
        dir: PathBuf,
    ) -> Option<u64> {
        let measure = async {
            let mut last = self.language_storage.clone().lock_owned().await;
            if let Some(size) = last.as_ref().filter(|size| {
                size.address == address && size.measured.elapsed() < STORAGE_SIZE_MAX_AGE
            }) {
                return size.bytes;
            }
            let address = address.to_string();
            tokio::task::spawn_blocking(move || {
                let bytes = crate::metrics::dir_bytes(&dir).unwrap_or(0);
                *last = Some(StorageSize {
                    address,
                    measured: std::time::Instant::now(),
                    bytes,
                });
                bytes
            })
            .await
            .unwrap_or(0)
        };
        stop.race("storage size", measure).await.ok()
    }

    /// The log lines of this perspective's link language after `after`, at `min_level` or
    /// more severe; `None` for a perspective with no neighbourhood. A language that is not
    /// loaded has no lines.
    pub async fn language_log(
        &self,
        after: Option<u64>,
        min_level: Option<LanguageLogLevel>,
    ) -> Option<LanguageLog> {
        let address = self.persisted.snapshot().neighbourhood?.data.link_language;
        #[cfg(not(target_arch = "wasm32"))]
        if let Some(runtime) = LanguageController::global_instance()
            .loaded_runtime(&address)
            .await
        {
            return Some(runtime.log.read(after, min_level));
        }
        // No runtime to read (always so in the web executor): an empty page.
        #[cfg(target_arch = "wasm32")]
        let _ = (address, min_level);
        Some(LanguageLog {
            next: after.unwrap_or(0),
            ..Default::default()
        })
    }
}

#[cfg(test)]
#[path = "status_tests.rs"]
mod tests;
