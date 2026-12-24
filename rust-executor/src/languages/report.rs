//! What a language runtime tells `perspective.status` and `perspective.languageLog`: plain
//! data, no runtime behind it. The web executor, which runs no language, builds this file
//! too (`web/stubs/languages`).

use serde::{Deserialize, Serialize};
use ts_rs::TS;

/// A language isolate's V8 heap, in bytes (`v8::HeapStatistics`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export)]
pub struct LanguageHeap {
    #[ts(type = "number")]
    pub used_bytes: u64,
    #[ts(type = "number")]
    pub total_bytes: u64,
    /// The heap size V8 stops at (out of memory).
    #[ts(type = "number")]
    pub limit_bytes: u64,
}

/// A language's report on its sync: named strings, numbers and booleans.
pub type SyncReport = std::collections::BTreeMap<String, SyncReportValue>;

/// One value of a [`SyncReport`].
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(untagged)]
pub enum SyncReportValue {
    Bool(bool),
    Number(f64),
    Text(String),
}

/// The level of a log line. Ordered from the most to the least severe.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize, TS)]
#[serde(rename_all = "lowercase")]
#[ts(export)]
pub enum LanguageLogLevel {
    Error,
    Warn,
    Info,
    Debug,
    Trace,
}

/// One line. `seq` rises with every line and is unique in the executor process: the lines of
/// a restarted runtime come after the lines of the runtime before it. `at` is Unix
/// milliseconds.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, TS)]
#[ts(export)]
pub struct LanguageLogLine {
    #[ts(type = "number")]
    pub seq: u64,
    #[ts(type = "number")]
    pub at: u64,
    pub level: LanguageLogLevel,
    pub text: String,
}

/// A page of a runtime's log.
#[derive(Debug, Clone, Default, PartialEq, Serialize, Deserialize, TS)]
#[ts(export)]
pub struct LanguageLog {
    /// The lines after `after`, oldest first, at `minLevel` or more severe.
    pub lines: Vec<LanguageLogLine>,
    /// The `after` of the next read: the newest `seq` the ring holds.
    #[ts(type = "number")]
    pub next: u64,
    /// Lines after `after` left the ring before this read, or the runtime restarted since.
    pub dropped: bool,
}
