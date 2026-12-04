//! The newest log lines of one language runtime, in memory, for `perspective.languageLog`.
//!
//! Each runtime owns one ring. It holds the console lines of the language's script and the
//! executor's own lines about that language (a failed operation, a long queue wait, a call
//! past its deadline). The ring is a copy for the UI: the log output is unchanged, nothing is
//! written to disk, and a restart or an unload empties it.
//!
//! The console ops run on the language's thread and find its ring through a thread-local the
//! thread sets when it starts ([`set_thread_ring`]), so a line never lands in another
//! language's ring. A console line on a thread with no ring (the executor's own JS core) goes
//! to no ring.

use log::Level;
use serde::{Deserialize, Serialize};
use std::cell::RefCell;
use std::collections::VecDeque;
use std::sync::{Arc, Mutex};
use ts_rs::TS;

/// The most lines a ring holds.
pub(crate) const MAX_LINES: usize = 2_000;
/// The most text bytes a ring holds.
pub(crate) const MAX_BYTES: usize = 512 * 1024;

/// The level of a line. Ordered from the most to the least severe.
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

impl From<Level> for LanguageLogLevel {
    fn from(level: Level) -> Self {
        match level {
            Level::Error => Self::Error,
            Level::Warn => Self::Warn,
            Level::Info => Self::Info,
            Level::Debug => Self::Debug,
            Level::Trace => Self::Trace,
        }
    }
}

/// One line. `seq` counts up from 1 at the runtime's start; `at` is Unix milliseconds.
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

/// A page of the ring.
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

#[derive(Debug)]
struct Ring {
    lines: VecDeque<LanguageLogLine>,
    bytes: usize,
    /// The `seq` of the next line pushed.
    next_seq: u64,
    max_lines: usize,
    max_bytes: usize,
}

/// One runtime's ring; clones share it.
#[derive(Debug, Clone)]
pub struct LanguageLogRing(Arc<Mutex<Ring>>);

impl Default for LanguageLogRing {
    fn default() -> Self {
        Self::with_limits(MAX_LINES, MAX_BYTES)
    }
}

impl LanguageLogRing {
    pub(crate) fn with_limits(max_lines: usize, max_bytes: usize) -> Self {
        Self(Arc::new(Mutex::new(Ring {
            lines: VecDeque::new(),
            bytes: 0,
            next_seq: 1,
            max_lines,
            max_bytes,
        })))
    }

    fn ring(&self) -> std::sync::MutexGuard<'_, Ring> {
        self.0.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Adds a line, dropping the oldest ones past the limits. A line longer than the byte
    /// limit is cut to it.
    pub fn push(&self, level: impl Into<LanguageLogLevel>, text: &str) {
        let mut ring = self.ring();
        let mut text = text.to_string();
        if text.len() > ring.max_bytes {
            let mut cut = ring.max_bytes;
            while !text.is_char_boundary(cut) {
                cut -= 1;
            }
            text.truncate(cut);
        }
        let seq = ring.next_seq;
        ring.next_seq += 1;
        ring.bytes += text.len();
        ring.lines.push_back(LanguageLogLine {
            seq,
            at: crate::metrics::now_unix_ms(),
            level: level.into(),
            text,
        });
        while ring.lines.len() > ring.max_lines || ring.bytes > ring.max_bytes {
            let Some(oldest) = ring.lines.pop_front() else {
                break;
            };
            ring.bytes -= oldest.text.len();
        }
    }

    /// The lines after `after` (all held lines when `None`) at `min_level` or more severe
    /// (all levels when `None`).
    pub fn read(&self, after: Option<u64>, min_level: Option<LanguageLogLevel>) -> LanguageLog {
        let ring = self.ring();
        let newest = ring.next_seq - 1;
        // An `after` past the newest line was read from an earlier runtime of this language:
        // read the ring from its start.
        let restarted = after.is_some_and(|after| after > newest);
        let after = if restarted { 0 } else { after.unwrap_or(0) };
        let oldest_held = ring.lines.front().map_or(ring.next_seq, |line| line.seq);
        LanguageLog {
            lines: ring
                .lines
                .iter()
                .filter(|line| line.seq > after)
                .filter(|line| min_level.is_none_or(|min| line.level <= min))
                .cloned()
                .collect(),
            next: newest,
            dropped: restarted || oldest_held > after + 1,
        }
    }
}

thread_local! {
    static THREAD_RING: RefCell<Option<LanguageLogRing>> = const { RefCell::new(None) };
}

/// Makes `ring` the ring of every line pushed on this thread: called once by a language
/// thread as it starts.
pub(crate) fn set_thread_ring(ring: LanguageLogRing) {
    THREAD_RING.with(|slot| *slot.borrow_mut() = Some(ring));
}

/// Adds a line to this thread's ring, if the thread is a language's.
pub(crate) fn push_on_thread(level: Level, text: &str) {
    THREAD_RING.with(|slot| {
        if let Some(ring) = slot.borrow().as_ref() {
            ring.push(level, text);
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    fn texts(log: &LanguageLog) -> Vec<&str> {
        log.lines.iter().map(|line| line.text.as_str()).collect()
    }

    #[test]
    fn the_ring_drops_the_oldest_lines_and_reports_it() {
        let ring = LanguageLogRing::with_limits(3, 1_000);
        for text in ["a", "b", "c"] {
            ring.push(Level::Info, text);
        }
        let all = ring.read(None, None);
        assert_eq!(texts(&all), ["a", "b", "c"]);
        assert_eq!((all.next, all.dropped), (3, false));

        ring.push(Level::Info, "d");
        let read = ring.read(None, None);
        assert_eq!(texts(&read), ["b", "c", "d"]);
        assert_eq!(read.lines[0].seq, 2);
        assert!(read.dropped, "line 1 left the ring");
        assert!(
            !ring.read(Some(1), None).dropped,
            "a reader that has line 1 missed nothing"
        );
        assert!(ring.read(Some(0), None).dropped);
    }

    #[test]
    fn the_byte_limit_drops_the_oldest_lines_too() {
        let ring = LanguageLogRing::with_limits(100, 10);
        ring.push(Level::Info, "12345");
        ring.push(Level::Info, "67890");
        ring.push(Level::Info, "abc");
        let read = ring.read(None, None);
        assert_eq!(texts(&read), ["67890", "abc"]);
        assert!(read.dropped);

        ring.push(Level::Info, "a line longer than ten bytes");
        assert_eq!(texts(&ring.read(Some(3), None)), ["a line lon"]);
    }

    #[test]
    fn after_pages_and_next_names_the_newest_line() {
        let ring = LanguageLogRing::default();
        assert_eq!(ring.read(None, None), LanguageLog::default());
        ring.push(Level::Info, "one");
        ring.push(Level::Warn, "two");
        let first = ring.read(None, None);
        assert_eq!(first.next, 2);
        ring.push(Level::Error, "three");
        let second = ring.read(Some(first.next), None);
        assert_eq!(texts(&second), ["three"]);
        assert_eq!((second.next, second.dropped), (3, false));
        let empty = ring.read(Some(second.next), None);
        assert!(empty.lines.is_empty());
        assert_eq!((empty.next, empty.dropped), (3, false));
    }

    #[test]
    fn an_after_from_an_earlier_runtime_reads_from_the_start() {
        let ring = LanguageLogRing::default();
        ring.push(Level::Info, "fresh");
        let read = ring.read(Some(500), None);
        assert_eq!(texts(&read), ["fresh"]);
        assert!(read.dropped);
    }

    #[test]
    fn min_level_keeps_that_level_and_the_more_severe_ones() {
        let ring = LanguageLogRing::default();
        ring.push(Level::Trace, "trace");
        ring.push(Level::Debug, "debug");
        ring.push(Level::Info, "info");
        ring.push(Level::Warn, "warn");
        ring.push(Level::Error, "error");
        assert_eq!(
            texts(&ring.read(None, Some(LanguageLogLevel::Warn))),
            ["warn", "error"]
        );
        assert_eq!(
            texts(&ring.read(None, Some(LanguageLogLevel::Debug))),
            ["debug", "info", "warn", "error"]
        );
        let filtered = ring.read(None, Some(LanguageLogLevel::Error));
        assert_eq!(
            filtered.next, 5,
            "next passes the lines the filter left out"
        );
    }

    #[test]
    fn the_wire_form_is_the_contract() {
        let ring = LanguageLogRing::default();
        ring.push(Level::Warn, "w");
        let wire = serde_json::to_value(ring.read(None, None)).unwrap();
        assert_eq!(wire["lines"][0]["level"], "warn");
        assert_eq!(wire["lines"][0]["seq"], 1);
        assert!(wire["lines"][0]["at"].as_u64().unwrap() > 0);
        assert_eq!(
            (wire["next"].clone(), wire["dropped"].clone()),
            (1.into(), false.into())
        );
        let level: LanguageLogLevel = serde_json::from_value("debug".into()).unwrap();
        assert_eq!(level, LanguageLogLevel::Debug);
    }

    #[test]
    fn a_thread_line_goes_to_that_threads_ring_only() {
        let first = LanguageLogRing::default();
        let second = LanguageLogRing::default();
        let threads: Vec<_> = [(first.clone(), "first"), (second.clone(), "second")]
            .into_iter()
            .map(|(ring, name)| {
                std::thread::spawn(move || {
                    set_thread_ring(ring);
                    for _ in 0..100 {
                        push_on_thread(Level::Info, name);
                    }
                })
            })
            .collect();
        for thread in threads {
            thread.join().unwrap();
        }
        push_on_thread(Level::Info, "a thread with no ring");
        for (ring, name) in [(first, "first"), (second, "second")] {
            let read = ring.read(None, None);
            assert_eq!(read.lines.len(), 100);
            assert!(read.lines.iter().all(|line| line.text == name));
        }
    }
}
