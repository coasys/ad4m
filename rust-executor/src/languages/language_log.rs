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
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, LazyLock, Mutex};
use ts_rs::TS;

/// The most lines a ring holds.
pub(crate) const MAX_LINES: usize = 2_000;
/// The most text bytes a ring holds.
pub(crate) const MAX_BYTES: usize = 512 * 1024;

/// The last `seq` given to a line or a ring of this process. A new ring takes one as its
/// base and numbers its lines after it, so a restarted runtime's lines come after every line
/// of the runtime before it, and a reader's `after` from that runtime is below the new base.
/// It starts at the process's start time in microseconds, so every `seq` of a later process
/// is above every `seq` of an earlier one (a process gives far fewer than one `seq` per
/// microsecond), and stays below 2^53, so a JavaScript number holds it exactly.
static LAST_SEQ: LazyLock<AtomicU64> = LazyLock::new(|| {
    let micros = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |since| since.as_micros() as u64);
    AtomicU64::new(micros)
});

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
    /// The `seq` this ring took when it started, given to no line: its lines come after it.
    base: u64,
    /// The `seq` of the newest line pushed; `base` before the first.
    newest: u64,
    /// The `seq` of the newest line dropped; `base` before the first.
    dropped: u64,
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
        // A `seq` of its own, given to no line: every `after` read from an earlier ring is
        // below it, so that reader is told it may have missed lines.
        let base = LAST_SEQ.fetch_add(1, Ordering::Relaxed) + 1;
        Self(Arc::new(Mutex::new(Ring {
            lines: VecDeque::new(),
            bytes: 0,
            base,
            newest: base,
            dropped: base,
            max_lines,
            max_bytes,
        })))
    }

    fn ring(&self) -> std::sync::MutexGuard<'_, Ring> {
        self.0.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Adds a line, dropping the oldest ones past the limits. A line longer than the byte
    /// limit is cut to it, on a character boundary, before it is copied.
    pub fn push(&self, level: impl Into<LanguageLogLevel>, text: &str) {
        let mut ring = self.ring();
        let mut cut = text.len().min(ring.max_bytes);
        while !text.is_char_boundary(cut) {
            cut -= 1;
        }
        let text = text[..cut].to_string();
        // Under the ring's lock: the ring's own lines get rising `seq`s.
        let seq = LAST_SEQ.fetch_add(1, Ordering::Relaxed) + 1;
        ring.newest = seq;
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
            ring.dropped = oldest.seq;
        }
    }

    /// The lines after `after` (all held lines when `None`) at `min_level` or more severe
    /// (all levels when `None`).
    pub fn read(&self, after: Option<u64>, min_level: Option<LanguageLogLevel>) -> LanguageLog {
        let ring = self.ring();
        let (after, restarted) = match after {
            // Past the newest line: a cursor this process never gave (the clock went back
            // between two processes). Read the ring from its start.
            Some(after) if after > ring.newest => (ring.base, true),
            Some(after) => (after, false),
            None => (ring.base, false),
        };
        LanguageLog {
            lines: ring
                .lines
                .iter()
                .filter(|line| line.seq > after)
                .filter(|line| min_level.is_none_or(|min| line.level <= min))
                .cloned()
                .collect(),
            next: ring.newest,
            // Before `dropped`: a line after `after` left the ring, or `after` was read from
            // an earlier runtime of this language.
            dropped: restarted || after < ring.dropped,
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

    fn seqs(log: &LanguageLog) -> Vec<u64> {
        log.lines.iter().map(|line| line.seq).collect()
    }

    #[test]
    fn the_ring_drops_the_oldest_lines_and_reports_it() {
        let ring = LanguageLogRing::with_limits(3, 1_000);
        for text in ["a", "b", "c"] {
            ring.push(Level::Info, text);
        }
        let all = ring.read(None, None);
        assert_eq!(texts(&all), ["a", "b", "c"]);
        let [a, b, c] = seqs(&all)[..] else {
            panic!("three lines")
        };
        assert!(a < b && b < c);
        assert_eq!((all.next, all.dropped), (c, false));

        ring.push(Level::Info, "d");
        let read = ring.read(None, None);
        assert_eq!(texts(&read), ["b", "c", "d"]);
        assert_eq!(read.lines[0].seq, b);
        assert!(read.dropped, "line a left the ring");
        assert!(
            !ring.read(Some(a), None).dropped,
            "a reader that has line a missed nothing"
        );
        assert!(ring.read(Some(a - 1), None).dropped);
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
        assert_eq!(texts(&ring.read(Some(read.next), None)), ["a line lon"]);
    }

    /// A line past the byte limit keeps only the bytes of its cut, not the allocation of the
    /// whole line; a cut inside a character moves back to its start.
    #[test]
    fn a_long_line_keeps_only_its_cut() {
        let ring = LanguageLogRing::with_limits(100, 10);
        ring.push(Level::Info, &"x".repeat(1_000_000));
        {
            let held = ring.ring();
            assert_eq!(held.lines[0].text.len(), 10);
            assert!(
                held.lines[0].text.capacity() <= 10,
                "the ring holds {} bytes for a 10-byte line",
                held.lines[0].text.capacity()
            );
        }
        ring.push(Level::Info, "123456789é");
        assert_eq!(texts(&ring.read(None, None)), ["123456789"]);
    }

    #[test]
    fn after_pages_and_next_names_the_newest_line() {
        let ring = LanguageLogRing::default();
        let start = ring.read(None, None);
        assert_eq!((start.lines.len(), start.dropped), (0, false));
        ring.push(Level::Info, "one");
        ring.push(Level::Warn, "two");
        let first = ring.read(None, None);
        assert_eq!(first.next, first.lines[1].seq);
        ring.push(Level::Error, "three");
        let second = ring.read(Some(first.next), None);
        assert_eq!(texts(&second), ["three"]);
        assert_eq!((second.next, second.dropped), (second.lines[0].seq, false));
        let empty = ring.read(Some(second.next), None);
        assert!(empty.lines.is_empty());
        assert_eq!((empty.next, empty.dropped), (second.next, false));
    }

    #[test]
    fn an_after_from_an_earlier_process_reads_from_the_start() {
        let ring = LanguageLogRing::default();
        ring.push(Level::Info, "fresh");
        // An earlier process started earlier, so its cursors are below this ring's base;
        // one it never gave (above the newest line) reads the same way.
        for after in [6, u64::MAX] {
            let read = ring.read(Some(after), None);
            assert_eq!(texts(&read), ["fresh"]);
            assert!(read.dropped);
        }
    }

    /// A restarted runtime's ring numbers its lines after the runtime before it: a reader
    /// whose `after` came from the earlier ring reads every line of the new one, and is told
    /// it may have missed lines, even when it had read every line of the earlier ring.
    #[test]
    fn an_after_from_an_earlier_runtime_reads_the_new_ring_whole() {
        let earlier = LanguageLogRing::default();
        for i in 0..5 {
            earlier.push(Level::Info, &format!("earlier {i}"));
        }
        let after = earlier.read(None, None).next;

        let restarted = LanguageLogRing::default();
        for i in 0..10 {
            restarted.push(Level::Info, &format!("restarted {i}"));
        }
        let read = restarted.read(Some(after), None);
        assert_eq!(read.lines.len(), 10, "{:?}", texts(&read));
        assert!(read.lines.iter().all(|line| line.seq > after));
        assert!(read.dropped, "the reader may have missed lines");
        assert!(
            !restarted.read(None, None).dropped,
            "a new reader missed nothing"
        );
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
        ring.push(Level::Trace, "after");
        let trace = ring.read(Some(filtered.next), None);
        assert_eq!(
            texts(&trace),
            ["after"],
            "next passes the lines the filter left out"
        );
    }

    #[test]
    fn the_wire_form_is_the_contract() {
        let ring = LanguageLogRing::default();
        ring.push(Level::Warn, "w");
        let log = ring.read(None, None);
        let wire = serde_json::to_value(&log).unwrap();
        assert_eq!(wire["lines"][0]["level"], "warn");
        assert_eq!(wire["lines"][0]["seq"], log.lines[0].seq);
        assert!(wire["lines"][0]["at"].as_u64().unwrap() > 0);
        assert_eq!(
            (wire["next"].clone(), wire["dropped"].clone()),
            (log.lines[0].seq.into(), false.into())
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
