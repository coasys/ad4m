//! The executor's own log files (`--log-dir`): a file rotates once it reaches a
//! size, the newest files stay, and the newest lines are read back for
//! `runtime.logTail`.
//! A run whose file fills goes on in a new one — the index is the file's age,
//! not the run's, so the parts of a run and whole runs age out alike:
//!
//! ```text
//! <log_dir>/executor-0.log   the file being written
//! <log_dir>/executor-1.log   the file before it
//! ...
//! <log_dir>/executor-4.log   the oldest file kept
//! ```
//!
//! These names and `executor-new.log` (the next file while a rotation runs)
//! belong to the executor: a file under one of them is replaced or removed,
//! whoever wrote it. Files with other names in the folder are left alone.

use std::fs::File;
use std::io::{self, Read, Seek, SeekFrom, Write};
use std::path::{Path, PathBuf};
use std::sync::OnceLock;

/// The files that stay: the one being written and the four before it.
pub const KEPT_FILES: usize = 5;
/// The size at which a file rotates: the next line that does not fit opens a
/// new file, so the folder holds about [`KEPT_FILES`] × this. It is a target,
/// not a cap: while a rotation fails the file grows past it, and a single line
/// longer than this goes whole into one file.
pub const MAX_FILE_BYTES: u64 = 50 * 1024 * 1024;
/// The most lines `runtime.logTail` returns.
pub const MAX_TAIL_LINES: usize = 2000;
/// How far back from the end a tail reads over all the files it spans: enough
/// for [`MAX_TAIL_LINES`] long lines.
const MAX_TAIL_BYTES: u64 = 4 * 1024 * 1024;

/// The next file while a rotation runs; `executor-0.log` once it is done.
const NEW_FILE: &str = "executor-new.log";

/// Held while files move one index up, and while [`tail`] opens its files: a
/// rotation between two of its opens would move the file it just read to the
/// next index, and its lines would come back twice.
static MOVING: std::sync::Mutex<()> = std::sync::Mutex::new(());

fn moving() -> std::sync::MutexGuard<'static, ()> {
    MOVING.lock().unwrap_or_else(|e| e.into_inner())
}

/// The file `index` files ago (0: the one being written).
pub fn log_file(dir: &Path, index: usize) -> PathBuf {
    dir.join(format!("executor-{index}.log"))
}

/// Moves each kept file one index up and drops the oldest, so `executor-0.log`
/// is free for a new file — at a run's start and each time the file fills.
pub fn rotate(dir: &Path, keep: usize) -> io::Result<()> {
    let _moving = moving();
    shift(dir, keep)
}

/// [`rotate`], with [`MOVING`] held by the caller.
fn shift(dir: &Path, keep: usize) -> io::Result<()> {
    if keep == 0 {
        return Ok(());
    }
    let oldest = log_file(dir, keep - 1);
    if oldest.exists() {
        std::fs::remove_file(&oldest)?;
    }
    for index in (0..keep - 1).rev() {
        let from = log_file(dir, index);
        if from.exists() {
            std::fs::rename(&from, log_file(dir, index + 1))?;
        }
    }
    Ok(())
}

/// What a `LogFile` opens for every file. The log names users, DIDs and
/// profiles: what this makes, only its owner reads.
fn options() -> std::fs::OpenOptions {
    let mut options = std::fs::OpenOptions::new();
    options.create(true).append(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    options
}

/// The executor's log: appends to `executor-0.log` until [`MAX_FILE_BYTES`],
/// then rotates the kept files one index up and goes on in a new one. A line is
/// never split between files; a line longer than the limit alone fills its file
/// past the limit.
pub struct LogFile {
    file: File,
    dir: PathBuf,
    keep: usize,
    written: u64,
    max_bytes: u64,
    /// The size at which the file rotates: `max_bytes`, or more after a rotation failed.
    rotate_at: u64,
}

impl LogFile {
    /// Makes `dir` if missing, rotates the files of before, and opens the new
    /// file.
    pub fn open(dir: &Path) -> io::Result<LogFile> {
        Self::open_with(dir, KEPT_FILES, MAX_FILE_BYTES)
    }

    fn open_with(dir: &Path, keep: usize, max_bytes: u64) -> io::Result<LogFile> {
        let mut folder = std::fs::DirBuilder::new();
        folder.recursive(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::DirBuilderExt;
            folder.mode(0o700);
        }
        folder.create(dir)?;
        rotate(dir, keep)?;
        let file = options().open(log_file(dir, 0))?;
        Ok(LogFile {
            file,
            dir: dir.to_path_buf(),
            keep,
            written: 0,
            max_bytes,
            rotate_at: max_bytes,
        })
    }

    /// Ends the current file and goes on in a new `executor-0.log`. The new file is
    /// opened first, under a name of its own: when that fails (no free file handle, a
    /// full disk), nothing has moved and the file being written keeps its place. That
    /// file is renamed while held, which both unix and Windows allow on a file this
    /// process opened.
    fn rotate(&mut self) -> io::Result<()> {
        let new = self.dir.join(NEW_FILE);
        let file = options().open(&new)?;
        let moving = moving();
        let moved = shift(&self.dir, self.keep).and_then(|()| {
            let first = log_file(&self.dir, 0);
            std::fs::rename(&new, &first).inspect_err(|_| {
                // Give the file being written its place back.
                let _ = std::fs::rename(log_file(&self.dir, 1), &first);
            })
        });
        drop(moving);
        if let Err(e) = moved {
            let _ = std::fs::remove_file(&new);
            return Err(e);
        }
        self.file = file;
        self.written = 0;
        self.rotate_at = self.max_bytes;
        Ok(())
    }
}

/// One `write` is one record: the logger formats a line and writes it with one call
/// (env_logger's `Target::Pipe`). That is what keeps a line whole in one file.
impl Write for LogFile {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        let size = self.written + buf.len() as u64;
        // A line that does not fit the rest of the file goes whole to a new one.
        if self.written > 0 && size > self.rotate_at && self.rotate().is_err() {
            // A failed rotation is not the end of the log: the line goes to the file as
            // it is, which grows past the limit rather than lose the line. The next try
            // comes a tenth of the limit later, not on every line: a try can drop the
            // oldest file before it fails.
            self.rotate_at = size + self.max_bytes / 10;
        }
        self.file.write_all(buf)?;
        self.written += buf.len() as u64;
        Ok(buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        self.file.flush()
    }
}

/// The folder this run logs to, set once its file is open.
static LOG_DIR: OnceLock<PathBuf> = OnceLock::new();

/// Records that this run logs to `dir`, for [`tail`].
pub(crate) fn set_log_dir(dir: &Path) {
    let _ = LOG_DIR.set(dir.to_path_buf());
}

/// The folder this run logs to; `None` when it logs to stdout.
pub fn log_dir() -> Option<&'static Path> {
    LOG_DIR.get().map(PathBuf::as_path)
}

/// The newest `lines` lines (at most [`MAX_TAIL_LINES`]) of the kept files in
/// `dir`, oldest first. Reads at most the last [`MAX_TAIL_BYTES`] over them
/// all: when the newest file is smaller, the window reaches into the files
/// before it.
pub fn tail(dir: &Path, lines: usize) -> io::Result<Vec<String>> {
    let lines = lines.min(MAX_TAIL_LINES);
    if lines == 0 {
        return Ok(Vec::new());
    }
    // All files are opened while none moves; an open file reads the same lines
    // after a rotation renames it, so the reads need no lock.
    let files = {
        let _moving = moving();
        let mut files = Vec::new();
        for index in 0..KEPT_FILES {
            // A missing file is skipped: fewer files than kept.
            match File::open(log_file(dir, index)) {
                Ok(file) => files.push(file),
                Err(e) if e.kind() == io::ErrorKind::NotFound => {}
                Err(e) => return Err(e),
            }
        }
        files
    };
    // Newest file first: the budget fills towards the older ones.
    let mut remaining = MAX_TAIL_BYTES;
    let mut chunks: Vec<Vec<u8>> = Vec::new();
    for mut file in files {
        if remaining == 0 {
            break;
        }
        let size = file.metadata()?.len();
        let start = size.saturating_sub(remaining);
        // From the byte before the window, so a first line that starts at the
        // window is whole.
        file.seek(SeekFrom::Start(start.saturating_sub(1)))?;
        let mut bytes = Vec::new();
        file.read_to_end(&mut bytes)?;
        remaining = remaining.saturating_sub(bytes.len() as u64);
        // A read that starts inside the file may start inside a line: drop up
        // to its end. Every file after the oldest one read starts at a line's
        // start: a line is never split between files.
        if start > 0 {
            bytes = match bytes.iter().position(|b| *b == b'\n') {
                Some(end) => bytes[end + 1..].to_vec(),
                None => Vec::new(),
            };
        }
        chunks.push(bytes);
    }
    // Each file is split on its own: a file that a crash left without a final
    // line break keeps its last line apart from the next file's first.
    let all: Vec<String> = chunks
        .iter()
        .rev()
        .flat_map(|bytes| {
            String::from_utf8_lossy(bytes)
                .lines()
                .map(str::to_string)
                .collect::<Vec<_>>()
        })
        .collect();
    let from = all.len().saturating_sub(lines);
    Ok(all[from..].to_vec())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn read(dir: &Path, index: usize) -> String {
        std::fs::read_to_string(log_file(dir, index)).unwrap_or_default()
    }

    #[test]
    fn each_run_gets_a_new_file_and_the_five_newest_files_stay() {
        let dir = tempfile::tempdir().unwrap();
        for run in 0..7 {
            let mut file = LogFile::open(dir.path()).unwrap();
            writeln!(file, "run {run}").unwrap();
        }
        assert_eq!(read(dir.path(), 0), "run 6\n");
        assert_eq!(read(dir.path(), 4), "run 2\n");
        assert!(!log_file(dir.path(), 5).exists());
    }

    /// A file at its size limit does not end the run's log: the lines past it
    /// go to a new file, and the tail still returns the newest.
    #[test]
    fn a_file_at_its_limit_rotates_and_the_run_goes_on() {
        let dir = tempfile::tempdir().unwrap();
        let mut file = LogFile::open_with(dir.path(), KEPT_FILES, 16).unwrap();
        file.write_all(b"0123456789\n").unwrap();
        file.write_all(b"the newest line\n").unwrap();
        assert_eq!(read(dir.path(), 0), "the newest line\n");
        assert_eq!(read(dir.path(), 1), "0123456789\n");
        assert_eq!(
            tail(dir.path(), 2).unwrap(),
            vec!["0123456789", "the newest line"]
        );
    }

    /// The folder stays at `keep` files: the oldest are dropped, parts of this
    /// very run too.
    #[test]
    fn the_folder_keeps_only_the_newest_files() {
        let dir = tempfile::tempdir().unwrap();
        let mut file = LogFile::open_with(dir.path(), 2, 8).unwrap();
        for n in 0..6 {
            writeln!(file, "part {n}").unwrap();
        }
        // Six lines of seven bytes under an 8-byte limit: one file each; parts
        // 0 to 3 are gone.
        assert_eq!(read(dir.path(), 0), "part 5\n");
        assert_eq!(read(dir.path(), 1), "part 4\n");
        assert!(!log_file(dir.path(), 2).exists());
        assert_eq!(tail(dir.path(), 6).unwrap(), vec!["part 4", "part 5"]);
    }

    /// The tail joins the files: the newest lines come back in order when the
    /// window spans a boundary.
    #[test]
    fn the_tail_reads_across_a_file_boundary() {
        let dir = tempfile::tempdir().unwrap();
        let mut file = LogFile::open_with(dir.path(), KEPT_FILES, 30).unwrap();
        for n in 0..9 {
            writeln!(file, "line {n}").unwrap();
        }
        // Nine lines of seven bytes, 30 a file: lines 0-3, 4-7, then 8 alone.
        assert_eq!(read(dir.path(), 2), "line 0\nline 1\nline 2\nline 3\n");
        assert_eq!(read(dir.path(), 1), "line 4\nline 5\nline 6\nline 7\n");
        assert_eq!(read(dir.path(), 0), "line 8\n");
        assert_eq!(
            tail(dir.path(), 5).unwrap(),
            vec!["line 4", "line 5", "line 6", "line 7", "line 8"]
        );
    }

    /// A run that stopped in the middle of a write leaves a file without a final
    /// line break: its last line stays apart from the next run's first.
    #[test]
    fn a_file_without_a_final_line_break_keeps_its_last_line_apart() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(log_file(dir.path(), 0), "old record").unwrap();
        let mut file = LogFile::open(dir.path()).unwrap();
        writeln!(file, "new record").unwrap();
        assert_eq!(
            tail(dir.path(), 5).unwrap(),
            vec!["old record", "new record"]
        );
    }

    /// A line that does not fit the rest of the file is whole in the next one —
    /// also when it is longer than a whole file.
    #[test]
    fn a_line_longer_than_the_space_left_goes_whole_to_the_next_file() {
        let dir = tempfile::tempdir().unwrap();
        let mut file = LogFile::open_with(dir.path(), KEPT_FILES, 16).unwrap();
        file.write_all(b"0123456789\n").unwrap();
        file.write_all(b"a line longer than the space left\n")
            .unwrap();
        assert_eq!(read(dir.path(), 1), "0123456789\n");
        assert_eq!(read(dir.path(), 0), "a line longer than the space left\n");
        file.write_all(b"end\n").unwrap();
        assert_eq!(read(dir.path(), 0), "end\n");
        assert_eq!(
            tail(dir.path(), 3).unwrap(),
            vec!["0123456789", "a line longer than the space left", "end"]
        );
    }

    /// Files a run of the old naming left (`executor-<n>.log`, one per run) are
    /// read and rotated out like parts.
    #[test]
    fn files_of_the_old_naming_are_read_and_rotated_out() {
        let dir = tempfile::tempdir().unwrap();
        // executor-0.log held the newest run's file, executor-4.log the oldest.
        for index in 0..KEPT_FILES {
            std::fs::write(
                log_file(dir.path(), index),
                format!("old run {}\n", KEPT_FILES - 1 - index),
            )
            .unwrap();
        }
        let mut file = LogFile::open_with(dir.path(), KEPT_FILES, 16).unwrap();
        file.write_all(b"this run\n").unwrap();
        file.write_all(b"this run too\n").unwrap();
        assert_eq!(read(dir.path(), 0), "this run too\n");
        assert_eq!(read(dir.path(), 1), "this run\n");
        assert_eq!(read(dir.path(), 2), "old run 4\n");
        assert_eq!(read(dir.path(), 4), "old run 2\n");
        assert!(!log_file(dir.path(), 5).exists());
        assert_eq!(
            tail(dir.path(), 4).unwrap(),
            vec!["old run 3", "old run 4", "this run", "this run too"]
        );
    }

    /// A file under a name the executor does not use is never rotated or removed.
    #[test]
    fn files_under_other_names_stay() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("notes.txt"), "mine\n").unwrap();
        std::fs::write(log_file(dir.path(), 9), "stray\n").unwrap();
        let mut file = LogFile::open_with(dir.path(), 2, 8).unwrap();
        for n in 0..4 {
            writeln!(file, "part {n}").unwrap();
        }
        assert_eq!(read(dir.path(), 0), "part 3\n");
        assert_eq!(
            std::fs::read_to_string(dir.path().join("notes.txt")).unwrap(),
            "mine\n"
        );
        assert_eq!(read(dir.path(), 9), "stray\n");
    }

    /// A rotation that fails drops no line: the file grows past the limit until
    /// a rotation works.
    #[test]
    fn a_failed_rotation_drops_no_line() {
        let dir = tempfile::tempdir().unwrap();
        let mut file = LogFile::open_with(dir.path(), 2, 8).unwrap();
        file.write_all(b"part 0\n").unwrap();
        // A directory at the next file's name fails both its removal and the
        // rename onto it.
        std::fs::create_dir(log_file(dir.path(), 1)).unwrap();
        file.write_all(b"part 1\n").unwrap();
        assert_eq!(read(dir.path(), 0), "part 0\npart 1\n");
        // Once it can, the next write rotates and nothing is lost.
        std::fs::remove_dir(log_file(dir.path(), 1)).unwrap();
        file.write_all(b"part 2\n").unwrap();
        assert_eq!(read(dir.path(), 0), "part 2\n");
        assert_eq!(read(dir.path(), 1), "part 0\npart 1\n");
        assert_eq!(
            tail(dir.path(), 3).unwrap(),
            vec!["part 0", "part 1", "part 2"]
        );
    }

    /// When the new file cannot be opened, nothing moves: not the file being written, not
    /// the files before it, however many lines come. (A directory at the new file's name
    /// stands for any failed open.)
    #[test]
    fn a_new_file_that_does_not_open_moves_nothing() {
        let dir = tempfile::tempdir().unwrap();
        let mut file = LogFile::open_with(dir.path(), 3, 8).unwrap();
        for n in 0..3 {
            file.write_all(format!("part {n}\n").as_bytes()).unwrap();
        }
        std::fs::create_dir(dir.path().join(NEW_FILE)).unwrap();
        for n in 3..8 {
            file.write_all(format!("part {n}\n").as_bytes()).unwrap();
        }
        assert_eq!(read(dir.path(), 2), "part 0\n");
        assert_eq!(read(dir.path(), 1), "part 1\n");
        assert_eq!(
            read(dir.path(), 0),
            "part 2\npart 3\npart 4\npart 5\npart 6\npart 7\n"
        );
        std::fs::remove_dir(dir.path().join(NEW_FILE)).unwrap();
        file.write_all(b"part 8\n").unwrap();
        assert_eq!(read(dir.path(), 0), "part 8\n");
        assert!(!dir.path().join(NEW_FILE).exists());
    }

    /// After a failed rotation the next try waits for a tenth of the limit.
    #[test]
    fn a_failed_rotation_is_not_tried_again_on_every_line() {
        let dir = tempfile::tempdir().unwrap();
        let mut file = LogFile::open_with(dir.path(), 2, 100).unwrap();
        file.write_all(&[b'x'; 100]).unwrap();
        std::fs::create_dir(dir.path().join(NEW_FILE)).unwrap();
        file.write_all(b"1234\n").unwrap();
        std::fs::remove_dir(dir.path().join(NEW_FILE)).unwrap();
        // 105 bytes, next try past 115: two lines of five fit, the third rotates.
        file.write_all(b"1234\n").unwrap();
        file.write_all(b"1234\n").unwrap();
        assert!(!log_file(dir.path(), 1).exists());
        file.write_all(b"last\n").unwrap();
        assert_eq!(read(dir.path(), 0), "last\n");
        assert_eq!(read(dir.path(), 1).len(), 115);
    }

    #[test]
    fn the_tail_is_the_newest_lines_oldest_first_and_at_most_2000() {
        let dir = tempfile::tempdir().unwrap();
        let mut file = LogFile::open(dir.path()).unwrap();
        for n in 0..2500 {
            writeln!(file, "line {n}").unwrap();
        }
        assert_eq!(
            tail(dir.path(), 3).unwrap(),
            vec!["line 2497", "line 2498", "line 2499"]
        );
        let most = tail(dir.path(), 5000).unwrap();
        assert_eq!(most.len(), MAX_TAIL_LINES);
        assert_eq!(most[0], "line 500");
        assert!(tail(dir.path(), 0).unwrap().is_empty());
    }

    /// A read window that starts right after a line's end keeps that whole
    /// first line.
    #[test]
    fn the_tail_keeps_a_whole_first_line() {
        let dir = tempfile::tempdir().unwrap();
        let mut file = LogFile::open_with(dir.path(), KEPT_FILES, u64::MAX).unwrap();
        file.write_all(b"before the window\n").unwrap();
        // 1024 lines of 4096 bytes: exactly the window, so it starts after a
        // newline.
        let line = "x".repeat(4095) + "\n";
        for _ in 0..(MAX_TAIL_BYTES as usize / line.len()) {
            file.write_all(line.as_bytes()).unwrap();
        }
        let tail = tail(dir.path(), MAX_TAIL_LINES).unwrap();
        assert_eq!(tail.len(), 1024);
        assert!(tail.iter().all(|l| l.len() == 4095));
    }

    /// Only this user reads the log: it names users, DIDs and profiles.
    #[cfg(unix)]
    #[test]
    fn the_log_folder_and_file_are_the_owners_only() {
        use std::os::unix::fs::PermissionsExt;
        let parent = tempfile::tempdir().unwrap();
        let dir = parent.path().join("logs");
        LogFile::open(&dir).unwrap();
        let mode = |p: &Path| std::fs::metadata(p).unwrap().permissions().mode() & 0o777;
        assert_eq!(mode(&dir), 0o700);
        assert_eq!(mode(&log_file(&dir, 0)), 0o600);
    }

    #[test]
    fn the_logger_makes_a_missing_log_folder() {
        let parent = tempfile::tempdir().unwrap();
        let dir = parent.path().join("adam").join("logs");
        LogFile::open(&dir).unwrap();
        assert!(log_file(&dir, 0).exists());
    }
}
