//! The chunked carriage of a person's export file and of an import (AR-06 4.10, 6.x limits).
//!
//! The file is gzip JSON ([`super::export::ExportFile`]). An export waits here, in memory, for
//! the client to read its chunks: it never rests on the host's disk. An import collects its
//! chunks here until the client commits. Both belong to one person (a managed agent's DID, or
//! the main agent) and expire 15 minutes after their last chunk.
//!
//! Limits: one export and one import at a time per person, 4 exports per hour per person,
//! chunks of 1 MiB, an import file over [`MAX_IMPORT_BYTES`] refused at `begin`, an export of
//! more than [`MAX_EXPORT_BYTES`] of records refused (`too-large`) while it is read, and at
//! most [`MAX_HOST_EXPORT_BYTES`] of export memory and [`MAX_HOST_IMPORT_BYTES`] of imports open
//! on the host. An export is admitted ([`reserve_export`]) before its file is read and holds
//! [`EXPORT_WORKING_BYTES`] of the host's budget while it is read and encoded: the records and
//! the gzip output are alive together, and [`encode`] streams, so no third buffer exists.
//! [`prepare`] swaps that hold for the stored export ([`Gzip::held`]) under one lock.
//! `tests/export_memory.rs` measures the working set of the real build and encode path.

use std::collections::{BTreeSet, HashMap};
use std::io::{Read, Write};
use std::sync::Mutex;

use base64::engine::general_purpose::STANDARD;
use base64::Engine;
use sha2::{Digest, Sha256};

use super::export::{check_file, ExportFile, ImportRefusal};

/// The size of every chunk but the last.
pub const CHUNK_BYTES: usize = 1 << 20;
/// An export or import that sees no chunk for this long is dropped.
pub const EXPIRY_SECS: u64 = 15 * 60;
/// The largest import file (AR-06 4.10.2: 1 GiB, a provisional figure). No per-tenant limit.
pub const MAX_IMPORT_BYTES: u64 = 1 << 30;
/// The most import bytes the host holds open at once, all people together (the declared sizes
/// count: a chunk buffer grows toward its declared size; a taken import counts until its commit
/// has applied it).
pub const MAX_HOST_IMPORT_BYTES: u64 = 4 * MAX_IMPORT_BYTES;
/// The most an export's records may cost while it is read ([`super::export::ExportBuild`]
/// charges each record its JSON size and more), and so the most JSON its file holds: the
/// largest file an import accepts, so a file the host exports is a file the host imports.
pub const MAX_EXPORT_BYTES: u64 = MAX_IMPORT_BYTES;
/// The memory an export holds while it is read and encoded. At the peak the records (charged,
/// at most [`MAX_EXPORT_BYTES`]) and the gzip output (at most [`MAX_EXPORT_BYTES`], plus the
/// unfilled rest of its last piece) are alive together. The second chunk covers the gzip
/// encoder's own state and the one link being read. [`encode`] streams, so no whole JSON buffer
/// adds to that.
pub const EXPORT_WORKING_BYTES: u64 = 2 * MAX_EXPORT_BYTES + 2 * CHUNK_BYTES as u64;
/// The most export memory the host holds at once, all people together: the working sets of the
/// exports being read and the memory of the exports kept ([`Gzip::held`]). It is two working sets, so at
/// least two exports of the largest size run at once.
pub const MAX_HOST_EXPORT_BYTES: u64 = 2 * EXPORT_WORKING_BYTES;
/// Exports one person may prepare per hour.
pub const EXPORTS_PER_HOUR: usize = 4;
const HOUR_SECS: u64 = 3600;

/// Why a transfer call is refused.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TransferError {
    /// No such transfer for this person (it may have expired).
    NotFound,
    /// An export or import of this person is open already.
    Busy,
    RateLimited {
        retry_after_secs: u64,
    },
    /// The caller named a perspective it does not own.
    NotYours(String),
    /// The file's declared or real size is over the limit.
    TooLarge {
        bytes: u64,
        max: u64,
    },
    Invalid(String),
}

impl std::fmt::Display for TransferError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            TransferError::NotFound => write!(f, "not-found: no such export or import"),
            TransferError::Busy => write!(
                f,
                "busy: an export or import is open already, or the host holds its limit of exports or imports"
            ),
            TransferError::RateLimited { retry_after_secs } => {
                write!(f, "rate-limited: retry in {retry_after_secs} s")
            }
            TransferError::NotYours(uuid) => {
                write!(f, "not-found: no perspective {uuid} of yours")
            }
            TransferError::TooLarge { bytes, max } => {
                write!(f, "too-large: {bytes} bytes is over the limit of {max}")
            }
            TransferError::Invalid(why) => write!(f, "invalid: {why}"),
        }
    }
}

impl From<ImportRefusal> for TransferError {
    fn from(refusal: ImportRefusal) -> Self {
        match refusal {
            ImportRefusal::TooLarge { bytes, max } => TransferError::TooLarge { bytes, max },
            other => TransferError::Invalid(other.to_string()),
        }
    }
}

/// What `prepare` answers: the file's size and hash, and how to read it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Prepared {
    pub export_id: String,
    pub size: u64,
    pub sha256: String,
    pub chunks: u32,
    pub expires_at: u64,
}

struct Export {
    person: String,
    gzip: Gzip,
    /// The perspectives the file holds: only a caller that may read all of them reads it.
    perspectives: Vec<String>,
    expires_at: u64,
}

struct Import {
    person: String,
    size: u64,
    sha256: String,
    bytes: Vec<u8>,
    chunks: u32,
    expires_at: u64,
}

#[derive(Default)]
struct Transfers {
    exports: HashMap<String, Export>,
    imports: HashMap<String, Import>,
    /// When each person prepared its exports, for the hourly limit.
    prepared: HashMap<String, Vec<u64>>,
    /// The declared sizes of imports taken for a commit that has not ended: they still count
    /// toward `MAX_HOST_IMPORT_BYTES` while the commit decodes and applies them.
    applying: u64,
    /// The people whose export is being read and encoded, with the bytes each holds of the
    /// host's export budget meanwhile (`EXPORT_WORKING_BYTES`): a read is admitted before it
    /// starts, so concurrent reads never pass `MAX_HOST_EXPORT_BYTES` together.
    reading: HashMap<String, u64>,
}

impl Transfers {
    fn purge(&mut self, now: u64) {
        self.exports.retain(|_, e| e.expires_at > now);
        self.imports.retain(|_, i| i.expires_at > now);
    }

    fn may_prepare(&mut self, person: &str, now: u64) -> Result<(), TransferError> {
        self.purge(now);
        if self.reading.contains_key(person) || self.exports.values().any(|e| e.person == person) {
            return Err(TransferError::Busy);
        }
        let recent = self.recent(person, now);
        if recent.len() >= EXPORTS_PER_HOUR {
            let oldest = recent.iter().min().copied().unwrap_or(now);
            return Err(TransferError::RateLimited {
                retry_after_secs: (oldest + HOUR_SECS).saturating_sub(now).max(1),
            });
        }
        Ok(())
    }

    /// Admits `person`'s export read: [`Self::may_prepare`], and `reserve` bytes of the host's
    /// `host_max` held until [`Self::release`], next to the open exports and the other reads.
    fn reserve_within(
        &mut self,
        person: &str,
        now: u64,
        reserve: u64,
        host_max: u64,
    ) -> Result<(), TransferError> {
        self.may_prepare(person, now)?;
        if self.held().saturating_add(reserve) > host_max {
            return Err(TransferError::Busy);
        }
        self.reading.insert(person.to_string(), reserve);
        Ok(())
    }

    fn release(&mut self, person: &str) {
        self.reading.remove(person);
    }

    /// The export bytes the host holds: the open exports and the reads' reservations.
    fn held(&self) -> u64 {
        let open: u64 = self.exports.values().map(|e| e.gzip.held()).sum();
        open.saturating_add(self.reading.values().sum::<u64>())
    }

    /// Ends `person`'s read and keeps `gzip` as its export, in one step: the lock is not
    /// released between the two, so no other caller can take the slot in between. The read's
    /// hold ends whether the export is kept or refused.
    fn hand_over_within(
        &mut self,
        person: &str,
        gzip: Gzip,
        perspectives: Vec<String>,
        now: u64,
        host_max: u64,
    ) -> Result<Prepared, TransferError> {
        self.release(person);
        self.prepare_within(person, gzip, perspectives, now, host_max)
    }

    /// Keeps `gzip` as `person`'s export, with the host's open exports held to `host_max` bytes
    /// of memory ([`Gzip::held`]).
    fn prepare_within(
        &mut self,
        person: &str,
        gzip: Gzip,
        perspectives: Vec<String>,
        now: u64,
        host_max: u64,
    ) -> Result<Prepared, TransferError> {
        self.may_prepare(person, now)?;
        if self.held().saturating_add(gzip.held()) > host_max {
            return Err(TransferError::Busy);
        }
        let mut sha = Sha256::new();
        for piece in &gzip.0 {
            sha.update(piece);
        }
        let prepared = Prepared {
            export_id: new_id(),
            size: gzip.0.iter().map(|piece| piece.len() as u64).sum(),
            sha256: hex::encode(sha.finalize()),
            chunks: gzip.0.len() as u32,
            expires_at: now + EXPIRY_SECS,
        };
        self.prepared
            .entry(person.to_string())
            .or_default()
            .push(now);
        self.exports.insert(
            prepared.export_id.clone(),
            Export {
                person: person.to_string(),
                gzip,
                perspectives,
                expires_at: prepared.expires_at,
            },
        );
        Ok(prepared)
    }

    fn chunk(
        &mut self,
        person: &str,
        export_id: &str,
        index: u32,
        readable: Option<&BTreeSet<String>>,
        now: u64,
    ) -> Result<String, TransferError> {
        self.purge(now);
        let export = self
            .exports
            .get_mut(export_id)
            .filter(|e| e.person == person)
            .filter(|e| {
                readable.is_none_or(|scope| e.perspectives.iter().all(|p| scope.contains(p)))
            })
            .ok_or(TransferError::NotFound)?;
        let piece = export
            .gzip
            .0
            .get(index as usize)
            .ok_or_else(|| TransferError::Invalid(format!("no chunk {index}")))?;
        let data = STANDARD.encode(piece);
        export.expires_at = now + EXPIRY_SECS;
        if index as usize + 1 == export.gzip.0.len() {
            self.exports.remove(export_id);
        }
        Ok(data)
    }

    fn begin_import(
        &mut self,
        person: &str,
        size: u64,
        sha256: &str,
        max: u64,
        now: u64,
    ) -> Result<String, TransferError> {
        if size > max {
            return Err(TransferError::TooLarge { bytes: size, max });
        }
        self.purge(now);
        if self.imports.values().any(|i| i.person == person) {
            return Err(TransferError::Busy);
        }
        let open: u64 = self.imports.values().map(|i| i.size).sum::<u64>() + self.applying;
        if open.saturating_add(size) > MAX_HOST_IMPORT_BYTES {
            return Err(TransferError::Busy);
        }
        let import_id = new_id();
        self.imports.insert(
            import_id.clone(),
            Import {
                person: person.to_string(),
                size,
                sha256: sha256.to_ascii_lowercase(),
                bytes: Vec::new(),
                chunks: 0,
                expires_at: now + EXPIRY_SECS,
            },
        );
        Ok(import_id)
    }

    fn import_chunk(
        &mut self,
        person: &str,
        import_id: &str,
        index: u32,
        data: &str,
        now: u64,
    ) -> Result<u32, TransferError> {
        let bytes = STANDARD
            .decode(data)
            .map_err(|e| TransferError::Invalid(format!("chunk is not base64: {e}")))?;
        if bytes.len() > CHUNK_BYTES {
            return Err(TransferError::Invalid(format!(
                "a chunk is at most {CHUNK_BYTES} bytes"
            )));
        }
        self.purge(now);
        let import = self
            .imports
            .get_mut(import_id)
            .filter(|i| i.person == person)
            .ok_or(TransferError::NotFound)?;
        if index != import.chunks {
            return Err(TransferError::Invalid(format!(
                "expected chunk {}, got {index}",
                import.chunks
            )));
        }
        if (import.bytes.len() + bytes.len()) as u64 > import.size {
            return Err(TransferError::Invalid(
                "more bytes than the import declared".into(),
            ));
        }
        import.bytes.extend_from_slice(&bytes);
        import.chunks += 1;
        import.expires_at = now + EXPIRY_SECS;
        Ok(import.chunks)
    }

    fn take_import(
        &mut self,
        person: &str,
        import_id: &str,
        now: u64,
    ) -> Result<Vec<u8>, TransferError> {
        self.purge(now);
        let import = self
            .imports
            .get(import_id)
            .filter(|i| i.person == person)
            .ok_or(TransferError::NotFound)?;
        if import.bytes.len() as u64 != import.size {
            return Err(TransferError::Invalid(format!(
                "{} of {} bytes received",
                import.bytes.len(),
                import.size
            )));
        }
        if hex::encode(Sha256::digest(&import.bytes)) != import.sha256 {
            return Err(TransferError::Invalid("the sha256 does not match".into()));
        }
        let bytes = self
            .imports
            .remove(import_id)
            .map(|i| i.bytes)
            .unwrap_or_default();
        self.applying += bytes.len() as u64;
        Ok(bytes)
    }

    /// A taken import of `size` bytes is applied (or its commit failed): it no longer counts.
    fn applied(&mut self, size: u64) {
        self.applying = self.applying.saturating_sub(size);
    }

    /// `person`'s exports prepared in the last hour; forgets the older ones.
    fn recent(&mut self, person: &str, now: u64) -> Vec<u64> {
        let times = self.prepared.entry(person.to_string()).or_default();
        times.retain(|at| at + HOUR_SECS > now);
        times.clone()
    }
}

static TRANSFERS: std::sync::LazyLock<Mutex<Transfers>> =
    std::sync::LazyLock::new(|| Mutex::new(Transfers::default()));

fn transfers() -> std::sync::MutexGuard<'static, Transfers> {
    TRANSFERS.lock().unwrap_or_else(|e| e.into_inner())
}

fn new_id() -> String {
    uuid::Uuid::new_v4().simple().to_string()
}

/// A write that went past its limit: the size it would have reached.
#[derive(Debug)]
struct OverLimit(u64);

impl std::fmt::Display for OverLimit {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} bytes is over the limit", self.0)
    }
}

impl std::error::Error for OverLimit {}

/// Counts the bytes that pass to `inner` and refuses a write that would take the count past
/// `max`.
struct Capped<W> {
    inner: W,
    count: u64,
    max: u64,
}

impl<W: Write> Write for Capped<W> {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        let would = self.count.saturating_add(buf.len() as u64);
        if would > self.max {
            return Err(std::io::Error::other(OverLimit(would)));
        }
        let written = self.inner.write(buf)?;
        self.count += written as u64;
        Ok(written)
    }

    fn flush(&mut self) -> std::io::Result<()> {
        self.inner.flush()
    }
}

/// An export file as the host keeps it: gzip bytes in pieces of [`CHUNK_BYTES`] (only the last
/// may be shorter), so piece `n` is chunk `n` on the wire. Each piece is allocated once at its
/// full size, so the file never grows by copying, and [`encode`] fits the last piece to its
/// length.
#[derive(Debug, Default)]
pub struct Gzip(Vec<Vec<u8>>);

impl Gzip {
    /// The heap the pieces hold: what a kept export counts against the host's budget.
    pub fn held(&self) -> u64 {
        self.0.iter().map(|piece| piece.capacity() as u64).sum()
    }
}

impl Write for Gzip {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        if self.0.last().is_none_or(|piece| piece.len() == CHUNK_BYTES) {
            self.0.push(Vec::with_capacity(CHUNK_BYTES));
        }
        let piece = self.0.last_mut().expect("a piece with room");
        let n = buf.len().min(CHUNK_BYTES - piece.len());
        piece.extend_from_slice(&buf[..n]);
        Ok(n)
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

/// The gzip JSON a person saves. The JSON streams through the gzip encoder, so no whole JSON
/// buffer exists: at most the gzip output (itself held to `max`) is built. A file of more than
/// `max` bytes of JSON is `TooLarge` as soon as the stream passes `max` (`bytes` is then the
/// size at that point, not the whole size). Gzip output over `max` is `TooLarge` too.
pub fn encode(file: &ExportFile, max: u64) -> Result<Gzip, TransferError> {
    let gz = flate2::write::GzEncoder::new(
        Capped {
            inner: Gzip::default(),
            count: 0,
            max,
        },
        flate2::Compression::default(),
    );
    let mut json = Capped {
        inner: gz,
        count: 0,
        max,
    };
    let streamed = serde_json::to_writer(&mut json, file)
        .map_err(std::io::Error::from)
        .and_then(|_| json.inner.finish());
    match streamed {
        Ok(gzip) => {
            let mut gzip = gzip.inner;
            if let Some(last) = gzip.0.last_mut() {
                last.shrink_to_fit();
            }
            Ok(gzip)
        }
        Err(e) => Err(
            match e
                .get_ref()
                .and_then(|inner| inner.downcast_ref::<OverLimit>())
            {
                Some(OverLimit(bytes)) => TransferError::TooLarge { bytes: *bytes, max },
                None => TransferError::Invalid(e.to_string()),
            },
        ),
    }
}

/// The export file inside `bytes`, read no further than `max` bytes of JSON (a gzip bomb
/// stops there), its format and version checked.
pub fn decode(bytes: &[u8], max: u64) -> Result<ExportFile, TransferError> {
    let mut json = Vec::new();
    flate2::read::GzDecoder::new(bytes)
        .take(max.saturating_add(1))
        .read_to_end(&mut json)
        .map_err(|e| TransferError::Invalid(format!("not a gzip file: {e}")))?;
    let file: ExportFile = serde_json::from_slice(&json).map_err(|e| {
        TransferError::Invalid(format!("not a {} file: {e}", super::export::FORMAT))
    })?;
    check_file(&file, json.len() as u64, max)?;
    Ok(file)
}

/// An admitted export read of one person: while it lives, the person has an export in hand and
/// [`EXPORT_WORKING_BYTES`] of the host's export budget is held for it. Dropping it ends the
/// hold. [`prepare`] consumes it and swaps the hold for the stored export under one lock.
pub struct ExportReservation(Option<String>);

impl Drop for ExportReservation {
    fn drop(&mut self) {
        if let Some(person) = self.0.take() {
            transfers().release(&person);
        }
    }
}

/// Admits an export by `person` before its file is read, because reading and encoding it
/// cost: none open or being read, fewer than [`EXPORTS_PER_HOUR`] in the last hour, and room in
/// the host's [`MAX_HOST_EXPORT_BYTES`] for one more working set of [`EXPORT_WORKING_BYTES`].
pub fn reserve_export(person: &str, now: u64) -> Result<ExportReservation, TransferError> {
    transfers().reserve_within(person, now, EXPORT_WORKING_BYTES, MAX_HOST_EXPORT_BYTES)?;
    Ok(ExportReservation(Some(person.to_string())))
}

/// Keeps `gzip`, the export of `perspectives`, for the reserving person to read in chunks.
/// The reservation becomes the stored export under one lock: the person never leaves the
/// budget between the two, and the hold ends on an error too. The file counts at the memory it
/// holds ([`Gzip::held`]). Counts against the hourly limit.
pub fn prepare(
    mut reservation: ExportReservation,
    gzip: Gzip,
    perspectives: Vec<String>,
    now: u64,
) -> Result<Prepared, TransferError> {
    let person = reservation.0.take().unwrap_or_default();
    transfers().hand_over_within(&person, gzip, perspectives, now, MAX_HOST_EXPORT_BYTES)
}

/// Chunk `index` of `person`'s export, base64, for a caller that may read the perspectives
/// in `readable` (`None`: all); an export of others is `NotFound`. Reading the last chunk ends
/// the export; any chunk renews its 15 minutes.
pub fn chunk(
    person: &str,
    export_id: &str,
    index: u32,
    readable: Option<&BTreeSet<String>>,
    now: u64,
) -> Result<String, TransferError> {
    transfers().chunk(person, export_id, index, readable, now)
}

/// Opens an import of `size` bytes that hash to `sha256`.
pub fn begin_import(
    person: &str,
    size: u64,
    sha256: &str,
    max: u64,
    now: u64,
) -> Result<String, TransferError> {
    transfers().begin_import(person, size, sha256, max, now)
}

/// Adds chunk `index` (the next one in order) to an import; answers how many chunks it holds.
pub fn import_chunk(
    person: &str,
    import_id: &str,
    index: u32,
    data: &str,
    now: u64,
) -> Result<u32, TransferError> {
    transfers().import_chunk(person, import_id, index, data, now)
}

/// The bytes of a complete import. They count toward `MAX_HOST_IMPORT_BYTES` until this value
/// drops, so a commit holds it until the import is applied.
pub fn take_import(person: &str, import_id: &str, now: u64) -> Result<TakenImport, TransferError> {
    let bytes = transfers().take_import(person, import_id, now)?;
    let size = bytes.len() as u64;
    Ok(TakenImport { bytes, size })
}

/// An import taken for its commit; see [`take_import`].
pub struct TakenImport {
    pub bytes: Vec<u8>,
    size: u64,
}

impl Drop for TakenImport {
    fn drop(&mut self) {
        transfers().applied(self.size);
    }
}

#[cfg(test)]
mod tests;
