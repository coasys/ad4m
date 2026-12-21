//! The chunked carriage of a person's export file and of an import (AR-06 4.10, 6.x limits).
//!
//! The file is gzip JSON ([`super::export::ExportFile`]). An export waits here, in memory, for
//! the client to read its chunks: it never rests on the host's disk. An import collects its
//! chunks here until the client commits. Both belong to one person (a managed agent's DID, or
//! the main agent) and expire 15 minutes after their last chunk.
//!
//! Limits: one export and one import at a time per person, 4 exports per hour per person,
//! chunks of 1 MiB, an import file over [`MAX_IMPORT_BYTES`] refused at `begin`, an export of
//! more than [`MAX_EXPORT_BYTES`] of JSON refused (`too-large`) while it is read, and at most
//! [`MAX_HOST_EXPORT_BYTES`] of exports and of imports open on the host each. An export is
//! admitted ([`reserve_export`]) before its file is read and holds [`MAX_EXPORT_BYTES`] of the
//! host's budget while it is read and encoded.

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
/// The most JSON bytes an export holds: the largest file an import accepts, so a file the
/// host exports is a file the host imports.
pub const MAX_EXPORT_BYTES: u64 = MAX_IMPORT_BYTES;
/// The most export bytes (gzip) the host holds open at once, all people together.
pub const MAX_HOST_EXPORT_BYTES: u64 = 4 * MAX_EXPORT_BYTES;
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
    bytes: Vec<u8>,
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
    /// host's export budget meanwhile: a read is admitted before it starts, so concurrent
    /// reads never pass `MAX_HOST_EXPORT_BYTES` together.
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
        let open: u64 = self.exports.values().map(|e| e.bytes.len() as u64).sum();
        open.saturating_add(self.reading.values().sum::<u64>())
    }

    fn prepare(
        &mut self,
        person: &str,
        bytes: Vec<u8>,
        perspectives: Vec<String>,
        now: u64,
    ) -> Result<Prepared, TransferError> {
        self.prepare_within(person, bytes, perspectives, now, MAX_HOST_EXPORT_BYTES)
    }

    /// [`Self::prepare`] with the host's open exports held to `host_max` bytes.
    fn prepare_within(
        &mut self,
        person: &str,
        bytes: Vec<u8>,
        perspectives: Vec<String>,
        now: u64,
        host_max: u64,
    ) -> Result<Prepared, TransferError> {
        self.may_prepare(person, now)?;
        if self.held().saturating_add(bytes.len() as u64) > host_max {
            return Err(TransferError::Busy);
        }
        let prepared = Prepared {
            export_id: new_id(),
            size: bytes.len() as u64,
            sha256: hex::encode(Sha256::digest(&bytes)),
            chunks: bytes.len().div_ceil(CHUNK_BYTES) as u32,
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
                bytes,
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
        let start = (index as usize)
            .checked_mul(CHUNK_BYTES)
            .filter(|start| *start < export.bytes.len())
            .ok_or_else(|| TransferError::Invalid(format!("no chunk {index}")))?;
        let end = (start + CHUNK_BYTES).min(export.bytes.len());
        let data = STANDARD.encode(&export.bytes[start..end]);
        export.expires_at = now + EXPIRY_SECS;
        if end == export.bytes.len() {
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

/// The gzip JSON a person saves; a file of more than `max` bytes of JSON is `TooLarge`.
pub fn encode(file: &ExportFile, max: u64) -> Result<Vec<u8>, TransferError> {
    let json = serde_json::to_vec(file).map_err(|e| TransferError::Invalid(e.to_string()))?;
    if json.len() as u64 > max {
        return Err(TransferError::TooLarge {
            bytes: json.len() as u64,
            max,
        });
    }
    let mut gz = flate2::write::GzEncoder::new(Vec::new(), flate2::Compression::default());
    gz.write_all(&json)
        .and_then(|_| gz.finish())
        .map_err(|e| TransferError::Invalid(e.to_string()))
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
/// [`MAX_EXPORT_BYTES`] of the host's export budget is held for it. Dropping it, or handing it
/// to [`prepare`], ends the hold.
pub struct ExportReservation(String);

impl Drop for ExportReservation {
    fn drop(&mut self) {
        transfers().release(&self.0);
    }
}

/// Admits an export by `person` before its file is read, because reading and encoding it
/// cost: none open or being read, fewer than [`EXPORTS_PER_HOUR`] in the last hour, and room in
/// the host's [`MAX_HOST_EXPORT_BYTES`] for one more export of [`MAX_EXPORT_BYTES`].
pub fn reserve_export(person: &str, now: u64) -> Result<ExportReservation, TransferError> {
    transfers().reserve_within(person, now, MAX_EXPORT_BYTES, MAX_HOST_EXPORT_BYTES)?;
    Ok(ExportReservation(person.to_string()))
}

/// Keeps `bytes`, the export of `perspectives`, for the reserving person to read in chunks.
/// The reservation's hold ends first; the file then counts at its own size. Counts against the
/// hourly limit.
pub fn prepare(
    reservation: ExportReservation,
    bytes: Vec<u8>,
    perspectives: Vec<String>,
    now: u64,
) -> Result<Prepared, TransferError> {
    let person = reservation.0.clone();
    drop(reservation);
    transfers().prepare(&person, bytes, perspectives, now)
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
