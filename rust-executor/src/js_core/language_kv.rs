//! The key-value store of a language: `storageGet`, `storagePut`, `storageDelete` and
//! `storageListKeys` of `ad4m:host` (host-contract §7.4), as ops on a SQLite file.
//!
//! Where it lives: one file per language, [`KV_FILE`] in the language's storage directory
//! (`languages/<address>/`). The file is the language's scope, so a key carries no address,
//! and removing the language's folder removes its data. Each language runs on its own thread
//! with its own connection, so a bulk write in one language never waits for another.
//!
//! Writes: every put and delete is one SQLite transaction (autocommit) in WAL mode with
//! `synchronous = NORMAL`. A write that returned survives a crash or an abort of the process; a
//! power loss can lose the last writes but never leaves a torn file. A write that fails throws
//! to the language. Reads go per key: nothing is loaded into the isolate whole.

use super::error::AnyhowWrapperError;
use super::languages_extension::try_with_isolate_state;
use deno_core::anyhow::{anyhow, Context};
use deno_core::op2;
use rusqlite::{Connection, OptionalExtension};
use std::cell::RefCell;
use std::path::Path;

/// The store's file in the language's storage directory.
pub const KV_FILE: &str = "language-kv.sqlite";

thread_local! {
    /// The connection of the language this thread runs, opened on its first storage call.
    static KV: RefCell<Option<Connection>> = const { RefCell::new(None) };
}

/// Opens (and creates) the store at `path`.
pub fn open(path: &Path) -> deno_core::anyhow::Result<Connection> {
    let open = || -> rusqlite::Result<Connection> {
        let conn = Connection::open(path)?;
        conn.pragma_update_and_check(None, "journal_mode", "WAL", |row| row.get::<_, String>(0))?;
        conn.pragma_update(None, "synchronous", "NORMAL")?;
        conn.execute_batch(
            "CREATE TABLE IF NOT EXISTS kv (key TEXT PRIMARY KEY NOT NULL, value TEXT NOT NULL)",
        )?;
        Ok(conn)
    };
    open().with_context(|| format!("Cannot open the language's storage {}", path.display()))
}

/// Forgets this thread's connection: the next storage call opens the store of the language
/// context set now (`JsCore::set_language_context`).
pub(super) fn reset() {
    KV.with(|kv| *kv.borrow_mut() = None);
}

fn with_store<R>(
    what: &str,
    f: impl FnOnce(&Connection) -> rusqlite::Result<R>,
) -> Result<R, AnyhowWrapperError> {
    KV.with(|kv| {
        let mut kv = kv.borrow_mut();
        if kv.is_none() {
            let dir = try_with_isolate_state(|s| s.language_storage_directory.clone())
                .flatten()
                .ok_or_else(|| anyhow!("{what}: no language is loaded in this runtime"))?;
            *kv = Some(open(&Path::new(&dir).join(KV_FILE))?);
        }
        let conn = kv.as_ref().expect("opened above");
        f(conn).map_err(|e| anyhow!("{what} failed: {e}").into())
    })
}

/// The first string after every string that starts with `prefix`, or `None` when no string
/// is (the prefix is empty or only `char::MAX`). SQLite compares TEXT bytewise in UTF-8, which
/// orders like `char`s, so `prefix <= key < upper` is the prefix as an index range.
fn prefix_upper_bound(prefix: &str) -> Option<String> {
    let mut chars: Vec<char> = prefix.chars().collect();
    while let Some(last) = chars.pop() {
        let next = (last as u32 + 1..=char::MAX as u32).find_map(char::from_u32);
        if let Some(next) = next {
            chars.push(next);
            return Some(chars.into_iter().collect());
        }
    }
    None
}

#[op2]
#[string]
pub fn language_kv_get(#[string] key: &str) -> Result<Option<String>, AnyhowWrapperError> {
    with_store("storageGet", |conn| {
        conn.prepare_cached("SELECT value FROM kv WHERE key = ?1")?
            .query_row([key], |row| row.get(0))
            .optional()
    })
}

#[op2(fast)]
pub fn language_kv_put(
    #[string] key: &str,
    #[string] value: &str,
) -> Result<(), AnyhowWrapperError> {
    with_store("storagePut", |conn| {
        conn.prepare_cached("INSERT OR REPLACE INTO kv (key, value) VALUES (?1, ?2)")?
            .execute([key, value])
            .map(|_| ())
    })
}

#[op2(fast)]
pub fn language_kv_delete(#[string] key: &str) -> Result<(), AnyhowWrapperError> {
    with_store("storageDelete", |conn| {
        conn.prepare_cached("DELETE FROM kv WHERE key = ?1")?
            .execute([key])
            .map(|_| ())
    })
}

/// The keys that start with `prefix`, in key order.
#[op2]
#[serde]
pub fn language_kv_list(#[string] prefix: &str) -> Result<Vec<String>, AnyhowWrapperError> {
    with_store("storageListKeys", |conn| {
        let upper = prefix_upper_bound(prefix);
        let sql = match upper {
            Some(_) => "SELECT key FROM kv WHERE key >= ?1 AND key < ?2 ORDER BY key",
            None => "SELECT key FROM kv WHERE key >= ?1 ORDER BY key",
        };
        let params = rusqlite::params_from_iter(std::iter::once(prefix).chain(upper.as_deref()));
        conn.prepare_cached(sql)?
            .query_map(params, |row| row.get(0))?
            .collect()
    })
}

#[cfg(test)]
mod tests {
    use super::prefix_upper_bound;

    #[test]
    fn the_upper_bound_of_a_prefix_is_the_next_string_after_all_it_starts() {
        assert_eq!(prefix_upper_bound("links/").as_deref(), Some("links0"));
        assert_eq!(
            prefix_upper_bound("a\u{D7FF}").as_deref(),
            Some("a\u{E000}")
        );
        assert_eq!(
            prefix_upper_bound("a\u{10FFFF}").as_deref(),
            Some("b"),
            "a last char at the top carries into the one before"
        );
        assert_eq!(prefix_upper_bound(""), None);
        assert_eq!(prefix_upper_bound("\u{10FFFF}"), None);
    }
}
