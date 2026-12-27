use dirs::home_dir;
#[cfg(not(target_arch = "wasm32"))]
use portpicker;
use std::path::PathBuf;
use std::sync::OnceLock;

static LANGUAGES_DIR: OnceLock<PathBuf> = OnceLock::new();

/// The data folder an executor uses when none is given: the folder of the selected universe
/// (`init --universe`/`run --universe`, else the build's own universe).
pub fn ad4m_data_directory() -> PathBuf {
    ad4m_data_directory_for(crate::runtime_service::selected_universe())
}

/// The default data folder of `universe`: `~/.ad4m` for production, `~/.ad4m-staging` for
/// staging, `~/.ad4m-dev` for development, so copies of different universes on one computer
/// share no data.
pub fn ad4m_data_directory_for(universe: ad4m_ldk::universe::Universe) -> PathBuf {
    home_dir()
        .unwrap()
        .join(format!(".ad4m{}", universe.folder_suffix()))
}

/// Set the languages directory based on the app data path.
/// Must be called once during initialization before any language operations.
/// The languages directory will be `{app_data_path}/ad4m/languages/`.
pub fn set_languages_directory(app_data_path: &str) {
    let dir = PathBuf::from(app_data_path).join("ad4m").join("languages");
    let _ = LANGUAGES_DIR.set(dir);
}

pub fn languages_directory() -> PathBuf {
    LANGUAGES_DIR
        .get()
        .cloned()
        .unwrap_or_else(|| ad4m_data_directory().join("languages"))
}

pub fn language_storage_directory(language_address: &str) -> PathBuf {
    languages_directory().join(language_address)
}

#[cfg(not(target_arch = "wasm32"))]
pub fn find_port(start_port: u16, end_port: u16) -> Result<u16, String> {
    for x in start_port..end_port {
        if portpicker::is_free(x) {
            return Ok(x);
        }
    }

    Err(format!(
        "No open port found between: [{:?}, {:?}]",
        start_port, end_port
    ))
}

/// Constant-time comparison for security-sensitive values (prevents timing attacks)
/// This function always performs the same number of operations regardless of where
/// the first difference occurs, preventing timing-based side-channel attacks.
pub fn constant_time_eq(a: &str, b: &str) -> bool {
    let a_bytes = a.as_bytes();
    let b_bytes = b.as_bytes();

    // Always compare the maximum length to ensure constant-time behavior
    let max_len = a_bytes.len().max(b_bytes.len());
    let mut diff = 0u8;

    // Compare all bytes up to the maximum length
    // For indices beyond a string's length, XOR with 0 (no-op for padding)
    for i in 0..max_len {
        let a_byte = if i < a_bytes.len() { a_bytes[i] } else { 0 };
        let b_byte = if i < b_bytes.len() { b_bytes[i] } else { 0 };
        diff |= a_byte ^ b_byte;
    }

    // Fold in every byte of the length difference, so strings of different lengths differ
    // whatever the lengths (a value followed by NUL padding is not equal to it).
    for byte in (a_bytes.len() ^ b_bytes.len()).to_le_bytes() {
        diff |= byte;
    }

    // Return true only if all bytes match and lengths are equal
    diff == 0
}

/// Rewrite the legacy double-slash `literal://<kind>:<value>` form (still
/// minted by Flux's TypeScript `Literal`, and still arriving via sync from
/// peers on pre-normalisation executors — see issue #1014) to the
/// single-colon `literal:<kind>:<value>` form everything else in this
/// executor speaks.
///
/// `literal://string:x` is *not* a parseable IRI — `string:x` reads as
/// `host:port` with a non-numeric port, so oxigraph's SPARQL parser rejects
/// `<literal://string:x>` outright and every query that inlines the value
/// fails. Normalising means an agent that passes the legacy spelling gets
/// the same node as one that passes the current spelling, instead of a hard
/// SPARQL error or an unmatchable `NamedNode::new_unchecked` target.
///
/// Lives here (not in `mcp`) because both the MCP tool layer and the flow
/// engine's role/tombstone matching need it: any comparison against a link
/// target that ignores the legacy spelling silently misses links written in
/// it.
pub(crate) fn normalize_legacy_literal(value: &str) -> std::borrow::Cow<'_, str> {
    match value.strip_prefix("literal://") {
        // Only the `literal://<kind>:…` shape; `literal://` alone is not one.
        Some(rest) if rest.contains(':') => std::borrow::Cow::Owned(format!("literal:{rest}")),
        _ => std::borrow::Cow::Borrowed(value),
    }
}

/// The *other* spelling of a `literal:` URI, or `None` if there isn't one.
///
/// The two spellings are mutually derivable — `literal://<kind>:<v>` ⇄
/// `literal:<kind>:<v>` — and a store that was written across the
/// normalisation boundary holds both for the same node, so a filter has to be
/// tried in both directions. Anything that is not a two-part `literal:` URI
/// (`ad4m://obj/…`, `did:key:…`, a bare `literal://`) has no counterpart and
/// yields `None`, so no second query is spent on it.
pub(crate) fn other_literal_spelling(value: &str) -> Option<String> {
    if let Some(rest) = value.strip_prefix("literal://") {
        // Mirrors `normalize_legacy_literal`: `literal://` alone is not the
        // `literal://<kind>:<value>` shape.
        return rest.contains(':').then(|| format!("literal:{rest}"));
    }
    let rest = value.strip_prefix("literal:")?;
    rest.contains(':').then(|| format!("literal://{rest}"))
}

#[cfg(all(test, not(target_arch = "wasm32")))]
mod data_directory_tests {
    use super::*;
    use ad4m_ldk::universe::Universe;

    /// A build keeps to the data folder of its own universe, so a hand-built development
    /// executor never opens the production folder.
    #[test]
    fn the_default_data_folder_is_the_selected_universes() {
        let name = match crate::runtime_service::selected_universe() {
            Universe::Production => ".ad4m",
            Universe::Staging => ".ad4m-staging",
            Universe::Development => ".ad4m-dev",
            Universe::Local => ".ad4m-local",
        };
        assert_eq!(ad4m_data_directory(), home_dir().unwrap().join(name));
    }

    /// Each universe has its own default folder, whichever universe the build defaults to.
    #[test]
    fn each_selectable_universe_has_its_own_data_folder() {
        let home = home_dir().unwrap();
        assert_eq!(
            ad4m_data_directory_for(Universe::Production),
            home.join(".ad4m")
        );
        assert_eq!(
            ad4m_data_directory_for(Universe::Staging),
            home.join(".ad4m-staging")
        );
        assert_eq!(
            ad4m_data_directory_for(Universe::Development),
            home.join(".ad4m-dev")
        );
        assert_eq!(
            ad4m_data_directory_for(Universe::Local),
            home.join(".ad4m-local")
        );
    }
}
