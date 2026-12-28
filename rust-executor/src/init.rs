use deno_core::anyhow::bail;
use deno_core::error::AnyError;
use log::{info, warn};
use semver::{Version, VersionReq};
use std::error::Error;
use std::fs;
use std::path::{Path, PathBuf};

use super::utils::ad4m_data_directory;
use crate::exit::DataFolderLock;
#[cfg(test)]
use crate::globals::MAINNET_JSON;
use crate::globals::{AD4M_VERSION, OLDEST_VERSION};
use crate::runtime_service::{check_seed, check_universe_stamp, BootstrapSeed};

/// Sets up the ad4m data directory and config files ready for the executor to consume
pub fn init(
    data_path: Option<String>,
    bootstrap_seed: Option<String>,
) -> Result<(), Box<dyn Error>> {
    // Initialize CLI logging with default configuration
    crate::logging::init_cli_logging(None);

    //Get the default data path if none is provided
    let app_data_path = match data_path {
        Some(data_path) => Path::new(&data_path).to_path_buf(),
        None => ad4m_data_directory(),
    };

    // Nothing is touched before the seed and the data folder are known to be this build's
    // universe: the cleanup below deletes state.
    let seed_origin = if bootstrap_seed.is_some() {
        SeedOrigin::Operator
    } else {
        SeedOrigin::BuiltIn
    };
    let seed_file_data = read_seed(bootstrap_seed)?;
    check_seed_universe(&seed_file_data, &app_data_path)?;

    // last-seen-version file path
    let last_seen_file = app_data_path.join("last-seen-version");

    // Check the ad4m data directory exists
    if !app_data_path.exists() {
        // Create the data path
        fs::create_dir_all(&app_data_path)?;

        //Create the last seen version file
        fs::write(&last_seen_file, AD4M_VERSION.to_string())?;
    };

    if !last_seen_file.exists() {
        //Create the last seen version file
        fs::write(&last_seen_file, AD4M_VERSION.to_string())?;
    }

    let latest_seen_version = fs::read_to_string(&last_seen_file)?;
    info!("Current last seen version is: {}", latest_seen_version);
    let last_seen_version = Version::parse(&latest_seen_version)?;
    let version_comparison =
        format!(">={}, <={}", &OLDEST_VERSION.version, *AD4M_VERSION).to_string();
    let compare = VersionReq::parse(&version_comparison)?;

    if !compare.matches(&last_seen_version) {
        // Agents old ad4m version is too old, lets clean their state
        warn!("Agents old ad4m version is too old, lets clean their state");
        clean_ad4m_data(&app_data_path, OLDEST_VERSION.clear_state, false)?;
        //Create the last seen version file
        fs::write(last_seen_file, AD4M_VERSION.to_string())?;
    }

    //Write the mainnet seed to the data directory, then the record of where it came from, bound
    //to that seed's hash. The old record goes first: a stop in between leaves no record, and a
    //seed without one is kept. Without that, the same content given by an operator would keep
    //the built-in record of the seed before it.
    let seed_hash = crate::runtime_service::seed_hash(&seed_file_data)
        .map_err(|e| format!("The bootstrap seed cannot be hashed: {e}"))?;
    let _writing = lock_seed_writes(&app_data_path)?;
    remove_seed_origin(&app_data_path)?;
    write_seed_config(&app_data_path, &seed_file_data)?;
    write_seed_origin(&app_data_path, seed_origin, &seed_hash)?;

    Ok(())
}

/// Held while the seed and its record are written, by `init` and by [`refresh_stale_seed`]: `init`
/// does not take the [`DataFolderLock`], so without this a `run` that decided to refresh could
/// overwrite the seed an `init` wrote after that decision. Waits for the other writer; the lock
/// goes when the file is dropped, or with its process.
fn lock_seed_writes(app_data_path: &Path) -> Result<fs::File, Box<dyn Error>> {
    let path = app_data_path.join(SEED_WRITE_LOCK_FILE);
    let file = fs::OpenOptions::new()
        .create(true)
        .truncate(false)
        .write(true)
        .open(&path)
        .map_err(|e| format!("Cannot open {}: {e}", path.display()))?;
    file.lock()
        .map_err(|e| format!("Cannot lock {}: {e}", path.display()))?;
    Ok(file)
}

const SEED_WRITE_LOCK_FILE: &str = "mainnet_seed.lock";

fn remove_seed_origin(app_data_path: &Path) -> Result<(), Box<dyn Error>> {
    match fs::remove_file(app_data_path.join(SEED_ORIGIN_FILE)) {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(e.into()),
        _ => Ok(()),
    }
}

/// Where the data folder's seed came from, recorded by `init` in `SEED_ORIGIN_FILE`,
/// bound to that seed's hash.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SeedOrigin {
    /// The compiled-in seed of the selected universe: `run` may replace it with a newer one.
    BuiltIn,
    /// A seed the operator gave to `init --bootstrap-seed`: `run` never replaces it.
    Operator,
}

/// The record of the seed's origin: `<origin> <seed hash>` — one line, bound to the seed it
/// was written for. `init` removes the old record, commits the seed (a temporary file, then one
/// rename) and writes the new record, so a stop in between leaves no record. The refresh of `run`
/// writes the seed and then the record: a stop there, or in an `init` of an older executor, leaves
/// a record that names an older seed. Neither proves anything for the seed in the folder, which
/// is kept.
const SEED_ORIGIN_FILE: &str = "mainnet_seed.origin";

pub(crate) fn write_seed_origin(
    app_data_path: &Path,
    origin: SeedOrigin,
    seed_hash: &str,
) -> Result<(), Box<dyn Error>> {
    let word = match origin {
        SeedOrigin::BuiltIn => "built-in",
        SeedOrigin::Operator => "operator",
    };
    write_file_atomic(
        app_data_path,
        SEED_ORIGIN_FILE,
        &format!("{word} {seed_hash}"),
    )
}

/// The provenance the record proves for the seed whose hash is `seed_hash`: `None` when there
/// is no record, when it cannot be read or parsed, or when it names another seed — a record a
/// previous `init` left when a stop came between the seed's write and its own. Every one of
/// those keeps the seed: only a record that names its hash proves it.
fn proven_seed_origin(app_data_path: &Path, seed_hash: &str) -> Option<SeedOrigin> {
    let text = fs::read_to_string(app_data_path.join(SEED_ORIGIN_FILE)).ok()?;
    let (word, hash) = text.trim().split_once(' ')?;
    if hash.trim() != seed_hash {
        return None;
    }
    match word {
        "built-in" => Some(SeedOrigin::BuiltIn),
        "operator" => Some(SeedOrigin::Operator),
        _ => None,
    }
}

/// What [`refresh_stale_seed`] did. `run` calls it before the logger exists, so the text for the
/// operator is returned, and `run` logs it once logging is up.
#[derive(Debug, PartialEq, Eq)]
pub enum SeedRefresh {
    /// The seed is the built-in one, or the checks after the refresh refuse it.
    Unchanged,
    /// The seed differs from the built-in one and is not proven built-in, so it stays.
    Kept(String),
    /// An older built-in seed was replaced.
    Replaced(String),
}

/// For `run` without a seed option: replaces the data folder's seed with the compiled-in seed of the
/// selected universe when the folder's seed is an older built-in seed of the same universe.
/// `init` writes the seed once, so without this an upgraded executor keeps running on the seed
/// of the build that ran `init` (for example without the Unyt URLs a later seed adds).
///
/// Only a seed the origin record proves built-in is replaced — a record that names the seed's
/// own hash. Every other seed is kept: one `init --bootstrap-seed` wrote (`operator`), a folder an older
/// `init` wrote (it has no record), and one whose record names another seed or cannot be read —
/// it may be an operator's custom seed, so when in doubt it is kept, and the log says how to
/// adopt the built-in one. Never touched either: a missing seed, a seed of another universe or
/// one that does not parse (the checks after this refuse them), and a seed equal to the
/// built-in one.
///
pub fn refresh_stale_seed(app_data_path: &Path) -> Result<SeedRefresh, Box<dyn Error>> {
    let seed_path = app_data_path.join(SEED_FILE);
    let Ok(text) = fs::read_to_string(&seed_path) else {
        return Ok(SeedRefresh::Unchanged);
    };
    let Ok(folder) = serde_json::from_str::<BootstrapSeed>(&text) else {
        return Ok(SeedRefresh::Unchanged);
    };
    let universe = crate::runtime_service::selected_universe();
    if folder.universe != universe {
        return Ok(SeedRefresh::Unchanged);
    }
    let built_in_text = crate::runtime_service::embedded_seed(universe);
    let (Ok(folder_hash), Ok(built_in_hash)) = (
        crate::runtime_service::seed_hash(&text),
        crate::runtime_service::seed_hash(built_in_text),
    ) else {
        return Ok(SeedRefresh::Unchanged);
    };
    if folder_hash == built_in_hash {
        return Ok(SeedRefresh::Unchanged);
    }
    if proven_seed_origin(app_data_path, &folder_hash) != Some(SeedOrigin::BuiltIn) {
        return Ok(SeedRefresh::Kept(format!(
            "Keeping the data folder's {universe} seed ({folder_hash}): it differs from this \
             executor's built-in seed ({built_in_hash}) and no origin record proves it is a \
             built-in copy — it may be an operator's. To adopt the built-in seed, stop the \
             executor and run `ad4m-executor init` on this data folder again (it rewrites the \
             seed and its record); a custom seed stays by giving it to `init --bootstrap-seed`."
        )));
    }
    replace_seed_if_unchanged(app_data_path, &text, built_in_text, &built_in_hash).map(|replaced| {
        if !replaced {
            return SeedRefresh::Unchanged;
        }
        SeedRefresh::Replaced(format!(
            "Refreshed the data folder's stale {universe} seed: {folder_hash} -> {built_in_hash} \
             (the built-in seed of this executor)"
        ))
    })
}

/// Writes the built-in seed and its record, unless an `init` wrote the seed or its record since
/// `judged` was read: then that `init`'s seed stays, and the answer is `false`.
fn replace_seed_if_unchanged(
    app_data_path: &Path,
    judged: &str,
    built_in_text: &str,
    built_in_hash: &str,
) -> Result<bool, Box<dyn Error>> {
    let _writing = lock_seed_writes(app_data_path)?;
    let judged_hash = crate::runtime_service::seed_hash(judged)
        .map_err(|e| format!("The data folder's seed cannot be hashed: {e}"))?;
    if fs::read_to_string(app_data_path.join(SEED_FILE))? != judged
        || proven_seed_origin(app_data_path, &judged_hash) != Some(SeedOrigin::BuiltIn)
    {
        return Ok(false);
    }
    write_seed_config(app_data_path, built_in_text)?;
    write_seed_origin(app_data_path, SeedOrigin::BuiltIn, built_in_hash)?;
    Ok(true)
}

/// The file that alone proves a folder is an executor's data folder: `run`'s
/// database, written at the folder's root and nowhere else.
const PRIMARY_MARKER: &str = "ad4m_db.sqlite";

/// Further files `init` and `run` write at a data folder's root, and only there.
/// Secondary evidence: two of them together also prove the folder is the
/// executor's own — the pair `init` writes (`last-seen-version`,
/// `mainnet_seed.seed`) is the minimum an initialized folder holds.
/// `executor.lock` counts: before the lock is taken, its presence means an
/// executor once ran in the folder.
const SECONDARY_MARKERS: &[&str] = &[
    "ad4m.log",
    "ad4m-host-config.json",
    "ad4m_db.sqlite-shm",
    "ad4m_db.sqlite-wal",
    "apps_data.json",
    "executor.lock",
    "executor-port",
    "last-seen-version",
    "launcher-state.json",
    "mainnet_seed.seed",
];

/// The canonical path `path` names, resolved before anything is created. An
/// existing path canonicalizes directly. A path that does not exist yet
/// resolves as its nearest canonical existing ancestor plus the missing tail —
/// and a spelling with a `..` component in that tail is refused: it would
/// resolve against directories `create_dir_all` has yet to make, so it could
/// name a different folder than it does now (`existing/../missing` is empty
/// today but the existing parent once `missing` is created).
pub fn canonical_through_existing(path: &Path) -> Result<PathBuf, AnyError> {
    if let Ok(canonical) = path.canonicalize() {
        return Ok(canonical);
    }
    if path
        .components()
        .any(|component| matches!(component, std::path::Component::ParentDir))
    {
        bail!(
            "it does not exist and its spelling holds a `..` component, which \
             could resolve against folders that do not exist yet",
        );
    }
    let absolute = if path.is_absolute() {
        path.to_path_buf()
    } else {
        std::env::current_dir()?.join(path)
    };
    let mut ancestor = absolute.as_path();
    loop {
        match ancestor.canonicalize() {
            Ok(canonical_ancestor) => {
                let tail = absolute
                    .strip_prefix(ancestor)
                    .expect("ancestor is a prefix of absolute");
                return Ok(canonical_ancestor.join(tail));
            }
            Err(_) => {
                ancestor = ancestor.parent().ok_or_else(|| {
                    deno_core::anyhow::anyhow!("no existing ancestor resolves it")
                })?;
            }
        }
    }
}

/// [`canonical_through_existing`] for the reset's `--data-path` target, with
/// the refusal worded for it — so the checks and the wipe work on one folder
/// identity. Also called by a caller that needs the target the wipe would
/// resolve before running it.
pub fn canonical_reset_target(app_data_path: &Path) -> Result<PathBuf, AnyError> {
    canonical_through_existing(app_data_path).map_err(|e| {
        deno_core::anyhow::anyhow!(
            "Refusing to reset {}: {e}. Check --data-path.",
            app_data_path.display()
        )
    })
}

/// Canonical locations a reset must never empty, reached through symlinks or
/// `..` components alike: the filesystem root, the system temp dir, and the
/// well-known parent directories (home, config, data, documents…) a mistaken
/// `--data-path` lands on — each holds far more than one executor's state.
fn dangerous_reset_roots() -> Vec<PathBuf> {
    let mut roots = vec![std::env::temp_dir()];
    roots.extend(
        [
            dirs::home_dir(),
            dirs::config_dir(),
            dirs::config_local_dir(),
            dirs::data_dir(),
            dirs::data_local_dir(),
            dirs::cache_dir(),
            dirs::state_dir(),
            dirs::document_dir(),
            dirs::download_dir(),
            dirs::desktop_dir(),
            dirs::picture_dir(),
            dirs::video_dir(),
            dirs::audio_dir(),
            dirs::public_dir(),
            dirs::template_dir(),
            dirs::font_dir(),
            dirs::executable_dir(),
            dirs::runtime_dir(),
            dirs::preference_dir(),
        ]
        .into_iter()
        .flatten(),
    );
    roots
}

/// Whether `canonical` (the target folder, already resolved) is a location a
/// reset must never empty: the filesystem root or a [`dangerous_reset_roots`]
/// entry.
fn dangerous_reset_target(canonical: &Path) -> bool {
    if canonical.parent().is_none() {
        return true;
    }
    dangerous_reset_roots()
        .iter()
        .any(|root| root.canonicalize().unwrap_or_else(|_| root.clone()) == canonical)
}

/// Whether `entries` proves `folder` is an executor's data folder: the database
/// itself, or two [`SECONDARY_MARKERS`] files. A marker counts only as a regular
/// file — a symlink at a marker name is refused outright (an executor writes no
/// symlinks there), and anything else is skipped: a directory, so a parent that
/// merely contains a folder named `ad4m` (a checkout, the CLI's config dir) is
/// not the executor's.
fn check_executor_state(folder: &Path, entries: &[fs::DirEntry]) -> Result<(), AnyError> {
    let mut primary = false;
    let mut secondary = 0;
    for entry in entries {
        let name = entry.file_name();
        if !(name == PRIMARY_MARKER || SECONDARY_MARKERS.contains(&name.to_string_lossy().as_ref()))
        {
            continue;
        }
        let file_type = entry.file_type()?;
        if file_type.is_symlink() {
            bail!(
                "Refusing to reset {}: {} is a symlink — an executor writes only \
                 regular files into its data folder. Check --data-path.",
                folder.display(),
                name.to_string_lossy()
            );
        }
        if !file_type.is_file() {
            continue;
        }
        if name == PRIMARY_MARKER {
            primary = true;
        } else {
            secondary += 1;
        }
    }
    if primary || secondary >= 2 {
        return Ok(());
    }
    bail!(
        "Refusing to reset {}: it holds no executor state, so it does not look like \
         an executor's data folder. Check --data-path, or empty the folder by hand \
         if it is meant to be one.",
        folder.display()
    );
}

/// Empties an executor's data folder: the agent file with the keystore, the SQLite
/// database, the perspectives, the conductor's data, the seed, the launcher's config —
/// everything `init` and `run` ever wrote. The `init` after it starts the folder from
/// nothing, so the next `run` holds no agent and `agent.generate` makes a new DID.
/// The folder itself stays (it may be a mount point, and `init` repopulates it) and so
/// does the lock file.
///
/// Answers the folder's [`DataFolderLock`], taken before the wipe's
/// enumeration, and the canonical target the checks and the wipe ran on. The
/// caller keeps the guard through the `init` and the operator record after it —
/// including on an empty or missing folder — so a `run` can never start on a
/// half-initialized one, and uses the canonical target for everything past the
/// wipe: the spelling it gave may now resolve through an entry the wipe removed
/// (a `..` through a child inside the folder).
///
/// The refusals before the lock is taken run before anything is written, so a
/// folder refused there keeps no trace, not even an `executor.lock`:
/// - the target does not exist yet and its spelling holds a `..` component
///   ([`canonical_reset_target`]);
/// - the canonical target is the filesystem root or a well-known parent
///   directory ([`dangerous_reset_target`]);
/// - the canonical target is not valid UTF-8 — the caller hands it to the
///   `init` after the wipe as a `String`;
/// - the folder is non-empty (more than `executor.lock`) with no evidence of
///   being the executor's own, or a marker name is a symlink
///   ([`check_executor_state`]). A mistyped `--data-path` cannot empty an
///   unrelated folder.
///
/// At or past the lock step a refusal can leave `executor.lock` behind: a busy
/// folder's is the running executor's own ([`ExitReason::DataFolderBusy`]), and
/// one after `take` — the re-check or a failed removal — drops the guard but
/// keeps the file `take` created.
///
/// A missing or empty folder is not an error — there is nothing to reset.
pub fn reset_data_folder(app_data_path: &Path) -> Result<(DataFolderLock, PathBuf), AnyError> {
    // The canonical target first: every check and the wipe itself run on it, so
    // a `..` or symlink in the spelling cannot make the locked folder differ
    // from the checked one.
    let canonical = canonical_reset_target(app_data_path)?;
    if dangerous_reset_target(&canonical) {
        bail!(
            "Refusing to reset {}: it resolves to {}, a location a reset \
             must never empty — check --data-path.",
            app_data_path.display(),
            canonical.display()
        );
    }
    // The caller hands the canonical target to the `init` after the wipe as a
    // `String`: a target that is not valid UTF-8 could not be named to it
    // without a lossy `�` conversion, which would populate a sibling folder.
    if canonical.to_str().is_none() {
        bail!(
            "Refusing to reset {}: it resolves to {canonical:?}, which is not \
             valid UTF-8 — check --data-path.",
            app_data_path.display(),
        );
    }
    if canonical.exists() {
        let entries = fs::read_dir(&canonical)?.collect::<Result<Vec<fs::DirEntry>, _>>()?;
        // `take` opens `executor.lock` and would follow a symlink there, creating
        // its target outside the folder: refuse that before the lock-only
        // exception below can skip the evidence check.
        // Inspect the path `take` will open, not a listed name: on a
        // case-insensitive volume `EXECUTOR.LOCK` is that same entry.
        let lock_path = canonical.join(DataFolderLock::FILE_NAME);
        let lock_meta = match fs::symlink_metadata(&lock_path) {
            Ok(meta) => Some(meta),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => None,
            Err(e) => return Err(e.into()),
        };
        if lock_meta
            .as_ref()
            .is_some_and(|m| m.file_type().is_symlink())
        {
            bail!(
                "Refusing to reset {}: {} is a symlink — nothing was removed.",
                app_data_path.display(),
                DataFolderLock::FILE_NAME
            );
        }
        let lock_only = entries.len() == 1
            && lock_meta.is_some()
            && same_entry(&entries[0].path(), &lock_path)?;
        if !entries.is_empty() && !lock_only {
            check_executor_state(&canonical, &entries)?;
        }
    }
    let lock = DataFolderLock::take(&canonical)?;
    // The locked folder must still be the checked target: a component swapped
    // for a symlink between the check and `create_dir_all` would resolve the
    // same canonical spelling elsewhere now — refuse before any removal.
    let locked = canonical.canonicalize()?;
    if locked != canonical || dangerous_reset_target(&locked) {
        bail!(
            "Refusing to reset {}: it resolves to {} under the lock, not to the \
             checked target {} — nothing was removed.",
            app_data_path.display(),
            locked.display(),
            canonical.display()
        );
    }
    // The listing the wipe deletes from is read under the lock: entries created
    // between the evidence check and here are removed too, and an executor that
    // started meanwhile was already refused by `take`.
    // The held lock and the seed are told by identity, whatever spelling lists them (a
    // case-insensitive volume may list the seed in another case).
    let seed = canonical.join(SEED_FILE);
    let listed = fs::read_dir(&canonical)?
        .map(|entry| entry.map(|entry| entry.path()))
        .collect::<Result<Vec<_>, _>>()?;
    let order = wipe_order(
        listed,
        |path| lock.holds_file(path),
        |path| same_entry(path, &seed).unwrap_or(false),
    );
    // The first removal that fails ends the wipe.
    for path in order {
        if fs::symlink_metadata(&path)?.is_dir() {
            fs::remove_dir_all(&path)?;
        } else {
            fs::remove_file(&path)?;
        }
    }
    Ok((lock, canonical))
}

/// What a reset removes, in the order it removes them: every listed entry but the held lock,
/// with the seed last. The seed is the folder's universe stamp, so a wipe cut short leaves the
/// state it did not remove stamped, and the other universe's build still refuses the folder.
fn wipe_order(
    listed: Vec<PathBuf>,
    is_lock: impl Fn(&Path) -> bool,
    is_seed: impl Fn(&Path) -> bool,
) -> Vec<PathBuf> {
    let (seeds, mut rest): (Vec<_>, Vec<_>) = listed
        .into_iter()
        .filter(|path| !is_lock(path))
        .partition(|path| is_seed(path));
    rest.extend(seeds);
    rest
}

/// Whether `a` and `b` name the same directory entry (no symlink followed).
fn same_entry(a: &Path, b: &Path) -> std::io::Result<bool> {
    let (ma, mb) = (fs::symlink_metadata(a)?, fs::symlink_metadata(b)?);
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        Ok(ma.dev() == mb.dev() && ma.ino() == mb.ino())
    }
    #[cfg(not(unix))]
    {
        let _ = (ma, mb);
        Ok(a.canonicalize()? == b.canonicalize()?)
    }
}

/// Writes `contents` as `name` in `app_data_path`, whole or not at all (a temporary file,
/// then one rename). One temporary file per call, created new: two writers at once, in one
/// process or two, never write or rename each other's. A name a dead process left behind is
/// passed over.
fn write_file_atomic(
    app_data_path: &Path,
    name: &str,
    contents: &str,
) -> Result<(), Box<dyn Error>> {
    use std::io::Write;
    let (partial, mut file) = loop {
        let call = ATOMIC_WRITES.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let partial = partial_file(app_data_path, name, call);
        match fs::OpenOptions::new()
            .write(true)
            .create_new(true)
            .open(&partial)
        {
            Ok(file) => break (partial, file),
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => continue,
            Err(e) => return Err(e.into()),
        }
    };
    // Only the file this call created is removed on failure.
    // The handle closes before the rename (Windows renames no open file).
    let written = file.write_all(contents.as_bytes());
    drop(file);
    if let Err(e) = written.and_then(|_| fs::rename(&partial, app_data_path.join(name))) {
        let _ = fs::remove_file(&partial);
        return Err(e.into());
    }
    Ok(())
}

/// The atomic file writes of this process so far: each takes the next number for its
/// temporary file.
static ATOMIC_WRITES: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// The temporary file of this process's atomic write number `call` for `name`.
fn partial_file(app_data_path: &Path, name: &str, call: u64) -> PathBuf {
    app_data_path.join(format!("{name}.{}-{call}.partial", std::process::id()))
}

/// Writes the seed whole or not at all ([`write_file_atomic`]): the seed is the folder's
/// universe stamp, and a write cut short must not leave it unreadable.
fn write_seed_config(app_data_path: &Path, seed_file_data: &str) -> Result<(), Box<dyn Error>> {
    write_file_atomic(app_data_path, SEED_FILE, seed_file_data)?;
    info!("wrote seed file");
    Ok(())
}

const SEED_FILE: &str = "mainnet_seed.seed";

/// Selects the universe this process runs on (`init --universe`, `run --universe`), before any data
/// folder or seed is looked at: the default data folder, the compiled-in seed and every seed check
/// follow it. `None` keeps the build's own universe. Choosing production on a build that is not a
/// production build is allowed, and said loudly on stderr; so is choosing it explicitly at all.
/// A data folder of another universe stays refused: the selection must match the folder.
pub fn select_universe(universe: Option<ad4m_ldk::universe::Universe>) -> Result<(), String> {
    let Some(universe) = universe else {
        return Ok(());
    };
    if let Some(warning) = selection_warning(universe, crate::runtime_service::built_for()) {
        eprintln!("{warning}");
        warn!("{warning}");
    }
    crate::runtime_service::select_universe(universe)
}

/// What to tell the operator when `selected` is chosen on a build of `built`. Production always
/// gets a banner: it is the universe with real agents and real money.
fn selection_warning(
    selected: ad4m_ldk::universe::Universe,
    built: ad4m_ldk::universe::Universe,
) -> Option<String> {
    use ad4m_ldk::universe::Universe;
    match (selected, built) {
        (Universe::Production, Universe::Production) => Some(
            "*** UNIVERSE: PRODUCTION (selected explicitly). Real agents, real identities, \
             real HoloFuel. ***"
                .to_string(),
        ),
        (Universe::Production, built) => Some(format!(
            "*** UNIVERSE: PRODUCTION, selected on a {built} build. This executor joins the \
             production universe with its production identity store and services. ***"
        )),
        (selected, built) if selected != built => Some(format!(
            "Universe: {selected} (selected explicitly; this build defaults to {built})."
        )),
        _ => None,
    }
}

/// The seed to write: the one at `bootstrap_seed`, else the compiled-in seed of the
/// selected universe.
fn read_seed(bootstrap_seed: Option<String>) -> Result<String, Box<dyn Error>> {
    Ok(match bootstrap_seed {
        None => {
            let universe = crate::runtime_service::selected_universe();
            info!("No bootstrap seed supplied: using the compiled-in {universe} seed");
            crate::runtime_service::embedded_seed(universe).to_string()
        }
        Some(seed_path) => fs::read_to_string(PathBuf::from(seed_path))?,
    })
}

/// The universe checks `init` makes before it touches the data folder, without touching it: the
/// seed (the file at `bootstrap_seed`, else this build's) and the folder are this build's
/// universe. For a caller that writes into the folder before `init` runs.
pub fn check_universe(
    app_data_path: &Path,
    bootstrap_seed: Option<&str>,
) -> Result<(), Box<dyn Error>> {
    let seed = read_seed(bootstrap_seed.map(str::to_string))?;
    check_seed_universe(&seed, app_data_path)
}

/// A data folder belongs to one universe. Refuses a seed of another universe than this build's, and
/// a seed over a data folder whose seed file is another universe's (a folder without the field is
/// staging's): the folder holds that universe's agents and store.
fn check_seed_universe(seed: &str, app_data_path: &Path) -> Result<(), Box<dyn Error>> {
    check_seed_text(seed)?;
    check_data_folder_universe(app_data_path)
}

/// Refuses seed text that does not parse or is another universe's than this build's. For a caller
/// that holds the seed's bytes and must know `init` will take them before it deletes anything.
pub fn check_seed_text(seed: &str) -> Result<(), Box<dyn Error>> {
    let new = serde_json::from_str::<BootstrapSeed>(seed)
        .map_err(|e| format!("The bootstrap seed does not parse: {e}"))?;
    check_seed(&new, "the bootstrap seed")?;
    // The runtime hashes the seed to name its universe: a seed that cannot be canonicalised is refused here.
    crate::runtime_service::seed_hash(seed)
        .map_err(|e| format!("The bootstrap seed cannot be hashed: {e}"))?;
    Ok(())
}

/// Refuses a data folder whose seed file is another universe's. A folder without a seed file is
/// new; a seed file that cannot be read, or names no universe, leaves the folder's universe
/// unknown, which is refused too. Only the stamp (`network`) is read: a folder of this universe
/// whose seed an older build wrote passes, and `init` replaces that seed with this build's (`run`
/// checks the full seed it loads). Runs before anything is written, deleted or opened in the folder.
pub fn check_data_folder_universe(app_data_path: &Path) -> Result<(), Box<dyn Error>> {
    let seed_path = app_data_path.join(SEED_FILE);
    let text = match fs::read_to_string(&seed_path) {
        Ok(text) => text,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(()),
        Err(e) => {
            return Err(format!(
                "Cannot read the data folder's {SEED_FILE} ({e}): its universe is unknown"
            )
            .into())
        }
    };
    #[derive(serde::Deserialize)]
    struct Stamp {
        network: ad4m_ldk::universe::Universe,
    }
    let stamp = serde_json::from_str::<Stamp>(&text).map_err(|e| {
        format!("The data folder's {SEED_FILE} does not parse ({e}): its universe is unknown")
    })?;
    check_universe_stamp(stamp.network, "the data folder's mainnet_seed.seed")?;
    Ok(())
}

fn clean_ad4m_data(
    app_data_path: &Path,
    should_clear_state: bool,
    should_clear_everything: bool,
) -> Result<(), Box<dyn Error>> {
    if app_data_path.exists() {
        let binary_path = app_data_path.join("binary");
        let config_path = app_data_path.join("ad4m-host-config.json");
        let holochain_data_path = app_data_path.join("ad4m").join("h");
        let languages_path = app_data_path.join("ad4m").join("languages");

        // Delete all the data which may conflict with the new version
        info!("Deleting binary path");
        if fs::metadata(&binary_path).is_ok() {
            fs::remove_dir_all(binary_path)?;
        }
        info!("Deleting config path");
        if fs::metadata(&config_path).is_ok() {
            fs::remove_file(config_path)?;
        }
        info!("Deleting holochain data path");
        if fs::metadata(&holochain_data_path).is_ok() {
            fs::remove_dir_all(holochain_data_path)?;
        }
        info!("Deleting languages path");
        if fs::metadata(&languages_path).is_ok() {
            fs::remove_dir_all(languages_path)?;
        }

        if should_clear_state {
            let db_path = app_data_path.join("ad4m").join("data").join("db.json");
            let languages_path = app_data_path.join("ad4m").join("languages");
            let perspective_path = app_data_path.join("ad4m").join("perspectives.json");

            info!("Deleting db path");
            if fs::metadata(&db_path).is_ok() {
                fs::remove_file(db_path)?;
            }
            info!("Deleting languages path");
            if fs::metadata(&languages_path).is_ok() {
                fs::remove_dir_all(languages_path)?;
            }
            info!("Deleting perspectives path");
            if fs::metadata(&perspective_path).is_ok() {
                fs::remove_file(perspective_path)?;
            }
        };

        if should_clear_everything {
            let swipl_path = app_data_path.join("swipl");
            if fs::metadata(&swipl_path).is_ok() {
                fs::remove_dir_all(swipl_path)?;
            };
            let ipfs_path = app_data_path.join("ipfs");
            if fs::metadata(&ipfs_path).is_ok() {
                fs::remove_dir_all(ipfs_path)?;
            };
            let ad4m_path = app_data_path.join("ad4m");
            if fs::metadata(&ad4m_path).is_ok() {
                fs::remove_dir_all(ad4m_path)?;
            };
            let binary_path = app_data_path.join("binary");
            if fs::metadata(&binary_path).is_ok() {
                fs::remove_dir_all(binary_path)?;
            };
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    #[test]
    fn choosing_production_is_always_said_loudly() {
        use ad4m_ldk::universe::Universe::*;
        for built in ad4m_ldk::universe::Universe::ALL {
            let warning = super::selection_warning(Production, built).unwrap();
            assert!(warning.contains("PRODUCTION"), "{warning}");
        }
    }

    #[test]
    fn choosing_another_universe_than_the_build_is_said_and_the_own_one_is_quiet() {
        use ad4m_ldk::universe::Universe::*;
        assert!(super::selection_warning(Development, Staging)
            .unwrap()
            .contains("development"));
        assert_eq!(super::selection_warning(Staging, Staging), None);
        assert_eq!(super::selection_warning(Development, Development), None);
    }

    #[test]
    fn no_selection_keeps_the_build_universe() {
        let before = crate::runtime_service::selected_universe();
        super::select_universe(None).unwrap();
        assert_eq!(crate::runtime_service::selected_universe(), before);
    }

    use super::*;
    use crate::runtime_service::built_for;
    use ad4m_ldk::universe::Universe;

    fn seed_of(universe: &str) -> String {
        let mut seed: serde_json::Value = serde_json::from_str(MAINNET_JSON).unwrap();
        seed["network"] = universe.into();
        seed.to_string()
    }

    fn other_universe() -> &'static str {
        match built_for() {
            Universe::Development | Universe::Staging | Universe::Local => "production",
            Universe::Production => "staging",
        }
    }

    /// Every universe but this build's.
    fn other_universes() -> Vec<Universe> {
        Universe::ALL
            .into_iter()
            .filter(|n| *n != built_for())
            .collect()
    }

    /// A seed with a number the seed type does not declare cannot be canonicalised, so startup
    /// refuses it before the runtime service would fail to load it.
    #[test]
    fn a_seed_that_cannot_be_hashed_is_refused() {
        let mut seed: serde_json::Value =
            serde_json::from_str(&seed_of(built_for().as_str())).unwrap();
        seed["futureVersion"] = 1.into();
        let err = check_seed_text(&seed.to_string()).unwrap_err();
        assert!(err.to_string().contains("cannot be hashed"), "{err}");
    }

    /// A build refuses the seed and the data folder of each of the other universes, with the
    /// universe named, and a folder without a seed file or with this build's seed is taken.
    #[test]
    fn a_build_refuses_the_seed_and_folder_of_every_other_universe() {
        assert_eq!(other_universes().len(), Universe::ALL.len() - 1);
        for other in other_universes() {
            let err = check_seed_text(&seed_of(other.as_str())).unwrap_err();
            assert!(err.to_string().contains(other.as_str()), "{err}");
            let dir = tempfile::tempdir().unwrap();
            fs::write(dir.path().join(SEED_FILE), seed_of(other.as_str())).unwrap();
            let err = check_data_folder_universe(dir.path()).unwrap_err();
            assert!(err.to_string().contains(other.as_str()), "{err}");
        }
        let dir = tempfile::tempdir().unwrap();
        check_data_folder_universe(dir.path()).unwrap();
        fs::write(dir.path().join(SEED_FILE), seed_of(built_for().as_str())).unwrap();
        check_data_folder_universe(dir.path()).unwrap();
    }

    fn selected_seed() -> &'static str {
        crate::runtime_service::embedded_seed(crate::runtime_service::selected_universe())
    }

    /// The built-in seed of the selected universe without its Unyt URLs and with another relay:
    /// what an older `init` wrote.
    fn stale_seed() -> String {
        let mut seed: serde_json::Value = serde_json::from_str(selected_seed()).unwrap();
        let obj = seed.as_object_mut().unwrap();
        obj.remove("unytBootstrapUrl");
        obj.remove("unytRelayUrl");
        obj.insert("holochainRelay".into(), "https://old-relay.example".into());
        seed.to_string()
    }

    /// The record `init` writes for a seed of `origin`: `<origin> <seed hash>`.
    fn origin_record(origin: &str, seed_text: &str) -> String {
        format!(
            "{origin} {}",
            crate::runtime_service::seed_hash(seed_text).unwrap()
        )
    }

    #[test]
    fn a_stale_built_in_seed_is_refreshed() {
        let dir = tempfile::tempdir().unwrap();
        let stale = stale_seed();
        fs::write(dir.path().join(SEED_FILE), &stale).unwrap();
        fs::write(
            dir.path().join(SEED_ORIGIN_FILE),
            origin_record("built-in", &stale),
        )
        .unwrap();
        assert!(matches!(
            refresh_stale_seed(dir.path()).unwrap(),
            SeedRefresh::Replaced(_)
        ));
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            selected_seed()
        );
        // The record is bound to the new seed — and proves nothing for the one
        // it replaced.
        let new_hash = crate::runtime_service::seed_hash(selected_seed()).unwrap();
        assert_eq!(
            proven_seed_origin(dir.path(), &new_hash),
            Some(SeedOrigin::BuiltIn)
        );
        assert_eq!(
            proven_seed_origin(
                dir.path(),
                &crate::runtime_service::seed_hash(&stale).unwrap()
            ),
            None
        );
        // A second run finds nothing to do.
        assert!(!matches!(
            refresh_stale_seed(dir.path()).unwrap(),
            SeedRefresh::Replaced(_)
        ));
    }

    /// An `init` that wrote its seed after `run` judged the old one wins, whether it changed the
    /// content or only the owner of the same content.
    #[test]
    fn a_seed_written_after_the_judgement_is_kept() {
        let stale = stale_seed();
        let mut custom: serde_json::Value = serde_json::from_str(&stale).unwrap();
        custom["holochainRelay"] = "https://operator-relay.example".into();
        for written in [custom.to_string(), stale.clone()] {
            let dir = tempfile::tempdir().unwrap();
            fs::write(dir.path().join(SEED_FILE), &written).unwrap();
            fs::write(
                dir.path().join(SEED_ORIGIN_FILE),
                origin_record("operator", &written),
            )
            .unwrap();
            let new_hash = crate::runtime_service::seed_hash(selected_seed()).unwrap();
            assert!(
                !replace_seed_if_unchanged(dir.path(), &stale, selected_seed(), &new_hash).unwrap()
            );
            assert_eq!(
                fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
                written
            );
        }
    }

    /// The refresh's write waits for an `init` that is writing, then sees what it wrote. It holds
    /// however the threads are scheduled: a write that starts late finds the operator's record.
    #[test]
    fn a_refresh_waits_for_a_seed_writer() {
        use std::time::Duration;
        let dir = tempfile::tempdir().unwrap();
        let stale = stale_seed();
        let hash = |seed: &str| crate::runtime_service::seed_hash(seed).unwrap();
        fs::write(dir.path().join(SEED_FILE), &stale).unwrap();
        fs::write(
            dir.path().join(SEED_ORIGIN_FILE),
            origin_record("built-in", &stale),
        )
        .unwrap();
        let writing = lock_seed_writes(dir.path()).unwrap();
        let (answer, answered) = std::sync::mpsc::channel();
        let (folder, judged, new_hash) = (
            dir.path().to_path_buf(),
            stale.clone(),
            hash(selected_seed()),
        );
        std::thread::spawn(move || {
            let replaced = replace_seed_if_unchanged(&folder, &judged, selected_seed(), &new_hash);
            let _ = answer.send(replaced.map_err(|e| e.to_string()));
        });
        assert!(
            answered.recv_timeout(Duration::from_millis(300)).is_err(),
            "nothing is written while another writer holds the lock"
        );
        write_seed_origin(dir.path(), SeedOrigin::Operator, &hash(&stale)).unwrap();
        drop(writing);
        // Bounded: a lock that is never released fails the test instead of hanging it.
        assert_eq!(
            answered.recv_timeout(Duration::from_secs(30)),
            Ok(Ok(false))
        );
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            stale
        );
    }

    #[test]
    fn an_operator_seed_is_kept() {
        let dir = tempfile::tempdir().unwrap();
        let stale = stale_seed();
        fs::write(dir.path().join(SEED_FILE), &stale).unwrap();
        fs::write(
            dir.path().join(SEED_ORIGIN_FILE),
            origin_record("operator", &stale),
        )
        .unwrap();
        assert!(!matches!(
            refresh_stale_seed(dir.path()).unwrap(),
            SeedRefresh::Replaced(_)
        ));
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            stale
        );
    }

    /// A folder an older `init` wrote has no origin record. Its seed may be an
    /// operator's — one that kept every bundled language and changed only
    /// service fields is indistinguishable from a stale built-in copy — so it
    /// is never replaced, in every universe.
    #[test]
    fn an_unrecorded_seed_is_kept() {
        let mut custom: serde_json::Value = serde_json::from_str(&stale_seed()).unwrap();
        custom["agentLanguage"] = "QmOperatorAgentLanguage".into();
        for seed in [stale_seed(), custom.to_string()] {
            let dir = tempfile::tempdir().unwrap();
            fs::write(dir.path().join(SEED_FILE), &seed).unwrap();
            let outcome = refresh_stale_seed(dir.path()).unwrap();
            assert!(matches!(outcome, SeedRefresh::Kept(_)), "{outcome:?}");
            assert!(
                matches!(&outcome, SeedRefresh::Kept(text) if text.contains("ad4m-executor init"))
            );
            assert_eq!(
                fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
                seed
            );
            assert!(!dir.path().join(SEED_ORIGIN_FILE).exists());
        }
    }

    /// A record bound to another seed proves nothing for the one in the folder. An older
    /// executor's `init --bootstrap-seed`, stopped between its two writes, left the operator's
    /// seed beside the record of the built-in seed it replaced; the operator's seed is kept.
    #[test]
    fn a_record_written_for_another_seed_proves_nothing() {
        let dir = tempfile::tempdir().unwrap();
        let operator_seed = stale_seed();
        fs::write(dir.path().join(SEED_FILE), &operator_seed).unwrap();
        fs::write(
            dir.path().join(SEED_ORIGIN_FILE),
            origin_record("built-in", selected_seed()),
        )
        .unwrap();
        assert!(!matches!(
            refresh_stale_seed(dir.path()).unwrap(),
            SeedRefresh::Replaced(_)
        ));
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            operator_seed
        );
        // The other boundary the same way: the record committed for a seed
        // that never landed keeps the folder's old seed protected.
        let dir = tempfile::tempdir().unwrap();
        let old_seed = stale_seed();
        fs::write(dir.path().join(SEED_FILE), &old_seed).unwrap();
        fs::write(
            dir.path().join(SEED_ORIGIN_FILE),
            origin_record("built-in", selected_seed()),
        )
        .unwrap();
        assert!(!matches!(
            refresh_stale_seed(dir.path()).unwrap(),
            SeedRefresh::Replaced(_)
        ));
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            old_seed
        );
    }

    /// A record cut short — empty, truncated, or in a form this build does not
    /// write — is no provenance: the seed is kept.
    #[test]
    fn a_partial_or_unknown_record_proves_nothing() {
        for record in [
            "",
            "built-in",
            "operator",
            "built-in sha256:0",
            "built-in\tsha256:0",
        ] {
            let dir = tempfile::tempdir().unwrap();
            let stale = stale_seed();
            fs::write(dir.path().join(SEED_FILE), &stale).unwrap();
            fs::write(dir.path().join(SEED_ORIGIN_FILE), record).unwrap();
            assert!(
                !matches!(
                    refresh_stale_seed(dir.path()).unwrap(),
                    SeedRefresh::Replaced(_)
                ),
                "{record:?}"
            );
            assert_eq!(
                fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
                stale
            );
        }
    }

    /// `init`'s record proves the seed it wrote: `built-in <hash>` for the
    /// embedded seed, `operator <hash>` for `--bootstrap-seed`.
    #[test]
    fn init_binds_the_record_to_the_seed_it_writes() {
        let dir = tempfile::tempdir().unwrap();
        init(Some(dir.path().to_string_lossy().into_owned()), None).unwrap();
        let hash = crate::runtime_service::seed_hash(MAINNET_JSON).unwrap();
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_ORIGIN_FILE)).unwrap(),
            format!("built-in {hash}")
        );
        assert_eq!(
            proven_seed_origin(dir.path(), &hash),
            Some(SeedOrigin::BuiltIn)
        );

        let dir = tempfile::tempdir().unwrap();
        let operator_seed = stale_seed();
        let seed_path = dir.path().join("operator.seed");
        fs::write(&seed_path, &operator_seed).unwrap();
        init(
            Some(dir.path().to_string_lossy().into_owned()),
            Some(seed_path.to_string_lossy().into_owned()),
        )
        .unwrap();
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            operator_seed
        );
        let hash = crate::runtime_service::seed_hash(&operator_seed).unwrap();
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_ORIGIN_FILE)).unwrap(),
            format!("operator {hash}")
        );
    }

    #[test]
    fn a_seed_of_another_universe_is_not_refreshed_and_still_refused() {
        for other in other_universes() {
            let dir = tempfile::tempdir().unwrap();
            let seed = seed_of(other.as_str());
            fs::write(dir.path().join(SEED_FILE), &seed).unwrap();
            fs::write(
                dir.path().join(SEED_ORIGIN_FILE),
                origin_record("built-in", &seed),
            )
            .unwrap();
            assert!(!matches!(
                refresh_stale_seed(dir.path()).unwrap(),
                SeedRefresh::Replaced(_)
            ));
            assert_eq!(
                fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
                seed
            );
            assert!(check_data_folder_universe(dir.path()).is_err());
        }
    }

    /// A folder whose seed has no `universe` does not parse: its universe is unknown, so every
    /// build refuses it.
    #[test]
    fn a_data_folder_seed_without_a_universe_is_refused() {
        let mut seed: serde_json::Value = serde_json::from_str(MAINNET_JSON).unwrap();
        seed.as_object_mut().unwrap().remove("network");
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(SEED_FILE), seed.to_string()).unwrap();
        assert!(check_data_folder_universe(dir.path()).is_err());
    }

    /// A data folder with state `init`'s cleanup deletes, a last-seen version old enough to
    /// trigger it, and `seed_text` as its seed file (none when `None`).
    fn folder_with_old_state(seed_text: Option<&str>) -> tempfile::TempDir {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path();
        fs::write(root.join("last-seen-version"), "0.0.1").unwrap();
        fs::create_dir_all(root.join("binary")).unwrap();
        fs::write(root.join("binary").join("holochain"), "bin").unwrap();
        fs::write(root.join("ad4m-host-config.json"), "{}").unwrap();
        fs::create_dir_all(root.join("ad4m").join("h")).unwrap();
        fs::write(root.join("ad4m").join("h").join("conductor"), "state").unwrap();
        fs::create_dir_all(root.join("ad4m").join("languages")).unwrap();
        if let Some(text) = seed_text {
            fs::write(root.join(SEED_FILE), text).unwrap();
        }
        dir
    }

    fn assert_untouched(dir: &Path, seed_text: Option<&str>) {
        assert_eq!(
            fs::read_to_string(dir.join("last-seen-version")).unwrap(),
            "0.0.1"
        );
        assert!(dir.join("binary").join("holochain").exists());
        assert!(dir.join("ad4m-host-config.json").exists());
        assert!(dir.join("ad4m").join("h").join("conductor").exists());
        assert!(dir.join("ad4m").join("languages").exists());
        assert_eq!(
            fs::read_to_string(dir.join(SEED_FILE)).ok().as_deref(),
            seed_text
        );
    }

    #[test]
    fn init_writes_its_own_seed() {
        let dir = tempfile::tempdir().unwrap();
        init(Some(dir.path().to_string_lossy().into_owned()), None).unwrap();
        let written = fs::read_to_string(dir.path().join(SEED_FILE)).unwrap();
        assert_eq!(written, MAINNET_JSON);
        let seed: BootstrapSeed = serde_json::from_str(&written).unwrap();
        assert_eq!(
            seed.universe,
            built_for(),
            "a new folder records its universe"
        );
    }

    /// A folder of this universe whose seed an older build wrote (the fields of that time only)
    /// is taken, and `init` replaces its seed with this build's.
    #[test]
    fn init_replaces_an_older_seed_of_its_own_universe() {
        let mut old: serde_json::Value = serde_json::from_str(MAINNET_JSON).unwrap();
        let fields = old.as_object_mut().unwrap();
        for added_later in [
            "fileStorageLanguage",
            "holochainBootstrap",
            "holochainRelay",
            "hostingIndex",
            "linkServer",
            "bootstrapStoreGateway",
            "unytTrustedSigners",
        ] {
            fields.remove(added_later);
        }
        let old = old.to_string();
        assert!(serde_json::from_str::<BootstrapSeed>(&old).is_err());
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(SEED_FILE), &old).unwrap();
        init(Some(dir.path().to_string_lossy().into_owned()), None).unwrap();
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            MAINNET_JSON
        );
    }

    /// The seed write replaces the stamp whole and leaves no temporary file.
    #[test]
    fn the_seed_write_replaces_the_seed_and_leaves_no_temporary_file() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join(SEED_FILE), "old").unwrap();
        write_seed_config(dir.path(), MAINNET_JSON).unwrap();
        let names: Vec<_> = fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(names, vec![std::ffi::OsString::from(SEED_FILE)]);
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            MAINNET_JSON
        );
    }

    /// Seed writes at once in one process all succeed, and the seed is one of them, whole.
    #[test]
    fn seed_writes_at_once_each_succeed_and_leave_one_whole_seed() {
        let dir = tempfile::tempdir().unwrap();
        let texts: Vec<String> = (0..8).map(|i| format!("{{\"n\": {i}}}")).collect();
        std::thread::scope(|scope| {
            for text in &texts {
                let path = dir.path();
                scope.spawn(move || write_seed_config(path, text).unwrap());
            }
        });
        let names: Vec<_> = fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(names, vec![std::ffi::OsString::from(SEED_FILE)]);
        let seed = fs::read_to_string(dir.path().join(SEED_FILE)).unwrap();
        assert!(texts.contains(&seed), "{seed}");
    }

    /// A temporary file a dead process left under this process's next names is passed over and
    /// left as it is: the write takes a name of its own and succeeds.
    #[test]
    fn a_seed_write_passes_over_a_leftover_temporary_file() {
        let dir = tempfile::tempdir().unwrap();
        let next = ATOMIC_WRITES.load(std::sync::atomic::Ordering::Relaxed);
        let leftovers: Vec<_> = (next..next + 4)
            .map(|n| partial_file(dir.path(), SEED_FILE, n))
            .collect();
        for leftover in &leftovers {
            fs::write(leftover, "left").unwrap();
        }
        write_seed_config(dir.path(), MAINNET_JSON).unwrap();
        assert_eq!(
            fs::read_to_string(dir.path().join(SEED_FILE)).unwrap(),
            MAINNET_JSON
        );
        for leftover in &leftovers {
            assert_eq!(fs::read_to_string(leftover).unwrap(), "left");
        }
    }

    /// A reset removes the seed last, found by identity in whatever place and spelling the listing
    /// gives it, and never the held lock: a wipe that stops at a failed removal leaves the seed
    /// beside the state it did not remove.
    #[test]
    fn a_reset_removes_the_seed_last_and_never_the_lock() {
        let path = |name: &str| PathBuf::from("/f").join(name);
        let is_lock = |p: &Path| p == path("executor.lock");
        // `MAINNET_SEED.SEED`: the seed as a case-insensitive volume may list it.
        let is_seed = |p: &Path| p == path("MAINNET_SEED.SEED");
        for listed in [
            [
                "MAINNET_SEED.SEED",
                "ad4m_db.sqlite",
                "executor.lock",
                "ad4m",
            ],
            [
                "ad4m",
                "executor.lock",
                "MAINNET_SEED.SEED",
                "ad4m_db.sqlite",
            ],
            [
                "executor.lock",
                "ad4m_db.sqlite",
                "ad4m",
                "MAINNET_SEED.SEED",
            ],
        ] {
            let order = wipe_order(listed.iter().map(|n| path(n)).collect(), is_lock, is_seed);
            assert_eq!(order.len(), 3, "{listed:?}");
            assert_eq!(order.last(), Some(&path("MAINNET_SEED.SEED")), "{listed:?}");
            assert!(!order.contains(&path("executor.lock")), "{listed:?}");
        }
    }

    #[test]
    fn init_refuses_a_seed_of_another_universe_before_touching_the_folder() {
        let dir = folder_with_old_state(None);
        let foreign = dir.path().join("foreign.json");
        fs::write(&foreign, seed_of(other_universe())).unwrap();
        let err = init(
            Some(dir.path().to_string_lossy().into_owned()),
            Some(foreign.to_string_lossy().into_owned()),
        )
        .unwrap_err()
        .to_string();
        assert!(err.contains("Refusing to mix universe data"), "{err}");
        assert_untouched(dir.path(), None);
    }

    #[test]
    fn init_refuses_a_data_folder_of_another_universe_and_keeps_its_state() {
        let foreign_seed = seed_of(other_universe());
        let dir = folder_with_old_state(Some(&foreign_seed));
        let err = init(Some(dir.path().to_string_lossy().into_owned()), None)
            .unwrap_err()
            .to_string();
        assert!(err.contains("data folder"), "{err}");
        assert_untouched(dir.path(), Some(&foreign_seed));
    }

    #[test]
    fn init_refuses_a_data_folder_whose_universe_stamp_is_unreadable() {
        let dir = folder_with_old_state(Some("{ not json"));
        let err = init(Some(dir.path().to_string_lossy().into_owned()), None)
            .unwrap_err()
            .to_string();
        assert!(err.contains("universe is unknown"), "{err}");
        assert_untouched(dir.path(), Some("{ not json"));
    }

    #[test]
    fn the_run_check_refuses_another_universes_or_an_unreadable_folder() {
        let dir = tempfile::tempdir().unwrap();
        assert!(check_data_folder_universe(dir.path()).is_ok());
        fs::write(dir.path().join(SEED_FILE), MAINNET_JSON).unwrap();
        assert!(check_data_folder_universe(dir.path()).is_ok());
        fs::write(dir.path().join(SEED_FILE), seed_of(other_universe())).unwrap();
        assert!(check_data_folder_universe(dir.path()).is_err());
        fs::write(dir.path().join(SEED_FILE), "").unwrap();
        assert!(check_data_folder_universe(dir.path()).is_err());
    }

    use crate::exit::{exit_code_of, ExitReason};

    /// The state `init` + `run` + `agent.generate` leave in a data folder.
    fn used_data_folder(dir: &Path) {
        fs::create_dir_all(dir.join("ad4m").join("h").join("c")).unwrap();
        fs::create_dir_all(dir.join("ad4m").join("h").join("d")).unwrap();
        fs::create_dir_all(dir.join("ad4m").join("languages")).unwrap();
        fs::create_dir_all(dir.join("perspectives").join("a-uuid")).unwrap();
        fs::create_dir_all(dir.join("local-ai")).unwrap();
        fs::write(dir.join("ad4m").join("agent.json"), "{}").unwrap();
        fs::write(dir.join("ad4m").join("agentProfile.json"), "{}").unwrap();
        fs::write(dir.join("ad4m_db.sqlite"), "db").unwrap();
        fs::write(dir.join("ad4m_db.sqlite-wal"), "wal").unwrap();
        fs::write(dir.join("mainnet_seed.seed"), "{}").unwrap();
        fs::write(dir.join("last-seen-version"), "0.0.0").unwrap();
        fs::write(dir.join("executor-port"), "12000").unwrap();
        fs::write(dir.join("launcher-state.json"), "{}").unwrap();
        fs::write(dir.join("ad4m.log"), "log").unwrap();
        fs::write(dir.join(DataFolderLock::FILE_NAME), "").unwrap();
    }

    /// A reset empties the folder `run` used — agent, database, perspectives,
    /// conductor, seed — and `init` then repopulates it, so `run` starts with no
    /// agent and `agent.generate` makes a new DID.
    #[test]
    fn reset_empties_a_used_data_folder_and_init_repopulates_it() {
        let dir = tempfile::tempdir().unwrap();
        used_data_folder(dir.path());
        let (_guard, _target) = reset_data_folder(dir.path()).unwrap();
        let rest: Vec<_> = fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(
            rest,
            vec![std::ffi::OsString::from(DataFolderLock::FILE_NAME)],
            "only the lock file stays"
        );
        init(Some(dir.path().to_string_lossy().into_owned()), None).unwrap();
        assert!(dir.path().join("last-seen-version").exists());
        assert!(dir.path().join("mainnet_seed.seed").exists());
    }

    /// A non-empty folder with no executor-state marker is not emptied: a mistyped
    /// `--data-path` must not delete it.
    #[test]
    fn reset_refuses_a_folder_without_executor_state() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join("notes.txt"), "mine").unwrap();
        let err = reset_data_folder(dir.path()).err().unwrap().to_string();
        assert!(
            err.contains("does not look like an executor's data folder"),
            "{err}"
        );
        assert!(dir.path().join("notes.txt").exists());
    }

    /// A parent directory that merely contains a folder named `ad4m` is not the
    /// executor's data folder: a projects directory holding the AD4M checkout,
    /// and a config parent holding the CLI's `ad4m/` session directory, are
    /// refused with every sibling kept.
    #[test]
    fn reset_refuses_a_parent_with_an_ad4m_child() {
        // A checkout-like child: a directory named `ad4m` is no evidence.
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir_all(dir.path().join("ad4m").join("src")).unwrap();
        fs::create_dir_all(dir.path().join("other-project")).unwrap();
        fs::write(dir.path().join("notes.txt"), "mine").unwrap();
        let err = reset_data_folder(dir.path()).err().unwrap().to_string();
        assert!(
            err.contains("does not look like an executor's data folder"),
            "{err}"
        );
        assert!(dir.path().join("ad4m/src").exists());
        assert!(dir.path().join("notes.txt").exists());

        // A config-parent-like child: `ad4m/hosting-session.json` beside
        // unrelated application directories.
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir_all(dir.path().join("ad4m")).unwrap();
        fs::write(dir.path().join("ad4m/hosting-session.json"), "{}").unwrap();
        fs::create_dir_all(dir.path().join("other-app")).unwrap();
        fs::write(dir.path().join("other-app/config.toml"), "k = 1").unwrap();
        let err = reset_data_folder(dir.path()).err().unwrap().to_string();
        assert!(
            err.contains("does not look like an executor's data folder"),
            "{err}"
        );
        assert!(dir.path().join("ad4m/hosting-session.json").exists());
        assert!(dir.path().join("other-app/config.toml").exists());
    }

    /// One weak file is no evidence: a lone `ad4m.log` does not prove the
    /// folder is the executor's own.
    #[test]
    fn reset_refuses_a_single_weak_marker() {
        for marker in ["ad4m.log", "last-seen-version"] {
            let dir = tempfile::tempdir().unwrap();
            fs::write(dir.path().join(marker), "{}").unwrap();
            fs::write(dir.path().join("notes.txt"), "mine").unwrap();
            let err = reset_data_folder(dir.path()).err().unwrap().to_string();
            assert!(
                err.contains("does not look like an executor's data folder"),
                "{marker}: {err}"
            );
            assert!(dir.path().join("notes.txt").exists(), "{marker}");
        }
    }

    /// A marker name held by a symlink is refused outright: an executor writes
    /// only regular files into its data folder.
    #[cfg(unix)]
    #[test]
    fn reset_refuses_a_symlinked_marker() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join("ad4m_db.sqlite"), "db").unwrap();
        fs::write(dir.path().join("last-seen-version"), "0.0.0").unwrap();
        let target = tempfile::tempdir().unwrap();
        fs::write(target.path().join("elsewhere"), "untouched").unwrap();
        std::os::unix::fs::symlink(
            target.path().join("elsewhere"),
            dir.path().join("mainnet_seed.seed"),
        )
        .unwrap();
        let err = reset_data_folder(dir.path()).err().unwrap().to_string();
        assert!(err.contains("is a symlink"), "{err}");
        assert_eq!(
            fs::read_to_string(target.path().join("elsewhere")).unwrap(),
            "untouched"
        );
        assert!(dir.path().join("ad4m_db.sqlite").exists());
    }

    /// A lock-only folder whose `executor.lock` is a (dangling) symlink is
    /// refused: `take` would otherwise create the link's target outside the
    /// folder. A regular lock-only folder is still accepted.
    #[cfg(unix)]
    #[test]
    fn reset_refuses_a_symlinked_lock_file() {
        let dir = tempfile::tempdir().unwrap();
        let outside = tempfile::tempdir().unwrap();
        let target = outside.path().join("created-by-take");
        std::os::unix::fs::symlink(&target, dir.path().join(DataFolderLock::FILE_NAME)).unwrap();
        let err = reset_data_folder(dir.path()).err().unwrap().to_string();
        assert!(err.contains("is a symlink"), "{err}");
        assert!(!target.exists(), "take followed the symlink");

        let regular = tempfile::tempdir().unwrap();
        fs::write(regular.path().join(DataFolderLock::FILE_NAME), "").unwrap();
        assert!(reset_data_folder(regular.path()).is_ok());
    }

    /// `canonical_through_existing` resolves a missing tail through its
    /// nearest canonical existing ancestor — a symlinked ancestor lands the
    /// tail on its real directory — and refuses a `..` in the missing tail:
    /// that spelling could resolve elsewhere once the gap is created.
    #[test]
    fn canonical_through_existing_resolves_a_missing_tail() {
        let dir = tempfile::tempdir().unwrap();
        let real = dir.path().join("real");
        fs::create_dir(&real).unwrap();
        let canonical_real = real.canonicalize().unwrap();
        assert_eq!(
            canonical_through_existing(&real.join("missing").join("deep")).unwrap(),
            canonical_real.join("missing").join("deep")
        );
        assert_eq!(
            canonical_through_existing(&real).unwrap(),
            canonical_real,
            "an existing path canonicalizes directly"
        );
        #[cfg(unix)]
        {
            let link = dir.path().join("link");
            std::os::unix::fs::symlink(&real, &link).unwrap();
            assert_eq!(
                canonical_through_existing(&link.join("missing")).unwrap(),
                canonical_real.join("missing"),
                "a symlinked ancestor resolves to its real directory"
            );
        }
        let err = canonical_through_existing(&dir.path().join("missing").join("..").join("x"))
            .err()
            .unwrap()
            .to_string();
        assert!(err.contains("`..`"), "{err}");
    }

    /// The wipe keeps the held lock by identity, not by its listed name: an
    /// alias that names the same file (a hard link here; on a case-insensitive
    /// volume, another spelling) is not removed out from under the lock.
    #[cfg(unix)]
    #[test]
    fn reset_keeps_the_held_lock_under_another_name() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join("ad4m_db.sqlite"), "db").unwrap();
        fs::write(dir.path().join("last-seen-version"), "0.0.0").unwrap();
        fs::write(dir.path().join(DataFolderLock::FILE_NAME), "").unwrap();
        fs::hard_link(
            dir.path().join(DataFolderLock::FILE_NAME),
            dir.path().join("lock-alias"),
        )
        .unwrap();
        let (lock, target) = reset_data_folder(dir.path()).unwrap();
        assert!(target.join("lock-alias").exists());
        assert!(lock.holds_file(&target.join("lock-alias")));
        assert!(!target.join("ad4m_db.sqlite").exists());
    }

    /// The canonical target must not be a dangerous parent: the system temp dir
    /// and the filesystem root are refused before anything is written (a
    /// refusal drops no `executor.lock` into the folder either).
    #[test]
    fn reset_refuses_dangerous_targets() {
        let temp = std::env::temp_dir();
        let had_lock = temp.join(DataFolderLock::FILE_NAME).exists();
        let err = reset_data_folder(&temp).err().unwrap().to_string();
        assert!(err.contains("must never empty"), "{err}");
        assert_eq!(
            temp.join(DataFolderLock::FILE_NAME).exists(),
            had_lock,
            "a refused folder keeps no trace"
        );
        if Path::new("/").exists() {
            let err = reset_data_folder(Path::new("/")).err().unwrap().to_string();
            assert!(err.contains("must never empty"), "{err}");
        }
    }

    /// The returned guard is the folder's lock: a competing executor start is
    /// refused while the reset and the `init` after it run.
    #[test]
    fn reset_holds_the_lock_for_the_caller() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join("ad4m_db.sqlite"), "db").unwrap();
        let (guard, _target) = reset_data_folder(dir.path()).unwrap();
        let err = DataFolderLock::take(dir.path())
            .err()
            .expect("a competing take must be refused while the guard is held");
        assert_eq!(exit_code_of(&err), ExitReason::DataFolderBusy.code());
        drop(guard);
        DataFolderLock::take(dir.path()).expect("free again once the guard is dropped");
    }

    /// While an executor holds the folder's lock, a reset is refused (79) and the
    /// folder keeps its state.
    #[test]
    fn reset_refuses_while_an_executor_holds_the_folder() {
        let dir = tempfile::tempdir().unwrap();
        fs::create_dir_all(dir.path().join("ad4m")).unwrap();
        fs::write(dir.path().join("ad4m_db.sqlite"), "db").unwrap();
        let _held = DataFolderLock::take(dir.path()).unwrap();
        let err = reset_data_folder(dir.path()).err().unwrap();
        assert_eq!(exit_code_of(&err), ExitReason::DataFolderBusy.code());
        assert!(dir.path().join("ad4m").exists());
        assert!(dir.path().join("ad4m_db.sqlite").exists());
    }

    /// Unlike a refusal before the lock step, one at it leaves `executor.lock`
    /// in the folder — the running executor's own, which must stay.
    #[test]
    fn reset_refused_on_a_busy_folder_keeps_the_executors_lock_file() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join("ad4m_db.sqlite"), "db").unwrap();
        let _held = DataFolderLock::take(dir.path()).unwrap();
        let err = reset_data_folder(dir.path()).err().unwrap();
        assert_eq!(exit_code_of(&err), ExitReason::DataFolderBusy.code());
        assert!(
            dir.path().join(DataFolderLock::FILE_NAME).exists(),
            "the running executor's lock file is no trace of this refusal"
        );
    }

    /// Nothing to reset is not an error: an empty folder, a missing folder and a
    /// folder holding only `executor.lock` all succeed and hand back the lock.
    #[test]
    fn reset_accepts_an_empty_or_missing_folder() {
        let dir = tempfile::tempdir().unwrap();
        reset_data_folder(dir.path()).unwrap();
        reset_data_folder(&dir.path().join("not-there")).unwrap();
        // A missing tail of several components: the nearest existing ancestor
        // resolves the target, and the wipe creates and locks exactly it.
        let nested = dir.path().join("a").join("b");
        reset_data_folder(&nested).unwrap();
        assert!(nested.join(DataFolderLock::FILE_NAME).exists());
        // Only `executor.lock` (e.g. an already wiped folder): the guard still
        // comes back, so `init` runs under it.
        let wiped = tempfile::tempdir().unwrap();
        fs::write(wiped.path().join(DataFolderLock::FILE_NAME), "").unwrap();
        let (guard, _target) = reset_data_folder(wiped.path()).unwrap();
        let err = DataFolderLock::take(wiped.path())
            .err()
            .expect("a competing take must be refused while the guard is held");
        assert_eq!(exit_code_of(&err), ExitReason::DataFolderBusy.code());
        drop(guard);
    }

    /// A `..` in a spelling that does not exist yet is refused before
    /// `create_dir_all` could change what it resolves to: `<dir>/missing/..`
    /// is missing today, but once `missing` is made it names `<dir>` itself —
    /// the existing parent's contents must survive untouched, with no
    /// `executor.lock` dropped anywhere. An `existing` path keeps working
    /// through `..`: it already resolves to its canonical target.
    #[test]
    fn reset_refuses_a_missing_target_with_parent_traversal() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join("keep.txt"), "mine").unwrap();

        let target = dir.path().join("missing").join("..");
        let err = reset_data_folder(&target).err().unwrap().to_string();
        assert!(err.contains("`..`"), "{err}");
        assert!(dir.path().join("keep.txt").exists());
        assert!(!dir.path().join("missing").exists(), "nothing was created");
        assert!(!dir.path().join(DataFolderLock::FILE_NAME).exists());

        // Deeper traversals refuse the same way.
        let target = dir
            .path()
            .join("missing")
            .join("deeper")
            .join("..")
            .join("..");
        assert!(reset_data_folder(&target).is_err());
        assert!(dir.path().join("keep.txt").exists());

        // An existing folder named through `..` resolves now: allowed, and the
        // wipe runs on the canonical target, which is also handed back — the
        // `used/../used` spelling names a `..` the wipe has since removed.
        let used = dir.path().join("used");
        fs::create_dir(&used).unwrap();
        fs::write(used.join("ad4m_db.sqlite"), "db").unwrap();
        fs::write(used.join("extra.txt"), "x").unwrap();
        let (_guard, target) =
            reset_data_folder(&dir.path().join("used").join("..").join("used")).unwrap();
        assert_eq!(target, used.canonicalize().unwrap());
        assert!(!used.join("ad4m_db.sqlite").exists());
        assert!(!used.join("extra.txt").exists());
        assert!(used.join(DataFolderLock::FILE_NAME).exists());
    }

    /// A canonical target that is not valid UTF-8 is refused before the wipe:
    /// the `init` after it takes the folder as a `String`, and a lossy
    /// conversion would make it populate a sibling directory instead.
    /// (Unix-only: a non-UTF-8 name needs `OsStr::from_bytes`.)
    #[cfg(unix)]
    #[test]
    fn reset_refuses_a_non_utf8_target() {
        use std::os::unix::ffi::OsStrExt;
        let dir = tempfile::tempdir().unwrap();
        let weird = dir.path().join(std::ffi::OsStr::from_bytes(b"data-\xff"));
        fs::create_dir(&weird).unwrap();
        fs::write(weird.join("ad4m_db.sqlite"), "db").unwrap();
        let err = reset_data_folder(&weird).err().unwrap().to_string();
        assert!(err.contains("UTF-8"), "{err}");
        assert!(weird.join("ad4m_db.sqlite").exists(), "nothing was wiped");
        assert!(
            !weird.join(DataFolderLock::FILE_NAME).exists(),
            "a refused folder keeps no trace"
        );
    }
}
