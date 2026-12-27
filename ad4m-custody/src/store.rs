//! Where a custody item rests: the macOS keychain, the Linux Secret Service, or a file in the data
//! folder — where Linux has no Secret Service, and where a macOS build lacks the keychain
//! entitlement. One item per identity, named `coasys.identity/<scid>`. No Windows: the desktop app
//! does not ship there.
//!
//! The place is decided per item, never for the whole process ([`PlacedStore`]): the custody folder
//! is shared by every account on this computer, so one identity's key can be sealed in a file
//! (made by a build that could not use the keychain) while another's is in the keychain, and both
//! stay usable. An item is used wherever it already is; a new item goes to the platform's store
//! when this build and session can use one, else to the file. Nothing moves on its own.
//!
//! A store keeps bytes; it does not know what they are. In the Secret Service and in a file they
//! are already sealed under the passphrase ([`crate::seal`]); the keychain item's access control is
//! the unlock, so the keychain store is the one that may hold the item as it is
//! ([`StoreKind::unlocks_itself`]).

use std::path::PathBuf;
use std::sync::{Arc, Mutex};

use ad4m_identity_client::{StageToken, VaultError};
use zeroize::Zeroizing;

use crate::host::{secret_namespace, Universe};

/// What an item kept as it is ([`StoreKind::unlocks_itself`]) carries beside its bytes as public
/// attributes, written in the same store operation as the bytes: its master index, and for a
/// staged key the token of the flow that staged it. Neither is secret; both are read with no
/// unlock. A sealed item carries the same in its own authenticated header
/// ([`crate::seal::sealed_index`], [`crate::seal::sealed_owner`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ItemTag {
    pub index: u32,
    pub owner: Option<StageToken>,
}

/// The prefix of the comment a keychain item kept with its [`ItemTag`] carries.
#[cfg_attr(not(any(target_os = "macos", test)), allow(dead_code))]
const INDEX_COMMENT: &str = "coasys-master-index:";
/// Between the index and the owner token in that comment.
#[cfg_attr(not(any(target_os = "macos", test)), allow(dead_code))]
const OWNER_COMMENT: &str = ";owner:";

/// The keychain comment (`kSecAttrComment`) that carries `tag`: `coasys-master-index:<n>`, and
/// `;owner:<32 hex digits>` after it for a staged key. One attribute, so it is written in the
/// same `SecItemAdd` as the key.
#[cfg_attr(not(any(target_os = "macos", test)), allow(dead_code))]
fn tag_comment(tag: &ItemTag) -> String {
    let mut comment = format!("{INDEX_COMMENT}{}", tag.index);
    if let Some(owner) = tag.owner {
        comment.push_str(OWNER_COMMENT);
        for byte in owner.0 {
            comment.push_str(&format!("{byte:02x}"));
        }
    }
    comment
}

/// The [`ItemTag`] a keychain comment carries. `None` when it carries no index (an item kept
/// before the index was); an owner that does not read as a token is no owner, so the key is
/// one only a discard naming no owner forgets.
#[cfg_attr(not(any(target_os = "macos", test)), allow(dead_code))]
fn comment_tag(comment: &str) -> Option<ItemTag> {
    let rest = comment.strip_prefix(INDEX_COMMENT)?;
    let (index, owner) = match rest.split_once(OWNER_COMMENT) {
        Some((index, owner)) => (index, Some(owner)),
        None => (rest, None),
    };
    let owner = owner.and_then(|hex| {
        let mut token = [0u8; 16];
        if hex.len() != 32 || !hex.is_ascii() {
            return None;
        }
        for (at, byte) in token.iter_mut().enumerate() {
            *byte = u8::from_str_radix(&hex[2 * at..2 * at + 2], 16).ok()?;
        }
        Some(StageToken(token))
    });
    Some(ItemTag {
        index: index.parse().ok()?,
        owner,
    })
}

/// Which kind of store holds an item, and so how the person unlocks it. Asked per item
/// ([`SecretStore::kind_of`]): two identities on one computer can rest in different kinds.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StoreKind {
    /// macOS: a keychain item behind `.userPresence` — Touch ID or the login password.
    Keychain,
    /// Linux: the Secret Service, holding the item sealed under a passphrase.
    SecretService,
    /// Linux without a Secret Service, or macOS without the keychain entitlement: a 0600 file
    /// holding the sealed item.
    File,
    /// Tests.
    Memory,
}

impl StoreKind {
    /// The OS asks for the unlock itself, so the item is not sealed under a passphrase.
    pub fn unlocks_itself(self) -> bool {
        matches!(self, StoreKind::Keychain)
    }
}

/// Bytes kept by name.
pub trait SecretStore: Send + Sync {
    /// The kind a new item is kept in.
    fn kind(&self) -> StoreKind;
    /// The kind the item under `name` is kept in — where it is now, or, when it is not kept
    /// anywhere yet, where it would go ([`SecretStore::kind`]). Asks whether it exists, never reads
    /// it. An error is an error: it never means the item is absent.
    fn kind_of(&self, name: &str) -> Result<StoreKind, VaultError>;
    fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError>;
    /// Keeps `bytes` under `name` only when no item is kept there: create if absent, never
    /// replace. For an item that is not secret (a vault id, [`vault_id_name`]), read back with no
    /// unlock and no prompt; the keychain writes it with no access control.
    ///
    /// `true` when this claim made the item, `false` when another item was there first or won
    /// the claim, which stays as it is. The store decides the winner, never the caller: two
    /// claimants that do not share a lock (two custody folders over one platform store) both read
    /// "absent", and at most one of them gets `true`. A caller reads the item back after the
    /// claim to learn what is kept.
    ///
    /// No default: a get, then a put, is not a claim, and a store that cannot make one must say
    /// how it decides.
    fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError>;
    fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError>;
    /// [`get`](SecretStore::get), never asking the person: an item that would need an unlock
    /// to read answers [`VaultError::Unavailable`] rather than putting up a prompt. For a read
    /// nobody started (a state read's index of a sealed item), which runs with the custody
    /// folder's lock held: a prompt there would stall every custody process on this computer
    /// until the person answers it. A store whose `get` never prompts keeps this default; the
    /// keychain's items say their index in an attribute ([`tag_of`](SecretStore::tag_of)), so
    /// no index read gets here for one.
    fn get_unprompted(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
        self.get(name)
    }
    /// Whether an item is kept under `name`, without reading it: no unlock, no prompt, and the bytes
    /// never leave the store.
    fn contains(&self, name: &str) -> Result<bool, VaultError>;
    fn delete(&self, name: &str) -> Result<(), VaultError>;
    /// Keeps `bytes` under `name` unless an item is kept there already, and answers what is kept:
    /// `bytes` when this call made the item, the item that was there when it did not. Two callers
    /// racing get the same answer. The item asks for no unlock (no `.userPresence` on the keychain),
    /// so it is for what the custody service reads on every use without the person — the custody
    /// enc key ([`crate::enc`]), never a master key. The answer is a secret, wiped wherever it is
    /// dropped, an error path included.
    fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError>;
    /// Whether the store can be reached now, so a new item may go to it. Always, for a store that
    /// is not reached over a connection.
    fn reachable(&self) -> bool {
        true
    }
    /// [`put`](SecretStore::put), with `tag` kept as public attributes of the item, written in
    /// the same operation as the bytes, for a store that keeps its items as they are
    /// ([`StoreKind::unlocks_itself`]): what [`tag_of`](SecretStore::tag_of) reads back with
    /// no unlock. A sealed item carries its tag in its own authenticated header
    /// ([`crate::seal::sealed_index`]) and goes through `put`; what comes here is the item as
    /// it is — the raw master key — so a store that keeps only sealed items (the file, the
    /// Secret Service) refuses it, which is this default. Only a store that unlocks itself
    /// overrides it.
    fn put_tagged(&self, name: &str, bytes: &[u8], tag: &ItemTag) -> Result<(), VaultError> {
        let _ = (name, bytes, tag);
        Err(refused_unsealed(self.kind()))
    }
    /// The tag [`put_tagged`](SecretStore::put_tagged) kept with the item `name`, read without
    /// the item's bytes (no unlock, no prompt). `None` when the item is absent, or was kept
    /// without one, or the store keeps none.
    fn tag_of(&self, name: &str) -> Result<Option<ItemTag>, VaultError> {
        let _ = name;
        Ok(None)
    }
    /// The item `from` becomes the item `to`, replacing it, with its attribute, and `from` is
    /// gone. `NotFound` when `from` is absent. Copies then deletes: a crash between leaves the
    /// same bytes under both names. A store that can rename without reading the bytes (the
    /// keychain, whose read prompts) does so.
    fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
        let bytes = zeroize::Zeroizing::new(self.get(from)?.ok_or(VaultError::NotFound)?);
        match self.tag_of(from)? {
            Some(tag) => self.put_tagged(to, &bytes, &tag)?,
            None => self.put(to, &bytes)?,
        }
        self.delete(from)
    }
}

/// A store that keeps only sealed items was handed one as it is ([`SecretStore::put_tagged`]).
fn refused_unsealed(kind: StoreKind) -> VaultError {
    VaultError::Unavailable(format!(
        "the {kind:?} store keeps only sealed master keys; an unsealed one was refused"
    ))
}

/// The item's name for an identity: its kept master key.
pub fn item_name(scid: &str) -> String {
    format!("{KEPT_PREFIX}{scid}")
}

/// The name of the master key a rotation staged for an identity before its publish
/// (`Vault::stage_master`): a second slot beside the kept one, in the same store.
pub fn staged_name(scid: &str) -> String {
    format!("{STAGED_PREFIX}{scid}")
}

/// The name of this vault's id for an identity (`Vault::vault_id`): a third slot beside the kept
/// and staged ones, in the store that keeps them, so the id goes only where the key goes. Not
/// secret, written once ([`SecretStore::claim_public`]), and kept when the key is forgotten.
///
/// Whoever can write the store can write this item. In the keychain that is this app's access
/// group. On Linux the id item has the same trust boundary as the Secret Service itself: any
/// program that runs as the same user can read, replace or delete it, as it can the sealed keys
/// beside it.
pub fn vault_id_name(scid: &str) -> String {
    format!("{VAULT_PREFIX}{scid}")
}

const KEPT_PREFIX: &str = "coasys.identity/";
const STAGED_PREFIX: &str = "coasys.identity.staged/";
const VAULT_PREFIX: &str = "coasys.identity.vault/";

/// The file stem a name is kept under beside the sealed files: `<scid>` for a kept item,
/// `<scid>.staged` for a staged one, `<scid>.vault` for the vault id, `<device key>.enc` for a
/// custody enc key (a scid and a device key are base58, so neither has a dot of its own, and no
/// two kinds share a stem).
fn stem(name: &str) -> String {
    if let Some(scid) = name.strip_prefix(STAGED_PREFIX) {
        return format!("{scid}.staged");
    }
    if let Some(scid) = name.strip_prefix(VAULT_PREFIX) {
        return format!("{scid}.vault");
    }
    if let Some(device_key) = name.strip_prefix(ENC_PREFIX) {
        return format!("{device_key}.enc");
    }
    name.rsplit('/').next().unwrap_or(name).to_string()
}

/// The items of the same identity a new item under `name` goes beside, in the order they are
/// asked: a staged key beside the kept one, else beside the vault id; a kept key beside the vault
/// id; the vault id beside the kept key, else the staged one. So a key and its id never land on
/// two sides of a [`PlacedStore`].
fn anchors(name: &str) -> Vec<String> {
    if let Some(scid) = name.strip_prefix(STAGED_PREFIX) {
        return vec![item_name(scid), vault_id_name(scid)];
    }
    if let Some(scid) = name.strip_prefix(VAULT_PREFIX) {
        return vec![item_name(scid), staged_name(scid)];
    }
    if let Some(scid) = name.strip_prefix(KEPT_PREFIX) {
        return vec![vault_id_name(scid)];
    }
    Vec::new()
}

const ENC_PREFIX: &str = "coasys.custody.enc/";

/// The custody enc key's name for the executor whose device key is `device_key` (its signing
/// multikey, base58 like a scid). The device key is reported by the executor, and the name becomes
/// a file name in the custody folder, so anything other than a base58 string of a key's length is
/// refused rather than kept.
pub fn enc_item_name(device_key: &str) -> Result<String, VaultError> {
    const BASE58: &str = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";
    let sane =
        (1..=128).contains(&device_key.len()) && device_key.chars().all(|c| BASE58.contains(c));
    if !sane {
        return Err(VaultError::Unavailable(
            "the executor reported a device key that is not a base58 multikey".into(),
        ));
    }
    Ok(format!("{ENC_PREFIX}{device_key}"))
}

// ─── File ───────────────────────────────────────────────────────────────────────

/// `<dir>/<scid>.bin` for a master key and `<dir>/<device key>.enc` for a custody enc key, mode
/// 0600, written whole through a temp file so a crash leaves the old one.
pub struct FileStore {
    dir: PathBuf,
}

impl FileStore {
    pub fn new(dir: impl Into<PathBuf>) -> Self {
        FileStore { dir: dir.into() }
    }

    fn path(&self, name: &str) -> PathBuf {
        // `coasys.identity/<scid>` is `<scid>.bin`, its staged slot `<scid>.staged.bin`, its vault
        // id `<scid>.vault.bin`, and `coasys.custody.enc/<device key>` is `<device key>.enc`, which
        // no `.bin` name can be.
        if name.starts_with(ENC_PREFIX) {
            self.dir.join(stem(name))
        } else {
            self.dir.join(format!("{}.bin", stem(name)))
        }
    }

    /// A 0600 file holding `bytes`, synced, under a name no other writer uses.
    fn written_aside(&self, path: &std::path::Path, bytes: &[u8]) -> Result<PathBuf, VaultError> {
        use std::io::Write;
        let mut tag = [0u8; 8];
        rand_core::RngCore::fill_bytes(&mut rand_core::OsRng, &mut tag);
        let aside = path.with_extension(format!("{}.tmp", bs58::encode(tag).into_string()));
        let mut options = std::fs::OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::OpenOptionsExt;
            options.mode(0o600);
        }
        let mut file = options.open(&aside).map_err(io)?;
        file.write_all(bytes)
            .and_then(|_| file.sync_all())
            .map_err(|e| {
                let _ = std::fs::remove_file(&aside);
                io(e)
            })?;
        Ok(aside)
    }
}

fn io(e: std::io::Error) -> VaultError {
    VaultError::Unavailable(format!("custody file: {e}"))
}

/// Makes the entries of `dir` durable: a file renamed into it or removed from it is renamed or
/// removed after a crash too. Syncing the file before its rename makes its bytes durable, not the
/// directory entry that names it; until the directory is synced, a power loss can leave the old
/// name (POSIX `fsync(2)` of the directory; ext4 commits it with the journal, seconds later). A
/// no-op where a directory cannot be opened to sync (Windows, whose `MoveFileEx` the rename is).
pub(crate) fn sync_dir(dir: &std::path::Path) -> std::io::Result<()> {
    #[cfg(unix)]
    std::fs::File::open(dir)?.sync_all()?;
    #[cfg(not(unix))]
    let _ = dir;
    Ok(())
}

/// The file beside the placement markers whose exclusive lock a [`Reconnecting`] write holds
/// from marking an item to keeping it.
const MARKER_LOCK: &str = "platform.lock";

/// The file in the custody folder whose exclusive lock a Secret Service claim holds.
#[cfg_attr(not(target_os = "linux"), allow(dead_code))]
const CLAIM_LOCK: &str = "secret-service.lock";

/// Runs `work` holding an exclusive `flock` on `path`, made 0600 if absent. The lock is the open
/// file's, so it holds against another process and against another open of the same file in this
/// one, and is released when the file closes — a claimer that dies mid-claim releases it too. The
/// file is left in place: removing it would let a waiter lock an unlinked file while a newcomer
/// locks a fresh one.
fn holding_lock<T>(path: &std::path::Path, work: impl FnOnce() -> T) -> Result<T, VaultError> {
    if let Some(dir) = path.parent() {
        std::fs::create_dir_all(dir).map_err(io)?;
    }
    let mut options = std::fs::OpenOptions::new();
    options.read(true).write(true).create(true).truncate(false);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.mode(0o600);
    }
    let file = options.open(path).map_err(io)?;
    file.lock().map_err(io)?;
    let answer = work();
    drop(file);
    Ok(answer)
}

/// Of items found under one name, the one every claimer keeps: the earliest `Created`, the item
/// path breaking a tie. Answered from what each item says of itself, never from the order a search
/// lists them in or the shape of a path, so two claimers that each see the same items keep the
/// same one. `None` for no items.
#[cfg_attr(not(target_os = "linux"), allow(dead_code))]
fn chosen_item<'a>(items: impl IntoIterator<Item = (u64, &'a str)>) -> Option<usize> {
    items
        .into_iter()
        .enumerate()
        .min_by(|(_, a), (_, b)| a.cmp(b))
        .map(|(i, _)| i)
}

impl SecretStore for FileStore {
    fn kind(&self) -> StoreKind {
        StoreKind::File
    }

    fn kind_of(&self, _: &str) -> Result<StoreKind, VaultError> {
        Ok(StoreKind::File)
    }

    fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
        // Written whole to a new 0600 file under a name nobody else uses, then renamed over the
        // item, so a file or link planted at a fixed temp name is never opened.
        std::fs::create_dir_all(&self.dir).map_err(io)?;
        let path = self.path(name);
        let aside = self.written_aside(&path, bytes)?;
        std::fs::rename(&aside, &path).map_err(|e| {
            let _ = std::fs::remove_file(&aside);
            io(e)
        })?;
        // `Ok` means durable: the name too, not only the bytes.
        sync_dir(&self.dir).map_err(io)
    }

    /// The bytes go to a temp file of this claim's own (`create_new`), made durable, then are
    /// linked to the item's name with `link(2)`, which fails with `EEXIST` when the name is
    /// taken. So the name appears whole or not at all: a crash or a reader never sees it empty
    /// or half written, as it could with `O_CREAT|O_EXCL` on the name itself. The temp file is
    /// removed either way.
    fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
        use std::io::Write;
        std::fs::create_dir_all(&self.dir).map_err(io)?;
        let path = self.path(name);
        let mut nonce = [0u8; 8];
        rand_core::RngCore::fill_bytes(&mut rand_core::OsRng, &mut nonce);
        let nonce: String = nonce.iter().map(|b| format!("{b:02x}")).collect();
        let tmp = path.with_extension(format!("bin.claim-{nonce}.tmp"));
        let mut options = std::fs::OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::OpenOptionsExt;
            options.mode(0o600);
        }
        let linked = (|| {
            let mut file = options.open(&tmp)?;
            file.write_all(bytes)?;
            file.sync_all()?;
            match std::fs::hard_link(&tmp, &path) {
                Ok(()) => Ok(true),
                Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => Ok(false),
                Err(e) => Err(e),
            }
        })();
        let removed = match std::fs::remove_file(&tmp) {
            Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(e),
            _ => Ok(()),
        };
        let made = linked.map_err(io)?;
        removed.map_err(io)?;
        sync_dir(&self.dir).map_err(io)?;
        Ok(made)
    }

    fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
        match std::fs::read(self.path(name)) {
            Ok(bytes) => Ok(Some(bytes)),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(None),
            Err(e) => Err(io(e)),
        }
    }

    fn contains(&self, name: &str) -> Result<bool, VaultError> {
        match std::fs::metadata(self.path(name)) {
            Ok(meta) => Ok(meta.is_file()),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(false),
            Err(e) => Err(io(e)),
        }
    }

    fn delete(&self, name: &str) -> Result<(), VaultError> {
        match std::fs::remove_file(self.path(name)) {
            Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(io(e)),
            Err(_) => Ok(()),
            Ok(()) => sync_dir(&self.dir).map_err(io),
        }
    }

    /// One `rename(2)`: the file under `to` is the old one or the new one, never neither. The
    /// folder is synced after it, so a promote answered `Ok` is still a promote after a crash.
    fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
        match std::fs::rename(self.path(from), self.path(to)) {
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => Err(VaultError::NotFound),
            other => {
                other.map_err(io)?;
                sync_dir(&self.dir).map_err(io)
            }
        }
    }

    fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
        // Written whole beside it, then linked to the name: a link fails when the name exists, so
        // the first writer's file is the item, and no reader ever sees a half-written one.
        std::fs::create_dir_all(&self.dir).map_err(io)?;
        let path = self.path(name);
        let aside = self.written_aside(&path, bytes)?;
        let linked = std::fs::hard_link(&aside, &path);
        let _ = std::fs::remove_file(&aside);
        match linked {
            Ok(()) => {
                sync_dir(&self.dir).map_err(io)?;
                Ok(Zeroizing::new(bytes.to_vec()))
            }
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => {
                std::fs::read(&path).map(Zeroizing::new).map_err(io)
            }
            Err(e) => Err(io(e)),
        }
    }
}

// ─── Memory (tests) ─────────────────────────────────────────────────────────────

/// An item's bytes and the index attribute kept with them.
type MemoryItem = (Vec<u8>, Option<ItemTag>);

#[derive(Default)]
pub struct MemoryStore {
    items: std::sync::Mutex<std::collections::HashMap<String, MemoryItem>>,
    kind: Option<StoreKind>,
}

impl MemoryStore {
    pub fn new() -> Self {
        Self::default()
    }

    /// A memory store that behaves as `kind` does — a keychain that unlocks itself, say.
    pub fn as_kind(kind: StoreKind) -> Self {
        MemoryStore {
            kind: Some(kind),
            ..Default::default()
        }
    }

    /// Every byte the store holds, for tests that look for a key where it must not be.
    pub fn all_bytes(&self) -> Vec<u8> {
        self.items
            .lock()
            .map(|m| m.values().flat_map(|(bytes, _)| bytes).copied().collect())
            .unwrap_or_default()
    }
}

impl SecretStore for MemoryStore {
    fn kind(&self) -> StoreKind {
        self.kind.unwrap_or(StoreKind::Memory)
    }
    fn kind_of(&self, _: &str) -> Result<StoreKind, VaultError> {
        Ok(self.kind())
    }
    fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
        self.items
            .lock()
            .map_err(|_| VaultError::Unavailable("poisoned".into()))?
            .insert(name.into(), (bytes.to_vec(), None));
        Ok(())
    }
    /// Under the map's one lock: the check and the insert are one step.
    fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
        let mut items = self
            .items
            .lock()
            .map_err(|_| VaultError::Unavailable("poisoned".into()))?;
        match items.entry(name.into()) {
            std::collections::hash_map::Entry::Occupied(_) => Ok(false),
            std::collections::hash_map::Entry::Vacant(slot) => {
                slot.insert((bytes.to_vec(), None));
                Ok(true)
            }
        }
    }
    /// As the store it stands in for: kept only as a keychain is.
    fn put_tagged(&self, name: &str, bytes: &[u8], tag: &ItemTag) -> Result<(), VaultError> {
        if !self.kind().unlocks_itself() {
            return Err(refused_unsealed(self.kind()));
        }
        self.items
            .lock()
            .map_err(|_| VaultError::Unavailable("poisoned".into()))?
            .insert(name.into(), (bytes.to_vec(), Some(*tag)));
        Ok(())
    }
    fn tag_of(&self, name: &str) -> Result<Option<ItemTag>, VaultError> {
        Ok(self
            .items
            .lock()
            .map_err(|_| VaultError::Unavailable("poisoned".into()))?
            .get(name)
            .and_then(|(_, tag)| *tag))
    }
    fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
        Ok(self
            .items
            .lock()
            .map_err(|_| VaultError::Unavailable("poisoned".into()))?
            .get(name)
            .map(|(bytes, _)| bytes.clone()))
    }
    fn contains(&self, name: &str) -> Result<bool, VaultError> {
        Ok(self
            .items
            .lock()
            .map_err(|_| VaultError::Unavailable("poisoned".into()))?
            .contains_key(name))
    }
    fn delete(&self, name: &str) -> Result<(), VaultError> {
        self.items
            .lock()
            .map_err(|_| VaultError::Unavailable("poisoned".into()))?
            .remove(name);
        Ok(())
    }
    fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
        Ok(Zeroizing::new(
            self.items
                .lock()
                .map_err(|_| VaultError::Unavailable("poisoned".into()))?
                .entry(name.into())
                .or_insert_with(|| (bytes.to_vec(), None))
                .0
                .clone(),
        ))
    }
}

// ─── Linux: the Secret Service ──────────────────────────────────────────────────

/// What a store's error says when the keyring it keeps items in is locked and was not unlocked in
/// time, and [`is_keyring_locked`] looks for.
const KEYRING_LOCKED: &str = "the keyring is locked";

/// The keyring is locked: it asked to be unlocked and nobody answered in time, or the person
/// dismissed the prompt. Nothing was written.
pub fn keyring_locked() -> VaultError {
    VaultError::Unavailable(format!("Secret Service: {KEYRING_LOCKED}"))
}

/// Whether `error` is a store's keyring that stayed locked ([`keyring_locked`]).
pub fn is_keyring_locked(error: &VaultError) -> bool {
    matches!(error, VaultError::Unavailable(why) if why.contains(KEYRING_LOCKED))
}

/// Which of the items kept under one name holds it.
#[cfg_attr(not(any(target_os = "linux", test)), allow(dead_code))]
#[derive(Debug, PartialEq, Eq)]
enum Holder {
    None,
    One(usize),
    /// Two or more were created first, in the same second: none holds it.
    Tied,
}

/// Of the creation times (seconds) of the items kept under one name, the one that holds the
/// name: the one created strictly first. An item made after that one never displaces it, so
/// every reader agrees on the holder, whenever it reads; two that tie for first are refused
/// rather than chosen between, since a claimant that read before the other was made has already
/// taken its own as the holder.
#[cfg_attr(not(any(target_os = "linux", test)), allow(dead_code))]
fn first_created(created: &[u64]) -> Holder {
    let Some(first) = created.iter().min() else {
        return Holder::None;
    };
    let mut at = created.iter().enumerate().filter(|(_, c)| *c == first);
    match (at.next(), at.next()) {
        (Some((index, _)), None) => Holder::One(index),
        _ => Holder::Tied,
    }
}

#[cfg(target_os = "linux")]
pub use secret_service_store::SecretServiceStore;

#[cfg(target_os = "linux")]
mod secret_service_store {
    use std::collections::HashMap;
    use std::sync::atomic::{AtomicBool, AtomicU8, Ordering};
    use std::sync::mpsc;
    use std::time::Duration;

    use secret_service::blocking::{Collection, Item, SecretService};
    use secret_service::EncryptionType;

    use super::*;

    const ATTRIBUTE: &str = "coasys-identity";

    // ── A call answered within a bound ──
    //
    // Unlocking a locked keyring asks the person, through a prompt the Secret Service draws, and
    // the client waits for the answer with no limit: a prompt nobody answers (a desktop left, a
    // session with no prompter that can draw) held the store, and custody behind it, for good.
    // So a call waits a bound, and past it answers that the keyring is locked; the prompt stays
    // up for the person to answer, and "try again" then finds the keyring open.
    //
    // The job cannot be stopped where it waits, so a job its caller stopped waiting for must
    // change nothing when it does go on. Each job carries a [`Claim`]: its effect happens only
    // after it commits, and a caller that gives up first abandons it. Exactly one of the two wins.

    /// Not yet run, or running up to the point where it would change something.
    const PENDING: u8 = 0;
    /// Waiting on the person to unlock the keyring.
    const UNLOCKING: u8 = 1;
    /// Past the point of no return: its caller waits for its answer.
    const COMMITTED: u8 = 2;
    /// Its caller stopped waiting: it changes nothing.
    const ABANDONED: u8 = 3;

    /// One job's side of the bound: whether it may still act for its caller.
    pub(super) struct Claim {
        state: Arc<AtomicU8>,
        unlocking: Arc<AtomicBool>,
    }

    impl Claim {
        /// Whether the caller has stopped waiting: the job changes nothing and answers nothing.
        pub(super) fn abandoned(&self) -> bool {
            self.state.load(Ordering::SeqCst) == ABANDONED
        }

        /// Runs `unlock`, a call that may wait on the person, marked as waiting on the keyring so a
        /// caller that gives up meanwhile says the keyring is locked. A prompt the person dismissed
        /// is a keyring that stays locked.
        pub(super) fn unlocking(
            &self,
            unlock: impl FnOnce() -> Result<(), secret_service::Error>,
        ) -> Result<(), VaultError> {
            if self
                .state
                .compare_exchange(PENDING, UNLOCKING, Ordering::SeqCst, Ordering::SeqCst)
                .is_err()
            {
                return Err(keyring_locked());
            }
            self.unlocking.store(true, Ordering::SeqCst);
            let unlocked = unlock();
            self.unlocking.store(false, Ordering::SeqCst);
            // Back to pending, unless the caller gave up meanwhile.
            let _ =
                self.state
                    .compare_exchange(UNLOCKING, PENDING, Ordering::SeqCst, Ordering::SeqCst);
            match unlocked {
                Ok(()) => Ok(()),
                Err(secret_service::Error::Prompt) | Err(secret_service::Error::Locked) => {
                    Err(keyring_locked())
                }
                Err(e) => Err(unavailable(e)),
            }
        }

        /// Takes the job's effect for its caller, just before it changes anything. False once the
        /// caller stopped waiting: the job must then change nothing.
        pub(super) fn commit(&self) -> bool {
            self.state
                .compare_exchange(PENDING, COMMITTED, Ordering::SeqCst, Ordering::SeqCst)
                .is_ok()
        }
    }

    type Job<S> = Box<dyn FnOnce(&S) + Send>;

    /// A thread that owns a client of type `S` and runs jobs on it, each answered within `wait`.
    pub(super) struct Bounded<S> {
        jobs: mpsc::Sender<Job<S>>,
        wait: Duration,
        /// Set while a job waits on the person to unlock the keyring: a job queued behind it waits
        /// on the same thing.
        unlocking: Arc<AtomicBool>,
    }

    impl<S> Bounded<S> {
        pub(super) fn new(jobs: mpsc::Sender<Job<S>>, wait: Duration) -> Self {
            Bounded {
                jobs,
                wait,
                unlocking: Arc::new(AtomicBool::new(false)),
            }
        }

        /// Runs `job` on the client's thread and waits up to the bound for its answer. Past it, a
        /// job that has not committed is abandoned and the answer is that the keyring is locked
        /// (when it, or the job ahead of it, waits on an unlock) or that the Secret Service did
        /// not answer; a job that has committed is waited for, as its effect is already happening.
        pub(super) fn run<T: Send + 'static>(
            &self,
            job: impl FnOnce(&S, &Claim) -> Result<T, VaultError> + Send + 'static,
        ) -> Result<T, VaultError> {
            let state = Arc::new(AtomicU8::new(PENDING));
            let claim = Claim {
                state: state.clone(),
                unlocking: self.unlocking.clone(),
            };
            let (answer, answered) = mpsc::channel();
            self.jobs
                .send(Box::new(move |client: &S| {
                    if claim.abandoned() {
                        return;
                    }
                    let _ = answer.send(job(client, &claim));
                }))
                .map_err(|_| ended())?;
            match answered.recv_timeout(self.wait) {
                Ok(result) => result,
                Err(mpsc::RecvTimeoutError::Disconnected) => Err(ended()),
                Err(mpsc::RecvTimeoutError::Timeout) => {
                    let locked = self.unlocking.load(Ordering::SeqCst);
                    for from in [PENDING, UNLOCKING] {
                        if state
                            .compare_exchange(from, ABANDONED, Ordering::SeqCst, Ordering::SeqCst)
                            .is_ok()
                        {
                            return Err(if locked || from == UNLOCKING {
                                keyring_locked()
                            } else {
                                VaultError::Unavailable(format!(
                                    "Secret Service: no answer in {} s",
                                    self.wait.as_secs()
                                ))
                            });
                        }
                    }
                    // Committed: its effect is under way, and its answer is the one to give.
                    answered.recv().map_err(|_| ended())?
                }
            }
        }
    }

    /// The default collection of the session's Secret Service (GNOME Keyring, KWallet), attribute
    /// `coasys-identity = <name>`.
    ///
    /// The client is blocking, and runs on a thread of its own that holds it from connect to drop.
    /// Its blocking calls start an async runtime of their own, which panics on a thread that already
    /// runs one: the custody service's thread does, so the client is never called, or dropped,
    /// there. `tests/secret_service.rs` checks this against a real Secret Service.
    pub struct SecretServiceStore {
        jobs: Bounded<SecretService<'static>>,
        /// The custody folder's claim lock ([`CLAIM_LOCK`]).
        claim_lock: std::path::PathBuf,
    }

    fn unavailable(e: secret_service::Error) -> VaultError {
        VaultError::Unavailable(format!("Secret Service: {e}"))
    }

    fn ended() -> VaultError {
        VaultError::Unavailable("Secret Service: its thread ended".into())
    }

    /// How many times [`holder`] searches again when an item it found is gone before its
    /// creation time is read.
    const SETTLE_TRIES: usize = 8;

    /// Every item kept under `name`, locked or not, and which of them holds it
    /// ([`first_created`]). Nothing is unlocked or read; the creation times are asked only when
    /// there are two or more items.
    ///
    /// While claims are under way, an item found by the search can be deleted before its
    /// creation time is read: a claimant that lost deletes its own. Then the search is made
    /// again, and the item is left out. That is safe because only a lost claim deletes an item,
    /// and a lost claim never holds the name.
    fn holder<'a>(
        service: &'a SecretService<'static>,
        name: &str,
    ) -> Result<(Vec<Item<'a>>, Holder), VaultError> {
        let mut tries = 0;
        loop {
            let found = service
                .search_items(HashMap::from([(ATTRIBUTE, name)]))
                .map_err(unavailable)?;
            let items: Vec<Item<'a>> = found.unlocked.into_iter().chain(found.locked).collect();
            let created = match items.len() {
                0 => return Ok((items, Holder::None)),
                1 => return Ok((items, Holder::One(0))),
                _ => items
                    .iter()
                    .map(|item| item.get_created())
                    .collect::<Result<Vec<_>, _>>(),
            };
            match created {
                Ok(created) => {
                    let holder = first_created(&created);
                    return Ok((items, holder));
                }
                Err(_) if tries + 1 < SETTLE_TRIES => tries += 1,
                Err(e) => return Err(unavailable(e)),
            }
        }
    }

    fn open() -> Result<SecretService<'static>, VaultError> {
        let service = SecretService::connect(EncryptionType::Dh).map_err(unavailable)?;
        // A session bus with no Secret Service answers the connect and fails here.
        service.get_default_collection().map_err(unavailable)?;
        Ok(service)
    }

    impl SecretServiceStore {
        /// How long a call waits on the Secret Service, unlocking the keyring included, before it
        /// answers that the keyring is locked: long enough to type a keyring's password into its
        /// prompt.
        pub const UNLOCK_WAIT: Duration = Duration::from_secs(90);

        /// Connects, or answers why not — the caller falls back to [`FileStore`]. `dir` is the
        /// custody folder, where every custody process on this computer takes the claim lock.
        pub fn connect(dir: &std::path::Path) -> Result<Self, VaultError> {
            Self::connect_waiting(dir, Self::UNLOCK_WAIT)
        }

        /// [`Self::connect`], with each call waiting at most `wait` ([`Self::UNLOCK_WAIT`]).
        pub fn connect_waiting(dir: &std::path::Path, wait: Duration) -> Result<Self, VaultError> {
            let (jobs, inbox) = mpsc::channel::<Job<SecretService<'static>>>();
            let (opened, connected) = mpsc::channel();
            std::thread::Builder::new()
                .name("custody-secret-service".into())
                .spawn(move || {
                    let service = match open() {
                        Ok(service) => service,
                        Err(e) => {
                            let _ = opened.send(Err(e));
                            return;
                        }
                    };
                    let _ = opened.send(Ok(()));
                    // Ends when the store is dropped, and drops the client on this thread.
                    for job in inbox {
                        job(&service);
                    }
                })
                .map_err(|e| VaultError::Unavailable(format!("Secret Service thread: {e}")))?;
            connected.recv().map_err(|_| ended())??;
            Ok(SecretServiceStore {
                jobs: Bounded::new(jobs, wait),
                claim_lock: dir.join(CLAIM_LOCK),
            })
        }

        /// Runs `job` on the client's thread, answered within the bound ([`Bounded::run`]).
        fn run<T: Send + 'static>(
            &self,
            job: impl FnOnce(&SecretService<'static>, &Claim) -> Result<T, VaultError> + Send + 'static,
        ) -> Result<T, VaultError> {
            self.jobs.run(job)
        }
    }

    /// Two items claim one name and neither holds it (`Holder::Tied`).
    fn tied() -> VaultError {
        VaultError::Unavailable(
            "Secret Service: two items of the same name were made in the same second, and \
             neither holds it; remove one"
                .into(),
        )
    }

    /// The default collection, unlocked: asks the person when it is locked.
    fn unlocked<'a>(
        service: &'a SecretService<'static>,
        claim: &Claim,
    ) -> Result<Collection<'a>, VaultError> {
        let collection = service.get_default_collection().map_err(unavailable)?;
        if collection.is_locked().map_err(unavailable)? {
            claim.unlocking(|| collection.unlock())?;
        }
        Ok(collection)
    }

    /// `item`, unlocked: asks the person when it is locked.
    fn unlocked_item(item: &Item<'_>, claim: &Claim) -> Result<(), VaultError> {
        if item.is_locked().map_err(unavailable)? {
            claim.unlocking(|| item.unlock())?;
        }
        Ok(())
    }

    impl SecretStore for SecretServiceStore {
        fn kind(&self) -> StoreKind {
            StoreKind::SecretService
        }

        fn kind_of(&self, _: &str) -> Result<StoreKind, VaultError> {
            Ok(StoreKind::SecretService)
        }

        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            // The copy that crosses to the client's thread is wiped when the job ends.
            let (name, bytes) = (name.to_string(), zeroize::Zeroizing::new(bytes.to_vec()));
            self.run(move |service, claim| {
                let collection = unlocked(service, claim)?;
                if !claim.commit() {
                    return Err(keyring_locked());
                }
                collection
                    .create_item(
                        &name,
                        HashMap::from([(ATTRIBUTE, name.as_str())]),
                        &bytes,
                        true,
                        "application/octet-stream",
                    )
                    .map_err(unavailable)?;
                Ok(())
            })
        }

        /// `CreateItem` with `replace = false`, which the Secret Service API does not make a
        /// create-if-absent: it adds a second item with the same attributes beside the first
        /// (GNOME Keyring does; the specification says only that the old one is not replaced).
        /// So the claim is decided after the create, by a rule every claimant reads the same
        /// way (`holder`): the item created strictly first holds the name. A claimant whose
        /// item is not that one deletes its own and answers `false`. An item that searches find
        /// later was created later, so a claimant that saw itself first stays first. Two items
        /// made in the same second tie, and both claimants delete their own: the name is left
        /// empty and the caller is refused, never given two answers.
        ///
        /// It relies on the service creating and searching one call at a time (GNOME Keyring and
        /// KWallet each run one D-Bus loop) and on its clock not stepping back between two
        /// creates.
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            let (name, bytes) = (name.to_string(), bytes.to_vec());
            self.run(move |service, claim| {
                let collection = unlocked(service, claim)?;
                // Past here the claim creates an item, and its caller waits for the answer.
                if !claim.commit() {
                    return Err(keyring_locked());
                }
                let ours = collection
                    .create_item(
                        &name,
                        HashMap::from([(ATTRIBUTE, name.as_str())]),
                        &bytes,
                        false,
                        "application/octet-stream",
                    )
                    .map_err(unavailable)?;
                let (found, holder) = holder(service, &name)?;
                let won = match holder {
                    Holder::One(at) => found[at].item_path == ours.item_path,
                    Holder::Tied | Holder::None => false,
                };
                if !won {
                    ours.delete().map_err(unavailable)?;
                }
                Ok(won)
            })
        }

        /// The item that holds `name` (`holder`): the only one, or, while claims are under
        /// way, the one created strictly first. Refused when two tie for first.
        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            let name = name.to_string();
            self.run(move |service, claim| {
                let (found, holder) = holder(service, &name)?;
                let item = match holder {
                    Holder::None => return Ok(None),
                    Holder::One(at) => &found[at],
                    Holder::Tied => return Err(tied()),
                };
                // The holder may be locked: asks the person, within the bound.
                unlocked_item(item, claim)?;
                Ok(Some(item.get_secret().map_err(unavailable)?))
            })
        }

        /// The item [`get`](SecretStore::get) reads, only when it is unlocked already: a locked
        /// one is never unlocked here, which would put the keyring's prompt up.
        fn get_unprompted(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            let name = name.to_string();
            self.run(move |service, _| {
                let (found, holder) = holder(service, &name)?;
                let item = match holder {
                    Holder::None => return Ok(None),
                    Holder::One(at) => &found[at],
                    Holder::Tied => return Err(tied()),
                };
                if item.is_locked().map_err(unavailable)? {
                    return Err(keyring_locked());
                }
                Ok(Some(item.get_secret().map_err(unavailable)?))
            })
        }

        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            // `SearchItems` answers for locked items too, listing them apart: nothing is unlocked
            // and no secret is fetched.
            let name = name.to_string();
            self.run(move |service, _| {
                let found = service
                    .search_items(HashMap::from([(ATTRIBUTE, name.as_str())]))
                    .map_err(unavailable)?;
                Ok(!found.unlocked.is_empty() || !found.locked.is_empty())
            })
        }

        fn delete(&self, name: &str) -> Result<(), VaultError> {
            let name = name.to_string();
            self.run(move |service, claim| {
                let found = service
                    .search_items(HashMap::from([(ATTRIBUTE, name.as_str())]))
                    .map_err(unavailable)?;
                // Deleting asks nobody: a locked item's delete answers that it is locked.
                if !claim.commit() {
                    return Err(keyring_locked());
                }
                for item in found.unlocked.into_iter().chain(found.locked) {
                    item.delete().map_err(|e| match e {
                        secret_service::Error::Locked => keyring_locked(),
                        e => unavailable(e),
                    })?;
                }
                Ok(())
            })
        }

        fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
            // The Secret Service has no create-if-absent, so search-then-create is made whole by
            // the custody folder's lock, which every custody process on this computer takes for
            // the whole of lookup, create and read. Should duplicates exist anyway (a store
            // written before the lock, or by a claimer in another custody folder), every claimer
            // keeps the one created first and none is deleted: an item another claimer already
            // answered with stays.
            //
            // Within the bound ([`Bounded::run`]): unlocking asks the person before the claim
            // commits, and the lock is held until the job has answered or was abandoned
            // uncommitted, so a create is never left running outside it.
            let (name, bytes) = (name.to_string(), Zeroizing::new(bytes.to_vec()));
            holding_lock(&self.claim_lock, || {
                self.run(move |service, claim| {
                    let attributes = HashMap::from([(ATTRIBUTE, name.as_str())]);
                    let found = service
                        .search_items(attributes.clone())
                        .map_err(unavailable)?;
                    if found.unlocked.is_empty() && found.locked.is_empty() {
                        let collection = unlocked(service, claim)?;
                        if !claim.commit() {
                            return Err(keyring_locked());
                        }
                        collection
                            .create_item(
                                &name,
                                attributes.clone(),
                                &bytes,
                                false,
                                "application/octet-stream",
                            )
                            .map_err(unavailable)?;
                    }
                    let found = service.search_items(attributes).map_err(unavailable)?;
                    let items: Vec<_> = found.unlocked.into_iter().chain(found.locked).collect();
                    let created = items
                        .iter()
                        .map(|item| item.get_created().map_err(unavailable))
                        .collect::<Result<Vec<_>, _>>()?;
                    let pick = chosen_item(
                        created
                            .iter()
                            .zip(&items)
                            .map(|(at, item)| (*at, item.item_path.as_str())),
                    )
                    .ok_or_else(|| {
                        VaultError::Unavailable("Secret Service: item vanished".into())
                    })?;
                    let item = &items[pick];
                    // A held item may be locked: asks the person, within the bound. One this
                    // claim just made sits in the collection it unlocked.
                    unlocked_item(item, claim)?;
                    item.get_secret().map(Zeroizing::new).map_err(unavailable)
                })
            })?
        }
    }

    /// The bound, over a client that is nothing and jobs that wait where they are told to: a job
    /// stands in for the client's unlock, which waits on a person.
    #[cfg(test)]
    mod tests {
        use std::sync::Mutex;
        use std::time::Instant;

        use super::*;

        const WAIT: Duration = Duration::from_millis(200);

        /// A client thread of its own, as the store's.
        fn bounded() -> Bounded<()> {
            let (jobs, inbox) = mpsc::channel::<Job<()>>();
            std::thread::spawn(move || {
                for job in inbox {
                    job(&());
                }
            });
            Bounded::new(jobs, WAIT)
        }

        /// A prompt nobody has answered yet: `answer` answers it.
        fn prompt() -> (mpsc::Sender<bool>, Arc<Mutex<mpsc::Receiver<bool>>>) {
            let (answer, asked) = mpsc::channel();
            (answer, Arc::new(Mutex::new(asked)))
        }

        fn answered(asked: &Arc<Mutex<mpsc::Receiver<bool>>>) -> Result<(), secret_service::Error> {
            match asked.lock().unwrap().recv() {
                Ok(true) => Ok(()),
                _ => Err(secret_service::Error::Prompt),
            }
        }

        #[test]
        fn a_prompt_nobody_answers_is_a_locked_keyring_within_the_bound_and_writes_nothing() {
            let store = bounded();
            let (answer, asked) = prompt();
            let wrote = Arc::new(AtomicBool::new(false));
            let started = Instant::now();
            let result = store.run({
                let (asked, wrote) = (asked.clone(), wrote.clone());
                move |_, claim| {
                    claim.unlocking(|| answered(&asked))?;
                    if !claim.commit() {
                        return Err(keyring_locked());
                    }
                    wrote.store(true, Ordering::SeqCst);
                    Ok(())
                }
            });
            assert!(is_keyring_locked(&result.unwrap_err()));
            assert!(started.elapsed() < WAIT * 5, "{:?}", started.elapsed());

            // The person unlocks afterwards: the job goes on, and writes nothing for a caller gone.
            answer.send(true).unwrap();
            // The next job runs after it on the same thread, so its answer means the first is done.
            store.run(|_, _| Ok(())).unwrap();
            assert!(!wrote.load(Ordering::SeqCst));
        }

        #[test]
        fn a_job_queued_behind_an_unanswered_prompt_is_a_locked_keyring_and_never_runs() {
            let store = bounded();
            let (answer, asked) = prompt();
            let first = std::thread::spawn({
                let store_jobs = store.jobs.clone();
                let unlocking = store.unlocking.clone();
                move || {
                    let store = Bounded {
                        jobs: store_jobs,
                        wait: WAIT,
                        unlocking,
                    };
                    store.run(move |_, claim| claim.unlocking(|| answered(&asked)))
                }
            });
            // Wait until the first job is at its prompt.
            while !store.unlocking.load(Ordering::SeqCst) {
                std::thread::sleep(Duration::from_millis(5));
            }
            let ran = Arc::new(AtomicBool::new(false));
            let second = store.run({
                let ran = ran.clone();
                move |_, _| {
                    ran.store(true, Ordering::SeqCst);
                    Ok(())
                }
            });
            assert!(is_keyring_locked(&second.unwrap_err()));
            assert!(is_keyring_locked(&first.join().unwrap().unwrap_err()));
            answer.send(true).unwrap();
            store.run(|_, _| Ok(())).unwrap();
            assert!(
                !ran.load(Ordering::SeqCst),
                "a job its caller gave up on ran"
            );
        }

        #[test]
        fn a_dismissed_prompt_is_a_locked_keyring_at_once() {
            let store = bounded();
            let started = Instant::now();
            let result = store.run(|_, claim| {
                claim.unlocking(|| Err(secret_service::Error::Prompt))?;
                Ok(())
            });
            assert!(is_keyring_locked(&result.unwrap_err()));
            assert!(started.elapsed() < WAIT);
        }

        #[test]
        fn a_job_that_committed_is_waited_for_past_the_bound() {
            let store = bounded();
            let result = store.run(|_, claim| {
                assert!(claim.commit());
                std::thread::sleep(WAIT * 2);
                Ok(7)
            });
            assert_eq!(result.unwrap(), 7);
        }

        #[test]
        fn a_slow_answer_with_no_prompt_is_no_answer_rather_than_a_locked_keyring() {
            let store = bounded();
            let result = store.run(|_, _| {
                std::thread::sleep(WAIT * 2);
                Ok(())
            });
            let error = result.unwrap_err();
            assert!(!is_keyring_locked(&error), "{error:?}");
            assert!(matches!(&error, VaultError::Unavailable(why) if why.contains("no answer")));
        }

        #[test]
        fn an_answer_in_time_is_the_answer() {
            let store = bounded();
            assert_eq!(store.run(|_, _| Ok("kept")).unwrap(), "kept");
            assert!(store
                .run(|_, _| -> Result<(), VaultError> { Err(VaultError::NotFound) })
                .is_err_and(|e| matches!(e, VaultError::NotFound)));
        }
    }
}

// ─── macOS: the keychain ────────────────────────────────────────────────────────

/// The name the item `name` waits under while another is moved over it ([`move_over`]).
#[cfg_attr(not(any(target_os = "macos", test)), allow(dead_code))]
fn previous_name(name: &str) -> String {
    format!("{name}.previous")
}

/// Moves the item `from` over the item `to` in a store whose move cannot replace one (the
/// keychain), given its `contains`, its removal of one item and its move to a free name. What
/// `to` holds is set aside under [`previous_name`] until the move has gone through, and put
/// back when it did not, so a move that fails costs neither item. After a stop between the two,
/// `from` is still there and the next move finishes it.
#[cfg_attr(not(any(target_os = "macos", test)), allow(dead_code))]
fn move_over(
    from: &str,
    to: &str,
    contains: impl Fn(&str) -> Result<bool, VaultError>,
    remove: impl Fn(&str) -> Result<(), VaultError>,
    relabel: impl Fn(&str, &str) -> Result<(), VaultError>,
) -> Result<(), VaultError> {
    if !contains(from)? {
        return Err(VaultError::NotFound);
    }
    let previous = previous_name(to);
    // With nothing under `to`, what an earlier try set aside stays: it is still the last one.
    if contains(to)? {
        remove(&previous)?;
        relabel(to, &previous)?;
    }
    if let Err(e) = relabel(from, to) {
        if contains(&previous)? {
            if let Err(back) = relabel(&previous, to) {
                log::warn!("custody: an item set aside for a move was not put back: {back}");
            }
        }
        return Err(e);
    }
    // The move went through: a leftover here is only a retired item, forgotten with `to`.
    if let Err(e) = remove(&previous) {
        log::warn!("custody: an item set aside for a move was not forgotten: {e}");
    }
    Ok(())
}

#[cfg(target_os = "macos")]
pub use keychain_store::KeychainStore;

#[cfg(target_os = "macos")]
mod keychain_store {
    use core_foundation::base::{CFType, CFTypeRef, TCFType};
    use core_foundation::boolean::CFBoolean;
    use core_foundation::data::CFData;
    use core_foundation::dictionary::CFDictionary;
    use core_foundation::number::CFNumber;
    use core_foundation::string::{CFString, CFStringRef};
    use security_framework::access_control::{ProtectionMode, SecAccessControl};
    use security_framework::base::Error;
    use security_framework::passwords::{
        delete_generic_password_options, generic_password, set_generic_password_options,
        AccessControlOptions, PasswordOptions,
    };
    use security_framework_sys::item::{
        kSecAttrAccount, kSecAttrComment, kSecAttrService, kSecClass, kSecClassGenericPassword,
        kSecMatchLimit, kSecReturnAttributes, kSecUseAuthenticationUI,
        kSecUseDataProtectionKeychain, kSecValueData,
    };
    use security_framework_sys::keychain_item::{SecItemAdd, SecItemCopyMatching, SecItemUpdate};

    use super::*;

    #[link(name = "Security", kind = "framework")]
    extern "C" {
        // "Fail rather than show UI" for `kSecUseAuthenticationUI`. Deprecated in macOS 11 in favour
        // of an `LAContext` with `interactionNotAllowed`, which would pull in LocalAuthentication;
        // still exported and honoured.
        static kSecUseAuthenticationUIFail: CFStringRef;
    }

    /// A data-protection keychain item, generic password, service `org.coasys.app`, account the item
    /// name, readable only after the user is present (Touch ID or the login password).
    ///
    /// Needs an app signed with a `keychain-access-groups` entitlement. A build without one gets
    /// `errSecMissingEntitlement` from every write (a read finds nothing);
    /// [`system_store`](super::system_store) probes with one write at start and gives such a build
    /// no platform store, so its items rest in the [`FileStore`].
    pub struct KeychainStore;

    const SERVICE: &str = "org.coasys.app";

    const ERR_SEC_USER_CANCELED: i32 = -128;
    const ERR_SEC_ITEM_NOT_FOUND: i32 = -25300;
    const ERR_SEC_DUPLICATE_ITEM: i32 = -25299;
    const ERR_SEC_INTERACTION_NOT_ALLOWED: i32 = -25308;

    fn unavailable(e: Error) -> VaultError {
        if e.code() == ERR_SEC_USER_CANCELED {
            VaultError::Cancelled
        } else if e.code() == ERR_SEC_MISSING_ENTITLEMENT {
            VaultError::Unavailable(format!(
                "keychain: this build lacks the keychain entitlement (keychain-access-groups), so \
                 the data-protection keychain refuses it ({e})"
            ))
        } else {
            VaultError::Unavailable(format!("keychain: {e}"))
        }
    }

    /// The access an item is added with: the person's presence to read it, and only on this Mac
    /// while it is unlocked. `AccessControlOptions` alone leaves the protection at
    /// `kSecAttrAccessibleWhenUnlocked`, which a backup or Migration Assistant carries to another
    /// Mac: an uncounted copy of a master key. An item added before this keeps its class until
    /// it is written again.
    fn this_device_with_presence() -> Result<SecAccessControl, VaultError> {
        SecAccessControl::create_with_protection(
            Some(ProtectionMode::AccessibleWhenUnlockedThisDeviceOnly),
            AccessControlOptions::USER_PRESENCE.bits(),
        )
        .map_err(unavailable)
    }

    /// The one item `name` names: this service, that account, in the data-protection keychain. Every
    /// operation goes through it, because a query without `use_protected_keychain` searches the
    /// legacy file keychain and never finds an item written to the data-protection one.
    fn item(name: &str) -> PasswordOptions {
        let mut options = PasswordOptions::new_generic_password(SERVICE, name);
        options.use_protected_keychain();
        options
    }

    impl SecretStore for KeychainStore {
        fn kind(&self) -> StoreKind {
            StoreKind::Keychain
        }

        fn kind_of(&self, _: &str) -> Result<StoreKind, VaultError> {
            Ok(StoreKind::Keychain)
        }

        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            // Replacing is delete-then-add, both in the data-protection keychain: an update cannot
            // change an item's access control, and the new item must carry it.
            remove(name)?;
            let mut options = item(name);
            options.set_access_control(this_device_with_presence()?);
            set_generic_password_options(bytes, options).map_err(unavailable)
        }

        /// One plain `SecItemAdd`, with no delete before it and no update after it (as
        /// `set_generic_password_options` would make on `errSecDuplicateItem`): the keychain adds
        /// the item only when no item of this service and account is kept, and answers
        /// `errSecDuplicateItem` when one is, which is a lost claim. No access control: the vault
        /// id is not secret, and a read of it must not prompt. Still in the data-protection
        /// keychain, under this service and this app's access group.
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            let pairs: Vec<(CFString, CFType)> = unsafe {
                vec![
                    (
                        CFString::wrap_under_get_rule(kSecClass),
                        CFString::wrap_under_get_rule(kSecClassGenericPassword).into_CFType(),
                    ),
                    (
                        CFString::wrap_under_get_rule(kSecAttrService),
                        CFString::new(SERVICE).into_CFType(),
                    ),
                    (
                        CFString::wrap_under_get_rule(kSecAttrAccount),
                        CFString::new(name).into_CFType(),
                    ),
                    (
                        CFString::wrap_under_get_rule(kSecUseDataProtectionKeychain),
                        CFBoolean::true_value().into_CFType(),
                    ),
                    (
                        CFString::wrap_under_get_rule(kSecValueData),
                        CFData::from_buffer(bytes).into_CFType(),
                    ),
                ]
            };
            let attributes = CFDictionary::from_CFType_pairs(&pairs);
            // No `kSecReturn*` key, so no result is asked for: a null result pointer.
            match unsafe { SecItemAdd(attributes.as_concrete_TypeRef(), std::ptr::null_mut()) } {
                0 => Ok(true),
                ERR_SEC_DUPLICATE_ITEM => Ok(false),
                code => Err(unavailable(Error::from_code(code))),
            }
        }

        /// The tag as the item's comment (`kSecAttrComment`, [`tag_comment`]), added in the same
        /// `SecItemAdd` as the bytes: an attribute, so it is read with no prompt ([`tag_of`]),
        /// and only this app's access group can write it.
        fn put_tagged(&self, name: &str, bytes: &[u8], tag: &ItemTag) -> Result<(), VaultError> {
            remove(name)?;
            let mut options = item(name);
            options.set_access_control(this_device_with_presence()?);
            options.set_comment(&tag_comment(tag));
            set_generic_password_options(bytes, options).map_err(unavailable)
        }

        fn tag_of(&self, name: &str) -> Result<Option<ItemTag>, VaultError> {
            let (status, comment) = probe(name);
            match status {
                0 => Ok(comment.as_deref().and_then(comment_tag)),
                ERR_SEC_ITEM_NOT_FOUND => Ok(None),
                // Kept, but even its attributes need the person (the keychain is locked): it
                // cannot tell, which is not "kept with no tag", as [`Self::contains`] says too.
                // `None` here would have a caller tell the person to delete the key by hand.
                ERR_SEC_INTERACTION_NOT_ALLOWED => Err(VaultError::Unavailable(
                    "the keychain is locked; unlock it and try again".into(),
                )),
                code => Err(unavailable(Error::from_code(code))),
            }
        }

        /// The staged item's account becomes the kept one's (`SecItemUpdate` of an attribute),
        /// so the key is never read out of the keychain and the move asks for no presence. An
        /// update cannot replace an item, so the kept one is set aside first ([`move_over`]).
        fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
            move_over(from, to, |name| self.contains(name), remove, relabel)
        }

        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            match generic_password(item(name)) {
                Ok(bytes) => Ok(Some(bytes)),
                Err(e) if e.code() == ERR_SEC_ITEM_NOT_FOUND => Ok(None),
                Err(e) => Err(unavailable(e)),
            }
        }

        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            match probe_status(name) {
                0 | ERR_SEC_INTERACTION_NOT_ALLOWED => Ok(true),
                ERR_SEC_ITEM_NOT_FOUND => Ok(false),
                code => Err(unavailable(Error::from_code(code))),
            }
        }

        /// The item, and one a stopped [`move_over`] set aside under its name.
        fn delete(&self, name: &str) -> Result<(), VaultError> {
            remove(&previous_name(name))?;
            remove(name)
        }

        fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
            // A bare `SecItemAdd`, no access control: it fails with errSecDuplicateItem when the
            // item exists, where `set_generic_password_options` would overwrite it.
            let pairs: Vec<(CFString, CFType)> = unsafe {
                vec![
                    (
                        CFString::wrap_under_get_rule(kSecClass),
                        CFString::wrap_under_get_rule(kSecClassGenericPassword).into_CFType(),
                    ),
                    (
                        CFString::wrap_under_get_rule(kSecAttrService),
                        CFString::new(SERVICE).into_CFType(),
                    ),
                    (
                        CFString::wrap_under_get_rule(kSecAttrAccount),
                        CFString::new(name).into_CFType(),
                    ),
                    (
                        CFString::wrap_under_get_rule(kSecUseDataProtectionKeychain),
                        CFBoolean::true_value().into_CFType(),
                    ),
                    (
                        CFString::wrap_under_get_rule(kSecValueData),
                        CFData::from_buffer(bytes).into_CFType(),
                    ),
                ]
            };
            let query = CFDictionary::from_CFType_pairs(&pairs);
            let mut added: CFTypeRef = std::ptr::null();
            match unsafe { SecItemAdd(query.as_concrete_TypeRef(), &mut added) } {
                0 => Ok(Zeroizing::new(bytes.to_vec())),
                ERR_SEC_DUPLICATE_ITEM => self.get(name)?.map(Zeroizing::new).ok_or_else(|| {
                    VaultError::Unavailable("keychain: the enc key vanished".into())
                }),
                code => Err(unavailable(Error::from_code(code))),
            }
        }
    }

    /// Deletes the one item `name`; absent is not an error.
    fn remove(name: &str) -> Result<(), VaultError> {
        match delete_generic_password_options(item(name)) {
            Err(e) if e.code() != ERR_SEC_ITEM_NOT_FOUND => Err(unavailable(e)),
            _ => Ok(()),
        }
    }

    /// The item `from` takes the free name `to`: an update of its account attribute.
    fn relabel(from: &str, to: &str) -> Result<(), VaultError> {
        let query: Vec<(CFString, CFType)> = unsafe {
            vec![
                (
                    CFString::wrap_under_get_rule(kSecClass),
                    CFString::wrap_under_get_rule(kSecClassGenericPassword).into_CFType(),
                ),
                (
                    CFString::wrap_under_get_rule(kSecAttrService),
                    CFString::new(SERVICE).into_CFType(),
                ),
                (
                    CFString::wrap_under_get_rule(kSecAttrAccount),
                    CFString::new(from).into_CFType(),
                ),
                (
                    CFString::wrap_under_get_rule(kSecUseDataProtectionKeychain),
                    CFBoolean::true_value().into_CFType(),
                ),
            ]
        };
        let change: Vec<(CFString, CFType)> = unsafe {
            vec![(
                CFString::wrap_under_get_rule(kSecAttrAccount),
                CFString::new(to).into_CFType(),
            )]
        };
        let query = CFDictionary::from_CFType_pairs(&query);
        let change = CFDictionary::from_CFType_pairs(&change);
        match unsafe { SecItemUpdate(query.as_concrete_TypeRef(), change.as_concrete_TypeRef()) } {
            0 => Ok(()),
            ERR_SEC_ITEM_NOT_FOUND => Err(VaultError::NotFound),
            code => Err(unavailable(Error::from_code(code))),
        }
    }

    /// Whether this build may write to the data-protection keychain: the raw `OSStatus` of adding
    /// `name` as an empty item with no access control (so no prompt), which is deleted again at
    /// once. Only a write shows a missing entitlement: an unsigned build's read answers
    /// errSecItemNotFound, and its first add errSecMissingEntitlement.
    pub(super) fn write_status(name: &str) -> i32 {
        match set_generic_password_options(&[], item(name)) {
            Ok(()) => {
                let _ = delete_generic_password_options(item(name));
                0
            }
            Err(e) => e.code(),
        }
    }

    /// What the keychain answers when asked whether `name` is kept: the raw `OSStatus` of an
    /// attributes-only, no-UI `SecItemCopyMatching`. Never the data, and never a prompt: an item
    /// that exists but would need the person to read even this much answers
    /// errSecInteractionNotAllowed.
    pub(super) fn probe_status(name: &str) -> i32 {
        probe(name).0
    }

    /// [`probe_status`], and the item's comment when the keychain answered its attributes.
    fn probe(name: &str) -> (i32, Option<String>) {
        let pairs: Vec<(CFString, CFType)> = unsafe {
            vec![
                (
                    CFString::wrap_under_get_rule(kSecClass),
                    CFString::wrap_under_get_rule(kSecClassGenericPassword).into_CFType(),
                ),
                (
                    CFString::wrap_under_get_rule(kSecAttrService),
                    CFString::new(SERVICE).into_CFType(),
                ),
                (
                    CFString::wrap_under_get_rule(kSecAttrAccount),
                    CFString::new(name).into_CFType(),
                ),
                (
                    CFString::wrap_under_get_rule(kSecUseDataProtectionKeychain),
                    CFBoolean::true_value().into_CFType(),
                ),
                (
                    CFString::wrap_under_get_rule(kSecReturnAttributes),
                    CFBoolean::true_value().into_CFType(),
                ),
                (
                    CFString::wrap_under_get_rule(kSecMatchLimit),
                    CFNumber::from(1i64).into_CFType(),
                ),
                (
                    CFString::wrap_under_get_rule(kSecUseAuthenticationUI),
                    CFString::wrap_under_get_rule(kSecUseAuthenticationUIFail).into_CFType(),
                ),
            ]
        };
        let query = CFDictionary::from_CFType_pairs(&pairs);
        let mut found: CFTypeRef = std::ptr::null();
        let status = unsafe { SecItemCopyMatching(query.as_concrete_TypeRef(), &mut found) };
        let mut comment = None;
        if !found.is_null() {
            // A +1 reference to the attributes dictionary; dropping the wrapper releases it.
            let attributes = unsafe { CFType::wrap_under_create_rule(found) };
            if let Some(dict) = attributes.downcast::<CFDictionary>() {
                let key = unsafe { CFString::wrap_under_get_rule(kSecAttrComment) };
                if let Some(value) = dict.find(key.as_CFTypeRef().cast()) {
                    let value = unsafe { CFType::wrap_under_get_rule(*value) };
                    comment = value.downcast::<CFString>().map(|s| s.to_string());
                }
            }
        }
        (status, comment)
    }
}

/// `errSecMissingEntitlement`: the data-protection keychain refuses a build signed without a
/// `keychain-access-groups` entitlement — and an unsigned build — on every call.
#[cfg_attr(not(target_os = "macos"), allow(dead_code))]
const ERR_SEC_MISSING_ENTITLEMENT: i32 = -34018;

/// An item name no identity can have (a scid is base58, never `probe`), written and deleted once
/// at start to learn whether the keychain takes this build's writes at all.
#[cfg(target_os = "macos")]
const PROBE_NAME: &str = "coasys.identity/probe";

/// Whether the keychain may hold the item, from what it answered the probe. Only a missing
/// entitlement says no: it is a fact about how the build was signed and stays true for the life of
/// the process. Any other answer — found, not found, needs interaction, or an error that may pass
/// (a locked keychain, a busy daemon) — keeps the keychain, whose calls then report the error where
/// it happens rather than the master key moving to a file for a reason that would not last.
#[cfg_attr(not(target_os = "macos"), allow(dead_code))]
fn keychain_usable(probe_status: i32) -> bool {
    probe_status != ERR_SEC_MISSING_ENTITLEMENT
}

// ─── Placed per item ──────────────────────────────────────────────────────────────

/// The file and, where this build and session can use one, the platform's own store, with each
/// item kept on the side that holds it.
///
/// Every call first asks both sides whether they hold the item, without reading it:
/// - one side holds it: that side is used for every read, write, check and delete, with its own
///   kind — so a key sealed in the file is opened with its passphrase while a key in the keychain
///   beside it asks for none;
/// - neither does: a new item goes to the platform store, or to the file when there is none;
/// - both do: refused. Two copies of one identity's key are not something this store made, and
///   choosing one would hide the other.
///
/// If either side cannot answer, the call is refused rather than taken to mean the item is not
/// there: falling through to the other side would hide a key, or put a second one beside it.
/// Nothing is ever moved from one side to the other.
///
/// A claim holds the custody folder's placement lock ([`PLACEMENT_LOCK`]) from asking both sides
/// to its item being kept, so a claimer that sees the platform down and one that sees it back
/// cannot each make the item on a different side.
pub struct PlacedStore {
    file: Box<dyn SecretStore>,
    platform: Option<Box<dyn SecretStore>>,
    claim_lock: PathBuf,
}

/// The file in the custody folder whose exclusive lock a [`PlacedStore`] claim holds. Not
/// [`CLAIM_LOCK`], which the Secret Service claim takes inside it: a second lock on one file,
/// through another open of it, would wait on the first forever.
const PLACEMENT_LOCK: &str = "claim.lock";

fn unanswered(side: &str, e: VaultError) -> VaultError {
    VaultError::Unavailable(format!(
        "cannot tell whether the {side} holds this master key: {e}"
    ))
}

impl PlacedStore {
    /// `file` is the sealed-file side; `platform` the keychain or Secret Service, `None` when this
    /// build or session cannot use one; `claim_lock` the file every process sharing these two
    /// sides locks around a claim — `claim.lock` in the custody folder ([`system_store`]).
    pub fn new(
        file: Box<dyn SecretStore>,
        platform: Option<Box<dyn SecretStore>>,
        claim_lock: impl Into<PathBuf>,
    ) -> Self {
        PlacedStore {
            file,
            platform,
            claim_lock: claim_lock.into(),
        }
    }

    /// The side that holds `name`, `None` when neither does.
    fn holder(&self, name: &str) -> Result<Option<&dyn SecretStore>, VaultError> {
        let in_file = self
            .file
            .contains(name)
            .map_err(|e| unanswered("custody file", e))?;
        let on_platform = match self.platform.as_deref() {
            Some(platform) => platform
                .contains(name)
                .map_err(|e| unanswered("platform store", e))?
                .then_some(platform),
            None => None,
        };
        match (in_file, on_platform) {
            (true, Some(_)) => Err(VaultError::Unavailable(
                "this master key is kept both in the custody file and in the platform store; \
                 remove one copy"
                    .into(),
            )),
            (true, None) => Ok(Some(self.file.as_ref())),
            (false, platform) => Ok(platform),
        }
    }

    /// The side a new item goes to: the platform's store while it can be reached, else the file.
    fn for_new(&self) -> &dyn SecretStore {
        match self.platform.as_deref() {
            Some(platform) if platform.reachable() => platform,
            _ => self.file.as_ref(),
        }
    }

    /// The side that holds `name`, or the one it goes to when it is new: the side of the first of
    /// its [`anchors`] that is held. A new staged key goes beside the kept item, so it is sealed
    /// (or not) as that item is, and its promote is a move within one store: a key staged on the
    /// keychain, unsealed, never lands in a file. A key and the vault id go beside each other, so
    /// the id is lost only with the store that keeps the key.
    fn side(&self, name: &str) -> Result<&dyn SecretStore, VaultError> {
        if let Some(held) = self.holder(name)? {
            return Ok(held);
        }
        for anchor in anchors(name) {
            if let Some(held) = self.holder(&anchor)? {
                return Ok(held);
            }
        }
        Ok(self.for_new())
    }
}

impl SecretStore for PlacedStore {
    fn kind(&self) -> StoreKind {
        self.for_new().kind()
    }

    fn kind_of(&self, name: &str) -> Result<StoreKind, VaultError> {
        self.side(name)?.kind_of(name)
    }

    fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
        self.side(name)?.put(name, bytes)
    }

    /// On the side [`put`](SecretStore::put) would use; that side decides the claim. The side is
    /// chosen inside the placement lock, as for [`claim_secret`](SecretStore::claim_secret): a
    /// claimer that saw the platform store down and one that saw it back cannot each claim on a
    /// different side.
    fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
        holding_lock(&self.claim_lock, || {
            self.side(name)?.claim_public(name, bytes)
        })?
    }

    fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
        match self.holder(name)? {
            Some(side) => side.get(name),
            None => Ok(None),
        }
    }

    fn get_unprompted(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
        match self.holder(name)? {
            Some(side) => side.get_unprompted(name),
            None => Ok(None),
        }
    }

    fn contains(&self, name: &str) -> Result<bool, VaultError> {
        Ok(self.holder(name)?.is_some())
    }

    fn delete(&self, name: &str) -> Result<(), VaultError> {
        match self.holder(name)? {
            Some(side) => side.delete(name),
            None => Ok(()),
        }
    }

    fn put_tagged(&self, name: &str, bytes: &[u8], tag: &ItemTag) -> Result<(), VaultError> {
        self.side(name)?.put_tagged(name, bytes, tag)
    }

    fn tag_of(&self, name: &str) -> Result<Option<ItemTag>, VaultError> {
        match self.holder(name)? {
            Some(side) => side.tag_of(name),
            None => Ok(None),
        }
    }

    /// Within the side that holds `from` when `to` is absent or on that side too; across sides
    /// only by copy (both sides hold the same bytes for a sealed item).
    fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
        let from_side = self.holder(from)?.ok_or(VaultError::NotFound)?;
        // Nothing under `to`: the item is moved where it is, wherever a new one would go now (a
        // refresh can drop the kept key and leave a stage in a file beside a keychain that answers).
        let Some(to_side) = self.holder(to)? else {
            return from_side.rename(from, to);
        };
        if std::ptr::addr_eq(from_side, to_side) {
            return from_side.rename(from, to);
        }
        if from_side.kind().unlocks_itself() != to_side.kind().unlocks_itself() {
            return Err(VaultError::Unavailable(
                "a staged master key and the kept one are in stores that keep them differently"
                    .into(),
            ));
        }
        let bytes = zeroize::Zeroizing::new(from_side.get(from)?.ok_or(VaultError::NotFound)?);
        match from_side.tag_of(from)? {
            Some(tag) => to_side.put_tagged(to, &bytes, &tag)?,
            None => to_side.put(to, &bytes)?,
        }
        from_side.delete(from)
    }

    fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
        // Where it is, or where it goes, is decided again inside the lock: a claimer that waited
        // finds the item the one before it made, on the side it made it.
        holding_lock(&self.claim_lock, || {
            self.side(name)?.claim_secret(name, bytes)
        })?
    }
}

// ─── Reconnecting ───────────────────────────────────────────────────────────────

/// Connects the platform store.
pub type Connect = Box<dyn Fn() -> Result<Box<dyn SecretStore>, VaultError> + Send + Sync>;

/// A platform store reached over a connection — the Linux Secret Service — connected when first
/// needed and again whenever it was not reached, rather than once when the service starts.
///
/// Asked once, a keyring that was slow to start at login, or a session that gained one later,
/// would leave the store absent for the life of the process, and a key kept there would look like
/// no key at all. So every call connects if it is not connected, and a call that fails drops the
/// connection for the next to make again.
///
/// While it cannot be reached, whether it holds an item is still answered, from a marker kept
/// beside the sealed files (`<scid>.platform`): with a marker, the call is refused, because the
/// key may be there and only the service is missing; without one, it does not hold the item, so a
/// computer that has no Secret Service at all keeps working from its files. A new item goes to the
/// file only while the service cannot be reached ([`PlacedStore`]).
///
/// The marker is written, and synced to disk with its folder, before the service is asked to keep an
/// item, and removed only once the service says the item is not there: after a write that failed,
/// or when it is next asked. So a stop, a power loss or a reply that is lost can leave a marker with
/// no item, never an item with no marker.
/// Writing and removing it are done under a lock of their own ([`MARKER_LOCK`]), so one process
/// cannot remove the mark of an item another is about to keep.
pub struct Reconnecting {
    kind: StoreKind,
    markers: PathBuf,
    connect: Connect,
    store: Mutex<Option<Arc<dyn SecretStore>>>,
}

impl Reconnecting {
    pub fn new(kind: StoreKind, markers: impl Into<PathBuf>, connect: Connect) -> Self {
        Reconnecting {
            kind,
            markers: markers.into(),
            connect,
            store: Mutex::new(None),
        }
    }

    fn reach(&self) -> Result<Arc<dyn SecretStore>, VaultError> {
        let mut store = self.store.lock().unwrap_or_else(|e| e.into_inner());
        if let Some(connected) = store.as_ref() {
            return Ok(connected.clone());
        }
        let connected: Arc<dyn SecretStore> = Arc::from((self.connect)()?);
        *store = Some(connected.clone());
        Ok(connected)
    }

    /// The answer of `call` on the connected store; a failure drops the connection, so the next
    /// call connects again.
    fn on<T>(
        &self,
        connected: &Arc<dyn SecretStore>,
        call: impl FnOnce(&dyn SecretStore) -> Result<T, VaultError>,
    ) -> Result<T, VaultError> {
        let answer = call(connected.as_ref());
        if answer.is_err() {
            *self.store.lock().unwrap_or_else(|e| e.into_inner()) = None;
        }
        answer
    }

    fn marker(&self, name: &str) -> PathBuf {
        self.markers.join(format!("{}.platform", stem(name)))
    }

    /// The marker of `name`, on disk when this answers: the file and the folder's entry for it are
    /// both synced, so a power loss after the platform has the item does not take the marker.
    fn mark(&self, name: &str) -> Result<(), VaultError> {
        std::fs::create_dir_all(&self.markers).map_err(io)?;
        std::fs::File::create(self.marker(name))
            .and_then(|marker| marker.sync_all())
            .and_then(|()| sync_dir(&self.markers))
            .map_err(io)
    }

    fn marking<T>(&self, work: impl FnOnce() -> Result<T, VaultError>) -> Result<T, VaultError> {
        holding_lock(&self.markers.join(MARKER_LOCK), work)?
    }

    /// `write`, which makes the item `name`, with its marker already on disk. A write that fails
    /// takes the marker back only where the service then says nothing is kept.
    fn placing<T>(
        &self,
        name: &str,
        write: impl FnOnce(&dyn SecretStore) -> Result<T, VaultError>,
    ) -> Result<T, VaultError> {
        let connected = self.reach()?;
        self.marking(|| {
            self.mark(name)?;
            let answer = self.on(&connected, write);
            if answer.is_err() && matches!(connected.contains(name), Ok(false)) {
                if let Err(e) = self.unmark(name) {
                    log::warn!("custody: a placement marker was not removed: {e}");
                }
            }
            answer
        })
    }

    /// Brings the marker of `name` in line with what the service just answered. The answer
    /// stands whether or not the marker could be changed.
    fn reconcile(&self, connected: &Arc<dyn SecretStore>, name: &str, there: bool) -> bool {
        if matches!(self.marked(name), Ok(marked) if marked == there) {
            return there;
        }
        // Asked again under the lock: a write in another process may have finished since.
        let again = self.marking(|| {
            let there = self.on(connected, |store| store.contains(name))?;
            if there {
                self.mark(name)?;
            } else {
                self.unmark(name)?;
            }
            Ok(there)
        });
        again.unwrap_or_else(|e| {
            log::warn!("custody: a placement marker was not brought up to date: {e}");
            there
        })
    }

    fn unmark(&self, name: &str) -> Result<(), VaultError> {
        match std::fs::remove_file(self.marker(name)) {
            Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(io(e)),
            _ => Ok(()),
        }
    }

    fn marked(&self, name: &str) -> Result<bool, VaultError> {
        match std::fs::metadata(self.marker(name)) {
            Ok(_) => Ok(true),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(false),
            Err(e) => Err(io(e)),
        }
    }

    /// While the store cannot be reached: an item it was given is refused, anything else is absent.
    fn unreached<T>(&self, name: &str, why: VaultError, absent: T) -> Result<T, VaultError> {
        if self.marked(name)? {
            Err(VaultError::Unavailable(format!(
                "this master key is kept in the platform store, which is not answering: {why}"
            )))
        } else {
            Ok(absent)
        }
    }
}

impl SecretStore for Reconnecting {
    fn kind(&self) -> StoreKind {
        self.kind
    }

    fn kind_of(&self, _: &str) -> Result<StoreKind, VaultError> {
        Ok(self.kind)
    }

    fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
        self.placing(name, |store| store.put(name, bytes))
    }

    /// Marked whether this claim won or not: either way the store now keeps an item there.
    fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
        let connected = self.reach()?;
        let made = self.on(&connected, |store| store.claim_public(name, bytes))?;
        self.mark(name)?;
        Ok(made)
    }

    fn put_tagged(&self, name: &str, bytes: &[u8], tag: &ItemTag) -> Result<(), VaultError> {
        self.placing(name, |store| store.put_tagged(name, bytes, tag))
    }

    fn tag_of(&self, name: &str) -> Result<Option<ItemTag>, VaultError> {
        match self.reach() {
            Ok(connected) => self.on(&connected, |store| store.tag_of(name)),
            Err(why) => self.unreached(name, why, None),
        }
    }

    fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
        // Marked before the move, so a crash leaves a marker beside whichever name holds it.
        self.placing(to, |store| {
            store.rename(from, to)?;
            self.unmark(from)
        })
    }

    fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
        match self.reach() {
            Ok(connected) => self.on(&connected, |store| store.get(name)),
            Err(why) => self.unreached(name, why, None),
        }
    }

    fn get_unprompted(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
        match self.reach() {
            Ok(connected) => self.on(&connected, |store| store.get_unprompted(name)),
            Err(why) => self.unreached(name, why, None),
        }
    }

    fn contains(&self, name: &str) -> Result<bool, VaultError> {
        match self.reach() {
            Ok(connected) => {
                let there = self.on(&connected, |store| store.contains(name))?;
                Ok(self.reconcile(&connected, name, there))
            }
            Err(why) => self.unreached(name, why, false),
        }
    }

    fn delete(&self, name: &str) -> Result<(), VaultError> {
        match self.reach() {
            Ok(connected) => self.marking(|| {
                self.on(&connected, |store| store.delete(name))?;
                self.unmark(name)
            }),
            // Never given the item: nothing to delete, and no marker to remove.
            Err(why) => self.unreached(name, why, ()),
        }
    }

    fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
        self.placing(name, |store| store.claim_secret(name, bytes))
    }

    fn reachable(&self) -> bool {
        self.reach().is_ok()
    }
}

/// `inner` with `prefix` in front of every name: two universes' apps over one platform store keep
/// their items apart (an empty `prefix` changes nothing).
pub struct Namespaced {
    prefix: &'static str,
    inner: Box<dyn SecretStore>,
}

impl Namespaced {
    pub fn new(prefix: &'static str, inner: Box<dyn SecretStore>) -> Self {
        Namespaced { prefix, inner }
    }

    fn name(&self, name: &str) -> String {
        format!("{}{name}", self.prefix)
    }
}

impl SecretStore for Namespaced {
    fn kind(&self) -> StoreKind {
        self.inner.kind()
    }
    fn kind_of(&self, name: &str) -> Result<StoreKind, VaultError> {
        self.inner.kind_of(&self.name(name))
    }
    fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
        self.inner.put(&self.name(name), bytes)
    }
    fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
        self.inner.claim_public(&self.name(name), bytes)
    }
    fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
        self.inner.get(&self.name(name))
    }
    fn get_unprompted(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
        self.inner.get_unprompted(&self.name(name))
    }
    fn contains(&self, name: &str) -> Result<bool, VaultError> {
        self.inner.contains(&self.name(name))
    }
    fn delete(&self, name: &str) -> Result<(), VaultError> {
        self.inner.delete(&self.name(name))
    }
    fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
        self.inner.claim_secret(&self.name(name), bytes)
    }
    fn reachable(&self) -> bool {
        self.inner.reachable()
    }
    fn put_tagged(&self, name: &str, bytes: &[u8], tag: &ItemTag) -> Result<(), VaultError> {
        self.inner.put_tagged(&self.name(name), bytes, tag)
    }
    fn tag_of(&self, name: &str) -> Result<Option<ItemTag>, VaultError> {
        self.inner.tag_of(&self.name(name))
    }
    fn rename(&self, from: &str, to: &str) -> Result<(), VaultError> {
        self.inner.rename(&self.name(from), &self.name(to))
    }
}

/// The store this computer offers: a [`PlacedStore`] over the sealed files in `fallback_dir` and
/// the platform's store. An item already kept on one side stays there. A new item goes, on macOS,
/// to the keychain, unless this build lacks the keychain entitlement (an unsigned or
/// ad-hoc-signed build), then to that file, sealed under a passphrase; on Linux, to the Secret
/// Service, else to that file.
pub fn system_store(fallback_dir: PathBuf, universe: Universe) -> Box<dyn SecretStore> {
    let platform = platform_store(&fallback_dir, secret_namespace(universe));
    let claim_lock = fallback_dir.join(PLACEMENT_LOCK);
    Box::new(PlacedStore::new(
        Box::new(FileStore::new(fallback_dir)),
        platform,
        claim_lock,
    ))
}

/// A [`Reconnecting`] store over the connection `connect` makes, whose item names start with
/// `namespace`. The prefix goes beneath the markers, so they are named from the plain item names
/// (`stem` knows only those) and a kept and a staged item never share one.
#[cfg_attr(not(any(test, target_os = "linux")), allow(dead_code))]
fn namespaced_reconnecting(
    kind: StoreKind,
    markers: PathBuf,
    namespace: &'static str,
    connect: Connect,
) -> Reconnecting {
    Reconnecting::new(
        kind,
        markers,
        Box::new(move || {
            connect()
                .map(|store| Box::new(Namespaced::new(namespace, store)) as Box<dyn SecretStore>)
        }),
    )
}

/// The keychain, when this build can use it; the Secret Service, reached whenever it answers
/// ([`Reconnecting`], its markers beside the sealed files in `dir`).
#[cfg_attr(not(target_os = "linux"), allow(unused_variables))]
fn platform_store(dir: &std::path::Path, namespace: &'static str) -> Option<Box<dyn SecretStore>> {
    #[cfg(target_os = "macos")]
    {
        if keychain_usable(keychain_store::write_status(PROBE_NAME)) {
            return Some(Box::new(Namespaced::new(
                namespace,
                Box::new(KeychainStore),
            )));
        }
        log::warn!(
            "custody: the data-protection keychain needs an entitlement this build lacks; keeping \
             the master key sealed in a file behind a passphrase"
        );
    }
    #[cfg(target_os = "linux")]
    {
        if let Err(e) = SecretServiceStore::connect(dir) {
            log::warn!(
                "custody: no Secret Service yet ({e}); a new key goes to a sealed file until one \
                 answers"
            );
        }
        return Some(Box::new(namespaced_reconnecting(
            StoreKind::SecretService,
            dir.to_path_buf(),
            namespace,
            Box::new({
                let dir = dir.to_path_buf();
                move || {
                    SecretServiceStore::connect(&dir)
                        .map(|store| Box::new(store) as Box<dyn SecretStore>)
                }
            }),
        )));
    }
    #[allow(unreachable_code)]
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    /// One platform store (a keychain) both universes' apps on a computer reach.
    struct Shared(Arc<MemoryStore>);

    impl SecretStore for Shared {
        fn kind(&self) -> StoreKind {
            self.0.kind()
        }
        fn kind_of(&self, name: &str) -> Result<StoreKind, VaultError> {
            self.0.kind_of(name)
        }
        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            self.0.put(name, bytes)
        }
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            self.0.claim_public(name, bytes)
        }
        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            self.0.get(name)
        }
        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            self.0.contains(name)
        }
        fn delete(&self, name: &str) -> Result<(), VaultError> {
            self.0.delete(name)
        }
        fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
            self.0.claim_secret(name, bytes)
        }
    }

    #[test]
    fn two_universes_keep_their_items_apart_in_one_platform_store() {
        let platform = Arc::new(MemoryStore::new());
        let on = |universe: Universe| {
            Namespaced::new(
                secret_namespace(universe),
                Box::new(Shared(platform.clone())),
            )
        };
        let (production, staging, development) = (
            on(Universe::Production),
            on(Universe::Staging),
            on(Universe::Development),
        );
        let name = item_name("QmScid");

        // A build made before the universes split kept its key under the bare name: it was a
        // staging build, so staging finds the key and production does not.
        platform.put(&name, b"key from before the split").unwrap();
        assert_eq!(
            staging.get(&name).unwrap().unwrap(),
            b"key from before the split"
        );
        assert!(!production.contains(&name).unwrap());
        assert_eq!(production.get(&name).unwrap(), None);

        production.put(&name, b"production key").unwrap();
        assert_eq!(
            staging.get(&name).unwrap().unwrap(),
            b"key from before the split"
        );
        staging.delete(&name).unwrap();
        assert_eq!(production.get(&name).unwrap().unwrap(), b"production key");
        assert!(platform.contains(&format!("production:{name}")).unwrap());

        assert!(!development.contains(&name).unwrap());
        development.put(&name, b"development key").unwrap();
        assert!(platform.contains(&format!("development:{name}")).unwrap());
        assert_eq!(production.get(&name).unwrap().unwrap(), b"production key");
        assert_eq!(development.get(&name).unwrap().unwrap(), b"development key");
    }

    #[test]
    fn a_device_key_that_is_not_base58_names_no_item() {
        assert!(enc_item_name("z6MkhaXgBZDvotDkL5257faiztiGiC2QtKLGpbnnEGta2doK").is_ok());
        for bad in [
            "",
            "../../escaped",
            "..",
            "z6Mk/x",
            "z6Mk\\x",
            "z6Mk.x",
            "z6Mk0OIl",
        ] {
            assert!(enc_item_name(bad).is_err(), "{bad:?} refused");
        }
        assert!(enc_item_name(&"z".repeat(129)).is_err(), "too long");
    }

    /// A store whose move cannot replace an item, as the keychain: the move to a name in use
    /// fails, and `refuse` names a (from, to) move that fails.
    #[derive(Default)]
    struct Slots {
        items: Mutex<std::collections::BTreeMap<String, &'static str>>,
        refuse: Mutex<Option<(String, String)>>,
    }

    impl Slots {
        fn with(items: &[(&str, &'static str)]) -> Self {
            let slots = Slots::default();
            for (name, value) in items {
                slots.items.lock().unwrap().insert((*name).into(), value);
            }
            slots
        }

        fn switch(&self, from: &str, to: &str) -> Result<(), VaultError> {
            move_over(
                from,
                to,
                |name| Ok(self.items.lock().unwrap().contains_key(name)),
                |name| {
                    self.items.lock().unwrap().remove(name);
                    Ok(())
                },
                |from, to| {
                    if self.refuse.lock().unwrap().as_ref() == Some(&(from.into(), to.into())) {
                        return Err(VaultError::Unavailable("refused".into()));
                    }
                    let mut items = self.items.lock().unwrap();
                    if items.contains_key(to) {
                        return Err(VaultError::Unavailable("duplicate item".into()));
                    }
                    let value = items.remove(from).ok_or(VaultError::NotFound)?;
                    items.insert(to.into(), value);
                    Ok(())
                },
            )
        }

        fn all(&self) -> Vec<(String, &'static str)> {
            let items = self.items.lock().unwrap();
            items.iter().map(|(k, v)| (k.clone(), *v)).collect()
        }
    }

    #[test]
    fn a_move_over_a_kept_item_that_fails_leaves_that_item_where_it_was() {
        let slots = Slots::with(&[("kept", "old"), ("staged", "new")]);
        *slots.refuse.lock().unwrap() = Some(("staged".into(), "kept".into()));
        assert!(slots.switch("staged", "kept").is_err());
        assert_eq!(
            slots.all(),
            [("kept".into(), "old"), ("staged".into(), "new")]
        );
        *slots.refuse.lock().unwrap() = None;
        slots.switch("staged", "kept").unwrap();
        assert_eq!(slots.all(), [("kept".into(), "new")]);
    }

    /// A stop between setting the kept item aside and the move leaves it under the third name:
    /// the next try puts it back if it fails again, and forgets it once it goes through.
    #[test]
    fn a_move_over_stopped_half_way_is_finished_or_undone_by_the_next() {
        let slots = Slots::with(&[("kept.previous", "old"), ("staged", "new")]);
        *slots.refuse.lock().unwrap() = Some(("staged".into(), "kept".into()));
        assert!(slots.switch("staged", "kept").is_err());
        assert_eq!(
            slots.all(),
            [("kept".into(), "old"), ("staged".into(), "new")]
        );

        let slots = Slots::with(&[("kept.previous", "old"), ("staged", "new")]);
        slots.switch("staged", "kept").unwrap();
        assert_eq!(slots.all(), [("kept".into(), "new")]);
    }

    #[test]
    fn a_move_over_with_nothing_to_move_touches_nothing() {
        let slots = Slots::with(&[("kept", "old")]);
        assert!(matches!(
            slots.switch("staged", "kept"),
            Err(VaultError::NotFound)
        ));
        assert_eq!(slots.all(), [("kept".into(), "old")]);
    }

    /// A file or link planted where a fixed temp name would be is never written through: the
    /// item is written to a fresh 0600 file and renamed into place.
    #[cfg(unix)]
    #[test]
    fn put_never_writes_through_a_planted_temp_file() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().unwrap();
        let store = FileStore::new(dir.path());
        let name = item_name("QmScid");
        let elsewhere = dir.path().join("elsewhere");
        std::fs::write(&elsewhere, b"untouched").unwrap();
        std::os::unix::fs::symlink(&elsewhere, dir.path().join("QmScid.bin.tmp")).unwrap();
        store.put(&name, b"secret").unwrap();
        assert_eq!(std::fs::read(&elsewhere).unwrap(), b"untouched");
        let path = dir.path().join("QmScid.bin");
        assert_eq!(std::fs::read(&path).unwrap(), b"secret");
        let mode = std::fs::metadata(&path).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o600);
        // Replacing it goes the same way, and leaves no temp file behind.
        store.put(&name, b"again").unwrap();
        assert_eq!(store.get(&name).unwrap().as_deref(), Some(&b"again"[..]));
        let left: Vec<_> = std::fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name().into_string().unwrap())
            .filter(|n| n.ends_with(".tmp") && n != "QmScid.bin.tmp")
            .collect();
        assert!(left.is_empty(), "{left:?}");
    }

    #[test]
    fn the_claim_lock_lets_one_claimer_through_at_a_time() {
        // Check-then-create with a gap between, as a Secret Service claim is: without the lock,
        // every claimer sees nothing there and creates. Each claimer opens the lock file itself,
        // as each custody process does, so this is the `flock` serialising them, not a mutex.
        use std::sync::atomic::{AtomicUsize, Ordering};
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("custody").join(CLAIM_LOCK);
        let items = Mutex::new(Vec::<u8>::new());
        let (inside, most_inside) = (AtomicUsize::new(0), AtomicUsize::new(0));
        let answers: Vec<u8> = std::thread::scope(|scope| {
            let claimers: Vec<_> = (0..8u8)
                .map(|i| {
                    let (path, items, inside, most_inside) = (&path, &items, &inside, &most_inside);
                    scope.spawn(move || {
                        holding_lock(path, || {
                            let now = inside.fetch_add(1, Ordering::SeqCst) + 1;
                            most_inside.fetch_max(now, Ordering::SeqCst);
                            let none = items.lock().unwrap().is_empty();
                            std::thread::sleep(std::time::Duration::from_millis(20));
                            if none {
                                items.lock().unwrap().push(i);
                            }
                            let kept = items.lock().unwrap()[0];
                            inside.fetch_sub(1, Ordering::SeqCst);
                            kept
                        })
                        .unwrap()
                    })
                })
                .collect();
            claimers.into_iter().map(|c| c.join().unwrap()).collect()
        });
        assert_eq!(most_inside.load(Ordering::SeqCst), 1);
        assert_eq!(items.lock().unwrap().len(), 1, "one item made");
        assert!(
            answers.iter().all(|a| *a == answers[0]),
            "every claimer got it"
        );
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = std::fs::metadata(&path).unwrap().permissions().mode();
            assert_eq!(mode & 0o777, 0o600);
        }
    }

    #[test]
    fn duplicates_are_settled_by_the_earliest_created_never_by_path_order() {
        // The path the old rule kept (shortest, then lowest) is the later item here.
        let items = [
            (1_700_000_050, "/org/freedesktop/secrets/collection/login/9"),
            (
                1_700_000_000,
                "/org/freedesktop/secrets/collection/login/10",
            ),
            (1_700_000_100, "/org/freedesktop/secrets/collection/login/2"),
        ];
        assert_eq!(chosen_item(items), Some(1));
        // Listed in another order, the same item.
        let mut reversed = items;
        reversed.reverse();
        assert_eq!(reversed[chosen_item(reversed).unwrap()], items[1]);
        // Created in the same second: the path decides, the same way for every claimer.
        let tied = [(5, "/b"), (5, "/a"), (6, "/0")];
        assert_eq!(chosen_item(tied), Some(1));
        assert_eq!(chosen_item(std::iter::empty()), None);
    }

    #[test]
    fn a_file_store_keeps_one_item_per_identity_readable_only_by_its_owner() {
        let dir = tempfile::tempdir().unwrap();
        let store = FileStore::new(dir.path().join("custody"));
        let name = item_name("QmScid");
        assert_eq!(store.get(&name).unwrap(), None);
        store.put(&name, b"one").unwrap();
        store.put(&name, b"two").unwrap();
        assert_eq!(store.get(&name).unwrap().as_deref(), Some(&b"two"[..]));
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = std::fs::metadata(dir.path().join("custody/QmScid.bin"))
                .unwrap()
                .permissions()
                .mode();
            assert_eq!(mode & 0o777, 0o600);
        }
        store.delete(&name).unwrap();
        store.delete(&name).unwrap();
        assert_eq!(store.get(&name).unwrap(), None);
    }

    /// An item kept as it is (`put_tagged`, for a store that unlocks itself) is the raw master
    /// key: a store that keeps only sealed items refuses it rather than writing it down, whoever
    /// asks — the file, a memory store standing in for one, and a placed store whose new items
    /// go to the file.
    #[test]
    fn a_store_of_sealed_items_refuses_an_item_kept_as_it_is() {
        let dir = tempfile::tempdir().unwrap();
        let custody = dir.path().join("custody");
        let name = item_name("QmScid");
        let tag = ItemTag {
            index: 0,
            owner: None,
        };
        let raw = [9u8; 32];
        let file = FileStore::new(&custody);
        assert!(matches!(
            file.put_tagged(&name, &raw, &tag),
            Err(VaultError::Unavailable(_))
        ));
        assert!(!custody.join("QmScid.bin").exists());
        let placed = PlacedStore::new(
            Box::new(FileStore::new(&custody)),
            None,
            custody.join(PLACEMENT_LOCK),
        );
        assert!(placed.put_tagged(&name, &raw, &tag).is_err());
        assert!(!custody.join("QmScid.bin").exists());
        for kind in [StoreKind::File, StoreKind::SecretService, StoreKind::Memory] {
            let memory = MemoryStore::as_kind(kind);
            assert!(memory.put_tagged(&name, &raw, &tag).is_err(), "{kind:?}");
            assert!(memory.all_bytes().is_empty());
        }
        // The keychain keeps it, with its tag.
        let keychain = MemoryStore::as_kind(StoreKind::Keychain);
        keychain.put_tagged(&name, &raw, &tag).unwrap();
        assert_eq!(keychain.tag_of(&name).unwrap(), Some(tag));
    }

    #[test]
    fn a_file_store_says_whether_it_holds_an_item_without_reading_it() {
        let dir = tempfile::tempdir().unwrap();
        let store = FileStore::new(dir.path().join("custody"));
        let name = item_name("QmScid");
        // Before the folder exists at all.
        assert!(!store.contains(&name).unwrap());
        store.put(&name, b"sealed bytes").unwrap();
        assert!(store.contains(&name).unwrap());
        assert!(!store.contains(&item_name("QmOther")).unwrap());
        #[cfg(unix)]
        {
            // With the file unreadable, a read fails and `contains` still answers: it looks at the
            // directory entry, never at the bytes. (Root reads anything, so the read is only
            // asserted to fail where it can.)
            use std::os::unix::fs::PermissionsExt;
            let path = dir.path().join("custody/QmScid.bin");
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o000)).unwrap();
            if std::fs::read(&path).is_err() {
                assert!(store.get(&name).is_err());
            }
            assert!(store.contains(&name).unwrap());
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o600)).unwrap();
        }
        store.delete(&name).unwrap();
        assert!(!store.contains(&name).unwrap());
    }

    /// A custody enc key, a kept master key and a staged one rest in three files, even when the
    /// device key and the scid are the same string: the enc file is never read as a master key,
    /// and a promote or a forget of the master keys leaves it.
    #[test]
    fn a_custody_enc_key_file_is_never_a_kept_or_a_staged_master_key() {
        let dir = tempfile::tempdir().unwrap();
        let store = FileStore::new(dir.path());
        let (kept, staged, enc) = (
            item_name("QmSame"),
            staged_name("QmSame"),
            enc_item_name("QmSame").unwrap(),
        );
        assert_eq!(&store.claim_secret(&enc, b"enc").unwrap()[..], b"enc");
        assert!(!store.contains(&kept).unwrap());
        assert!(!store.contains(&staged).unwrap());
        assert_eq!(store.get(&kept).unwrap(), None);
        store.put(&kept, b"kept").unwrap();
        store.put(&staged, b"staged").unwrap();
        let mut files: Vec<_> = std::fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name().into_string().unwrap())
            .collect();
        files.sort();
        assert_eq!(files, ["QmSame.bin", "QmSame.enc", "QmSame.staged.bin"]);
        store.rename(&staged, &kept).unwrap();
        assert_eq!(store.get(&kept).unwrap().as_deref(), Some(&b"staged"[..]));
        store.delete(&kept).unwrap();
        assert_eq!(store.get(&enc).unwrap().as_deref(), Some(&b"enc"[..]));
        // Claimed again, the enc key is the one kept.
        assert_eq!(&store.claim_secret(&enc, b"other").unwrap()[..], b"enc");
    }

    /// The four items one base58 string can name — a kept key, a staged key, a vault id, a custody
    /// enc key — are four files, each read back as its own.
    #[test]
    fn a_vault_id_an_enc_key_and_the_master_key_slots_are_four_files() {
        let dir = tempfile::tempdir().unwrap();
        let store = FileStore::new(dir.path());
        let names = [
            item_name("QmSame"),
            staged_name("QmSame"),
            vault_id_name("QmSame"),
            enc_item_name("QmSame").unwrap(),
        ];
        assert!(store.claim_public(&names[2], b"vault").unwrap());
        assert_eq!(&store.claim_secret(&names[3], b"enc").unwrap()[..], b"enc");
        store.put(&names[0], b"kept").unwrap();
        store.put(&names[1], b"staged").unwrap();
        store.put(&names[3], b"enc").unwrap();
        let mut files: Vec<_> = std::fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name().into_string().unwrap())
            .collect();
        files.sort();
        assert_eq!(
            files,
            [
                "QmSame.bin",
                "QmSame.enc",
                "QmSame.staged.bin",
                "QmSame.vault.bin"
            ]
        );
        for (name, bytes) in names
            .iter()
            .zip([&b"kept"[..], b"staged", b"vault", b"enc"])
        {
            assert_eq!(store.get(name).unwrap().as_deref(), Some(bytes), "{name}");
        }
        // No claim takes a name another kind already holds.
        assert!(!store.claim_public(&names[2], b"other").unwrap());
        assert_eq!(
            &store.claim_secret(&names[3], b"other").unwrap()[..],
            b"enc"
        );
        store.delete(&names[0]).unwrap();
        assert!(store.contains(&names[2]).unwrap() && store.contains(&names[3]).unwrap());
    }

    /// The Secret Service's marker for a custody enc key is its own: while the service is down, an
    /// identity whose scid is the device key's string is still absent, not refused.
    #[test]
    fn a_custody_enc_key_marker_is_not_a_master_keys_marker() {
        let dir = tempfile::tempdir().unwrap();
        let keyring = Keyring::new(true);
        let store = keyring.store(dir.path());
        store
            .claim_secret(&enc_item_name("QmSame").unwrap(), b"enc")
            .unwrap();
        // A store that never reached the service: the one above keeps its connection.
        keyring.set_up(false);
        let down = keyring.store(dir.path());
        assert!(down.contains(&enc_item_name("QmSame").unwrap()).is_err());
        assert!(!down.contains(&item_name("QmSame")).unwrap());
        assert!(!down.contains(&staged_name("QmSame")).unwrap());
    }

    #[test]
    fn only_a_missing_entitlement_moves_macos_off_the_keychain() {
        // errSecMissingEntitlement: the build cannot use the data-protection keychain at all.
        assert!(!keychain_usable(ERR_SEC_MISSING_ENTITLEMENT));
        assert!(!keychain_usable(-34018));
        // errSecSuccess, errSecItemNotFound, errSecInteractionNotAllowed: the keychain answered.
        for status in [0, -25300, -25308] {
            assert!(keychain_usable(status), "{status}");
        }
        // Any other error (errSecAuthFailed, errSecNotAvailable, errSecUserCanceled, errSecParam)
        // keeps the keychain: none is known to be permanent, and its calls report it as it comes.
        for status in [-25293, -25291, -128, -50] {
            assert!(keychain_usable(status), "{status}");
        }
    }

    /// A claim makes the item only where none is kept, and never replaces one: in a file, in
    /// memory, and through a placed store (on the platform side, and on the file side when there
    /// is no platform store).
    #[test]
    fn a_claim_makes_an_item_only_where_none_is_kept() {
        let dir = tempfile::tempdir().unwrap();
        let name = vault_id_name("QmScid");
        let file = FileStore::new(dir.path().join("custody"));
        let memory = MemoryStore::as_kind(StoreKind::Keychain);
        let platform = Arc::new(MemoryStore::as_kind(StoreKind::Keychain));
        let placed = PlacedStore::new(
            Box::new(FileStore::new(dir.path().join("placed"))),
            Some(Box::new(Session(platform.clone()))),
            dir.path().join("placed").join(PLACEMENT_LOCK),
        );
        // The lock file of the file-only store sits beside its folder, so the folder holds only the
        // claimed item.
        let placed_file = PlacedStore::new(
            Box::new(FileStore::new(dir.path().join("only"))),
            None,
            dir.path().join(PLACEMENT_LOCK),
        );
        let stores: [&dyn SecretStore; 4] = [&file, &memory, &placed, &placed_file];
        for store in stores {
            assert!(store.claim_public(&name, b"first").unwrap());
            assert!(!store.claim_public(&name, b"second").unwrap());
            assert_eq!(store.get(&name).unwrap().as_deref(), Some(&b"first"[..]));
        }
        assert_eq!(platform.get(&name).unwrap().as_deref(), Some(&b"first"[..]));
        assert!(!dir.path().join("placed/QmScid.vault.bin").exists());
        assert!(dir.path().join("only/QmScid.vault.bin").exists());
        // No temp file of a claim is left beside the item.
        for folder in ["custody", "only"] {
            let left: Vec<_> = std::fs::read_dir(dir.path().join(folder))
                .unwrap()
                .map(|e| e.unwrap().file_name().into_string().unwrap())
                .collect();
            assert_eq!(left, vec!["QmScid.vault.bin".to_string()], "{folder}");
        }
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mode = std::fs::metadata(dir.path().join("custody/QmScid.vault.bin"))
                .unwrap()
                .permissions()
                .mode();
            assert_eq!(mode & 0o777, 0o600);
        }
    }

    /// Many claims at once on one file name: exactly one makes it, and the name holds its bytes.
    #[test]
    fn of_claims_on_one_file_at_once_exactly_one_makes_it() {
        let dir = tempfile::tempdir().unwrap();
        let name = vault_id_name("QmScid");
        let start = Arc::new(std::sync::Barrier::new(8));
        let claims: Vec<_> = (0..8u8)
            .map(|n| {
                let (dir, name, start) = (dir.path().to_path_buf(), name.clone(), start.clone());
                std::thread::spawn(move || {
                    let store = FileStore::new(dir);
                    start.wait();
                    (n, store.claim_public(&name, &[n; 4]).unwrap())
                })
            })
            .collect();
        let won: Vec<u8> = claims
            .into_iter()
            .map(|c| c.join().unwrap())
            .filter(|(_, made)| *made)
            .map(|(n, _)| n)
            .collect();
        assert_eq!(won.len(), 1);
        let kept = FileStore::new(dir.path()).get(&name).unwrap().unwrap();
        assert_eq!(kept, vec![won[0]; 4]);
    }

    /// The Secret Service may keep two items under one name while claims are under way: the one
    /// created strictly first holds it, whatever order they are listed in, and one created later
    /// never displaces it. Two created first in the same second hold it neither.
    #[test]
    fn of_items_kept_under_one_name_the_one_created_strictly_first_holds_it() {
        assert_eq!(first_created(&[]), Holder::None);
        assert_eq!(first_created(&[7]), Holder::One(0));
        assert_eq!(first_created(&[9, 7]), Holder::One(1));
        assert_eq!(first_created(&[7, 9, 8]), Holder::One(0));
        assert_eq!(first_created(&[7, 7]), Holder::Tied);
        assert_eq!(first_created(&[8, 7, 9, 7]), Holder::Tied);
        assert_eq!(first_created(&[6, 7, 7]), Holder::One(0));
    }

    #[test]
    fn a_memory_store_says_whether_it_holds_an_item() {
        let store = MemoryStore::new();
        let name = item_name("QmScid");
        assert!(!store.contains(&name).unwrap());
        store.put(&name, b"bytes").unwrap();
        assert!(store.contains(&name).unwrap());
        assert!(!store.contains(&item_name("QmOther")).unwrap());
        store.delete(&name).unwrap();
        assert!(!store.contains(&name).unwrap());
    }

    /// The keychain keeps an item's tag in its comment: the index alone for a kept key, and the
    /// staging flow's token after it for a staged one. A comment written before tokens were
    /// kept reads as a tag with no owner; an owner that does not read as a token is none.
    #[test]
    fn the_keychain_comment_carries_the_index_and_the_owner() {
        let kept = ItemTag {
            index: 3,
            owner: None,
        };
        assert_eq!(tag_comment(&kept), "coasys-master-index:3");
        assert_eq!(comment_tag(&tag_comment(&kept)), Some(kept));
        let mut token = [0u8; 16];
        token[0] = 0xab;
        token[15] = 0x01;
        let staged = ItemTag {
            index: 4,
            owner: Some(StageToken(token)),
        };
        assert_eq!(
            tag_comment(&staged),
            "coasys-master-index:4;owner:ab000000000000000000000000000001"
        );
        assert_eq!(comment_tag(&tag_comment(&staged)), Some(staged));
        assert_eq!(
            comment_tag("coasys-master-index:4;owner:not-a-token"),
            Some(ItemTag {
                index: 4,
                owner: None
            })
        );
        assert_eq!(comment_tag("coasys-master-index:x;owner:"), None);
        assert_eq!(comment_tag("another app's comment"), None);
    }

    /// One keyring behind a connection that can be down: every connect reaches the same items.
    struct Keyring {
        items: Arc<MemoryStore>,
        up: Arc<std::sync::atomic::AtomicBool>,
    }

    struct Session(Arc<MemoryStore>);

    impl SecretStore for Session {
        fn kind(&self) -> StoreKind {
            StoreKind::SecretService
        }
        fn kind_of(&self, _: &str) -> Result<StoreKind, VaultError> {
            Ok(StoreKind::SecretService)
        }
        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            self.0.put(name, bytes)
        }
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            self.0.claim_public(name, bytes)
        }
        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            self.0.get(name)
        }
        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            self.0.contains(name)
        }
        fn delete(&self, name: &str) -> Result<(), VaultError> {
            self.0.delete(name)
        }
        fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
            self.0.claim_secret(name, bytes)
        }
    }

    impl Keyring {
        fn new(up: bool) -> Self {
            Keyring {
                items: Arc::new(MemoryStore::new()),
                up: Arc::new(std::sync::atomic::AtomicBool::new(up)),
            }
        }
        fn set_up(&self, up: bool) {
            self.up.store(up, std::sync::atomic::Ordering::SeqCst);
        }
        fn store(&self, markers: &std::path::Path) -> Reconnecting {
            let (items, up) = (self.items.clone(), self.up.clone());
            Reconnecting::new(
                StoreKind::SecretService,
                markers,
                Box::new(move || {
                    if up.load(std::sync::atomic::Ordering::SeqCst) {
                        Ok(Box::new(Session(items.clone())) as Box<dyn SecretStore>)
                    } else {
                        Err(VaultError::Unavailable("no Secret Service".into()))
                    }
                }),
            )
        }
    }

    /// A Secret Service whose next write fails, after keeping the item or without; and which
    /// notes whether the marker was there when each write reached it.
    #[derive(Default)]
    struct Faulty {
        items: MemoryStore,
        fail: Mutex<Option<bool>>,
        down: std::sync::atomic::AtomicBool,
        marker: PathBuf,
        marked_at_write: Mutex<Vec<bool>>,
    }

    struct FaultySession(Arc<Faulty>);

    impl SecretStore for FaultySession {
        fn kind(&self) -> StoreKind {
            StoreKind::SecretService
        }
        fn kind_of(&self, _: &str) -> Result<StoreKind, VaultError> {
            Ok(StoreKind::SecretService)
        }
        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            let marked = self.0.marker.exists();
            self.0.marked_at_write.lock().unwrap().push(marked);
            match self.0.fail.lock().unwrap().take() {
                None => self.0.items.put(name, bytes),
                Some(kept) => {
                    if kept {
                        self.0.items.put(name, bytes)?;
                    }
                    Err(VaultError::Unavailable("the reply was lost".into()))
                }
            }
        }
        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            self.0.items.get(name)
        }
        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            self.0.items.contains(name)
        }
        fn delete(&self, name: &str) -> Result<(), VaultError> {
            self.0.items.delete(name)
        }
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            self.0.items.claim_public(name, bytes)
        }
        fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
            self.0.items.claim_secret(name, bytes)
        }
    }

    fn faulty(markers: &std::path::Path, name: &str) -> (Arc<Faulty>, Reconnecting) {
        let service = Arc::new(Faulty {
            marker: markers.join(format!("{}.platform", stem(name))),
            ..Faulty::default()
        });
        let reached = service.clone();
        let store = Reconnecting::new(
            StoreKind::SecretService,
            markers,
            Box::new(move || {
                if reached.down.load(std::sync::atomic::Ordering::SeqCst) {
                    return Err(VaultError::Unavailable("no Secret Service".into()));
                }
                Ok(Box::new(FaultySession(reached.clone())) as Box<dyn SecretStore>)
            }),
        );
        (service, store)
    }

    /// The same folder and service as a later process finds them while the service is down.
    fn later_down(service: &Arc<Faulty>, markers: &std::path::Path) -> Reconnecting {
        service
            .down
            .store(true, std::sync::atomic::Ordering::SeqCst);
        Reconnecting::new(
            StoreKind::SecretService,
            markers,
            Box::new(|| Err(VaultError::Unavailable("no Secret Service".into()))),
        )
    }

    /// The marker is on disk before the platform is asked to keep the item, so a stop at any
    /// point after leaves the item refused, not absent, while the service is down.
    #[test]
    fn a_placement_is_marked_before_the_secret_service_keeps_the_item() {
        let dir = tempfile::tempdir().unwrap();
        let name = staged_name("QmScid");
        let (service, store) = faulty(dir.path(), &name);
        store.put(&name, b"sealed").unwrap();
        assert_eq!(*service.marked_at_write.lock().unwrap(), [true]);
    }

    /// The marker has to be on disk, not only written, before the platform is asked: where it
    /// cannot be synced the item is not sent at all. A folder that can be written and not opened
    /// takes the marker and refuses the sync (not for root, which opens it anyway).
    #[cfg(unix)]
    #[test]
    fn an_item_is_not_sent_to_the_platform_while_its_marker_cannot_be_synced() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().unwrap();
        let markers = dir.path().join("custody");
        std::fs::create_dir(&markers).unwrap();
        let name = staged_name("QmScid");
        let (service, store) = faulty(&markers, &name);
        let mode = |m| std::fs::set_permissions(&markers, std::fs::Permissions::from_mode(m));
        mode(0o300).unwrap();
        if std::fs::File::open(&markers).is_ok() {
            mode(0o700).unwrap();
            return;
        }
        let answer = store.put(&name, b"sealed");
        mode(0o700).unwrap();
        assert!(answer.is_err());
        assert!(service.marked_at_write.lock().unwrap().is_empty());
    }

    #[test]
    fn a_write_that_kept_the_item_and_then_failed_leaves_it_marked() {
        let dir = tempfile::tempdir().unwrap();
        let name = staged_name("QmScid");
        let (service, store) = faulty(dir.path(), &name);
        *service.fail.lock().unwrap() = Some(true);
        assert!(store.put(&name, b"sealed").is_err());
        assert!(later_down(&service, dir.path()).contains(&name).is_err());
    }

    #[test]
    fn a_write_that_kept_nothing_leaves_no_mark() {
        let dir = tempfile::tempdir().unwrap();
        let name = staged_name("QmScid");
        let (service, store) = faulty(dir.path(), &name);
        *service.fail.lock().unwrap() = Some(false);
        assert!(store.put(&name, b"sealed").is_err());
        assert!(!later_down(&service, dir.path()).contains(&name).unwrap());
    }

    /// A stop after the mark and before the item: the service's next answer clears it.
    #[test]
    fn a_mark_with_no_item_is_cleared_once_the_secret_service_answers() {
        let dir = tempfile::tempdir().unwrap();
        let name = staged_name("QmScid");
        let (service, store) = faulty(dir.path(), &name);
        std::fs::write(&service.marker, b"").unwrap();
        assert!(!store.contains(&name).unwrap());
        assert!(!later_down(&service, dir.path()).contains(&name).unwrap());
    }

    /// An item the service holds with no mark beside it is marked when it is next asked about.
    #[test]
    fn an_item_found_in_the_secret_service_is_marked() {
        let dir = tempfile::tempdir().unwrap();
        let name = item_name("QmScid");
        let (service, store) = faulty(dir.path(), &name);
        service.items.put(&name, b"sealed").unwrap();
        assert!(store.contains(&name).unwrap());
        assert!(later_down(&service, dir.path()).contains(&name).is_err());
    }

    /// A stage kept in a file, nothing in the kept slot, and a keychain that answers: the
    /// promote stays in the file, where the key is.
    #[test]
    fn a_staged_key_with_nothing_kept_is_promoted_where_it_is() {
        let dir = tempfile::tempdir().unwrap();
        let keychain = Arc::new(MemoryStore::as_kind(StoreKind::Keychain));
        let placed = PlacedStore::new(
            Box::new(FileStore::new(dir.path())),
            Some(Box::new(keychain.clone())),
            dir.path().join(PLACEMENT_LOCK),
        );
        let (staged, kept) = (staged_name("QmScid"), item_name("QmScid"));
        FileStore::new(dir.path()).put(&staged, b"sealed").unwrap();
        placed.rename(&staged, &kept).unwrap();
        assert_eq!(
            FileStore::new(dir.path()).get(&kept).unwrap().as_deref(),
            Some(&b"sealed"[..])
        );
        assert!(!placed.contains(&staged).unwrap());
        assert!(!keychain.contains(&kept).unwrap());
    }

    #[test]
    fn a_secret_service_that_was_down_at_start_is_used_once_it_answers() {
        let dir = tempfile::tempdir().unwrap();
        let keyring = Keyring::new(false);
        let placed = PlacedStore::new(
            Box::new(FileStore::new(dir.path())),
            Some(Box::new(keyring.store(dir.path()))),
            dir.path().join(PLACEMENT_LOCK),
        );
        // Down: a new item would go to the file.
        assert_eq!(placed.kind(), StoreKind::File);
        keyring.set_up(true);
        // Up: it goes to the Secret Service, and is found there.
        assert_eq!(placed.kind(), StoreKind::SecretService);
        let name = item_name("QmScid");
        placed.put(&name, b"sealed").unwrap();
        assert!(keyring.items.contains(&name).unwrap());
        assert!(!FileStore::new(dir.path()).contains(&name).unwrap());
        assert_eq!(placed.get(&name).unwrap().as_deref(), Some(&b"sealed"[..]));
    }

    #[test]
    fn a_promoted_staging_key_is_refused_not_absent_when_the_service_is_down_after_a_restart() {
        let dir = tempfile::tempdir().unwrap();
        let keyring = Keyring::new(true);
        let composed = |keyring: &Keyring| {
            let (items, up) = (keyring.items.clone(), keyring.up.clone());
            PlacedStore::new(
                Box::new(FileStore::new(dir.path())),
                Some(Box::new(namespaced_reconnecting(
                    StoreKind::SecretService,
                    dir.path().to_path_buf(),
                    secret_namespace(Universe::Production),
                    Box::new(move || {
                        if up.load(std::sync::atomic::Ordering::SeqCst) {
                            Ok(Box::new(Session(items.clone())) as Box<dyn SecretStore>)
                        } else {
                            Err(VaultError::Unavailable("no Secret Service".into()))
                        }
                    }),
                ))),
                dir.path().join(PLACEMENT_LOCK),
            )
        };
        let (kept, staged) = (item_name("QmScid"), staged_name("QmScid"));
        let store = composed(&keyring);
        store.put(&staged, b"sealed").unwrap();
        store.rename(&staged, &kept).unwrap();
        assert!(keyring
            .items
            .contains("production:coasys.identity/QmScid")
            .unwrap());

        keyring.set_up(false);
        let restarted = composed(&keyring);
        assert!(matches!(
            restarted.contains(&kept),
            Err(VaultError::Unavailable(_))
        ));
        assert!(matches!(
            restarted.get(&kept),
            Err(VaultError::Unavailable(_))
        ));
    }

    #[test]
    fn a_key_in_a_secret_service_that_stops_answering_is_refused_not_taken_as_absent() {
        let dir = tempfile::tempdir().unwrap();
        let keyring = Keyring::new(true);
        let placed = PlacedStore::new(
            Box::new(FileStore::new(dir.path())),
            Some(Box::new(keyring.store(dir.path()))),
            dir.path().join(PLACEMENT_LOCK),
        );
        let name = item_name("QmScid");
        placed.put(&name, b"sealed").unwrap();

        // A fresh process, while the keyring is down: the key is not "absent", and no second one
        // can be put in the file beside it.
        keyring.set_up(false);
        let later = PlacedStore::new(
            Box::new(FileStore::new(dir.path())),
            Some(Box::new(keyring.store(dir.path()))),
            dir.path().join(PLACEMENT_LOCK),
        );
        assert!(matches!(
            later.contains(&name),
            Err(VaultError::Unavailable(_))
        ));
        assert!(matches!(later.get(&name), Err(VaultError::Unavailable(_))));
        assert!(later.put(&name, b"another").is_err());
        // An identity it never held is still absent, so a computer without a keyring keeps working.
        assert!(!later.contains(&item_name("QmOther")).unwrap());

        keyring.set_up(true);
        assert_eq!(later.get(&name).unwrap().as_deref(), Some(&b"sealed"[..]));
        later.delete(&name).unwrap();
        keyring.set_up(false);
        assert!(!later.contains(&name).unwrap());
    }

    /// Where both claimers meet: each waits, up to a bound, for the other to arrive. Without the
    /// placement lock both arrive before either claims; with it the second cannot arrive until the
    /// first has claimed, so the first goes on alone once the bound passes.
    struct Meeting {
        arrived: Mutex<usize>,
        all: std::sync::Condvar,
    }

    impl Meeting {
        fn arrive(&self) {
            let mut arrived = self.arrived.lock().unwrap();
            *arrived += 1;
            self.all.notify_all();
            let _ = self
                .all
                .wait_timeout_while(arrived, std::time::Duration::from_millis(500), |n| *n < 2)
                .unwrap();
        }
    }

    /// One process's view of a shared platform store: reachable or not as that process saw it,
    /// and asked whether it holds an item only at the meeting.
    struct Seen {
        items: Arc<MemoryStore>,
        reachable: bool,
        meeting: Arc<Meeting>,
    }

    impl SecretStore for Seen {
        fn kind(&self) -> StoreKind {
            StoreKind::SecretService
        }
        fn kind_of(&self, _: &str) -> Result<StoreKind, VaultError> {
            Ok(StoreKind::SecretService)
        }
        fn put(&self, name: &str, bytes: &[u8]) -> Result<(), VaultError> {
            self.items.put(name, bytes)
        }
        fn get(&self, name: &str) -> Result<Option<Vec<u8>>, VaultError> {
            self.items.get(name)
        }
        fn contains(&self, name: &str) -> Result<bool, VaultError> {
            let held = self.items.contains(name);
            self.meeting.arrive();
            held
        }
        fn delete(&self, name: &str) -> Result<(), VaultError> {
            self.items.delete(name)
        }
        fn claim_public(&self, name: &str, bytes: &[u8]) -> Result<bool, VaultError> {
            self.items.claim_public(name, bytes)
        }
        fn claim_secret(&self, name: &str, bytes: &[u8]) -> Result<Zeroizing<Vec<u8>>, VaultError> {
            self.items.claim_secret(name, bytes)
        }
        fn reachable(&self) -> bool {
            self.reachable
        }
    }

    #[test]
    fn two_claimers_that_see_the_platform_differently_make_one_item_on_one_side() {
        // One claimer saw the Secret Service down, the other saw it back. Each process has its own
        // `PlacedStore` over the same folder and the same keyring, and both ask where the item is
        // before either claims it — unless the placement lock keeps the second out until the first
        // has claimed.
        let dir = tempfile::tempdir().unwrap();
        let custody = dir.path().join("custody");
        let keyring = Arc::new(MemoryStore::as_kind(StoreKind::SecretService));
        let meeting = Arc::new(Meeting {
            arrived: Mutex::new(0),
            all: std::sync::Condvar::new(),
        });
        let process = |reachable: bool| {
            PlacedStore::new(
                Box::new(FileStore::new(&custody)),
                Some(Box::new(Seen {
                    items: keyring.clone(),
                    reachable,
                    meeting: meeting.clone(),
                })),
                custody.join(PLACEMENT_LOCK),
            )
        };
        let (down, back) = (process(false), process(true));
        let name = enc_item_name("z6MkDevice").unwrap();
        let (a, b) = std::thread::scope(|scope| {
            let a = scope.spawn(|| down.claim_secret(&name, b"claimed in the file").unwrap());
            let b = scope.spawn(|| back.claim_secret(&name, b"claimed in the keyring").unwrap());
            (a.join().unwrap(), b.join().unwrap())
        });
        let in_file = FileStore::new(&custody).contains(&name).unwrap();
        let in_keyring = keyring.contains(&name).unwrap();
        assert!(in_file != in_keyring, "one item, on one side");
        assert_eq!(*a, *b, "both claimers hold the same bytes");
        let kept = if in_file {
            FileStore::new(&custody).get(&name).unwrap()
        } else {
            keyring.get(&name).unwrap()
        };
        assert_eq!(kept.as_deref(), Some(&a[..]));
        // And the store still answers for it afterwards, rather than refusing two copies.
        assert!(down.contains(&name).unwrap());
    }
}
