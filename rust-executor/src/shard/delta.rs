//! The second checkpoint of a move, as the files it adds to the first.
//!
//! A move copies the store in rounds. While writes go on, the source checkpoints it and the
//! target unpacks that base (`shard.prepare`, `shard.stage`); then catch-ups (`shard.prepare` and
//! `shard.stage` with `catchUp`), each the files the previous checkpoint lacks, until one is
//! small. Only then does the write gate close, and the source checkpoints once more and sends
//! what the last checkpoint does not hold ([`link_delta`]); the target lays each over its base
//! ([`overlay`]) and opens the store. The gate is closed for the last delta, not for the store.
//! A delta holds the new tables of the store; when RocksDB compacts between two checkpoints (it
//! does so on its own, after a late small flush) it rewrites the tables under new names, and the
//! delta then holds all of them, up to the size of the base. That happens with the gate open, in
//! a catch-up, when the compaction falls while the base travels; only a compaction after the
//! last catch-up reaches the gate-closed delta, and the move is correct then, only longer.
//!
//! RocksDB writes a table file (`NNNNNN.sst`) once and never changes it, and numbers files
//! upward: a file of the second checkpoint with the name and size of one of the first is the
//! same file. What can differ under one name is the log of recent writes, the manifest that lists
//! the table files, `CURRENT`, the options and the format marker: those are always sent. The
//! second checkpoint also names every file the store has ([`link_delta`] returns the list), so
//! the target removes the base files that compaction has replaced since.
//!
//! The write log of the store (`perspectives::write_log`) cannot carry this instead: it holds
//! additions only, at most 1024 of them, in memory.

use std::collections::{BTreeMap, BTreeSet};
use std::io;
use std::path::Path;

/// The names of the files of a checkpoint's store folder, with their sizes.
pub fn files_of(store: &Path) -> io::Result<BTreeMap<String, u64>> {
    let mut files = BTreeMap::new();
    for entry in std::fs::read_dir(store)? {
        let entry = entry?;
        if entry.file_type()?.is_file() {
            files.insert(
                entry.file_name().to_string_lossy().into_owned(),
                entry.metadata()?.len(),
            );
        }
    }
    Ok(files)
}

/// Whether the file of this name can change while it keeps its name: it is sent every time.
fn changes_under_its_name(name: &str) -> bool {
    !name.ends_with(".sst")
}

/// Hard-links into `out` the files of `new` (the second checkpoint's store folder) that `base`
/// does not hold under the same name and size. Returns the name of every file of `new`: what
/// the store consists of.
pub fn link_delta(base: &BTreeMap<String, u64>, new: &Path, out: &Path) -> io::Result<Vec<String>> {
    std::fs::create_dir_all(out)?;
    let mut keep = Vec::new();
    for (name, size) in files_of(new)? {
        if changes_under_its_name(&name) || base.get(&name) != Some(&size) {
            std::fs::hard_link(new.join(&name), out.join(&name))?;
        }
        keep.push(name);
    }
    Ok(keep)
}

/// Lays `delta` (a folder of the files [`link_delta`] chose) over `store` (the unpacked base) and
/// removes from `store` what is not in `keep`. Refuses a result that lacks a file of `keep`: the
/// delta was not made against this base.
pub fn overlay(store: &Path, delta: &Path, keep: &[String]) -> io::Result<()> {
    let wanted: BTreeSet<&str> = keep.iter().map(String::as_str).collect();
    for name in files_of(store)?.keys() {
        if !wanted.contains(name.as_str()) {
            std::fs::remove_file(store.join(name))?;
        }
    }
    for name in files_of(delta)?.keys() {
        std::fs::rename(delta.join(name), store.join(name))?;
    }
    let have = files_of(store)?;
    if let Some(missing) = keep.iter().find(|name| !have.contains_key(*name)) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            format!("the delta lacks {missing}: it was not made against this base"),
        ));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn folder(files: &[(&str, &str)]) -> tempfile::TempDir {
        let dir = tempfile::tempdir().unwrap();
        for (name, body) in files {
            std::fs::write(dir.path().join(name), body).unwrap();
        }
        dir
    }

    fn read(dir: &Path) -> BTreeMap<String, String> {
        files_of(dir)
            .unwrap()
            .keys()
            .map(|n| (n.clone(), std::fs::read_to_string(dir.join(n)).unwrap()))
            .collect()
    }

    #[test]
    fn the_delta_holds_new_tables_and_the_files_that_change_and_the_overlay_rebuilds_the_store() {
        // The base: two tables, a manifest, a log. Since then: table 1 was compacted into 3,
        // table 2 stayed, the manifest and the log changed.
        let base = folder(&[
            ("000001.sst", "one"),
            ("000002.sst", "two"),
            ("MANIFEST-000005", "m1"),
            ("000004.log", "l1"),
        ]);
        let new = folder(&[
            ("000002.sst", "two"),
            ("000003.sst", "three"),
            ("MANIFEST-000005", "m2"),
            ("000004.log", "l2-longer"),
        ]);
        let out = tempfile::tempdir().unwrap();
        let sizes = files_of(base.path()).unwrap();
        let keep = link_delta(&sizes, new.path(), &out.path().join("d")).unwrap();

        let delta = read(&out.path().join("d"));
        assert_eq!(
            delta.keys().map(String::as_str).collect::<Vec<_>>(),
            ["000003.sst", "000004.log", "MANIFEST-000005"],
            "the table the base holds is not sent again"
        );
        assert_eq!(keep.len(), 4);

        overlay(base.path(), &out.path().join("d"), &keep).unwrap();
        assert_eq!(read(base.path()), read(new.path()));
    }

    #[test]
    fn a_delta_that_was_not_made_against_this_base_is_refused() {
        let base = folder(&[("000001.sst", "one")]);
        let delta = folder(&[("MANIFEST-000005", "m")]);
        let err = overlay(
            base.path(),
            delta.path(),
            &["000002.sst".to_string(), "MANIFEST-000005".to_string()],
        )
        .unwrap_err();
        assert!(err.to_string().contains("000002.sst"), "{err}");
    }
}
