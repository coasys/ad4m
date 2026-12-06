#!/usr/bin/env bash
# Remove release units whose dep-info names another heavy-pool workdir.
#
# An older restore extracted those units into this runner's target/. Cargo
# treats them as fresh: the git checkout is older than the restore stamp,
# and the rmeta is on disk. rustc then loads that rmeta from -L dependency
# and rejects it when a newer crate of the same name is already there
# (E0460, which cargo prints as E0463 "can't find crate"). Deleting the
# rmeta and leaving the fingerprint repeats that: the fingerprint still
# says fresh. This deletes the fingerprint, the build dir and the deps
# files of that hash, so Cargo rebuilds the unit.
#
# Nothing outside target/release is removed. A path under this workdir is
# kept, including when this workdir is the unsuffixed ci-workdir and the
# other path is ci-workdir-2 (the shorter path is not a prefix once the
# slash is required).
#
# Usage, from the repo root: drop-foreign-units.sh
set -euo pipefail

python3 - << 'PY'
import os
import re
import shutil
import sys
import time
from pathlib import Path

started = time.monotonic()


def elapsed_suffix() -> str:
    return f" in {time.monotonic() - started:.3f}s"


WORKDIR_RE = re.compile(r"/home/marvin/ci-workdir(?:-\d+)?(?:/|$)")
HASH_RE = re.compile(r"-([0-9a-f]{16})(?:\.[^/]+)?$")
DIR_HASH_RE = re.compile(r"-([0-9a-f]{16})$")


def is_foreign_path(workdir: str, path: str) -> bool:
    path = path.strip()
    if not path.startswith("/"):
        return False
    if path == workdir or path.startswith(workdir + "/"):
        return False
    return WORKDIR_RE.match(path) is not None


def self_check() -> None:
    assert not is_foreign_path(
        "/home/marvin/ci-workdir", "/home/marvin/ci-workdir/target/x"
    )
    assert is_foreign_path(
        "/home/marvin/ci-workdir", "/home/marvin/ci-workdir-2/target/x"
    )
    assert not is_foreign_path(
        "/home/marvin/ci-workdir-3", "/home/marvin/ci-workdir-3/target/x"
    )
    assert is_foreign_path(
        "/home/marvin/ci-workdir-3", "/home/marvin/ci-workdir/target/x"
    )
    assert is_foreign_path(
        "/home/marvin/ci-workdir-3", "/home/marvin/ci-workdir-2/target/x"
    )
    assert not is_foreign_path("/tmp/job", "/tmp/job/target/x")
    assert not is_foreign_path("/tmp/job", "/tmp/other/target/x")


def file_hash(name: str):
    match = HASH_RE.search(name)
    return match.group(1) if match else None


def dir_hash(name: str):
    match = DIR_HASH_RE.search(name)
    return match.group(1) if match else None


def token_name(filename: str, digest: str) -> bool:
    return re.search(rf"(^|[^0-9a-f]){digest}([^0-9a-f]|$)", filename) is not None


self_check()

root = Path(".").resolve()
release = root / "target" / "release"
if not release.is_dir():
    print("drop-foreign-units: no target/release" + elapsed_suffix())
    sys.exit(0)

workdir = str(root)
hashes = set()
unhashed = set()


def note_path(path: str) -> None:
    if not is_foreign_path(workdir, path):
        return
    base = os.path.basename(path.strip())
    digest = file_hash(base)
    if digest:
        hashes.add(digest)
    elif base:
        unhashed.add(base)


deps = release / "deps"
if deps.is_dir():
    for dep_info in deps.glob("*.d"):
        try:
            text = dep_info.read_text(errors="replace")
        except OSError:
            continue
        hit = False
        for line in text.splitlines():
            head = line.split(":", 1)[0].strip()
            if is_foreign_path(workdir, head):
                hit = True
                note_path(head)
        if hit:
            digest = file_hash(dep_info.name)
            if digest:
                hashes.add(digest)


def scan_tree(tree: Path) -> None:
    if not tree.is_dir():
        return
    for dirpath, _dirnames, filenames in os.walk(tree):
        for filename in filenames:
            path = Path(dirpath) / filename
            try:
                if path.stat().st_size > 256 * 1024:
                    continue
                data = path.read_bytes()
            except OSError:
                continue
            if b"/home/marvin/ci-workdir" not in data:
                continue
            text = data.decode("utf-8", "replace")
            foreign = False
            for match in WORKDIR_RE.finditer(text):
                end = match.end()
                while end < len(text) and text[end] not in " \n\t\"'\\":
                    end += 1
                if is_foreign_path(workdir, text[match.start() : end]):
                    foreign = True
                    break
            if not foreign:
                continue
            top = path.relative_to(tree).parts[0]
            digest = dir_hash(top)
            if digest:
                hashes.add(digest)


scan_tree(release / ".fingerprint")
scan_tree(release / "build")


def inside(path: Path) -> bool:
    try:
        path.relative_to(release)
    except ValueError:
        return False
    # A symlink under deps/ is removed as a symlink. Following it would
    # either skip the unlink or, worse, land outside this workdir.
    if path.is_symlink():
        return True
    try:
        path.resolve().relative_to(release.resolve())
    except (OSError, ValueError):
        return False
    return True


removed = 0


def remove(path: Path) -> None:
    global removed
    if not inside(path):
        return
    if path.is_symlink():
        path.unlink()
        removed += 1
        return
    if path.is_dir():
        shutil.rmtree(path)
        removed += 1
    elif path.exists():
        path.unlink()
        removed += 1


for digest in sorted(hashes):
    for folder_name in (".fingerprint", "build", "incremental"):
        folder = release / folder_name
        if not folder.is_dir():
            continue
        for entry in folder.iterdir():
            if entry.is_dir() and dir_hash(entry.name) == digest:
                remove(entry)
    if deps.is_dir():
        for entry in list(deps.iterdir()):
            if entry.is_file() and token_name(entry.name, digest):
                remove(entry)

if deps.is_dir():
    for base in sorted(unhashed):
        candidate = deps / base
        if candidate.is_file():
            remove(candidate)

print(
    f"drop-foreign-units: removed {removed} paths ({len(hashes)} units){elapsed_suffix()}"
)
PY
