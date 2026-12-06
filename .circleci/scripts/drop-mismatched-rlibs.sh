#!/usr/bin/env bash
# Drop path-crate rlibs whose recorded crate metadata is not in the file of
# that extra filename. Cargo keeps the fingerprint, sees the output missing,
# and rebuilds that unit against the file on disk.
#
# A warm CI target can hold two compiles of `libserde-<hash>` that share the
# extra filename and differ in the strict version hash rustc checks. The
# dependent rmeta names both (`\x00\x02\x11-` plus the 16 hex digits, with the
# 13 bytes before that trailer copied from the dependency). rustc then reports
# E0460. Deleting the registry file would dirty every unit that links it;
# deleting the dependent lets this build recompile it.
#
# Every rmeta of a workspace crate is checked, except a crate whose newest
# rmeta is larger than DROP_MISMATCHED_FULL_SCAN_MAX_BYTES (20 MiB: the
# executor). For that crate only the newest rmeta is checked, so a build does
# not read every historical executor rmeta. A match is 13 bytes immediately
# before that trailer, present in the dependency's `.rmeta` (or `.rlib` when
# it has no `.rmeta`). Other `-` + 16 hex sequences are ignored. A crate that
# links a dropped path crate is dropped too: the rebuild can change the extra
# filename while the fingerprint stays the same, and a dependent left in
# place would still name the old file. `DROP_MISMATCHED_DRY_RUN=1` prints
# the same lines and deletes nothing.
set -euo pipefail

python3 - << 'PY'
import os
import re
import sys

deps = "target/release/deps"
if not os.path.isdir(deps):
    raise SystemExit(0)

prefixes = (
    "libad4m_client-",
    "libad4m_executor-",
    "librust_executor-",
    "libad4m_identity_client-",
    "libad4m_identity_core-",
    "libad4m_hash_chain-",
    "libad4m_literal-",
    "libad4m_ldk-",
    "libad4m_model_derive-",
    "libidentity_store-",
    "libad4m-",
)
prefix_set = set(prefixes)
name_re = re.compile(r"^(.*-)([0-9a-f]{16})\.rmeta$")
dep_re = re.compile(r"-([0-9a-f]{16})\.(rmeta|rlib)$")
ref_re = re.compile(rb"-([0-9a-f]{16})")
trailer = b"\x00\x02\x11"

dep_files = {}
try:
    names = os.listdir(deps)
except OSError as exc:
    print(f"drop-mismatched-rlibs: cannot read {deps}: {exc}", file=sys.stderr)
    raise SystemExit(1)
for name in names:
    match = dep_re.search(name)
    if match is None:
        continue
    digest, ext = match.group(1), match.group(2)
    path = os.path.join(deps, name)
    if not os.path.isfile(path):
        continue
    previous = dep_files.get(digest)
    if previous is None or (ext == "rmeta" and not previous.endswith(".rmeta")):
        dep_files[digest] = path

full_scan_max = int(os.environ.get("DROP_MISMATCHED_FULL_SCAN_MAX_BYTES", str(20 * 1024 * 1024)))
grouped = {}
for name in names:
    match = name_re.match(name)
    if match is None or match.group(1) not in prefix_set:
        continue
    prefix, digest = match.group(1), match.group(2)
    path = os.path.join(deps, name)
    try:
        mtime = os.path.getmtime(path)
        size = os.path.getsize(path)
    except OSError:
        continue
    grouped.setdefault(prefix, []).append((mtime, digest, path, size))

# (mtime, digest, path). Small crates: every rmeta. The executor: newest only.
selected = []
for prefix, items in grouped.items():
    items.sort()
    if items[-1][3] > full_scan_max:
        selected.append((prefix, items[-1][0], items[-1][1], items[-1][2]))
    else:
        for mtime, digest, path, _size in items:
            selected.append((prefix, mtime, digest, path))

def file_contains(path, window):
    try:
        handle = open(path, "rb")
    except OSError:
        return False
    keep = len(window) - 1
    prev = b""
    with handle:
        while True:
            chunk = handle.read(1 << 20)
            if not chunk:
                return False
            data = prev + chunk
            if window in data:
                return True
            prev = data[-keep:] if keep else b""

path_by_hash = {digest: (prefix, digest) for prefix, _mtime, digest, _path in selected}
edges = {(prefix, digest): set() for prefix, _mtime, digest, _path in selected}
bad = set()
for prefix, _mtime, unit_digest, path in selected:
    unit = (prefix, unit_digest)
    try:
        data = open(path, "rb").read()
    except OSError as exc:
        print(f"drop-mismatched-rlibs: cannot read {path}: {exc}", file=sys.stderr)
        raise SystemExit(1)
    seen = set()
    for match in ref_re.finditer(data):
        pos = match.start()
        if pos < 16 or data[pos - 3:pos] != trailer:
            continue
        digest = match.group(1).decode("ascii")
        if digest in seen:
            continue
        seen.add(digest)
        owner = path_by_hash.get(digest)
        if owner is not None and owner != unit:
            edges[unit].add(owner)
        dep = dep_files.get(digest)
        if dep is None or os.path.realpath(dep) == os.path.realpath(path):
            continue
        window = data[pos - 16:pos - 3]
        if not file_contains(dep, window):
            bad.add(unit)

changed = True
while changed:
    changed = False
    for unit, owners in edges.items():
        if unit in bad:
            continue
        if owners & bad:
            bad.add(unit)
            changed = True

# Dependents first. An interrupt then leaves the mismatched unit on disk,
# so the next run still sees it. The other way deletes the unit the
# dependent names, and the next run skips that reference.
referenced_by = {unit: set() for unit in bad}
for unit, owners in edges.items():
    if unit not in bad:
        continue
    for owner in owners:
        if owner in bad and owner != unit:
            referenced_by[owner].add(unit)
pending = set(bad)
order = []
while pending:
    ready = sorted(unit for unit in pending if not (referenced_by[unit] & pending))
    if not ready:
        ready = [sorted(pending)[0]]
    for unit in ready:
        order.append(unit)
        pending.remove(unit)

dry = os.environ.get("DROP_MISMATCHED_DRY_RUN") == "1"
for prefix, digest in order:
    crate = prefix[3:] if prefix.startswith("lib") else prefix
    removed = False
    for stem in (prefix + digest, crate + digest):
        for ext in (".rmeta", ".rlib", ".so", ".dylib", ".a", ".d"):
            rel = os.path.join(deps, stem + ext)
            if not os.path.isfile(rel):
                continue
            if dry:
                removed = True
                continue
            try:
                os.remove(rel)
            except OSError as exc:
                print(f"drop-mismatched-rlibs: cannot remove {rel}: {exc}", file=sys.stderr)
                raise SystemExit(1)
            removed = True
    if removed:
        print(f"drop-mismatched-rlibs: {prefix}{digest}", file=sys.stderr)
PY
