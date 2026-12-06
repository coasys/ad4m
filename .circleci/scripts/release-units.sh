#!/usr/bin/env bash
# Save and restore the non-test release units `build` compiles, so a later job
# can link them instead of compiling ad4m-executor again.
#
# `cargo test -p ad4m --release` needs the normal rust_executor rlib. The
# rust-tests job does not have it: nextest compiles that crate only as a
# cfg(test) harness (there is no rust-executor/tests/ crate that links the
# rlib). The rlib `build` produced is the one to reuse. It is fresh for this
# commit only when Cargo's mtime checks agree. The test job checks out before
# it restores, which makes every source newer than the dep-info, so `restore`
# sets every restored file's mtime to the same instant, now (after that
# checkout, before the next one). Cargo treats a dependency output newer than
# the unit that links it as stale, and an equal mtime as fresh. A day-ahead
# mtime would still look newer than the next job's checkout and that job would
# link this commit's rlib.
#
# The rlib is not enough. rustc loads it with `--extern name=<rmeta>` and then
# looks in `-L dependency=target/release/deps` for every registry crate that
# rmeta names. Those filenames are content hashes (`libserde_json-<16 hex>`).
# Another runner's warm `target/` was built from other commits, so it does not
# have these hashes, and rustc reports `can't find crate for ...` while Cargo
# still thinks the path crate is fresh. `save` therefore also packs the
# transitive closure: hashes read from the saved `.rmeta`, `.so` and from an
# `.rlib` that has no sibling `.rmeta` (ad4m-ldk's cdylib artifacts are
# unhashed), then the matching files under `target/release/deps` and the
# fingerprint directory of that hash. A hash with no file is skipped. The
# executor rlib is not scanned when its `.rmeta` is present; the rmeta holds
# the same dependency hashes.
#
# That closure is the target profile only. A build script and a proc-macro
# link the host profile of the same crate (`opt-level` 0), which is a second
# extra filename. The target rmeta does not name it, so a restore that omits
# it makes `cargo test --release` compile the host graph, rerun every build
# script, and compile the executor again. Fingerprint json records each
# dependency as a u64. The unit file (`lib-*`, `build-script-build-*`) is
# that u64, 16 hex digits, little-endian. `save` follows those edges and
# packs the unit, its `deps/` artifacts and its `build/` directory.
#
# Fingerprints and build-script sidecars record this workdir's absolute path
# (dep-info for `dapp/dist` and `ai-wind-tunnel`, `root-output`, `rerun-if-changed`).
# Cargo does not rebase a path that is already absolute, so a unit restored on
# another runner would stat the build runner's tree and rebuild. `save` stores
# `pwd -P` in the archive as `release-units.root` (one publication: the tar
# and the root cannot come from different builds). `restore` reads that, deletes
# it, and rewrites the prefix in the sidecars only (not in `.rlib`/`.rmeta`/
# `.so`/`.dylib`/`.a`, and not in the release binaries), then stamps mtimes.
# The CI workdirs differ by one digit, so
# the prefix length stays the same and dep-info's length prefixes stay valid.
# A different length is rewritten in a dep-info file (version byte 1); other
# sidecars are text and are replaced as text.
#
# A missing archive fails the job. Building from scratch here would compile
# the release executor a second time, which is what this split exists to stop,
# and it would hide a build that never stashed the units.
#
# Usage, from the repo root:
#   release-units.sh save  <tar>
#   release-units.sh restore <tar>
set -euo pipefail

# Workspace packages whose release rlib or bin the crate tests link, plus the
# path crates the executor's rlib was built against. A stale checkout mtime on
# any of them marks the executor stale.
packages=(
  ad4m-executor
  ad4m
  ad4m-client
  ad4m-identity-client
  identity-store
  ad4m-literal
  ad4m-hash-chain
  ad4m-identity-core
  ad4m-ldk
  ad4m-model-derive
)

# Non-test unit files inside a fingerprint directory. `test-*` is the cfg(test)
# harness, a different compile, and is not reusable here.
is_unit_file() {
  case "$1" in
    lib-* | bin-* | example-* | run-build-script-* | build-script-*) return 0 ;;
    *) return 1 ;;
  esac
}

# Newest fingerprint directory of each non-test unit, then the deps and build
# outputs named with that directory's hash.
collect() {
  local pkg dir base hash name slot mtime prev_m
  local fp=target/release/.fingerprint
  declare -A newest_m newest_dir
  for pkg in "${packages[@]}"; do
    for dir in "$fp/$pkg"-*; do
      [ -d "$dir" ] || continue
      base=$(basename "$dir")
      hash=${base##*-}
      name=${base%-"$hash"}
      [[ "$name" == "$pkg" && "$hash" =~ ^[0-9a-f]{16}$ ]] || continue
      for slot in "$dir"/*; do
        [ -f "$slot" ] || continue
        is_unit_file "$(basename "$slot")" || continue
        # The unit file's mtime, not the directory's. Rewriting a unit in
        # place does not change the directory mtime, and a directory created
        # later for an older feature set would otherwise win.
        mtime=$(stat -c %Y "$slot")
        slot=$(basename "$slot")
        prev_m=${newest_m[$pkg:$slot]:-}
        if [[ -z "$prev_m" || "$mtime" -gt "$prev_m" ]]; then
          newest_m[$pkg:$slot]=$mtime
          newest_dir[$pkg:$slot]=$dir
        fi
      done
    done
  done

  declare -A seen
  local key dep slot_name crate extra
  for key in "${!newest_dir[@]}"; do
    dir=${newest_dir[$key]}
    pkg=${key%%:*}
    base=$(basename "$dir")
    hash=${base##*-}
    [ -n "${seen[$dir]:-}" ] || {
      seen[$dir]=1
      find "$dir" -type f -print
    }
    if [ -d "target/release/deps" ]; then
      for dep in target/release/deps/*"$hash"*; do
        [ -f "$dep" ] || continue
        # The hash is its own token, not a substring of a longer one.
        [[ "$dep" =~ (^|[^0-9a-f])$hash([^0-9a-f]|$) ]] || continue
        echo "$dep"
      done
    fi
    if [ -d "target/release/build/$pkg-$hash" ]; then
      find "target/release/build/$pkg-$hash" -type f -print
    fi
    # cdylib+rlib crates (ad4m-ldk) emit unhashed artifacts. The fingerprint
    # hash is not in the filename, so the glob above misses them. Restoring
    # the fingerprint without the rlib makes Cargo treat the unit as fresh
    # and rustc then fails with "can't find crate".
    slot_name=${key#*:}
    case "$slot_name" in
      lib-*)
        crate=${slot_name#lib-}
        for extra in \
          "target/release/deps/lib${crate}.rlib" \
          "target/release/deps/lib${crate}.so" \
          "target/release/deps/lib${crate}.dylib" \
          "target/release/deps/lib${crate}.rmeta" \
          "target/release/deps/${crate}.d" \
          "target/release/deps/lib${crate}.d"
        do
          if [ -f "$extra" ]; then
            echo "$extra"
          fi
        done
        ;;
    esac
  done

  local bin
  for bin in ad4m ad4m-executor identity-store examples/holder; do
    if [ -e "target/release/$bin" ]; then
      echo "target/release/$bin"
    fi
  done
}

# Append the registry closure of the path-crate artifacts listed in $1.
# Prints every path that should be in the archive (the seeds included).
add_registry_closure() {
  python3 - "$1" << 'PY'
import json, os, re, sys

seeds_path = sys.argv[1]
seeds = []
seen = set()
for line in open(seeds_path, encoding="utf-8", errors="surrogateescape"):
    rel = line.rstrip("\n")
    if rel and rel not in seen:
        seen.add(rel)
        seeds.append(rel)

deps = "target/release/deps"
fp_root = "target/release/.fingerprint"
build_root = "target/release/build"
hexdigits = set("0123456789abcdef")
name_hash = re.compile(r"(?:^|[^0-9a-f])([0-9a-f]{16})(?:[^0-9a-f]|$)")
blob_hash = re.compile(rb"-([0-9a-f]{16})")

def index_dir(root):
    found = {}
    if not os.path.isdir(root):
        return found
    for name in os.listdir(root):
        for match in name_hash.finditer(name):
            found.setdefault(match.group(1), []).append(name)
    return found

deps_by_hash = index_dir(deps)
fp_by_hash = index_dir(fp_root)
build_by_hash = index_dir(build_root)

def should_scan(path):
    if not os.path.isfile(path):
        return False
    base, ext = os.path.splitext(path)
    if ext in (".rmeta", ".so", ".dylib", ".a"):
        return True
    # A sibling rmeta carries the same dep hashes. Skipping the rlib avoids
    # reading the executor rlib (hundreds of MB) a second time.
    if ext == ".rlib":
        return not os.path.isfile(base + ".rmeta")
    return False

def hashes_in(path):
    found = []
    with open(path, "rb") as fh:
        prev = b""
        while True:
            chunk = fh.read(1 << 20)
            if not chunk:
                break
            data = prev + chunk
            found.extend(m.group(1).decode("ascii") for m in blob_hash.finditer(data))
            prev = data[-16:]
    return found

def add_tree(root, name, extras):
    base = os.path.join(root, name)
    if not os.path.isdir(base):
        return
    for dirpath, _dirnames, filenames in os.walk(base):
        for filename in filenames:
            rel = os.path.join(dirpath, filename)
            if rel not in seen:
                seen.add(rel)
                extras.append(rel)

extras = []
queued = []
scanned = set()
for rel in seeds:
    if rel not in scanned and should_scan(rel):
        scanned.add(rel)
        queued.append(rel)

seen_hash = set()
used_hash = 0
while queued:
    path = queued.pop()
    try:
        found = hashes_in(path)
    except OSError as exc:
        print(f"release-units: cannot read {path}: {exc}", file=sys.stderr)
        continue
    for digest in found:
        if digest in seen_hash:
            continue
        seen_hash.add(digest)
        names = deps_by_hash.get(digest)
        fp_names = fp_by_hash.get(digest)
        build_names = build_by_hash.get(digest)
        if not names and not fp_names and not build_names:
            continue
        used_hash += 1
        for name in names or ():
            rel = os.path.join(deps, name)
            if rel in seen or not os.path.isfile(rel):
                continue
            seen.add(rel)
            extras.append(rel)
            if rel not in scanned and should_scan(rel):
                scanned.add(rel)
                queued.append(rel)
        for name in fp_names or ():
            add_tree(fp_root, name, extras)
        for name in build_names or ():
            add_tree(build_root, name, extras)

def unit_u64(path):
    try:
        data = open(path, "rb").read()
    except OSError:
        return None
    if len(data) != 16:
        return None
    try:
        text = data.decode("ascii")
    except UnicodeDecodeError:
        return None
    if any(c not in hexdigits for c in text):
        return None
    return int.from_bytes(bytes.fromhex(text), "little")

def meta_of(dirname):
    if len(dirname) >= 17 and dirname[-17] == "-" and all(c in hexdigits for c in dirname[-16:]):
        return dirname[-16:]
    return None

by_u64 = {}
if os.path.isdir(fp_root):
    for name in os.listdir(fp_root):
        directory = os.path.join(fp_root, name)
        if not os.path.isdir(directory):
            continue
        try:
            filenames = os.listdir(directory)
        except OSError:
            continue
        for filename in filenames:
            if filename.endswith(".json") or filename.startswith("dep-") or filename == "invoked.timestamp":
                continue
            digest = unit_u64(os.path.join(directory, filename))
            if digest is not None:
                by_u64.setdefault(digest, []).append(name)

def add_hashed_name(root, name):
    rel = os.path.join(root, name)
    if root == deps:
        if rel in seen or not os.path.isfile(rel):
            return
        seen.add(rel)
        extras.append(rel)
        if rel not in scanned and should_scan(rel):
            scanned.add(rel)
            queued.append(rel)
    else:
        add_tree(root, name, extras)

def add_unit_dir(dirname):
    add_tree(fp_root, dirname, extras)
    digest = meta_of(dirname)
    if digest is None:
        return
    for name in deps_by_hash.get(digest, ()):
        add_hashed_name(deps, name)
    for name in build_by_hash.get(digest, ()):
        add_hashed_name(build_root, name)

def drain_hashes():
    global used_hash
    while queued:
        path = queued.pop()
        try:
            found = hashes_in(path)
        except OSError as exc:
            print(f"release-units: cannot read {path}: {exc}", file=sys.stderr)
            continue
        for digest in found:
            if digest in seen_hash:
                continue
            seen_hash.add(digest)
            names = deps_by_hash.get(digest)
            fp_names = fp_by_hash.get(digest)
            build_names = build_by_hash.get(digest)
            if not names and not fp_names and not build_names:
                continue
            used_hash += 1
            for name in names or ():
                add_hashed_name(deps, name)
            for name in fp_names or ():
                add_tree(fp_root, name, extras)
                # A host rmeta names further hashes. Their fingerprint json is
                # not in `seen_dirs` until this pass records the directory.
                seen_dirs.add(name)
            for name in build_names or ():
                add_tree(build_root, name, extras)

# The loop above already drained `queued` once. Host units are reached from
# fingerprint json, not from those bytes, and a host rmeta then names more
# hashes. Alternate until neither pass adds a file.
seen_dirs = set()
for rel in list(seeds) + list(extras):
    parts = rel.split("/")
    if len(parts) >= 4 and parts[2] == ".fingerprint":
        seen_dirs.add(parts[3])

def walk_units():
    pending = list(seen_dirs)
    while pending:
        dirname = pending.pop()
        directory = os.path.join(fp_root, dirname)
        if not os.path.isdir(directory):
            continue
        try:
            filenames = os.listdir(directory)
        except OSError:
            continue
        for filename in filenames:
            if not filename.endswith(".json"):
                continue
            try:
                with open(os.path.join(directory, filename), encoding="utf-8") as fh:
                    data = json.load(fh)
            except (OSError, ValueError):
                continue
            for dep in data.get("deps") or []:
                if not isinstance(dep, list) or len(dep) < 4 or not isinstance(dep[3], int):
                    continue
                for other in by_u64.get(dep[3], ()):
                    if other in seen_dirs:
                        continue
                    seen_dirs.add(other)
                    add_unit_dir(other)
                    pending.append(other)

for _ in range(10000):
    before = len(extras)
    dirs_before = len(seen_dirs)
    drain_hashes()
    walk_units()
    if len(extras) == before and len(seen_dirs) == dirs_before and not queued:
        break
else:
    raise SystemExit("release-units: host-graph walk did not finish")

print(
    f"release-units: registry closure {len(extras)} files from {used_hash} hashes "
    f"({len(seen_hash)} tokens, misses skipped)",
    file=sys.stderr,
)
for rel in seeds:
    print(rel)
for rel in extras:
    print(rel)
PY
}

# Globals so the EXIT trap can see them after a failing command. Two builds of
# one SHA share the destination path (the pipeline has no serial group); each
# writes its own temporary file and renames it only when tar has finished.
save_tmp=
save_staged=
cleanup_save() {
  rm -f "$save_tmp"
  rm -rf "$save_staged"
}

save() {
  local dest=$1 list seeds
  list=$(mktemp)
  seeds=$(mktemp)
  # shellcheck disable=SC2312
  collect > "$seeds"
  add_registry_closure "$seeds" | sort -u > "$list"
  rm -f "$seeds"
  if [ ! -s "$list" ]; then
    echo "release-units: nothing to save (no release units under target/)" >&2
    rm -f "$list"
    exit 1
  fi
  echo "release-units: packing $(wc -l < "$list" | tr -d ' ') files"
  mkdir -p "$(dirname "$dest")"
  save_staged=$(mktemp -d)
  # Same directory as the destination, so the publish is a rename.
  save_tmp=$(mktemp "$(dirname "$dest")/release-units.tar.XXXXXX")
  trap cleanup_save EXIT
  pwd -P > "$save_staged/release-units.root"
  tar -cf "$save_tmp" -T "$list" -C "$save_staged" release-units.root
  mv -f "$save_tmp" "$dest"
  save_tmp=
  trap - EXIT
  rm -rf "$save_staged"
  save_staged=
  echo "release-units: saved $(wc -l < "$list" | tr -d ' ') files ($(du -h "$dest" | cut -f1)) to $dest"
  rm -f "$list"
}

# Rewrite $1 into $2 inside sidecars listed in the archive $3. See the header.
rebase_workdir_prefix() {
  local old=$1 new=$2 src=$3
  python3 - "$old" "$new" "$src" << 'PY'
import os, struct, subprocess, sys

old_s, new_s, tar = sys.argv[1:]
old, new = old_s.encode(), new_s.encode()
skip_ext = {".rlib", ".rmeta", ".so", ".dylib", ".a"}
skip_exact = {
    "release-units.root",
    "target/release/ad4m",
    "target/release/ad4m-executor",
    "target/release/identity-store",
    "target/release/examples/holder",
}

def read_u32(buf, i):
    if i + 4 > len(buf):
        raise ValueError("truncated u32")
    return struct.unpack_from("<I", buf, i)[0], i + 4

def rewrite_depinfo(data):
    """Cargo EncodedDepInfo version 1. Length prefixes follow a replaced path."""
    if len(data) < 6 or data[:5] != b"\x01\x00\x00\x00\xff":
        raise ValueError("not a dep-info")
    i = 5
    version = data[i]
    i += 1
    if version != 1:
        raise ValueError(f"dep-info version {version}")
    nfiles, i = read_u32(data, i)
    out = bytearray(b"\x01\x00\x00\x00\xff")
    out.append(1)
    out += struct.pack("<I", nfiles)
    for _ in range(nfiles):
        ty = data[i]
        i += 1
        if ty > 2:
            raise ValueError(f"path type {ty}")
        n, i = read_u32(data, i)
        path = data[i:i + n]
        i += n
        if len(path) != n:
            raise ValueError("short path")
        path = path.replace(old, new)
        has = data[i]
        i += 1
        out.append(ty)
        out += struct.pack("<I", len(path))
        out += path
        out.append(has)
        if has:
            if i + 8 > len(data):
                raise ValueError("short checksum size")
            size = data[i:i + 8]
            i += 8
            cn, i = read_u32(data, i)
            csum = data[i:i + cn]
            i += cn
            if len(csum) != cn:
                raise ValueError("short checksum")
            out += size
            out += struct.pack("<I", cn)
            out += csum
    nenv, i = read_u32(data, i)
    out += struct.pack("<I", nenv)
    for _ in range(nenv):
        n, i = read_u32(data, i)
        key = data[i:i + n]
        i += n
        if len(key) != n:
            raise ValueError("short env key")
        flag = data[i]
        i += 1
        key = key.replace(old, new)
        out += struct.pack("<I", len(key))
        out += key
        out.append(flag)
        if flag == 1:
            n, i = read_u32(data, i)
            val = data[i:i + n]
            i += n
            if len(val) != n:
                raise ValueError("short env value")
            val = val.replace(old, new)
            out += struct.pack("<I", len(val))
            out += val
        elif flag != 0:
            raise ValueError(f"env flag {flag}")
    if i != len(data):
        raise ValueError(f"{len(data) - i} trailing bytes")
    return bytes(out)

listing = subprocess.check_output(["tar", "-tf", tar], text=True)
changed = 0
for rel in listing.splitlines():
    if not rel or rel.endswith("/") or rel in skip_exact:
        continue
    _base, ext = os.path.splitext(rel)
    if ext in skip_ext or not os.path.isfile(rel):
        continue
    with open(rel, "rb") as fh:
        data = fh.read()
    if old not in data:
        continue
    if len(old) == len(new):
        updated = data.replace(old, new)
    elif data.startswith(b"\x01\x00\x00\x00\xff"):
        try:
            updated = rewrite_depinfo(data)
        except ValueError as exc:
            print(f"release-units: leave {rel} ({exc})", file=sys.stderr)
            continue
    elif b"\x00" in data:
        print(f"release-units: leave binary {rel}", file=sys.stderr)
        continue
    else:
        updated = data.replace(old, new)
    if updated != data:
        with open(rel, "wb") as fh:
            fh.write(updated)
        changed += 1
print(f"release-units: rebased {changed} files ({old_s} -> {new_s})", file=sys.stderr)
PY
}

restore() {
  local src=$1 f stamp old new
  [ -s "$src" ] || { echo "release-units: missing $src" >&2; exit 1; }
  tar -xf "$src"
  # The root travels in the archive, so it is the root of these bytes. A
  # sidecar is only read for an archive written before that.
  old=
  if [ -f release-units.root ]; then
    old=$(cat release-units.root)
    rm -f release-units.root
  elif [ -f "$src.root" ]; then
    old=$(cat "$src.root")
  fi
  new=$(pwd -P)
  if [ -n "$old" ] && [ "$old" != "$new" ]; then
    rebase_workdir_prefix "$old" "$new" "$src"
  fi
  # One stamp for every file, after the rebase so a rewritten sidecar is not
  # newer than the rlib it describes. See the header.
  stamp=$(date +%Y-%m-%dT%H:%M:%S)
  while IFS= read -r f; do
    if [ -f "$f" ]; then
      touch -d "$stamp" "$f"
    fi
  done < <(tar -tf "$src")
  echo "release-units: restored $(tar -tf "$src" | wc -l | tr -d ' ') entries from $src"
}

case "${1:-}" in
  save) save "${2:?}" ;;
  restore) restore "${2:?}" ;;
  *) echo "usage: release-units.sh save|restore <tar>" >&2; exit 2 ;;
esac
