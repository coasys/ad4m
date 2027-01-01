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
# (dep-info for `dapp/dist`, `root-output`, `rerun-if-changed`). Cargo hashes
# that path into the build script's fingerprint. Rewriting it makes the
# recomputed hash miss the 16-byte unit file, so Cargo reruns the script and
# then recompiles every crate that links it, including ad4m-executor.
# `save` stores `pwd -P` in the archive as `release-units.root` (one
# publication: the tar and the root cannot come from different builds).
# `restore` extracts into `release-units/`, not `target/`, and writes the
# path to `release-units/root`. It does not rewrite sidecars.
# `with-release-root.sh` bind-mounts this workdir onto that path, and
# `release-units/target` onto the recorded `target`, in a private mount
# namespace. The recorded path resolves here, the hash still matches, and
# this runner's `target/` is not replaced. A restored rmeta left in `target/`
# stays fresh for a later job that does not mount (the git sources are older
# than the stamp) and rustc then rejects it when a newer crate of the same
# name is already in `deps/` (E0460, reported as E0463). The mount is not
# visible to other jobs.
#
# The stamp is safe only for a unit this build compiled or reused. `save`
# otherwise picks the newest fingerprint slot on the warm runner, and that
# slot can be a different feature set left by an older checkout. After the
# stamp, Cargo's mtime check (source mtime <= dep-info mtime) treats it as
# fresh and does not rebuild. Stable Cargo does not hash source contents
# here, so leaving the stamp off would mark every path crate dirty: the
# test job checks out before it restores. A cdylib+rlib crate writes
# `deps/lib<name>.rlib` with no hash in the name. A reused unit of that
# kind is older than the marker, and `record` cannot see a hash in the
# filename, so the closure is what reaches it. `save` packs those unhashed
# files with that unit. Without them Cargo misses the output, rebuilds the
# unit, and rebuilds every crate that links it. `build` writes
# `target/release/.release-units-since` before it compiles (and
# `RELEASE_UNITS_SINCE`, that same instant at sub-second precision, for a
# later step). `save` keeps a unit file when `find -newer` says it is
# strictly newer than that marker, so a unit from earlier in the marker's
# second is not archived. Cargo does not touch a unit it reuses, and a
# recreated hard link keeps the old mtime, so a build that reuses every
# unit would otherwise pack nothing and fail. The compile also records
# `target/release/.release-units-keep`, the artifact hashes Cargo reported
# for this build, reused ones included (`release-units.sh record`). `build`
# removes that file before the first record. A later record in the same
# build merges into it. `save` keeps those slots too. The dependency closure
# still packs older files those units link, including an rlib this build
# reused and the registry crates it names. A slot this build did not compile
# and Cargo did not report is left out. With no positive marker, `save` exits 1
# and writes no archive. `RELEASE_UNITS_TEST_ALLOW_MISSING_MARKER=1` is the test-only
# opt-out for fixtures that have no marker. CI does not set it.
#
# A missing archive fails the job. Building from scratch here would compile
# the release executor a second time, which is what this split exists to stop,
# and it would hide a build that never stashed the units.
#
# Usage, from the repo root:
#   release-units.sh save  <tar>
#   release-units.sh restore <tar>
#   release-units.sh record   # cargo JSON artifacts on stdin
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

# Set by prepare_marker. marker_tmp is the temp file for RELEASE_UNITS_SINCE.
# It is never the workdir's marker file.
marker_file=
marker_tmp=

# A positive epoch instant: digits, one optional fraction, not zero.
positive_timestamp() {
  local s=${1:-} digits
  [[ "$s" =~ ^[0-9]+(\.[0-9]+)?$ ]] || return 1
  digits=${s//./}
  [[ "$digits" =~ [^0] ]]
}

# RELEASE_UNITS_SINCE wins over the file: a retried build step keeps the
# instant the job first recorded, instead of moving the marker past units
# that compile already wrote. The value is sub-second (`stat -c %.Y`).
# Empty marker_file means the test-only opt-out, and newest-slot selection.
prepare_marker() {
  local raw=""
  if [ -n "$marker_tmp" ]; then
    rm -f "$marker_tmp"
    marker_tmp=
  fi
  marker_file=
  if [ -n "${RELEASE_UNITS_SINCE:-}" ]; then
    raw=$RELEASE_UNITS_SINCE
  elif [ -f target/release/.release-units-since ]; then
    marker_file=target/release/.release-units-since
    raw=$(LC_ALL=C stat -c %.Y "$marker_file")
  fi
  if ! positive_timestamp "$raw"; then
    marker_file=
    if [ "${RELEASE_UNITS_TEST_ALLOW_MISSING_MARKER:-}" = 1 ]; then
      echo "release-units: RELEASE_UNITS_TEST_ALLOW_MISSING_MARKER=1, no positive start marker; keeping the newest slot" >&2
      return 0
    fi
    echo "release-units: refusing to save without a positive start marker (target/release/.release-units-since or RELEASE_UNITS_SINCE)" >&2
    return 1
  fi
  if [ -n "${RELEASE_UNITS_SINCE:-}" ]; then
    marker_tmp=$(mktemp)
    if ! touch -d "@${raw}" "$marker_tmp"; then
      rm -f "$marker_tmp"
      marker_tmp=
      marker_file=
      echo "release-units: cannot apply start marker ${raw}" >&2
      return 1
    fi
    marker_file=$marker_tmp
  fi
}

# Strictly newer than the start marker. No marker: the test opt-out, every file counts.
unit_is_current() {
  [ -z "$marker_file" ] && return 0
  [ -n "$(find "$1" -prune -newer "$marker_file" -print -quit)" ]
}

# $1 > $2. Both are `stat -c %.Y` (seconds with a fraction).
ts_gt() {
  LC_ALL=C awk -v a="$1" -v b="$2" 'BEGIN { exit !(a > b) }'
}

# Newest fingerprint directory of each non-test unit, then the deps and build
# outputs named with that directory's hash.
# $1 is a top-level binary that may be a hard link to an older deps file.
# Cargo's report of that hash means this build reused it.
bin_hash_kept() {
  local path=$1 dep h ino dev
  [ -f "$path" ] || return 1
  # ${#keep_hash[@]} is unbound on an empty associative array under set -u
  # (bash 5.2). No entries means this binary was not kept.
  [ -n "${keep_hash[*]:-}" ] || return 1
  ino=$(stat -c %i "$path")
  dev=$(stat -c %d "$path")
  for h in "${!keep_hash[@]}"; do
    for dep in target/release/deps/*"$h"*; do
      [ -f "$dep" ] || continue
      [ "$(stat -c %d "$dep")" = "$dev" ] && [ "$(stat -c %i "$dep")" = "$ino" ] && return 0
    done
  done
  return 1
}

collect() {
  local pkg dir base hash name slot mtime prev_m
  local skipped=0 kept_reuse=0
  local fp=target/release/.fingerprint
  local keep_line
  prepare_marker || return 1
  declare -A newest_m newest_dir keep_hash
  if [ -f target/release/.release-units-keep ]; then
    while IFS= read -r keep_line || [ -n "$keep_line" ]; do
      [[ "$keep_line" =~ ^[0-9a-f]{16}$ ]] || continue
      keep_hash[$keep_line]=1
    done < target/release/.release-units-keep
  fi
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
        # Not strictly newer than the marker means this build did not write
        # it. Whole-second mtime would let a unit from earlier in the
        # marker's second through; find -newer keeps the fraction.
        # A hash Cargo reported is the unit this build reused. Its mtime stays
        # old. Any other slot older than the marker is a feature set this
        # build did not use.
        if ! unit_is_current "$slot"; then
          if [ -z "${keep_hash[$hash]:-}" ]; then
            skipped=$((skipped + 1))
            continue
          fi
          kept_reuse=$((kept_reuse + 1))
        fi
        mtime=$(LC_ALL=C stat -c %.Y "$slot")
        slot=$(basename "$slot")
        prev_m=${newest_m[$pkg:$slot]:-}
        if [[ -z "$prev_m" ]] || ts_gt "$mtime" "$prev_m"; then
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
    # hash is not in the filename, so the glob above misses them. The same
    # names are packed again when the closure reaches a reused unit of this
    # kind: its fingerprint is older than the marker and not in the keep
    # file, and restoring that fingerprint without the rlib makes Cargo
    # rebuild the unit and every crate that links it.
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

  if [ -n "$marker_file" ]; then
    echo "release-units: start marker $(LC_ALL=C stat -c %.Y "$marker_file"), skipped $skipped unit files not newer than it, reused $kept_reuse from cargo's artifact list" >&2
  fi

  local bin path
  for bin in ad4m ad4m-executor identity-store examples/holder; do
    path=target/release/$bin
    if [ -e "$path" ] && { unit_is_current "$path" || bin_hash_kept "$path"; }; then
      echo "$path"
    fi
  done
  if [ -n "$marker_tmp" ]; then
    rm -f "$marker_tmp"
    marker_tmp=
  fi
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

def meta_of(dirname):
    if len(dirname) >= 17 and dirname[-17] == "-" and all(c in hexdigits for c in dirname[-16:]):
        return dirname[-16:]
    return None

def add_unhashed_lib(dirname, extras):
    # cdylib+rlib path crates (ad4m-ldk) omit the metadata hash from
    # deps/ filenames. The fingerprint dir is still named with that hash,
    # so the walk above finds the dir and would otherwise pack the
    # fingerprint without the rlib and .so. Cargo then treats the unit as
    # missing its output and recompiles every crate that links it.
    # A unit that already has a hashed deps file does not need these.
    digest = meta_of(dirname)
    if digest and deps_by_hash.get(digest):
        return
    directory = os.path.join(fp_root, dirname)
    try:
        filenames = os.listdir(directory)
    except OSError:
        return
    for filename in filenames:
        if not filename.startswith("lib-") or "." in filename:
            continue
        crate = filename[len("lib-"):]
        if not crate:
            continue
        for extra in (
            f"lib{crate}.rlib",
            f"lib{crate}.so",
            f"lib{crate}.dylib",
            f"lib{crate}.rmeta",
            f"{crate}.d",
            f"lib{crate}.d",
        ):
            rel = os.path.join(deps, extra)
            if rel in seen or not os.path.isfile(rel):
                continue
            seen.add(rel)
            extras.append(rel)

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
    if root == fp_root:
        add_unhashed_lib(name, extras)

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
  # A missing marker fails here, before the archive is created.
  if ! collect > "$seeds"; then
    rm -f "$seeds" "$list"
    if [ -n "$marker_tmp" ]; then
      rm -f "$marker_tmp"
      marker_tmp=
    fi
    exit 1
  fi
  if [ -n "$marker_tmp" ]; then
    rm -f "$marker_tmp"
    marker_tmp=
  fi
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

restore() {
  local src=$1 f stamp old stage
  [ -s "$src" ] || { echo "release-units: missing $src" >&2; exit 1; }
  # Same filesystem as the workdir: a partial tree in /tmp would copy the
  # archive a second time. A failed extract leaves the previous tree in place.
  rm -rf release-units.partial
  mkdir -p release-units.partial
  stage=release-units.partial
  tar -xf "$src" -C "$stage"
  # The root travels in the archive, so it is the root of these bytes. A
  # sidecar is only read for an archive written before that. Paths inside the
  # units stay as they were saved: rewriting them changes Cargo's fingerprint
  # hash. with-release-root.sh makes this path resolve here.
  old=
  if [ -f "$stage/release-units.root" ]; then
    old=$(tr -d '\n' < "$stage/release-units.root")
    rm -f "$stage/release-units.root"
  elif [ -f "$src.root" ]; then
    old=$(tr -d '\n' < "$src.root")
  fi
  if [ -z "$old" ]; then
    echo "release-units: archive has no release-units.root" >&2
    rm -rf "$stage"
    exit 1
  fi
  printf '%s\n' "$old" > "$stage/root"
  # One stamp for every restored file, so a dependency is not newer than the
  # unit that links it. See the header. The root file was removed above.
  stamp=$(date +%Y-%m-%dT%H:%M:%S)
  while IFS= read -r f; do
    if [ -f "$stage/$f" ]; then
      touch -d "$stamp" "$stage/$f"
    fi
  done < <(tar -tf "$src")
  rm -rf release-units
  mv "$stage" release-units
  echo "release-units: restored $(tar -tf "$src" | wc -l | tr -d ' ') entries from $src into release-units/ (build root $old)"
}

# Cargo JSON artifacts (compiler-artifact filenames) on stdin. Merges the
# 16-hex hashes of this build's current units into
# target/release/.release-units-keep. The caller removes that file before
# the first record of a build; a later record in the same build merges.
# A filename with no hash is resolved through a hard link in deps/.
record() {
  local json
  json=$(mktemp)
  cat > "$json"
  if ! python3 - "$json" << 'PY'
import json, os, re, sys

data_path = sys.argv[1]

name_hash = re.compile(r"(?:^|[^0-9a-f])([0-9a-f]{16})(?:[^0-9a-f]|$)")
seen = []
seen_set = set()
release_dir = None
deps_by_ino = None

def add(digest):
    if (
        digest
        and len(digest) == 16
        and all(c in "0123456789abcdef" for c in digest)
        and digest not in seen_set
    ):
        seen_set.add(digest)
        seen.append(digest)

def hashes_in(path):
    return [m.group(1) for m in name_hash.finditer(os.path.basename(path))]

def as_release(path):
    norm = path.replace("\\", "/")
    token = "/target/release/"
    if norm.startswith("target/release/"):
        return "target/release"
    idx = norm.find(token)
    if idx < 0:
        return None
    prefix = path[:idx]
    return os.path.join(prefix, "target", "release") if prefix else os.path.join("target", "release")

def load_deps(release):
    global deps_by_ino, release_dir
    if deps_by_ino is not None and release_dir == release:
        return
    release_dir = release
    deps_by_ino = {}
    deps = os.path.join(release, "deps")
    if not os.path.isdir(deps):
        return
    for name in os.listdir(deps):
        path = os.path.join(deps, name)
        if not os.path.isfile(path) or not hashes_in(path):
            continue
        try:
            st = os.stat(path)
        except OSError:
            continue
        deps_by_ino.setdefault((st.st_dev, st.st_ino), []).append(path)

def consider(path):
    for digest in hashes_in(path):
        add(digest)
    release = as_release(path)
    if release is None or not os.path.isfile(path):
        return
    load_deps(release)
    try:
        st = os.stat(path)
    except OSError:
        return
    for other in deps_by_ino.get((st.st_dev, st.st_ino), ()):
        if os.path.abspath(other) == os.path.abspath(path):
            continue
        for digest in hashes_in(other):
            add(digest)

for line in open(data_path, encoding="utf-8"):
    line = line.strip()
    if not line.startswith("{"):
        continue
    try:
        obj = json.loads(line)
    except ValueError:
        continue
    if obj.get("reason") != "compiler-artifact":
        continue
    for filename in obj.get("filenames") or []:
        if isinstance(filename, str):
            consider(filename)

if release_dir is None:
    release_dir = "target/release"
dest = os.path.join(release_dir, ".release-units-keep")
if os.path.isfile(dest):
    for line in open(dest, encoding="utf-8"):
        add(line.strip())
if not seen:
    sys.exit(0)
os.makedirs(release_dir, exist_ok=True)
with open(dest, "w", encoding="utf-8") as fh:
    for digest in seen:
        fh.write(digest + "\n")
print(f"release-units: recorded {len(seen)} current artifact hashes", file=sys.stderr)
PY
  then
    rm -f "$json"
    return 1
  fi
  rm -f "$json"
}

# ad4m-ldk's rlib and cdylib have no hash in the filename. A later compile in
# this target (the identity-client test graph) overwrites those files, and
# the executor unit from the earlier compile would then be archived with the
# wrong output. `shelter` copies this compile's ldk outputs. `unshelter`
# deletes ldk fingerprint and build directories the sheltered compile did not
# have, then puts the copy back. The new fingerprint must not be archived
# next to the restored rlib: Cargo would call that pair fresh.
shelter() {
  local dest=${1:?} f
  rm -rf "$dest"
  mkdir -p "$dest/deps" "$dest/fingerprint" "$dest/build"
  for f in \
    target/release/deps/libad4m_ldk.rlib \
    target/release/deps/libad4m_ldk.so \
    target/release/deps/libad4m_ldk.dylib \
    target/release/deps/libad4m_ldk.rmeta \
    target/release/deps/ad4m_ldk.d \
    target/release/deps/libad4m_ldk.d
  do
    if [ -f "$f" ]; then
      cp -a "$f" "$dest/deps/"
    fi
  done
  for f in target/release/.fingerprint/ad4m-ldk-*; do
    if [ -d "$f" ]; then
      cp -a "$f" "$dest/fingerprint/"
    fi
  done
  for f in target/release/build/ad4m-ldk-*; do
    if [ -d "$f" ]; then
      cp -a "$f" "$dest/build/"
    fi
  done
}

unshelter() {
  local src=${1:?} f base
  for f in target/release/.fingerprint/ad4m-ldk-*; do
    if [ -d "$f" ]; then
      base=$(basename "$f")
      if [ ! -d "$src/fingerprint/$base" ]; then
        rm -rf "$f"
      fi
    fi
  done
  for f in target/release/build/ad4m-ldk-*; do
    if [ -d "$f" ]; then
      base=$(basename "$f")
      if [ ! -d "$src/build/$base" ]; then
        rm -rf "$f"
      fi
    fi
  done
  mkdir -p target/release/.fingerprint target/release/deps target/release/build
  if [ -d "$src/fingerprint" ]; then
    cp -a "$src/fingerprint/." target/release/.fingerprint/
  fi
  if [ -d "$src/build" ]; then
    cp -a "$src/build/." target/release/build/
  fi
  if [ -d "$src/deps" ]; then
    cp -a "$src/deps/." target/release/deps/
  fi
}

case "${1:-}" in
  save) save "${2:?}" ;;
  restore) restore "${2:?}" ;;
  record) record ;;
  shelter) shelter "${2:?}" ;;
  unshelter) unshelter "${2:?}" ;;
  *) echo "usage: release-units.sh save|restore <tar> | record | shelter|unshelter <dir>" >&2; exit 2 ;;
esac
