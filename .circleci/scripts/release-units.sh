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
# test job checks out before it restores. `build` writes
# `target/release/.release-units-since` before it compiles (and
# `RELEASE_UNITS_SINCE`, the same instant, for a later step). `save` ignores
# unit files older than that marker. The dependency closure still packs
# older files those units link, including an rlib this build reused and the
# registry crates it names, so an incremental build does not make the test
# job recompile them. With no marker, `save` keeps the newest-slot choice.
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
  local since=0 skipped=0
  local fp=target/release/.fingerprint
  # RELEASE_UNITS_SINCE wins over the file: a retried build step keeps the
  # instant the job first recorded, instead of moving the marker past units
  # that compile already wrote.
  if [ -n "${RELEASE_UNITS_SINCE:-}" ]; then
    since=$RELEASE_UNITS_SINCE
  elif [ -f target/release/.release-units-since ]; then
    since=$(stat -c %Y target/release/.release-units-since)
  fi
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
        # Older than the marker means this build did not write it. The newest
        # such slot is how a warm runner's other feature set gets archived.
        if [ "$since" -gt 0 ] && [ "$mtime" -lt "$since" ]; then
          skipped=$((skipped + 1))
          continue
        fi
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

  if [ "$since" -gt 0 ]; then
    echo "release-units: start marker $since, skipped $skipped unit files older than it" >&2
  fi

  local bin bin_m
  for bin in ad4m ad4m-executor identity-store examples/holder; do
    if [ -e "target/release/$bin" ]; then
      if [ "$since" -gt 0 ]; then
        bin_m=$(stat -c %Y "target/release/$bin")
        if [ "$bin_m" -lt "$since" ]; then
          continue
        fi
      fi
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

case "${1:-}" in
  save) save "${2:?}" ;;
  restore) restore "${2:?}" ;;
  *) echo "usage: release-units.sh save|restore <tar>" >&2; exit 2 ;;
esac
