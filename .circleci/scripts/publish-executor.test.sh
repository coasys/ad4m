#!/usr/bin/env bash
# Tests for what `build` stashes and `publish-executor` publishes. Extracts the three `command: |`
# blocks from .circleci/config.yml (stash, restore_binaries, publish) and runs them in a row, on
# fake binaries and scratch folders, the way the runner does. No network, a few seconds.
# Run: bash .circleci/scripts/publish-executor.test.sh

set -euo pipefail

CONFIG="$(cd "$(dirname "$0")/.." && pwd)/config.yml"

fail() {
    echo "FAIL: $*"
    exit 1
}

# The command body of the step with this name.
step() {
    local body
    body="$(awk -v name="name: $1" '
        index($0, name) { found = 1; next }
        found && !in_body && /^ *command: \|$/ { in_body = 1; next }
        in_body {
            if ($0 ~ /^[[:space:]]*$/) { print ""; next }
            match($0, /^ */)
            if (!indent) indent = RLENGTH
            if (RLENGTH < indent) exit
            print substr($0, indent + 1)
        }
    ' "$CONFIG")"
    [ -n "$body" ] || fail "no step '$1' in $CONFIG"
    printf '%s\n' "$body"
}

TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

export CIRCLE_SHA1=0123456789abcdef0123456789abcdef01234567
export CI_ARTIFACT_DIR="$TMP/stash"
export EXECUTOR_PUBLISH_DIR="$TMP/publish"
mkdir -p "$TMP/build/target/release/examples" "$TMP/later" "$EXECUTOR_PUBLISH_DIR"

# An ELF file per binary (so that the glibc floor is read), each with its own content.
BINARIES="ad4m ad4m-executor ad4m-custody identity-store examples/holder"
for bin in $BINARIES; do
    cp "$(type -P true)" "$TMP/build/target/release/$bin"
    echo "$bin" >> "$TMP/build/target/release/$bin"
done

(cd "$TMP/build" && bash -eo pipefail -c "$(step 'Stash binaries locally')") > "$TMP/log" 2>&1 \
    || { cat "$TMP/log"; fail "the stash step"; }
(cd "$TMP/later" && bash -eo pipefail -c "$(step 'Restore binaries from local stash')") > "$TMP/log" 2>&1 \
    || { cat "$TMP/log"; fail "the restore step"; }
for bin in $BINARIES; do
    cmp -s "$TMP/build/target/release/$bin" "$TMP/later/target/release/$bin" || fail "$bin is not restored"
done

(cd "$TMP/later" && bash -eo pipefail -c "$(step 'Publish the executor on this host')") > "$TMP/log" 2>&1 \
    || { cat "$TMP/log"; fail "the publish step"; }

dest="$EXECUTOR_PUBLISH_DIR/$CIRCLE_SHA1"
[ "$(stat -c %a "$dest")" = 755 ] || fail "the commit directory is not 755"

field() {
    sed -n "s/^  \"$2\": \"\{0,1\}\([^\",]*\)\"\{0,1\},\{0,1\}\$/\1/p" "$1"
}

expected=()
# <binary in target/release> <manifest>
while read -r bin manifest; do
    name="$(basename "$bin")"
    m="$dest/$manifest"
    [ -f "$m" ] || fail "no $manifest"
    file="$(field "$m" file)"
    case "$file" in
        "$name.zst") unpack=zstd ;;
        "$name.gz") unpack=gzip ;;
        *) fail "$manifest names '$file'" ;;
    esac
    expected+=("$file" "$file.sha256" "$manifest")
    [ "$(field "$m" commit)" = "$CIRCLE_SHA1" ] || fail "$manifest: commit"
    [ "$(field "$m" platform)" = linux-x64 ] || fail "$manifest: platform"
    (cd "$dest" && sha256sum --quiet -c "$file.sha256") || fail "$file.sha256"
    [ "$(field "$m" sha256)" = "$(sha256sum "$dest/$file" | cut -d' ' -f1)" ] || fail "$manifest: sha256"
    [ "$(field "$m" size)" = "$(stat -c %s "$TMP/build/target/release/$bin")" ] || fail "$manifest: size"
    if command -v objdump >/dev/null; then
        [[ "$(field "$m" glibc)" =~ ^[0-9]+\.[0-9.]+$ ]] || fail "$manifest: glibc"
    fi
    "$unpack" -dc "$dest/$file" | cmp -s - "$TMP/build/target/release/$bin" || fail "$file is not $bin"
    for f in "$file" "$file.sha256" "$manifest"; do
        [ "$(stat -c %a "$dest/$f")" = 644 ] || fail "$f is not 644"
    done
done <<'LIST'
ad4m-executor manifest.json
identity-store identity-store.manifest.json
examples/holder holder.manifest.json
ad4m-custody ad4m-custody.manifest.json
LIST

[ "$(ls -A "$dest" | sort)" = "$(printf '%s\n' "${expected[@]}" | sort)" ] \
    || fail "the commit directory holds other files: $(ls -A "$dest")"
[ "$(ls -A "$EXECUTOR_PUBLISH_DIR")" = "$CIRCLE_SHA1" ] || fail "a staging directory is left"

echo "publish-executor.test.sh: ok"
