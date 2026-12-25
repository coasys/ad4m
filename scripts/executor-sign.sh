#!/usr/bin/env bash
# Signs executor manifests: writes <manifest>.sig beside each manifest, an OpenSSH signature
# (`ssh-keygen -Y sign`, ed25519) in the namespace `ad4m-executor`. The publish-executor job runs
# it on the folder it is about to publish; scripts/executor-verify.sh checks the result.
#
# Usage: EXECUTOR_SIGNING_KEY=<private key> scripts/executor-sign.sh <dir> <manifest>...
#
# EXECUTOR_SIGNING_KEY is the OpenSSH private key as text, or the same text base64-encoded (one
# line, which a CI variable holds more safely). It comes from the CircleCI context
# `executor-signing`, which only publish-executor uses. The key goes to a mode-600 temp file that
# is removed on every exit, and is never printed.

set -euo pipefail

NAMESPACE=ad4m-executor

if [ "$#" -lt 2 ]; then
    echo "usage: executor-sign.sh <dir> <manifest>..." >&2
    exit 2
fi
dir="$1"
shift

if [ -z "${EXECUTOR_SIGNING_KEY:-}" ]; then
    echo "EXECUTOR_SIGNING_KEY is not set: the executor manifest cannot be signed (it comes from the CircleCI context 'executor-signing')" >&2
    exit 1
fi

keyfile="$(mktemp)"
trap 'rm -f "$keyfile"' EXIT
chmod 600 "$keyfile"
case "$EXECUTOR_SIGNING_KEY" in
    -----BEGIN*) printf '%s\n' "$EXECUTOR_SIGNING_KEY" >"$keyfile" ;;
    *) printf '%s' "$EXECUTOR_SIGNING_KEY" | base64 -d >"$keyfile" 2>/dev/null || {
        echo "EXECUTOR_SIGNING_KEY is neither an OpenSSH private key nor its base64" >&2
        exit 1
    } ;;
esac

for manifest in "$@"; do
    [ -s "$dir/$manifest" ] || {
        echo "cannot sign $dir/$manifest: no such manifest" >&2
        exit 1
    }
    rm -f "$dir/$manifest.sig"
    # ssh-keygen's own errors reach stderr and never contain the key.
    ssh-keygen -q -Y sign -f "$keyfile" -n "$NAMESPACE" "$dir/$manifest" >/dev/null || {
        echo "ssh-keygen could not sign $dir/$manifest with EXECUTOR_SIGNING_KEY" >&2
        exit 1
    }
    [ -s "$dir/$manifest.sig" ] || {
        echo "no signature was written for $dir/$manifest" >&2
        exit 1
    }
    echo "signed $manifest"
done
