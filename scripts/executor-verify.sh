#!/usr/bin/env bash
# Verifies a published executor manifest before anything it names is used:
#
#   1. <manifest>.sig is an OpenSSH signature (`ssh-keygen -Y verify`, namespace `ad4m-executor`)
#      of the manifest, by a key listed in the allowed-signers file;
#   2. unless --signature-only, the file the manifest names has the sha256 the manifest states.
#
# Usage: scripts/executor-verify.sh [--signature-only] <dir> <manifest> [allowed-signers]
#
# <dir> holds the manifest, its .sig and the file it names. The allowed-signers file defaults to
# scripts/executor-signers beside this script, the key the repository pins. Exit 0 only when every
# check passes; every other outcome prints the reason and exits 1, and a signers file that lists
# no key fails closed.

set -uo pipefail

NAMESPACE=ad4m-executor
IDENTITY=ad4m-executor

die() {
    echo "executor-verify: $*" >&2
    exit 1
}

signature_only=0
if [ "${1:-}" = "--signature-only" ]; then
    signature_only=1
    shift
fi
if [ "$#" -lt 2 ] || [ "$#" -gt 3 ]; then
    echo "usage: executor-verify.sh [--signature-only] <dir> <manifest> [allowed-signers]" >&2
    exit 2
fi
dir="$1"
manifest="$dir/$2"
signers="${3:-$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/executor-signers}"

[ -r "$signers" ] || die "no executor signing key is pinned ($signers does not exist)"
if ! grep -qvE '^[[:space:]]*(#|$)' "$signers"; then
    die "no executor signing key is pinned ($signers lists no key)"
fi
[ -r "$manifest" ] || die "no manifest at $manifest"
[ -r "$manifest.sig" ] || die "no signature: $manifest.sig is missing"

if ! out="$(ssh-keygen -Y verify -f "$signers" -I "$IDENTITY" -n "$NAMESPACE" -s "$manifest.sig" <"$manifest" 2>&1)"; then
    die "signature does not verify: $manifest.sig is not a signature of $2 by a pinned key ($out)"
fi

if [ "$signature_only" = 1 ]; then
    exit 0
fi

command -v jq >/dev/null || die "jq is needed to read the manifest"
file="$(jq -r '.file // ""' "$manifest")"
sum="$(jq -r '.sha256 // ""' "$manifest")"
case "$file" in
    "" | */* | .*) die "the signed manifest names an unusable file '$file'" ;;
esac
[ -r "$dir/$file" ] || die "the signed manifest names $file, which is not in $dir"
if command -v sha256sum >/dev/null; then
    actual="$(sha256sum "$dir/$file" | cut -d' ' -f1)"
else
    actual="$(shasum -a 256 "$dir/$file" | cut -d' ' -f1)"
fi
[ -n "$sum" ] && [ "$actual" = "$sum" ] || die "$dir/$file has sha256 $actual, which does not match the signed manifest's $sum"
exit 0
