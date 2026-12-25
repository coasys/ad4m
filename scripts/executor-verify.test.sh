#!/usr/bin/env bash
# Tests for the signature on the executor manifest: scripts/executor-sign.sh (publish-executor) and
# scripts/executor-verify.sh (every consumer), against a fake publish folder and a throwaway key.
# No network; about a second.
# Run: bash scripts/executor-verify.test.sh

set -uo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
SIGN="$HERE/executor-sign.sh"
VERIFY="$HERE/executor-verify.sh"
PINNED="$HERE/executor-signers"
FAILED=0
SHA=0123456789abcdef0123456789abcdef01234567

fail() {
    echo "  FAIL: $*"
    FAILED=1
}

# $1: a name; makes $TMP/$1 (private key) and $TMP/$1.pub.
make_key() {
    ssh-keygen -q -t ed25519 -N '' -C "$1" -f "$TMP/$1" || fail "ssh-keygen failed"
}

# An allowed-signers file in $TMP/$1 that trusts the public key $TMP/$2.pub for the executor namespace.
make_signers() {
    printf '# throwaway\nad4m-executor namespaces="ad4m-executor" %s\n' "$(cut -d' ' -f1,2 "$TMP/$2.pub")" >"$TMP/$1"
}

# The key's text as the CircleCI variable holds it.
key_text() {
    cat "$TMP/$1"
}

setup() {
    TMP="$(mktemp -d)"
    DIR="$TMP/publish/$SHA"
    mkdir -p "$DIR"
    make_key good
    make_key other
    make_signers signers good
    head -c 50000 /dev/urandom >"$TMP/ad4m-executor"
    gzip -6 -c "$TMP/ad4m-executor" >"$DIR/ad4m-executor.gz"
    (cd "$DIR" && sha256sum ad4m-executor.gz >ad4m-executor.gz.sha256)
    printf '{\n  "commit": "%s",\n  "platform": "linux-x64",\n  "file": "ad4m-executor.gz",\n  "sha256": "%s",\n  "glibc": "2.39",\n  "size": %s\n}\n' \
        "$SHA" "$(cut -d' ' -f1 "$DIR/ad4m-executor.gz.sha256")" "$(stat -c %s "$TMP/ad4m-executor")" >"$DIR/manifest.json"
}

sign_with() {
    EXECUTOR_SIGNING_KEY="$(key_text "$1")" bash "$SIGN" "$DIR" manifest.json
}

# $1: what the output must say. Verification must fail.
expect_refused() {
    out="$(bash "$VERIFY" "$DIR" manifest.json "$TMP/signers" 2>&1)" && fail "verify passed: $out"
    grep -qF -- "$1" <<<"$out" || fail "output does not say '$1': $out"
}

test_good_signature_passes() {
    sign_with good >/dev/null 2>&1 || fail "sign failed"
    [ -s "$DIR/manifest.json.sig" ] || fail "no manifest.json.sig was written"
    out="$(bash "$VERIFY" "$DIR" manifest.json "$TMP/signers" 2>&1)" || fail "verify failed: $out"
}

test_missing_signature_is_refused() {
    expect_refused "no signature"
}

test_signature_by_another_key_is_refused() {
    sign_with other >/dev/null 2>&1 || fail "sign failed"
    expect_refused "signature does not verify"
}

# The binary is replaced after signing, with a .sha256 file that matches the new bytes.
test_binary_changed_after_signing_is_refused() {
    sign_with good >/dev/null 2>&1 || fail "sign failed"
    head -c 50000 /dev/urandom | gzip -6 -c >"$DIR/ad4m-executor.gz"
    (cd "$DIR" && sha256sum ad4m-executor.gz >ad4m-executor.gz.sha256)
    expect_refused "does not match the signed manifest"
}

# The manifest is rewritten to match the new binary: the signature no longer covers it.
test_manifest_changed_after_signing_is_refused() {
    sign_with good >/dev/null 2>&1 || fail "sign failed"
    head -c 50000 /dev/urandom | gzip -6 -c >"$DIR/ad4m-executor.gz"
    sum="$(sha256sum "$DIR/ad4m-executor.gz" | cut -d' ' -f1)"
    jq --arg s "$sum" '.sha256 = $s' "$DIR/manifest.json" >"$DIR/m.new" && mv "$DIR/m.new" "$DIR/manifest.json"
    expect_refused "signature does not verify"
}

test_signature_over_another_namespace_is_refused() {
    ssh-keygen -q -Y sign -f "$TMP/good" -n something-else "$DIR/manifest.json" || fail "ssh-keygen sign failed"
    expect_refused "signature does not verify"
}

test_no_pinned_key_fails_closed() {
    sign_with good >/dev/null 2>&1 || fail "sign failed"
    printf '# no key yet\n\n' >"$TMP/signers"
    expect_refused "no executor signing key is pinned"
}

# The pinned file the repo commits holds no key until a person adds one: verify fails closed.
test_committed_signers_file_is_present() {
    [ -f "$PINNED" ] || fail "scripts/executor-signers is not committed"
    local bad
    bad="$(grep -vE '^[[:space:]]*(#|$)' "$PINNED" | grep -vE '^ad4m-executor namespaces="ad4m-executor" ssh-ed25519 [A-Za-z0-9+/=]+$' || true)"
    [ -z "$bad" ] || fail "scripts/executor-signers holds a line that is not an ad4m-executor ed25519 key: $bad"
}

test_signature_only_does_not_need_the_binary() {
    sign_with good >/dev/null 2>&1 || fail "sign failed"
    rm "$DIR/ad4m-executor.gz"
    out="$(bash "$VERIFY" --signature-only "$DIR" manifest.json "$TMP/signers" 2>&1)" || fail "signature-only failed: $out"
    expect_refused "ad4m-executor.gz"
}

test_sign_needs_the_key() {
    out="$(env -u EXECUTOR_SIGNING_KEY bash "$SIGN" "$DIR" manifest.json 2>&1)" && fail "sign passed without a key: $out"
    grep -qF "EXECUTOR_SIGNING_KEY" <<<"$out" || fail "output does not name EXECUTOR_SIGNING_KEY: $out"
    [ ! -e "$DIR/manifest.json.sig" ] || fail "a signature was written without a key"
}

test_sign_accepts_a_base64_key_and_never_prints_it() {
    body="$(sed '1d;$d' "$TMP/good" | head -1)"
    out="$(EXECUTOR_SIGNING_KEY="$(base64 -w0 "$TMP/good")" bash "$SIGN" "$DIR" manifest.json 2>&1)" || fail "sign failed: $out"
    grep -qF "$body" <<<"$out" && fail "sign printed the key"
    out="$(bash "$VERIFY" "$DIR" manifest.json "$TMP/signers" 2>&1)" || fail "verify failed: $out"
}

test_sign_leaves_no_key_file() {
    mkdir "$TMP/tmpdir"
    TMPDIR="$TMP/tmpdir" sign_with good >/dev/null 2>&1 || fail "sign failed"
    [ -z "$(ls -A "$TMP/tmpdir")" ] || fail "sign left files in TMPDIR: $(ls -A "$TMP/tmpdir")"
}

for t in $(declare -F | awk '$3 ~ /^test_/ {print $3}'); do
    echo "$t"
    setup
    "$t"
    rm -rf "$TMP"
done

if [ "$FAILED" = 0 ]; then
    echo "ok"
else
    echo "FAILED"
fi
exit "$FAILED"
