#!/usr/bin/env bash
# Tests for the decisions in scripts/coasys-spaces.sh that need no build and no network: taking the
# executor from the publish dir (the layout the publish-executor job's "Publish the executor on
# this host" step writes), refusing one that does not match its manifest, skipping a commit pair that already
# passed, and the model server check. A fake executor, a local git repository as WE and a small
# Node server as the model server; about two seconds.
# Run: bash scripts/coasys-spaces.test.sh

set -uo pipefail

SOURCE="$(cd "$(dirname "$0")" && pwd)/coasys-spaces.sh"
FAILED=0
SHA=0123456789abcdef0123456789abcdef01234567

fail() {
    echo "  FAIL: $*"
    FAILED=1
}

# Fresh dirs under $TMP, and the script's environment pointed at them. The script runs from a
# clean git repository of its own ($TMP/ad4m), which stands in for the ad4m checkout.
setup() {
    TMP="$(mktemp -d)"
    mkdir -p "$TMP/ad4m/scripts"
    cp "$SOURCE" "$TMP/ad4m/scripts/"
    git init -q "$TMP/ad4m"
    git -C "$TMP/ad4m" add -A
    git -C "$TMP/ad4m" -c user.name=t -c user.email=t@t commit -q -m ad4m
    SCRIPT="$TMP/ad4m/scripts/coasys-spaces.sh"
    export AD4M_SHA="$SHA"
    export COASYS_SPACES_WORK="$TMP/work"
    export COASYS_SPACES_ARTIFACTS="$TMP/artifacts"
    export COASYS_SPACES_STATE="$TMP/state"
    export EXECUTOR_PUBLISH_DIR="$TMP/publish"
    export COASYS_SPACES_NO_BUILD=1
    unset COASYS_SPACES_FORCE WE_REF
    # The CI job that runs these tests has its own build number; a run by hand has none.
    unset CIRCLE_BUILD_NUM PERF_RUN_ID PERF_ARTIFACTS_DIR
    mkdir -p "$EXECUTOR_PUBLISH_DIR"
}

# Publishes a fake executor and fake identity programs for $SHA as the build job does. $1: zst or gz.
# A free port for the link server, and a stand-in for link-server/dist/index.js: it records its
# arguments, serves /health, and exits on TERM.
free_port() {
    node -e 'const s=require("net").createServer().listen(0,"127.0.0.1",()=>{console.log(s.address().port);s.close()})'
}

fake_link_server() {
    mkdir -p "$TMP/ad4m/link-server/dist"
    cat >"$TMP/ad4m/link-server/dist/index.js" <<'JS'
const http = require("http"), fs = require("fs");
const a = process.argv.slice(2);
fs.writeFileSync(process.env.LS_ARGS || "/dev/null", a.join(" "));
const port = Number(a[a.indexOf("--port") + 1]);
http.createServer((q, r) => { r.statusCode = q.url === "/health" ? 200 : 404; r.end("ok"); }).listen(port, "127.0.0.1");
JS
    export LS_ARGS="$TMP/ls-args"
    COASYS_SPACES_LINK_SERVER_PORT="$(free_port)"
    export COASYS_SPACES_LINK_SERVER_PORT
}

publish() {
    publish_one "$1" ad4m-executor manifest.json
    publish_one "$1" identity-store identity-store.manifest.json
    publish_one "$1" holder holder.manifest.json
}

# $1: zst or gz. $2: the program. $3: its manifest.
publish_one() {
    local dest="$EXECUTOR_PUBLISH_DIR/$SHA" file
    mkdir -p "$dest"
    head -c 100000 /dev/urandom >"$TMP/$2"
    if [ "$1" = zst ] && command -v zstd >/dev/null; then
        file=$2.zst
        zstd -19 -q -c "$TMP/$2" >"$dest/$file"
    else
        file=$2.gz
        gzip -6 -c "$TMP/$2" >"$dest/$file"
    fi
    (cd "$dest" && sha256sum "$file" >"$file.sha256")
    printf '{\n  "commit": "%s",\n  "platform": "linux-x64",\n  "file": "%s",\n  "sha256": "%s",\n  "glibc": "%s",\n  "size": %s\n}\n' \
        "$SHA" "$file" "$(cut -d' ' -f1 "$dest/$file.sha256")" "2.39" \
        "$(stat -c %s "$TMP/$2")" >"$dest/$3"
}

# Rewrites one field of the manifest.
manifest_set() {
    local m="$EXECUTOR_PUBLISH_DIR/$SHA/manifest.json"
    jq "$1" "$m" >"$m.new" && mv "$m.new" "$m"
}

test_executor_from_zst() {
    # The publish step falls back to gzip without zstd; so does this test.
    if ! command -v zstd >/dev/null; then
        echo "  skipped: zstd not installed"
        return
    fi
    publish zst
    out="$(bash "$SCRIPT" executor 2>&1)" || fail "executor step failed: $out"
    cmp -s "$TMP/ad4m-executor" "$COASYS_SPACES_WORK/ad4m-executor" || fail "the executor is not the published one"
    [ -x "$COASYS_SPACES_WORK/ad4m-executor" ] || fail "the executor is not executable"
    [ "$(cat "$COASYS_SPACES_WORK/executor.source" 2>/dev/null)" = published ] || fail "source is not 'published'"
}

test_executor_from_gz() {
    publish gz
    out="$(bash "$SCRIPT" executor 2>&1)" || fail "executor step failed: $out"
    cmp -s "$TMP/ad4m-executor" "$COASYS_SPACES_WORK/ad4m-executor" || fail "the executor is not the published one"
}

# $1: what the output must say. The step must fail (no build allowed) and leave no executor.
expect_refused() {
    out="$(bash "$SCRIPT" executor 2>&1)" && fail "executor step passed: $out"
    grep -qF -- "$1" <<<"$out" || fail "output does not say '$1': $out"
    grep -qF "COASYS_SPACES_NO_BUILD=1" <<<"$out" || fail "output does not say why it did not build: $out"
    [ ! -e "$COASYS_SPACES_WORK/ad4m-executor" ] || fail "an executor was left at $COASYS_SPACES_WORK/ad4m-executor"
}

# The identity programs come with the executor, and a commit that has one of the three missing or
# damaged has none: WE's suites do not start without them.
test_identity_programs_come_with_the_executor() {
    local program
    publish zst
    out="$(bash "$SCRIPT" executor 2>&1)" || fail "executor step failed: $out"
    for program in identity-store holder; do
        cmp -s "$TMP/$program" "$COASYS_SPACES_WORK/$program" || fail "$program is not the published one"
        [ -x "$COASYS_SPACES_WORK/$program" ] || fail "$program is not executable"
    done
    # The next run finds a commit published before the programs were: nothing of this run stays.
    rm "$EXECUTOR_PUBLISH_DIR/$SHA/holder.manifest.json"
    expect_refused "no published holder"
    [ ! -e "$COASYS_SPACES_WORK/identity-store" ] || fail "an identity-store was left behind"
    publish zst
    local packed
    packed="$(jq -r .file "$EXECUTOR_PUBLISH_DIR/$SHA/identity-store.manifest.json")"
    printf x >>"$EXECUTOR_PUBLISH_DIR/$SHA/$packed"
    expect_refused "does not match the manifest's sha256"
}

test_executor_missing() {
    expect_refused "no published ad4m-executor"
}

test_executor_checksum_mismatch() {
    publish zst
    manifest_set '.sha256 = "0000000000000000000000000000000000000000000000000000000000000000"'
    expect_refused "does not match the manifest's sha256"
}

test_executor_other_commit() {
    publish zst
    manifest_set '.commit = "ffffffffffffffffffffffffffffffffffffffff"'
    expect_refused "manifest names commit"
}

test_executor_size_mismatch() {
    publish zst
    manifest_set '.size = 1'
    expect_refused "the manifest says 1"
}

test_executor_unknown_file() {
    publish zst
    manifest_set '.file = "../../etc/passwd"'
    expect_refused "unknown file"
}

# A local repository stands in for WE; $WE_HEAD is its dev.
make_we() {
    export WE_REPO="$TMP/we.git"
    git init -q -b dev "$WE_REPO"
    git -C "$WE_REPO" -c user.name=t -c user.email=t@t commit -q --allow-empty -m one
    WE_HEAD="$(git -C "$WE_REPO" rev-parse HEAD)"
}

# $1: the expected exit status of preflight.
preflight_exits() {
    local rc=0
    out="$(bash "$SCRIPT" preflight 2>&1)" || rc=$?
    [ "$rc" = "$1" ] || fail "preflight exited $rc, not $1: $out"
}

test_preflight() {
    make_we
    mkdir -p "$COASYS_SPACES_ARTIFACTS" && touch "$COASYS_SPACES_ARTIFACTS/old.png"
    preflight_exits 0
    [ ! -e "$COASYS_SPACES_ARTIFACTS/old.png" ] || fail "preflight left the previous run's artifacts"

    # record notes the WE commit the clone had.
    mkdir -p "$COASYS_SPACES_WORK" && echo "$WE_HEAD" >"$COASYS_SPACES_WORK/we.sha"
    suite_passed
    bash "$SCRIPT" record >/dev/null || fail "record failed"
    [ "$(cat "$COASYS_SPACES_STATE/last-success")" = "$SHA $WE_HEAD real qwen3.8-27b-48k ctx16384" ] ||
        fail "record wrote the wrong key: $(cat "$COASYS_SPACES_STATE/last-success")"

    preflight_exits 10
    COASYS_SPACES_FORCE=1 preflight_exits 0
    AD4M_SHA=1111111111111111111111111111111111111111 preflight_exits 0
    WE_REF="$WE_HEAD" preflight_exits 10
    WE_REF=no-such-branch preflight_exits 0
    # Another tier, model or context window is another run.
    COASYS_SPACES_TIER=stub preflight_exits 0
    COASYS_SPACES_LLM_MODEL=gemma3:27b preflight_exits 0
    COASYS_SPACES_LLM_NUM_CTX=8192 preflight_exits 0

    # An annotated tag resolves to the commit the clone checks out, so it skips too.
    git -C "$WE_REPO" -c user.name=t -c user.email=t@t tag -a -m v1 v1
    WE_REF=v1 preflight_exits 10

    git -C "$WE_REPO" -c user.name=t -c user.email=t@t commit -q --allow-empty -m two
    preflight_exits 0
}

# A checkout with changes runs, but neither skips nor records a pass of the commit.
test_dirty_checkout_is_not_recorded() {
    make_we
    mkdir -p "$COASYS_SPACES_WORK" && echo "$WE_HEAD" >"$COASYS_SPACES_WORK/we.sha"
    preflight_exits 0
    suite_passed
    bash "$SCRIPT" record >/dev/null || fail "record failed"
    preflight_exits 10

    echo '# an edit' >>"$SCRIPT"
    preflight_exits 0
    grep -qF "will not be recorded" <<<"$out" || fail "preflight does not say the run is not recorded: $out"
    rm "$COASYS_SPACES_STATE/last-success"
    suite_passed
    out="$(bash "$SCRIPT" record 2>&1)" || fail "record failed on a dirty checkout: $out"
    [ ! -e "$COASYS_SPACES_STATE/last-success" ] || fail "a dirty checkout was recorded as a pass"

    git -C "$TMP/ad4m" checkout -q -- scripts/coasys-spaces.sh
    touch "$TMP/ad4m/untracked"
    preflight_exits 0
    grep -qF "will not be recorded" <<<"$out" || fail "an untracked file does not count as a change: $out"
}

# A step stopped mid-report (a cancel or a timeout sends SIGTERM to its process group) still
# deletes the recorded calls, so they never reach the upload.
test_rpc_report_stopped_leaves_no_calls() {
    local work="$COASYS_SPACES_WORK" art="$COASYS_SPACES_ARTIFACTS" pid
    mkdir -p "$work/ad4m-devtools/scripts" "$art/rpc"
    echo '[]' >"$art/rpc/dev-1.json"
    printf 'import { writeFileSync } from "node:fs";\nwriteFileSync(%s, "");\nsetTimeout(() => {}, 60000);\n' \
        "'$TMP/report-started'" >"$work/ad4m-devtools/scripts/rpc-report.mjs"
    setsid bash "$SCRIPT" rpc-report coasys-spaces >/dev/null 2>&1 &
    pid=$!
    for _ in $(seq 100); do [ -e "$TMP/report-started" ] && break; sleep 0.1; done
    [ -e "$TMP/report-started" ] || fail "the report never started"
    kill -TERM -- "-$pid"
    wait "$pid" 2>/dev/null || true
    [ ! -e "$art/rpc" ] || fail "a stopped report left the recorded calls: $(ls -A "$art/rpc")"
}

suite_passed() {
    mkdir -p "$COASYS_SPACES_ARTIFACTS" && echo 0 >"$COASYS_SPACES_ARTIFACTS/test.exit"
}

test_record_needs_we_sha() {
    suite_passed
    bash "$SCRIPT" record >/dev/null 2>&1 && fail "record passed without a cloned WE commit"
    [ ! -e "$COASYS_SPACES_STATE/last-success" ] || fail "record wrote a pair without a WE commit"
}

# CI goes on after a failed suite (the history key loads after it); record is the job's verdict.
test_record_needs_a_passed_suite() {
    mkdir -p "$COASYS_SPACES_WORK" "$COASYS_SPACES_ARTIFACTS" && echo "$SHA" >"$COASYS_SPACES_WORK/we.sha"
    out="$(bash "$SCRIPT" record 2>&1)" && fail "record passed with no suite result"
    grep -qF "test.exit: none" <<<"$out" || fail "record does not name the missing result: $out"
    echo 3 >"$COASYS_SPACES_ARTIFACTS/test.exit"
    out="$(bash "$SCRIPT" record 2>&1)" && fail "record passed after a failed suite"
    grep -qF "test.exit: 3" <<<"$out" || fail "record does not name the suite's status: $out"
    [ ! -e "$COASYS_SPACES_STATE/last-success" ] || fail "a failed suite was recorded as a pass"
}

test_we_ref_must_be_a_name() {
    make_we
    for ref in --upload-pack=touch "dev x" 'dev;true'; do
        out="$(WE_REF="$ref" bash "$SCRIPT" preflight 2>&1)" && fail "preflight took WE_REF '$ref'"
        grep -qF "is not a branch, tag or commit name" <<<"$out" || fail "WE_REF '$ref' not refused as such: $out"
    done
    WE_REF=release/v0.12.0-rc.1 preflight_exits 0
}

# The SDK is packed from the checkout, so it refuses an AD4M_SHA the checkout is not at.
test_sdk_needs_the_checkout_at_ad4m_sha() {
    out="$(bash "$SCRIPT" sdk 2>&1)" && fail "sdk passed with AD4M_SHA $SHA"
    grep -qF "not AD4M_SHA $SHA" <<<"$out" || fail "the mismatch is not reported: $out"
}

# Chromium is installed with whichever package declares playwright-core. The e2e harness
# (WE#468) puts it on @we/e2e; the tree before that puts it on @we/app-web.
test_chromium_package() {
    mkdir -p "$COASYS_SPACES_WORK/we/apps/we-web"
    echo '{"name":"@we/app-web"}' >"$COASYS_SPACES_WORK/we/apps/we-web/package.json"
    [ "$(bash "$SCRIPT" chromium-package)" = "@we/app-web" ] ||
        fail "without @we/e2e, Chromium is not installed from @we/app-web: $(bash "$SCRIPT" chromium-package)"

    mkdir -p "$COASYS_SPACES_WORK/we/packages/e2e"
    echo '{"name":"@we/e2e","dependencies":{"playwright-core":"1.64.1"}}' >"$COASYS_SPACES_WORK/we/packages/e2e/package.json"
    [ "$(bash "$SCRIPT" chromium-package)" = "@we/e2e" ] ||
        fail "an @we/e2e that depends on playwright-core is not used: $(bash "$SCRIPT" chromium-package)"
}

# The test step records the registration the suite will send, before it looks for pnpm.
# On the script before this, that line is absent, so the assertion fails there.
test_test_records_llm_registration() {
    mkdir -p "$COASYS_SPACES_WORK/we/apps/we-web"
    echo '{"name":"we"}' >"$COASYS_SPACES_WORK/we/package.json"
    echo '{"name":"@we/app-web","scripts":{"test:spaces":"true"}}' >"$COASYS_SPACES_WORK/we/apps/we-web/package.json"
    : >"$COASYS_SPACES_WORK/ad4m-executor" && chmod 755 "$COASYS_SPACES_WORK/ad4m-executor"
    out="$(
        COASYS_SPACES_LLM_ENDPOINT_KIND=LLAMA_SERVER \
            COASYS_SPACES_LLM_NATIVE_TOOLS=true \
            COASYS_SPACES_LLM_REQUEST_TIMEOUT_SECS=900 \
            COASYS_SPACES_LLM_MAX_NUM_CTX=90112 \
            bash "$SCRIPT" test 2>&1
    )" && fail "test ran without WE's pnpm"
    grep -qF "names no packageManager" <<<"$out" || fail "did not stop at pnpm: $out"
    local line="llm kind LLAMA_SERVER nativeTools true requestTimeoutSecs 900 maxNumCtx 90112"
    grep -qF "$line" "$COASYS_SPACES_ARTIFACTS/run.txt" ||
        fail "registration not recorded: $(cat "$COASYS_SPACES_ARTIFACTS/run.txt" 2>/dev/null)"
}

# A WE without the suite fails the test step; pnpm --filter would run nothing and pass.
test_test_needs_the_suite() {
    mkdir -p "$COASYS_SPACES_WORK/we/apps/we-web"
    : >"$COASYS_SPACES_WORK/ad4m-executor" && chmod 755 "$COASYS_SPACES_WORK/ad4m-executor"
    for pkg in '{"name":"@we/app-web","scripts":{}}' '{"name":"@we/web","scripts":{"test:spaces":"x"}}'; do
        echo "$pkg" >"$COASYS_SPACES_WORK/we/apps/we-web/package.json"
        out="$(bash "$SCRIPT" test 2>&1)" && fail "test passed with $pkg"
        grep -qF "has no @we/app-web with a test:spaces script" <<<"$out" || fail "not reported for $pkg: $out"
    done
}

# The devtools step never fails the job: a ref that is no commit, or a build that cannot fetch, leaves
# no devtools-inject (the suite then runs without a trace); a build of the pinned commit is not
# made twice.
test_devtools_step_never_fails_and_builds_once() {
    local ref=0123456789abcdef0123456789abcdef01234567 marker="$COASYS_SPACES_WORK/devtools-inject"
    out="$(AD4M_DEVTOOLS_REF=main bash "$SCRIPT" devtools 2>&1)" || fail "devtools failed on a ref that is no commit: $out"
    [ ! -e "$marker" ] || fail "an inject is named for a ref that is no commit"
    # No network: the fetch fails.
    out="$(GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=url.file:///nonexistent/.insteadOf GIT_CONFIG_VALUE_0=https://github.com/ \
        AD4M_DEVTOOLS_REF=$ref bash "$SCRIPT" devtools 2>&1)" || fail "devtools failed when the fetch failed: $out"
    grep -qF "did not build; the suite runs without a trace" <<<"$out" || fail "the failure is not logged: $out"
    [ ! -e "$marker" ] || fail "an inject is named after a failed build"
    # The fetch works and the build fails after it wrote the inject: no .built, no partial build
    # (bash ignores `set -e` in a subshell on the left of `||`).
    local repo="$TMP/devtools.git" sha bin="$COASYS_SPACES_WORK/pnpm/node_modules/.bin"
    git init -q "$repo"
    git -C "$repo" -c user.name=t -c user.email=t@t commit -q --allow-empty -m one
    sha="$(git -C "$repo" rev-parse HEAD)"
    mkdir -p "$COASYS_SPACES_WORK/we" "$bin"
    echo '{"name":"we","packageManager":"pnpm@1.0.0"}' >"$COASYS_SPACES_WORK/we/package.json"
    printf '#!/usr/bin/env bash\ncase "$1" in\n--version) echo 1.0.0 ;;\nbuild) mkdir -p packages/extension/dist && : >packages/extension/dist/page-inject.js && exit 1 ;;\nesac\n' >"$bin/pnpm"
    chmod +x "$bin/pnpm"
    out="$(GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0="url.file://$repo.insteadOf" GIT_CONFIG_VALUE_0=https://github.com/coasys/ad4m-devtools.git \
        AD4M_DEVTOOLS_REF="$sha" bash "$SCRIPT" devtools 2>&1)" || fail "devtools failed when the build failed: $out"
    grep -qF "did not build; the suite runs without a trace" <<<"$out" || fail "a failed build is not logged: $out"
    [ ! -e "$marker" ] || fail "an inject is named after a failed build: $out"
    [ ! -e "$COASYS_SPACES_WORK/ad4m-devtools" ] || fail "a failed build left its checkout: $(ls -A "$COASYS_SPACES_WORK/ad4m-devtools")"
    rm -rf "$COASYS_SPACES_WORK/we" "$COASYS_SPACES_WORK/pnpm"
    # Built for this commit: no fetch, no build.
    mkdir -p "$COASYS_SPACES_WORK/ad4m-devtools/packages/extension/dist"
    : >"$COASYS_SPACES_WORK/ad4m-devtools/packages/extension/dist/page-inject.js"
    echo "$ref" >"$COASYS_SPACES_WORK/ad4m-devtools/.built"
    out="$(GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=url.file:///nonexistent/.insteadOf GIT_CONFIG_VALUE_0=https://github.com/ \
        AD4M_DEVTOOLS_REF=$ref bash "$SCRIPT" devtools 2>&1)" || fail "devtools failed on a built commit: $out"
    [ "$(cat "$marker")" = "$COASYS_SPACES_WORK/ad4m-devtools/packages/extension/dist/page-inject.js" ] ||
        fail "the built inject is not named: $(cat "$marker" 2>/dev/null)"
}

# The test step hands the built inject to the suite, and writes the suite's exit status to test.exit.
test_test_hands_the_inject_to_the_suite_and_notes_the_exit() {
    local work="$COASYS_SPACES_WORK" bin="$COASYS_SPACES_WORK/pnpm/node_modules/.bin"
    mkdir -p "$work/we/apps/we-web" "$bin"
    echo '{"name":"we","packageManager":"pnpm@1.0.0"}' >"$work/we/package.json"
    echo '{"name":"@we/app-web","scripts":{"test:spaces":"true"}}' >"$work/we/apps/we-web/package.json"
    : >"$work/ad4m-executor" && chmod 755 "$work/ad4m-executor"
    printf '#!/usr/bin/env bash\n[ "$1" = --version ] && { echo 1.0.0; exit 0; }\necho "${AD4M_DEVTOOLS_INJECT:-none}" >"%s/seen"\nexit "${FAKE_EXIT:-0}"\n' "$TMP" >"$bin/pnpm"
    chmod +x "$bin/pnpm"
    fake_link_server
    bash "$SCRIPT" test >/dev/null 2>&1 || fail "test failed with a passing suite"
    [ -z "$(cat "$COASYS_SPACES_WORK/link-server/pid" 2>/dev/null)" ] || fail "the link server was left running after the suite"
    [ "$(cat "$TMP/seen")" = none ] || fail "the suite got an inject that was not built: $(cat "$TMP/seen")"
    [ "$(cat "$COASYS_SPACES_ARTIFACTS/test.exit")" = 0 ] || fail "test.exit of a passing suite"
    : >"$work/inject.js"
    echo "$work/inject.js" >"$work/devtools-inject"
    FAKE_EXIT=3 bash "$SCRIPT" test >/dev/null 2>&1 && fail "test passed with a failing suite"
    [ "$(cat "$TMP/seen")" = "$work/inject.js" ] || fail "the suite did not get the inject: $(cat "$TMP/seen")"
    [ "$(cat "$COASYS_SPACES_ARTIFACTS/test.exit")" = 3 ] || fail "test.exit of a failing suite: $(cat "$COASYS_SPACES_ARTIFACTS/test.exit")"
}

# The call report: totals line, metrics for the history under `rpc.*`, a record of a passed or failed
# run (only a passed one is checked). With no trace: "rpc: no trace" and nothing recorded.
test_rpc_report_and_perf() {
    local work="$COASYS_SPACES_WORK" art="$COASYS_SPACES_ARTIFACTS"
    mkdir -p "$TMP/ad4m/scripts/perf" "$work/ad4m-devtools/scripts" "$art/rpc" "$work/we/apps/we-web/dist"
    for tool in record check report; do
        printf '#!/usr/bin/env bash\necho "%s $*" >>"%s/perf-calls"\n' "$tool" "$TMP" >"$TMP/ad4m/scripts/perf/$tool"
        chmod +x "$TMP/ad4m/scripts/perf/$tool"
    done
    out="$(bash "$SCRIPT" rpc-report coasys-spaces 2>&1)" || fail "rpc-report failed: $out"
    [ "$(tail -1 <<<"$out")" = "rpc: no trace" ] || fail "no 'no trace' without recorded calls: $out"
    bash "$SCRIPT" perf >/dev/null 2>&1 || fail "perf failed without a trace"
    [ ! -e "$TMP/perf-calls" ] || fail "recorded without a trace: $(cat "$TMP/perf-calls")"
    # Recorded calls with no reporter to read them: deleted all the same.
    mkdir -p "$art/rpc" && echo '[]' >"$art/rpc/dev-1.json"
    mv "$work/ad4m-devtools/scripts" "$work/ad4m-devtools/scripts.off"
    out="$(bash "$SCRIPT" rpc-report coasys-spaces 2>&1)" || fail "rpc-report failed with no reporter: $out"
    [ ! -e "$art/rpc" ] || fail "the recorded calls stayed with no reporter"
    mv "$work/ad4m-devtools/scripts.off" "$work/ad4m-devtools/scripts"
    mkdir -p "$art/rpc" && echo '[]' >"$art/rpc/dev-1.json"
    cat >"$work/ad4m-devtools/scripts/rpc-report.mjs" <<'EOF'
import { writeFileSync, mkdirSync } from 'node:fs';
const a = process.argv.slice(2);
const out = a[a.indexOf('--out') + 1];
const label = a[a.indexOf('--label') + 1];
mkdirSync(out, { recursive: true });
writeFileSync(`${out}/args.txt`, a.join(' '));
// Two exports and their total, as the report writes them for several files.
const rec = (exp, calls, peak, p95) => [
  { metric: 'rpc.calls', value: calls, unit: 'count', better: 'lower', params: { export: exp } },
  { metric: 'rpc.peak_in_flight', value: peak, unit: 'count', better: 'lower', params: { export: exp } },
  { metric: 'rpc.p95_ms', value: p95, unit: 'ms', better: 'lower', params: { export: exp } },
];
writeFileSync(`${out}/rpc-metrics.json`, JSON.stringify({ metrics: [...rec(`${label}-1`, 100, 50, 900), ...rec(`${label}-2`, 245, 60, 800), ...rec('total', 345, 106, 2213)] }));
EOF
    out="$(bash "$SCRIPT" rpc-report coasys-spaces 2>&1)" || fail "rpc-report failed: $out"
    [ "$(tail -1 <<<"$out")" = "rpc: 345 calls, peak 106 in flight, p95 2213 ms" ] || fail "totals line: $out"
    # Every request and answer in full: never uploaded with the artifacts.
    [ ! -e "$art/rpc" ] || fail "the recorded calls stayed after the report: $(ls -A "$art/rpc")"
    [ "$(cat "$art/rpc-report/args.txt")" = "$art/rpc/dev-1.json --out $art/rpc-report --label coasys-spaces --sourcemaps $work/we/apps/we-web/dist" ] ||
        fail "report called as: $(cat "$art/rpc-report/args.txt")"
    [ "$(bash "$SCRIPT" rpc-summary)" = "rpc: 345 calls, peak 106 in flight, p95 2213 ms" ] || fail "rpc-summary"
    echo 0 >"$art/test.exit"
    bash "$SCRIPT" perf >/dev/null 2>&1 || fail "perf failed"
    grep -qE "^record --job coasys-spaces --ad4m-sha $SHA --run-id local-coasys-spaces-[0-9TZ]+ --status passed $art/rpc-report/rpc-metrics.json$" "$TMP/perf-calls" ||
        fail "record: $(cat "$TMP/perf-calls")"
    grep -qE '^check --job coasys-spaces --run-id local-coasys-spaces-' "$TMP/perf-calls" || fail "a passed run is not checked"
    rm "$TMP/perf-calls"
    echo 3 >"$art/test.exit"
    bash "$SCRIPT" perf >/dev/null 2>&1 || fail "perf failed on a failed run"
    grep -q -- '--status failed' "$TMP/perf-calls" || fail "a failed run is not recorded as failed: $(cat "$TMP/perf-calls")"
    ! grep -q '^check' "$TMP/perf-calls" || fail "a failed run is checked"
}

# A model server on a free port that lists the given model ids at /v1/models. With OLLAMA=1 it
# also answers Ollama's /api/version, /api/show (num_ctx $OWN_CTX when set) and /api/create, and
# writes each create request to $TMP/created.
serve_models() {
    rm -f "$TMP/port"
    OLLAMA="${OLLAMA:-}" OWN_CTX="${OWN_CTX:-}" CREATED="$TMP/created" node -e '
      const ids = process.argv.slice(1);
      const s = require("http").createServer((req, res) => {
        res.setHeader("content-type", "application/json");
        if (req.url === "/v1/models") {
          return res.end(JSON.stringify({ object: "list", data: ids.map((id) => ({ id, object: "model" })) }));
        }
        if (process.env.OLLAMA && req.url === "/api/version") return res.end(JSON.stringify({ version: "0.12.0" }));
        if (process.env.OLLAMA && req.url === "/api/show" && req.method === "POST") {
          const p = process.env.OWN_CTX ? "num_ctx                        " + process.env.OWN_CTX + "\ntemperature 0.6" : "temperature 0.6";
          return res.end(JSON.stringify({ parameters: p }));
        }
        if (process.env.OLLAMA && req.url === "/api/create" && req.method === "POST") {
          let body = "";
          req.on("data", (c) => (body += c));
          return req.on("end", () => {
            require("fs").appendFileSync(process.env.CREATED, body + "\n");
            res.end(JSON.stringify({ status: "success" }));
          });
        }
        res.writeHead(404);
        res.end();
      });
      s.listen(0, "127.0.0.1", () => console.log(s.address().port));
    ' "$@" >"$TMP/port" &
    SERVER=$!
    for _ in $(seq 50); do [ -s "$TMP/port" ] && break; sleep 0.1; done
    COASYS_SPACES_LLM_BASE_URL="http://127.0.0.1:$(cat "$TMP/port")/v1"
    export COASYS_SPACES_LLM_BASE_URL
}

# A we-web without @coasys/ad4m fails the install check as missing, not as a wrong resolution.
test_check_override_missing_package() {
    local body out
    body="$(sed -n '/^check_override() {/,/^}/p' "$SOURCE")"
    [ -n "$body" ] || { fail "check_override not found in the script"; return; }
    mkdir -p "$TMP/we/apps/we-web/node_modules/@coasys"
    out="$(WE_DIR="$TMP/we" WORK="$TMP/work" bash -c 'log() { echo "coasys-spaces: $*"; }; die() { echo "coasys-spaces: ERROR: $*" >&2; exit 1; }; '"$body"'; check_override ad4m /nonexistent.tgz' 2>&1)" &&
        fail "a we-web without @coasys/ad4m passed the check"
    grep -qF "we-web has no @coasys/ad4m" <<<"$out" || fail "a missing ad4m is not reported: $out"
}
test_llm_check() {
    serve_models "llama3:8b" "gemma3:12b"
    COASYS_SPACES_LLM_MODEL=gemma3:12b bash "$SCRIPT" llm-check >/dev/null 2>&1 || fail "llm-check failed with the model served"
    out="$(COASYS_SPACES_LLM_MODEL=gemma3:27b bash "$SCRIPT" llm-check 2>&1)" && fail "llm-check passed without the model"
    grep -qF "systemctl --user status llama-qwen27b" <<<"$out" || fail "a missing model does not name llama-qwen27b: $out"
    grep -qF "ollama pull" <<<"$out" && fail "a missing model still says to ollama pull: $out"
    kill "$SERVER"
    wait "$SERVER" 2>/dev/null
    # Ollama's /v1/models lists an untagged model as `<name>:latest`; the bare name is that model.
    serve_models "qwen3.8-27b-48k:latest"
    COASYS_SPACES_LLM_MODEL=qwen3.8-27b-48k bash "$SCRIPT" llm-check >/dev/null 2>&1 ||
        fail "llm-check failed on a model Ollama lists as :latest"
    COASYS_SPACES_LLM_MODEL=qwen3.8-27b bash "$SCRIPT" llm-check >/dev/null 2>&1 &&
        fail "llm-check passed on a name that is only a prefix of a served model"
    kill "$SERVER"
    wait "$SERVER" 2>/dev/null
    out="$(bash "$SCRIPT" llm-check 2>&1)" && fail "llm-check passed with no server"
    grep -qF "does not answer" <<<"$out" || fail "no server is not reported as such: $out"
    grep -qF "systemctl --user status llama-qwen27b" <<<"$out" || fail "no server does not name llama-qwen27b: $out"
    COASYS_SPACES_TIER=stub bash "$SCRIPT" llm-check >/dev/null 2>&1 || fail "the stub tier needs no model server"
    unset COASYS_SPACES_LLM_BASE_URL
}

# On Ollama, llm-check makes a variant of the model with a larger context window, and names it for
# `test`; on another server the model stays as it is.
test_llm_context_window() {
    OLLAMA=1 serve_models "gemma3:12b"
    COASYS_SPACES_LLM_MODEL=gemma3:12b bash "$SCRIPT" llm-check >/dev/null 2>&1 || fail "llm-check failed on Ollama"
    jq -e '.model == "coasys-spaces-gemma3-12b:ctx16384" and .from == "gemma3:12b" and .parameters.num_ctx == 16384' \
        "$TMP/created" >/dev/null || fail "the variant was not asked for as expected: $(cat "$TMP/created" 2>/dev/null)"
    [ "$(cat "$COASYS_SPACES_WORK/llm-model" 2>/dev/null)" = "coasys-spaces-gemma3-12b:ctx16384" ] ||
        fail "test is not told to use the variant"
    kill "$SERVER"
    wait "$SERVER" 2>/dev/null

    # A model whose own num_ctx is large enough runs as it is: no second load on the GPU.
    rm -f "$TMP/created"
    OLLAMA=1 OWN_CTX=49152 serve_models "qwen3.8-27b-48k"
    COASYS_SPACES_LLM_MODEL=qwen3.8-27b-48k bash "$SCRIPT" llm-check >/dev/null 2>&1 || fail "llm-check failed on a 48k model"
    [ ! -e "$TMP/created" ] || fail "a variant was made of a model with a 48k context: $(cat "$TMP/created")"
    [ ! -e "$COASYS_SPACES_WORK/llm-model" ] || fail "test is told to use a variant of a 48k model"
    kill "$SERVER"
    wait "$SERVER" 2>/dev/null

    serve_models "gemma3:12b"
    COASYS_SPACES_LLM_MODEL=gemma3:12b bash "$SCRIPT" llm-check >/dev/null 2>&1 || fail "llm-check failed on a plain server"
    [ ! -e "$COASYS_SPACES_WORK/llm-model" ] || fail "a plain server's model was replaced (stale variant name kept)"
    kill "$SERVER"
    wait "$SERVER" 2>/dev/null
    unset COASYS_SPACES_LLM_BASE_URL
}

# The local universe syncs spaces through a link server on 127.0.0.1:3456; the job starts one for the suite
# and stops it in every case, with a fresh data folder and --auto-admit.
test_link_server_starts_and_stops() {
    fake_link_server
    bash "$SCRIPT" link-server start >/dev/null 2>&1 || fail "link-server start failed"
    local pid
    pid="$(cat "$COASYS_SPACES_WORK/link-server/pid")"
    kill -0 "$pid" 2>/dev/null || fail "the link server is not running after start"
    curl -sf "http://127.0.0.1:$COASYS_SPACES_LINK_SERVER_PORT/health" >/dev/null || fail "/health does not answer"
    grep -qF -- "--auto-admit" "$LS_ARGS" || fail "no --auto-admit: $(cat "$LS_ARGS")"
    grep -qF -- "--data $COASYS_SPACES_WORK/link-server/data" "$LS_ARGS" || fail "no fresh data folder: $(cat "$LS_ARGS")"
    bash "$SCRIPT" link-server stop >/dev/null 2>&1 || fail "link-server stop failed"
    kill -0 "$pid" 2>/dev/null && fail "the link server still runs after stop"
    bash "$SCRIPT" link-server stop >/dev/null 2>&1 || fail "stop with nothing running is not quiet"
}

test_link_server_busy_port_names_the_holder() {
    fake_link_server
    node -e 'require("http").createServer().listen(Number(process.argv[1]), "127.0.0.1")' "$COASYS_SPACES_LINK_SERVER_PORT" &
    local holder=$!
    sleep 0.5
    out="$(bash "$SCRIPT" link-server start 2>&1)" && fail "start took a port that is held"
    grep -qF "port $COASYS_SPACES_LINK_SERVER_PORT is not free, held by:" <<<"$out" || fail "the holder is not named: $out"
    kill "$holder"
    wait "$holder" 2>/dev/null
}

test_link_server_needs_a_build() {
    COASYS_SPACES_LINK_SERVER_PORT="$(free_port)" out="$(COASYS_SPACES_LINK_SERVER_PORT="$(free_port)" bash "$SCRIPT" link-server start 2>&1)" &&
        fail "start passed without link-server/dist"
    grep -qF "link-server build" <<<"$out" || fail "the build step is not named: $out"
}

# A pid file that outlived a reboot names whatever process got that number: stop and start leave it alone.
test_link_server_stop_leaves_a_foreign_pid_alone() {
    fake_link_server
    sleep 60 &
    local other=$!
    mkdir -p "$COASYS_SPACES_WORK/link-server"
    echo "$other" >"$COASYS_SPACES_WORK/link-server/pid"
    bash "$SCRIPT" link-server stop >/dev/null 2>&1 || fail "stop failed on a foreign pid"
    kill -0 "$other" 2>/dev/null || fail "stop killed a process that is not a link server"
    [ ! -e "$COASYS_SPACES_WORK/link-server/pid" ] || fail "the stale pid file was kept"
    echo "$other" >"$COASYS_SPACES_WORK/link-server/pid"
    bash "$SCRIPT" link-server start >/dev/null 2>&1 || fail "start failed over a stale pid file"
    kill -0 "$other" 2>/dev/null || fail "start killed a process that is not a link server"
    bash "$SCRIPT" link-server stop >/dev/null 2>&1
    kill "$other" 2>/dev/null
    wait "$other" 2>/dev/null
}

# A suite that fails still stops the link server.
test_test_stops_the_link_server_when_the_suite_fails() {
    local work="$COASYS_SPACES_WORK" bin="$COASYS_SPACES_WORK/pnpm/node_modules/.bin"
    mkdir -p "$work/we/apps/we-web" "$bin"
    echo '{"name":"we","packageManager":"pnpm@1.0.0"}' >"$work/we/package.json"
    echo '{"name":"@we/app-web","scripts":{"test:spaces":"true"}}' >"$work/we/apps/we-web/package.json"
    : >"$work/ad4m-executor" && chmod 755 "$work/ad4m-executor"
    printf '#!/usr/bin/env bash\n[ "$1" = --version ] && { echo 1.0.0; exit 0; }\ncurl -sf "http://127.0.0.1:%s/health" >/dev/null || exit 9\nexit 3\n' "$(free_port)" >"$bin/pnpm"
    chmod +x "$bin/pnpm"
    fake_link_server
    # the fake pnpm checks the real port: rewrite it
    printf '#!/usr/bin/env bash\n[ "$1" = --version ] && { echo 1.0.0; exit 0; }\ncurl -sf "http://127.0.0.1:%s/health" >/dev/null || exit 9\nexit 3\n' "$COASYS_SPACES_LINK_SERVER_PORT" >"$bin/pnpm"
    bash "$SCRIPT" test >/dev/null 2>&1 && fail "test passed with a failing suite"
    [ "$(cat "$work/artifacts/test.exit" 2>/dev/null || cat "$COASYS_SPACES_ARTIFACTS/test.exit")" = 3 ] || fail "the suite did not see a link server (exit 9) or did not fail with 3"
    curl -sf "http://127.0.0.1:$COASYS_SPACES_LINK_SERVER_PORT/health" >/dev/null 2>&1 && fail "the link server still answers after the suite failed"
}

for t in test_executor_from_zst test_executor_from_gz test_executor_missing \
    test_identity_programs_come_with_the_executor \
    test_executor_checksum_mismatch test_executor_other_commit test_executor_size_mismatch \
    test_executor_unknown_file test_preflight test_dirty_checkout_is_not_recorded test_record_needs_we_sha test_record_needs_a_passed_suite test_rpc_report_stopped_leaves_no_calls test_we_ref_must_be_a_name \
    test_sdk_needs_the_checkout_at_ad4m_sha test_chromium_package test_test_records_llm_registration \
    test_test_needs_the_suite test_check_override_missing_package test_llm_check \
    test_llm_context_window test_devtools_step_never_fails_and_builds_once \
    test_test_hands_the_inject_to_the_suite_and_notes_the_exit test_rpc_report_and_perf \
    test_link_server_starts_and_stops test_link_server_busy_port_names_the_holder test_link_server_needs_a_build test_link_server_stop_leaves_a_foreign_pid_alone \
    test_test_stops_the_link_server_when_the_suite_fails; do
    echo "$t"
    setup
    "$t"
    rm -rf "$TMP"
done

if [[ "$FAILED" != 0 ]]; then
    echo "coasys-spaces tests: FAILED"
    exit 1
fi
echo "coasys-spaces tests: passed"
