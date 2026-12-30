#!/usr/bin/env bash
# The coasys-spaces product suite: WE's `test:spaces` (apps/we-web/tests/live/coasys-spaces/)
# against the executor and the SDK of one ad4m commit. The nightly job `coasys-spaces` in
# .circleci/config.yml runs one step per subcommand; `all` runs them in order, for a run by hand.
#
#   scripts/coasys-spaces.sh preflight   exit 10 when this ad4m commit and this WE commit already
#                                        passed (the job then halts green); clears the artifacts
#   scripts/coasys-spaces.sh executor    the executor, identity-store and the test holder for the commit:
#                                        the published ones, or a build of all three
#   scripts/coasys-spaces.sh sdk         build core and connect-lib, and pack them
#   scripts/coasys-spaces.sh we          clone WE at WE_REF, override its ad4m pin with the packed
#                                        SDK, install with WE's pnpm, install Chromium
#   scripts/coasys-spaces.sh llm-check   the model server answers and has the model (tier `real`)
#   scripts/coasys-spaces.sh devtools    build the AD4M DevTools' page-inject.js (pinned commit,
#                                        AD4M_DEVTOOLS_REF) once per commit and note its path in
#                                        <work>/devtools-inject, which `test` hands to the suite as
#                                        AD4M_DEVTOOLS_INJECT: each browser tab then records its AD4M
#                                        RPC calls. A failure is logged and never fails the step; the
#                                        suite then runs without a trace
#   scripts/coasys-spaces.sh build-web   build we-web with the Coasys seed and WE_SOURCEMAP=1 (source
#                                        maps, so the call report names source files and lines)
#   scripts/coasys-spaces.sh link-server build|start|stop
#                                        the link server the local universe syncs spaces through
#                                        (the seed names http://127.0.0.1:3456). build: install its
#                                        dependencies and compile link-server/dist (root pnpm).
#                                        start: --auto-admit, fresh data folder, waits for /health;
#                                        dies naming the holder when the port is not free. stop: ends
#                                        it. `test` starts it and stops it in every case
#   scripts/coasys-spaces.sh test        run test:spaces, log into the artifacts; its exit status goes
#                                        to <artifacts>/test.exit
#   scripts/coasys-spaces.sh rpc-report LABEL   the DevTools' rpc-report.mjs over <artifacts>/rpc/*.json:
#                                        <artifacts>/rpc-report/rpc-report.md and rpc-metrics.json (the
#                                        metrics for scripts/perf/record, as `rpc.*`), then deletes
#                                        <artifacts>/rpc/ (full requests and answers stay off the upload).
#                                        Prints the totals line; with no trace it prints "rpc: no trace"
#   scripts/coasys-spaces.sh rpc-summary         print that totals line (calls, peak in flight, p95)
#   scripts/coasys-spaces.sh perf        hand rpc-report/rpc-metrics.json to the performance history as job
#                                        coasys-spaces: scripts/perf/record, report, then
#                                        scripts/perf/check on a passed run. Nothing without a trace
#   scripts/coasys-spaces.sh record      note this commit pair as passed (for preflight); fails
#                                        unless the suite passed (test.exit 0)
#   scripts/coasys-spaces.sh all         every step above, preflight forced
#
# Environment (all optional):
#   AD4M_SHA                    the ad4m commit (CIRCLE_SHA1, else HEAD)
#   WE_REPO, WE_REF             WE's repository and the branch, tag or full commit (dev; the nightly
#                               job passes the fixed commit of its `we-ref` parameter)
#   COASYS_SPACES_WORK          work dir: WE clone, packed SDK, executor, WE's pnpm
#                               (~/.cache/ad4m-ci/coasys-spaces). Outside the ad4m checkout, so
#                               WE's modules never resolve from ad4m's node_modules; not /tmp,
#                               which is a shared tmpfs on the CI host
#   COASYS_SPACES_ARTIFACTS     screenshots, traces and logs (<work>/artifacts); preflight empties it
#   COASYS_SPACES_STATE         the last passed commit pair (~/.local/state/ad4m-ci/coasys-spaces)
#   COASYS_SPACES_LINK_SERVER_PORT  the link server's port (3456, the one the local universe seed names)
#   COASYS_SPACES_FORCE=1       preflight never skips
#   COASYS_SPACES_NO_BUILD=1    fail instead of building programs that are not published
#   AD4M_DEVTOOLS_REF           the coasys/ad4m-devtools commit whose page-inject.js and rpc-report.mjs
#                               the trace uses (a pinned full commit)
#   PERF_HISTORY_*              where scripts/perf keeps the history (see scripts/perf/perf.mjs).
#                               PERF_ARTIFACTS_DIR: <artifacts>/perf
#   EXECUTOR_PUBLISH_DIR        the published programs (/mnt/hdd/executor-artifacts), the layout
#                               the publish-executor job's "Publish the executor on this host" step writes
#   COASYS_SPACES_TIER          real (host model, Whisper) or stub; default real
#   COASYS_SPACES_LLM_BASE_URL  OpenAI-compatible base URL. The nightly job sets staging's
#                               llama-server (http://127.0.0.1:12460/v1). The default below is
#                               Ollama, for a hand run that still points there.
#   COASYS_SPACES_LLM_MODEL     model id. The nightly job sets qwen3.8-27b-ud-q4_k_m.
#   COASYS_SPACES_LLM_NUM_CTX   Ollama only: context window of an /api/create variant
#                               (16384 when unset; empty: leave the model as the server has it).
#                               The nightly job sets this empty. llama-server has no /api/create,
#                               and this script does not call it unless /api/version says Ollama.
#   COASYS_SPACES_LLM_ENDPOINT_KIND, COASYS_SPACES_LLM_NATIVE_TOOLS,
#   COASYS_SPACES_LLM_REQUEST_TIMEOUT_SECS, COASYS_SPACES_LLM_MAX_NUM_CTX
#                               passed through to the suite. This script does not
#                               interpret them. The nightly job sets LLAMA_SERVER,
#                               true, 900 and 90112. WE's real tier reads them
#                               (we#468); unset, that harness keeps its defaults.
#   SOCIAL_DNA_PACKAGE          passed to the suite when set
set -euo pipefail

REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
AD4M_SHA="${AD4M_SHA:-${CIRCLE_SHA1:-$(git -C "$REPO" rev-parse HEAD)}}"
WE_REPO="${WE_REPO:-https://github.com/coasys/we.git}"
WE_REF="${WE_REF:-dev}"
WORK="${COASYS_SPACES_WORK:-${XDG_CACHE_HOME:-$HOME/.cache}/ad4m-ci/coasys-spaces}"
ARTIFACTS="${COASYS_SPACES_ARTIFACTS:-$WORK/artifacts}"
STATE="${COASYS_SPACES_STATE:-${XDG_STATE_HOME:-$HOME/.local/state}/ad4m-ci/coasys-spaces}"
PUBLISH_DIR="${EXECUTOR_PUBLISH_DIR:-/mnt/hdd/executor-artifacts}"
TIER="${COASYS_SPACES_TIER:-real}"
LLM_BASE_URL="${COASYS_SPACES_LLM_BASE_URL:-http://localhost:11434/v1}"
LLM_MODEL="${COASYS_SPACES_LLM_MODEL:-qwen3.8-27b-48k}"
LLM_NUM_CTX="${COASYS_SPACES_LLM_NUM_CTX-16384}"

WE_DIR="$WORK/we"
SDK_DIR="$WORK/sdk"
EXECUTOR="$WORK/ad4m-executor"
IDENTITY_STORE="$WORK/identity-store"
HOLDER="$WORK/holder"
WE_PACKAGE="@we/app-web"
DEVTOOLS_REPO="https://github.com/coasys/ad4m-devtools.git"
DEVTOOLS_REF="${AD4M_DEVTOOLS_REF:-116f3a50c67bbd9a9fd25ffbb0a885d66b64275d}"
DEVTOOLS_DIR="$WORK/ad4m-devtools"
DEVTOOLS_INJECT="$DEVTOOLS_DIR/packages/extension/dist/page-inject.js"
LINK_SERVER_PORT="${COASYS_SPACES_LINK_SERVER_PORT:-3456}"
LINK_SERVER_DIR="$WORK/link-server"
SKIP=10

log() { echo "coasys-spaces: $*"; }
die() {
    echo "coasys-spaces: ERROR: $*" >&2
    exit 1
}

is_sha() { printf '%s' "$1" | grep -Eq '^[0-9a-f]{40}$'; }

# WE_REF goes to `git fetch` and `git ls-remote`: a value that starts with `-` would be an option.
[[ $WE_REF =~ ^[A-Za-z0-9._/-]+$ && $WE_REF != -* ]] || die "WE_REF '$WE_REF' is not a branch, tag or commit name"

# The SDK and a built executor come from the checkout, so it must be the commit under test.
checkout_is_ad4m_sha() {
    local head
    head="$(git -C "$REPO" rev-parse HEAD)"
    [ "$head" = "$AD4M_SHA" ] || die "the checkout is at $head, not AD4M_SHA $AD4M_SHA"
}

# What a pass is recorded under: both commits, the tier and, in the real tier, the model.
run_key() {
    local key="$AD4M_SHA $1 $TIER"
    if [ "$TIER" = real ]; then key="$key $LLM_MODEL ctx${LLM_NUM_CTX:-default}"; fi
    echo "$key"
}

# The commit WE_REF names on WE_REPO now, without a clone.
we_remote_sha() {
    if is_sha "$WE_REF"; then
        echo "$WE_REF"
        return
    fi
    # An annotated tag lists the tag object and, as `<tag>^{}`, the commit the clone checks out.
    git ls-remote "$WE_REPO" "refs/heads/$WE_REF" "refs/tags/$WE_REF" "refs/tags/$WE_REF^{}" |
        awk '$2 ~ /\^\{\}$/ {peeled = $1} NR == 1 {first = $1} END {print (peeled != "" ? peeled : first)}'
}

cmd_preflight() {
    rm -rf "$ARTIFACTS"
    mkdir -p "$ARTIFACTS" "$WORK"
    local we_sha last changes
    # A checkout with changes tests more than AD4M_SHA: the run goes on, but does not skip and is
    # not recorded as a pass of the commit. Checked here, before the steps' own installs.
    rm -f "$WORK/unrecorded"
    changes="$(git -C "$REPO" status --porcelain)"
    if [ -n "$changes" ]; then
        printf '%s\n' "$changes" >"$WORK/unrecorded"
        log "the checkout has changes; this run will not be recorded:"
        printf '%s\n' "$changes" | head -20
        return 0
    fi
    we_sha="$(we_remote_sha || true)"
    if [ -z "$we_sha" ]; then
        log "cannot resolve WE ref '$WE_REF' on $WE_REPO; running"
        return 0
    fi
    if [ "${COASYS_SPACES_FORCE:-}" = 1 ]; then
        log "COASYS_SPACES_FORCE=1; running ad4m $AD4M_SHA with WE $we_sha"
        return 0
    fi
    last="$(cat "$STATE/last-success" 2>/dev/null || true)"
    if [ "$last" = "$(run_key "$we_sha")" ]; then
        log "ad4m $AD4M_SHA with WE $we_sha already passed ($last); skipping"
        return "$SKIP"
    fi
    log "ad4m $AD4M_SHA with WE $we_sha (last passed: ${last:-none}); running"
}

# Copies the program published for AD4M_SHA as `$1` to `$2`; `$3` is its manifest. Returns 1, with
# the reason, when there is none or it does not match its manifest.
fetch_published() {
    local name="$1" out="$2" dir="$PUBLISH_DIR/$AD4M_SHA" manifest file sum size commit tmp
    manifest="$dir/$3"
    if [ ! -r "$manifest" ]; then
        log "no published $name at $manifest"
        return 1
    fi
    commit="$(jq -r '.commit // ""' "$manifest")"
    file="$(jq -r '.file // ""' "$manifest")"
    sum="$(jq -r '.sha256 // ""' "$manifest")"
    size="$(jq -r '.size // ""' "$manifest")"
    if [ "$commit" != "$AD4M_SHA" ]; then
        log "manifest names commit '$commit', not $AD4M_SHA"
        return 1
    fi
    case "$file" in
        "$name.zst" | "$name.gz") ;;
        *)
            log "manifest names an unknown file '$file'"
            return 1
            ;;
    esac
    if [ ! -r "$dir/$file" ]; then
        log "manifest names $file, which is not in $dir"
        return 1
    fi
    if ! echo "$sum  $dir/$file" | sha256sum -c --status -; then
        log "$dir/$file does not match the manifest's sha256 $sum"
        return 1
    fi
    tmp="$out.tmp"
    case "$file" in
        *.zst) zstd -d -q -c "$dir/$file" >"$tmp" ;;
        *.gz) gzip -d -c "$dir/$file" >"$tmp" ;;
    esac || {
        log "cannot decompress $dir/$file"
        rm -f "$tmp"
        return 1
    }
    if [ -n "$size" ] && [ "$(stat -c %s "$tmp")" != "$size" ]; then
        log "decompressed $name is $(stat -c %s "$tmp") bytes, the manifest says $size"
        rm -f "$tmp"
        return 1
    fi
    chmod 755 "$tmp"
    mv "$tmp" "$out"
    log "$name from $dir (glibc $(jq -r '.glibc // "?"' "$manifest"))"
}

# The executor and the two identity programs WE's suites make their tenants with (`@we/e2e`,
# identity-tools.mjs). All three or none: the suite does not start without one of them.
fetch_published_programs() {
    fetch_published ad4m-executor "$EXECUTOR" manifest.json &&
        fetch_published identity-store "$IDENTITY_STORE" identity-store.manifest.json &&
        fetch_published holder "$HOLDER" holder.manifest.json && return 0
    rm -f "$EXECUTOR" "$IDENTITY_STORE" "$HOLDER"
    return 1
}

# The executor half of the config's `build_adam`: dapp, Deno snapshot, executor, and then the
# identity programs, with that job's command. No Holochain CLIs and no bootstrap languages: these
# programs do not need them, and the publish step publishes exactly these binaries.
build_executor() {
    checkout_is_ad4m_sha
    log "building the executor (pnpm run build-libs)"
    cd "$REPO"
    pnpm install --no-frozen-lockfile
    pnpm build-dapp
    (cd core && pnpm install --no-frozen-lockfile)
    rm -f target/release/ad4m target/release/ad4m-executor
    CI_ARTIFACT_DIR="${CI_ARTIFACT_DIR:-/var/lib/ci-artifacts}" pnpm run build-libs
    test -s target/release/ad4m-executor || die "build-libs made no target/release/ad4m-executor"
    # One graph with `ad4m`: only it vendors the OpenSSL that the holder's client needs.
    cargo build --release -p ad4m -p identity-store -p ad4m-identity-client \
        --bin identity-store --example holder \
        --features ad4m-identity-client/ws,ad4m-identity-client/test-vault
    cp target/release/ad4m-executor "$EXECUTOR.tmp"
    mv "$EXECUTOR.tmp" "$EXECUTOR"
    cp target/release/identity-store "$IDENTITY_STORE.tmp"
    mv "$IDENTITY_STORE.tmp" "$IDENTITY_STORE"
    cp target/release/examples/holder "$HOLDER.tmp"
    mv "$HOLDER.tmp" "$HOLDER"
}

cmd_executor() {
    is_sha "$AD4M_SHA" || die "AD4M_SHA '$AD4M_SHA' is not 40 hex"
    mkdir -p "$WORK"
    rm -f "$EXECUTOR" "$EXECUTOR.tmp" "$IDENTITY_STORE" "$IDENTITY_STORE.tmp" "$HOLDER" "$HOLDER.tmp"
    if fetch_published_programs; then
        echo published >"$WORK/executor.source"
    elif [ "${COASYS_SPACES_NO_BUILD:-}" = 1 ]; then
        die "no usable published executor and identity programs for $AD4M_SHA, and COASYS_SPACES_NO_BUILD=1"
    else
        build_executor
        echo built >"$WORK/executor.source"
    fi
    ls -l "$EXECUTOR" "$IDENTITY_STORE" "$HOLDER"
}

cmd_sdk() {
    checkout_is_ad4m_sha
    cd "$REPO"
    pnpm install --no-frozen-lockfile
    (cd core && pnpm install --no-frozen-lockfile)
    pnpm --filter @coasys/ad4m run build
    pnpm --filter @coasys/connect run build
    rm -rf "$SDK_DIR"
    mkdir -p "$SDK_DIR"
    # pnpm pack writes connect's `workspace:` range on @coasys/ad4m as the version; WE's override
    # sends that to the core tarball as well.
    (cd core && pnpm pack --pack-destination "$SDK_DIR")
    (cd connect-lib && pnpm pack --pack-destination "$SDK_DIR")
    sdk_tarball ad4m >/dev/null
    sdk_tarball connect >/dev/null
    ls -l "$SDK_DIR"
}

# The packed tarball of @coasys/<name>.
sdk_tarball() {
    local found
    found="$(find "$SDK_DIR" -maxdepth 1 -regextype posix-extended \
        -regex ".*/coasys-$1-[0-9][^/]*\\.tgz" -print | head -1)"
    [ -n "$found" ] || die "no packed @coasys/$1 in $SDK_DIR (run the sdk step)"
    echo "$found"
}

# WE's own pnpm (its packageManager), first on PATH so that scripts calling `pnpm` get it too.
# Versions are read in WE's dir: pnpm 10 runs the version the current dir's packageManager names,
# so in the ad4m checkout it would report ad4m's 9.15.0.
use_we_pnpm() {
    local want bin="$WORK/pnpm/node_modules/.bin"
    want="$(node -p "(require('$WE_DIR/package.json').packageManager || '').replace(/^pnpm@/, '').split('+')[0]")"
    [ -n "$want" ] || die "WE's package.json names no packageManager"
    if [ "$(cd "$WE_DIR" && "$bin/pnpm" --version 2>/dev/null || true)" != "$want" ]; then
        log "installing pnpm $want into $WORK/pnpm"
        rm -rf "$WORK/pnpm"
        npm install --silent --no-audit --no-fund --prefix "$WORK/pnpm" "pnpm@$want"
    fi
    export PATH="$bin:$PATH"
    local have
    have="$(cd "$WE_DIR" && pnpm --version)"
    [ "$have" = "$want" ] || die "pnpm in $WE_DIR is $have, not $want"
}

cmd_we() {
    local core connect
    core="$(sdk_tarball ad4m)"
    connect="$(sdk_tarball connect)"
    rm -rf "$WE_DIR"
    mkdir -p "$WE_DIR"
    git -C "$WE_DIR" init -q
    git -C "$WE_DIR" remote add origin "$WE_REPO"
    git -C "$WE_DIR" fetch -q --depth 1 origin "$WE_REF"
    git -C "$WE_DIR" checkout -q FETCH_HEAD
    git -C "$WE_DIR" rev-parse HEAD >"$WORK/we.sha"
    log "WE $WE_REF at $(cat "$WORK/we.sha")"

    # The pin is the root pnpm.overrides (WE scripts/ad4m-pin.mjs). Pointing both at this commit's
    # tarballs makes the client and the executor one commit.
    CORE_TGZ="$core" CONNECT_TGZ="$connect" node -e '
      const fs = require("fs");
      const file = process.argv[1];
      const pkg = JSON.parse(fs.readFileSync(file, "utf8"));
      pkg.pnpm = pkg.pnpm || {};
      pkg.pnpm.overrides = pkg.pnpm.overrides || {};
      pkg.pnpm.overrides["@coasys/ad4m"] = "file:" + process.env.CORE_TGZ;
      pkg.pnpm.overrides["@coasys/connect"] = "file:" + process.env.CONNECT_TGZ;
      fs.writeFileSync(file, JSON.stringify(pkg, null, 2) + "\n");
    ' "$WE_DIR/package.json"

    use_we_pnpm
    cd "$WE_DIR"
    pnpm install --no-frozen-lockfile
    check_override ad4m "$core"
    check_override connect "$connect"
    # `pnpm exec` only finds a bin of the filtered package. WE dev declares
    # playwright-core on @we/app-web. The e2e harness (coasys/we#468) moves it
    # to @we/e2e, and filtering the app then fails with "playwright-core not found".
    log "installing Chromium with $(chromium_package)"
    PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS=1 pnpm --filter "$(chromium_package)" exec playwright-core install chromium
}

# The package whose playwright-core installs Chromium. See cmd_we.
chromium_package() {
    local pkg="$WE_DIR/packages/e2e/package.json"
    if [ -f "$pkg" ] && jq -e '.dependencies["playwright-core"] // .devDependencies["playwright-core"]' >/dev/null "$pkg"; then
        echo @we/e2e
        return
    fi
    echo "$WE_PACKAGE"
}

# Fails unless we-web resolves @coasys/<name> to the packed tarball.
check_override() {
    local resolved
    # Not require.resolve: connect's exports do not list ./package.json. -e: without it realpath
    # succeeds on a path whose last part is missing.
    resolved="$(realpath -e "$WE_DIR/apps/we-web/node_modules/@coasys/$1")" ||
        die "we-web has no @coasys/$1"
    case "$resolved" in
        */node_modules/.pnpm/@coasys+$1@file+*) ;;
        *) die "we-web resolves @coasys/$1 to $resolved, not the packed tarball" ;;
    esac
    # Every file, not only the version: an SDK change between two commits often keeps it.
    rm -rf "$WORK/unpacked"
    mkdir -p "$WORK/unpacked"
    tar -xzf "$2" -C "$WORK/unpacked"
    diff -rq "$WORK/unpacked/package" "$resolved" ||
        die "we-web's @coasys/$1 ($resolved) differs from $2"
    rm -rf "$WORK/unpacked"
    log "we-web uses @coasys/$1 from $(basename "$2")"
}

cmd_llm_check() {
    if [ "$TIER" != real ]; then
        log "tier $TIER: no model server needed"
        return 0
    fi
    local models
    if ! models="$(curl -sf --max-time 15 "$LLM_BASE_URL/models")"; then
        die "the model server at $LLM_BASE_URL does not answer (GET /models). On the runner: systemctl --user status llama-qwen27b"
    fi
    # Ollama's /v1/models lists an untagged model as `<name>:latest`; the bare name is that model.
    # llama-server lists the alias as the id, with no tag.
    if ! jq -e --arg m "$LLM_MODEL" '[.data[]?.id] | (index($m) // index($m + ":latest"))' >/dev/null <<<"$models"; then
        die "the model server at $LLM_BASE_URL has no model '$LLM_MODEL' (it has: $(jq -r '[.data[]?.id] | join(", ")' <<<"$models")). On the runner: systemctl --user status llama-qwen27b (it should already serve '$LLM_MODEL'; this job does not load a model)"
    fi
    log "$LLM_BASE_URL serves $LLM_MODEL"
    rm -f "$WORK/llm-model"
    with_context_window
}

# Ollama's OpenAI endpoint runs a model with the server's default context window (often 4096 tokens)
# and cuts a longer prompt without an error; extraction's prompt is about 6,000 tokens. A request
# cannot raise it there, so on an Ollama server this makes a variant of the model with
# LLM_NUM_CTX tokens (`/api/create`, no download) and names it in $WORK/llm-model for `test`.
# A model whose own num_ctx is already that large is used as it is.
# An empty COASYS_SPACES_LLM_NUM_CTX (what the nightly job sets) skips this. A server that is not
# Ollama does too: /api/create runs only after /api/version returns a .version. llama-server
# answers that path with 404, so this never makes a variant against it.
with_context_window() {
    local root="${LLM_BASE_URL%/}" variant answer own version
    root="${root%/v1}"
    if [ -z "$LLM_NUM_CTX" ]; then
        log "COASYS_SPACES_LLM_NUM_CTX is empty; $LLM_MODEL keeps the server's context window"
        return 0
    fi
    # /api/version is Ollama's. A 404, or a body with no .version, is not Ollama: do not POST /api/create.
    version="$(curl -sf --max-time 15 "$root/api/version" || true)"
    if ! jq -e '.version' >/dev/null 2>&1 <<<"$version"; then
        log "$root is not an Ollama server; leaving $LLM_MODEL as it is (no /api/create)"
        return 0
    fi
    own="$(curl -sf --max-time 15 "$root/api/show" -H 'content-type: application/json' \
        -d "$(jq -nc --arg m "$LLM_MODEL" '{model: $m}')" |
        jq -r '(.parameters // "") | (capture("num_ctx\\s+(?<n>[0-9]+)").n // empty)' 2>/dev/null || true)"
    if [ -n "$own" ] && [ "$own" -ge "$LLM_NUM_CTX" ]; then
        log "$LLM_MODEL already has a $own-token context; no variant"
        return 0
    fi
    variant="coasys-spaces-$(printf '%s' "$LLM_MODEL" | tr ':/' '--'):ctx$LLM_NUM_CTX"
    answer="$(curl -sf --max-time 300 "$root/api/create" -H 'content-type: application/json' \
        -d "$(jq -nc --arg m "$variant" --arg f "$LLM_MODEL" --argjson n "$LLM_NUM_CTX" \
            '{model: $m, from: $f, parameters: {num_ctx: $n}, stream: false}')")" ||
        die "Ollama at $root could not make $variant from $LLM_MODEL (POST /api/create)"
    jq -e '.status == "success"' >/dev/null <<<"$answer" || die "Ollama answered /api/create with: $answer"
    mkdir -p "$WORK"
    echo "$variant" >"$WORK/llm-model"
    log "extraction runs on $variant ($LLM_MODEL with a $LLM_NUM_CTX-token context)"
}

# The model `test` names: the context-window variant `llm-check` made, else LLM_MODEL.
served_model() {
    cat "$WORK/llm-model" 2>/dev/null || echo "$LLM_MODEL"
}

# WE_SOURCEMAP=1 asks WE's we-web Vite build for source maps (apps/we-web/vite.config.ts reads it);
# a WE that does not read it builds without maps, and the call report names bundle positions.
cmd_build_web() {
    use_we_pnpm
    cd "$WE_DIR"
    WE_SOURCEMAP=1 WE_SEED=seeds/coasys.seed.json pnpm build:web
}

# The DevTools build is kept in $WORK/ad4m-devtools with the commit it was built for in .built. A
# build failure is a log line: the suite still runs, without a trace.
cmd_devtools() {
    rm -f "$WORK/devtools-inject"
    is_sha "$DEVTOOLS_REF" || {
        log "AD4M_DEVTOOLS_REF '$DEVTOOLS_REF' is not a full commit; no trace"
        return 0
    }
    if [ "$(cat "$DEVTOOLS_DIR/.built" 2>/dev/null || true)" = "$DEVTOOLS_REF" ] && [ -f "$DEVTOOLS_INJECT" ]; then
        log "ad4m-devtools $DEVTOOLS_REF already built"
    else
        # Not on the left of `||` or in an `if`: there bash ignores `set -e` inside the subshell,
        # and a failed install or build would still write .built.
        local rc=0
        set +e
        (
            set -e
            mkdir -p "$WORK"
            rm -rf "$DEVTOOLS_DIR"
            mkdir -p "$DEVTOOLS_DIR"
            git -C "$DEVTOOLS_DIR" init -q
            git -C "$DEVTOOLS_DIR" remote add origin "$DEVTOOLS_REPO"
            git -C "$DEVTOOLS_DIR" fetch -q --depth 1 origin "$DEVTOOLS_REF"
            git -C "$DEVTOOLS_DIR" checkout -q FETCH_HEAD
            use_we_pnpm
            cd "$DEVTOOLS_DIR"
            # The build needs devDependencies, which NODE_ENV=production would skip. Its own
            # packageManager pin must not make pnpm fetch another pnpm.
            export npm_config_manage_package_manager_versions=false
            pnpm install --prod=false --frozen-lockfile
            pnpm build
            [ -f "$DEVTOOLS_INJECT" ]
            printf '%s\n' "$DEVTOOLS_REF" >.built
        )
        rc=$?
        set -e
        if [ "$rc" != 0 ]; then
            rm -rf "$DEVTOOLS_DIR"
            log "ad4m-devtools $DEVTOOLS_REF did not build; the suite runs without a trace"
            return 0
        fi
    fi
    echo "$DEVTOOLS_INJECT" >"$WORK/devtools-inject"
    log "the suite records RPC calls with $DEVTOOLS_INJECT"
}

# AD4M_DEVTOOLS_INJECT for the suite, when the devtools step built the file.
use_devtools_inject() {
    local inject
    inject="$(cat "$WORK/devtools-inject" 2>/dev/null || true)"
    if [ -n "$inject" ] && [ -f "$inject" ]; then export AD4M_DEVTOOLS_INJECT="$inject"; fi
}

# The report and the metrics of the calls the suite's tabs recorded (<artifacts>/rpc/*.json).
# LABEL names the job in the report and in the metrics file.
cmd_rpc_report() {
    local label="${1:?rpc-report needs a label}" maps="$WE_DIR/apps/we-web/dist" out="$ARTIFACTS/rpc-report"
    local script="$DEVTOOLS_DIR/scripts/rpc-report.mjs" files=() map_args=()
    [ ! -d "$maps" ] || map_args=(--sourcemaps "$maps")
    # The recorded calls hold every request and answer in full, and the job uploads its artifacts:
    # they go when this step ends, however it ends. The step runs as its own process (a subshell in
    # `all`), so EXIT is the step's end; the TERM and INT traps make a stopped step exit through it.
    trap 'rm -rf "$ARTIFACTS/rpc"' EXIT
    trap 'exit 143' TERM
    trap 'exit 130' INT
    rm -rf "$out"
    shopt -s nullglob
    files=("$ARTIFACTS"/rpc/*.json)
    shopt -u nullglob
    if [ "${#files[@]}" = 0 ] || [ ! -f "$script" ]; then
        log "no trace: no recorded calls in $ARTIFACTS/rpc"
        echo "rpc: no trace"
        return 0
    fi
    node "$script" "${files[@]}" --out "$out" --label "$label" "${map_args[@]}" || {
        log "the call report failed"
        rm -rf "$out"
        echo "rpc: no trace"
        return 0
    }
    cmd_rpc_summary
}

cmd_rpc_summary() {
    node -e '
      let m = null;
      try { m = JSON.parse(require("fs").readFileSync(process.argv[1], "utf8")); } catch {}
      // The report has one record per export, and "total" besides when there are several.
      const all = (m && m.metrics) || [];
      const exports = new Set(all.map((r) => r.params && r.params.export));
      const scope = exports.has("total") ? "total" : [...exports][0];
      const v = (name) => (all.find((r) => r.metric === name && r.params && r.params.export === scope) || {}).value;
      console.log(v("rpc.calls") !== undefined
        ? `rpc: ${v("rpc.calls")} calls, peak ${v("rpc.peak_in_flight")} in flight, p95 ${v("rpc.p95_ms")} ms`
        : "rpc: no trace");
    ' "$ARTIFACTS/rpc-report/rpc-metrics.json"
}

# The suite's verdict is its exit status in test.exit; only a passed run is judged.
cmd_perf() {
    local status we_sha run_id
    [ -x "$REPO/scripts/perf/record" ] && [ -x "$REPO/scripts/perf/check" ] ||
        die "no scripts/perf/record and scripts/perf/check in this checkout (the performance history tool)"
    if [ ! -s "$ARTIFACTS/rpc-report/rpc-metrics.json" ] || [ ! -s "$ARTIFACTS/test.exit" ]; then
        log "no trace or no test result: nothing recorded"
        return 0
    fi
    status=failed
    if [ "$(cat "$ARTIFACTS/test.exit")" = 0 ]; then status=passed; fi
    we_sha="$(cat "$WORK/we.sha" 2>/dev/null || true)"
    run_id="${PERF_RUN_ID:-${CIRCLE_BUILD_NUM:+circleci-$CIRCLE_BUILD_NUM}}"
    run_id="${run_id:-local-coasys-spaces-$(date -u +%Y%m%dT%H%M%SZ)}"
    export PERF_ARTIFACTS_DIR="${PERF_ARTIFACTS_DIR:-$ARTIFACTS/perf}"
    "$REPO/scripts/perf/record" --job coasys-spaces --ad4m-sha "$AD4M_SHA" ${we_sha:+--we-sha "$we_sha"} \
        --run-id "$run_id" --status "$status" "$ARTIFACTS/rpc-report/rpc-metrics.json"
    if [ -x "$REPO/scripts/perf/report" ]; then
        "$REPO/scripts/perf/report" --job coasys-spaces || log "the trend page was not drawn"
    fi
    if [ "$status" = passed ]; then
        "$REPO/scripts/perf/check" --job coasys-spaces --run-id "$run_id"
    fi
}

cmd_link_server_build() {
    cd "$REPO"
    pnpm --filter @coasys/link-server install
    pnpm --filter @coasys/link-server build
    [ -f "$REPO/link-server/dist/index.js" ] || die "link-server/dist/index.js is missing after the build"
}

link_server_stop() {
    local pid
    pid="$(cat "$LINK_SERVER_DIR/pid" 2>/dev/null || true)"
    [ -n "$pid" ] || return 0
    # After a reboot the number can belong to another process: kill only a link server.
    if ! tr '\0' ' ' <"/proc/$pid/cmdline" 2>/dev/null | grep -qF "link-server/dist/index.js"; then
        rm -f "$LINK_SERVER_DIR/pid"
        return 0
    fi
    kill "$pid" 2>/dev/null || true
    local i
    for i in $(seq 1 40); do
        kill -0 "$pid" 2>/dev/null || break
        sleep 0.25
    done
    kill -9 "$pid" 2>/dev/null || true
    rm -f "$LINK_SERVER_DIR/pid"
}

# The local universe's seed syncs spaces through the server link language at 127.0.0.1:3456 and this
# job has no other source of one. A fresh data folder each time; --auto-admit admits every local agent.
link_server_start() {
    local entry="$REPO/link-server/dist/index.js" holder log="$ARTIFACTS/link-server.log" pid i
    [ -f "$entry" ] || die "no link server at $entry (run: scripts/coasys-spaces.sh link-server build)"
    holder="$(ss -ltnpH "sport = :$LINK_SERVER_PORT" 2>/dev/null | head -1 || true)"
    [ -z "$holder" ] || die "port $LINK_SERVER_PORT is not free, held by: $holder"
    link_server_stop
    rm -rf "$LINK_SERVER_DIR/data"
    mkdir -p "$LINK_SERVER_DIR/data" "$ARTIFACTS"
    node "$entry" --host 127.0.0.1 --port "$LINK_SERVER_PORT" --auto-admit --data "$LINK_SERVER_DIR/data" >"$log" 2>&1 &
    pid=$!
    echo "$pid" >"$LINK_SERVER_DIR/pid"
    for i in $(seq 1 60); do
        if curl -sf -o /dev/null "http://127.0.0.1:$LINK_SERVER_PORT/health"; then
            log "link server up on 127.0.0.1:$LINK_SERVER_PORT (pid $pid)"
            return 0
        fi
        kill -0 "$pid" 2>/dev/null || die "the link server stopped at start: $(tail -n 5 "$log" | tr '\n' ' ')"
        sleep 0.5
    done
    die "the link server did not answer /health on port $LINK_SERVER_PORT in 30 s"
}

cmd_link_server() {
    case "${1:-}" in
        build) cmd_link_server_build ;;
        start) link_server_start ;;
        stop) link_server_stop ;;
        *) die "usage: link-server build|start|stop" ;;
    esac
}

cmd_test() {
    [ -x "$EXECUTOR" ] || die "no executor at $EXECUTOR (run the executor step)"
    # `pnpm --filter` that matches no package, or a package without the script, runs nothing and
    # exits 0; record would then mark a pass.
    node -e '
      const pkg = require(process.argv[1]);
      if (pkg.name !== process.argv[2] || !pkg.scripts?.["test:spaces"]) process.exit(1);
    ' "$WE_DIR/apps/we-web/package.json" "$WE_PACKAGE" ||
        die "WE $WE_REF has no $WE_PACKAGE with a test:spaces script at apps/we-web"
    mkdir -p "$ARTIFACTS"
    # This attempt's calls and verdict only.
    rm -rf "$ARTIFACTS/rpc" "$ARTIFACTS/rpc-report" "$ARTIFACTS/test.exit"
    {
        echo "ad4m $AD4M_SHA"
        echo "we $(cat "$WORK/we.sha" 2>/dev/null || echo "?") ($WE_REF)"
        echo "executor $(cat "$WORK/executor.source" 2>/dev/null || echo "?")"
        echo "tier $TIER"
        [ "$TIER" = real ] && echo "model $(served_model) at $LLM_BASE_URL"
        # The four values the nightly job sets and the suite registers. Written
        # before pnpm, so a later install failure still shows what would be sent.
        echo "llm kind ${COASYS_SPACES_LLM_ENDPOINT_KIND:-unset} nativeTools ${COASYS_SPACES_LLM_NATIVE_TOOLS:-unset} requestTimeoutSecs ${COASYS_SPACES_LLM_REQUEST_TIMEOUT_SECS:-unset} maxNumCtx ${COASYS_SPACES_LLM_MAX_NUM_CTX:-unset}"
        echo "social dna ${SOCIAL_DNA_PACKAGE:-fixture}"
    } | tee "$ARTIFACTS/run.txt"
    use_we_pnpm
    use_devtools_inject
    # Stopped in every case, also when the suite or this script is killed.
    trap link_server_stop EXIT
    trap 'exit 130' INT
    trap 'exit 143' TERM
    link_server_start
    cd "$WE_DIR"
    local rc=0
    AD4M_EXECUTOR="$EXECUTOR" \
        AD4M_IDENTITY_STORE="$IDENTITY_STORE" \
        AD4M_HOLDER="$HOLDER" \
        COASYS_SPACES_TIER="$TIER" \
        COASYS_SPACES_LLM_BASE_URL="$LLM_BASE_URL" \
        COASYS_SPACES_LLM_MODEL="$(served_model)" \
        COASYS_SPACES_LLM_ENDPOINT_KIND="${COASYS_SPACES_LLM_ENDPOINT_KIND:-}" \
        COASYS_SPACES_LLM_NATIVE_TOOLS="${COASYS_SPACES_LLM_NATIVE_TOOLS:-}" \
        COASYS_SPACES_LLM_REQUEST_TIMEOUT_SECS="${COASYS_SPACES_LLM_REQUEST_TIMEOUT_SECS:-}" \
        COASYS_SPACES_LLM_MAX_NUM_CTX="${COASYS_SPACES_LLM_MAX_NUM_CTX:-}" \
        COASYS_SPACES_ARTIFACTS="$ARTIFACTS" \
        pnpm --filter "$WE_PACKAGE" test:spaces 2>&1 | tee "$ARTIFACTS/test-spaces.log" || rc=$?
    echo "$rc" >"$ARTIFACTS/test.exit"
    return "$rc"
}

cmd_record() {
    local we_sha rc
    # The suite's status (test.exit): CI lets the job go on after a failed suite so its record
    # reaches the history, and this step fails the job.
    rc="$(cat "$ARTIFACTS/test.exit" 2>/dev/null || true)"
    [ "$rc" = 0 ] || die "the suite did not pass (test.exit: ${rc:-none}): not recorded"
    if [ -e "$WORK/unrecorded" ]; then
        log "not recorded: the checkout had changes at preflight ($(wc -l <"$WORK/unrecorded") paths)"
        return 0
    fi
    we_sha="$(cat "$WORK/we.sha")"
    is_sha "$we_sha" || die "no tested WE commit in $WORK/we.sha"
    mkdir -p "$STATE"
    run_key "$we_sha" >"$STATE/last-success.tmp"
    mv "$STATE/last-success.tmp" "$STATE/last-success"
    log "recorded $(cat "$STATE/last-success") as passed"
}

case "${1:-}" in
    preflight) cmd_preflight ;;
    executor) cmd_executor ;;
    sdk) cmd_sdk ;;
    we) cmd_we ;;
    chromium-package) chromium_package ;;
    llm-check) cmd_llm_check ;;
    devtools) cmd_devtools ;;
    build-web) cmd_build_web ;;
    link-server) cmd_link_server "${2:-}" ;;
    test) cmd_test ;;
    rpc-report) cmd_rpc_report "${2:-}" ;;
    rpc-summary) cmd_rpc_summary ;;
    perf) cmd_perf ;;
    record) cmd_record ;;
    all)
        COASYS_SPACES_FORCE=1 cmd_preflight
        (cmd_executor)
        (cmd_sdk)
        (cmd_we)
        (cmd_llm_check)
        (cmd_devtools)
        (cmd_build_web)
        (cmd_link_server_build)
        rc=0
        (cmd_test) || rc=$?
        (cmd_rpc_report coasys-spaces)
        (cmd_perf)
        [ "$rc" = 0 ] || exit "$rc"
        cmd_record
        ;;
    *)
        awk 'NR > 1 && /^#/ { sub(/^# ?/, ""); print; next } NR > 1 { exit }' "$0" >&2
        exit 2
        ;;
esac
