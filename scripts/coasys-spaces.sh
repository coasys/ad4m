#!/usr/bin/env bash
# The coasys-spaces product suite: WE's `test:spaces` (apps/we-web/e2e/coasys-spaces/)
# against the executor and the SDK of one ad4m commit. The nightly job `coasys-spaces` in
# .circleci/config.yml runs one step per subcommand; `all` runs them in order, for a run by hand.
#
#   scripts/coasys-spaces.sh preflight   exit 10 when this ad4m commit and this WE commit already
#                                        passed (the job then halts green); clears the artifacts
#   scripts/coasys-spaces.sh executor    the executor for the commit: the published one, or a build
#   scripts/coasys-spaces.sh sdk         build core and connect, and pack them
#   scripts/coasys-spaces.sh we          clone WE at WE_REF, override its ad4m pin with the packed
#                                        SDK, install with WE's pnpm, install Chromium
#   scripts/coasys-spaces.sh llm-check   replay: the cache holds a recording; real, record: the
#                                        model server answers and has the model (tier `real`)
#   scripts/coasys-spaces.sh build-web   build we-web with the Coasys seed
#   scripts/coasys-spaces.sh test        run test:spaces, log into the artifacts
#   scripts/coasys-spaces.sh record      note this commit pair as passed (for preflight)
#   scripts/coasys-spaces.sh all         every step above, preflight forced
#
# The language model (tier `real`, COASYS_SPACES_LLM). Everything else in the run is real in all
# three modes; the suite talks to scripts/coasys-spaces-llm/proxy.mjs, which:
#   replay (default)  answers with responses recorded from the real model and committed in
#                     scripts/coasys-spaces-llm/cache/<model>/. No model server. A request that
#                     is not in the cache (a miss) gets an error, is written with its difference
#                     from the closest recorded one to <artifacts>/llm/misses/, and fails the
#                     test step even when the suite passes: a prompt, the model's settings or the
#                     run's course changed. Record again.
#   real              forwards to the model server and logs each call's time and token count.
#   record            as real, and saves each response; when the suite passes, they replace the
#                     committed cache of the model (also in <artifacts>/llm/recording/). Commit
#                     the change. One command:
#                       COASYS_SPACES_LLM=record COASYS_SPACES_LLM_BASE_URL=<server>/v1 \
#                           COASYS_SPACES_LLM_NUM_CTX= bash scripts/coasys-spaces.sh all
# The cache is recorded with the stubbed transcription: with a speech server
# (COASYS_SPACES_TRANSCRIPTION_BASE_URL) the prompts differ and replay misses.
#
# Environment (all optional):
#   AD4M_SHA                    the ad4m commit (CIRCLE_SHA1, else HEAD)
#   WE_REPO, WE_REF             WE's repository and the branch, tag or full commit (dev)
#   COASYS_SPACES_WORK          work dir: WE clone, packed SDK, executor, WE's pnpm
#                               (~/.cache/ad4m-ci/coasys-spaces). Outside the ad4m checkout, so
#                               WE's modules never resolve from ad4m's node_modules; not /tmp,
#                               which is a shared tmpfs on the CI host
#   COASYS_SPACES_ARTIFACTS     screenshots, traces and logs (<work>/artifacts); preflight empties it
#   COASYS_SPACES_STATE         the last passed commit pair (~/.local/state/ad4m-ci/coasys-spaces)
#   COASYS_SPACES_FORCE=1       preflight never skips
#   COASYS_SPACES_NO_BUILD=1    fail instead of building an executor that is not published
#   EXECUTOR_PUBLISH_DIR        the published executors (/mnt/hdd/executor-artifacts), the layout
#                               the publish-executor job's "Publish the executor on this host" step writes
#   COASYS_SPACES_TIER          real (a model server registered as the product does) or stub
#                               (WE's scripted one; COASYS_SPACES_LLM does not apply);
#                               default real
#   COASYS_SPACES_LLM           replay (default), real or record; see above
#   COASYS_SPACES_LLM_CACHE     the cache's base dir (scripts/coasys-spaces-llm/cache)
#   COASYS_SPACES_LLM_BASE_URL  OpenAI-compatible base URL of the model server, for real and
#                               record (http://127.0.0.1:12460/v1, staging's llama-server)
#   COASYS_SPACES_LLM_MODEL     model id (qwen3.8-27b-ud-q4_k_m)
#   COASYS_SPACES_LLM_NUM_CTX   Ollama only: context window of an /api/create variant
#                               (16384 when unset; empty: leave the model as the server has it).
#                               llama-server has no /api/create, and this script does not call
#                               it unless /api/version says Ollama.
#   COASYS_SPACES_LLM_ENDPOINT_KIND, COASYS_SPACES_LLM_NATIVE_TOOLS,
#   COASYS_SPACES_LLM_REQUEST_TIMEOUT_SECS, COASYS_SPACES_LLM_MAX_NUM_CTX
#                               how the suite registers the model (LLAMA_SERVER, true, 900,
#                               90112; empty: WE's harness default). They shape the requests,
#                               so they and the model must match between record and replay.
#   COASYS_SPACES_WAIT_SECS     the suite's wait for the model's work; real and record set
#                               twice the request timeout, so that a call and its retry fit.
#                               WE reads it in its coasys-spaces waits; a WE that does not
#                               keeps its own 600 s.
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
LLM_MODE="${COASYS_SPACES_LLM:-replay}"
LLM_BASE_URL="${COASYS_SPACES_LLM_BASE_URL:-http://127.0.0.1:12460/v1}"
LLM_MODEL="${COASYS_SPACES_LLM_MODEL:-qwen3.8-27b-ud-q4_k_m}"
LLM_NUM_CTX="${COASYS_SPACES_LLM_NUM_CTX-16384}"
LLM_KIND="${COASYS_SPACES_LLM_ENDPOINT_KIND-LLAMA_SERVER}"
LLM_NATIVE_TOOLS="${COASYS_SPACES_LLM_NATIVE_TOOLS-true}"
LLM_REQUEST_TIMEOUT="${COASYS_SPACES_LLM_REQUEST_TIMEOUT_SECS-900}"
LLM_MAX_NUM_CTX="${COASYS_SPACES_LLM_MAX_NUM_CTX-90112}"
PROXY="$REPO/scripts/coasys-spaces-llm/proxy.mjs"
LLM_CACHE="${COASYS_SPACES_LLM_CACHE:-$REPO/scripts/coasys-spaces-llm/cache}/$(printf '%s' "$LLM_MODEL" | tr ':/' '--')"

WE_DIR="$WORK/we"
SDK_DIR="$WORK/sdk"
EXECUTOR="$WORK/ad4m-executor"
WE_PACKAGE="@we/app-web"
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

[[ $LLM_MODE =~ ^(replay|real|record)$ ]] || die "COASYS_SPACES_LLM must be replay, real or record, not '$LLM_MODE'"

# What a pass is recorded under: both commits, the tier and, in the real tier, the model and
# where its answers came from.
run_key() {
    local key="$AD4M_SHA $1 $TIER"
    if [ "$TIER" = real ]; then key="$key $LLM_MODE $LLM_MODEL ctx${LLM_NUM_CTX:-default}"; fi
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
    if [ "$LLM_MODE" = record ]; then
        log "recording; running ad4m $AD4M_SHA with WE $we_sha"
        return 0
    fi
    last="$(cat "$STATE/last-success" 2>/dev/null || true)"
    if [ "$last" = "$(run_key "$we_sha")" ]; then
        log "ad4m $AD4M_SHA with WE $we_sha already passed ($last); skipping"
        return "$SKIP"
    fi
    log "ad4m $AD4M_SHA with WE $we_sha (last passed: ${last:-none}); running"
}

# Copies the executor published for AD4M_SHA to $EXECUTOR. Returns 1, with the reason, when there
# is none or it does not match its manifest.
fetch_published_executor() {
    local dir="$PUBLISH_DIR/$AD4M_SHA" manifest file sum size commit tmp
    manifest="$dir/manifest.json"
    if [ ! -r "$manifest" ]; then
        log "no published executor at $manifest"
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
        ad4m-executor.zst | ad4m-executor.gz) ;;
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
    tmp="$EXECUTOR.tmp"
    case "$file" in
        *.zst) zstd -d -q -c "$dir/$file" >"$tmp" ;;
        *.gz) gzip -d -c "$dir/$file" >"$tmp" ;;
    esac || {
        log "cannot decompress $dir/$file"
        rm -f "$tmp"
        return 1
    }
    if [ -n "$size" ] && [ "$(stat -c %s "$tmp")" != "$size" ]; then
        log "decompressed executor is $(stat -c %s "$tmp") bytes, the manifest says $size"
        rm -f "$tmp"
        return 1
    fi
    chmod 755 "$tmp"
    mv "$tmp" "$EXECUTOR"
    log "executor from $dir (glibc $(jq -r '.glibc // "?"' "$manifest"))"
}

# The executor half of the config's `build_adam`: dapp, Deno snapshot, executor. No Holochain CLIs
# and no bootstrap languages: the executor does not need them, and the publish step publishes
# exactly this binary.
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
    cp target/release/ad4m-executor "$EXECUTOR.tmp"
    mv "$EXECUTOR.tmp" "$EXECUTOR"
}

cmd_executor() {
    is_sha "$AD4M_SHA" || die "AD4M_SHA '$AD4M_SHA' is not 40 hex"
    mkdir -p "$WORK"
    rm -f "$EXECUTOR" "$EXECUTOR.tmp"
    if fetch_published_executor; then
        echo published >"$WORK/executor.source"
    elif [ "${COASYS_SPACES_NO_BUILD:-}" = 1 ]; then
        die "no usable published executor for $AD4M_SHA, and COASYS_SPACES_NO_BUILD=1"
    else
        build_executor
        echo built >"$WORK/executor.source"
    fi
    ls -l "$EXECUTOR"
}

cmd_sdk() {
    checkout_is_ad4m_sha
    cd "$REPO"
    pnpm install --no-frozen-lockfile
    (cd core && pnpm install --no-frozen-lockfile)
    pnpm --filter @coasys/ad4m run build
    pnpm --filter @coasys/ad4m-connect run build
    rm -rf "$SDK_DIR"
    mkdir -p "$SDK_DIR"
    # pnpm pack writes connect's `workspace:` range on @coasys/ad4m as the version; WE's override
    # sends that to the core tarball as well.
    (cd core && pnpm pack --pack-destination "$SDK_DIR")
    (cd connect && pnpm pack --pack-destination "$SDK_DIR")
    sdk_tarball ad4m >/dev/null
    sdk_tarball ad4m-connect >/dev/null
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
    connect="$(sdk_tarball ad4m-connect)"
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
      pkg.pnpm.overrides["@coasys/ad4m-connect"] = "file:" + process.env.CONNECT_TGZ;
      fs.writeFileSync(file, JSON.stringify(pkg, null, 2) + "\n");
    ' "$WE_DIR/package.json"

    use_we_pnpm
    cd "$WE_DIR"
    pnpm install --no-frozen-lockfile
    check_override ad4m "$core"
    check_override ad4m-connect "$connect"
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
    # Not require.resolve: connect's exports do not list ./package.json.
    resolved="$(realpath "$WE_DIR/apps/we-web/node_modules/@coasys/$1")" ||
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
    rm -f "$WORK/llm-model"
    if [ "$LLM_MODE" = replay ]; then
        node "$PROXY" check --cache "$LLM_CACHE" || die "nothing to replay for $LLM_MODEL"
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
    with_context_window
    # A replay asks for LLM_MODEL, so a recording under a variant's name would never be found.
    if [ "$LLM_MODE" = record ] && [ -e "$WORK/llm-model" ]; then
        die "recording needs $LLM_MODEL itself, not a context-window variant: set COASYS_SPACES_LLM_NUM_CTX= (empty)"
    fi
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
    if [ "$LLM_MODE" != replay ] && [ -e "$WORK/llm-model" ]; then
        cat "$WORK/llm-model"
        return
    fi
    echo "$LLM_MODEL"
}

cmd_build_web() {
    use_we_pnpm
    cd "$WE_DIR"
    WE_SEED=seeds/coasys.seed.json pnpm build:web
}

# Starts the proxy between the suite and the model (see the header) and sets LLM_URL to it. Its
# log, the requests as they came, the misses and a recording go to $ARTIFACTS/llm.
start_llm_proxy() {
    local dir="$ARTIFACTS/llm" args
    rm -rf "$dir"
    mkdir -p "$dir"
    args=(serve --mode "$LLM_MODE" --model "$(served_model)" --log "$dir" --port-file "$dir/port")
    case "$LLM_MODE" in
        replay) args+=(--cache "$LLM_CACHE") ;;
        real) args+=(--upstream "$LLM_BASE_URL") ;;
        record) args+=(--upstream "$LLM_BASE_URL" --cache "$dir/recording") ;;
    esac
    node "$PROXY" "${args[@]}" >"$dir/proxy.log" 2>&1 &
    PROXY_PID=$!
    trap 'kill "$PROXY_PID" 2>/dev/null || true' EXIT
    for _ in $(seq 100); do
        [ -s "$dir/port" ] && break
        kill -0 "$PROXY_PID" 2>/dev/null || break
        sleep 0.1
    done
    [ -s "$dir/port" ] || die "the LLM proxy did not start: $(cat "$dir/proxy.log")"
    LLM_URL="http://127.0.0.1:$(cat "$dir/port")/v1"
}

# After the suite ($1: its exit status): the calls, then a failure on a miss, then a recording
# kept.
finish_llm_proxy() {
    local dir="$ARTIFACTS/llm" misses
    kill "$PROXY_PID" 2>/dev/null || true
    wait "$PROXY_PID" 2>/dev/null || true
    # One line per call; a miss's full report is in its file.
    grep -E '^llm: (replay|real|record|MISS|NOT|ERROR)' "$dir/proxy.log" || log "the suite asked the model nothing"
    misses="$(find "$dir/misses" -type f | sort)"
    if [ -n "$misses" ]; then
        head -c 4000 "${misses%%$'\n'*}"
        echo
        die "$(wc -l <<<"$misses") model requests were not served or not recorded; see $dir/misses. A changed prompt needs a new recording (COASYS_SPACES_LLM=record)"
    fi
    if [ "$LLM_MODE" != record ]; then return 0; fi
    if [ "$1" != 0 ]; then
        log "the suite failed: the cache is unchanged (this run's recording is in $dir/recording)"
        return 0
    fi
    node "$PROXY" promote --from "$dir/recording" --to "$LLM_CACHE"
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
    # A model that really runs may be slow. A replayed one is not, and keeps the suite's waits.
    local wait_secs="${COASYS_SPACES_WAIT_SECS:-}"
    if [ -z "$wait_secs" ] && [ "$TIER" = real ] && [ "$LLM_MODE" != replay ]; then
        wait_secs=$((2 * ${LLM_REQUEST_TIMEOUT:-600}))
    fi
    mkdir -p "$ARTIFACTS"
    {
        echo "ad4m $AD4M_SHA"
        echo "we $(cat "$WORK/we.sha" 2>/dev/null || echo "?") ($WE_REF)"
        echo "executor $(cat "$WORK/executor.source" 2>/dev/null || echo "?")"
        echo "tier $TIER"
        if [ "$TIER" = real ]; then
            case "$LLM_MODE" in
                replay) echo "model $(served_model), replayed from $LLM_CACHE" ;;
                *) echo "model $(served_model) at $LLM_BASE_URL ($LLM_MODE)" ;;
            esac
        fi
        # The four values the suite registers. Written before pnpm, so a later install
        # failure still shows what would be sent.
        echo "llm kind ${LLM_KIND:-unset} nativeTools ${LLM_NATIVE_TOOLS:-unset} requestTimeoutSecs ${LLM_REQUEST_TIMEOUT:-unset} maxNumCtx ${LLM_MAX_NUM_CTX:-unset}"
        echo "wait secs ${wait_secs:-unset}"
        echo "social dna ${SOCIAL_DNA_PACKAGE:-fixture}"
    } | tee "$ARTIFACTS/run.txt"
    use_we_pnpm
    LLM_URL="$LLM_BASE_URL"
    if [ "$TIER" = real ]; then start_llm_proxy; fi
    cd "$WE_DIR"
    local rc=0
    AD4M_EXECUTOR="$EXECUTOR" \
        COASYS_SPACES_TIER="$TIER" \
        COASYS_SPACES_LLM_BASE_URL="$LLM_URL" \
        COASYS_SPACES_LLM_MODEL="$(served_model)" \
        COASYS_SPACES_LLM_ENDPOINT_KIND="$LLM_KIND" \
        COASYS_SPACES_LLM_NATIVE_TOOLS="$LLM_NATIVE_TOOLS" \
        COASYS_SPACES_LLM_REQUEST_TIMEOUT_SECS="$LLM_REQUEST_TIMEOUT" \
        COASYS_SPACES_LLM_MAX_NUM_CTX="$LLM_MAX_NUM_CTX" \
        COASYS_SPACES_WAIT_SECS="$wait_secs" \
        COASYS_SPACES_ARTIFACTS="$ARTIFACTS" \
        pnpm --filter "$WE_PACKAGE" test:spaces 2>&1 | tee "$ARTIFACTS/test-spaces.log" || rc=$?
    if [ "$TIER" = real ]; then finish_llm_proxy "$rc"; fi
    return "$rc"
}

cmd_record() {
    local we_sha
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
    build-web) cmd_build_web ;;
    test) cmd_test ;;
    record) cmd_record ;;
    all)
        COASYS_SPACES_FORCE=1 cmd_preflight
        (cmd_executor)
        (cmd_sdk)
        (cmd_we)
        (cmd_llm_check)
        (cmd_build_web)
        (cmd_test)
        cmd_record
        ;;
    *)
        awk 'NR > 1 && /^#/ { sub(/^# ?/, ""); print; next } NR > 1 { exit }' "$0" >&2
        exit 2
        ;;
esac
