#!/usr/bin/env bash
# The view coverage suite: WE's `pnpm e2e views` (apps/we-web/e2e/views/) against the executor and
# the SDK of one ad4m commit. Every view of the Coasys app, at the desktop and the phone size, in a
# fixed world: checks (roles, counts, urls, no console error) that gate the job, and screenshots
# compared with the baselines that never do. No model, no GPU. The job `we-views` in
# .circleci/config.yml runs one step per subcommand; `all` runs them in order, for a run by hand.
#
#   scripts/we-views.sh preflight    exit 10 when this ad4m commit, this WE commit and this selection
#                                    (groups, sizes) already passed (the job then halts green); kills
#                                    the last run's leftovers, clears the artifacts and pins the
#                                    resolved WE commit (<work>/we.pinned) for the we step
#   scripts/we-views.sh executor     \  coasys-spaces.sh's steps of the same names, in this job's own
#   scripts/we-views.sh sdk           | work dir: the executor, identity-store and the holder for the
#   scripts/we-views.sh we            /  commit; the packed SDK; WE at WE_REF with that SDK, Chromium
#   scripts/we-views.sh build-web    build we-web with the Coasys seed (coasys-spaces.sh's step)
#   scripts/we-views.sh baselines    fetch the head of the orphan branch we-view-baselines of WE_REPO,
#                                    read only, into <work>/baselines; with no such branch the suite
#                                    runs with no baseline (every shot is `new`)
#   scripts/we-views.sh test         run `pnpm e2e views --no-build`; its log goes to the artifacts and
#                                    its exit status to <artifacts>/test.exit. The suite's exit status
#                                    is about failed checks only: a changed screenshot never fails it.
#                                    Its data goes to <work>/tmp, emptied before and after, also when
#                                    the step is stopped (the suite runs in a process group of its own)
#   scripts/we-views.sh cleanup      stop what a stopped run left (executors, browsers with their data
#                                    under <work>/tmp) and empty the data dir
#   scripts/we-views.sh perf         hand <artifacts>/metrics.json to the performance history as job
#                                    we-views: scripts/perf/record, report, then scripts/perf/check on
#                                    a passed run
#   scripts/we-views.sh record       note this commit pair and selection as passed (for preflight);
#                                    fails unless the suite passed (test.exit 0)
#   scripts/we-views.sh summary      print the run's summary.md, or why there is none
#   scripts/we-views.sh all          every step above, preflight forced; the job's exit status is the
#                                    suite's
#
# Environment (all optional):
#   AD4M_SHA                 the ad4m commit (CIRCLE_SHA1, else HEAD)
#   WE_REPO, WE_REF          WE's repository and the branch, tag or full commit (dev)
#   WE_VIEWS_WORK            work dir: WE clone, packed SDK, executor, baselines, WE's pnpm,
#                            the data dir (~/.cache/ad4m-ci/we-views). Not /tmp, a shared tmpfs on the CI host
#   WE_VIEWS_ARTIFACTS       what the suite writes: manifest.json, summary.md, junit.xml, metrics.json,
#                            report.html, shots/, diffs/, traces/, logs (<work>/artifacts); preflight
#                            empties it. The suite reads it as WE_E2E_ARTIFACTS and as WE_VIEWS_ARTIFACTS
#   WE_VIEWS_STATE           the last passed run (~/.local/state/ad4m-ci/we-views)
#   WE_VIEWS_FORCE=1         preflight never skips (the suite reads it too)
#   WE_VIEWS_NO_BUILD=1      fail instead of building an executor that is not published
#   WE_VIEWS_GROUPS          comma separated view groups, passed as --groups (empty: all)
#   WE_VIEWS_SIZES           comma separated sizes, passed as --sizes (empty: all)
#   WE_VIEWS_WORKERS         worlds the suite runs at once, passed through (the suite's default when unset)
#   WE_VIEWS_DEADLINE_MIN    the suite's own deadline, passed through
#   WE_VIEWS_BASELINE_BRANCH the baseline branch of WE_REPO (we-view-baselines)
#   WE_VIEWS_TEST_TIMEOUT    the longest the test step lets the suite live (100m; a timeout(1) duration).
#                            At the limit the step ends the suite and exits 124
#   EXECUTOR_PUBLISH_DIR     the published programs (/mnt/hdd/executor-artifacts)
#   PERF_HISTORY_*           where scripts/perf keeps the history (see scripts/perf/perf.mjs).
#                            PERF_ARTIFACTS_DIR: <artifacts>/perf
set -euo pipefail

REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
AD4M_SHA="${AD4M_SHA:-${CIRCLE_SHA1:-$(git -C "$REPO" rev-parse HEAD)}}"
WE_REPO="${WE_REPO:-https://github.com/coasys/we.git}"
WE_REF="${WE_REF:-dev}"
WORK="${WE_VIEWS_WORK:-${XDG_CACHE_HOME:-$HOME/.cache}/ad4m-ci/we-views}"
ARTIFACTS="${WE_VIEWS_ARTIFACTS:-$WORK/artifacts}"
STATE="${WE_VIEWS_STATE:-${XDG_STATE_HOME:-$HOME/.local/state}/ad4m-ci/we-views}"
VIEW_GROUPS="${WE_VIEWS_GROUPS:-}"
VIEW_SIZES="${WE_VIEWS_SIZES:-}"
BASELINE_BRANCH="${WE_VIEWS_BASELINE_BRANCH:-we-view-baselines}"
TEST_TIMEOUT="${WE_VIEWS_TEST_TIMEOUT:-100m}"
JOB=we-views

WE_DIR="$WORK/we"
EXECUTOR="$WORK/ad4m-executor"
IDENTITY_STORE="$WORK/identity-store"
HOLDER="$WORK/holder"
DATA="$WORK/tmp"
BASELINES="$WORK/baselines"
METRICS="$ARTIFACTS/metrics.json"
SKIP=10

log() { echo "we-views: $*"; }
die() {
    echo "we-views: ERROR: $*" >&2
    exit 1
}

is_sha() { printf '%s' "$1" | grep -Eq '^[0-9a-f]{40}$'; }

[[ $VIEW_GROUPS =~ ^[A-Za-z0-9._,-]*$ ]] || die "WE_VIEWS_GROUPS '$VIEW_GROUPS' is not a comma separated list of names"
[[ $VIEW_SIZES =~ ^[A-Za-z0-9._,-]*$ ]] || die "WE_VIEWS_SIZES '$VIEW_SIZES' is not a comma separated list of names"
[[ $BASELINE_BRANCH =~ ^[A-Za-z0-9._/-]+$ && $BASELINE_BRANCH != -* ]] || die "WE_VIEWS_BASELINE_BRANCH '$BASELINE_BRANCH' is not a branch name"
[[ $TEST_TIMEOUT =~ ^[1-9][0-9]*[smh]?$ ]] || die "WE_VIEWS_TEST_TIMEOUT '$TEST_TIMEOUT' is not a duration such as 100m"
[[ $WE_REF =~ ^[A-Za-z0-9._/-]+$ && $WE_REF != -* ]] || die "WE_REF '$WE_REF' is not a branch, tag or commit name"

# $DATA, $ARTIFACTS and $WORK's parts get rm -rf, whatever the subcommand. Refuse the values that
# would make that disastrous: a relative path, a . or .. part, / or $HOME itself.
guard_rm_dirs() {
    local var val norm home
    home="$(printf '%s' "$HOME" | tr -s /)"
    home="${home%/}"
    for var in WORK ARTIFACTS; do
        val="${!var}"
        case "$val" in
            /*) ;;
            *) die "$var '$val' is not an absolute path" ;;
        esac
        case "/$val/" in
            */./* | */../*) die "$var '$val' has a . or .. part" ;;
        esac
        norm="$(printf '%s' "$val" | tr -s /)"
        norm="${norm%/}"
        if [ -z "$norm" ] || [ "$norm" = "$home" ]; then
            die "$var is '${!var}'; a run rm -rf's under it"
        fi
    done
}
guard_rm_dirs

# coasys-spaces.sh's step of the same name, in this job's work dir. The work dir differs because the
# jobs are in different serial groups and may run at once.
coasys_spaces() {
    COASYS_SPACES_WORK="$WORK" \
        COASYS_SPACES_ARTIFACTS="$ARTIFACTS" \
        COASYS_SPACES_NO_BUILD="${WE_VIEWS_NO_BUILD:-}" \
        AD4M_SHA="$AD4M_SHA" WE_REPO="$WE_REPO" WE_REF="${2:-$WE_REF}" \
        bash "$REPO/scripts/coasys-spaces.sh" "$1" "${@:3}"
}

# What the we step clones: the commit preflight pinned in we.pinned, or WE_REF when the steps run
# without a preflight that resolved one. coasys-spaces.sh's we takes a full sha.
we_ref() {
    local pin
    pin="$(cat "$WORK/we.pinned" 2>/dev/null || true)"
    echo "${pin:-$WE_REF}"
}

cmd_we() { coasys_spaces we "$(we_ref)"; }

# What a pass is recorded under: both commits and what was selected. A run of one group does not
# stand for a run of all.
run_key() { echo "$AD4M_SHA $1 groups=${VIEW_GROUPS:-all} sizes=${VIEW_SIZES:-all}"; }

cmd_preflight() {
    cmd_cleanup
    rm -rf "$ARTIFACTS"
    mkdir -p "$ARTIFACTS" "$WORK"
    local we_sha last changes
    rm -f "$WORK/unrecorded" "$WORK/we.pinned"
    changes="$(git -C "$REPO" status --porcelain)"
    if [ -n "$changes" ]; then
        printf '%s\n' "$changes" >"$WORK/unrecorded"
        log "the checkout has changes; this run will not be recorded:"
        printf '%s\n' "$changes" | head -20
        return 0
    fi
    if is_sha "$WE_REF"; then
        we_sha="$WE_REF"
    else
        we_sha="$(git ls-remote "$WE_REPO" "refs/heads/$WE_REF" "refs/tags/$WE_REF" "refs/tags/$WE_REF^{}" |
            awk '$2 ~ /\^\{\}$/ {peeled = $1} NR == 1 {first = $1} END {print (peeled != "" ? peeled : first)}' || true)"
    fi
    if [ -z "$we_sha" ]; then
        log "cannot resolve WE ref '$WE_REF' on $WE_REPO; running"
        return 0
    fi
    # The we step clones exactly this commit: a push to WE_REF between now and then must not
    # measure another WE than the skip check's.
    printf '%s\n' "$we_sha" >"$WORK/we.pinned"
    if [ "${WE_VIEWS_FORCE:-}" = 1 ]; then
        log "WE_VIEWS_FORCE=1; running ad4m $AD4M_SHA with WE $we_sha"
        return 0
    fi
    last="$(cat "$STATE/last-success" 2>/dev/null || true)"
    if [ "$last" = "$(run_key "$we_sha")" ]; then
        log "ad4m $AD4M_SHA with WE $we_sha already passed ($last); skipping"
        return "$SKIP"
    fi
    log "ad4m $AD4M_SHA with WE $we_sha (last passed: ${last:-none}); running"
}

# WE's own pnpm, as coasys-spaces.sh's we step installed it, first on PATH.
use_we_pnpm() {
    local bin="$WORK/pnpm/node_modules/.bin"
    [ -x "$bin/pnpm" ] || die "no pnpm in $WORK/pnpm (run the we step)"
    export PATH="$bin:$PATH"
}

empty_data() {
    rm -rf "$DATA"
    mkdir -p "$DATA"
}

# A literal string as an extended regular expression (pkill -f reads its pattern as one).
regex_quote() { printf '%s' "$1" | sed 's/[][\\.^$*+?(){}|]/\\&/g'; }

# What a stopped step can leave on a shared runner: executors and identity programs, a suite process with its data under $DATA. Killed by command line, this user's processes
# only, the paths matched as literal text; no match is not an error. Then the data dir goes.
cmd_cleanup() {
    local program
    for program in "$EXECUTOR" "$IDENTITY_STORE" "$HOLDER"; do
        pkill -u "$(id -u)" -f "^$(regex_quote "$program")( |\$)" 2>/dev/null || true
    done
    pkill -u "$(id -u)" -f "$(regex_quote "$DATA/")" 2>/dev/null || true
    empty_data
}

# The head of the orphan branch of baselines, read only: a fetch of one commit, no push. No branch
# yet, or no answer from WE_REPO, is a run with no baseline, not a failure: the first run has none.
cmd_baselines() {
    local sha
    rm -rf "$BASELINES" "$WORK/baseline.sha"
    mkdir -p "$WORK" "$ARTIFACTS"
    if ! sha="$(git ls-remote --exit-code --heads "$WE_REPO" "refs/heads/$BASELINE_BRANCH" 2>/dev/null | awk 'NR == 1 {print $1}')" ||
        ! is_sha "$sha"; then
        log "no branch $BASELINE_BRANCH on $WE_REPO: the run has no baseline"
        echo none >"$ARTIFACTS/baseline.txt"
        return 0
    fi
    mkdir -p "$BASELINES"
    git -C "$BASELINES" init -q
    git -C "$BASELINES" remote add origin "$WE_REPO"
    if ! git -C "$BASELINES" fetch -q --depth 1 origin "$sha" || ! git -C "$BASELINES" checkout -q FETCH_HEAD; then
        rm -rf "$BASELINES"
        log "cannot fetch $BASELINE_BRANCH ($sha): the run has no baseline"
        echo none >"$ARTIFACTS/baseline.txt"
        return 0
    fi
    echo "$sha" >"$WORK/baseline.sha"
    echo "$BASELINE_BRANCH $sha" >"$ARTIFACTS/baseline.txt"
    log "baselines: $BASELINE_BRANCH at $sha"
}

# The way out of the suite in cmd_test, whether it returned or the step was stopped (a timeout's or a
# cancel's TERM): TERM the suite's whole process group (the executors and browsers it opened, not
# just pnpm), give it a few seconds, KILL it, wait for it and empty the data dir. The status the
# function had stays the step's.
suite_cleanup() {
    local rc=$?
    trap - EXIT TERM INT
    if [ -n "${suite_pid:-}" ] && kill -0 -- "-$suite_pid" 2>/dev/null; then
        kill -TERM -- "-$suite_pid" 2>/dev/null || true
        local i
        for i in 1 2 3 4 5; do
            kill -0 -- "-$suite_pid" 2>/dev/null || break
            sleep 1
        done
        kill -KILL -- "-$suite_pid" 2>/dev/null || true
        wait "$suite_pid" 2>/dev/null || true
    fi
    empty_data
    exit "$rc"
}

cmd_test() {
    [ -x "$EXECUTOR" ] && [ -x "$IDENTITY_STORE" ] && [ -x "$HOLDER" ] ||
        die "no executor, identity-store and holder in $WORK (run the executor step)"
    # `pnpm e2e` of a WE with no `views` suite would print its list of suites and could exit 0.
    node -e '
      const fs = require("fs");
      const [root] = process.argv.slice(1);
      const pkg = JSON.parse(fs.readFileSync(root + "/package.json", "utf8"));
      const script = fs.existsSync(root + "/scripts/e2e.mjs") ? fs.readFileSync(root + "/scripts/e2e.mjs", "utf8") : "";
      if (!pkg.scripts?.e2e || !/^\s*[\x22\x27]?views[\x22\x27]?\s*:/m.test(script)) process.exit(1);
    ' "$WE_DIR" || die "WE $WE_REF has no \`pnpm e2e views\` (a views suite in scripts/e2e.mjs)"
    use_we_pnpm
    mkdir -p "$ARTIFACTS"
    # This attempt's verdict and numbers only.
    rm -f "$METRICS" "$ARTIFACTS/test.exit"
    local baseline args=(views --no-build) env_args=()
    baseline="$(cat "$WORK/baseline.sha" 2>/dev/null || true)"
    [ -z "$VIEW_GROUPS" ] || args+=(--groups "$VIEW_GROUPS")
    [ -z "$VIEW_SIZES" ] || args+=(--sizes "$VIEW_SIZES")
    [ -z "$baseline" ] || env_args+=("WE_VIEWS_BASELINES=$BASELINES")
    {
        echo "ad4m $AD4M_SHA"
        echo "we $(cat "$WORK/we.sha" 2>/dev/null || echo "?") ($WE_REF)"
        echo "executor $(cat "$WORK/executor.source" 2>/dev/null || echo "?")"
        echo "baseline ${baseline:-none}"
        echo "groups ${VIEW_GROUPS:-all} sizes ${VIEW_SIZES:-all} workers ${WE_VIEWS_WORKERS:-default}"
        echo "data $DATA ($(df -h --output=avail "$WORK" | tail -1 | tr -d ' ') free)"
    } | tee "$ARTIFACTS/run.txt"
    empty_data
    local rc=0
    # setsid gives the suite a process group of its own, so suite_cleanup's kill reaches the
    # executors and the browsers. -w: if setsid has to fork, it still waits, so $! lives as long as
    # the suite. timeout bounds the suite: a Node process kept alive after its test never trips
    # CircleCI's no_output_timeout.
    suite_pid=
    trap suite_cleanup EXIT
    trap 'exit 143' TERM
    trap 'exit 130' INT
    env TMPDIR="$DATA" \
        AD4M_SHA="$AD4M_SHA" \
        AD4M_EXECUTOR="$EXECUTOR" \
        AD4M_IDENTITY_STORE="$IDENTITY_STORE" \
        AD4M_HOLDER="$HOLDER" \
        WE_E2E_ARTIFACTS="$ARTIFACTS" \
        WE_VIEWS_ARTIFACTS="$ARTIFACTS" \
        ${env_args[@]+"${env_args[@]}"} \
        setsid -w timeout --kill-after=30 "$TEST_TIMEOUT" bash -c '
            cd "$1" || exit 1
            log="$2"
            shift 2
            pnpm e2e "$@" 2>&1 | tee "$log"
            st=("${PIPESTATUS[@]}")
            # pnpm when it failed, else tee: a truncated log fails the step too.
            exit $((st[0] != 0 ? st[0] : st[1]))
        ' -- "$WE_DIR" "$ARTIFACTS/test-views.log" "${args[@]}" &
    suite_pid=$!
    wait "$suite_pid" || rc=$?
    [ "$rc" != 124 ] ||
        echo "we-views: ERROR: the suite did not exit within WE_VIEWS_TEST_TIMEOUT=$TEST_TIMEOUT; ended it" >&2
    # The suite's status, for record: CI goes on after a failed suite so its artifacts and metrics
    # are kept, and record fails the job.
    echo "$rc" >"$ARTIFACTS/test.exit"
    return "$rc"
}

# The performance history's own tool (scripts/perf; its contract is the header of scripts/perf/perf.mjs):
# metrics.json is what the suite writes in the results format. A failed run is recorded, not judged.
cmd_perf() {
    local status we_sha run_id
    [ -x "$REPO/scripts/perf/record" ] && [ -x "$REPO/scripts/perf/check" ] ||
        die "no scripts/perf/record and scripts/perf/check in this checkout (the performance history tool)"
    if [ ! -s "$ARTIFACTS/test.exit" ]; then
        log "no test result (the test step did not run): nothing recorded"
        return 0
    fi
    if [ ! -s "$METRICS" ]; then
        log "no metrics.json (the suite stopped before writing one): nothing recorded"
        return 0
    fi
    status=failed
    if [ "$(cat "$ARTIFACTS/test.exit")" = 0 ]; then status=passed; fi
    we_sha="$(cat "$WORK/we.sha" 2>/dev/null || true)"
    # One run id for record and check: the one record would choose itself in CI.
    run_id="${PERF_RUN_ID:-${CIRCLE_BUILD_NUM:+circleci-$CIRCLE_BUILD_NUM}}"
    run_id="${run_id:-local-$JOB-$(date -u +%Y%m%dT%H%M%SZ)}"
    export PERF_ARTIFACTS_DIR="${PERF_ARTIFACTS_DIR:-$ARTIFACTS/perf}"
    "$REPO/scripts/perf/record" --job "$JOB" --ad4m-sha "$AD4M_SHA" ${we_sha:+--we-sha "$we_sha"} \
        --run-id "$run_id" --status "$status" "$METRICS"
    if [ -x "$REPO/scripts/perf/report" ]; then
        "$REPO/scripts/perf/report" --job "$JOB" || log "the trend page was not drawn"
    fi
    if [ "$status" = passed ]; then
        "$REPO/scripts/perf/check" --job "$JOB" --run-id "$run_id"
    fi
}

cmd_record() {
    local we_sha rc
    rc="$(cat "$ARTIFACTS/test.exit" 2>/dev/null || true)"
    [ "$rc" = 0 ] || die "the suite did not pass (test.exit: ${rc:-none}): not recorded"
    if [ -e "$WORK/unrecorded" ]; then
        log "not recorded: the checkout had changes at preflight ($(wc -l <"$WORK/unrecorded") paths)"
        return 0
    fi
    we_sha="$(cat "$WORK/we.sha" 2>/dev/null || true)"
    is_sha "$we_sha" || die "no tested WE commit in $WORK/we.sha"
    mkdir -p "$STATE"
    run_key "$we_sha" >"$STATE/last-success.tmp"
    mv "$STATE/last-success.tmp" "$STATE/last-success"
    log "recorded $(cat "$STATE/last-success") as passed"
}

# What the job log ends with: the commits, and the suite's own summary (counts per group, the worst
# items), or why there is none.
cmd_summary() {
    echo "we-views: ad4m $AD4M_SHA, WE $(cat "$WORK/we.sha" 2>/dev/null || echo "?") ($WE_REF), baseline $(cat "$ARTIFACTS/baseline.txt" 2>/dev/null || echo "?"), test exit $(cat "$ARTIFACTS/test.exit" 2>/dev/null || echo "none")"
    if [ -s "$ARTIFACTS/summary.md" ]; then
        cat "$ARTIFACTS/summary.md"
    else
        echo "we-views: no summary.md in $ARTIFACTS; the log of the step that stopped says why"
    fi
}

case "${1:-}" in
    preflight) cmd_preflight ;;
    executor | sdk) coasys_spaces "$1" ;;
    we) cmd_we ;;
    build-web) coasys_spaces build-web ;;
    baselines) cmd_baselines ;;
    test) cmd_test ;;
    cleanup) cmd_cleanup ;;
    perf) cmd_perf ;;
    record) cmd_record ;;
    summary) cmd_summary ;;
    all)
        WE_VIEWS_FORCE=1 cmd_preflight
        # Cleaned up however the run ends, as the job's `when: always` step does.
        trap 'bash "$0" cleanup' EXIT
        coasys_spaces executor
        coasys_spaces sdk
        cmd_we
        coasys_spaces build-web
        cmd_baselines
        rc=0
        # Each in its own process: inside a subshell on the left of `||` errexit is off.
        bash "$0" test || rc=$?
        p=0
        bash "$0" perf || p=$?
        rc=$((rc ? rc : p))
        if [ "$rc" = 0 ]; then cmd_record; fi
        cmd_summary
        exit "$rc"
        ;;
    *)
        awk 'NR > 1 && /^#/ { sub(/^# ?/, ""); print; next } NR > 1 { exit }' "$0" >&2
        exit 2
        ;;
esac
