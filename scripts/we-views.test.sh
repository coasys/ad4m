#!/usr/bin/env bash
# Tests for the decisions in scripts/we-views.sh that need no build, no browser and no network:
# skipping a commit pair and selection that already passed, the arguments and environment the suite
# is started with (a fake `pnpm e2e views` in WE's own pnpm slot), the read-only fetch of the
# baseline branch from a local git repository standing in for WE (with the branch and without), the
# suite's exit status and what a stopped run leaves behind, and what goes to the performance history
# (scripts/perf/record and check, faked here). About ten seconds.
# Run: bash scripts/we-views.test.sh

set -uo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
FAILED=0
SHA=0123456789abcdef0123456789abcdef01234567
WE_SHA=89abcdef0123456789abcdef0123456789abcdef

fail() {
    echo "  FAIL: $*"
    FAILED=1
}

# A clean git repository standing in for the ad4m checkout, with the scripts and a fake
# scripts/perf that logs how it was called; the script's environment pointed into $TMP.
setup() {
    TMP="$(mktemp -d)"
    mkdir -p "$TMP/ad4m/scripts/perf"
    cp "$HERE/we-views.sh" "$HERE/coasys-spaces.sh" "$TMP/ad4m/scripts/"
    for tool in record check report; do
        printf '#!/usr/bin/env bash\necho "%s $*" >>"%s/perf-calls"\nexit "${FAKE_PERF_%s_EXIT:-0}"\n' \
            "$tool" "$TMP" "${tool^^}" >"$TMP/ad4m/scripts/perf/$tool"
        chmod +x "$TMP/ad4m/scripts/perf/$tool"
    done
    # The CI job that runs these tests has its own build number; a run by hand has none.
    unset CIRCLE_BUILD_NUM PERF_RUN_ID PERF_ARTIFACTS_DIR
    git init -q "$TMP/ad4m"
    git -C "$TMP/ad4m" add -A
    git -C "$TMP/ad4m" -c user.name=t -c user.email=t@t commit -q -m ad4m
    SCRIPT="$TMP/ad4m/scripts/we-views.sh"
    export AD4M_SHA="$SHA"
    export WE_VIEWS_WORK="$TMP/work"
    export WE_VIEWS_ARTIFACTS="$TMP/artifacts"
    export WE_VIEWS_STATE="$TMP/state"
    export EXECUTOR_PUBLISH_DIR="$TMP/publish"
    export WE_VIEWS_NO_BUILD=1
    unset WE_VIEWS_FORCE WE_VIEWS_GROUPS WE_VIEWS_SIZES WE_VIEWS_WORKERS \
        WE_VIEWS_BASELINE_BRANCH WE_VIEWS_TEST_TIMEOUT WE_REF COASYS_SPACES_WORK COASYS_SPACES_ARTIFACTS FAKE_SUITE
    # CircleCI's BASH_ENV re-exports PATH in every non-interactive bash, which would drop the fakes.
    unset BASH_ENV
    mkdir -p "$EXECUTOR_PUBLISH_DIR"
}

# A local repository stands in for WE; $WE_HEAD is its dev.
make_we_remote() {
    export WE_REPO="$TMP/we.git"
    git init -q -b dev "$WE_REPO"
    git -C "$WE_REPO" -c user.name=t -c user.email=t@t commit -q --allow-empty -m one
    WE_HEAD="$(git -C "$WE_REPO" rev-parse HEAD)"
}

# The orphan branch of baselines in that repository, with one file.
make_baseline_branch() {
    git -C "$WE_REPO" checkout -q --orphan we-view-baselines
    mkdir -p "$WE_REPO/world-v1"
    echo png >"$WE_REPO/world-v1/shot.png"
    git -C "$WE_REPO" add world-v1
    git -C "$WE_REPO" -c user.name=t -c user.email=t@t commit -q -m baselines
    BASELINE_HEAD="$(git -C "$WE_REPO" rev-parse HEAD)"
    git -C "$WE_REPO" checkout -q dev
}

# What the executor and we steps leave: the three programs, WE's pnpm (a fake that logs what
# `pnpm e2e views ...` was called with, and acts as FAKE_SUITE says: pass, fail, crash, or hang),
# and a WE with a views suite.
make_installed_we() {
    local work="$WE_VIEWS_WORK"
    mkdir -p "$work/we/scripts" "$work/pnpm/node_modules/.bin"
    for program in ad4m-executor identity-store holder; do
        printf '#!/bin/sh\nexit 0\n' >"$work/$program"
        chmod +x "$work/$program"
    done
    echo "$WE_SHA" >"$work/we.sha"
    echo published >"$work/executor.source"
    echo '{"name": "we", "packageManager": "pnpm@9.0.0", "scripts": {"e2e": "node scripts/e2e.mjs"}}' >"$work/we/package.json"
    printf 'export const SUITES = {\n  calls: {},\n  views: {},\n};\n' >"$work/we/scripts/e2e.mjs"
    cat >"$work/pnpm/node_modules/.bin/pnpm" <<'EOF'
#!/usr/bin/env bash
# `pnpm e2e views ...` runs the fake suite; `pnpm build:web` records the seed and directory it ran with.
case "$1" in
    --version)
        echo 9.0.0
        exit 0
        ;;
    build:web)
        echo "$WE_SEED $PWD" >"$WE_VIEWS_ARTIFACTS/build-web-call"
        exit 0
        ;;
    e2e) ;;
    *) exit 9 ;;
esac
shift
printf '%s\n' "$@" >"$WE_VIEWS_ARTIFACTS/suite-args"
env | grep -E '^(TMPDIR|AD4M_|WE_)' | sort >"$WE_VIEWS_ARTIFACTS/suite-env"
ls -A "$TMPDIR" >"$WE_VIEWS_ARTIFACTS/suite-data-at-start"
mkdir -p "$TMPDIR/we-live-web-run"
case "${FAKE_SUITE:-pass}" in
    crash) exit 3 ;;
    hang)
        sleep 300 &
        echo $! >"$WE_VIEWS_ARTIFACTS/suite-child.pid"
        touch "$WE_VIEWS_ARTIFACTS/suite-up"
        wait
        ;;
esac
echo '{"metrics": [{"metric": "views.states.total", "value": 4, "unit": "count", "better": "higher", "params": {"world": "world-v1"}}]}' >"$WE_VIEWS_ARTIFACTS/metrics.json"
echo '| group | pass | fail |' >"$WE_VIEWS_ARTIFACTS/summary.md"
echo "suite ${FAKE_SUITE:-pass}"
[ "${FAKE_SUITE:-pass}" = pass ] || exit 1
EOF
    chmod +x "$work/pnpm/node_modules/.bin/pnpm"
}

# $1: the expected exit status of preflight.
preflight_exits() {
    local rc=0
    out="$(bash "$SCRIPT" preflight 2>&1)" || rc=$?
    [ "$rc" = "$1" ] || fail "preflight exited $rc, not $1: $out"
}

test_preflight_skips_a_passed_pair() {
    make_we_remote
    make_installed_we
    echo "$WE_HEAD" >"$WE_VIEWS_WORK/we.sha"
    mkdir -p "$WE_VIEWS_ARTIFACTS" && touch "$WE_VIEWS_ARTIFACTS/old.png"
    preflight_exits 0
    [ ! -e "$WE_VIEWS_ARTIFACTS/old.png" ] || fail "preflight left the previous run's artifacts"
    [ "$(cat "$WE_VIEWS_WORK/we.pinned")" = "$WE_HEAD" ] || fail "preflight did not pin WE's commit"

    bash "$SCRIPT" test >/dev/null 2>&1 || fail "the fake suite did not pass"
    bash "$SCRIPT" record >/dev/null || fail "record failed"
    [ "$(cat "$WE_VIEWS_STATE/last-success")" = "$SHA $WE_HEAD groups=all sizes=all" ] ||
        fail "record wrote the wrong key: $(cat "$WE_VIEWS_STATE/last-success")"

    preflight_exits 10
    WE_VIEWS_FORCE=1 preflight_exits 0
    AD4M_SHA=1111111111111111111111111111111111111111 preflight_exits 0
    # A run of one group does not stand for a run of all, and the other way round.
    WE_VIEWS_GROUPS=frame preflight_exits 0
    WE_VIEWS_SIZES=phone preflight_exits 0
    WE_REF="$WE_HEAD" preflight_exits 10
    WE_REF=no-such-branch preflight_exits 0
    git -C "$WE_REPO" -c user.name=t -c user.email=t@t commit -q --allow-empty -m two
    preflight_exits 0
}

test_a_failed_run_is_not_recorded() {
    make_installed_we
    out="$(bash "$SCRIPT" record 2>&1)" && fail "record passed with no test result: $out"
    FAKE_SUITE=fail bash "$SCRIPT" test >/dev/null 2>&1 && fail "a failing suite passed the step"
    [ "$(cat "$WE_VIEWS_ARTIFACTS/test.exit")" = 1 ] || fail "test.exit is not the suite's status"
    out="$(bash "$SCRIPT" record 2>&1)" && fail "record passed on a failed run: $out"
    grep -qF "test.exit: 1" <<<"$out" || fail "record does not name the suite's status: $out"
    [ ! -e "$WE_VIEWS_STATE/last-success" ] || fail "a failed run was recorded as passed"
    FAKE_SUITE=crash bash "$SCRIPT" test >/dev/null 2>&1 && fail "a crashing suite passed the step"
    [ "$(cat "$WE_VIEWS_ARTIFACTS/test.exit")" = 3 ] || fail "test.exit is not 3"
}

test_dirty_checkout_is_not_recorded() {
    make_we_remote
    make_installed_we
    echo '# an edit' >>"$SCRIPT"
    preflight_exits 0
    grep -qF "will not be recorded" <<<"$out" || fail "preflight does not say the run is not recorded: $out"
    bash "$SCRIPT" test >/dev/null 2>&1
    bash "$SCRIPT" record >/dev/null 2>&1 || fail "record failed on a dirty checkout"
    [ ! -e "$WE_VIEWS_STATE/last-success" ] || fail "a dirty checkout was recorded as passed"
    FAKE_SUITE=fail bash "$SCRIPT" test >/dev/null 2>&1
    bash "$SCRIPT" record >/dev/null 2>&1 && fail "record passed a failed suite in a dirty checkout"
}

test_suite_gets_the_programs_the_arguments_and_its_data_dir() {
    make_installed_we
    mkdir -p "$WE_VIEWS_WORK/tmp/we-live-web-stale"
    out="$(WE_VIEWS_GROUPS=frame,calls WE_VIEWS_SIZES=phone WE_VIEWS_WORKERS=2 bash "$SCRIPT" test 2>&1)" ||
        fail "test failed: $out"
    local env="$WE_VIEWS_ARTIFACTS/suite-env"
    [ "$(tr '\n' ' ' <"$WE_VIEWS_ARTIFACTS/suite-args")" = "views --no-build --groups frame,calls --sizes phone " ] ||
        fail "the suite's arguments: $(tr '\n' ' ' <"$WE_VIEWS_ARTIFACTS/suite-args")"
    grep -qxF "AD4M_EXECUTOR=$WE_VIEWS_WORK/ad4m-executor" "$env" || fail "AD4M_EXECUTOR: $(cat "$env")"
    grep -qxF "AD4M_IDENTITY_STORE=$WE_VIEWS_WORK/identity-store" "$env" || fail "AD4M_IDENTITY_STORE not set"
    grep -qxF "AD4M_HOLDER=$WE_VIEWS_WORK/holder" "$env" || fail "AD4M_HOLDER not set"
    grep -qxF "AD4M_SHA=$SHA" "$env" || fail "AD4M_SHA not set"
    grep -qxF "WE_E2E_ARTIFACTS=$WE_VIEWS_ARTIFACTS" "$env" || fail "WE_E2E_ARTIFACTS not set"
    grep -qxF "WE_VIEWS_ARTIFACTS=$WE_VIEWS_ARTIFACTS" "$env" || fail "WE_VIEWS_ARTIFACTS not set"
    grep -qxF "WE_VIEWS_WORKERS=2" "$env" || fail "WE_VIEWS_WORKERS did not reach the suite"
    grep -qxF "TMPDIR=$WE_VIEWS_WORK/tmp" "$env" || fail "the suite's TMPDIR: $(grep TMPDIR "$env")"
    ! grep -q '^WE_VIEWS_BASELINES=' "$env" || fail "a baseline was named with none fetched"
    # The stale dir was gone before the suite started; the suite's own is gone after it ended.
    ! grep -qxF we-live-web-stale "$WE_VIEWS_ARTIFACTS/suite-data-at-start" || fail "the data dir was not emptied first"
    [ -z "$(ls -A "$WE_VIEWS_WORK/tmp")" ] || fail "the data dir was left with: $(ls "$WE_VIEWS_WORK/tmp")"
    grep -qF "suite pass" "$WE_VIEWS_ARTIFACTS/test-views.log" || fail "the suite's log is not in the artifacts"
    grep -qF "groups frame,calls sizes phone workers 2" "$WE_VIEWS_ARTIFACTS/run.txt" || fail "run.txt: $(cat "$WE_VIEWS_ARTIFACTS/run.txt")"
}

test_test_refuses_a_we_without_the_views_suite() {
    make_installed_we
    printf 'export const SUITES = {\n  calls: {},\n};\n' >"$WE_VIEWS_WORK/we/scripts/e2e.mjs"
    out="$(bash "$SCRIPT" test 2>&1)" && fail "test passed against a WE with no views suite"
    grep -qF "no \`pnpm e2e views\`" <<<"$out" || fail "the reason is not given: $out"
    [ ! -e "$WE_VIEWS_ARTIFACTS/suite-args" ] || fail "the suite ran"
    rm "$WE_VIEWS_WORK/identity-store"
    printf 'export const SUITES = {\n  views: {},\n};\n' >"$WE_VIEWS_WORK/we/scripts/e2e.mjs"
    out="$(bash "$SCRIPT" test 2>&1)" && fail "test passed with no identity-store: $out"
    grep -qF "identity-store and holder" <<<"$out" || fail "the reason is not given: $out"
}

test_a_stopped_run_is_cleaned_up() {
    make_installed_we
    FAKE_SUITE=hang bash "$SCRIPT" test >/dev/null 2>&1 &
    local tpid=$! i
    for i in $(seq 100); do [ -e "$WE_VIEWS_ARTIFACTS/suite-up" ] && break; sleep 0.1; done
    [ -e "$WE_VIEWS_ARTIFACTS/suite-up" ] || fail "the suite did not start"
    [ -e "$WE_VIEWS_WORK/tmp/we-live-web-run" ] || fail "the suite left no dir in the data dir"
    kill -TERM "$tpid"
    local rc=0
    wait "$tpid" || rc=$?
    [ "$rc" -ne 0 ] || fail "a killed step exited 0"
    [ -z "$(ls -A "$WE_VIEWS_WORK/tmp")" ] || fail "a killed run left its data: $(ls -A "$WE_VIEWS_WORK/tmp")"
    # A zombie (state Z) or a missing process is stopped; only a running one survived.
    local child state=
    child="$(cat "$WE_VIEWS_ARTIFACTS/suite-child.pid")"
    for i in $(seq 50); do
        state="$(ps -o stat= -p "$child" 2>/dev/null | tr -d ' ' || true)"
        case "$state" in '' | Z*) break ;; esac
        sleep 0.1
    done
    case "$state" in
        '' | Z*) ;;
        *) fail "a process from the suite's group survived (state $state)" ;;
    esac
}

test_a_suite_that_never_exits_is_ended() {
    make_installed_we
    local rc=0
    FAKE_SUITE=hang WE_VIEWS_TEST_TIMEOUT=2s bash "$SCRIPT" test >/dev/null 2>&1 || rc=$?
    [ "$rc" != 0 ] || fail "a suite that was ended passed the step"
    [ "$(cat "$WE_VIEWS_ARTIFACTS/test.exit")" = 124 ] || fail "test.exit is $(cat "$WE_VIEWS_ARTIFACTS/test.exit"), not 124"
}

test_cleanup_kills_only_this_runs_processes() {
    make_installed_we
    # Processes whose command line is the program's path, as a started executor's is.
    bash -c 'exec -a "$0" sleep 300' "$WE_VIEWS_WORK/ad4m-executor" &
    local mine=$!
    bash -c 'exec -a "$0" sleep 300' "$TMP/other-executor" &
    local other=$!
    local i
    for i in $(seq 100); do
        [ "$(tr '\0' ' ' </proc/$other/cmdline 2>/dev/null)" = "$TMP/other-executor 300 " ] &&
            [ "$(tr '\0' ' ' </proc/$mine/cmdline 2>/dev/null)" = "$WE_VIEWS_WORK/ad4m-executor 300 " ] && break
        sleep 0.05
    done
    bash "$SCRIPT" cleanup >/dev/null 2>&1 || fail "cleanup failed"
    wait "$mine" 2>/dev/null
    kill -0 "$mine" 2>/dev/null && fail "cleanup left this run's executor"
    kill -0 "$other" 2>/dev/null || fail "cleanup killed another run's executor"
    kill "$other" 2>/dev/null
    wait "$other" 2>/dev/null
    return 0
}

test_baselines_come_from_the_orphan_branch_read_only() {
    make_we_remote
    make_baseline_branch
    make_installed_we
    out="$(bash "$SCRIPT" baselines 2>&1)" || fail "baselines failed: $out"
    [ "$(cat "$WE_VIEWS_WORK/baseline.sha")" = "$BASELINE_HEAD" ] || fail "baseline.sha: $(cat "$WE_VIEWS_WORK/baseline.sha" 2>&1)"
    [ -f "$WE_VIEWS_WORK/baselines/world-v1/shot.png" ] || fail "the baselines are not checked out"
    grep -qF "we-view-baselines $BASELINE_HEAD" "$WE_VIEWS_ARTIFACTS/baseline.txt" || fail "the artifacts do not name the baseline"
    bash "$SCRIPT" test >/dev/null 2>&1 || fail "the suite failed"
    grep -qxF "WE_VIEWS_BASELINES=$WE_VIEWS_WORK/baselines" "$WE_VIEWS_ARTIFACTS/suite-env" ||
        fail "the suite was not told where the baselines are"
    # Nothing was written to the remote: its branch is where it was.
    [ "$(git -C "$WE_REPO" rev-parse we-view-baselines)" = "$BASELINE_HEAD" ] || fail "the baseline branch moved"
}

test_no_baseline_branch_is_a_run_with_no_baseline() {
    make_we_remote
    make_installed_we
    out="$(bash "$SCRIPT" baselines 2>&1)" || fail "baselines failed with no branch: $out"
    grep -qF "no baseline" <<<"$out" || fail "the log does not say so: $out"
    [ ! -e "$WE_VIEWS_WORK/baseline.sha" ] && [ ! -e "$WE_VIEWS_WORK/baselines" ] || fail "something was fetched"
    [ "$(cat "$WE_VIEWS_ARTIFACTS/baseline.txt")" = none ] || fail "baseline.txt is not none"
    # An earlier run's baselines are not used by this one.
    mkdir -p "$WE_VIEWS_WORK/baselines" && echo old >"$WE_VIEWS_WORK/baseline.sha"
    bash "$SCRIPT" baselines >/dev/null 2>&1 || fail "baselines failed the second time"
    [ ! -e "$WE_VIEWS_WORK/baselines" ] && [ ! -e "$WE_VIEWS_WORK/baseline.sha" ] || fail "the old baselines stayed"
    bash "$SCRIPT" test >/dev/null 2>&1
    ! grep -q '^WE_VIEWS_BASELINES=' "$WE_VIEWS_ARTIFACTS/suite-env" || fail "a baseline was named with none fetched"
}

test_build_web_builds_the_app_with_the_coasys_seed() {
    make_installed_we
    mkdir -p "$WE_VIEWS_ARTIFACTS"
    out="$(bash "$SCRIPT" build-web 2>&1)" || fail "build-web failed: $out"
    [ "$(cat "$WE_VIEWS_ARTIFACTS/build-web-call")" = "seeds/coasys.seed.json $WE_VIEWS_WORK/we" ] ||
        fail "build:web was called as: $(cat "$WE_VIEWS_ARTIFACTS/build-web-call")"
}

test_perf_records_the_metrics_and_judges_only_a_passed_run() {
    make_installed_we
    bash "$SCRIPT" perf >/dev/null 2>&1 || fail "perf failed before any test"
    [ ! -e "$TMP/perf-calls" ] || fail "perf recorded with no test result"
    bash "$SCRIPT" test >/dev/null 2>&1
    out="$(bash "$SCRIPT" perf 2>&1)" || fail "perf failed: $out"
    grep -qF "record --job we-views --ad4m-sha $SHA --we-sha $WE_SHA --run-id local-we-views-" "$TMP/perf-calls" ||
        fail "record was not called as expected: $(cat "$TMP/perf-calls")"
    grep -qF -- "--status passed $WE_VIEWS_ARTIFACTS/metrics.json" "$TMP/perf-calls" || fail "record: $(cat "$TMP/perf-calls")"
    grep -qF "report --job we-views" "$TMP/perf-calls" || fail "the trend page was not asked for"
    grep -qF "check --job we-views --run-id local-we-views-" "$TMP/perf-calls" || fail "check was not called on a passed run"
    # A failed run is recorded as failed and not judged; the same run id is not needed.
    rm "$TMP/perf-calls"
    FAKE_SUITE=fail bash "$SCRIPT" test >/dev/null 2>&1
    CIRCLE_BUILD_NUM=75210 bash "$SCRIPT" perf >/dev/null 2>&1 || fail "perf failed on a failed run"
    grep -qF "record --job we-views --ad4m-sha $SHA --we-sha $WE_SHA --run-id circleci-75210 --status failed" "$TMP/perf-calls" ||
        fail "a failed run was not recorded as failed: $(cat "$TMP/perf-calls")"
    ! grep -q '^check' "$TMP/perf-calls" || fail "a failed run was judged"
    # A serious regression fails the step.
    FAKE_SUITE=pass bash "$SCRIPT" test >/dev/null 2>&1
    FAKE_PERF_CHECK_EXIT=1 bash "$SCRIPT" perf >/dev/null 2>&1 && fail "a regression passed perf"
    # A suite that stopped before metrics.json: nothing to record.
    rm "$WE_VIEWS_ARTIFACTS/metrics.json" "$TMP/perf-calls"
    bash "$SCRIPT" perf >/dev/null 2>&1 || fail "perf failed with no metrics.json"
    [ ! -e "$TMP/perf-calls" ] || fail "perf recorded with no metrics.json"
}

test_summary_prints_the_suites_summary_and_the_commits() {
    make_installed_we
    out="$(bash "$SCRIPT" summary 2>&1)" || fail "summary failed"
    grep -qF "no summary.md" <<<"$out" || fail "no word about the missing summary: $out"
    bash "$SCRIPT" test >/dev/null 2>&1
    out="$(bash "$SCRIPT" summary 2>&1)" || fail "summary failed after a run"
    grep -qF "ad4m $SHA, WE $WE_SHA" <<<"$out" || fail "the commits are not named: $out"
    grep -qF "| group | pass | fail |" <<<"$out" || fail "summary.md is not printed: $out"
}

# The executor step is coasys-spaces.sh's, run in this job's work dir.
test_executor_step_uses_its_own_work_dir() {
    local dest="$EXECUTOR_PUBLISH_DIR/$SHA"
    mkdir -p "$dest"
    head -c 10000 /dev/urandom >"$TMP/exe"
    local program manifest
    for program in ad4m-executor identity-store holder; do
        manifest=$program.manifest.json
        [ "$program" != ad4m-executor ] || manifest=manifest.json
        gzip -c "$TMP/exe" >"$dest/$program.gz"
        printf '{"commit": "%s", "file": "%s", "sha256": "%s", "size": %s}\n' \
            "$SHA" "$program.gz" "$(sha256sum "$dest/$program.gz" | cut -d' ' -f1)" "$(stat -c %s "$TMP/exe")" >"$dest/$manifest"
    done
    out="$(bash "$SCRIPT" executor 2>&1)" || fail "executor failed: $out"
    for program in ad4m-executor identity-store holder; do
        cmp -s "$TMP/exe" "$WE_VIEWS_WORK/$program" || fail "$program is not in the we-views work dir: $out"
    done
    rm -r "$dest"
    out="$(bash "$SCRIPT" executor 2>&1)" && fail "executor passed with nothing published and WE_VIEWS_NO_BUILD=1"
    grep -qF "COASYS_SPACES_NO_BUILD=1" <<<"$out" || fail "WE_VIEWS_NO_BUILD did not reach coasys-spaces.sh: $out"
}

test_input_is_checked() {
    out="$(WE_VIEWS_GROUPS='a b' bash "$SCRIPT" summary 2>&1)" && fail "took a group list with a space"
    grep -qF "WE_VIEWS_GROUPS" <<<"$out" || fail "the reason is not given: $out"
    out="$(WE_VIEWS_SIZES='--x;y' bash "$SCRIPT" summary 2>&1)" && fail "took a size list with a semicolon"
    out="$(WE_REF='-bad' bash "$SCRIPT" summary 2>&1)" && fail "took WE_REF=-bad"
    out="$(WE_VIEWS_TEST_TIMEOUT=soon bash "$SCRIPT" summary 2>&1)" && fail "took WE_VIEWS_TEST_TIMEOUT=soon"
    out="$(WE_VIEWS_WORK=relative bash "$SCRIPT" summary 2>&1)" && fail "took a relative work dir"
    out="$(WE_VIEWS_ARTIFACTS="$HOME" bash "$SCRIPT" summary 2>&1)" && fail "took \$HOME as the artifacts dir"
    out="$(bash "$SCRIPT" no-such-step 2>&1)" && fail "took an unknown step"
    grep -qF "scripts/we-views.sh preflight" <<<"$out" || fail "no usage for an unknown step: $out"
}

for t in $(declare -F | awk '$3 ~ /^test_/ {print $3}'); do
    echo "$t"
    setup
    "$t"
    rm -rf "$TMP"
done

if [ "$FAILED" = 0 ]; then
    echo "all passed"
else
    echo "FAILED"
    exit 1
fi
