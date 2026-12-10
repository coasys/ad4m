#!/usr/bin/env bash
# Tests for .github/scripts/heavy-suites-pr.sh. A fake `curl` on PATH answers
# the GitHub and CircleCI APIs from fixtures (or fails) and logs every request,
# and a fake `sleep` returns at once, so they need no network and no waiting.
# The real should-run-heavy.sh makes the decision. About 15 seconds.
# Run: bash .github/scripts/heavy-suites-pr.test.sh

set -uo pipefail

DIR="$(cd "$(dirname "$0")" && pwd)"
SCRIPT="$DIR/heavy-suites-pr.sh"
FAILED=0
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

# Fake curl: logs "METHOD URL BODY" per request, then answers by URL. A *_FAIL
# variable makes that request fail like `curl -f` on an HTTP error. CircleCI
# reads come from files in $FAKE_DIR named after the request (see cci_key);
# for the n-th read of a key, <key>.<n> wins, then <key>.after once a pipeline
# was started, then <key>.
mkdir -p "$TMP/bin"
cat > "$TMP/bin/curl" <<'EOF'
#!/usr/bin/env bash
method=GET url="" body=""
while [ $# -gt 0 ]; do
  case "$1" in
    -X) method="$2"; shift ;;
    -d|--data|--data-raw) body="$2"; [ "$method" = GET ] && method=POST; shift ;;
    -H|-o|-w|--max-time|--retry) shift ;;
    http*) url="$1" ;;
  esac
  shift
done
[ "$body" = @- ] && body="$(cat)"
echo "$method $url $body" >> "$FAKE_LOG"
echo $(( $(cat "$FAKE_CLOCK") + ${FAKE_CURL_SECS:-0} )) > "$FAKE_CLOCK"
answer() { [ -n "${2:-}" ] && exit 22; printf '%s' "$1"; exit 0; }
fixture() { # <key> <fail>
  [ -n "${2:-}" ] && exit 22
  local n f
  n=$(( $(cat "$FAKE_DIR/$1.count" 2>/dev/null || echo 0) + 1 ))
  echo "$n" > "$FAKE_DIR/$1.count"
  [ -f "$FAKE_DIR/$1.$n.fail" ] && exit 22 # the n-th read fails like an HTTP error
  for f in "$FAKE_DIR/$1.$n" "$FAKE_DIR/$1.after" "$FAKE_DIR/$1"; do
    case "$f" in *.after) grep -q '^POST .*/pipeline/run ' "$FAKE_LOG" || continue ;; esac
    [ -f "$f" ] && { cat "$f"; exit 0; }
  done
  exit 22 # 404
}
run_answer='{"id":"p-new","number":4242,"state":"created"}'
case "$url" in
  */repos/*/pulls/[0-9]*) answer "{\"head\":{\"sha\":\"${FAKE_PR_HEAD:-$FAKE_SHA}\"}}" "${FAKE_PR_FAIL:-}" ;;
  */repos/*/pulls*) answer "${FAKE_PULLS:-[]}" "${FAKE_PULLS_FAIL:-}" ;;
  */repos/*/statuses/*) answer '{}' "${FAKE_STATUS_FAIL:-}" ;;
  */pipeline/run) answer "${FAKE_CCI_RUN:-$run_answer}" "${FAKE_CCI_RUN_FAIL:-}" ;;
  */pipeline-definitions) answer "${FAKE_CCI_DEFS:-}" "${FAKE_CCI_FAIL:-}" ;;
  */api/v2/project/*/pipeline\?*) fixture pipelines "${FAKE_CCI_FAIL:-}" ;;
  */api/v2/pipeline/*/workflow) u="${url%/workflow}"; fixture "wf_${u##*/}" "${FAKE_CCI_FAIL:-}" ;;
  */api/v2/pipeline/*) fixture "pipe_${url##*/}" "${FAKE_CCI_FAIL:-}" ;;
  */api/v2/workflow/*/job) u="${url%/job}"; fixture "jobs_${u##*/}" "${FAKE_CCI_FAIL:-}" ;;
  */api/v1.1/project/*) fixture "job_${url##*/}" "${FAKE_CCI_FAIL:-}" ;;
  */api/v2/project/*) answer "${FAKE_CCI_PROJECT:-}" "${FAKE_CCI_FAIL:-}" ;;
esac
echo "fake curl: no answer for $url" >&2
exit 22
EOF
# Fake sleep: advances the fake clock. FAKE_SLEEP_TERM=1 sends TERM to the
# script instead, as a cancelled or timed-out Actions job does.
cat > "$TMP/bin/sleep" <<'EOF'
#!/usr/bin/env bash
echo "sleep $*" >> "$FAKE_LOG"
[ -n "${FAKE_SLEEP_TERM:-}" ] && kill -TERM "$PPID"
echo $(( $(cat "$FAKE_CLOCK") + $1 )) > "$FAKE_CLOCK"
EOF
# Fake date: `date +%s` reads the fake clock. Each curl adds FAKE_CURL_SECS.
cat > "$TMP/bin/date" <<'EOF'
#!/usr/bin/env bash
[ "$*" = +%s ] && exec cat "$FAKE_CLOCK"
exec /usr/bin/date "$@"
EOF
chmod +x "$TMP/bin/curl" "$TMP/bin/sleep" "$TMP/bin/date"

SHA=0123456789abcdef0123456789abcdef01234567
OTHER=89abcdef0123456789abcdef0123456789abcdef

pr() { # number draft base [label]
  local labels='[]'
  [ -n "${4:-}" ] && labels="[{\"name\":\"$4\"}]"
  printf '{"number":%s,"state":"open","draft":%s,"base":{"ref":"%s"},"labels":%s}' "$1" "$2" "$3" "$labels"
}

# event <action> <draft> <base> [extra jq assignments]: writes $TMP/event.json,
# a pull_request event for PR #30 from coasys/ad4m:feat/x.
event() {
  jq -n --arg a "$1" --argjson d "$2" --arg b "$3" --arg sha "$SHA" '{
    action: $a,
    pull_request: {number: 30, draft: $d, base: {ref: $b, repo: {full_name: "coasys/ad4m"}},
      head: {ref: "feat/x", sha: $sha, repo: {full_name: "coasys/ad4m"}}, labels: []}
  }'"${4:-}" > "$TMP/event.json"
}

# CircleCI fixtures. fx <key> <json>: the answer for that request (see the fake).
fx() { printf '%s' "$2" > "$TMP/fx/$1"; }
fx_reset() { rm -rf "$TMP/fx"; mkdir -p "$TMP/fx"; }
# pipes <id>:<number>:<sha> ...: the branch's pipeline list, as the GitHub App
# project answers it (no `vcs`; the commit is in trigger_parameters).
pipes() {
  local p items=()
  for p in "$@"; do
    IFS=: read -r id n s <<<"$p"
    items+=("{\"id\":\"$id\",\"number\":$n,\"state\":\"created\",\"trigger_parameters\":{\"git\":{\"branch\":\"feat/x\",\"checkout_sha\":\"$s\"}}}")
  done
  local IFS=,
  printf '{"items":[%s]}' "${items[*]}"
}
wf() { printf '{"items":[{"id":"wf-n","name":"nightly-llm-e2e","status":"success"},{"id":"%s","name":"build-and-test","status":"%s"}]}' "$1" "$2"; }
# jobs <name>:<number|null>:<status>[:<seconds>] ... — with <seconds>, the item
# carries started_at/stopped_at that far apart, as a finished job does.
iso() { date -u -d "@$1" +%Y-%m-%dT%H:%M:%SZ; }
jobs() {
  local j items=() times
  for j in "$@"; do
    IFS=: read -r name n st dur <<<"$j"
    times=""
    [ -n "${dur:-}" ] && times=",\"started_at\":\"$(iso 1765000000)\",\"stopped_at\":\"$(iso $(( 1765000000 + dur )))\""
    items+=("{\"name\":\"$name\",\"job_number\":$n,\"status\":\"$st\"$times}")
  done
  local IFS=,
  printf '{"items":[%s]}' "${items[*]}"
}
GATE_STEP='{"name":"Stack gate (heavy suites only for non-draft PRs to dev)"}'
# v1.1 job details: steps of a heavy job that ran, halted, is at its gate, or a light job.
step_ran() { printf '{"lifecycle":"%s","steps":[{"name":"Checkout code"},%s,{"name":"rust-executor tests"}]}' "${1:-running}" "$GATE_STEP"; }
step_halted() { printf '{"lifecycle":"finished","steps":[{"name":"Checkout code"},%s]}' "$GATE_STEP"; }
step_light() { printf '{"lifecycle":"%s","steps":[{"name":"Checkout code"},{"name":"cargo build"}]}' "${1:-finished}"; }
# A job that passed Stack gate, then halted at the Path gate (every changed file on its skip list).
step_pathskip() { printf '{"lifecycle":"finished","steps":[{"name":"Checkout code"},%s,{"name":"Path gate (on a PR, skip only when every changed file is on the skip list)"}]}' "$GATE_STEP"; }

# A pipeline p1 for $SHA whose build finished; its rust-tests job (11) ran,
# halted or is still in build.
push_ran() {
  fx pipelines "$(pipes p-old:7:ffff p1:8:$SHA)"; fx wf_p1 "$(wf wf1 running)"
  fx jobs_wf1 "$(jobs build:10:success rust-tests:11:running integration-tests-js:12:running clippy:13:running)"
  fx job_10 "$(step_light)"; fx job_11 "$(step_ran)"; fx job_12 "$(step_ran)"; fx job_13 "$(step_light running)"
}
push_halted() {
  fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
  fx jobs_wf1 "$(jobs build:10:success rust-tests:11:success integration-tests-js:12:success)"
  fx job_10 "$(step_light)"; fx job_11 "$(step_halted)"; fx job_12 "$(step_halted)"
}
push_building() {
  fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 running)"
  fx jobs_wf1 "$(jobs build:10:running rust-tests:null:blocked)"
  fx job_10 "$(step_light running)"
}
# After a pipeline/run, the new pipeline p-new (4242) for $SHA with jobs in workflow wf2.
new_pipeline() { # <jobs json> <wf status> [step for job 21]
  fx pipelines.after "$(pipes p-new:4242:$SHA p1:8:$SHA)"; fx wf_p-new "$(wf wf2 "$2")"
  fx jobs_wf2 "$1"; fx job_20 "$(step_light)"; fx job_21 "${3:-$(step_ran)}"
  fx pipe_p-new '{"id":"p-new","number":4242,"state":"created"}'
}

# check <name> <expected exit> <expected output pattern> [VAR=value ...]
check() {
  local name="$1" want_rc="$2" want_out="$3"
  shift 3
  : > "$TMP/curl.log"
  echo 1000000 > "$TMP/clock"
  rm -f "$TMP"/fx/*.count
  local out rc=0
  out="$(env -i PATH="$TMP/bin:$PATH" HOME="$TMP" FAKE_LOG="$TMP/curl.log" FAKE_DIR="$TMP/fx" FAKE_SHA="$SHA" \
    FAKE_CLOCK="$TMP/clock" \
    GITHUB_EVENT_PATH="$TMP/event.json" GITHUB_REPOSITORY=coasys/ad4m GITHUB_TOKEN=ghs_test \
    GITHUB_SERVER_URL=https://github.com GITHUB_RUN_ID=77 \
    HEAVY_GATE_COMMIT_MSG="feat: something" HEAVY_SUITES_WAIT_SECS=600 HEAVY_SUITES_POLL_SECS=60 \
    HEAVY_SUITES_GRACE_SECS=120 \
    "$@" bash "$SCRIPT" 2>&1)" || rc=$?
  if [ "$rc" != "$want_rc" ] || ! grep -qE "$want_out" <<<"$out"; then
    echo "  FAIL: $name: exit $rc (want $want_rc), output:"
    while IFS= read -r l; do echo "      $l"; done <<<"$out"
    FAILED=1
  else
    echo "  ok: $name -> $(tail -1 <<<"$out")"
  fi
}
# logged <pattern> <message>: the fake curl saw a request matching the pattern.
logged() { grep -qE "$1" "$TMP/curl.log" || { echo "  FAIL: $2"; sed 's/^/      /' "$TMP/curl.log"; FAILED=1; }; }
not_logged() { ! grep -qE "$1" "$TMP/curl.log" || { echo "  FAIL: $2"; sed 's/^/      /' "$TMP/curl.log"; FAILED=1; }; }
# statuses <state> ...: the ci/heavy-suites statuses posted for $SHA, in order.
# Each has the context, the run's target_url and at most 140 characters.
statuses() {
  local want="$*" got="" line b
  while IFS= read -r line; do
    [ -z "$line" ] && continue
    b="${line#* * }"
    if [ "$(jq -r .context <<<"$b")" != ci/heavy-suites ] \
      || [ "$(jq -r '.description | length <= 140' <<<"$b")" != true ] \
      || [ "$(jq -r .target_url <<<"$b")" != https://github.com/coasys/ad4m/actions/runs/77 ]; then
      echo "  FAIL: malformed status: $b"; FAILED=1
    fi
    # A run can end after any status (a cancel, the job's timeout), so each
    # pending names what clears it: the PR getting ready, or a re-run.
    if [ "$(jq -r .state <<<"$b")" = pending ] \
      && ! jq -r .description <<<"$b" | grep -qE '[Rr]e-run|Runs when the PR is ready'; then
      echo "  FAIL: pending without a recovery: $(jq -r .description <<<"$b")"; FAILED=1
    fi
    got="${got:+$got }$(jq -r .state <<<"$b")"
  done <<<"$(grep -E "^POST .*/repos/coasys/ad4m/statuses/$SHA " "$TMP/curl.log")"
  [ "$got" = "$want" ] || { echo "  FAIL: want statuses '$want', got '$got'"; FAILED=1; }
}
# Every pending description names a recovery that clears it.
recovery() {
  local d
  d="$(grep -E "^POST .*/statuses/" "$TMP/curl.log" | tail -1)"
  d="$(jq -r .description <<<"${d#* * }")"
  grep -qE "$1" <<<"$d" || { echo "  FAIL: description '$d' does not match '$1'"; FAILED=1; }
  ! grep -q "Rerun the CircleCI workflow before merging" <<<"$d" || { echo "  FAIL: dead-end recovery: $d"; FAILED=1; }
  ! grep -qE "(, |then |or )Re-run" <<<"$d" || { echo "  FAIL: capital letter mid-sentence: $d"; FAILED=1; }
}

CCI=(CIRCLECI_API_TOKEN=cci_test CIRCLECI_PIPELINE_DEFINITION_ID=def-1)
RUN_URL='^POST https://circleci.com/api/v2/project/circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4/pipeline/run '
RERUN='[Rr]e-run the Heavy suites workflow'
NEW_RAN="$(jobs build:20:success rust-tests:21:running)"

echo "heavy-suites-pr.sh"

# The gate skips: pending at once, no CircleCI call.
fx_reset
event synchronize true dev
check "push to a draft PR: pending" 0 'pending: Not run: PR #30 is a draft' \
  FAKE_PULLS="[$(pr 30 true dev)]" "${CCI[@]}"
statuses pending
not_logged circleci.com "a skipped PR called CircleCI"
logged 'GET https://api.github.com/repos/coasys/ad4m/pulls\?state=open&per_page=100&head=coasys%3Afeat%2Fx ' \
  "asked GitHub for the branch's PRs"
event synchronize false feat/base
check "push to a stacked PR: success (not needed)" 0 'success: Not needed: PR #30 targets feat/base, not dev' \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}"
statuses success

# No CI on a draft: the draft's pipeline halted every job, `build` (light) included, at its
# "Draft gate" step. A ready PR whose heavy suites are not due (stacked) still needs its
# light jobs, and no push comes: a new pipeline starts, and nothing waits for it.
DRAFT_GATE='{"name":"Draft gate (no CI on draft PRs)"}'
draft_halted() { printf '{"lifecycle":"finished","steps":[{"name":"Checkout code"},%s]}' "$DRAFT_GATE"; }
draft_ran() { printf '{"lifecycle":"finished","steps":[{"name":"Checkout code"},%s,{"name":"cargo build"}]}' "$DRAFT_GATE"; }
draft_pipeline() { # <build step json>
  fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
  fx jobs_wf1 "$(jobs build:10:success rust-tests:11:success)"
  fx job_10 "$1"; fx job_11 "$(step_halted)"
}
fx_reset
event ready_for_review false feat/base
draft_pipeline "$(draft_halted)"
check "ready stacked PR, light jobs halted on the draft: new pipeline, status success (not needed)" 0 'started CircleCI pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}"
statuses success
logged "$RUN_URL" "did not start a pipeline for the halted light jobs"
logged 'GET https://circleci.com/api/v1.1/project/circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4/10 ' \
  "did not read build's steps"
not_logged 'GET https://circleci.com/api/v1.1/project/circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4/11 ' \
  "read a heavy job for the light question"
check "ready stacked PR, light jobs halted, no CIRCLECI_API_TOKEN: warns, starts nothing" 0 'CIRCLECI_API_TOKEN is not set' \
  FAKE_PULLS="[$(pr 30 false feat/base)]"
not_logged "$RUN_URL" "started a pipeline without a token"
fx_reset
draft_pipeline "$(draft_ran)"
check "ready stacked PR, light jobs ran: no new pipeline" 0 'build ran' \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}"
not_logged "$RUN_URL" "started a pipeline although the light jobs ran"
# The PR turns ready while the draft pipeline's `build` is still at its Draft gate:
# the run waits for it (the heavy path's bounded poll) and decides on its end.
draft_gate_running() { printf '{"lifecycle":"running","steps":[{"name":"Checkout code"},%s]}' "$DRAFT_GATE"; }
draft_running_then() { # <final build step json>: the first reads see build at the gate, running
  fx pipelines "$(pipes p1:8:$SHA)"
  fx wf_p1.1 "$(wf wf1 running)"; fx wf_p1 "$(wf wf1 success)"
  fx jobs_wf1.1 "$(jobs build:10:running rust-tests:11:running)"; fx jobs_wf1 "$(jobs build:10:success rust-tests:11:success)"
  fx job_10.1 "$(draft_gate_running)"; fx job_10 "$1"; fx job_11 "$(step_halted)"
}
posts() { grep -cE "$RUN_URL" "$TMP/curl.log"; }
fx_reset
event ready_for_review false feat/base
draft_running_then "$(draft_halted)"
check "ready stacked PR, build at the Draft gate then halted: waits, one new pipeline" 0 'started CircleCI pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}"
statuses success
[ "$(posts)" = 1 ] || { echo "  FAIL: want exactly one pipeline POST, got $(posts)"; FAILED=1; }
fx_reset
draft_pipeline "$(draft_halted)"
: > "$TMP/fx/job_10.1.fail"
check "ready stacked PR, first build-details read fails then halted: one new pipeline" 0 'started CircleCI pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}"
[ "$(posts)" = 1 ] || { echo "  FAIL: want exactly one pipeline POST, got $(posts)"; FAILED=1; }
fx_reset
draft_running_then "$(draft_ran)"
check "ready stacked PR, build at the Draft gate then ran: no new pipeline" 0 'build ran' \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}"
not_logged "$RUN_URL" "started a pipeline although build ran past the gate"
fx_reset
event ready_for_review false feat/base
draft_pipeline "$(draft_halted)"
check "ready stacked PR, the branch moved: starts nothing" 0 "head of PR #30 is now $OTHER" \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}" FAKE_PR_HEAD="$OTHER"
not_logged "$RUN_URL" "started a pipeline for a newer commit than the event's"
fx_reset
event synchronize true feat/base
draft_pipeline "$(draft_halted)"
check "draft PR with halted jobs: starts nothing" 0 'pending: Not run: PR #30 is a draft' \
  FAKE_PULLS="[$(pr 30 true feat/base)]" "${CCI[@]}"
not_logged "$RUN_URL" "started a pipeline for a draft"
not_logged circleci.com "a draft called CircleCI"
fx_reset
event ready_for_review false dev
draft_pipeline "$(draft_halted)"
new_pipeline "$(jobs build:20:success rust-tests:21:running)" running
check "ready to dev, whole draft pipeline halted: new pipeline that runs every job" 0 'success: Heavy suites running in CircleCI pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "did not start a pipeline for the draft's halted jobs"

# The gate runs: success only once a pipeline of this commit runs the heavy jobs.
event synchronize false dev
push_ran
check "push to a ready PR to dev, heavy jobs running: success, no new pipeline" 0 "success: Heavy suites running in CircleCI pipeline 8" \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending success
not_logged "$RUN_URL" "started a pipeline while one ran the suites"
logged 'GET https://circleci.com/api/v2/project/circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4/pipeline\?branch=feat%2Fx ' \
  "did not list the branch's pipelines"
logged 'GET https://circleci.com/api/v2/pipeline/p1/workflow ' "did not pick the pipeline of the head commit"
not_logged 'pipeline/p-old/' "read the pipeline of another commit"
logged 'GET https://circleci.com/api/v1.1/project/circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4/11 ' \
  "did not read the heavy job's steps"
check "push without CIRCLECI_API_TOKEN, heavy jobs running: success (reads need no token)" 0 '^success:' \
  FAKE_PULLS="[$(pr 30 false dev)]"
check "[full-ci] in the head commit on a draft: success" 0 '^success:' \
  FAKE_PULLS="[$(pr 30 true dev)]" HEAVY_GATE_COMMIT_MSG=$'fix: y\n\n[full-ci]'
statuses pending success

fx_reset
push_building
fx jobs_wf1.3 "$(jobs build:10:success rust-tests:11:running)"; fx job_11 "$(step_ran)"
check "push, build still running: pending, then success" 0 '^success: .*pipeline 8' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending pending success
not_logged "$RUN_URL" "started a pipeline while the push's build ran"
logged '^sleep 60' "did not wait between polls"

fx_reset
fx pipelines '{"items":[]}'
fx pipelines.2 "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 running)"
fx jobs_wf1 "$(jobs build:10:success rust-tests:11:running)"; fx job_10 "$(step_light)"; fx job_11 "$(step_ran)"
check "push, CircleCI has no pipeline yet: waits, no new pipeline" 0 '^success: .*pipeline 8' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
not_logged "$RUN_URL" "started a second pipeline before the push's one appeared"

fx_reset
fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 failed)"
fx jobs_wf1 "$(jobs build:10:failed rust-tests:null:blocked)"; fx job_10 "$(step_light)"
check "push, build failed: pending, no new pipeline" 0 'pending: CircleCI pipeline 8 stopped before the heavy suites' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending pending
recovery "Push a fix.*$RERUN"
not_logged "$RUN_URL" "rebuilt a commit whose build failed"

fx_reset
push_halted
new_pipeline "$NEW_RAN" running
check "push, the push's pipeline halted them: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending pending success

# A state change with no push: the push's pipeline halted the heavy jobs.
fx_reset
event ready_for_review false dev
push_halted
new_pipeline "$NEW_RAN" running
check "ready for review, to dev: new pipeline, pending until its heavy jobs run" 0 'success: Heavy suites running in CircleCI pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "no pipeline/run request"
line="$(grep -E "$RUN_URL" "$TMP/curl.log" | head -1)"
[ "$(jq -c . <<<"${line#* * }")" = '{"definition_id":"def-1","config":{"branch":"feat/x"},"checkout":{"branch":"feat/x"}}' ] \
  || { echo "  FAIL: pipeline/run body: ${line#* * }"; FAILED=1; }
statuses pending pending success
d="$(grep -E "^POST .*/statuses/" "$TMP/curl.log" | sed -n 2p)"
[ "$(jq -r .description <<<"${d#* * }")" = "Heavy suites started in CircleCI pipeline 4242; waiting for them. If this stays, re-run the Heavy suites workflow (Details)." ] \
  || { echo "  FAIL: first status after the trigger: ${d#* * }"; FAILED=1; }
grep -qE "^GET .*/pulls/30 " "$TMP/curl.log" || { echo "  FAIL: did not check the PR's head before the trigger"; FAILED=1; }

fx_reset
push_halted
new_pipeline "$(jobs build:20:running rust-tests:null:blocked)" running
fx jobs_wf2.3 "$NEW_RAN"
check "ready, the new pipeline still builds: pending, then success" 0 '^success: .*4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending pending success
[ "$(grep -cE "$RUN_URL" "$TMP/curl.log")" = 1 ] || { echo "  FAIL: more than one pipeline/run"; FAILED=1; }

fx_reset
push_halted
new_pipeline "$(jobs build:20:success rust-tests:21:success)" success "$(step_halted)"
check "ready, the new pipeline halts them too: pending" 0 'pending: CircleCI pipeline 4242 halted the heavy suites' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending pending pending
recovery "$RERUN"
[ "$(grep -cE "$RUN_URL" "$TMP/curl.log")" = 1 ] || { echo "  FAIL: more than one pipeline/run"; FAILED=1; }

fx_reset
push_halted
fx pipe_p-new '{"id":"p-new","number":4242,"state":"errored"}'
check "ready, the new pipeline errors (config): pending" 0 'pending: CircleCI pipeline 4242 did not start' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending pending pending
recovery "push.*$RERUN"

fx_reset
push_halted
new_pipeline "$(jobs build:20:running rust-tests:null:blocked)" running "$(step_light running)"
check "ready, the heavy jobs never start: pending after the wait" 0 'pending: CircleCI pipeline 4242 did not reach the heavy suites in 10 min' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending pending pending
recovery "$RERUN"
[ "$(grep -c '^sleep' "$TMP/curl.log")" -le 10 ] || { echo "  FAIL: more polls than the wait allows"; FAILED=1; }

fx_reset
push_halted
check "ready, the branch moved past the commit: no pipeline, only the first pending" 0 "head of PR #30 is now $OTHER" \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}" FAKE_PR_HEAD="$OTHER"
not_logged "$RUN_URL" "started a pipeline for a newer commit than the event's"
statuses pending

fx_reset
push_halted
fx pipelines.after "$(pipes p-new:4242:$OTHER p1:8:$SHA)"
fx pipe_p-new "{\"id\":\"p-new\",\"number\":4242,\"state\":\"created\",\"trigger_parameters\":{\"git\":{\"checkout_sha\":\"$OTHER\"}}}"
check "ready, the new pipeline checked out a newer commit: no success" 0 "pipeline 4242 checked out $OTHER" \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending pending
not_logged '/statuses/.*"success"' "claimed success for a commit the pipeline did not build"

fx_reset
push_ran
check "ready, a pipeline of this commit already runs them (a re-run): success, no new pipeline" 0 '^success: .*pipeline 8' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
not_logged "$RUN_URL" "started a second pipeline"

# Lal's review r2, 1: the newest pipeline of the commit is the one its
# ci/circleci checks show. An older one that ran (and failed) must not vouch
# for a newer one that halted.
fx_reset
fx pipelines "$(pipes p9:9:$SHA p8:8:$SHA)"
fx wf_p9 "$(wf wf9 success)"; fx jobs_wf9 "$(jobs build:90:success rust-tests:91:success)"
fx job_90 "$(step_light)"; fx job_91 "$(step_halted)"
fx wf_p8 "$(wf wf8 failed)"; fx jobs_wf8 "$(jobs build:80:success rust-tests:81:failed)"
fx job_80 "$(step_light)"; fx job_81 "$(step_ran finished)"
new_pipeline "$NEW_RAN" running
fx pipelines.after "$(pipes p-new:4242:$SHA p9:9:$SHA p8:8:$SHA)"
check "ready, an older pipeline ran and failed, the newest halted: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "took the older pipeline's run for the newer halted one"
not_logged '/statuses/.*pipeline 8' "named the older pipeline"
# The same with a re-run of the workflow in CircleCI: the newest
# build-and-test workflow of the pipeline counts.
fx_reset
fx pipelines "$(pipes p8:8:$SHA)"
fx wf_p8 '{"items":[{"id":"wf-b","name":"build-and-test","status":"success","created_at":"2026-11-21T10:00:00Z"},{"id":"wf-a","name":"build-and-test","status":"failed","created_at":"2026-11-21T09:00:00Z"}]}'
fx jobs_wf-a "$(jobs build:80:success rust-tests:81:failed)"; fx job_81 "$(step_ran finished)"
fx jobs_wf-b "$(jobs rust-tests:91:success)"; fx job_91 "$(step_halted)"
fx job_80 "$(step_light)"
new_pipeline "$NEW_RAN" running
fx pipelines.after "$(pipes p-new:4242:$SHA p8:8:$SHA)"
check "ready, the first workflow ran, its re-run halted: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "took the first workflow's run for its halted re-run"

# Lal's review r2, 2: a job whose details cannot be read may have halted, so
# the workflow is not "ran" while one is unread.
fx_reset
push_ran
rm "$TMP/fx/job_11"
check "a heavy job's details never read, another ran: pending, no success" 0 'pending: CircleCI pipeline 8 did not reach the heavy suites in 10 min' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
not_logged '/statuses/.*"success"' "success while a heavy job was unread"
fx_reset
push_ran
fx jobs_wf1 "$(jobs build:10:success rust-tests:11:success integration-tests-js:12:running)"
fx job_11.1 '<html>502</html>'; fx job_11.2 '{}'; fx job_11 "$(step_halted)"
new_pipeline "$NEW_RAN" running
check "a heavy job unreadable, then read as halted: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "no new pipeline after the unread job turned out halted"

# v1.1 gives this project's jobs no usable steps at times (seen: "Build not
# found", and answers whose steps list is empty). An empty steps list is
# unread, never a light job, and a finished job's v2 duration stands in:
# seconds is a gate halt, minutes a run. Pipeline 13757 ran green end to end
# with every steps list empty: the run polled, then posted "stopped before the
# heavy suites". The durations say ran: success.
fx_reset
event synchronize false dev
fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
fx jobs_wf1 "$(jobs build:10:success:394 fmt:14:success:16 clippy:13:success:444 \
  integration-tests-js:12:success:221 rust-client-tests:15:success:51 rust-tests:11:success:454)"
for n in 10 11 12 13 14 15; do fx job_$n '{"lifecycle":"finished","steps":[]}'; done
check "green run, every steps list empty: the durations say ran" 0 'success: Heavy suites running in CircleCI pipeline 8' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending success
not_logged "$RUN_URL" "started a pipeline over a fully run workflow"
# rust-client-tests (51 s) guesses halted on duration alone; the longer jobs
# prove the gate passed, and a guess never outranks a proven ran.
fx_reset
event synchronize false dev
fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
fx jobs_wf1 "$(jobs build:10:success:394 fmt:14:success:16 rust-tests:11:success:454)"
check "green run, v1.1 fails outright: the durations say ran" 0 '^success: .*pipeline 8' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending success
# The reverse: the light jobs ran while every heavy job ended seconds in — a
# gate halt reads the same without steps, and a new pipeline starts.
fx_reset
event ready_for_review false dev
fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
fx jobs_wf1 "$(jobs build:10:success:498 fmt:14:success:12 rust-tests:11:success:9 integration-tests-js:12:success:8)"
new_pipeline "$NEW_RAN" running
check "heavy jobs ended in seconds, steps unread: halted, new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "no pipeline for heavy jobs that ended seconds in"
statuses pending pending success
# CodeRabbit on #2114: a slow checkout before the gate can take two minutes.
# A heavy job that halted after 200 s with its steps unread is still a halt.
fx_reset
event ready_for_review false dev
fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
fx jobs_wf1 "$(jobs build:10:success:498 rust-tests:11:success:200 integration-tests-js:12:success:190)"
new_pipeline "$NEW_RAN" running
check "heavy jobs halted after a slow checkout, steps unread: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "no pipeline for heavy jobs that halted after a slow checkout"
# An empty steps list is not a cached verdict either: a job still running reads
# unread, and its real steps decide once they can be read.
fx_reset
event synchronize false dev
fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 running)"
fx jobs_wf1.1 "$(jobs build:10:running rust-tests:11:running)"
fx jobs_wf1 "$(jobs build:10:success:394 rust-tests:11:success:454)"
fx job_10.1 "$(step_light running)"; fx job_10 "$(step_light)"
fx job_11.1 '{"lifecycle":"running","steps":[]}'; fx job_11 "$(step_ran finished)"
check "empty steps while running, real steps once finished: success" 0 '^success: .*pipeline 8' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
# A green workflow with no started heavy job is not "stopped" — stopped is a
# failed, errored or canceled workflow. This one waits out the poll.
fx_reset
event synchronize false dev
fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
fx jobs_wf1 "$(jobs build:10:success rust-tests:null:blocked)"; fx job_10 "$(step_light)"
check "success, the heavy jobs never started: waits, never stopped" 0 'did not reach the heavy suites in 10 min' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
statuses pending pending pending
# The light question reads the same duration: build ended seconds in with its
# steps unread halted at the Draft gate — a new pipeline starts; ran for
# minutes, it ran and nothing starts.
fx_reset
event ready_for_review false feat/base
fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
fx jobs_wf1 "$(jobs build:10:success:9 rust-tests:11:success:8)"
check "ready stacked, build's steps unread, ended in seconds: new pipeline" 0 'started CircleCI pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}"
logged "$RUN_URL" "unread build that ended in seconds started no pipeline"
fx_reset
event ready_for_review false feat/base
fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
fx jobs_wf1 "$(jobs build:10:success:400 rust-tests:11:success:8)"
check "ready stacked, build's steps unread, ran minutes: no pipeline" 0 'build ran' \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}"
not_logged "$RUN_URL" "unread build that ran minutes started a pipeline"

# Lal's review r2, 3: a cancel or the job's timeout can end the run after any
# status. The first status comes before the CircleCI reads, and the one left
# behind names the re-run.
fx_reset
push_building
check "cancelled during the first wait: exit 143, the pending names the re-run" 143 '^pending: Waiting' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}" FAKE_SLEEP_TERM=1
recovery "$RERUN"
first="$(grep -nE '/statuses/' "$TMP/curl.log" | head -1 | cut -d: -f1)"
cci1="$(grep -nE 'circleci.com' "$TMP/curl.log" | head -1 | cut -d: -f1)"
[ -n "$first" ] && [ "$first" -lt "${cci1:-0}" ] || { echo "  FAIL: no status before the first CircleCI read"; FAILED=1; }
# Slow API answers count against the wait: the loop is bounded by the clock,
# not by the number of sleeps, so the final status is posted in time.
fx_reset
push_halted
new_pipeline "$(jobs build:20:running rust-tests:null:blocked)" running "$(step_light running)"
check "slow CircleCI (30 s per request): ends by the wait, with the final pending" 0 'pending: CircleCI pipeline 4242 did not reach the heavy suites in 10 min' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}" FAKE_CURL_SECS=30
recovery "$RERUN"
spent=$(( $(cat "$TMP/clock") - 1000000 ))
# 600 s of wait, the last poll's 60 s, one request past that and the final status.
[ "$spent" -le 720 ] || { echo "  FAIL: took $spent s of a 600 s wait"; FAILED=1; }
# The default wait and poll leave 5 min of the job's timeout-minutes for
# checkout, the gate, the last request and the final status.
wait_default="$(grep -oE 'HEAVY_SUITES_WAIT_SECS:-[0-9]+' "$SCRIPT" | grep -oE '[0-9]+$')"
poll_default="$(grep -oE 'HEAVY_SUITES_POLL_SECS:-[0-9]+' "$SCRIPT" | grep -oE '[0-9]+$')"
timeout_min="$(grep -oE 'timeout-minutes: [0-9]+' "$DIR/../workflows/heavy-suites.yml" | grep -oE '[0-9]+$')"
[ $(( timeout_min * 60 - wait_default - poll_default )) -ge 300 ] \
  || { echo "  FAIL: timeout-minutes $timeout_min leaves under 5 min past the ${wait_default} s wait"; FAILED=1; }
# A poll at the deadline starts nothing: that would run past it.
fx_reset
fx pipelines '{"items":[]}'
check "no pipeline until the wait is over: no new pipeline at the deadline" 0 'pending: No CircleCI pipeline of this commit reached the heavy suites in 10 min' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}" HEAVY_SUITES_GRACE_SECS=600
not_logged "$RUN_URL" "started a pipeline after the wait"
recovery "$RERUN"

fx_reset
event ready_for_review false feat/base
check "ready for review, stacked: success, no pipeline" 0 'success: Not needed: PR #30 targets feat/base' \
  FAKE_PULLS="[$(pr 30 false feat/base)]" "${CCI[@]}"
not_logged "$RUN_URL" "a stacked PR with no halted light jobs started a pipeline"
event edited false dev '| .changes = {base: {ref: {from: "feat/base"}}}'
push_halted; new_pipeline "$NEW_RAN" running
check "base changed to dev: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "retarget to dev started no pipeline"
echo "- mixed stack: the draft's event gets pending, not the ready PR's success"
event synchronize true dev
check "draft into dev, ready PR of the same branch into a stack base: pending" 0 'pending: Not run: PR #30 is a draft, PR #31 targets feat/base, not dev' \
  FAKE_PULLS="[$(pr 30 true dev),$(pr 31 false feat/base)]" "${CCI[@]}"
not_logged '"state":"success"' "the draft's event posted success from another PR's skip reason"
event edited false feat/other '| .changes = {base: {ref: {from: "feat/base"}}}'
check "base changed to another stack branch: success" 0 '^success:' \
  FAKE_PULLS="[$(pr 30 false feat/other)]" "${CCI[@]}"
not_logged "$RUN_URL" "a stack retarget with no halted light jobs started a pipeline"
# A retarget keeps the head commit, so the stacked success above stays on it
# until the run posts. The workflow's first step (before checkout, needing
# nothing from it) posts pending at once; a run that fails to start posts error.
WF="$DIR/../workflows/heavy-suites.yml"
wf_block() { sed -n "/# begin: $1\$/,/# end: $1\$/p" "$WF" | sed 's/^          //'; }
wf_step() { # <name> <state>: run the block against the fake curl, check the one status
  : > "$TMP/curl.log"
  # env -u BASH_ENV: CircleCI sets BASH_ENV to a file that resets PATH, which would
  # put the real curl in front of the fake one (401 from api.github.com).
  ( cd "$TMP" && env -u BASH_ENV PATH="$TMP/bin:$PATH" FAKE_LOG="$TMP/curl.log" FAKE_CLOCK="$TMP/clock" FAKE_DIR="$TMP/fx" \
      GITHUB_TOKEN=t SHA="$SHA" RUN_URL=https://github.com/coasys/ad4m/actions/runs/77 \
      API=https://api.github.com/repos/coasys/ad4m/statuses bash -e -c "$(wf_block "$1")" ) >/dev/null \
    || { echo "  FAIL: workflow step $1 failed"; FAILED=1; }
  logged "^POST https://api.github.com/repos/coasys/ad4m/statuses/$SHA " "$1 posted no status on the head commit"
  statuses "$2"
}
echo "- retarget: pending at once, before checkout"
[ -n "$(wf_block invalidate)" ] || { echo "  FAIL: no invalidate block in the workflow"; FAILED=1; }
wf_step invalidate pending
first_steps="$(sed -n '/^    steps:/,$p' "$WF" | grep -E '^      - (name|uses):' | head -2)"
grep -q 'Invalidate the status on a retarget' <<<"$(head -1 <<<"$first_steps")" \
  || { echo "  FAIL: the invalidate step is not the first step"; FAILED=1; }
grep -A1 'name: Invalidate the status on a retarget' "$WF" | grep -q "if: github.event.action == 'edited'" \
  || { echo "  FAIL: the invalidate step does not run on edited"; FAILED=1; }
# The job's own if lets only base changes through as edited, so a title edit
# never reaches the invalidate step.
grep -q "github.event.action != 'edited' || github.event.changes.base" "$WF" \
  || { echo "  FAIL: the job no longer filters edited to base changes"; FAILED=1; }
echo "- retarget: the replacement evaluation is queued in the same run"
grep -q 'run: bash .github/scripts/heavy-suites-pr.sh' "$WF" \
  || { echo "  FAIL: the evaluation step is gone"; FAILED=1; }
grep -E "^\s+(id: evaluate|- name: Status and CircleCI pipeline)" "$WF" | grep -q 'id: evaluate' \
  || { echo "  FAIL: the evaluation step has no id evaluate"; FAILED=1; }
echo "- failed start: error, not the old success"
wf_step start-failed error
grep -A1 'name: Status on a failed start' "$WF" | grep -q "if: failure() && steps.evaluate.outcome == 'skipped'" \
  || { echo "  FAIL: the failed-start step does not run when the run fails before the script"; FAILED=1; }
echo "- fork PR: neither direct status step runs"
fork_guard="github.event.pull_request.head.repo.full_name == github.repository"
for step in 'Invalidate the status on a retarget' 'Status on a failed start'; do
  grep -A3 "name: $step" "$WF" | grep -E '^\s+if:' | grep -qF "$fork_guard" \
    || { echo "  FAIL: step '$step' has no same-repository guard: a fork PR would try a status write"; FAILED=1; }
done
# Evaluate both if: expressions for a fork retarget whose start failed.
fork_ctx='{"event":{"action":"edited","pull_request":{"head":{"repo":{"full_name":"someone/ad4m"}}}},"repository":"coasys/ad4m"}'
for step in 'Invalidate the status on a retarget' 'Status on a failed start'; do
  expr="$(grep -A3 "name: $step" "$WF" | grep -E '^\s+if:' | sed 's/^ *if: //')"
  jexpr="$(sed -e "s/failure()/true/; s/steps.evaluate.outcome == 'skipped'/true/" \
    -e "s/github\.event\.pull_request\.head\.repo\.full_name/.event.pull_request.head.repo.full_name/" \
    -e "s/github\.event\.action/.event.action/; s/github\.repository/.repository/" \
    -e "s/'/\"/g; s/&&/and/g" <<<"$expr")"
  [ "$(jq -r "$jexpr" <<<"$fork_ctx")" = false ] \
    || { echo "  FAIL: step '$step' runs for a fork PR ($expr)"; FAILED=1; }
  [ "$(jq -r "$jexpr" <<<"${fork_ctx/someone/coasys}")" = true ] \
    || { echo "  FAIL: step '$step' no longer runs for a same-repository PR ($expr)"; FAILED=1; }
done
event edited false dev '| .changes = {title: {from: "old"}}'
check "title edit: nothing" 0 'not a base change' FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
[ -s "$TMP/curl.log" ] && { echo "  FAIL: a title edit made requests"; FAILED=1; }
event reopened false dev
check "reopened, to dev: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "reopen started no pipeline"
event labeled true feat/base '| .label = {name: "full-ci"}'
check "full-ci label on a stacked draft: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 true feat/base full-ci)]" "${CCI[@]}"
event labeled false dev '| .label = {name: "bug"}'
check "another label: nothing" 0 'not the full-ci label' "${CCI[@]}"
[ -s "$TMP/curl.log" ] && { echo "  FAIL: another label made requests"; FAILED=1; }
event unlabeled true feat/base '| .label = {name: "full-ci"}'
check "full-ci label removed from a stacked draft: pending, no pipeline" 0 '^pending:' \
  FAKE_PULLS="[$(pr 30 true feat/base)]" "${CCI[@]}"
not_logged circleci.com "an unlabel called CircleCI"
event converted_to_draft true dev
check "converted to draft: pending" 0 'pending: Not run: PR #30 is a draft' \
  FAKE_PULLS="[$(pr 30 true dev)]" "${CCI[@]}"

# A docs-only PR: sfu-e2e passed Stack gate and halted at its Path gate. Without
# the full-ci label that is a normal skip; with it, the job did not run the suite.
path_skipped() {
  fx pipelines "$(pipes p1:8:$SHA)"; fx wf_p1 "$(wf wf1 success)"
  fx jobs_wf1 "$(jobs build:10:success sfu-e2e:11:success)"
  fx job_10 "$(step_light)"; fx job_11 "$(step_pathskip)"
}
fx_reset
event synchronize false dev
path_skipped
check "path-skipped sfu-e2e, no label: success, no pipeline" 0 'success: ' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
not_logged "$RUN_URL" "a path skip without the label started a pipeline"
event labeled false dev '| .label = {name: "full-ci"}'
path_skipped; new_pipeline "$(jobs build:20:success sfu-e2e:21:running)" running
check "full-ci label added after a path skip: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev full-ci)]" "${CCI[@]}"
logged "$RUN_URL" "the label after a path skip started no pipeline"
# Only the gate's "force:" answer is the override, not a "full-ci" in its text:
# here the failed lookup's URL holds the branch name.
fx_reset
event synchronize false dev '| .pull_request.head.ref = "docs/full-ci-notes"'
path_skipped
check "\"full-ci\" in the branch name, lookup fails, path skip: success, no pipeline" 0 '^success: ' \
  FAKE_PULLS_FAIL=1 "${CCI[@]}"
not_logged "$RUN_URL" "a branch name with full-ci counted as the override"

# Without the CircleCI secret: no trigger, a log line, never green without a run.
fx_reset
event ready_for_review false dev
push_halted
check "no CIRCLECI_API_TOKEN: pending, log line, exit 0" 0 'pending: .*no CIRCLECI_API_TOKEN' \
  FAKE_PULLS="[$(pr 30 false dev)]"
not_logged "$RUN_URL" "started a pipeline without a token"
statuses pending pending
recovery "Push a commit, or set the secret and re-run"
check "no CIRCLECI_API_TOKEN: the log names the secret" 0 'CIRCLECI_API_TOKEN is not set' \
  FAKE_PULLS="[$(pr 30 false dev)]"

# Opened: the push's pipeline may have passed its gate before the PR existed.
# (r1 set success here without a token; Lal's review: nothing backs that.)
event opened false dev
check "opened, no CIRCLECI_API_TOKEN, the push's pipeline halted them: pending" 0 '^pending: .*no CIRCLECI_API_TOKEN' \
  FAKE_PULLS="[$(pr 30 false dev)]"
statuses pending pending
not_logged "$RUN_URL" "started a pipeline without a token"
fx_reset
push_ran
check "opened, no CIRCLECI_API_TOKEN, the push's gate saw the PR: success" 0 '^success:' \
  FAKE_PULLS="[$(pr 30 false dev)]"
fx_reset
push_building
fx jobs_wf1.2 "$(jobs build:10:success rust-tests:11:running)"; fx job_11 "$(step_ran)"
check "opened while the push's build still runs: no new pipeline, success" 0 "success: .*pipeline 8" \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
not_logged "$RUN_URL" "started a second pipeline while the gate had not run"
fx_reset
push_halted; new_pipeline "$NEW_RAN" running
check "opened after the push's pipeline halted them: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
logged "$RUN_URL" "no new pipeline after the gate had halted"
fx_reset
fx pipelines '{"items":[]}'; new_pipeline "$NEW_RAN" running
check "opened, no pipeline for the head commit after the grace time: new pipeline" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
[ "$(grep -c '^sleep' "$TMP/curl.log")" -ge 2 ] || { echo "  FAIL: did not wait for CircleCI's own pipeline first"; FAILED=1; }
event opened true dev
check "opened as a draft: pending, no CircleCI call" 0 'pending: Not run: PR #30 is a draft' \
  FAKE_PULLS="[$(pr 30 true dev)]" "${CCI[@]}"
not_logged circleci.com "a draft called CircleCI"

# Fails visible: an API failure means pending with a recovery, never green.
fx_reset
event ready_for_review false dev
push_halted
check "CircleCI trigger fails: pending, exit 0" 0 'pending: Could not start a CircleCI pipeline \(CircleCI trigger failed\)' \
  FAKE_PULLS="[$(pr 30 false dev)]" FAKE_CCI_RUN_FAIL=1 "${CCI[@]}"
statuses pending pending
recovery "$RERUN"
check "CircleCI answers without an id: pending" 0 '^pending: Could not start' \
  FAKE_PULLS="[$(pr 30 false dev)]" FAKE_CCI_RUN='{"message":"Permission denied"}' "${CCI[@]}"
check "CircleCI reads fail: pending after the wait, no pipeline" 0 'pending: No CircleCI pipeline of this commit reached the heavy suites in 10 min' \
  FAKE_PULLS="[$(pr 30 false dev)]" FAKE_CCI_FAIL=1 "${CCI[@]}"
not_logged "$RUN_URL" "started a pipeline blind"
recovery "$RERUN"
# (r1 started a pipeline anyway here. Now an unknown PR state starts nothing;
# the pending names the re-run, which asks again and starts it.)
check "PR lookup fails on ready, nothing ran: pending, no pipeline" 0 'pending: PR state unknown \(GitHub API request failed\)\. Re-run the Heavy suites workflow' \
  FAKE_PULLS_FAIL=1 "${CCI[@]}"
not_logged "$RUN_URL" "started a pipeline on an unknown PR state"
statuses pending pending
fx_reset
push_ran
check "PR lookup fails, a pipeline of this commit runs them: success" 0 '^success: .*pipeline 8' \
  FAKE_PULLS_FAIL=1 "${CCI[@]}"
event synchronize false dev
check "status request fails: exit 1" 1 'could not set' \
  FAKE_PULLS="[$(pr 30 false dev)]" FAKE_STATUS_FAIL=1

# The pipeline definition, when the variable is not set.
fx_reset
event ready_for_review false dev
push_halted; new_pipeline "$NEW_RAN" running
check "definition looked up when exactly one" 0 'success: .*pipeline 4242' \
  FAKE_PULLS="[$(pr 30 false dev)]" CIRCLECI_API_TOKEN=cci_test \
  FAKE_CCI_PROJECT='{"id":"proj-uuid","slug":"circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4"}' \
  FAKE_CCI_DEFS='{"items":[{"id":"def-only","name":"build-and-test"}]}'
logged 'GET https://circleci.com/api/v2/projects/proj-uuid/pipeline-definitions ' "no definitions lookup"
logged "${RUN_URL}.*\"definition_id\":\"def-only\"" "the looked-up definition was not used"
check "two definitions and no variable: pending, no pipeline" 0 'pending: .*CIRCLECI_PIPELINE_DEFINITION_ID' \
  FAKE_PULLS="[$(pr 30 false dev)]" CIRCLECI_API_TOKEN=cci_test \
  FAKE_CCI_PROJECT='{"id":"proj-uuid"}' FAKE_CCI_DEFS='{"items":[{"id":"a"},{"id":"b"}]}'
not_logged "$RUN_URL" "started a pipeline with a guessed definition"
recovery "$RERUN"

# Fork PRs: no secrets and a read-only token; do nothing.
event ready_for_review false dev '| .pull_request.head.repo.full_name = "someone/ad4m"'
check "fork PR: nothing, exit 0" 0 'fork' FAKE_PULLS="[$(pr 30 false dev)]" "${CCI[@]}"
[ -s "$TMP/curl.log" ] && { echo "  FAIL: a fork PR made requests"; FAILED=1; }

if [ "$FAILED" != 0 ]; then
  echo "FAILED"
  exit 1
fi
echo "all passed"
