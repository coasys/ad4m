#!/usr/bin/env bash
# Tests for .circleci/scripts/fail-fast.sh. A fake `curl` on PATH answers the
# CircleCI API from fixture files and records every request, so they need no
# network.
# Run: bash .circleci/scripts/fail-fast.test.sh

set -uo pipefail

SCRIPT="$(cd "$(dirname "$0")" && pwd)/fail-fast.sh"
FAILED=0
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

API="https://circle.example/api/v2"
API_V1="https://circle.example/api/v1.1"
WF=wf-1
SLUG=circleci/org/proj

# Fake curl. Each line of $TMP/routes is "<METHOD> <URL suffix> <file>"; the first
# line whose method matches and whose suffix ends the URL prints the file. No
# match fails like `curl -f` on a 404. Every request goes to the log as
# "METHOD URL", and its headers as "  header: <h>".
mkdir -p "$TMP/bin"
cat > "$TMP/bin/curl" <<'EOF'
#!/usr/bin/env bash
method=GET url="" headers=()
while [ $# -gt 0 ]; do
  case "$1" in
    -X) method="$2"; shift ;;
    -H) headers+=("$2"); shift ;;
    http*) url="$1" ;;
  esac
  shift
done
echo "$method $url" >> "$FAKE_LOG"
for h in ${headers[@]+"${headers[@]}"}; do echo "  header: $h" >> "$FAKE_LOG"; done
while read -r m suffix file; do
  [ -z "$m" ] && continue
  if [ "$m" = "$method" ] && [[ "$url" == *"$suffix" ]]; then
    cat "$FAKE_DIR/$file"
    exit 0
  fi
done < "$FAKE_ROUTES"
exit 22
EOF
chmod +x "$TMP/bin/curl"
FIX="$TMP/fixtures"
mkdir -p "$FIX"

job() { printf '{"job_number":%s,"name":"%s","status":"%s"}' "$1" "$2" "$3"; }
echo "{\"project_slug\":\"$SLUG\"}" > "$FIX/workflow.json"
# This job (10) failed; others are running, queued, done, or blocked (no number yet).
echo "{\"items\":[$(job 10 rust-tests running),$(job 11 integration-tests-js running),$(job 12 fmt success),$(job 13 build success),$(job 14 integration-tests-model queued),{\"name\":\"blocked-job\",\"status\":\"blocked\"}],\"next_page_token\":\"p2\"}" > "$FIX/jobs-1.json"
echo "{\"items\":[$(job 15 integration-tests-identity not_running),$(job 16 clippy failed)],\"next_page_token\":null}" > "$FIX/jobs-2.json"
echo '{"message":"Accepted."}' > "$FIX/ok.json"
# v1.1 job details: a job whose test step failed (it now runs its own fail_fast step),
# and one whose steps all passed so far.
echo '{"steps":[{"name":"Checkout code","actions":[{"status":"success"}]},{"name":"tests","actions":[{"status":"failed","failed":true}]},{"name":"Fail fast","actions":[{"status":"running"}]}]}' > "$FIX/v1-failing.json"
echo '{"steps":[{"name":"Checkout code","actions":[{"status":"success"}]},{"name":"tests","actions":[{"status":"running"}]}]}' > "$FIX/v1-running.json"

routes() { printf '%s\n' "$@" > "$TMP/routes"; }

# check <name> <expected output pattern> [VAR=value ...]: runs the script as job 10 of
# workflow wf-1 on branch feat/x with a token, the variables given override.
check() {
  local name="$1" want_out="$2"
  shift 2
  : > "$TMP/curl.log"
  local out rc=0
  out="$(env -i PATH="$TMP/bin:$PATH" HOME="$TMP" FAKE_LOG="$TMP/curl.log" FAKE_DIR="$FIX" FAKE_ROUTES="$TMP/routes" \
    FAIL_FAST_CIRCLE_API="$API" FAIL_FAST_CIRCLE_API_V1="$API_V1" CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID="$WF" CIRCLE_BUILD_NUM=10 \
    CIRCLECI_API_TOKEN=cctok "$@" bash "$SCRIPT" 2>&1)" || rc=$?
  if [ "$rc" != 0 ] || ! grep -qE -- "$want_out" <<<"$out"; then
    echo "  FAIL: $name: exit $rc (want 0), output: $out"
    FAILED=1
  else
    echo "  ok: $name -> $(tail -1 <<<"$out")"
  fi
  OUT="$out"
}
logged() {
  grep -qE -- "$2" "$TMP/curl.log" || { echo "  FAIL: $1: no request matching $2 in: $(cat "$TMP/curl.log")"; FAILED=1; }
}
not_logged() {
  if grep -qE -- "$2" "$TMP/curl.log"; then echo "  FAIL: $1: unexpected request $2 in: $(cat "$TMP/curl.log")"; FAILED=1; fi
}
has() {
  grep -qE -- "$2" <<<"$OUT" || { echo "  FAIL: $1: output does not match $2: $OUT"; FAILED=1; }
}

echo "fail-fast.sh"

# --- where every job runs to its end: no request.
routes
for b in dev staging main; do
  check "$b does nothing" "^$b: the other jobs run to their end$" CIRCLE_BRANCH=$b
  not_logged "$b makes no request" '.'
done
check "a tag does nothing" '^a tag: ' CIRCLE_BRANCH=
not_logged "a tag makes no request" '.'
check "the nightly does nothing" '^nightly: ' FAIL_FAST_NIGHTLY=true
not_logged "the nightly makes no request" '.'
check "no token: says so, cancels nothing" 'CIRCLECI_API_TOKEN is not set' CIRCLECI_API_TOKEN=
not_logged "no token makes no request" '.'
check "no workflow id: says so" 'CIRCLE_WORKFLOW_ID is not set' CIRCLE_WORKFLOW_ID=

# --- a PR branch: cancels the other queued and running jobs, every page.
PASSING=("GET /project/$SLUG/11 v1-running.json" "GET /project/$SLUG/14 v1-running.json" "GET /project/$SLUG/15 v1-running.json")
routes "GET /workflow/$WF workflow.json" "GET /workflow/$WF/job jobs-1.json" \
  "GET /workflow/$WF/job?page-token=p2 jobs-2.json" "${PASSING[@]}" "POST /cancel ok.json"
check "a failure on a PR branch cancels the others" '^3 other job\(s\) cancelled$' FAIL_FAST_NIGHTLY=false
logged "reads the workflow with the token" "^GET $API/workflow/$WF$"
logged "sends the token" '^  header: Circle-Token: cctok$'
logged "reads the second page" "^GET $API/workflow/$WF/job\?page-token=p2$"
logged "cancels the running job" "^POST $API/project/$SLUG/job/11/cancel$"
logged "cancels the queued job" "^POST $API/project/$SLUG/job/14/cancel$"
logged "cancels the job not yet running (second page)" "^POST $API/project/$SLUG/job/15/cancel$"
not_logged "does not cancel itself" '/job/10/cancel'
not_logged "does not cancel finished jobs" '/job/1[236]/cancel'
not_logged "does not cancel a job without a number" '/job/null/cancel'
has "names what it cancelled" '^cancelled integration-tests-js \(job 11\)$'

# --- two jobs fail at the same moment: neither cancels the other.
# Job 10 runs fail_fast while job 11 has failed too, and the other way round.
routes "GET /workflow/$WF workflow.json" "GET /workflow/$WF/job jobs-1.json" \
  "GET /workflow/$WF/job?page-token=p2 jobs-2.json" "GET /project/$SLUG/11 v1-failing.json" \
  "GET /project/$SLUG/10 v1-failing.json" "GET /project/$SLUG/14 v1-running.json" \
  "GET /project/$SLUG/15 v1-running.json" "POST /cancel ok.json"
check "job 10: a failing job 11 is kept" '^2 other job\(s\) cancelled$'
has "names the kept job" '^kept integration-tests-js \(job 11\): it failed too$'
logged "reads job 11's steps" "^GET $API_V1/project/$SLUG/11$"
not_logged "does not cancel job 11" '/job/11/cancel'
logged "still cancels the job whose steps pass" "^POST $API/project/$SLUG/job/14/cancel$"
echo "{\"items\":[$(job 10 rust-tests running),$(job 11 integration-tests-js running),$(job 14 integration-tests-model running)],\"next_page_token\":null}" > "$FIX/jobs-both.json"
routes "GET /workflow/$WF workflow.json" "GET /workflow/$WF/job jobs-both.json" \
  "GET /project/$SLUG/10 v1-failing.json" "GET /project/$SLUG/14 v1-running.json" "POST /cancel ok.json"
check "job 11: a failing job 10 is kept" '^1 other job\(s\) cancelled$' CIRCLE_BUILD_NUM=11
not_logged "does not cancel job 10" '/job/10/cancel'
not_logged "does not cancel itself (job 11)" '/job/11/cancel'

# --- steps that cannot be read may hide a failure: the job is kept, in both orders.
echo '{"message":"Build not found"}' > "$FIX/v1-not-found.json"
echo '{"steps":[]}' > "$FIX/v1-no-steps.json"
echo 'not json' > "$FIX/v1-bad.json"
for answer in none v1-not-found.json v1-no-steps.json v1-bad.json; do
  for pair in "10 11" "11 10"; do
    set -- $pair
    other=()
    [ "$answer" = none ] || other=("GET /project/$SLUG/$2 $answer")
    routes "GET /workflow/$WF workflow.json" "GET /workflow/$WF/job jobs-both.json" \
      ${other[@]+"${other[@]}"} "GET /project/$SLUG/14 v1-running.json" "POST /cancel ok.json"
    check "job $1: job $2 with unread steps ($answer) is kept" '^1 other job\(s\) cancelled$' CIRCLE_BUILD_NUM=$1
    has "says why job $2 is kept ($answer)" "^kept .* \\(job $2\\): its steps could not be read$"
    not_logged "does not cancel job $2 ($answer)" "/job/$2/cancel"
  done
done

# --- API failures: never fail the step.
routes
check "an unreadable workflow cancels nothing" "^cannot read workflow $WF: "
not_logged "no cancel without the workflow" 'POST'
routes "GET /workflow/$WF workflow.json" "GET /workflow/$WF/job jobs-1.json" "GET /project/$SLUG/11 v1-running.json"
check "a cancel that fails is reported, the rest go on" '^0 other job\(s\) cancelled$'
has "reports the failed cancel" '^could not cancel integration-tests-js \(job 11\)$'
has "reports the failed page" "^cannot list the jobs of workflow $WF$"

if [ "$FAILED" = 0 ]; then echo "fail-fast.sh: all passed"; else echo "fail-fast.sh: FAILED"; exit 1; fi
