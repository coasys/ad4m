#!/usr/bin/env bash
# Fail fast on a PR branch. The last step of each job of build-and-test (the
# CircleCI command fail_fast, `when: on_fail`): when the job fails, it cancels
# the other jobs of its workflow that are still queued or running. A job that
# waits on a cancelled job never starts. The failing job itself keeps running to
# its end, so its check stays "failed" and names the cause.
#
# Two jobs can fail at the same moment. A job that already has a failed step is
# running its own fail_fast step, so it is not cancelled: each failure keeps its
# "failed" check. The step states come from the v1.1 job API; a job whose steps
# cannot be read is kept too, since it may have failed.
#
# dev, staging, main, tags and the nightly do nothing: there every job runs to
# the end (dev red issues, the publish jobs, the nightly numbers).
#
#   CIRCLE_BRANCH, CIRCLE_WORKFLOW_ID, CIRCLE_BUILD_NUM  from CircleCI
#   CIRCLECI_API_TOKEN    CircleCI API token that can cancel jobs in the project
#                         (a project environment variable). Without it the step
#                         says so and cancels nothing.
#   FAIL_FAST_NIGHTLY     "true" in the nightly (the pipeline parameter run-nightly-llm)
#   FAIL_FAST_CIRCLE_API  default https://circleci.com/api/v2
#   FAIL_FAST_CIRCLE_API_V1  default https://circleci.com/api/v1.1
#
# Never fails: when it cannot cancel, the other jobs run to their end as before.
#
# Test: bash .circleci/scripts/fail-fast.test.sh
set -uo pipefail

api="${FAIL_FAST_CIRCLE_API:-https://circleci.com/api/v2}"
api_v1="${FAIL_FAST_CIRCLE_API_V1:-https://circleci.com/api/v1.1}"
branch="${CIRCLE_BRANCH:-}"
workflow="${CIRCLE_WORKFLOW_ID:-}"
self="${CIRCLE_BUILD_NUM:-}"

case "$branch" in
  "" | dev | staging | main) echo "${branch:-a tag}: the other jobs run to their end"; exit 0 ;;
esac
if [ "${FAIL_FAST_NIGHTLY:-false}" = true ]; then
  echo "nightly: the other jobs run to their end"
  exit 0
fi
if [ -z "${CIRCLECI_API_TOKEN:-}" ]; then
  echo "CIRCLECI_API_TOKEN is not set: the other jobs run to their end"
  exit 0
fi
if [ -z "$workflow" ]; then
  echo "CIRCLE_WORKFLOW_ID is not set: the other jobs run to their end"
  exit 0
fi

circle() {
  curl -fsSL --max-time 20 -H "Circle-Token: $CIRCLECI_API_TOKEN" "$@" 2>/dev/null
}

slug="$(circle "$api/workflow/$workflow" | jq -r '.project_slug // empty' 2>/dev/null)"
if [ -z "$slug" ]; then
  echo "cannot read workflow $workflow: the other jobs run to their end"
  exit 0
fi

# "<job number> <name>" of every other job that is queued or running.
jobs=""
page_token=""
while :; do
  page="$(circle "$api/workflow/$workflow/job${page_token:+?page-token=$page_token}")" || {
    echo "cannot list the jobs of workflow $workflow"
    break
  }
  jobs+="$(jq -r --arg self "$self" '
    .items[]
    | select(.status == "running" or .status == "queued" or .status == "not_running")
    | select(.job_number != null and (.job_number | tostring) != $self)
    | "\(.job_number) \(.name)"' <<<"$page" 2>/dev/null)"$'\n'
  page_token="$(jq -r '.next_page_token // empty' <<<"$page" 2>/dev/null)"
  [ -n "$page_token" ] || break
done

cancelled=0
while read -r number name; do
  [ -n "$number" ] || continue
  # Cancel only a job whose steps were read and none failed. A failed step means
  # the job runs its own fail_fast step; unreadable steps (an HTTP error, bad JSON,
  # no steps: the v1.1 API sometimes answers so) may hide one, so the job is kept.
  state="$(circle "$api_v1/project/$slug/$number" | jq -r '
    if (.steps | type) != "array" or (.steps | length) == 0 then "unread"
    elif any(.steps[].actions[]?; .failed == true or .status == "failed" or .status == "timedout") then "failed"
    else "passing" end' 2>/dev/null)"
  case "$state" in
    passing) ;;
    failed) echo "kept $name (job $number): it failed too"; continue ;;
    *) echo "kept $name (job $number): its steps could not be read"; continue ;;
  esac
  if circle -X POST "$api/project/$slug/job/$number/cancel" >/dev/null; then
    echo "cancelled $name (job $number)"
    cancelled=$((cancelled + 1))
  else
    echo "could not cancel $name (job $number)"
  fi
done <<<"$jobs"
echo "$cancelled other job(s) cancelled"
exit 0
