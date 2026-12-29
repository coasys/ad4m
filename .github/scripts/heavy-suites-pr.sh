#!/usr/bin/env bash
# The GitHub side of CircleCI's heavy_gate (.circleci/scripts/should-run-heavy.sh),
# run by .github/workflows/heavy-suites.yml on pull_request events.
#
# CircleCI runs no CI on a draft PR or a branch with no PR: every job halts
# green (draft_gate for the light jobs, heavy_gate for the heavy suites, which
# also halt on a ready stacked PR, base not dev). CircleCI starts a pipeline on a
# push, not when a PR is opened, gets ready, is retargeted to dev, is reopened
# or gets the full-ci label, so such a PR kept green checks for suites that
# never ran. This script:
#
# - asks the same should-run-heavy.sh the same question. Skip: the commit
#   status `ci/heavy-suites` goes pending at once (a draft), or success at once for
#   a ready PR stacked on another base (not merged into dev by itself; the PR into
#   dev runs the suites, and a retarget re-runs this). A PR that is ready but
#   stacked (the heavy suites are not due) still gets its light jobs: it polls
#   this commit's newest pipeline's `build` (the same bounded wait and retries)
#   until it ran past the Draft gate (nothing to start) or halted there (it
#   starts one pipeline for the branch and does not wait for it). Its status
#   stays the stacked success (the light-job poll posts none). On a retarget the
#   workflow posts pending before this runs, once a runner starts the job. Gap:
#   until then (queued, or never scheduled) the old base's success stays
#   visible on the head commit. The status is per commit, shared by every PR
#   of the branch; the success arm checks the event's own PR (ready, base not dev).
# - Run: it watches this commit's newest CircleCI pipeline (the project is
#   public, so reads need no token) and sets success only when its heavy jobs
#   are past heavy_gate, running or done. Their ci/circleci checks stay the
#   pass or fail. While CircleCI's own pipeline builds, it waits. When that
#   pipeline halted the heavy jobs or stopped, or there is none after a grace
#   time, it starts one for the branch, unless GitHub says the branch head moved
#   on (a pipeline that checks out another commit never counts for this one),
#   and waits for that, up to HEAVY_SUITES_WAIT_SECS of wall time.
#
# Never a green without a run, except the stacked case above: every other outcome is pending, and each pending
# description names what clears it (a push, the PR getting ready, or a re-run of
# this workflow, which looks again and starts what is missing). That includes
# the ones posted while it waits: a cancel or the job's timeout can end the run
# after any of them. A failed PR
# lookup starts nothing. Without CIRCLECI_API_TOKEN it starts nothing and says
# so. A fork PR gets nothing (no secrets, read-only token, and CircleCI does not
# build fork PRs on this project).
#
#   GITHUB_EVENT_PATH, GITHUB_REPOSITORY, GITHUB_TOKEN (statuses: write),
#   GITHUB_API_URL, GITHUB_SERVER_URL, GITHUB_RUN_ID   from GitHub Actions
#   CIRCLECI_API_TOKEN               optional; a CircleCI personal API token
#   CIRCLECI_PIPELINE_DEFINITION_ID  optional; looked up when the project has one
#   CIRCLECI_PROJECT_SLUG            default the coasys/ad4m GitHub App project
#   CIRCLECI_API                     default https://circleci.com/api/v2
#   HEAVY_GATE_COMMIT_MSG            default: `git log -1 --format=%B <head sha>`
#   HEAVY_SUITES_WAIT_SECS           default 1800: how long to wait for the heavy jobs
#   HEAVY_SUITES_POLL_SECS           default 60
#   HEAVY_SUITES_GRACE_SECS          default 180: wait for CircleCI's own pipeline
#                                    to appear before starting one
#
# Test: bash .github/scripts/heavy-suites-pr.test.sh
set -uo pipefail

now() { date +%s; }
start="$(now)"
DIR="$(cd "$(dirname "$0")" && pwd)"
GATE="$DIR/../../.circleci/scripts/should-run-heavy.sh"
CONTEXT=ci/heavy-suites

ev="${GITHUB_EVENT_PATH:?GITHUB_EVENT_PATH is unset}"
repo="${GITHUB_REPOSITORY:?GITHUB_REPOSITORY is unset}"
gh_api="${GITHUB_API_URL:-https://api.github.com}"
cci_api="${CIRCLECI_API:-https://circleci.com/api/v2}"
slug="${CIRCLECI_PROJECT_SLUG:-circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4}"

field() { jq -r "$1 // empty" "$ev"; }
action="$(field .action)"
sha="$(field .pull_request.head.sha)"
branch="$(field .pull_request.head.ref)"
number="$(field .pull_request.number)"
head_repo="$(field .pull_request.head.repo.full_name)"

if [ "$head_repo" != "$repo" ]; then
  echo "fork PR (${head_repo:-unknown} into $repo): no secrets and a read-only token here; no status, no pipeline"
  exit 0
fi
[ -n "$sha" ] && [ -n "$branch" ] || { echo "::error::no head sha or branch in the event"; exit 1; }

case "$action" in
  opened|reopened|ready_for_review|synchronize|converted_to_draft) ;;
  edited)
    if [ -z "$(field .changes.base)" ]; then echo "edited, but not a base change: nothing to do"; exit 0; fi
    ;;
  labeled|unlabeled)
    if [ "$(field .label.name)" != full-ci ]; then echo "$action, but not the full-ci label: nothing to do"; exit 0; fi
    ;;
  *) echo "pull_request $action: nothing to do"; exit 0 ;;
esac

# The gate's answer for this branch, as CircleCI would get it now.
msg="${HEAVY_GATE_COMMIT_MSG-$(git log -1 --format=%B "$sha" 2>/dev/null)}"
# One workflow id and cache dir make the gate's second question (light, below) reuse this lookup.
cache="$(mktemp -d)"
trap 'rm -rf "$cache"' EXIT
gate() { # [light]
  env -u HEAVY_GATE_FORCE -u CIRCLE_TAG CIRCLE_WORKFLOW_ID="heavy-suites-${GITHUB_RUN_ID:-0}" \
    HEAVY_GATE_CACHE_DIR="$cache/gate" CIRCLE_BRANCH="$branch" HEAVY_GATE_REPO="$repo" \
    HEAVY_GATE_API="$gh_api" HEAVY_GATE_COMMIT_MSG="$msg" bash "$GATE" "$@"
}
rc=0
line="$(gate)" || rc=$?
echo "gate: $line (exit $rc)"
case "$rc" in
  0) verdict=run ;;
  10) verdict=skip ;;
  *) verdict=unsure ;;
esac
override=false # "force:": the gate ran by override (the label or [full-ci])
case "$line" in "force: "*) override=true ;; esac
reason="${line#*: }"
reason="${reason%%$'\n'*}"
reason="${reason%% (http*}" # the request URL, too long for a status

# The poll loop ends at the deadline. The CircleCI reads of its last poll stop
# one poll interval past it, so a slow API cannot keep the run longer than
# that plus one request (bounded by --max-time and --retry) and the final status.
wait_s="${HEAVY_SUITES_WAIT_SECS:-1800}"
poll_s="${HEAVY_SUITES_POLL_SECS:-60}"
grace_s="${HEAVY_SUITES_GRACE_SECS:-180}"
deadline=$(( start + wait_s ))
past() { [ "$(now)" -ge $(( deadline + poll_s )) ]; }

auth=()
[ -n "${CIRCLECI_API_TOKEN:-}" ] && auth=(-H "Circle-Token: $CIRCLECI_API_TOKEN")
cci() { # GET <path under /api/v2>. The project is public: reads work without a token.
  curl -fsSL --max-time 20 --retry 2 ${auth[@]+"${auth[@]}"} "$cci_api$1" 2>/dev/null
}
cci_job() { # GET a job's v1.1 details; v2 has no steps.
  curl -fsSL --max-time 20 --retry 2 ${auth[@]+"${auth[@]}"} "${cci_api%/v2}/v1.1/project/$slug/$1" 2>/dev/null
}

definition() {
  if [ -n "${CIRCLECI_PIPELINE_DEFINITION_ID:-}" ]; then
    echo "$CIRCLECI_PIPELINE_DEFINITION_ID"
    return
  fi
  local id
  id="$(cci "/project/$slug" | jq -er '.id')" || return 1
  cci "/projects/$id/pipeline-definitions" | jq -er 'if (.items | length) == 1 then .items[0].id else error end'
}

# Starts a pipeline for the branch; prints "<id> <number>". No --retry: a
# retried POST can start two.
start_pipeline() {
  local def body
  def="$(definition)" || { echo "::warning::could not pick the CircleCI pipeline definition; set the repository variable CIRCLECI_PIPELINE_DEFINITION_ID" >&2; return 2; }
  body="$(jq -cn --arg d "$def" --arg b "$branch" '{definition_id: $d, config: {branch: $b}, checkout: {branch: $b}}')"
  curl -fsSL --max-time 30 -X POST -H "Circle-Token: $CIRCLECI_API_TOKEN" -H 'Content-Type: application/json' \
    -d "$body" "$cci_api/project/$slug/pipeline/run" 2>/dev/null | jq -er 'select(.id and .number) | "\(.id) \(.number)"'
}

# A heavy job runs heavy_gate's step (found by its name, "Stack gate ..."). It
# ran when a step follows that one; it halted when the job finished with that
# step last (`circleci-agent step halt` leaves exit 0 and status success, so the
# step list is the only sign). Verified on real jobs of this project. An empty
# or missing steps list is "unread", never "light": v1.1 gives no usable steps
# for this project's jobs at times ("Build not found", or an empty array), and a
# heavy job read as light made a fully green run count as stopped (pipeline
# 13757). For a finished job, dur_state below then decides from the v2
# duration. The light jobs' step is "Draft gate ...": GATE_PREFIX picks which
# one is looked for, so a light job is never counted as a heavy one. A job that
# passed Stack gate and finished with the "Path gate" step last halted there
# (every changed file on its skip list): it counts as ran, unless the PR now
# has the override ($o is "true": the gate answered "force:"), which that run
# did not see: then it halted.
# shellcheck disable=SC2016 # jq's $g, not the shell's
JOB_STATE='if ((.steps | type) != "array" or (.steps | length) == 0) then "unread" else
  ([.steps[]?.name] | map(startswith($p)) | index(true)) as $g
  | if $g == null then "light"
    elif $o == "true" and .lifecycle == "finished" and (.steps[-1].name | startswith("Path gate")) then "halted"
    elif $g < ((.steps | length) - 1) then "ran"
    elif .lifecycle == "finished" then "halted" else "gate" end end'
GATE_PREFIX="Stack gate"
ONLY_JOB="" # when set, workflow_state and look read only the job of this name

# Fallback for a job whose v1.1 steps cannot be read: the v2 duration
# (started_at to stopped_at in the same /workflow/<id>/job answer). A gate halt
# is the job's last step but only the third or so it runs — fix_workdir,
# checkout and the gate come before it — so it ends the job seconds in (about
# ten seconds on this project's halted jobs); the suites take minutes. A heavy
# job, or the job ONLY_JOB names, that ran GATE_HALT_MAX_SECS or more cannot be
# a halt: "dran", a ran guess. A shorter finished one is a halt guess ("dhalted"): a fast suite
# can fall under the bound (rust-client-tests runs in under a minute) and then
# starts a pipeline it did not need — cheap against the other direction, a
# success posted for suites that never ran, so the bound sits far above the
# observed halt: five minutes, so a slow checkout before a gate halt (CircleCI
# has taken two minutes) still reads as a halt. Neither guess is cached; a
# readable v1.1 answer on a later poll replaces it. Other names are the light jobs: their duration says nothing
# about the heavy gate, so they stay "light" (a stacked PR's build runs minutes
# while every heavy job halts). An absent or unparseable timestamp — a running
# or blocked job — stays unread, as any unreadable read does.
GATE_HALT_MAX_SECS=300
dur_state() { # <name> <started_at> <stopped_at>: echoes light|dran|dhalted|unread
  case "$1" in
    "$ONLY_JOB"|rust-*|integration-tests-*) ;;
    *) echo light; return ;;
  esac
  local a z
  [ -n "$2" ] && [ -n "$3" ] || { echo unread; return; }
  a="$(date -d "$2" +%s 2>/dev/null)" || { echo unread; return; }
  z="$(date -d "$3" +%s 2>/dev/null)" || { echo unread; return; }
  [ $(( z - a )) -ge "$GATE_HALT_MAX_SECS" ] && echo dran || echo dhalted
}

# workflow_state <workflow id> <workflow status>: ran, halted, waiting or stopped.
# A job whose details cannot be read may have halted: while one is unread, the
# workflow did not run the suites as far as we know (waiting), unless another
# job halted. A duration guess is not cached, so a readable v1.1 answer on a
# later poll overrides it; and it never outranks a job that ran — the gate's
# verdict is one per workflow, so minutes of run anywhere prove it.
workflow_state() {
  local jobs num st jstart jstop name js ran=0 unread=0 dhalted=0
  jobs="$(cci "/workflow/$1/job")" || { echo waiting; return; }
  while read -r num st jstart jstop name; do
    [ "$num" = null ] && continue # not started
    if [ -f "$cache/$num" ]; then
      js="$(cat "$cache/$num")"
    else
      past && { echo waiting; return; }
      js="$(cci_job "$num" | jq -r --arg p "$GATE_PREFIX" --arg o "$override" "$JOB_STATE" 2>/dev/null)" || js=""
      case "$js" in light|ran|halted|gate) ;; *) js="$(dur_state "$name" "$jstart" "$jstop")" ;; esac
      case "$js" in
        unread|dran|dhalted) ;;
        *) case "$st" in running|queued|not_running|on_hold) ;; *) echo "$js" > "$cache/$num" ;; esac ;;
      esac
    fi
    case "$js" in
      halted) echo halted; return ;;
      ran|dran) ran=1 ;;
      dhalted) dhalted=1 ;;
      unread) unread=1 ;;
    esac
  done < <(jq -r --arg only "$ONLY_JOB" '.items[] | select($only == "" or .name == $only)
    | "\(.job_number) \(.status) \(.started_at) \(.stopped_at) \(.name)"' <<<"$jobs" 2>/dev/null)
  if [ "$unread" = 1 ]; then echo waiting; return; fi
  if [ "$ran" = 1 ]; then echo ran; return; fi
  if [ "$dhalted" = 1 ]; then echo halted; return; fi
  # stopped is a workflow that ended without the heavy jobs: failed, error or
  # canceled. A success whose jobs all read light is not an end: it waits out
  # the poll, and the final pending names the re-run.
  case "$2" in failed|error|canceled) echo stopped ;; *) echo waiting ;; esac
}

# look: the state of this commit's newest build-and-test workflow, in its
# newest pipeline, as "<state> <pipeline number>"; "none" when the commit has
# none, "unknown" when CircleCI cannot be read. Only the newest counts: its jobs
# set the ci/circleci checks GitHub shows, so an older run (passed or failed)
# says nothing about them. A re-run in CircleCI adds a workflow to the pipeline.
look() {
  local enc list id num wfs wid wst
  enc="$(jq -rn --arg b "$branch" '$b|@uri')"
  list="$(cci "/project/$slug/pipeline?branch=$enc")" || { echo unknown; return; }
  while read -r id num; do
    [ -z "$id" ] && continue
    past && { echo unknown; return; }
    wfs="$(cci "/pipeline/$id/workflow")" || { echo "waiting $num"; return; }
    read -r wid wst < <(jq -r '[.items[] | select(.name == "build-and-test")] | sort_by(.created_at)
      | last // empty | "\(.id) \(.status)"' <<<"$wfs" 2>/dev/null)
    if [ -z "${wid:-}" ]; then
      # No workflow yet: still being set up. Only other workflows: an older
      # pipeline may have ours.
      case "$(jq -r '.items | length' <<<"$wfs" 2>/dev/null)" in
        ''|0) echo "waiting $num"; return ;;
      esac
      continue
    fi
    echo "$(workflow_state "$wid" "$wst") $num"
    return
  done < <(jq -r --arg s "$sha" '[.items[] | select((.trigger_parameters.git.checkout_sha // .vcs.revision) == $s)]
    | sort_by(-.number) | .[] | "\(.id) \(.number)"' <<<"$list")
  echo none
}

# The PR's head now, or nothing when GitHub does not answer.
pr_head() {
  curl -fsSL --max-time 20 --retry 2 -H "Authorization: Bearer ${GITHUB_TOKEN:-}" \
    -H 'Accept: application/vnd.github+json' "$gh_api/repos/$repo/pulls/$number" 2>/dev/null | jq -r '.head.sha // empty'
}

last=""
light=0 # 1: only the light jobs are due; the poll below posts no status
post() { # <state> <description>
  [ "$light" = 1 ] && return 0
  local desc="${2:0:140}" body
  [ "$1 $desc" = "$last" ] && return 0
  body="$(jq -cn --arg s "$1" --arg c "$CONTEXT" --arg d "$desc" \
    --arg u "${GITHUB_SERVER_URL:-https://github.com}/$repo/actions/runs/${GITHUB_RUN_ID:-}" \
    '{state: $s, context: $c, description: $d, target_url: $u}')"
  if ! curl -fsSL --max-time 20 --retry 2 -X POST -H "Authorization: Bearer ${GITHUB_TOKEN:-}" \
    -H 'Accept: application/vnd.github+json' -d "$body" "$gh_api/repos/$repo/statuses/$sha" >/dev/null 2>&1; then
    echo "::error::could not set the $CONTEXT status on $sha"
    exit 1
  fi
  last="$1 $desc"
  echo "$1: $desc"
}

# Every pending names what clears it; this is the one that always does. A
# cancel (a newer event) or the job's timeout can end the run after any status,
# so the ones it waits on name it too.
rerun="re-run the Heavy suites workflow (Details)."
RERUN="Re-run the Heavy suites workflow (Details)."
stays="If this stays, $rerun"

if [ "$verdict" = skip ]; then
  # A ready PR stacked on another branch is not merged into dev by itself: the PR that
  # carries its branch into dev runs the heavy suites, and retargeting this PR to dev
  # fires `edited`: the workflow posts pending at once (the head commit, and so this
  # status, is unchanged), then runs this script again. So the stacked case is green; a draft
  # (not mergeable anyway) and an unknown state stay pending.
  # The gate's reason covers every open PR of the branch, and the status is
  # per commit, shared by them all. Decide from this event's own PR: success only
  # when it is ready and targets a base other than dev (a draft of a mixed stack
  # stays pending).
  own_draft="$(jq -r '.pull_request.draft | tostring' "$ev")"; own_base="$(field .pull_request.base.ref)"
  case "$own_draft/$own_base" in
    false/dev|true/*|/*) own_stacked=0 ;;
    *) own_stacked=1 ;;
  esac
  case "$own_stacked$reason" in
    1*", not dev"*) post success "Not needed: $reason. The PR into dev runs them; retargeting this PR to dev runs them here." ;;
    *) post pending "Not run: $reason. Runs when the PR is ready and targets dev." ;;
  esac
  # The heavy suites are not due, but a ready PR still gets the light jobs. They
  # halted if the commit's pipeline was made while the PR was a draft, and no
  # push comes when it turns ready. `build` alone is enough to look at: a workflow has
  # one verdict, the first job's, failed lookups included (the gate's cache), so
  # every light job halts or runs exactly as `build` does. It may still be at its
  # Draft gate when the PR turns ready, so it takes the poll below (same wait,
  # reads and retries) until build ran (nothing to start) or halted (start one
  # pipeline, no wait). The poll posts no status: the one above stands.
  lrc=0
  gate light >/dev/null || lrc=$?
  [ "$lrc" = 10 ] && exit 0
  light=1 ONLY_JOB=build GATE_PREFIX="Draft gate"
fi

# The gate runs the suites (or the PR state is unknown). Success only once the
# newest pipeline of this commit has its heavy jobs past the gate; the
# ci/circleci checks of those jobs are the pass or fail. Wait for CircleCI's own
# pipeline; start one only when that halted them, or there is none. The
# loop ends by the deadline (wall time from the start, API time included), so
# the final status is posted before the job's timeout-minutes.
post pending "Looking for this commit's heavy suites in CircleCI. $stays"
mine="" mine_n="" n="" i=0
while :; do
  i=$(( i + 1 ))
  read -r st got <<<"$(look)"
  [ "$st" = unknown ] || n="$got"
  echo "poll $i: ${ONLY_JOB:+$ONLY_JOB }$st ${got:+(pipeline $got)}"
  case "$st" in
    ran)
      post success "Heavy suites running in CircleCI pipeline $n; their ci/circleci checks have the result."
      exit 0 ;;
    waiting)
      [ -z "$mine" ] && post pending "Waiting for CircleCI pipeline $n to reach the heavy suites. $stays" ;;
    unknown) ;;
    none|halted|stopped)
      if [ -n "$mine" ]; then
        if [ "$st" = halted ] && [ "$n" = "$mine_n" ]; then
          post pending "CircleCI pipeline $mine_n halted the heavy suites (the PR changed?). $RERUN"
          exit 0
        fi
        if [ "$st" = stopped ] && [ "$n" = "$mine_n" ]; then
          post pending "CircleCI pipeline $mine_n stopped before the heavy suites. Push a fix, or re-run it in CircleCI, then $rerun"
          exit 0
        fi
        # Not listed yet, or it did not start.
        p="$(cci "/pipeline/$mine")"
        if [ "$(jq -r '.state // empty' <<<"$p")" = errored ]; then
          post pending "CircleCI pipeline $mine_n did not start (config error?). Fix and push, or $rerun"
          exit 0
        fi
        got="$(jq -r '.trigger_parameters.git.checkout_sha // .vcs.revision // empty' <<<"$p")"
        if [ -n "$got" ] && [ "$got" != "$sha" ]; then
          echo "pipeline $mine_n checked out $got, not $sha: the branch moved; the new commit gets its own status"
          exit 0
        fi
      elif [ "$st" = stopped ]; then
        post pending "CircleCI pipeline $n stopped before the heavy suites. Push a fix, or re-run it in CircleCI, then $rerun"
        exit 0
      elif [ "$st" = none ] && [ $(( $(now) - start )) -lt "$grace_s" ]; then
        : # CircleCI's own pipeline for a push may not be listed yet.
      elif [ "$verdict" = unsure ]; then
        post pending "PR state unknown ($reason). $RERUN"
        exit 0
      elif [ "$(now)" -ge "$deadline" ]; then
        break # the wait is over: start nothing now; the re-run will
      else
        if ! head="$(pr_head)" || [ -z "$head" ]; then
          echo "could not read PR #$number's head; starting the pipeline anyway"
        elif [ "$head" != "$sha" ]; then
          echo "head of PR #$number is now $head, not $sha: nothing to start for $sha; the new commit gets its own status"
          exit 0
        fi
        if [ -z "${CIRCLECI_API_TOKEN:-}" ]; then
          echo "::warning::CIRCLECI_API_TOKEN is not set: no new CircleCI pipeline for $branch."
          post pending "Heavy suites ${n:+halted in pipeline $n, }not run; no CIRCLECI_API_TOKEN. Push a commit, or set the secret and re-run (Details)."
          exit 0
        fi
        src=0
        started="$(start_pipeline)" || src=$?
        if [ "$src" != 0 ] || [ -z "$started" ]; then
          if [ "$src" = 2 ]; then why="set CIRCLECI_PIPELINE_DEFINITION_ID"; else why="CircleCI trigger failed"; fi
          echo "::warning::no new CircleCI pipeline for $branch: $why"
          post pending "Could not start a CircleCI pipeline ($why). $RERUN"
          exit 0
        fi
        read -r mine mine_n <<<"$started"
        echo "started CircleCI pipeline $mine_n for $branch"
        [ "$light" = 1 ] && exit 0 # the light jobs run in it; nothing waits for them
        post pending "Heavy suites started in CircleCI pipeline $mine_n; waiting for them. $stays"
      fi ;;
  esac
  left=$(( deadline - $(now) ))
  [ "$left" -le 0 ] && break
  sleep $(( left < poll_s ? left : poll_s ))
done

if [ "$light" = 1 ]; then
  echo "build did not reach a verdict in $(( wait_s / 60 )) min: no pipeline started; re-run the Heavy suites workflow."
  exit 0
fi
if [ "$verdict" = unsure ] && [ -z "$mine" ]; then
  post pending "PR state unknown ($reason). $RERUN"
  exit 0
fi
which="${mine_n:-${n:-}}"
if [ -n "$which" ]; then
  post pending "CircleCI pipeline $which did not reach the heavy suites in $(( wait_s / 60 )) min. $RERUN"
else
  post pending "No CircleCI pipeline of this commit reached the heavy suites in $(( wait_s / 60 )) min. $RERUN"
fi
