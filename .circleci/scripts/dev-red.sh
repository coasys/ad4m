#!/usr/bin/env bash
# Reports a red or green CI job on dev as one GitHub issue per job, titled
# "dev red: <job>". The last steps of a job (the CircleCI command dev_red_report):
#
#   dev-red.sh red <job> <workflow>     on failure. Comments on the open issue,
#                                       or opens it. The text names this commit
#                                       ("Red at"), the last green commit of <job>
#                                       in <workflow> on dev, and the commits on
#                                       dev's first-parent line between the two.
#                                       Exits 1 when GitHub refuses (the text is
#                                       in the log then).
#   dev-red.sh green <job> <workflow>   on success. When the issue is open and
#                                       this commit contains every commit it
#                                       names as "Red at", comments "Green again
#                                       at <sha>" and closes it. Never fails.
#
# <workflow> is the workflow the job runs in (CircleCI exposes no name for it).
# "Last green" is the newest successful run of <job> in <workflow> on dev, from
# the CircleCI v1.1 API (unauthenticated: the project is public). The issue is
# found by listing the repository's open issues and matching the title exactly.
#
# Only dev reports: on any other branch it does nothing. Without
# DEV_RED_GITHUB_TOKEN, `red` prints the text it would post.
#
#   CIRCLE_BRANCH, CIRCLE_SHA1, CIRCLE_BUILD_URL  from CircleCI
#   DEV_RED_GITHUB_TOKEN  GitHub token with Issues: write on the repo
#   DEV_RED_REPO          default coasys/ad4m
#   DEV_RED_CIRCLE_API    default https://circleci.com/api/v1.1/project/circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4
#   DEV_RED_GITHUB_API    default https://api.github.com
#
# Test: bash .circleci/scripts/dev-red.test.sh
set -uo pipefail

usage() { echo "usage: dev-red.sh red|green <job> <workflow>" >&2; exit 2; }
mode="${1:-}"
job="${2:-}"
workflow="${3:-}"
case "$mode" in red|green) ;; *) usage ;; esac
[ -n "$job" ] && [ -n "$workflow" ] || usage

branch="${CIRCLE_BRANCH:-}"
sha="${CIRCLE_SHA1:-}"
run_url="${CIRCLE_BUILD_URL:-}"
repo="${DEV_RED_REPO:-coasys/ad4m}"
circle_api="${DEV_RED_CIRCLE_API:-https://circleci.com/api/v1.1/project/circleci/VRkXSnZDyBKHhkHKBHTmLj/W84Q4MGGTeZwizersNwxB4}"
gh_api="${DEV_RED_GITHUB_API:-https://api.github.com}"
title="dev red: $job"

[ "$branch" = dev ] || { echo "not dev (${branch:-no branch}): nothing to report"; exit 0; }

# last_green: "<sha> <run url>" of the newest successful run of $job in
# $workflow on dev (newest first, up to 5 pages of 100 jobs), or nothing. Any
# failure prints nothing.
last_green() {
  local offset body hit
  for offset in 0 100 200 300 400; do
    body="$(curl -fsSL --max-time 20 --retry 2 \
      "$circle_api/tree/dev?filter=successful&limit=100&shallow=true&offset=$offset" 2>/dev/null)" || return 0
    hit="$(jq -r --arg w "$workflow" --arg j "$job" '
      if type != "array" or length == 0 then "stop"
      else (first(.[] | select(.workflows.workflow_name? == $w and .workflows.job_name? == $j
                                and (.vcs_revision // "") != "")
                    | "\(.vcs_revision) \(.build_url // "")") // "")
      end' <<<"$body" 2>/dev/null)" || return 0
    case "$hit" in
      stop) return 0 ;;
      "") ;;
      *) echo "$hit"; return 0 ;;
    esac
  done
}

gh_auth=()
[ -n "${DEV_RED_GITHUB_TOKEN:-}" ] && gh_auth=(-H "Authorization: Bearer $DEV_RED_GITHUB_TOKEN")
# gh <method> <path> [json body]. Only a GET is retried: a retried POST can post twice.
gh() {
  local opts=(--retry 2)
  [ -n "${3:-}" ] && opts=(--data "$3")
  curl -fsSL --max-time 20 -X "$1" -H 'Accept: application/vnd.github+json' ${gh_auth[@]+"${gh_auth[@]}"} \
    "${opts[@]}" "$gh_api$2" 2>/dev/null
}

# Prints the number of the open issue titled $title, or nothing. Lists the open
# issues page by page (pull requests are in that list too; skipped). Fails when a
# page fails, so `red` never opens a second issue blindly.
open_issue() {
  local page body hit
  for page in $(seq 1 30); do
    body="$(gh GET "/repos/$repo/issues?state=open&per_page=100&page=$page")" || return 1
    hit="$(jq -r --arg t "$title" '
      if type != "array" then "error"
      else (first(.[] | select(.title == $t and (has("pull_request") | not)) | .number | tostring)
           // (if length < 100 then "end" else "" end))
      end' <<<"$body" 2>/dev/null)" || return 1
    case "$hit" in
      error) return 1 ;;
      end) return 0 ;;
      "") ;;
      *) echo "$hit"; return 0 ;;
    esac
  done
  return 1
}

comment() { gh POST "/repos/$repo/issues/$1/comments" "$(jq -cn --arg b "$2" '{body:$b}')" >/dev/null; }

# Prints each commit that issue #$1 names as "Red at" (its body and comments).
# Fails when a read fails.
red_commits() {
  local page body
  body="$(gh GET "/repos/$repo/issues/$1")" || return 1
  jq -r '.body // ""' <<<"$body" 2>/dev/null || return 1
  for page in $(seq 1 30); do
    body="$(gh GET "/repos/$repo/issues/$1/comments?per_page=100&page=$page")" || return 1
    jq -r '.[].body // ""' <<<"$body" 2>/dev/null || return 1
    [ "$(jq length <<<"$body")" -lt 100 ] && return 0
  done
  return 1
}

if [ "$mode" = green ]; then
  [ -n "${DEV_RED_GITHUB_TOKEN:-}" ] || { echo "DEV_RED_GITHUB_TOKEN is not set: nothing to close"; exit 0; }
  n="$(open_issue)" || { echo "could not list GitHub issues: nothing closed"; exit 0; }
  [ -n "$n" ] || { echo "no open issue \"$title\""; exit 0; }
  # Dev pushes overlap, and a run can be re-run: close only when this commit is
  # every red commit of the issue or a descendant of it, so an older green leaves
  # a newer red open.
  texts="$(red_commits "$n")" || { echo "could not read #$n: not closed"; exit 0; }
  reds="$(grep -oE 'Red at: [0-9a-f]{40}' <<<"$texts" | cut -d' ' -f3 | sort -u)"
  [ -n "$reds" ] || { echo "#$n names no red commit: not closed"; exit 0; }
  for red in $reds; do
    git merge-base --is-ancestor "$red" "$sha" 2>/dev/null \
      || { echo "#$n stays open: $sha does not contain the red commit $red"; exit 0; }
  done
  if comment "$n" "Green again at $sha ([run]($run_url))." \
    && gh PATCH "/repos/$repo/issues/$n" '{"state":"closed"}' >/dev/null; then
    echo "closed #$n"
  else
    echo "could not comment on or close #$n"
  fi
  exit 0
fi

# --- red
read -r green green_url <<<"$(last_green)"
green="${green:-}"

if [ -z "$green" ]; then
  since="- Last green: none on record"
  commits="(no last green, so no range)"
else
  since="- Last green: $green${green_url:+ ([run]($green_url))}
- Changes: https://github.com/$repo/compare/$green...$sha"
  commits="$(git log --first-parent -n 50 --format='- %h %s' "$green..$sha" 2>/dev/null)" \
    || commits="(the last green commit is not in this checkout: see the compare link)"
  [ -n "$commits" ] || commits="(none: this commit passed before, so the failure can be flaky)"
fi
text="\`$job\` (workflow \`$workflow\`) failed on dev.

- Red at: $sha ([run]($run_url))
$since

Commits on dev since the last green (first parent, newest first, at most 50):

$commits"

show() { echo "----"; echo "$text"; echo "----"; }

if [ -z "${DEV_RED_GITHUB_TOKEN:-}" ]; then
  echo "DEV_RED_GITHUB_TOKEN is not set: no issue opened. It would say:"
  show
  exit 0
fi
if ! n="$(open_issue)"; then
  echo "could not list GitHub issues to find \"$title\": no issue opened. It would say:"
  show
  exit 1
fi
if [ -n "$n" ]; then
  if comment "$n" "$text"; then echo "commented on #$n"; exit 0; fi
  echo "could not comment on #$n. It would say:"
  show
  exit 1
fi
if answer="$(gh POST "/repos/$repo/issues" "$(jq -cn --arg t "$title" --arg b "$text" '{title:$t, body:$b}')")"; then
  echo "opened $(jq -r '.html_url // .number' <<<"$answer" 2>/dev/null)"
  exit 0
fi
echo "could not open the issue \"$title\". It would say:"
show
exit 1
