#!/usr/bin/env bash
# Tests for .circleci/scripts/dev-red.sh. A scratch git repo stands in for dev; a
# fake `curl` on PATH answers CircleCI and GitHub from fixture files and records
# every request, so they need no network.
# Run: bash .circleci/scripts/dev-red.test.sh

set -uo pipefail

SCRIPT="$(cd "$(dirname "$0")" && pwd)/dev-red.sh"
FAILED=0
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

CIRCLE="https://circle.example/api/v1.1/project/p"
GH="https://gh.example"
JOB=integration-tests-sfu-e2e
WF=build-and-test

# Fake curl. Each line of $TMP/routes is "<METHOD> <URL substring> <file>"; the
# first line whose method and substring match prints the file. No match fails
# like `curl -f` on a 404. Every request goes to $FAKE_LOG as "METHOD URL", its
# headers as "  header: <h>" and a body as "  data: <body>".
mkdir -p "$TMP/bin"
cat > "$TMP/bin/curl" <<'EOF'
#!/usr/bin/env bash
method=GET url="" data="" headers=()
while [ $# -gt 0 ]; do
  case "$1" in
    -X) method="$2"; shift ;;
    -H) headers+=("$2"); shift ;;
    -d|--data) data="$2"; shift ;;
    http*) url="$1" ;;
  esac
  shift
done
echo "$method $url" >> "$FAKE_LOG"
for h in ${headers[@]+"${headers[@]}"}; do echo "  header: $h" >> "$FAKE_LOG"; done
[ -n "$data" ] && echo "  data: $data" >> "$FAKE_LOG"
while read -r m sub file; do
  [ -z "$m" ] && continue
  if [ "$m" = "$method" ] && [[ "$url" == *"$sub"* ]]; then
    cat "$FAKE_DIR/$file"
    exit 0
  fi
done < "$FAKE_ROUTES"
exit 22
EOF
chmod +x "$TMP/bin/curl"
FIX="$TMP/fixtures"
mkdir -p "$FIX"

# dev: green commit, a merged PR, a squash-merged PR, a direct push, red commit.
REPO="$TMP/repo"
G=(git -c user.name=t -c user.email=t@example.org -c commit.gpgsign=false -c init.defaultBranch=dev)
mkdir -p "$REPO"
cd "$REPO" || exit 1
"${G[@]}" init -q --object-format=sha1 .
commit() { echo "$1" >> f; "${G[@]}" add f; "${G[@]}" commit -qm "$1"; }
commit "feat: base"
GREEN="$(git rev-parse HEAD)"
"${G[@]}" checkout -q -b feat/a
commit "feat: a"
"${G[@]}" checkout -q dev
"${G[@]}" merge -q --no-ff -m "Merge pull request #101 from coasys/feat/a" feat/a
commit "fix: thing (#102)"
commit "chore: direct push"
RED="$(git rev-parse HEAD)"

# CircleCI v1.1 tree rows (newest first): `row <workflow> <job> <sha> <build_num>`.
row() {
  printf '{"build_num":%s,"status":"success","vcs_revision":"%s","build_url":"https://ci.example/%s","workflows":{"workflow_name":"%s","job_name":"%s"}}' \
    "$4" "$3" "$4" "$1" "$2"
}
# Page 1: the same job in another workflow, another job, then this job's last green.
echo "[$(row nightly-llm-e2e $JOB "$RED" 9),$(row $WF integration-tests-mcp "$RED" 8),$(row $WF $JOB "$GREEN" 7)]" > "$FIX/tree-green.json"
echo "[$(row $WF $JOB "$RED" 7)]" > "$FIX/tree-same.json"
echo "[$(row $WF $JOB 0fedcba9876543210fedcba9876543210fedcba9 7)]" > "$FIX/tree-unknown.json"
echo "[]" > "$FIX/empty.json"
echo '{"message":"Unauthorized"}' > "$FIX/unauthorized.json"
# Open issues (GET /repos/.../issues lists PRs too): #43 is a PR with the title.
echo '[]' > "$FIX/issues-none.json"
jq -cn --arg t "dev red: $JOB" '[
  {number:40, title:"\($t)-old"},
  {number:43, title:$t, pull_request:{url:"x"}},
  {number:41, title:$t}]' > "$FIX/issues-open.json"
jq -cn '[range(100) | {number:(1000 + .), title:"something else \(.)"}]' > "$FIX/issues-page1-full.json"
jq -cn --arg t "dev red: $JOB" '[{number:41, title:$t}]' > "$FIX/issues-page2.json"
echo '{"number":42,"html_url":"https://github.com/coasys/ad4m/issues/42"}' > "$FIX/issue.json"
echo '{"id":1}' > "$FIX/ok.json"
# Issue #41 as red opened it, at RED; its comments: none, or a later red at a commit
# this checkout does not have (a newer push).
jq -cn --arg r "$RED" '{number:41, body:"failed on dev.\n\n- Red at: \($r) ([run](x))"}' > "$FIX/issue-41.json"
echo '[]' > "$FIX/comments-none.json"
jq -cn '[{body:"- Red at: 0fedcba9876543210fedcba9876543210fedcba9 ([run](y))"}]' > "$FIX/comments-newer-red.json"
echo '{"number":41,"body":"opened by hand"}' > "$FIX/issue-41-no-red.json"

routes() { printf '%s\n' "$@" > "$TMP/routes"; }

# check <name> <expected exit> <expected output pattern> <mode> [VAR=value ...]
# Runs the script for $JOB in $WF on the red commit of dev.
check() {
  local name="$1" want_rc="$2" want_out="$3" mode="$4"
  shift 4
  : > "$TMP/curl.log"
  local out rc=0
  out="$(env -i PATH="$TMP/bin:$PATH" HOME="$TMP" FAKE_LOG="$TMP/curl.log" FAKE_DIR="$FIX" \
    FAKE_ROUTES="$TMP/routes" DEV_RED_CIRCLE_API="$CIRCLE" DEV_RED_GITHUB_API="$GH" \
    CIRCLE_BRANCH=dev CIRCLE_SHA1="$RED" CIRCLE_BUILD_URL="https://ci.example/10" \
    DEV_RED_GITHUB_TOKEN=ghtok "$@" bash "$SCRIPT" "$mode" "$JOB" "$WF" 2>&1)" || rc=$?
  if [ "$rc" != "$want_rc" ] || ! grep -qE -- "$want_out" <<<"$out"; then
    echo "  FAIL: $name: exit $rc (want $want_rc), output: $out"
    FAILED=1
  else
    echo "  ok: $name -> $(head -1 <<<"$out")"
  fi
  OUT="$out"
}
logged() { # <name> <pattern>: the fake curl's log must match
  grep -qE -- "$2" "$TMP/curl.log" || { echo "  FAIL: $1: no request matching $2 in: $(cat "$TMP/curl.log")"; FAILED=1; }
}
not_logged() {
  if grep -qE -- "$2" "$TMP/curl.log"; then echo "  FAIL: $1: unexpected request $2 in: $(cat "$TMP/curl.log")"; FAILED=1; fi
}
has() { # <name> <pattern>: the last output must match
  grep -qE -- "$2" <<<"$OUT" || { echo "  FAIL: $1: output does not match $2: $OUT"; FAILED=1; }
}

echo "dev-red.sh"

routes
check "no mode fails" 2 'usage' ""
check "unknown mode fails" 2 'usage' bogus
: > "$TMP/curl.log"
out="$(env -i PATH="$TMP/bin:$PATH" FAKE_LOG="$TMP/curl.log" FAKE_ROUTES="$TMP/routes" CIRCLE_BRANCH=dev \
  bash "$SCRIPT" red "$JOB" 2>&1)"; rc=$?
if [ "$rc" = 2 ] && grep -q usage <<<"$out"; then echo "  ok: no workflow fails -> $out"
else echo "  FAIL: no workflow: exit $rc, output: $out"; FAILED=1; fi

# --- not dev: nothing, no request (the job also runs on PRs).
check "red on a PR branch does nothing" 0 '^not dev \(feat/x\)' red CIRCLE_BRANCH=feat/x
not_logged "a PR branch makes no request" '.'
check "green on a PR branch does nothing" 0 '^not dev' green CIRCLE_BRANCH=feat/x
not_logged "a PR branch makes no request (green)" '.'

# --- red: the text.
routes "GET /tree/dev tree-green.json"
check "red without a token prints the issue text, opens nothing" 0 'DEV_RED_GITHUB_TOKEN is not set' red DEV_RED_GITHUB_TOKEN=
has "names the red commit" "^- Red at: $RED \(\[run\]\(https://ci.example/10\)\)$"
has "names the last green of this job in this workflow" "^- Last green: $GREEN \(\[run\]\(https://ci.example/7\)\)$"
has "links the compare" "^- Changes: https://github.com/coasys/ad4m/compare/$GREEN\.\.\.$RED$"
has "lists the merged PR" '^- [0-9a-f]{7,} Merge pull request #101 from coasys/feat/a$'
has "lists the squash-merged PR" '^- [0-9a-f]{7,} fix: thing \(#102\)$'
has "lists the direct push" '^- [0-9a-f]{7,} chore: direct push$'
if grep -qE 'feat: base|feat: a$' <<<"$OUT"; then echo "  FAIL: lists the green commit or a commit off the first-parent line: $OUT"; FAILED=1
else echo "  ok: first-parent range only"; fi
logged "last green: successful runs of dev" "^GET $CIRCLE/tree/dev\?filter=successful&limit=100&shallow=true&offset=0$"
not_logged "CircleCI is read without a token" 'header: Circle-Token'
not_logged "no GitHub request without a token" "$GH"

routes "GET /tree/dev tree-same.json"
check "red on the last green commit says it can be flaky" 0 'not set' red DEV_RED_GITHUB_TOKEN=
has "flaky note" 'this commit passed before'
routes "GET /tree/dev empty.json"
check "no green on record" 0 'not set' red DEV_RED_GITHUB_TOKEN=
has "no green line" '^- Last green: none on record$'
routes "GET /tree/dev unauthorized.json"
check "a CircleCI error answer is no green" 0 'not set' red DEV_RED_GITHUB_TOKEN=
has "no green line on an error" '^- Last green: none on record$'
routes
check "a CircleCI failure is no green" 0 'not set' red DEV_RED_GITHUB_TOKEN=
has "no green line on a failure" '^- Last green: none on record$'
routes "GET /tree/dev tree-unknown.json"
check "a last green outside this checkout points to the compare" 0 'not set' red DEV_RED_GITHUB_TOKEN=
has "compare note" 'not in this checkout: see the compare link'
# tree-green.json starts with this job's run in nightly-llm-e2e, on the red commit.
routes "GET /tree/dev tree-green.json"
out="$(env -i PATH="$TMP/bin:$PATH" HOME="$TMP" FAKE_LOG="$TMP/curl.log" FAKE_DIR="$FIX" FAKE_ROUTES="$TMP/routes" \
  DEV_RED_CIRCLE_API="$CIRCLE" CIRCLE_BRANCH=dev CIRCLE_SHA1="$RED" bash "$SCRIPT" red "$JOB" nightly-llm-e2e 2>&1)"
if grep -q "^- Last green: $RED " <<<"$out"; then echo "  ok: the workflow argument picks the workflow's run"
else echo "  FAIL: workflow nightly-llm-e2e: $out"; FAILED=1; fi

# --- red: the issue.
routes "GET /tree/dev tree-green.json" "GET /issues?state=open issues-none.json" "POST /repos/coasys/ad4m/issues issue.json"
check "red, no open issue: opens one" 0 '^opened https://github.com/coasys/ad4m/issues/42$' red
logged "lists open issues" "^GET $GH/repos/coasys/ad4m/issues\?state=open&per_page=100&page=1$"
logged "sends the token" 'header: Authorization: Bearer ghtok'
logged "opens it with the job's title" "data: \{\"title\":\"dev red: $JOB\""
logged "the body names the red commit" "data: .*Red at: $RED"
logged "the body lists the PRs" 'data: .*Merge pull request #101'

routes "GET /tree/dev tree-green.json" "GET /issues?state=open issues-open.json" "POST /issues/41/comments ok.json"
check "red, issue open: comments on it" 0 '^commented on #41$' red
not_logged "opens no second issue" "POST $GH/repos/coasys/ad4m/issues$"
not_logged "not on the PR with the same title" 'issues/43'
logged "the comment names the red commit" "data: \{\"body\":.*Red at: $RED"

routes "GET /tree/dev tree-green.json" "GET &page=1 issues-page1-full.json" "GET &page=2 issues-page2.json" "POST /issues/41/comments ok.json"
check "red, issue on the second page of open issues" 0 '^commented on #41$' red

routes "GET /tree/dev tree-green.json"
check "red, issue list fails: opens nothing, exits 1" 1 'could not list GitHub issues' red
not_logged "no POST when the list fails" '^POST'
has "prints the text" 'Red at:'
routes "GET /tree/dev tree-green.json" "GET /issues?state=open unauthorized.json"
check "red, issue list is an error object: opens nothing" 1 'could not list GitHub issues' red
routes "GET /tree/dev tree-green.json" "GET /issues?state=open issues-open.json"
check "red, comment refused: exits 1" 1 'could not comment on #41' red
routes "GET /tree/dev tree-green.json" "GET /issues?state=open issues-none.json"
check "red, open refused: exits 1" 1 'could not open the issue' red

# --- green.
OPEN41=("GET /issues?state=open issues-open.json" "GET /issues/41/comments comments-none.json" "GET /issues/41 issue-41.json")
routes "${OPEN41[@]}" "POST /issues/41/comments ok.json" "PATCH /issues/41 ok.json"
check "green on the red commit: comments and closes it" 0 '^closed #41$' green
logged "reads the issue's comments" "^GET $GH/repos/coasys/ad4m/issues/41/comments\?per_page=100&page=1$"
logged "comments green again" "data: \{\"body\":\"Green again at $RED \(\[run\]\(https://ci.example/10\)\)\.\"\}"
logged "closes it" "^PATCH $GH/repos/coasys/ad4m/issues/41$"
logged "with state closed" 'data: \{"state":"closed"\}'
not_logged "green reads no CircleCI" "$CIRCLE"
(cd "$REPO" && commit "fix: after the red")
AFTER="$(git -C "$REPO" rev-parse HEAD)"
check "green on a descendant of the red commit: closes it" 0 '^closed #41$' green CIRCLE_SHA1="$AFTER"
routes "${OPEN41[@]}"
check "green on an older commit (an overlapping push, a re-run): stays open" 0 \
  "^#41 stays open: $GREEN does not contain the red commit $RED$" green CIRCLE_SHA1="$GREEN"
not_logged "an older green writes nothing" '^(POST|PATCH)'
routes "GET /issues?state=open issues-open.json" "GET /issues/41/comments comments-newer-red.json" "GET /issues/41 issue-41.json"
check "green before a later red in the comments: stays open" 0 '^#41 stays open: .* the red commit 0fedcba9' green CIRCLE_SHA1="$AFTER"
not_logged "no write before a later red" '^(POST|PATCH)'
routes "GET /issues?state=open issues-open.json" "GET /issues/41/comments comments-none.json" "GET /issues/41 issue-41-no-red.json"
check "green on an issue that names no red commit: stays open" 0 '^#41 names no red commit' green
routes "GET /issues?state=open issues-open.json" "GET /issues/41/comments unauthorized.json" "GET /issues/41 issue-41.json"
check "green, comments unreadable: stays open" 0 '^could not read #41: not closed$' green
not_logged "no write when the issue is unreadable" '^(POST|PATCH)'
routes "GET /issues?state=open issues-none.json"
check "green, no open issue: nothing" 0 '^no open issue' green
not_logged "no write" '^(POST|PATCH)'
routes
check "green, issue list fails: exits 0" 0 'could not list' green
routes "${OPEN41[@]}"
check "green, comment refused: exits 0, does not close" 0 'could not comment on or close #41' green
not_logged "no close after a refused comment" '^PATCH'
routes "${OPEN41[@]}" "POST /issues/41/comments ok.json"
check "green, close refused: exits 0" 0 'could not comment on or close #41' green
check "green without a token: nothing" 0 'DEV_RED_GITHUB_TOKEN is not set' green DEV_RED_GITHUB_TOKEN=
not_logged "no request without a token" '.'

if [ "$FAILED" != 0 ]; then
  echo "FAILED"
  exit 1
fi
echo "all passed"
