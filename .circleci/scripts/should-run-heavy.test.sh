#!/usr/bin/env bash
# Tests for .circleci/scripts/should-run-heavy.sh. A fake `curl` on PATH serves
# fixture JSON (or fails), so they need no network. About a second.
# Run: bash .circleci/scripts/should-run-heavy.test.sh

set -uo pipefail

SCRIPT="$(cd "$(dirname "$0")" && pwd)/should-run-heavy.sh"
FAILED=0
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

# Fake curl: records each URL it is asked for, runs $FAKE_PRE (what another job
# of the workflow does while this lookup is in flight), then prints $FAKE_BODY or fails
# like `curl -f` on an HTTP error when FAKE_FAIL is set.
mkdir -p "$TMP/bin"
cat > "$TMP/bin/curl" <<'EOF'
#!/usr/bin/env bash
for a in "$@"; do case "$a" in http*) echo "$a" >> "$FAKE_LOG" ;; esac; done
[ -n "${FAKE_PRE:-}" ] && eval "$FAKE_PRE"
[ -n "${FAKE_FAIL:-}" ] && exit 22
printf '%s' "$FAKE_BODY"
EOF
chmod +x "$TMP/bin/curl"

# Scratch git repos, so the docs-only check (paths-changed.sh) reads a known diff
# with no network: origin.git (bare, with dev); code, a branch that changes code
# and docs; docs, a branch that changes only docs. check runs in $REPO, the code
# repo unless a test names the other.
G=(git -c user.name=t -c user.email=t@example.org -c commit.gpgsign=false -c init.defaultBranch=dev)
commit() { # <repo> <file>...: appends to each file and commits
  local f
  for f in "${@:2}"; do mkdir -p "$1/$(dirname "$f")"; echo x >> "$1/$f"; done
  "${G[@]}" -C "$1" add -A && "${G[@]}" -C "$1" commit -qm change
}
"${G[@]}" init -q --bare "$TMP/origin.git"
"${G[@]}" clone -q "$TMP/origin.git" "$TMP/code" 2>/dev/null
commit "$TMP/code" README.md core/src/index.ts
"${G[@]}" -C "$TMP/code" push -q origin dev 2>/dev/null
"${G[@]}" clone -q "$TMP/origin.git" "$TMP/docs" 2>/dev/null
commit "$TMP/code" README.md core/src/index.ts
commit "$TMP/docs" README.md mental-models/sync.md docs-src/pages/x.mdx
REPO="$TMP/code"

pr() { # number draft base [label]
  local labels='[]'
  [ -n "${4:-}" ] && labels="[{\"name\":\"$4\"}]"
  printf '{"number":%s,"state":"open","draft":%s,"base":{"ref":"%s"},"labels":%s}' "$1" "$2" "$3" "$labels"
}

# check <name> <expected exit> <expected output pattern> [VAR=value ...]
# Runs the script in a clean environment with the given variables.
check() {
  local name="$1" want_rc="$2" want_out="$3"
  shift 3
  : > "$TMP/curl.log"
  local out rc=0
  out="$(cd "$REPO" && env -i PATH="$TMP/bin:$PATH" HOME="$TMP" FAKE_LOG="$TMP/curl.log" \
    HEAVY_GATE_COMMIT_MSG="feat: something" HEAVY_GATE_CACHE_DIR="$TMP/cache" \
    "$@" bash "$SCRIPT" ${ARGS:-})" || rc=$?
  if [ "$rc" != "$want_rc" ] || ! grep -qE "$want_out" <<<"$out"; then
    echo "  FAIL: $name: exit $rc (want $want_rc), output: $out"
    FAILED=1
  else
    echo "  ok: $name -> $(head -1 <<<"$out")"
  fi
}

echo "should-run-heavy.sh"
light() { ARGS=light check "$@"; } # the question every other job asks: does CI run at all?

check "push to dev runs, no API call" 0 '^run: push to dev' CIRCLE_BRANCH=dev FAKE_FAIL=1
[ -s "$TMP/curl.log" ] && { echo "  FAIL: push to dev called the API"; FAILED=1; }
check "push to staging runs" 0 '^run: push to staging' CIRCLE_BRANCH=staging
check "push to main runs" 0 '^run: push to main' CIRCLE_BRANCH=main
check "tag runs" 0 '^run: tag v1' CIRCLE_TAG=v1 CIRCLE_BRANCH=
check "nightly (forced) runs on any branch" 0 '^force: HEAVY_GATE_FORCE' \
  CIRCLE_BRANCH=feat/x HEAVY_GATE_FORCE=true FAKE_BODY='[]'
check "no branch runs" 0 '^run: no CIRCLE_BRANCH'

check "PR to dev runs" 0 '^run: PR #12 targets dev' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 12 false dev)]"
grep -q 'repos/coasys/ad4m/pulls?state=open&per_page=100&head=coasys%3Afeat%2Fx$' "$TMP/curl.log" \
  || { echo "  FAIL: wrong API URL: $(cat "$TMP/curl.log")"; FAILED=1; }
# A PR that changes only docs (every file on .circleci/docs-only-paths) runs no job.
REPO="$TMP/docs" check "PR to dev that changes only docs skips" 10 '^skip: only docs changed$' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfdocs FAKE_BODY="[$(pr 60 false dev)]"
REPO="$TMP/docs" ARGS=light check "light: the same PR skips, from the cache" 10 '^skip: only docs changed .cached' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfdocs FAKE_FAIL=1
REPO="$TMP/docs" ARGS=light check "light: a ready stacked PR that changes only docs skips" 10 '^skip: only docs changed$' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfdocs2 FAKE_BODY="[$(pr 61 false feat/base)]"
REPO="$TMP/docs" check "docs only with the full-ci label runs" 0 '^force: PR #62 has the full-ci label' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 62 false dev full-ci)]"
REPO="$TMP/docs" check "docs only, but the diff cannot be read: runs" 0 '^run: PR #63 targets dev$' \
  CIRCLE_BRANCH=feat/x PATHS_GATE_REMOTE=nowhere FAKE_BODY="[$(pr 63 false dev)]"
check "docs and code: runs" 0 '^run: PR #64 targets dev$' CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 64 false dev)]"
check "draft PR to dev skips" 10 '^skip: PR #13 is a draft' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 13 true dev)]"
check "PR to a stack branch skips" 10 '^skip: PR #14 targets feat/base, not dev' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 14 false feat/base)]"
check "branch with no PR skips" 10 '^skip: no open PR' CIRCLE_BRANCH=spike/x FAKE_BODY='[]'
check "[full-ci] in the commit message runs, no API call" 0 '^force: \[full-ci\]' \
  CIRCLE_BRANCH=feat/x HEAVY_GATE_COMMIT_MSG=$'fix: y\n\n[full-ci]' FAKE_FAIL=1
[ -s "$TMP/curl.log" ] && { echo "  FAIL: [full-ci] called the API"; FAILED=1; }
check "full-ci label on a stacked draft runs" 0 '^force: PR #15 has the full-ci label' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 15 true feat/base full-ci)]"
check "two PRs from one branch: any to dev runs" 0 '^run: PR #17 targets dev' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 16 false feat/base),$(pr 17 false dev)]"
check "fork PR branch pull/N asks for that PR" 10 '^skip: PR #18 is a draft' \
  CIRCLE_BRANCH=pull/18 FAKE_BODY="$(pr 18 true dev)"
grep -q 'repos/coasys/ad4m/pulls/18$' "$TMP/curl.log" || { echo "  FAIL: fork URL: $(cat "$TMP/curl.log")"; FAILED=1; }
check "repo from CIRCLE_REPOSITORY_URL" 0 '^run:' CIRCLE_BRANCH=feat/x \
  CIRCLE_REPOSITORY_URL=git@github.com:someone/fork.git FAKE_BODY="[$(pr 19 false dev)]"
grep -q 'repos/someone/fork/pulls?.*head=someone%3Afeat%2Fx$' "$TMP/curl.log" \
  || { echo "  FAIL: repo URL: $(cat "$TMP/curl.log")"; FAILED=1; }

# Fails open: runs, with exit 11 so a caller can tell "run because the PR asks for it"
# from "run because the lookup failed".
check "API failure runs (exit 11: unsure)" 11 '^run: GitHub API request failed' CIRCLE_BRANCH=feat/x FAKE_FAIL=1
check "API rate-limit body (an object, no number) runs" 11 '^run: unexpected GitHub API answer' \
  CIRCLE_BRANCH=feat/x FAKE_BODY='{"message":"API rate limit exceeded"}'
check "API garbage runs" 11 '^run: could not read' CIRCLE_BRANCH=feat/x FAKE_BODY='<html>'
mkdir -p "$TMP/nojq"; for t in bash env sed cat tr mkdir find git; do ln -sf "$(command -v $t)" "$TMP/nojq/$t" 2>/dev/null; done
ln -sf "$TMP/bin/curl" "$TMP/nojq/curl"
out_nojq="$(env -i PATH="$TMP/nojq" HOME="$TMP" FAKE_LOG="$TMP/curl.log" HEAVY_GATE_COMMIT_MSG=x \
  CIRCLE_BRANCH=feat/x "$TMP/nojq/bash" "$SCRIPT")"; rc_nojq=$?
if [ "$rc_nojq" = 11 ] && grep -q '^run: jq not installed' <<<"$out_nojq"; then
  echo "  ok: jq missing runs, exit 11 -> $out_nojq"
else
  echo "  FAIL: jq missing: exit $rc_nojq (want 11), output: $out_nojq"; FAILED=1
fi

# One verdict per workflow, first writer wins, failures included: the second job
# reads the first one's answer; another workflow (a rerun) asks again.
rm -rf "$TMP/cache"
check "workflow cache: first job asks" 10 '^skip: PR #20 is a draft$' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wf1 FAKE_BODY="[$(pr 20 true dev)]"
check "workflow cache: second job reuses, no API call" 10 'cached for this workflow' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wf1 FAKE_FAIL=1
[ -s "$TMP/curl.log" ] && { echo "  FAIL: cached answer still called the API"; FAILED=1; }
check "workflow cache: a rerun asks again" 0 '^run: PR #20 targets dev$' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wf2 FAKE_BODY="[$(pr 20 false dev)]"
check "workflow cache: a failure is kept" 11 '^run: GitHub API request failed' \
  CIRCLE_BRANCH=feat/y CIRCLE_WORKFLOW_ID=wf3 FAKE_FAIL=1
check "workflow cache: next job after a failure is unsure too, not skip" 11 '^run: GitHub API request failed.*cached' \
  CIRCLE_BRANCH=feat/y CIRCLE_WORKFLOW_ID=wf3 FAKE_BODY="[$(pr 51 true dev)]"
light "workflow cache: the light question after a failure is unsure too" 11 '^run: GitHub API request failed.*cached' \
  CIRCLE_BRANCH=feat/y CIRCLE_WORKFLOW_ID=wf3 FAKE_BODY="[$(pr 51 true dev)]"

# The race: two jobs read the cache (a miss) before either writes. The one that
# writes second must answer what the first wrote, and leave it in place.
race_file="$TMP/cache/wfrace--feat_x"
race_pre="printf 'skip: PR #50 is a draft\\nskip: PR #50 is a draft\\n' > '$race_file'"
check "workflow race: the loser answers the winner's heavy skip" 10 '^skip: PR #50 is a draft' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfrace FAKE_PRE="$race_pre" FAKE_BODY="[$(pr 50 false dev)]"
light "workflow race: the loser answers the winner's light skip" 10 '^skip: PR #50 is a draft' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfrace FAKE_BODY="[$(pr 50 false dev)]"
if [ "$(cat "$race_file")" != "$(printf 'skip: PR #50 is a draft\nskip: PR #50 is a draft')" ]; then
  echo "  FAIL: race: the cache was replaced: $(cat "$race_file")"; FAILED=1
fi

# A one-line file (before the second line existed) is a miss: the job asks and answers.
mkdir -p "$TMP/cache"; printf 'skip: old\n' > "$TMP/cache/wfold--feat_x"
check "workflow cache: a one-line file is a miss" 0 '^run: PR #52 targets dev$' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfold FAKE_BODY="[$(pr 52 false dev)]"

# `light`: the question of the jobs that run on every PR (build, fmt, clippy, ...).
# A draft and a branch with no PR halt them; a ready stacked PR still runs them.
echo "should-run-heavy.sh light"
light "light: draft PR to dev skips" 10 '^skip: PR #30 is a draft' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfd30 FAKE_BODY="[$(pr 30 true dev)]"
light "light: draft PR to a stack branch skips" 10 '^skip: PR #31 is a draft' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfd31 FAKE_BODY="[$(pr 31 true feat/base)]"
# Without a shared verdict, one light job could run (a failed lookup) while the
# next one halts: a light job halts only on the workflow's cached verdict.
light "light: draft with no workflow cache runs, unsure" 11 '^run: PR #33 is a draft, but no workflow cache' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 33 true dev)]"
check "heavy: draft with no workflow cache still skips" 10 '^skip: PR #33 is a draft' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 33 true dev)]"
light "light: ready PR to dev runs" 0 '^run: PR #32 is ready' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 32 false dev)]"
light "light: ready PR to a stack branch runs" 0 '^run: PR #33 is ready' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 33 false feat/base)]"
light "light: branch with no PR skips" 10 '^skip: no open PR' \
  CIRCLE_BRANCH=spike/x CIRCLE_WORKFLOW_ID=wfnopr FAKE_BODY='[]'
light "light: branch with no PR and no workflow cache runs, unsure" 11 '^run: no open PR for this branch, but no workflow cache' \
  CIRCLE_BRANCH=spike/x FAKE_BODY='[]'
light "light: full-ci label on a draft runs" 0 '^force: PR #34 has the full-ci label' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 34 true dev full-ci)]"
light "light: [full-ci] in the commit message on a draft runs, no API call" 0 '^force: \[full-ci\]' \
  CIRCLE_BRANCH=feat/x HEAVY_GATE_COMMIT_MSG=$'fix: y\n\n[full-ci]' FAKE_FAIL=1
light "light: two PRs from one branch, one ready: runs" 0 '^run: PR #36 is ready' \
  CIRCLE_BRANCH=feat/x FAKE_BODY="[$(pr 35 true dev),$(pr 36 false feat/base)]"
light "light: dev, nightly and tags run, no API call" 0 '^run: push to dev' CIRCLE_BRANCH=dev FAKE_FAIL=1
light "light: nightly (forced) runs" 0 '^force: HEAVY_GATE_FORCE' CIRCLE_BRANCH=feat/x HEAVY_GATE_FORCE=true FAKE_FAIL=1
light "light: API failure runs (exit 11: unsure)" 11 '^run: GitHub API request failed' CIRCLE_BRANCH=feat/x FAKE_FAIL=1
light "light: API garbage runs" 11 '^run: could not read' CIRCLE_BRANCH=feat/x FAKE_BODY='<html>'

# One lookup answers both questions: the heavy jobs and the light jobs of a workflow
# share the cache, whichever asks first.
rm -rf "$TMP/cache"
light "light cache: first job asks" 10 '^skip: PR #40 is a draft$' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfl1 FAKE_BODY="[$(pr 40 true dev)]"
check "light cache: a heavy job reuses it, no API call" 10 'cached for this workflow' \
  CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wfl1 FAKE_FAIL=1
[ -s "$TMP/curl.log" ] && { echo "  FAIL: heavy job after a light one called the API"; FAILED=1; }
light "light cache: a stacked ready PR: heavy skips, light runs, one request" 0 '^run: PR #41 is ready' \
  CIRCLE_BRANCH=feat/z CIRCLE_WORKFLOW_ID=wfl2 FAKE_BODY="[$(pr 41 false feat/base)]"
check "light cache: the heavy job of that workflow skips from the cache" 10 '^skip: PR #41 targets feat/base, not dev.*cached' \
  CIRCLE_BRANCH=feat/z CIRCLE_WORKFLOW_ID=wfl2 FAKE_FAIL=1
[ -s "$TMP/curl.log" ] && { echo "  FAIL: cached heavy answer called the API"; FAILED=1; }

# The full-ci decision goes to HEAVY_GATE_EXPORT ($BASH_ENV in CI), so the path
# gate in the next step honours it too. Only an override writes it, cached or not.
# exported <name> <expected CI_FULL_CI value, empty: none>
exported() {
  local got=""
  # shellcheck disable=SC2016 # expanded by the inner shell
  [ -s "$TMP/env" ] && got="$(env -i bash -c '. "$1"; printf %s "${CI_FULL_CI:-}"' _ "$TMP/env")"
  if [ "$got" = "$2" ]; then echo "  ok: $1 -> CI_FULL_CI='$got'"
  else echo "  FAIL: $1: CI_FULL_CI='$got' (want '$2'), file: $(cat "$TMP/env" 2>/dev/null)"; FAILED=1; fi
  : > "$TMP/env"
}
: > "$TMP/env"
check "export: full-ci label" 0 '^force: PR #21 has the full-ci label' CIRCLE_BRANCH=feat/x \
  HEAVY_GATE_EXPORT="$TMP/env" FAKE_BODY="[$(pr 21 false dev full-ci)]"
exported "full-ci label exported" "PR #21 has the full-ci label"
check "export: [full-ci] in the commit message" 0 '^force: \[full-ci\]' CIRCLE_BRANCH=feat/x \
  HEAVY_GATE_EXPORT="$TMP/env" HEAVY_GATE_COMMIT_MSG=$'fix: y\n\n[full-ci]'
exported "[full-ci] message exported" "[full-ci] in the commit message"
check "export: nightly force" 0 '^force: HEAVY_GATE_FORCE' CIRCLE_BRANCH=feat/x \
  HEAVY_GATE_EXPORT="$TMP/env" HEAVY_GATE_FORCE=true
exported "nightly force exported" "HEAVY_GATE_FORCE=true"
check "export: a plain PR to dev" 0 '^run: PR #22 targets dev' CIRCLE_BRANCH=feat/x \
  HEAVY_GATE_EXPORT="$TMP/env" FAKE_BODY="[$(pr 22 false dev)]"
exported "a plain PR to dev exports nothing" ""
rm -rf "$TMP/cache"
check "export: label, first job" 0 'full-ci label' CIRCLE_BRANCH=feat/x CIRCLE_WORKFLOW_ID=wf9 \
  HEAVY_GATE_EXPORT="$TMP/env" FAKE_BODY="[$(pr 23 true feat/base full-ci)]"
exported "label exported by the first job" "PR #23 has the full-ci label"
check "export: label, second job from the cache" 0 '^force: PR #23 has the full-ci label .cached for this workflow.$' CIRCLE_BRANCH=feat/x \
  CIRCLE_WORKFLOW_ID=wf9 HEAVY_GATE_EXPORT="$TMP/env" FAKE_FAIL=1
exported "label exported from the cache" "PR #23 has the full-ci label"

if [ "$FAILED" != 0 ]; then
  echo "FAILED"
  exit 1
fi
echo "all passed"
