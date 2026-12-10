#!/usr/bin/env bash
# Tests for .circleci/scripts/paths-changed.sh and the real skip list,
# .circleci/sfu-e2e-skip-paths: every entry matches a tracked file, and none
# matches a file that tests/js/tests/sfu-e2e.test.ts imports (its relative-import
# closure). Scratch git repos (a bare one is `origin`), no network, no
# node_modules. About 10 seconds.
# Run: bash .circleci/scripts/paths-changed.test.sh

set -uo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
SCRIPT="$HERE/paths-changed.sh"
HEAVY="$HERE/should-run-heavy.sh"
CONFIG="$HERE/../config.yml"
ROOT="$(cd "$HERE/../.." && pwd)"
LIST="$ROOT/.circleci/sfu-e2e-skip-paths"
FAILED=0
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

fail() { echo "  FAIL: $*"; FAILED=1; }

# paths-changed.sh bounds its fetch with GNU `timeout` (not on stock macOS).
if ! command -v timeout >/dev/null 2>&1; then
  echo "FAIL: GNU timeout is not installed (macOS: brew install coreutils); paths-changed.sh needs it"
  exit 1
fi

# The list's entries, as paths-changed.sh reads them.
SKIP=()
while IFS= read -r entry; do SKIP+=("$entry"); done < <(grep -vE '^(#|$)' "$LIST")

echo "paths-changed.sh"
if [ "${#SKIP[@]}" -lt 10 ]; then
  fail "read ${#SKIP[@]} entries from $LIST (want the job's list): ${SKIP[*]}"
else
  echo "  ok: ${#SKIP[@]} entries in sfu-e2e-skip-paths"
fi
# The job must hand that list to the script.
grep -qF 'skip_list: .circleci/sfu-e2e-skip-paths' "$CONFIG" \
  || fail "config.yml does not give integration-tests-sfu-e2e the list .circleci/sfu-e2e-skip-paths"
grep -qF 'bash .circleci/scripts/paths-changed.sh "<< parameters.skip_list >>"' "$CONFIG" \
  || fail "config.yml does not pass << parameters.skip_list >> to paths-changed.sh"

# Every entry matches at least one tracked file (a "!" entry: what it puts back).
TRACKED="$(git -C "$ROOT" ls-files)" || { fail "git ls-files failed in $ROOT"; TRACKED=""; }
unmatched=()
for p in "${SKIP[@]}"; do
  printf '%s\n' "${p#!}" > "$TMP/one-entry"
  [ -n "$(bash "$SCRIPT" --skipped "$TMP/one-entry" <<<"$TRACKED")" ] || unmatched+=("$p")
done
if [ "${#unmatched[@]}" -gt 0 ]; then fail "entries that match no tracked file: ${unmatched[*]}"
else echo "  ok: every entry matches a tracked file"; fi

# The relative-import closure of the suite: every file it reaches through
# `from "./..."`, `import("../...")`, `require("./...")` and `import "./..."`,
# repo-relative. A .js specifier resolves to the .ts file beside it, as tsc does.
# norm <path>: the path without . and .. segments.
norm() {
  local part out=()
  local IFS=/
  for part in $1; do
    case "$part" in
      "" | .) ;;
      ..) [ "${#out[@]}" -gt 0 ] && unset 'out[-1]' ;;
      *) out+=("$part") ;;
    esac
  done
  echo "${out[*]}"
}
# resolve <importing file> <specifier>: the file it names, or nothing.
resolve() {
  local p c
  p="$(norm "${1%/*}/$2")"
  case "$p" in
    *.js) set -- "${p%.js}.ts" "$p" ;;
    *.*) set -- "$p" ;;
    *) set -- "$p.ts" "$p.js" "$p/index.ts" "$p/index.js" ;;
  esac
  for c in "$@"; do [ -f "$ROOT/$c" ] && { echo "$c"; return; }; done
}
# closure <entry file>: prints the closure, one file per line; fails on an import
# it cannot resolve.
closure() {
  local queue=("$1") f spec r rc=0
  local -A seen=(["$1"]=1)
  while [ "${#queue[@]}" -gt 0 ]; do
    f="${queue[0]}"
    queue=("${queue[@]:1}")
    echo "$f"
    case "$f" in *.ts | *.js | *.mjs | *.cjs | *.tsx) ;; *) continue ;; esac
    while IFS= read -r spec; do
      r="$(resolve "$f" "$spec")"
      if [ -z "$r" ]; then echo "unresolved: $f imports $spec" >&2; rc=1; continue; fi
      [ -n "${seen[$r]:-}" ] && continue
      seen["$r"]=1
      queue+=("$r")
    done < <(grep -oE "(from|import|require)[[:space:]]*\(?[[:space:]]*[\"'][.][.]?/[^\"']+[\"']" "$ROOT/$f" \
      | grep -oE "[\"'][.][.]?/[^\"']+" | cut -c2-)
  done
  return "$rc"
}
CLOSURE="$(closure tests/js/tests/sfu-e2e.test.ts)" || fail "the suite's import closure has unresolved imports (above)"
n_closure="$(wc -l <<<"$CLOSURE")"
# The closure must reach through the harness into the helpers it needs.
for f in tests/js/helpers/sfu/harness.ts tests/js/helpers/sfu/executor.ts tests/js/helpers/ports.ts tests/js/utils/utils.ts; do
  grep -qxF "$f" <<<"$CLOSURE" || fail "the closure ($n_closure files) misses $f"
done
# closure_skipped <list>: the closure files that list skips.
closure_skipped() { bash "$SCRIPT" --skipped "$1" <<<"$CLOSURE"; }
hit="$(closure_skipped "$LIST")"
if [ -n "$hit" ]; then fail "the skip list skips files the suite imports: $(tr '\n' ' ' <<<"$hit")"
else echo "  ok: no entry matches a file of the suite's import closure ($n_closure files)"; fi
# The check catches an entry that does: a copy of the list with a helper on it.
cp "$LIST" "$TMP/list-with-harness"
echo tests/js/helpers/sfu/harness.ts >> "$TMP/list-with-harness"
hit="$(closure_skipped "$TMP/list-with-harness")"
if grep -qxF tests/js/helpers/sfu/harness.ts <<<"$hit"; then echo "  ok: a list that skips tests/js/helpers/sfu/harness.ts is caught"
else fail "a list that skips tests/js/helpers/sfu/harness.ts: caught '$hit'"; fi

# --skipped needs a readable list.
bash "$SCRIPT" --skipped "$TMP/no-such-list" </dev/null >/dev/null 2>&1; rc=$?
if [ "$rc" = 2 ]; then echo "  ok: --skipped without a readable list exits 2"
else fail "--skipped without a readable list: exit $rc"; fi

G=(git -c user.name=t -c user.email=t@example.org -c commit.gpgsign=false -c init.defaultBranch=dev)

# origin: a bare repository with dev. repo: a clone, on PR branches.
"${G[@]}" init -q --object-format=sha1 --bare "$TMP/origin.git"
"${G[@]}" clone -q "$TMP/origin.git" "$TMP/repo" 2>/dev/null
cd "$TMP/repo" || exit 1
mkdir -p rust-executor/src/sfu docs
echo 'mod room;' > rust-executor/src/sfu/mod.rs
echo 'page' > docs/index.md
"${G[@]}" add -A
"${G[@]}" commit -qm "feat: first"
"${G[@]}" push -q origin dev 2>/dev/null

# change <path> <text> <message>: a new commit that changes one file.
change() {
  mkdir -p "$(dirname "$1")"
  echo "$2" >> "$1"
  "${G[@]}" add -A
  "${G[@]}" commit -qm "$3"
}

# check <name> <expected exit> <expected output pattern> [VAR=value ...]
# Runs the script with the job's skip list (or $CHECK_LIST) in a clean environment.
check() {
  local name="$1" want_rc="$2" want_out="$3"
  shift 3
  local out rc=0
  out="$(env -i PATH="$PATH" HOME="$TMP" \
    "$@" bash "$SCRIPT" "${CHECK_LIST-$LIST}" 2>&1)" || rc=$?
  if [ "$rc" != "$want_rc" ] || ! grep -qE "$want_out" <<<"$out"; then
    fail "$name: exit $rc (want $want_rc), output: $out"
  else
    echo "  ok: $name -> $(head -1 <<<"$out")"
  fi
}

# pr <want: run|skip> <path>...: a fresh PR branch off dev that changes exactly
# these files, checked against the job's skip list.
pr() {
  local want="$1" f
  shift
  "${G[@]}" checkout -q -B case dev
  for f in "$@"; do change "$f" "x" "change $f"; done
  if [ "$want" = run ]; then
    check "runs: $*" 0 '^run: ' CIRCLE_BRANCH=case
  else
    check "skips: $*" 10 '^skip: ' CIRCLE_BRANCH=case
  fi
}

# Branches and overrides, before any diff is read.
check "push to dev runs" 0 '^run: push to dev' CIRCLE_BRANCH=dev
check "push to staging runs" 0 '^run: push to staging' CIRCLE_BRANCH=staging
check "push to main runs" 0 '^run: push to main' CIRCLE_BRANCH=main
check "tag runs" 0 '^run: tag v1' CIRCLE_TAG=v1
check "no branch runs" 0 '^run: no CIRCLE_BRANCH'
check "heavy_gate's full-ci decision (CI_FULL_CI) runs" 0 '^run: full-ci: PR #7 has the full-ci label' \
  CIRCLE_BRANCH=feat/x CI_FULL_CI='PR #7 has the full-ci label'

# Every entry of the list skips on its own (one sample file per entry).
for p in "${SKIP[@]}"; do
  case "$p" in
    '!'*) continue ;;
    */) f="${p}sample.txt" ;;
    *) f="${p//\*/sample}" ;;
  esac
  pr skip "$f"
done

# Lal's review of round 1: changes that alter the suite's behaviour must run it.
# The executor, the SDK, the Rust build inputs, the test harness.
for f in rust-executor/src/lib.rs rust-executor/src/api/ws_handler.rs \
  rust-executor/src/api/events_ws.rs rust-executor/src/events.rs rust-executor/src/pubsub.rs \
  rust-executor/src/config.rs rust-executor/src/agent/mod.rs core/src/apiClient.ts \
  Cargo.toml Cargo.lock rust-toolchain.toml .cargo/config.toml rust-executor/Cargo.toml \
  ad4m-hash-chain/src/lib.rs ad4m-identity-core/src/lib.rs ad4m-ldk/rust/src/lib.rs rust-client/src/lib.rs \
  cli/src/ad4m_executor.rs tests/js/utils/utils.ts tests/js/helpers/ports.ts \
  tests/js/scripts/prepareTestDirectory.sh pnpm-lock.yaml; do
  pr run "$f"
done
# The SFU, its suite and CI itself.
for f in rust-executor/src/sfu/mod.rs rust-executor/src/api/sfu_ws.rs core/src/neighbourhood/SfuManager.ts \
  tests/js/tests/sfu-e2e.test.ts tests/js/helpers/sfu/harness.ts tests/js/package.json \
  .circleci/config.yml .circleci/scripts/paths-changed.sh; do
  pr run "$f"
done
# Files inside a skipped directory that the build still reads: workspace and
# crate manifests (they change what pnpm install and cargo resolve), the
# executor's embedded files and Markdown below the top level (the executor
# include_str!s rust-executor/src/mcp/docs/*.md).
for f in ui/package.json ui/src-tauri/Cargo.toml ui/src-tauri/build.rs docs-src/package.json \
  ad4m-hooks/react/package.json ai-wind-tunnel/recommendations.json \
  rust-executor/src/mcp/docs/overview.md bootstrap-languages/agent-language/index.ts \
  dapp/src/main.ts link-server/src/index.ts connect/src/core.ts; do
  pr run "$f"
done
# Unknown and new paths run.
pr run brand-new-dir/thing.rs
pr run tests/js/new-helper.ts
pr run tests/js/sdna/subject.pl
# Several skipped files together still skip; one other file among them runs.
pr skip README.md docs/index.md ui/src/App.tsx tests/js/tests/mcp-http.test.ts .github/workflows/x.yml
pr run README.md docs/index.md tests/js/tests/mcp-http.test.ts rust-executor/src/pubsub.rs
# A file moved from SFU code into docs/: the deletion counts (no rename detection).
"${G[@]}" checkout -q -B case dev
"${G[@]}" mv rust-executor/src/sfu/mod.rs docs/sfu-mod.rs
"${G[@]}" commit -qm "move"
check "a move out of SFU code into docs/ runs" 0 '^run: .*rust-executor/src/sfu/mod.rs' CIRCLE_BRANCH=case

# The full-ci label, decided once by heavy_gate: a labelled PR that touches only
# skipped paths runs. heavy_gate (should-run-heavy.sh) writes its decision to
# $BASH_ENV; the next step (this script) reads it from there.
mkdir -p "$TMP/bin"
cat > "$TMP/bin/curl" <<'EOF'
#!/usr/bin/env bash
printf '%s' "$FAKE_BODY"
EOF
chmod +x "$TMP/bin/curl"
"${G[@]}" checkout -q -B labelled dev
change docs/index.md "label" "docs: labelled"
: > "$TMP/bash_env"
for label in "" full-ci; do
  : > "$TMP/bash_env"
  labels='[]'
  [ -n "$label" ] && labels="[{\"name\":\"$label\"}]"
  body="[{\"number\":7,\"state\":\"open\",\"draft\":false,\"base\":{\"ref\":\"dev\"},\"labels\":$labels}]"
  env -i PATH="$TMP/bin:$PATH" HOME="$TMP" CIRCLE_BRANCH=labelled HEAVY_GATE_COMMIT_MSG="docs: x" \
    HEAVY_GATE_CACHE_DIR="$TMP/cache" HEAVY_GATE_EXPORT="$TMP/bash_env" FAKE_BODY="$body" \
    bash "$HEAVY" >/dev/null 2>&1
  out="$(env -i PATH="$PATH" HOME="$TMP" BASH_ENV="$TMP/bash_env" CIRCLE_BRANCH=labelled \
    bash "$SCRIPT" "$LIST" 2>&1)"; rc=$?
  if [ -n "$label" ]; then
    if [ "$rc" = 0 ] && grep -q '^run: full-ci: PR #7 has the full-ci label' <<<"$out"; then
      echo "  ok: full-ci-labelled PR touching only skipped paths runs -> $out"
    else fail "full-ci-labelled PR touching only skipped paths: exit $rc, output: $out"; fi
  else
    if [ "$rc" = 10 ]; then echo "  ok: the same PR without the label skips -> $(head -1 <<<"$out")"
    else fail "unlabelled docs-only PR: exit $rc, output: $out"; fi
  fi
done

# Only the PR's own changes count: dev moves on (SFU change on dev), the PR merges
# dev in, and the PR itself touches only skipped paths.
"${G[@]}" checkout -q -B feat/y dev
change docs/index.md "y" "docs: y"
"${G[@]}" checkout -q dev
change rust-executor/src/sfu/mod.rs "mod cascade;" "feat: sfu cascade on dev"
"${G[@]}" push -q origin dev 2>/dev/null
"${G[@]}" checkout -q feat/y
"${G[@]}" merge -q --no-edit dev 2>/dev/null
check "merge of dev that brings SFU changes, PR touches only docs: skips" 10 '^skip:' CIRCLE_BRANCH=feat/y
check "skip names the base it compared with" 10 'origin/dev' CIRCLE_BRANCH=feat/y

# A PR with no changes of its own (only merges of dev) skips.
"${G[@]}" checkout -q -B empty dev
check "no changes of its own skips" 10 '^skip: no changes' CIRCLE_BRANCH=empty

# The script fetches dev itself: a stale local origin/dev must not count dev's
# own changes as the PR's.
"${G[@]}" checkout -q dev
change docs/index.md "z" "docs: z"
"${G[@]}" checkout -q -b feat/z
change docs/index.md "z2" "docs: z2"
"${G[@]}" checkout -q dev
change rust-executor/src/sfu/mod.rs "mod pipe;" "feat: sfu pipe on dev"
"${G[@]}" push -q origin dev 2>/dev/null
"${G[@]}" update-ref refs/remotes/origin/dev HEAD~2
"${G[@]}" checkout -q feat/z
"${G[@]}" merge -q --no-edit dev 2>/dev/null
check "fetches dev before the diff" 10 '^skip:' CIRCLE_BRANCH=feat/z

# Fails open.
check "fetch failure runs" 0 '^run: could not fetch' CIRCLE_BRANCH=feat/z PATHS_GATE_REMOTE=nowhere
check "unknown base runs" 0 '^run: could not fetch' CIRCLE_BRANCH=feat/z PATHS_GATE_BASE=no-such-branch
"${G[@]}" checkout -q --orphan unrelated
"${G[@]}" rm -rqf . >/dev/null
echo x > x
"${G[@]}" add x
"${G[@]}" commit -qm "unrelated"
check "no merge base runs" 0 '^run: no merge base' CIRCLE_BRANCH=unrelated
CHECK_LIST="$TMP/no-such-list" check "an unreadable skip list runs" 0 '^run: cannot read the skip list' CIRCLE_BRANCH=feat/z
: > "$TMP/empty-list"
CHECK_LIST="$TMP/empty-list" check "an empty skip list runs" 0 '^run: cannot read the skip list .*or it is empty' CIRCLE_BRANCH=feat/z
CHECK_LIST="" check "no skip list argument runs" 0 '^run: cannot read the skip list' CIRCLE_BRANCH=feat/z
out="$(cd "$TMP" && env -i PATH="$PATH" HOME="$TMP" CIRCLE_BRANCH=feat/x bash "$SCRIPT" "$LIST" 2>&1)"; rc=$?
if [ "$rc" = 0 ] && grep -q '^run: could not fetch' <<<"$out"; then echo "  ok: outside a git repository runs -> $out"
else fail "outside a git repository: exit $rc, output: $out"; fi

# The docs-only list: should-run-heavy.sh halts every job of a PR whose changed
# files all match it.
echo "docs-only-paths"
DOCS="$ROOT/.circleci/docs-only-paths"
unmatched=()
while IFS= read -r p; do
  printf '%s\n' "${p#!}" > "$TMP/one-entry"
  [ -n "$(bash "$SCRIPT" --skipped "$TMP/one-entry" <<<"$TRACKED")" ] || unmatched+=("$p")
done < <(grep -vE '^(#|$)' "$DOCS")
if [ "${#unmatched[@]}" -gt 0 ]; then fail "docs-only-paths entries that match no tracked file: ${unmatched[*]}"
else echo "  ok: every docs-only-paths entry matches a tracked file"; fi
# No entry matches a file that code embeds: what an include_str! or include_bytes!
# names, on one line or across lines (relative to its .rs file, or to its crate
# in the concat!(env!("CARGO_MANIFEST_DIR"), "...") form), and what a
# readFileSync names (from the root, else from its file).
crate_of() {
  local d="${1%/*}"
  while [ "$d" != "$1" ] && [ ! -f "$ROOT/$d/Cargo.toml" ]; do
    case "$d" in */*) d="${d%/*}" ;; *) d="$1" ;; esac
  done
  printf '%s\n' "$d"
}
EMBEDDED="$(cd "$ROOT" && git grep -lE 'include_(str|bytes)!' -- '*.rs' \
  | xargs perl -0777 -ne 'print "$ARGV ", ($1 ? "crate" : "file"), " $2\n"
      while /include_(?:str|bytes)!\(\s*(concat!\(\s*env!\("CARGO_MANIFEST_DIR"\)\s*,\s*)?"([^"]+)"/g' \
  | while read -r f k p; do
      if [ "$k" = crate ]; then norm "$(crate_of "$f")/$p"; else norm "${f%/*}/$p"; fi
    done
  cd "$ROOT" && git grep -oE "readFileSync\([\"'][^\"']+[\"']" -- '*.js' '*.mjs' '*.cjs' '*.ts' \
  | sed -E "s/^([^:]*):readFileSync\([\"']([^\"']+)[\"']$/\1 \2/" \
  | while read -r f p; do if [ -f "$ROOT/$p" ]; then norm "$p"; else norm "${f%/*}/$p"; fi; done)"
for f in rust-executor/src/mcp/docs/overview.md docs-src/identity/did-scid-coasys-1.md \
  bootstrap-languages/agent-language/hc-dna/workdir/ad4m-agent-language.happ; do
  grep -qxF "$f" <<<"$EMBEDDED" || fail "the embedded files miss $f: $(head -5 <<<"$EMBEDDED")"
done
hit="$(bash "$SCRIPT" --skipped "$DOCS" <<<"$EMBEDDED")"
if [ -n "$hit" ]; then fail "docs-only-paths skips files that code embeds: $(tr '\n' ' ' <<<"$hit")"
else echo "  ok: no docs-only-paths entry matches one of the $(wc -l <<<"$EMBEDDED") files code embeds"; fi
grep -vxF '!rust-executor/src/*' "$DOCS" > "$TMP/docs-without-executor"
if grep -qxF rust-executor/src/mcp/docs/overview.md <(bash "$SCRIPT" --skipped "$TMP/docs-without-executor" <<<"$EMBEDDED"); then
  echo "  ok: a docs list without !rust-executor/src/* is caught"
else fail "a docs list without !rust-executor/src/* is not caught"; fi
# Docs alone skip; anything the build reads among them runs.
for f in README.md core/README.md mental-models/sync/index.md docs/index.html docs-src/pages/x.mdx LICENSE; do
  CHECK_LIST="$DOCS" pr skip "$f"
done
CHECK_LIST="$DOCS" pr skip README.md mental-models/sync/index.md docs-src/pages/x.mdx
for f in rust-executor/src/mcp/docs/overview.md rust-executor/src/AGENTS.md docs-src/package.json \
  docs-src/identity/did-scid-coasys-v1.jsonld docs-src/identity/did-scid-coasys-1.md core/src/index.ts; do
  CHECK_LIST="$DOCS" pr run "$f"
done
CHECK_LIST="$DOCS" pr run README.md core/src/index.ts

if [ "$FAILED" != 0 ]; then
  echo "FAILED"
  exit 1
fi
echo "all passed"
