#!/usr/bin/env bash
# Tests for scripts/browser-docs.sh and scripts/take-browser-docs.sh. The first writes the browser's documents at the pinned commit, and its
# check fails for a file of another commit, a file changed by hand, a checkout that is not the pin,
# and a browser that makes no documents. The second takes one plain text file of the pinned commit and
# refuses everything else. No network: the browser is a fixture repository.
# Run: bash scripts/browser-docs.test.sh
set -uo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
FAILED=0
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

expect() { # <name> <exit code> <message regex> <command...>
  local name="$1" want="$2" re="$3" out code
  shift 3
  out="$("$@" 2>&1)"
  code=$?
  if [ "$code" = "$want" ] && grep -qE "$re" <<<"$out"; then
    echo "  ok: $name"
  else
    echo "  FAIL: $name: exit $code with '$out', want $want and /$re/"
    FAILED=1
  fi
}

G=(git -c user.name=t -c user.email=t@example.org -c commit.gpgsign=false -C "$TMP/browser")
mkdir -p "$TMP/browser/web" "$TMP/browser/scripts"
git init -q "$TMP/browser"
"${G[@]}" config uploadpack.allowAnySHA1InWant true
echo '{}' >"$TMP/browser/web/package.json"
"${G[@]}" add -A && "${G[@]}" commit -qm "a browser that makes no documents"
bare="$("${G[@]}" rev-parse HEAD)"
cat >"$TMP/browser/scripts/agent-docs.mjs" <<'EOF'
import { execFileSync } from 'node:child_process'
import { writeFileSync } from 'node:fs'
const git = (...a) => execFileSync('git', a, { cwd: new URL('..', import.meta.url), encoding: 'utf8' }).trim()
writeFileSync(process.argv[2], `<!-- Made by scripts/agent-docs.mjs of coasys/coasys-browser@${git('rev-parse', 'HEAD')}${git('status', '--porcelain') ? '-changed' : ''}. Do not change it by hand. -->\n<!-- topic: views -->\n# Views\n`)
EOF
"${G[@]}" add -A && "${G[@]}" commit -qm "one that does"
first="$("${G[@]}" rev-parse HEAD)"
"${G[@]}" commit -q --allow-empty -m "the next one"
second="$("${G[@]}" rev-parse HEAD)"

root="$TMP/root"
docs="$root/rust-executor/src/mcp/docs/browser.md"
mkdir -p "$root/scripts" "$(dirname "$docs")"
cp "$here/browser-docs.sh" "$here/take-browser-docs.sh" "$here/fetch-browser.sh" "$root/scripts/"
export BROWSER_REPO="$TMP/browser"
run() { bash "$root/scripts/browser-docs.sh" "$@"; }

echo "$first" >"$root/browser.ref"
expect "writes the file" 0 "wrote rust-executor/src/mcp/docs/browser.md from coasys-browser@$first" run
expect "the file names the commit" 0 "coasys-browser@$first" cat "$docs"
expect "the check takes it" 0 "is what coasys-browser@$first says" run --check

echo "$second" >"$root/browser.ref"
expect "the check fails when the pin moved" 1 "run scripts/browser-docs.sh" run --check
expect "writes it again" 0 "@$second" run
echo "by hand" >>"$docs"
expect "the check fails for a change by hand" 1 "run scripts/browser-docs.sh" run --check

expect "a checkout at another commit is refused" 1 "is not the commit of browser.ref" \
  env BROWSER_DIR="$TMP/browser" bash -c "echo $first >'$root/browser.ref'; bash '$root/scripts/browser-docs.sh' --check"
echo "$second" >"$root/browser.ref"
expect "a checkout at the pin is taken" 0 "wrote" env BROWSER_DIR="$TMP/browser" bash "$root/scripts/browser-docs.sh"
touch "$TMP/browser/new-file"
expect "a checkout with changes is refused" 1 "without changes" env BROWSER_DIR="$TMP/browser" bash "$root/scripts/browser-docs.sh"

echo "$bare" >"$root/browser.ref"
expect "a browser without the script says what to do" 1 "has no scripts/agent-docs.mjs: move browser.ref" run --check
expect "an unknown argument is refused" 1 "usage" run --chek

# ── what another job made
echo "$second" >"$root/browser.ref"
made="$TMP/made"
line="<!-- Made by scripts/agent-docs.mjs of coasys/coasys-browser@$second. Do not change it by hand. -->"
fresh() {
  rm -rf "$made"
  mkdir "$made"
  printf '%s\n<!-- topic: views -->\n# Views … “new”\n' "${1:-$line}" >"$made/browser.md"
}
take() { bash "$root/scripts/take-browser-docs.sh" "$made"; }
refused() { # <name> <message regex>: and the file that is there stays
  echo "as it was" >"$docs"
  expect "$1" 1 "$2" take
  [ "$(cat "$docs")" = "as it was" ] || { echo "  FAIL: $1: the file was changed"; FAILED=1; }
}
fresh
expect "takes a file of the pinned commit" 0 "browser.md is from coasys-browser@$second" take
expect "and that is the file" 0 "" cmp "$made/browser.md" "$docs"
fresh "${line/$second/$first}"
refused "a file of another commit is refused" "does not name $second"
fresh "${line/$second/$second-changed}"
refused "a file of a changed checkout is refused" "does not name $second"
fresh
echo 'echo hi' >"$made/more.sh"
refused "a second file is refused" "one file and nothing else"
fresh
mv "$made/browser.md" "$made/other.md"
refused "a file of another name is refused" "no plain file browser.md"
fresh
mv "$made/browser.md" "$TMP/real.md"
ln -s "$TMP/real.md" "$made/browser.md"
refused "a link is refused" "no plain file browser.md"
fresh
head -c 262144 /dev/zero | tr '\0' 'a' >>"$made/browser.md"
refused "a file that is too large is refused" "262144 is the most"
fresh
printf '\033[2J' >>"$made/browser.md"
refused "control characters are refused" "control characters"
fresh
printf '\377\n' >>"$made/browser.md"
refused "what is not UTF-8 is refused" "not UTF-8"
rm -rf "$made"
mkdir "$made"
refused "an empty folder is refused" "one file and nothing else"

[ "$FAILED" = 0 ] && echo "all passed" || echo "FAILED"
exit "$FAILED"
