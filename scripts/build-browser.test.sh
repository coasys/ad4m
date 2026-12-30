#!/usr/bin/env bash
# Tests for scripts/build-browser.sh and scripts/check-browser-build.sh: the argument checks, the pin
# check, the universe it gives the browser, what it copies, and the universe checks of each target
# against fixture folders. No network, no browser build: the browser is a fixture whose release.sh
# writes what the real one would, and pnpm is a stand-in that does nothing.
# Run: bash scripts/build-browser.test.sh

set -uo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
FAILED=0
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

fail() {
  echo "  FAIL: $*"
  FAILED=1
}
ok() { echo "  ok: $*"; }

# expect_fail <name> <message regex> <command...>
expect_fail() {
  local name="$1" want="$2" out
  shift 2
  if out="$("$@" 2>&1)"; then
    fail "$name: passed, but should fail"
  elif grep -qE "$want" <<<"$out"; then
    ok "$name"
  else
    fail "$name: failed with '$out', want /$want/"
  fi
}
expect_pass() {
  local name="$1" out
  shift
  if out="$("$@" 2>&1)"; then ok "$name"; else fail "$name: $out"; fi
}

# ── a copy of the scripts the build uses, with a root of its own: browser.ref and the universe are
# the fixture's
root="$TMP/root"
mkdir -p "$root/scripts" "$root/seeds" "$TMP/bin"
cp "$here/build-browser.sh" "$here/fetch-browser.sh" "$here/check-browser-build.sh" "$here/find-packaged-executor.sh" "$here/universe-seed.cjs" "$root/scripts/"
cp "$here"/../seeds/*.json "$root/seeds/"
echo development >"$root/seeds/default-universe.txt"
echo '{"name":"fixture","version":"1.2.3"}' >"$root/package.json"
touch "$root/pnpm-lock.yaml"
printf '#!/bin/sh\nexit 0\n' >"$TMP/bin/pnpm"
chmod +x "$TMP/bin/pnpm"
# The wasm-bindgen CLI at the version of the fixture's Cargo.lock.
printf '#!/bin/sh\necho "wasm-bindgen 0.2.127"\n' >"$TMP/bin/wasm-bindgen"
chmod +x "$TMP/bin/wasm-bindgen"
export PATH="$TMP/bin:$PATH"

# An executor of a universe: all three seeds compiled in, and the default marker of the universe.
fake_executor() {
  node -e '
    const u = require(process.argv[1] + "/scripts/universe-seed.cjs")
    const fs = require("fs")
    const seeds = ["development", "staging", "production"].map((n) => u.seedText(JSON.parse(fs.readFileSync(`${process.argv[1]}/seeds/${n}.json`, "utf8"))))
    fs.writeFileSync(process.argv[3], seeds.join("\0") + `\0${u.DEFAULT_MARKER}${process.argv[2]}\0`)
  ' "$root" "$1" "$2"
}
# production needs a sealed seed: use the checked-in seeds as they are, and test development and staging.

# ── the fixture browser: a git repo whose release.sh writes what the real one would
make_browser() {
  local dir="$1"
  mkdir -p "$dir/web" "$dir/scripts"
  echo '{"packageManager":"pnpm@10.18.3"}' >"$dir/web/package.json"
  printf '[[package]]\nname = "wasm-bindgen"\nversion = "0.2.127"\n' >"$dir/Cargo.lock"
  cat >"$dir/scripts/release.sh" <<'E'
#!/usr/bin/env bash
set -euo pipefail
echo "$COASYS_UNIVERSE|$AD4M_DIR|$VERSION|${AD4M_EXECUTOR:-}|${AD4M_CUSTODY:-}|$1" >"$PWD/release.env"
bash -c 'wasm-bindgen --version' >"$PWD/bindgen.txt"
case "$COASYS_UNIVERSE" in development) site=dev.coasys.id ;; staging) site=staging.coasys.id ;; *) site=coasys.id ;; esac
site="${FIXTURE_SITE:-$site}"
mkdir -p "out/$1"
case "$1" in
  web)
    echo "<script>var t=[{connect:\`dev.coasys.id\`},{connect:\`staging.coasys.id\`},{connect:\`coasys.id\`}],h=\`$site\`</script>" >out/web/index.html
    echo '/*' >out/web/_headers
    echo '/* /index.html 200' >out/web/_redirects
    ;;
  *) echo built >"out/$1/file" ;;
esac
E
  chmod +x "$dir/scripts/release.sh"
  git -C "$dir" init -q
  git -C "$dir" -c user.name=t -c user.email=t@t add -A
  git -C "$dir" -c user.name=t -c user.email=t@t commit -qm fixture
}
browser="$TMP/browser"
make_browser "$browser"
head="$(git -C "$browser" rev-parse HEAD)"
echo "$head" >"$root/browser.ref"
build() { (cd "$TMP" && env -u COASYS_UNIVERSE BROWSER_DIR="$browser" CI= "$root/scripts/build-browser.sh" "$@"); }

echo "arguments"
expect_fail "no target" "usage: build-browser.sh" build
expect_fail "an unknown target" "usage: build-browser.sh" build android
expect_fail "a target with no checks" "usage: build-browser.sh" build electron-windows
if [ "$(uname -s)" = Linux ]; then
  expect_fail "electron-mac off macOS" "electron-mac builds on macOS" build electron-mac
fi

echo "the pin"
echo "not-a-commit" >"$root/browser.ref"
expect_fail "browser.ref without a commit" "does not hold a commit hash" build web
echo "$head" >"$root/browser.ref"
other="$TMP/other"
make_browser "$other"
echo "x" >"$other/web/more"
git -C "$other" add -A
git -C "$other" -c user.name=t -c user.email=t@t commit -qm second
expect_pass "a checkout at another commit builds with a warning" bash -c "set -o pipefail && cd '$TMP' && env -u COASYS_UNIVERSE CI= BROWSER_DIR='$other' '$root/scripts/build-browser.sh' web 2>&1 | grep 'warning: .* pins $head' >/dev/null"
expect_fail "a checkout at another commit fails in CI" "but browser.ref pins" bash -c "cd '$TMP' && env -u COASYS_UNIVERSE CI=true BROWSER_DIR='$other' '$root/scripts/build-browser.sh' web"

echo "the folder of the checkout"
# The default folder is outside this checkout, keyed by the pin, and filled with a clone of it.
cache="$TMP/cache"
expect_pass "the default folder is a clone of the pin in the cache" bash -c "cd '$TMP' && env -u COASYS_UNIVERSE -u BROWSER_DIR CI= XDG_CACHE_HOME='$cache' BROWSER_REPO='file://$browser' '$root/scripts/build-browser.sh' web && [ \"\$(git -C '$cache/coasys-browser/$head' rev-parse HEAD)\" = '$head' ] && [ -f '$root/target/browser/web/index.html' ] && [ ! -e '$root/browser' ]"
expect_fail "a BROWSER_DIR inside the checkout" "is inside this checkout" bash -c "cd '$TMP' && env -u COASYS_UNIVERSE CI= BROWSER_DIR='$root/browser' '$root/scripts/build-browser.sh' web"
expect_fail "a relative BROWSER_DIR inside the checkout" "is inside this checkout" bash -c "cd '$root' && env -u COASYS_UNIVERSE CI= BROWSER_DIR=sub/browser '$root/scripts/build-browser.sh' web"
[ ! -e "$root/browser" ] && [ ! -e "$root/sub" ] && ok "nothing was cloned inside the checkout" || fail "a folder was made inside the checkout"

echo "the universe"
expect_fail "a COASYS_UNIVERSE that is not the seed's" "a build has the universe of its seed" bash -c "cd '$TMP' && COASYS_UNIVERSE=staging CI= BROWSER_DIR='$browser' '$root/scripts/build-browser.sh' web"
echo staging >"$root/seeds/default-universe.txt"
expect_fail "a browser that builds the development page for a staging seed" "does not select staging.coasys.id" bash -c "cd '$TMP' && env -u COASYS_UNIVERSE CI= FIXTURE_SITE=dev.coasys.id BROWSER_DIR='$browser' '$root/scripts/build-browser.sh' web"
expect_pass "a browser that builds the staging page for a staging seed" bash -c "cd '$TMP' && env -u COASYS_UNIVERSE CI= BROWSER_DIR='$browser' '$root/scripts/build-browser.sh' web"
echo development >"$root/seeds/default-universe.txt"

echo "a web build"
rm -rf "$root/target"
if out="$(build web 2>&1)"; then
  [ -f "$root/target/browser/web/index.html" ] && [ -f "$root/target/browser/web/_headers" ] && [ -f "$root/target/browser/web/_redirects" ] &&
    ok "web goes to target/browser/web with _headers and _redirects" || fail "web: files are not in target/browser/web"
  env="$(cat "$browser/release.env")"
  [ "$env" = "development|$root|1.2.3|||web" ] && ok "the browser got the universe, AD4M_DIR and VERSION" || fail "release.sh saw '$env'"
else
  fail "web build: $out"
fi

echo "the wasm-bindgen CLI"
[ "$(cat "$browser/bindgen.txt")" = "wasm-bindgen 0.2.127" ] && ok "a CLI on PATH at the version of Cargo.lock is used" || fail "release.sh saw '$(cat "$browser/bindgen.txt")'"
# A CLI on PATH at another version: the build takes the pinned one from the cache.
mkdir -p "$TMP/old-bin" "$TMP/xdg/wasm-bindgen-0.2.127"
printf '#!/bin/sh\necho "wasm-bindgen 0.2.118"\n' >"$TMP/old-bin/wasm-bindgen"
printf '#!/bin/sh\necho "wasm-bindgen 0.2.127 (cached)"\n' >"$TMP/xdg/wasm-bindgen-0.2.127/wasm-bindgen"
chmod +x "$TMP/old-bin/wasm-bindgen" "$TMP/xdg/wasm-bindgen-0.2.127/wasm-bindgen"
# A BASH_ENV that puts the old CLI first again, as CircleCI's does, in each bash the build starts.
echo "export PATH=\"$TMP/old-bin:\$PATH\"" >"$TMP/bash_env"
if out="$(cd "$TMP" && env -u COASYS_UNIVERSE CI= PATH="$TMP/old-bin:$PATH" BASH_ENV="$TMP/bash_env" XDG_CACHE_HOME="$TMP/xdg" BROWSER_DIR="$browser" "$root/scripts/build-browser.sh" web 2>&1)"; then
  [ "$(cat "$browser/bindgen.txt")" = "wasm-bindgen 0.2.127 (cached)" ] && ok "a CLI at another version gives way to the cached release, also under a BASH_ENV" || fail "release.sh saw '$(cat "$browser/bindgen.txt")'"
else
  fail "web build with an old CLI: $out"
fi
nolock="$TMP/nolock"
make_browser "$nolock"
git -C "$nolock" rm -q Cargo.lock
git -C "$nolock" -c user.name=t -c user.email=t@t commit -qm "no lock"
expect_fail "a browser whose Cargo.lock names no wasm-bindgen" "names no wasm-bindgen" bash -c "cd '$TMP' && env -u COASYS_UNIVERSE CI= BROWSER_DIR='$nolock' '$root/scripts/build-browser.sh' web"

echo "an electron build checks the executor first"
if [ "$(uname -s)" = Linux ]; then
  expect_fail "no executor" "no executor at" build electron-linux
  fake_executor staging "$TMP/exec-staging"
  expect_fail "an executor of another universe" "is not a development build" bash -c "cd '$TMP' && env -u COASYS_UNIVERSE CI= BROWSER_DIR='$browser' AD4M_EXECUTOR='$TMP/exec-staging' '$root/scripts/build-browser.sh' electron-linux"
fi

echo "the universe checks"
check="$root/scripts/check-browser-build.sh"

web_fixture() { # <dir> <selected site> [other selected sites...]: the table of the three universes, as every build holds it
  local dir="$1" site="$2"
  shift 2
  mkdir -p "$dir"
  {
    echo "<script>var t=[{connect:\`dev.coasys.id\`},{connect:\`staging.coasys.id\`},{connect:\`coasys.id\`}], did='https://coasys.id/ns', h=\`$site\`"
    for s in "$@"; do echo "var x=\`$s\`"; done
    echo "</script>"
  } >"$dir/index.html"
  echo '/*' >"$dir/_headers"
  echo '/* /index.html 200' >"$dir/_redirects"
}
web_fixture "$TMP/w-dev" dev.coasys.id
expect_pass "a development page names dev.coasys.id" "$check" web development "$TMP/w-dev"
expect_fail "a staging build with the development page" "does not select staging.coasys.id" "$check" web staging "$TMP/w-dev"
web_fixture "$TMP/w-mixed" staging.coasys.id dev.coasys.id
expect_fail "a staging page that also selects the development site" "selects dev.coasys.id" "$check" web staging "$TMP/w-mixed"
web_fixture "$TMP/w-prod" coasys.id
expect_pass "a production page names coasys.id" "$check" web production "$TMP/w-prod"
web_fixture "$TMP/w-prod-dev" coasys.id dev.coasys.id
expect_fail "a production page that also selects the development site" "selects dev.coasys.id" "$check" web production "$TMP/w-prod-dev"
web_fixture "$TMP/w-nohost" staging.coasys.id
rm "$TMP/w-nohost/_redirects"
expect_fail "a page without _redirects" "has no _redirects" "$check" web staging "$TMP/w-nohost"
expect_fail "an unknown universe" "unknown universe" "$check" web testnet "$TMP/w-dev"
expect_fail "an unknown target" "no checks for the target" "$check" electron-beos development "$TMP/w-dev"

# the AppImage: a script that unpacks itself the way an AppImage does
appimage() { # <dir> <universe> <product> <app id> <executor universe>
  local dir="$1" tree="$TMP/tree-$RANDOM"
  mkdir -p "$dir" "$tree/squashfs-root/resources"
  printf '[Desktop Entry]\nName=%s\nExec=app\n' "$3" >"$tree/squashfs-root/app.desktop"
  echo "{\"desktopName\":\"$4.desktop\"}" >"$tree/squashfs-root/resources/app.asar"
  fake_executor "$5" "$tree/squashfs-root/resources/ad4m-executor"
  printf '#!/bin/sh\n[ "$1" = --appimage-extract ] && cp -R "%s/squashfs-root" .\n' "$tree" >"$dir/Coasys.AppImage"
  chmod +x "$dir/Coasys.AppImage"
}
if [ "$(uname -s)" = Linux ]; then
  appimage "$TMP/l-dev" development "Coasys Dev" org.coasys.app.dev development
  expect_pass "a development AppImage" "$check" electron-linux development "$TMP/l-dev"
  expect_fail "a staging build holding the development AppImage" "is not named Coasys Staging" "$check" electron-linux staging "$TMP/l-dev"
  appimage "$TMP/l-id" development "Coasys Dev" org.coasys.app.staging development
  expect_fail "an AppImage with another app id" "does not name the app org.coasys.app.dev" "$check" electron-linux development "$TMP/l-id"
  appimage "$TMP/l-exec" development "Coasys Dev" org.coasys.app.dev staging
  expect_fail "an AppImage holding another universe's executor" "is not a development build" "$check" electron-linux development "$TMP/l-exec"
  appimage "$TMP/l-prefix" production "Coasys" org.coasys.app.dev development
  expect_fail "the production id is not found in the development id" "does not name the app org.coasys.app of the production" "$check" electron-linux production "$TMP/l-prefix"
  mkdir "$TMP/l-none"
  expect_fail "no AppImage" "no Coasys.AppImage" "$check" electron-linux development "$TMP/l-none"
fi

# the mac app, in Coasys.zip
macapp() { # <dir> <app name> <bundle id> <executor universe>
  local dir="$1" tree="$TMP/mac-$RANDOM"
  mkdir -p "$dir" "$tree/$2.app/Contents/Resources"
  printf '<plist><dict>\n<key>CFBundleIdentifier</key>\n<string>%s</string>\n</dict></plist>\n' "$3" >"$tree/$2.app/Contents/Info.plist"
  fake_executor "$4" "$tree/$2.app/Contents/Resources/ad4m-executor"
  (cd "$tree" && python3 -I -m zipfile -c "$dir/Coasys.zip" "$2.app") >/dev/null
  echo dmg >"$dir/Coasys.dmg"
}
macapp "$TMP/m-stg" "Coasys Staging" org.coasys.app.staging staging
expect_pass "a staging mac app" "$check" electron-mac staging "$TMP/m-stg"
expect_fail "a development build holding the staging app" "not Coasys Dev.app" "$check" electron-mac development "$TMP/m-stg"
macapp "$TMP/m-id" "Coasys Staging" org.coasys.app staging
expect_fail "a mac app with another bundle id" "has the bundle id 'org.coasys.app', not org.coasys.app.staging" "$check" electron-mac staging "$TMP/m-id"
macapp "$TMP/m-exec" "Coasys Staging" org.coasys.app.staging development
expect_fail "a mac app holding another universe's executor" "is not a staging build" "$check" electron-mac staging "$TMP/m-exec"
rm "$TMP/m-stg/Coasys.dmg"
expect_fail "a mac build without the dmg" "no Coasys.dmg" "$check" electron-mac staging "$TMP/m-stg"

if [ "$FAILED" = 0 ]; then echo "build-browser tests: passed"; else echo "build-browser tests: FAILED"; fi
exit "$FAILED"
