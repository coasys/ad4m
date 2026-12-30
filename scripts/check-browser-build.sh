#!/usr/bin/env bash
# Checks what scripts/build-browser.sh built against the universe it was built for. Fails when the
# build is another universe's.
#
#   scripts/check-browser-build.sh <target> <universe> <folder>
#
# <folder> is what the browser's scripts/release.sh left for the target (its out/<target>/).
#
#   web              the page selects the universe's identity site and no other universe's, and
#                    _headers and _redirects are in the folder
#   electron-linux   Coasys.AppImage: the product name and the app id of the universe, and the
#                    executor inside holds the universe's sealed seed
#   electron-mac     Coasys.dmg, and Coasys.zip: the app is named for the universe, has its bundle
#                    id, and the executor inside holds the universe's sealed seed
#
# The universe table is the one of the browser's release contract (coasys-browser scripts/release.sh):
#
#   universe     product         app id                        identity site
#   development  Coasys Dev      org.coasys.browser.dev        dev.coasys.id
#   staging      Coasys Staging  org.coasys.browser.staging    staging.coasys.id
#   production   Coasys          org.coasys.browser            coasys.id
#
# Tested by scripts/build-browser.test.sh.
set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
fail() {
  echo "check-browser-build: $*" >&2
  exit 1
}

target="${1:-}"
universe="${2:-}"
dir="${3:-}"
if [ -z "$target" ] || [ -z "$universe" ] || [ ! -d "$dir" ]; then
  fail "usage: check-browser-build.sh <target> <development|staging|production> <folder>"
fi

case "$universe" in
  development) product="Coasys Dev" app_id="org.coasys.browser.dev" site="dev.coasys.id" ;;
  staging) product="Coasys Staging" app_id="org.coasys.browser.staging" site="staging.coasys.id" ;;
  production) product="Coasys" app_id="org.coasys.browser" site="coasys.id" ;;
  *) fail "unknown universe '$universe'" ;;
esac
dir="$(cd "$dir" && pwd)"

scratch="$(mktemp -d)"
trap 'rm -rf "$scratch"' EXIT

check_executor() {
  local packaged
  packaged="$("$root/scripts/find-packaged-executor.sh" "$1")" || fail "no ad4m-executor in the packaged app"
  node "$root/scripts/universe-seed.cjs" check "$packaged" "$universe" || fail "the packaged executor is not a $universe build"
}

case "$target" in
  web)
    [ -f "$dir/index.html" ] || fail "$dir has no index.html"
    for file in _headers _redirects; do
      [ -f "$dir/$file" ] || fail "$dir has no $file: Netlify would not apply the headers and redirects of the app"
    done
    # Every web build holds the table of the three universes (`connect: 'dev.coasys.id'` and so
    # on), so a site's mere presence proves nothing. The universe a build is for is the one whose
    # site stands as a quoted value of its own, not as the `connect:` entry of the table.
    quote='["'\''`]'
    selected() { grep -rqaE "(^|[^:])${quote}${1//./\\.}${quote}" "$dir"; }
    selected "$site" || fail "the web build does not select $site, the identity site of the $universe universe"
    for other in dev.coasys.id staging.coasys.id coasys.id; do
      [ "$other" != "$site" ] || continue
      ! selected "$other" || fail "the $universe web build selects $other, the identity site of another universe"
    done
    ;;

  electron-linux)
    image="$dir/Coasys.AppImage"
    [ -f "$image" ] || fail "no Coasys.AppImage in $dir"
    mkdir "$scratch/image"
    # The image unpacks itself without FUSE. It runs from a folder of its own.
    (cd "$scratch/image" && bash -c 'chmod +x "$1" && "$1" --appimage-extract' _ "$image" >/dev/null) || fail "Coasys.AppImage does not unpack"
    unpacked="$scratch/image/squashfs-root"
    [ -d "$unpacked" ] || fail "Coasys.AppImage unpacked to no squashfs-root"
    desktop=("$unpacked"/*.desktop)
    [ -f "${desktop[0]}" ] || fail "the AppImage has no .desktop file"
    grep -qxF "Name=$product" "${desktop[0]}" || fail "the AppImage is not named $product, the app of the $universe universe"
    # The id is in the name the package gives its desktop entry (package.json desktopName, in the
    # archive of the program), and a package of the production id would also match as a prefix of the
    # other two, so the name is searched with its suffix.
    sources=("${desktop[@]}")
    [ ! -f "$unpacked/resources/app.asar" ] || sources+=("$unpacked/resources/app.asar")
    grep -qaF "$app_id.desktop" "${sources[@]}" || fail "the AppImage does not name the app $app_id of the $universe universe"
    check_executor "$unpacked"
    ;;

  electron-mac)
    [ -f "$dir/Coasys.dmg" ] || fail "no Coasys.dmg in $dir"
    [ -f "$dir/Coasys.zip" ] || fail "no Coasys.zip in $dir"
    mkdir "$scratch/zip"
    unzip -q "$dir/Coasys.zip" -d "$scratch/zip" || fail "Coasys.zip does not unpack"
    apps=("$scratch/zip"/*.app)
    if [ "${#apps[@]}" -ne 1 ] || [ ! -d "${apps[0]}" ]; then
      fail "Coasys.zip does not hold exactly one app"
    fi
    [ "$(basename "${apps[0]}")" = "$product.app" ] || fail "the app is $(basename "${apps[0]}"), not $product.app of the $universe universe"
    plist="${apps[0]}/Contents/Info.plist"
    [ -f "$plist" ] || fail "the app has no Info.plist"
    bundle_id="$(grep -A1 '<key>CFBundleIdentifier</key>' "$plist" | sed -n 's/.*<string>\(.*\)<\/string>.*/\1/p' | head -n 1)"
    [ "$bundle_id" = "$app_id" ] || fail "the app has the bundle id '$bundle_id', not $app_id of the $universe universe"
    check_executor "$scratch/zip"
    ;;

  *) fail "no checks for the target $target" ;;
esac
echo "check-browser-build: $target is a $universe build"
