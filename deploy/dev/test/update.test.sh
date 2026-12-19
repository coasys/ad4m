#!/usr/bin/env bash
# Verify the installed entry point without running a build or touching systemd.
set -euo pipefail
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
export HOME="$tmp/dev home"
bin=$HOME/.local/share/ad4m-dev/bin
mkdir -p "$bin"
cp "$(dirname "$0")/../update.sh" "$bin/update.sh"
cat > "$bin/update-common.sh" <<'STUB'
#!/usr/bin/env bash
set -euo pipefail
[[ $AD4M_STAGING_BRANCH == dev && $AD4M_STAGING_UNIVERSE == development ]]
[[ $AD4M_STAGING_SRC == "$HOME/ad4m-dev-src" ]]
[[ $AD4M_STAGING_STATE == "$HOME/.local/share/ad4m-dev" ]]
[[ $AD4M_STAGING_CONFIG == "$HOME/.config/ad4m-dev" ]]
[[ $AD4M_STAGING_DATA == "$HOME/.ad4m-dev" ]]
[[ $AD4M_STAGING_PUBLIC_STATUS == /var/www/ad4m-dev/status.json ]]
[[ $AD4M_STAGING_UNIT == ad4m-dev.service && $AD4M_STAGING_URL == http://127.0.0.1:12600 ]]
[[ $AD4M_LINK_SERVER_INSTANCE == dev && $AD4M_LINK_SERVER_ALSO_PROD == 0 ]]
echo "${1:-deploy}:${AD4M_STAGING_RETRY:-0}"
STUB
chmod +x "$bin/update-common.sh"
export AD4M_STAGING_BRANCH=staging AD4M_LINK_SERVER_ALSO_PROD=1 AD4M_STAGING_RETRY=0
[[ $("$bin/update.sh") == deploy:0 ]]
[[ $(AD4M_STAGING_RETRY=1 "$bin/update.sh") == deploy:1 ]]
[[ $("$bin/update.sh" rollback) == rollback:0 ]]
echo 'ok - dev settings for timer, retry and rollback'
