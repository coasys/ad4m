#!/usr/bin/env bash
# The timer and manual recovery must select the same instance. A transient
# systemd service does not inherit ad4m-dev-update.service settings.
set -euo pipefail
: "${HOME:?missing service home}"
export AD4M_STAGING_BRANCH=dev
export AD4M_STAGING_SRC=$HOME/ad4m-dev-src
export AD4M_STAGING_STATE=$HOME/.local/share/ad4m-dev
export AD4M_STAGING_CONFIG=$HOME/.config/ad4m-dev
export AD4M_STAGING_DATA=$HOME/.ad4m-dev
export AD4M_STAGING_PUBLIC_STATUS=/var/www/ad4m-dev/status.json
export AD4M_STAGING_UNIT=ad4m-dev.service
export AD4M_STAGING_URL=http://127.0.0.1:12600
export AD4M_STAGING_UNIVERSE=development
export AD4M_LINK_SERVER_INSTANCE=dev
export AD4M_LINK_SERVER_ALSO_PROD=0
exec "$HOME/.local/share/ad4m-dev/bin/update-common.sh" "$@"
