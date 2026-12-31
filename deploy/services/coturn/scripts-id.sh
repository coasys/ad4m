#!/usr/bin/env bash
# scripts-id.sh: prints the id of the relay's scripts in this checkout, one SHA-256 over the files
# a coturn deploy runs on the relay's host (the forced command, deploy.sh, its health check and the
# config's template and renderer). deploy.sh prints it (`deploy: scripts <id>`); the Relay workflow
# computes it at its push and fails when the host's differs: the host runs its own checkout, which
# the operator updates (deploy/services/README.md, "The TURN relay").
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
sha256sum ssh-command.sh deploy.sh http-ok.sh coturn/render-config.sh coturn/turnserver.conf coturn/scripts-id.sh \
  | sha256sum | cut -d' ' -f1
