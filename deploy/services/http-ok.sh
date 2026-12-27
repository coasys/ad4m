#!/usr/bin/env bash
# http-ok.sh <url> <max seconds>: exits 0 only when <url> answers 2xx and the whole answer
# arrives. A redirect is not followed and fails; a 200 whose body is cut off or times out fails
# too (curl exits nonzero though it printed 200). The deploy gate on the host (deploy.sh) and the
# public check after a deploy (.github/actions/deploy-service) both use it.
set -uo pipefail
code=$(curl -sS --max-time "$2" -o /dev/null -w '%{http_code}' "$1") && [[ $code == 2?? ]]
