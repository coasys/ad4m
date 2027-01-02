#!/bin/bash
# Tests of start_api_proxy in docker-entrypoint.sh: bash docker/api-proxy.test.sh
# The function is taken out of the entrypoint and run with a fake caddy that prints the
# Caddyfile it is given. No Docker, no network.
set -u

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
tmp=$(mktemp -d)
trap 'rm -rf "${tmp}"' EXIT
failures=0

# Up to the next section's heading: the Caddyfile in the function has lines of only `}` too.
sed -n '/^CADDY_PID=""$/,/^# ── /p' "${here}/../docker-entrypoint.sh" \
    | sed "s#/tmp/Caddyfile#${tmp}/Caddyfile#" > "${tmp}/proxy.sh"
grep -q '^start_api_proxy() {$' "${tmp}/proxy.sh" || { echo "FAIL: no start_api_proxy in docker-entrypoint.sh"; exit 1; }
# shellcheck disable=SC2016 # the extracted script expands CADDY_PID
printf '\nstart_api_proxy\nwait\necho "pid=${CADDY_PID:+set}"\n' >> "${tmp}/proxy.sh"

mkdir "${tmp}/bin" "${tmp}/no-caddy"
# shellcheck disable=SC2016 # the fake caddy expands its own $3
printf '#!/bin/bash\necho "caddy $1"\ncat "$3"\n' > "${tmp}/bin/caddy"
chmod +x "${tmp}/bin/caddy"

# proxy [NAME=value ...]: what the function prints with only these variables set.
proxy() { env -u PROXY_PORT -u WE_PORT "PATH=${tmp}/bin:${PATH}" "$@" "${BASH}" -e "${tmp}/proxy.sh" 2>&1; }

check() { # name, output, has|lacks, text
    local found=lacks
    if grep -qF -- "$4" <<<"$2"; then found=has; fi
    if [ "${found}" = "$3" ]; then
        echo "ok - $1"
    else
        echo "FAIL - $1: expected that it $3 '$4' in:"
        echo "$2"
        failures=$((failures + 1))
    fi
}

old="WE_PORT is an old name"

out=$(proxy)
check "no variable: port 8080" "${out}" has ":8080 {"
check "no variable: caddy runs" "${out}" has "pid=set"
check "no variable: no word about the old name" "${out}" lacks "${old}"
check "/api/* is a route" "${out}" has "handle /api/* {"
check "/health is a route" "${out}" has "handle /health {"
check "both go to the executor" "$(grep -c 'reverse_proxy localhost:12000' <<<"${out}")" has 2
check "no files are served" "${out}" lacks "file_server"

out=$(proxy PROXY_PORT=9001)
check "PROXY_PORT sets the port" "${out}" has ":9001 {"
check "PROXY_PORT: no word about the old name" "${out}" lacks "${old}"

out=$(proxy WE_PORT=9002)
check "WE_PORT still sets the port" "${out}" has ":9002 {"
check "WE_PORT: the log says that the name is old, once" "$(grep -cF "${old}" <<<"${out}")" has 1

out=$(proxy PROXY_PORT=9001 WE_PORT=9002)
check "PROXY_PORT wins over WE_PORT" "${out}" has ":9001 {"
check "both set: no word about the old name" "${out}" lacks "${old}"

out=$(proxy "PATH=${tmp}/no-caddy")
check "an image without caddy goes on" "${out}" has "No caddy in this image"
check "an image without caddy has no proxy process" "${out}" lacks "pid=set"

if [ "${failures}" -gt 0 ]; then
    echo "${failures} failed"
    exit 1
fi
echo "all passed"
