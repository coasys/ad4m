#!/usr/bin/env bash
# check-relay.sh <relay host> <TLS port>: the public check of a deployed TURN relay, as a client
# of the universe sees it. TURN_SECRET (environment) is the relay's shared secret.
#
#   1. TLS on <host>:<port> with a certificate valid for <host> (openssl s_client).
#   2. A TURN allocation over that TLS port with a login made from TURN_SECRET, as the relay login
#      makes one (`<expiry>:<name>`, base64 HMAC-SHA1), then a channel to 192.0.2.1 (TEST-NET-1),
#      which the relay must refuse with 403: the login is accepted, and denied-peer-ip is in force.
#      The client is turnutils_uclient of the coturn image the host runs (COASYS_COTURN_IMAGE).
#
# The secret stays in the environment: the HMAC is computed from it in-process, and the client
# gets only a login that ends within 5 minutes.
#
# Environment:
#   TURN_SECRET                required
#   COASYS_COTURN_IMAGE        the image of turnutils_uclient [the pinned image in ./image]
#   COASYS_RELAY_CHECK_ADDRESS the address to connect to instead of <host>'s (tests)
#   COASYS_RELAY_CHECK_CA      a CA file to trust instead of the system's (tests)
set -euo pipefail
HERE=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)

die() { echo "check-relay: $*" >&2; exit 1; }
(($# == 2)) || { echo "usage: check-relay.sh <relay host> <TLS port>" >&2; exit 2; }
host=$1
port=$2
[[ $port =~ ^[0-9]{1,5}$ ]] || die "'$port' is not a port"
[[ -n ${TURN_SECRET:-} ]] || die "TURN_SECRET is not set"
image=${COASYS_COTURN_IMAGE:-$(grep -v '^#' "$HERE/image" | head -1)}
ca=${COASYS_RELAY_CHECK_CA:-/etc/ssl/certs/ca-certificates.crt}
[[ -r $ca ]] || die "no CA file $ca"
ca=$(realpath "$ca") # docker mounts only an absolute path

address=${COASYS_RELAY_CHECK_ADDRESS:-}
if [[ -z $address ]]; then
  address=$(getent ahostsv4 "$host" | awk 'NR == 1 { print $1 }')
  [[ -n $address ]] || die "$host has no IPv4 address (its DNS record, DNS only)"
fi

# 1. TLS, with the certificate checked for the relay's name.
if ! tls=$(openssl s_client -connect "$address:$port" -servername "$host" -verify_hostname "$host" \
  -verify_return_error -CAfile "$ca" -brief </dev/null 2>&1); then
  printf '%s\n' "$tls" | sed 's/^/    /' >&2
  die "no TLS with a valid certificate for $host on $address:$port"
fi
echo "TLS on $host:$port ($address): certificate valid for $host"

# 2. A login as the relay login makes it, then an allocation and a channel to a denied peer.
user="$(($(date +%s) + 300)):deploy-check"
credential=$(USER_NAME=$user python3 -c '
import base64, hashlib, hmac, os
key = os.environ["TURN_SECRET"].encode()
print(base64.b64encode(hmac.new(key, os.environ["USER_NAME"].encode(), hashlib.sha1).digest()).decode())')
out=$(docker run --rm --network host -v "$ca:/check-ca.pem:ro" --entrypoint turnutils_uclient "$image" \
  -t -S -p "$port" -E /check-ca.pem -u "$user" -w "$credential" -n 0 -c -m 1 -e 192.0.2.1 "$address" 2>&1 || true)
if [[ $out == *"Cannot complete Allocation"* ]]; then
  printf '%s\n' "$out" | tail -5 | sed 's/^/    /' >&2
  die "the relay refused a login made from TURN_SECRET: its static-auth-secret differs, or the deploy did not take"
fi
if [[ $out != *"channel bind: error 403"* ]]; then
  printf '%s\n' "$out" | tail -5 | sed 's/^/    /' >&2
  die "no allocation, or the relay did not refuse a channel to 192.0.2.1 (denied-peer-ip)"
fi
echo "TURN over TLS: the login is accepted and a denied peer is refused"
