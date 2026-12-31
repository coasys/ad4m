#!/usr/bin/env bash
# render-config.sh fills the relay's config from the host's settings and the secret on stdin, and
# refuses (nothing printed) any value that could add a config line or name no usable address. No
# Docker.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
RENDER=$HERE/../coturn/render-config.sh
SECRET=$(printf 'k%.0s' {1..64})
fails=0
ok() { echo "ok - $1"; }
not_ok() { echo "not ok - $1"; fails=$((fails + 1)); }

# renders <description> <secret input> <ip> <ports>: exit 0; the config is in $out.
renders() {
  if out=$(printf '%s' "$2" | "$RENDER" "$3" "$4" 2>&1); then ok "$1"; else not_ok "$1: '$out'"; out=; fi
}
# refuses <description> <secret input> <ip> <ports>: exit 2, nothing on stdout.
refuses() {
  local stdout rc=0
  stdout=$(printf '%s' "$2" | "$RENDER" "$3" "$4" 2>/dev/null) || rc=$?
  if ((rc == 2)) && [[ -z $stdout ]]; then ok "$1 refused"; else not_ok "$1: exit $rc, printed '${stdout:0:60}'"; fi
}
# has <line>: the last rendered config holds that exact line.
has() {
  if grep -qxF -- "$1" <<<"$out"; then ok "config has '$1'"; else not_ok "config lacks '$1'"; fi
}
# lacks <pattern>: no line of the last rendered config matches it.
lacks() {
  if grep -qE -- "$1" <<<"$out"; then not_ok "config matches '$1'"; else ok "config has no '$1'"; fi
}

renders "a public address and a range" "$SECRET"$'\n' 203.0.113.7 49400-49409
has "static-auth-secret=$SECRET"
has "use-auth-secret"
has "external-ip=203.0.113.7"
has "denied-peer-ip=203.0.113.7"
has "min-port=49400"
has "max-port=49409"
has "total-quota=10"
has "tls-listening-port=5349"
has "cert=/tls/fullchain.pem"
has "denied-peer-ip=10.0.0.0-10.255.255.255"
has "denied-peer-ip=127.0.0.0-127.255.255.255"
has "denied-peer-ip=169.254.0.0-169.254.255.255"
has "denied-peer-ip=172.16.0.0-172.31.255.255"
has "denied-peer-ip=192.168.0.0-192.168.255.255"
has "denied-peer-ip=fe80::-febf:ffff:ffff:ffff:ffff:ffff:ffff:ffff"
has "denied-peer-ip=fc00::-fdff:ffff:ffff:ffff:ffff:ffff:ffff:ffff"
has "no-multicast-peers"
lacks '@[A-Z_]+@'
lacks '^(cli|web-admin|allow-loopback-peers|no-auth|lt-cred-mech)'
# Exactly one secret line: a value cannot add one.
if [[ $(grep -c '^static-auth-secret=' <<<"$out") == 1 ]]; then ok "one secret line"; else not_ok "secret lines: $(grep -c '^static-auth-secret=' <<<"$out")"; fi

renders "a secret without a newline" "$SECRET" 198.51.99.1 50000-50255
has "total-quota=256"
renders "a base64 secret" "abcDEF012+/=abcDEF012+/=abcDEF012+/=" 198.51.99.1 50000-50255
# A `&` in the template's replacement stays literal: a secret has none, an address neither, but
# the swap must not mangle `&` either way (bash 5.2 patsub_replacement).
TEMPLATE=$(mktemp)
trap 'rm -f "$TEMPLATE"' EXIT
printf 'a=@SECRET@\nb=@EXTERNAL_IP@&\n' >"$TEMPLATE"
if out=$(printf '%s' "$SECRET" | COASYS_COTURN_TEMPLATE=$TEMPLATE "$RENDER" 198.51.99.1 50000-50001) \
  && [[ $out == "a=$SECRET"$'\n'"b=198.51.99.1&" ]]; then
  ok "replacement is literal"
else
  not_ok "replacement gave '$out'"
fi
printf 'a=@SECRET@\nb=@UNKNOWN@\n' >"$TEMPLATE"
rc=0
out=$(printf '%s' "$SECRET" | COASYS_COTURN_TEMPLATE=$TEMPLATE "$RENDER" 198.51.99.1 50000-50001 2>/dev/null) || rc=$?
if ((rc == 2)) && [[ -z $out ]]; then ok "a value the script does not fill refused"; else not_ok "unknown placeholder: exit $rc"; fi

# The secret: one line of 32 to 512 safe characters.
refuses "no secret" "" 203.0.113.7 49400-49409
refuses "a short secret" "abc123"$'\n' 203.0.113.7 49400-49409
refuses "a secret with a second line" "$SECRET"$'\n'"relay-ip=10.0.0.1"$'\n' 203.0.113.7 49400-49409
refuses "a secret with a blank" "${SECRET} x" 203.0.113.7 49400-49409
refuses "a secret with a carriage return" "${SECRET}"$'\r\n' 203.0.113.7 49400-49409
refuses "a secret with a shell character" "${SECRET}\$(id)" 203.0.113.7 49400-49409
refuses "a secret of 513 characters" "$(printf 'k%.0s' {1..513})" 203.0.113.7 49400-49409

# The address: a public dotted IPv4.
refuses "a private address" "$SECRET" 10.1.2.3 49400-49409
refuses "a 192.168 address" "$SECRET" 192.168.1.10 49400-49409
refuses "a 172.16/12 address" "$SECRET" 172.20.0.1 49400-49409
refuses "loopback" "$SECRET" 127.0.0.1 49400-49409
refuses "link-local" "$SECRET" 169.254.1.1 49400-49409
refuses "shared address space" "$SECRET" 100.64.0.1 49400-49409
refuses "0.0.0.0" "$SECRET" 0.0.0.0 49400-49409
refuses "an octet over 255" "$SECRET" 203.0.113.256 49400-49409
refuses "a host name" "$SECRET" turn.example.com 49400-49409
refuses "an address with a newline" "$SECRET" $'203.0.113.7\nno-auth' 49400-49409
refuses "an IPv6 address" "$SECRET" 2001:db8::1 49400-49409

# The range.
refuses "a reversed range" "$SECRET" 203.0.113.7 49409-49400
refuses "a range below 1024" "$SECRET" 203.0.113.7 1000-2000
refuses "a range over 65535" "$SECRET" 203.0.113.7 65000-65536
refuses "a range of more than 10000 ports" "$SECRET" 203.0.113.7 20000-30000
refuses "one port" "$SECRET" 203.0.113.7 49400
refuses "a range with a newline" "$SECRET" 203.0.113.7 $'49400-49409\nno-auth'

if ((fails)); then echo "$fails failed"; exit 1; fi
echo "all checks passed"
