#!/usr/bin/env bash
# render-config.sh fills the relay's config from the host's settings and the secret on stdin, and
# refuses (nothing printed) any value that could add a config line or name no usable address. No
# Docker.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
RENDER=$HERE/../coturn/render-config.sh
SECRET=$(printf 'k%.0s' {1..64})
RELAY=172.31.254.2
fails=0
ok() { echo "ok - $1"; }
not_ok() { echo "not ok - $1"; fails=$((fails + 1)); }

# renders <description> <secret input> <ip> <ports> [relay ip]: exit 0; the config is in $out.
renders() {
  if out=$(printf '%s' "$2" | "$RENDER" "$3" "$4" "${5-$RELAY}" 2>&1); then ok "$1"; else not_ok "$1: '$out'"; out=; fi
}
# refuses <description> <secret input> <ip> <ports> [relay ip]: exit 2, nothing on stdout.
refuses() {
  local stdout rc=0
  stdout=$(printf '%s' "$2" | "$RENDER" "$3" "$4" "${5-$RELAY}" 2>/dev/null) || rc=$?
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
# Relay to relay: the public address maps to the container's own, which is the one allowed peer.
has "external-ip=203.0.113.7/$RELAY"
has "relay-ip=$RELAY"
has "allowed-peer-ip=$RELAY"
lacks '^allowed-peer-ip=.*-'
lacks '^denied-peer-ip=203\.0\.113\.7$'
if [[ $(grep -c '^allowed-peer-ip=' <<<"$out") == 1 ]]; then ok "one allowed peer"; else not_ok "allowed-peer-ip lines: $(grep -c '^allowed-peer-ip=' <<<"$out")"; fi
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
COPY=$(mktemp -d)
trap 'rm -rf "$TEMPLATE" "$COPY"' EXIT
printf 'a=@SECRET@\nb=@EXTERNAL_IP@&\n' >"$TEMPLATE"
if out=$(printf '%s' "$SECRET" | COASYS_COTURN_TEMPLATE=$TEMPLATE "$RENDER" 198.51.99.1 50000-50001 "$RELAY") \
  && [[ $out == "a=$SECRET"$'\n'"b=198.51.99.1&" ]]; then
  ok "replacement is literal"
else
  not_ok "replacement gave '$out'"
fi
printf 'a=@SECRET@\nb=@UNKNOWN@\n' >"$TEMPLATE"
rc=0
out=$(printf '%s' "$SECRET" | COASYS_COTURN_TEMPLATE=$TEMPLATE "$RENDER" 198.51.99.1 50000-50001 "$RELAY" 2>/dev/null) || rc=$?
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

# The relay address: a host of a private network.
renders "a 10/8 relay address" "$SECRET" 203.0.113.7 49400-49409 10.200.0.9
has "allowed-peer-ip=10.200.0.9"
renders "a 192.168/16 relay address" "$SECRET" 203.0.113.7 49400-49409 192.168.77.254
refuses "a public relay address" "$SECRET" 203.0.113.7 49400-49409 198.51.99.1
refuses "a relay address on 172.32" "$SECRET" 203.0.113.7 49400-49409 172.32.0.2
refuses "a loopback relay address" "$SECRET" 203.0.113.7 49400-49409 127.0.0.2
refuses "the gateway as relay address" "$SECRET" 203.0.113.7 49400-49409 172.31.254.1
refuses "a network address as relay address" "$SECRET" 203.0.113.7 49400-49409 172.31.254.0
refuses "a broadcast address as relay address" "$SECRET" 203.0.113.7 49400-49409 172.31.254.255
refuses "a relay address over 255" "$SECRET" 203.0.113.7 49400-49409 172.31.256.2
refuses "a relay range" "$SECRET" 203.0.113.7 49400-49409 172.31.254.2-172.31.254.9
refuses "a relay address with a newline" "$SECRET" 203.0.113.7 49400-49409 $'172.31.254.2\nno-auth'
refuses "no relay address" "$SECRET" 203.0.113.7 49400-49409 ""

# The id of the relay's scripts (scripts-id.sh): the same files give the same id wherever they
# are, and a change of any of them gives another.
ID=$HERE/../coturn/scripts-id.sh
mkdir -p "$COPY/coturn"
for f in ssh-command.sh deploy.sh http-ok.sh coturn/render-config.sh coturn/turnserver.conf coturn/scripts-id.sh; do
  cp "$HERE/../$f" "$COPY/$f"
done
id=$("$ID")
if [[ $id =~ ^[0-9a-f]{64}$ ]]; then ok "the id is a SHA-256"; else not_ok "the id is '$id'"; fi
if [[ $("$COPY/coturn/scripts-id.sh") == "$id" ]]; then ok "a copy of the scripts has the same id"; else not_ok "a copy has another id"; fi
for f in coturn/turnserver.conf deploy.sh ssh-command.sh; do
  cp "$COPY/$f" "$COPY/$f.orig"
  echo '# changed' >>"$COPY/$f"
  if [[ $("$COPY/coturn/scripts-id.sh") != "$id" ]]; then ok "a change of $f changes the id"; else not_ok "a change of $f keeps the id"; fi
  mv "$COPY/$f.orig" "$COPY/$f"
done

# The range.
refuses "a reversed range" "$SECRET" 203.0.113.7 49409-49400
refuses "a range below 1024" "$SECRET" 203.0.113.7 1000-2000
refuses "a range over 65535" "$SECRET" 203.0.113.7 65000-65536
refuses "a range of more than 10000 ports" "$SECRET" 203.0.113.7 20000-30000
refuses "one port" "$SECRET" 203.0.113.7 49400
refuses "a range with a newline" "$SECRET" 203.0.113.7 $'49400-49409\nno-auth'

if ((fails)); then echo "$fails failed"; exit 1; fi
echo "all checks passed"
