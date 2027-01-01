#!/usr/bin/env bash
# render-config.sh <external IPv4> <min port>-<max port> <relay IPv4>  < secret
#
# Prints the coturn config of one universe: turnserver.conf beside this script with its @…@
# values filled. deploy.sh runs it with the host's settings (coturn-<environment>.env) and passes
# the shared secret on stdin, as the Relay workflow sent it over SSH: the secret is never an
# argument, so no process list and no log shows it. The relay IPv4 is the container's own fixed
# address on its Docker network (deploy.sh), the one coturn relays from.
#
# Refuses (exit 2, nothing printed) a value that could add a config line or name no usable
# address: a secret that is not one line of 32 to 512 characters of [A-Za-z0-9+/=._~-], an
# external address that is not a public dotted IPv4, a relay address that is not a host of a
# 10/8, 172.16/12 or 192.168/16 network (.1 is the network's gateway), a port range outside
# 1024-65535, reversed, or of more than 10000 ports.
set -euo pipefail
HERE=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
TEMPLATE=${COASYS_COTURN_TEMPLATE:-$HERE/turnserver.conf}

die() { echo "render-config: $*" >&2; exit 2; }
(($# == 3)) || die "usage: render-config.sh <external IPv4> <min port>-<max port> <relay IPv4> < secret"
ip=$1
ports=$2
relay=$3

# The secret: one line, nothing after it.
IFS= read -r secret || [[ -n ${secret:-} ]] || die "no secret on stdin"
if IFS= read -r -n 1 _; then die "the secret must be a single line"; fi
[[ $secret =~ ^[A-Za-z0-9+/=._~-]{32,512}$ ]] \
  || die "the secret must be 32 to 512 characters of A-Z a-z 0-9 + / = . _ ~ - (openssl rand -hex 32)"

# A public IPv4 the clients reach: four octets of 0-255, not one of the denied ranges' typical
# mistakes (a private, loopback or link-local address means the host is behind another NAT).
[[ $ip =~ ^([0-9]{1,3})\.([0-9]{1,3})\.([0-9]{1,3})\.([0-9]{1,3})$ ]] || die "'$ip' is not a dotted IPv4 address"
for octet in "${BASH_REMATCH[@]:1}"; do
  ((10#$octet <= 255)) || die "'$ip' is not a dotted IPv4 address"
done
case $ip in
  0.* | 10.* | 127.* | 169.254.* | 192.168.* | 172.1[6-9].* | 172.2[0-9].* | 172.3[01].* | 100.6[4-9].* | 100.[7-9][0-9].* | 100.1[01][0-9].* | 100.12[0-7].*)
    die "'$ip' is not a public address: DEPLOY_TURN_EXTERNAL_IP is the address clients reach" ;;
esac

# The relay address: a host of a private network, the one address allowed-peer-ip opens.
[[ $relay =~ ^([0-9]{1,3})\.([0-9]{1,3})\.([0-9]{1,3})\.([0-9]{1,3})$ ]] || die "'$relay' is not a dotted IPv4 address"
for octet in "${BASH_REMATCH[@]:1}"; do
  ((10#$octet <= 255)) || die "'$relay' is not a dotted IPv4 address"
done
case $relay in
  10.* | 192.168.* | 172.1[6-9].* | 172.2[0-9].* | 172.3[01].*) ;;
  *) die "'$relay' is not a private address: DEPLOY_TURN_RELAY_IP is the container's address on its own network" ;;
esac
((10#${relay##*.} >= 2 && 10#${relay##*.} <= 254)) || die "'$relay' must end in .2 to .254 (.1 is the network's gateway)"

[[ $ports =~ ^([0-9]{4,5})-([0-9]{4,5})$ ]] || die "'$ports' is not a port range <min>-<max>"
min=$((10#${BASH_REMATCH[1]}))
max=$((10#${BASH_REMATCH[2]}))
((min >= 1024 && max <= 65535 && min < max)) || die "'$ports' must lie in 1024-65535, the lower port first"
((max - min + 1 <= 10000)) || die "'$ports' holds more than 10000 ports"

[[ -r $TEMPLATE ]] || die "no template $TEMPLATE"
conf=$(<"$TEMPLATE")
# Bash replaces in place: no sed, so the secret is in no argument list. A `&` in a replacement
# must stay literal (bash 5.2 patsub_replacement); the values above hold none, and this keeps it so.
shopt -u patsub_replacement 2>/dev/null || true
conf=${conf//@EXTERNAL_IP@/$ip}
conf=${conf//@RELAY_IP@/$relay}
conf=${conf//@MIN_PORT@/$min}
conf=${conf//@MAX_PORT@/$max}
conf=${conf//@TOTAL_QUOTA@/$((max - min + 1))}
conf=${conf//@SECRET@/$secret}
[[ $conf != *@[A-Z_]*@* ]] || die "the template has a value this script does not fill"
printf '%s\n' "$conf"
