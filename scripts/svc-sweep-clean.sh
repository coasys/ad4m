#!/usr/bin/env bash
# Removes what an interrupted svc-sweep run leaves: the data folders of the host and of the
# minting executors (the shortened /tmp/ad4m-<hash> folders that the tst-tmp/agents links point
# at), their links, the identity-store folders and tenant seed files of the sweep. A finished
# run removes these itself. It stops no process: stop those first, by pid.
set -eu
tmp="$(cd "$(dirname "${BASH_SOURCE[0]}")/../tests/js/tst-tmp" && pwd)"
for link in "$tmp"/agents/svc-sweep-*/host "$tmp"/agents/tenants-svc-sweep-*; do
  [ -e "$link" ] || [ -L "$link" ] || continue
  target="$(readlink -f "$link")"
  case "$target" in
    /tmp/ad4m-*) rm -rf "$target" "$target.seed.json" ;;
  esac
  rm -rf "$link"
done
rm -rf "$tmp"/agents/svc-sweep-* "$tmp"/identity-store-svc-sweep-* "$tmp"/tenants-svc-sweep-*-seed.json
echo "cleaned"
