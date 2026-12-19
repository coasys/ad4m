#!/bin/bash
# cleanup.js kills the process that listens on a registered port, and leaves a
# client whose local port is also registered. `lsof -ti:<port>` matches both.
# A registered port with no listener kills nothing and prints no summary.
# Run: bash tests/js/scripts/cleanup.test.sh
set -uo pipefail

unset FORCE_COLOR
unset NO_COLOR

SCRIPT="${CLEANUP_JS:-$(cd "$(dirname "$0")" && pwd)/cleanup.js}"
FAILED=0
PIDS=""
TREE=""

fail() {
  echo "  FAIL: $*"
  FAILED=1
}

stop() {
  local p
  for p in $PIDS; do
    kill -9 "$p" 2>/dev/null || true
    wait "$p" 2>/dev/null || true
  done
  PIDS=""
}
trap 'stop; [ -n "$TREE" ] && rm -rf "$TREE"' EXIT

need() {
  command -v "$1" >/dev/null || { echo "FAIL: $1 is not installed"; exit 1; }
}
need node
need lsof
need ps

is_alive() {
  local st
  st="$(ps -o stat= -p "$1" 2>/dev/null | tr -d '[:space:]' || true)"
  case "$st" in
    S*|R*) return 0 ;;
    *) return 1 ;;
  esac
}

wait_file() {
  local f="$1" i
  for i in $(seq 1 50); do
    [ -s "$f" ] && return 0
    sleep 0.1
  done
  return 1
}

# Copy the script into a private tree so the test registry is not tests/js/tst-tmp.
stage() {
  [ -n "$TREE" ] && rm -rf "$TREE"
  TREE="$(mktemp -d)"
  mkdir -p "$TREE/scripts" "$TREE/tst-tmp"
  printf '%s\n' '{"type":"module"}' > "$TREE/package.json"
  cp "$SCRIPT" "$TREE/scripts/cleanup.js"
}

test_kills_the_listener_and_spares_the_client() {
  local L Q ready comm out listeners extra n pid
  stage
  cat > "$TREE/listener.cjs" << 'EOF'
const net = require('net');
const fs = require('fs');
const out = process.argv[2];
const server = net.createServer((sock) => {
  sock.on('error', () => {});
  sock.resume();
});
server.on('error', (err) => {
  fs.writeFileSync(out, 'err ' + err.code);
  process.exit(1);
});
server.listen(0, '127.0.0.1', () => {
  fs.writeFileSync(out, String(server.address().port));
});
setInterval(() => {}, 1000);
EOF
  cat > "$TREE/client.cjs" << 'EOF'
const net = require('net');
const fs = require('fs');
const L = Number(process.argv[2]);
const Q = Number(process.argv[3]);
const out = process.argv[4];
const sock = net.connect({ host: '127.0.0.1', port: L, localAddress: '127.0.0.1', localPort: Q });
sock.on('connect', () => { fs.writeFileSync(out, String(sock.localPort)); });
sock.on('error', (err) => { fs.writeFileSync(out, 'err ' + err.code); });
sock.on('close', () => {});
setInterval(() => {}, 1000);
EOF

  node "$TREE/listener.cjs" "$TREE/port" >"$TREE/listener.log" 2>&1 &
  pid=$!
  # bash writes "Killed" for a tracked job that dies by SIGKILL.
  disown "$pid" 2>/dev/null || true
  PIDS="$PIDS $pid"
  A_PID=$pid
  wait_file "$TREE/port" || { fail "listener did not bind: $(cat "$TREE/listener.log" 2>/dev/null)"; return; }
  L=$(cat "$TREE/port")
  case "$L" in
    err*) fail "listener: $L"; return ;;
  esac

  Q=$(node -e 'const n=require("net");const s=n.createServer();s.listen(0,"127.0.0.1",()=>{process.stdout.write(String(s.address().port));s.close()})')
  node "$TREE/client.cjs" "$L" "$Q" "$TREE/ready" >"$TREE/client.log" 2>&1 &
  pid=$!
  disown "$pid" 2>/dev/null || true
  PIDS="$PIDS $pid"
  B_PID=$pid
  wait_file "$TREE/ready" || { fail "client did not connect: $(cat "$TREE/client.log" 2>/dev/null)"; return; }
  ready=$(cat "$TREE/ready")
  [ "$ready" = "$Q" ] || { fail "client local port is '$ready', not $Q"; return; }

  # Who the old `lsof -ti:<port>` would signal. Anyone else and we do not run it.
  extra=$({ lsof -ti :"$Q" || true; lsof -ti :"$L" || true; } | sort -u | grep -vx -e "$A_PID" -e "$B_PID" || true)
  [ -z "$extra" ] || { fail "other processes match Q=$Q L=$L, not killing them: $extra"; return; }
  listeners=$(lsof -ti "tcp:$L" -sTCP:LISTEN 2>/dev/null || true)
  [ "$listeners" = "$A_PID" ] || { fail "listener on $L is '$listeners', not $A_PID"; return; }
  if lsof -ti "tcp:$Q" -sTCP:LISTEN >/dev/null 2>&1; then
    fail "something listens on the client port $Q"
    return
  fi
  if ! lsof -ti :"$Q" | grep -qx "$B_PID" || ! lsof -ti :"$Q" | grep -qx "$A_PID"; then
    fail "setup: lsof -ti:$Q did not match both the client and the listener"
    return
  fi

  # Q first: the old script kills the client while handling Q.
  printf '[%s,%s]\n' "$Q" "$L" > "$TREE/tst-tmp/active-ports.json"
  comm=$(ps -o comm= -p "$A_PID" | tr -d '[:space:]')
  out=$(node "$TREE/scripts/cleanup.js" 2>"$TREE/node.err") || { fail "cleanup exited $?"; return; }

  is_alive "$B_PID" || fail "client $B_PID was killed. output: $out"
  if is_alive "$A_PID"; then fail "listener $A_PID still alive. output: $out"; fi
  grep -q -F "cleanup: port ${L} -> kill pid ${A_PID} (${comm})" <<<"$out" \
    || fail "output did not name port $L and pid $A_PID ($comm): $out"
  if grep -q -F "cleanup: port ${Q} ->" <<<"$out"; then fail "output kills on client port $Q: $out"; fi
  if grep -q -F "kill pid ${B_PID}" <<<"$out"; then fail "output kills client pid $B_PID: $out"; fi
  grep -q -F "cleanup: killed 1 process" <<<"$out" || fail "summary: $out"
  n=$(grep -c '^cleanup: port ' <<<"$out" || true)
  [ "$n" = 1 ] || fail "expected 1 kill line, got $n: $out"
  [ ! -e "$TREE/tst-tmp/active-ports.json" ] || fail "registry was not cleared"
}

test_registered_port_with_no_listener_kills_nothing() {
  local port holders out
  stage
  port=$(node -e 'const n=require("net");const s=n.createServer();s.listen(0,"127.0.0.1",()=>{process.stdout.write(String(s.address().port));s.close()})')
  holders=$(lsof -ti :"$port" 2>/dev/null || true)
  if [ -n "$holders" ]; then
    fail "port $port is held by $holders; refusing to run cleanup"
    return
  fi
  printf '[%s]\n' "$port" > "$TREE/tst-tmp/active-ports.json"
  out=$(node "$TREE/scripts/cleanup.js" 2>"$TREE/node.err") || { fail "cleanup exited $?"; return; }
  [ -z "$out" ] || fail "expected no output for a port with no listener, got: $out"
  [ ! -e "$TREE/tst-tmp/active-ports.json" ] || fail "registry was not cleared"
}

echo "test_kills_the_listener_and_spares_the_client"
test_kills_the_listener_and_spares_the_client
stop
echo "test_registered_port_with_no_listener_kills_nothing"
test_registered_port_with_no_listener_kills_nothing
stop

if [ "$FAILED" != 0 ]; then
  echo "cleanup tests: FAILED"
  exit 1
fi
echo "cleanup tests: passed"
