#!/usr/bin/env bash
# http-ok.sh passes only a full 2xx answer: a local server answers a full 200, a redirect, a 500,
# a 200 whose body is cut off, and a 200 whose body never ends. No Docker.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
OK=$HERE/../http-ok.sh
DIR=$(mktemp -d)
trap 'kill "$SERVER" 2>/dev/null || true; rm -r "$DIR"' EXIT

cat >"$DIR/server.py" <<'EOF'
import socket, sys, time
s = socket.socket()
s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
s.bind(("127.0.0.1", 0))
s.listen(8)
print(s.getsockname()[1], flush=True)
answers = {
    "/ok": b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok",
    "/redirect": b"HTTP/1.1 302 Found\r\nLocation: /ok\r\nContent-Length: 0\r\nConnection: close\r\n\r\n",
    "/error": b"HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\nConnection: close\r\n\r\n",
    "/cut": b"HTTP/1.1 200 OK\r\nContent-Length: 100\r\nConnection: close\r\n\r\nshort",
    "/stall": b"HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\nshort",
}
while True:
    c, _ = s.accept()
    path = c.recv(4096).split(b" ")[1].decode()
    c.sendall(answers[path])
    if path == "/stall":
        time.sleep(5)
    c.close()
EOF
python3 "$DIR/server.py" >"$DIR/port" &
SERVER=$!
for _ in $(seq 1 50); do [[ -s $DIR/port ]] && break; sleep 0.1; done
URL=http://127.0.0.1:$(cat "$DIR/port")

fails=0
check() { # check <want 0|1> <path> <description>
  local got=0
  "$OK" "$URL$2" 2 2>/dev/null || got=1
  if [[ $got == "$1" ]]; then echo "ok   $3"; else echo "FAIL $3 (exit $got)"; fails=$((fails + 1)); fi
}
check 0 /ok "a full 200 passes"
check 1 /redirect "a redirect fails, not followed"
check 1 /error "a 500 fails"
check 1 /cut "a 200 whose body is cut off fails"
check 1 /stall "a 200 whose body times out fails"
[[ $fails == 0 ]] || { echo "$fails failed"; exit 1; }
