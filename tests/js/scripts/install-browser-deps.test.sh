#!/bin/bash
# Tests for install-browser-deps.sh with a fake sudo, apt-get and apt-cache; no root, no
# network, about a second. The point: a run that finds apt busy (another job on the runner
# host holds its lock) waits and goes on, and any other apt error still fails it.
set -uo pipefail

SCRIPT="${INSTALL_BROWSER_DEPS:-$(cd "$(dirname "$0")" && pwd)/install-browser-deps.sh}"
FAILED=0
fail() {
  echo "  FAIL: $*"
  FAILED=1
}

setup() {
  TMP="$(mktemp -d)"
  mkdir -p "$TMP/bin" "$TMP/browsers"
  printf '#!/bin/bash\nexec "$@"\n' >"$TMP/bin/sudo"
  printf '#!/bin/bash\necho "  Candidate: 1.0"\n' >"$TMP/bin/apt-cache"
  # Busy for the first FAKE_APT_BUSY calls, then FAKE_APT_ERROR (an error other than a lock) or success.
  cat >"$TMP/bin/apt-get" <<'EOF'
#!/bin/bash
n=$(($(cat "$TMP/calls" 2>/dev/null || echo 0) + 1))
echo "$n" >"$TMP/calls"
echo "$*" >>"$TMP/apt.log"
if [ "$n" -le "${FAKE_APT_BUSY:-0}" ]; then
  echo "E: Could not get lock /var/lib/apt/lists/lock. It is held by process 587776 (apt-get)"
  echo "E: Unable to lock directory /var/lib/apt/lists/"
  exit 100
fi
if [ -n "${FAKE_APT_ERROR:-}" ]; then echo "E: $FAKE_APT_ERROR"; exit 100; fi
EOF
  # A clock that moves FAKE_CLOCK_STEP seconds (0 unless a test sets it) each time it is read.
  cat >"$TMP/bin/date" <<'EOF'
#!/bin/bash
t=$(($(cat "$TMP/clock" 2>/dev/null || echo 0) + ${FAKE_CLOCK_STEP:-0}))
echo "$t" >"$TMP/clock"
echo "$t"
EOF
  chmod +x "$TMP/bin/"*
  export TMP PATH="$TMP/bin:$PATH" PLAYWRIGHT_BROWSERS_PATH="$TMP/browsers" APT_BUSY_WAIT_S=0
}

# Without BASH_ENV: CircleCI's puts the system's bin directories before the fakes again.
run() { env -u BASH_ENV bash "$SCRIPT"; }

test_waits_while_apt_is_busy() {
  out="$(FAKE_APT_BUSY=2 run 2>&1)" || fail "a busy apt failed the install: $out"
  [ "$(grep -c "apt is busy" <<<"$out")" = 2 ] || fail "did not wait twice: $out"
  grep -q "^-o DPkg::Lock::Timeout=600 update" "$TMP/apt.log" || fail "no apt-get update: $(cat "$TMP/apt.log")"
  grep -q "^-o DPkg::Lock::Timeout=600 install .*xvfb" "$TMP/apt.log" || fail "no apt-get install: $(cat "$TMP/apt.log")"
}

test_another_error_fails_at_once() {
  out="$(FAKE_APT_ERROR="Unable to fetch some archives" run 2>&1)" && fail "an apt error passed: $out"
  [ "$(cat "$TMP/calls")" = 1 ] || fail "an apt error was tried $(cat "$TMP/calls") times"
  grep -q "Unable to fetch some archives" <<<"$out" || fail "the apt error is not shown: $out"
}

test_a_lock_file_that_cannot_open_fails_at_once() {
  local error=$'Could not open lock file /var/lib/apt/lists/lock - open (13: Permission denied)\nE: Unable to lock directory /var/lib/apt/lists/'
  out="$(FAKE_APT_ERROR="$error" run 2>&1)" && fail "a lock file that cannot open passed: $out"
  [ "$(cat "$TMP/calls")" = 1 ] || fail "a lock file that cannot open was tried $(cat "$TMP/calls") times"
}

# Each read of the clock moves it 100 s: the 600 s budget is spent after a few tries, and every
# try's dpkg lock timeout is what is left of the budget, never a fresh 600.
test_gives_up_when_the_budget_is_spent() {
  out="$(FAKE_APT_BUSY=1000 FAKE_CLOCK_STEP=100 run 2>&1)" && fail "a lock that never freed passed"
  grep -q "apt stayed busy for 600 s" <<<"$out" || fail "did not say it gave up: $out"
  grep -q "Could not get lock" <<<"$out" || fail "the lock error is not shown: $out"
  local timeouts
  timeouts="$(grep -o 'Lock::Timeout=[0-9]*' "$TMP/apt.log" | cut -d= -f2 | tr '\n' ' ')"
  [ "$timeouts" = "500 300 100 " ] || fail "lock timeouts were '$timeouts', not '500 300 100 '"
}

# A 500 s budget runs out during the wait after the second try (checked at 400 s, next try at
# 500 s): no third try starts with nothing left.
test_starts_no_try_once_the_budget_ran_out() {
  out="$(FAKE_APT_BUSY=1000 FAKE_CLOCK_STEP=100 APT_LOCK_BUDGET_S=500 run 2>&1)" && fail "a lock that never freed passed"
  grep -q "apt stayed busy for 500 s" <<<"$out" || fail "did not say it gave up: $out"
  local timeouts
  timeouts="$(grep -o 'Lock::Timeout=[0-9]*' "$TMP/apt.log" | cut -d= -f2 | tr '\n' ' ')"
  [ "$timeouts" = "400 200 " ] || fail "lock timeouts were '$timeouts', not '400 200 '"
}

for t in test_waits_while_apt_is_busy test_another_error_fails_at_once test_a_lock_file_that_cannot_open_fails_at_once \
  test_gives_up_when_the_budget_is_spent test_starts_no_try_once_the_budget_ran_out; do
  echo "$t"
  setup
  "$t"
  rm -rf "$TMP"
done

if [[ "$FAILED" != 0 ]]; then
  echo "install-browser-deps tests: FAILED"
  exit 1
fi
echo "install-browser-deps tests: passed"
