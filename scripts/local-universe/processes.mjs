// Process helpers of the launcher: ports, waits, detached services and their process groups.
import { execFileSync, spawn } from 'node:child_process';
import { closeSync, mkdirSync, openSync } from 'node:fs';
import net from 'node:net';
import os from 'node:os';
import path from 'node:path';

export const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

/**
 * Polls `read` every `interval` ms until it answers something other than `undefined`, `null` or `false`.
 * A throw counts as "not yet". Rejects with `what` and the last error after `timeout` ms.
 * `abort` is called each round; it may throw to stop the wait (a crashed process).
 */
export async function until(what, read, { timeout = 60_000, interval = 200, abort } = {}) {
  const deadline = Date.now() + timeout;
  let last;
  for (;;) {
    abort?.();
    try {
      const value = await read();
      if (value !== undefined && value !== null && value !== false) return value;
    } catch (error) {
      last = error;
    }
    if (Date.now() > deadline) throw new Error(`Timed out after ${Math.round(timeout / 1000)} s waiting for ${what}${last ? `: ${last.message}` : ''}`);
    await sleep(interval);
  }
}

/**
 * A free TCP port on 127.0.0.1 that is not in `taken`; the port is added to `taken`. The probe closes its listener
 * before it returns, so two calls can get the same port: callers that start several services pass one `taken` set.
 */
export async function freePort(taken = new Set()) {
  for (;;) {
    const port = await new Promise((resolve, reject) => {
      const server = net.createServer();
      server.once('error', reject);
      server.listen(0, '127.0.0.1', () => {
        const { port } = server.address();
        server.close(() => resolve(port));
      });
    });
    if (!taken.has(port)) {
      taken.add(port);
      return port;
    }
  }
}

/** Whether something accepts connections on 127.0.0.1:`port`. */
export function isListening(port, host = '127.0.0.1') {
  return new Promise((resolve) => {
    const socket = net.connect({ port, host });
    socket.once('connect', () => (socket.destroy(), resolve(true)));
    socket.once('error', () => resolve(false));
  });
}

/** Whether `port` can be bound on loopback (on every address a service may use, `0.0.0.0` too). */
export async function isPortFree(port) {
  for (const host of ['127.0.0.1', '0.0.0.0']) {
    const free = await new Promise((resolve) => {
      const server = net.createServer();
      server.once('error', () => resolve(false));
      server.listen(port, host, () => server.close(() => resolve(true)));
    });
    if (!free) return false;
  }
  return true;
}

/** The program that listens on `port`, as `name (pid N)`, or null when it cannot be told. */
export function portOwner(port) {
  try {
    const out = execFileSync('ss', ['-ltnpH', `sport = :${port}`], { encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'] });
    const match = /users:\(\("([^"]+)",pid=(\d+)/.exec(out);
    if (match) return `${match[1]} (pid ${match[2]})`;
  } catch {
    // `ss` missing or not allowed to see the process.
  }
  return null;
}

/** Fetches `url` and answers true when the status is 2xx. */
export async function healthy(url, { timeout = 2000 } = {}) {
  try {
    const response = await fetch(url, { signal: AbortSignal.timeout(timeout), redirect: 'manual' });
    await response.body?.cancel();
    return response.ok;
  } catch {
    return false;
  }
}

/**
 * Throws with the fix when the native module `name` of `dir` was built for another Node than the one that runs this launcher.
 * A module that exports a class (`better-sqlite3`) loads its binary only in the constructor, so the check makes an in-memory instance.
 */
export function ensureNativeModule(dir, name, what) {
  try {
    execFileSync(process.execPath, ['-e', `const m = require(${JSON.stringify(name)}); if (typeof m === 'function') new m(':memory:').close();`], { cwd: dir, stdio: ['ignore', 'ignore', 'pipe'], encoding: 'utf8' });
  } catch (error) {
    const said = String(error.stderr ?? error.message);
    if (/NODE_MODULE_VERSION/.test(said)) {
      throw new Error(
        `${what}: ${name} was built for another Node than ${process.version}, the one that runs this launcher.\n` +
          `Fix: run \`pnpm rebuild ${name}\` in ${dir} (with this Node), or start the launcher with the Node that installed it.`,
      );
    }
    throw new Error(`${what}: ${name} does not load in ${dir}: ${said.split('\n').find((line) => /^\w*Error:/.test(line)) ?? said.trim()}`);
  }
}

/** Whether a process with `pid` exists (a zombie of this process counts as gone only after it was reaped). */
export function alive(pid) {
  if (!pid) return false;
  try {
    process.kill(pid, 0);
    return true;
  } catch (error) {
    return error.code === 'EPERM';
  }
}

/** Whether any member of the process group `pgid` exists. */
export function groupAlive(pgid) {
  if (!pgid) return false;
  try {
    process.kill(-pgid, 0);
    return true;
  } catch (error) {
    return error.code === 'EPERM';
  }
}

/** The start time of process `pid` as `ps` prints it (`ps -o lstart=`, on Linux and macOS), or null when there is no such process. */
export function processStart(pid) {
  if (!pid) return null;
  try {
    return execFileSync('ps', ['-o', 'lstart=', '-p', String(pid)], { encoding: 'utf8', env: { ...process.env, LC_ALL: 'C' }, stdio: ['ignore', 'pipe', 'ignore'] }).trim() || null;
  } catch {
    return null;
  }
}

/**
 * Whether a saved process record still names the process it was made for: the recorded start time equals the current
 * one. A process that is gone (`current` null) or reused by another program (a different start time) is not ours.
 */
export function sameProcess(recordedStart, currentStart) {
  return Boolean(currentStart) && recordedStart === currentStart;
}

/** When this computer booted, in whole seconds since the epoch (it moves by a second or so between reads). */
export function bootTime() {
  return Math.round(Date.now() / 1000 - os.uptime());
}

/** Whether two `bootTime()` readings name one boot. */
export const sameBoot = (a, b) => Number.isFinite(a) && Number.isFinite(b) && Math.abs(a - b) < 60;

/**
 * Whether a saved service record still names a process group of ours. A live leader is ours only with the recorded
 * start time (that check needs no boot reading, so a step of the wall clock does not lose a running service). A gone
 * leader leaves the group ours while it has members and the boot is the record's: within one boot the kernel does not
 * reuse a pid as a group id while that group exists. `leaderStart` is `processStart(pid)`, `groupAlive` is
 * `groupAlive(pgid)`, `sameBoot` compares `bootTime()` with the record's.
 */
export function ownsGroup(recordedStart, { leaderStart, groupAlive: members, sameBoot }) {
  if (leaderStart) return sameProcess(recordedStart, leaderStart);
  return Boolean(sameBoot && members);
}

/**
 * Starts a program detached in a process group of its own, its output appended to `log`. It outlives this process.
 * Returns `{pid, pgid, log, exited()}`; `exited()` is the exit text once the child has ended (while this process lives), else null.
 */
export function spawnService({ command, args = [], cwd, env = {}, log, stdin }) {
  mkdirSync(path.dirname(log), { recursive: true });
  const fd = openSync(log, 'a', 0o600);
  const clean = { ...process.env, ...env };
  delete clean.NODE_ENV;
  let ended = null;
  const child = spawn(command, args, { cwd, env: clean, detached: true, stdio: [stdin === undefined ? 'ignore' : 'pipe', fd, fd] });
  closeSync(fd);
  child.on('exit', (code, signal) => {
    ended = signal ? `killed by ${signal}` : `exited with code ${code}`;
  });
  child.on('error', (error) => {
    ended = `did not start: ${error.message}`;
  });
  if (stdin !== undefined) child.stdin.end(stdin);
  child.unref();
  return { pid: child.pid, pgid: child.pid, log, exited: () => ended };
}

/** Stops a process group: SIGTERM, then SIGKILL after `ms`. Resolves once no member is left (or says so by throwing). */
export async function stopGroup(pgid, ms = 10_000, kill = (...args) => process.kill(...args)) {
  if (!groupAlive(pgid)) return;
  if (!signalGroup(pgid, 'SIGTERM', kill)) return;
  const deadline = Date.now() + ms;
  while (groupAlive(pgid) && Date.now() < deadline) await sleep(100);
  if (groupAlive(pgid)) {
    if (!signalGroup(pgid, 'SIGKILL', kill)) return;
    const killDeadline = Date.now() + 5000;
    while (groupAlive(pgid) && Date.now() < killDeadline) await sleep(50);
    if (groupAlive(pgid)) throw new Error(`Process group ${pgid} did not stop after SIGKILL.`);
  }
}

/** Signals a group; false when it is already gone (`ESRCH`). Any other error (`EPERM`) is thrown. */
function signalGroup(pgid, signal, kill) {
  try {
    kill(-pgid, signal);
    return true;
  } catch (error) {
    if (error.code === 'ESRCH') return false;
    throw error;
  }
}
