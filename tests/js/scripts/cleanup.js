// Cleanup script: kill ad4m-executor processes that listen on a registered
// port, NOT by name.
// Killing by name (e.g. pkill / kill-process-by-name) would kill executors
// belonging to OTHER concurrent CI jobs on the same machine.
// Each test file uses dynamically allocated ports (via getFreePorts), so we
// rely on the port registry written by helpers/ports.ts to know which ports
// to kill between test runs.

import { execFileSync } from 'child_process';
import fs from 'fs';
import path from 'path';
import { fileURLToPath } from 'url';

const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);

// ---------------------------------------------------------------------------
// Port registry: written by getFreePorts/registerPorts in helpers/ports.ts.
// Lives at tst-tmp/active-ports.json (relative to tests/js/).
// If a test is force-killed without running after(), stale entries remain
// and cleanup.js kills an executor that still listens on one of them.
// A stale port nobody listens on kills nothing.
// ---------------------------------------------------------------------------
const REGISTRY_PATH = path.resolve(__dirname, '..', 'tst-tmp', 'active-ports.json');

function readRegistry() {
  try {
    if (fs.existsSync(REGISTRY_PATH)) {
      return JSON.parse(fs.readFileSync(REGISTRY_PATH, 'utf8'));
    }
  } catch { /* ignore */ }
  return [];
}

const registryPorts = readRegistry();

// ---------------------------------------------------------------------------
// Kill listeners on registered ports.
// `lsof -ti:<port>` matches any socket with that number at either end, so a
// client's ephemeral local port (or a connection to that number) is a match.
// Only a process that listens is killed. The port is read from a JSON file,
// so it is one argv to lsof, never a shell string.
// A registered port with no listener kills nothing.
// ---------------------------------------------------------------------------
function listenerPids(port) {
  let out;
  try {
    out = execFileSync('lsof', ['-ti', `tcp:${port}`, '-sTCP:LISTEN'], {
      encoding: 'utf8',
      stdio: ['ignore', 'pipe', 'ignore'],
    });
  } catch {
    return [];
  }
  return out.split('\n').map((line) => line.trim()).filter((pid) => /^[1-9][0-9]*$/.test(pid));
}

function commandName(pid) {
  try {
    return execFileSync('ps', ['-o', 'comm=', '-p', pid], {
      encoding: 'utf8',
      stdio: ['ignore', 'pipe', 'ignore'],
    }).trim();
  } catch {
    return '';
  }
}

function cleanup() {
  let killed = 0;
  for (const port of registryPorts) {
    // Not a shell, but still only a TCP port number: the file is JSON.
    if (!Number.isInteger(port) || port < 1 || port > 65535) continue;
    for (const pid of listenerPids(port)) {
      const comm = commandName(pid);
      try {
        execFileSync('kill', ['-9', pid], { stdio: 'ignore' });
      } catch {
        continue;
      }
      killed++;
      console.log(`cleanup: port ${port} -> kill pid ${pid} (${comm})`);
    }
  }

  // Clear the registry once we've processed it (avoids killing stale entries
  // from a completely different run if the file wasn't cleaned up).
  if (registryPorts.length > 0) {
    try { fs.unlinkSync(REGISTRY_PATH); } catch { /* non-fatal */ }
  }

  if (killed > 0) {
    const noun = killed === 1 ? 'process' : 'processes';
    console.log(`cleanup: killed ${killed} ${noun}`);
  }
}

cleanup();
