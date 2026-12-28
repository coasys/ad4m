#!/usr/bin/env node
// `pnpm local:e2e`: starts the local universe and checks it, then stops everything and checks the ports are free.
// Each `--captcha` mode (`off`, `local`, or both as `off,local`; default `off`) runs in a universe of its own:
//   off    an executor and the real custody service make an identity with the email check; the store must hold
//          its key log as vouched. The flow is the one the custody shows: its own email window (`enter-email`) or
//          the identity site's email page in the browser (`check-email-in-browser`).
//   local  first the self-hosted captcha through the Worker's API (no token is refused, a token for another did is
//          refused, a token is accepted once and not twice), then the same identity. Only the browser page can
//          send a captcha token: a custody with its own email window fails here, and says so.
// Flags: --api-only (with `local`: only the captcha checks, no identity), --identity-services <path>,
// --hosting-index <path>, --no-hosting-index, --no-link-server, --no-gateway, --port <name>=<n> (as `pnpm local up`).
// Every service and the executor start on a free port of their own (a `--port` fixes one), so parallel runs do not collide.
// Each universe has a state folder of its own (a fresh `mkdtemp` folder in the system temp dir, deleted after it),
// so a running `pnpm local up` and a second e2e run are untouched. The identity needs ad4m-executor and ad4m-custody (AD4M_EXECUTOR, AD4M_CUSTODY or AD4M_TARGET_DIR).
import { randomUUID } from 'node:crypto';
import { mkdtempSync, rmSync } from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { parseArgs as parseNodeArgs } from 'node:util';

import { parsePortMove, skippedServices } from './args.mjs';
import { freePort } from './processes.mjs';
import { Custody, codeFor, findProgram, localCaptcha, readLog, scidOf, startExecutor, startUniverse, statusOf } from './stack.mjs';

const { values } = parseNodeArgs({
  options: {
    'identity-services': { type: 'string' },
    'hosting-index': { type: 'string' },
    'no-hosting-index': { type: 'boolean' },
    'no-link-server': { type: 'boolean' },
    'no-gateway': { type: 'boolean' },
    'api-only': { type: 'boolean' },
    port: { type: 'string', multiple: true, default: [] },
    captcha: { type: 'string', default: 'off' },
  },
});

const skip = skippedServices(values);

const ports = Object.assign({}, ...values.port.map(parsePortMove));
const modes = values.captcha.split(',');
if (modes.some((m) => m !== 'off' && m !== 'local')) throw new Error(`--captcha is off, local or off,local, not "${values.captcha}".`);

/** `moved` plus a free port for every other service and the executor, all distinct, so parallel runs and other programs on this machine never collide. */
async function freePorts(moved) {
  const ports = { ...moved };
  const taken = new Set(Object.values(moved));
  for (const name of ['store', 'identity-services', 'mail', 'captcha-page', 'link-server', 'gateway', 'hosting-index', 'holochain', 'web-app']) {
    ports[name] ??= await freePort(taken);
  }
  return { ports, executorPort: await freePort(taken) };
}

const startEmail = (services, body) =>
  fetch(`${services['identity-services-worker'].url}/api/vouch/email/start`, { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify(body) });

/** The services are healthy and every started service shows `running`. */
async function checkHealth(universe) {
  const health = await statusOf(universe.state);
  const unhealthy = health.filter((s) => s.state !== 'running');
  if (unhealthy.length) throw new Error(`unhealthy: ${unhealthy.map((s) => `${s.name} (${s.state})`).join(', ')}`);
  return health.map((s) => `${s.name} ${s.url} ${s.state}`);
}

let custody = null;

async function identityPhase(universe, mode) {
  const { services } = universe;
  const credential = randomUUID();
  const executor = await startExecutor(universe.ctx, { custodyCredential: credential, multiUser: false, holochain: false });
  custody = new Custody({ binary: findProgram('ad4m-custody'), executorPort: executor.port, credential });
  const identity = await custody.createIdentity({
    email: `e2e-${Date.now()}@example.test`,
    servicesUrl: services['identity-site'].url,
    codeFor: (address) => codeFor(services.mail.url, address),
    captchaFor: mode === 'local' ? ({ did }) => localCaptcha(services['captcha-page'].url, did) : undefined,
  });
  const log = await readLog(services.store.url, scidOf(identity.did));
  if (log.vouched !== true) throw new Error(`the store holds ${identity.did} with vouched=${JSON.stringify(log.vouched)}, not true`);
  return { did: identity.did, screens: identity.screens, vouched: log.vouched };
}

async function captchaPhase(universe) {
  const { services } = universe;
  const page = services['captcha-page'].url;
  const did = 'did:key:z6MkLocalUniverseCaptchaCheck';
  const email = `captcha-${Date.now()}@example.test`;
  const refused = await startEmail(services, { email, did });
  if (refused.status < 400 || refused.status >= 500) throw new Error(`email/start without a captcha answered ${refused.status}, not a refusal`);
  const other = await localCaptcha(page, 'did:key:z6MkSomeoneElse');
  const wrong = await startEmail(services, { email, did, captcha: other });
  if (wrong.status < 400 || wrong.status >= 500) throw new Error(`email/start with a token for another did answered ${wrong.status}, not a refusal`);
  const captcha = await localCaptcha(page, did);
  const accepted = await startEmail(services, { email, did, captcha });
  if (accepted.status !== 202) throw new Error(`email/start with a valid token answered ${accepted.status}, not 202`);
  const again = await startEmail(services, { email, did, captcha });
  if (again.status < 400 || again.status >= 500) throw new Error(`email/start with a used token answered ${again.status}, not a refusal`);
  await codeFor(services.mail.url, email);
  return { refusedWithoutToken: refused.status, refusedWrongDid: wrong.status, accepted: accepted.status, refusedReuse: again.status, mailCaught: true };
}

let failure;
const results = [];
const held = [];
for (const mode of modes) {
  let universe;
  custody = null;
  const withIdentity = !(mode === 'local' && values['api-only']);
  const stateDir = mkdtempSync(path.join(os.tmpdir(), 'ad4m-local-universe-e2e-'));
  try {
    if (withIdentity && !findProgram('ad4m-custody')) {
      throw new Error('No ad4m-custody found. Set AD4M_CUSTODY or AD4M_TARGET_DIR, or build it: cargo build -p ad4m-custody.');
    }
    universe = await startUniverse({
      stateDir,
      captcha: mode,
      skip,
      identityServices: values['identity-services'],
      hostingIndex: values['hosting-index'],
      ...(await freePorts(ports)),
    });
    const outcome = mode === 'local' ? await captchaPhase(universe) : {};
    if (withIdentity) outcome.identity = await identityPhase(universe, mode);
    results.push({ captcha: mode, ...outcome, services: await checkHealth(universe) });
  } catch (error) {
    failure = error;
  }
  await custody?.stop();
  held.push(...((await universe?.stop()) ?? []).map((service) => service.port));
  rmSync(stateDir, { recursive: true, force: true });
  if (failure) break;
}

if (failure) {
  console.error(`e2e failed: ${failure.message}`);
  process.exit(1);
}
if (held.length) {
  console.error(`e2e failed: ports still held after stop: ${held.join(', ')}`);
  process.exit(1);
}
console.log(JSON.stringify({ results, portsFreeAfterStop: true }, null, 2));
