#!/usr/bin/env node
// `pnpm local:e2e`: starts the local universe and checks it, then stops everything and checks the ports are free.
// Each `--captcha` mode (`off`, `local`, or both as `off,local`; default `off`) runs in a universe of its own:
//   off    an executor and the real custody service make an identity with the email check; the store must hold
//          its key log as vouched. The flow is the one the custody shows: its own email window (`enter-email`) or
//          the identity site's email page in the browser (`check-email-in-browser`).
//   local  first the self-hosted captcha through the Worker's API (no token is refused, a token for another did is
//          refused, a token is accepted once and not twice), then the same identity. Only the browser page can
//          send a captcha token: a custody with its own email window fails here, and says so.
// Then the sync phase (not with --no-link-server): two executors, each with a vouched identity made as above (the link server
// takes a room's creator and a joiner only with a pass), share a space through the link server, links go both ways,
// and the server's sqlite holds the room.
// Flags: --api-only (with `local`: only the captcha checks and the sync phase, no separate identity phase), --identity-services <path>,
// --hosting-index <path>, --no-hosting-index, --no-link-server, --no-gateway, --port <name>=<n> (as `pnpm local up`).
// Every service and the executor start on a free port of their own (a `--port` fixes one), so parallel runs do not collide,
// except the gateway, which keeps its port of universes.json (the seed's languages name it) and so cannot run twice at once.
// The executors need the gateway: --no-gateway fails the identity and the sync phase.
// Each universe has a state folder of its own (a fresh `mkdtemp` folder in the system temp dir, deleted after it),
// so a running `pnpm local up` and a second e2e run are untouched. The identity and the sync phase need ad4m-executor and ad4m-custody (AD4M_EXECUTOR, AD4M_CUSTODY or AD4M_TARGET_DIR).
import { randomUUID } from 'node:crypto';
import { mkdtempSync, rmSync } from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { parseArgs as parseNodeArgs } from 'node:util';

import { parsePortMove, skippedServices } from './args.mjs';
import { freePort, until } from './processes.mjs';
import { rpcCall } from './rpc.mjs';
import { Custody, codeFor, findProgram, localCaptcha, readLinkServerRooms, readLog, readState, scidOf, startExecutor, startUniverse, statusOf } from './stack.mjs';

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

/**
 * `moved` plus a free port for every other service and the executor, all distinct, so parallel runs and other programs on this machine never collide.
 * The gateway keeps the port of `universes.json`: the languages of the seed name it, so an executor reaches it only there
 * (a second run at the same time fails on that port).
 */
async function freePorts(moved) {
  const ports = { ...moved };
  const taken = new Set(Object.values(moved));
  for (const name of ['store', 'identity-services', 'mail', 'captcha-page', 'link-server', 'hosting-index', 'holochain', 'web-app']) {
    ports[name] ??= await freePort(taken);
  }
  const executorPort = await freePort(taken);
  return { ports, executorPort };
}

const startEmail = (services, body) =>
  fetch(`${services['identity-services-worker'].url}/api/vouch/email/start`, { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify(body) });

/** The services are healthy and every started service, the executors of the phases included, shows `running`. */
async function checkHealth(universe) {
  const health = await statusOf(readState(universe.ctx.stateDir));
  const unhealthy = health.filter((s) => s.state !== 'running');
  if (unhealthy.length) throw new Error(`unhealthy: ${unhealthy.map((s) => `${s.name} (${s.state})`).join(', ')}`);
  return health.map((s) => `${s.name} ${s.url} ${s.state}`);
}

/** The custody services of the running universe; stopped with it. */
let custodies = [];

/**
 * An executor with its own custody and a vouched identity made through the email check (the flow of `identityPhase`).
 * The link server takes a room's creator and a joiner by auto-admit only with a pass of the universe's identity store,
 * and the store gives a pass only to an identity it admitted, so an executor that syncs needs one.
 */
async function executorWithIdentity(universe, mode, executorOptions) {
  const { services } = universe;
  const credential = randomUUID();
  const executor = await startExecutor(universe.ctx, { ...executorOptions, custodyCredential: credential, multiUser: false, holochain: false });
  const custody = new Custody({ binary: findProgram('ad4m-custody'), executorPort: executor.port, credential });
  custodies.push(custody);
  const identity = await custody.createIdentity({
    email: `e2e-${Date.now()}-${executor.name}@example.test`,
    servicesUrl: services['identity-site'].url,
    codeFor: (address) => codeFor(services.mail.url, address),
    captchaFor: mode === 'local' ? ({ did }) => localCaptcha(services['captcha-page'].url, did) : undefined,
  });
  const log = await readLog(services.store.url, scidOf(identity.did));
  if (log.vouched !== true) throw new Error(`the store holds ${identity.did} with vouched=${JSON.stringify(log.vouched)}, not true`);
  return { executor, did: identity.did, screens: identity.screens, vouched: log.vouched };
}

async function identityPhase(universe, mode) {
  const { did, screens, vouched } = await executorWithIdentity(universe, mode, {});
  return { did, screens, vouched };
}

/** How long a link takes to reach the other executor. */
const SYNC_TIMEOUT = 90_000;

/**
 * Two executors share a space through the link server: A publishes a perspective as a neighbourhood with the seed's
 * link language (the one that declares `SERVER_URL`, which is what WE picks), B joins it, and a link added on either
 * side reaches the other. The link server must then hold the room, with both agents as members and authors.
 * The executors share only the agent language's folder (`writeLanguageSettings`): B finds the neighbourhood and the
 * language A made only through the universe's gateway, which the test also reads.
 */
async function syncPhase(universe, mode) {
  const { ctx } = universe;
  // Ports picked now, with the universe up: a port that a service holds is not free.
  const taken = new Set();
  const { executor: a } = await executorWithIdentity(universe, mode, { name: 'executor-a', port: await freePort(taken) });
  const { executor: b } = await executorWithIdentity(universe, mode, { name: 'executor-b', port: await freePort(taken) });
  const call = (executor, method, params) => rpcCall(executor.url, executor.adminCredential, method, params, { timeout: 120_000 });
  const linksOf = (executor, uuid, source) => call(executor, 'perspective.queryLinks', { uuid, source });
  const waitForLink = (executor, uuid, link, what) =>
    until(what, async () => (await linksOf(executor, uuid, link.source)).find((l) => l.data.target === link.target), { timeout: SYNC_TIMEOUT, interval: 100 });

  // The seed's link languages: the first declares SERVER_URL (the server link language), the plain-JS one does not.
  const templates = await call(a, 'runtime.linkLanguageTemplates', {});
  const serverTemplate = templates.find((t) => t.possibleTemplateParams?.includes('SERVER_URL'));
  if (!serverTemplate) throw new Error(`no known link language declares SERVER_URL: ${JSON.stringify(templates.map((t) => [t.address, t.name, t.possibleTemplateParams]))}`);
  const info = await call(a, 'runtime.info', {});
  const room = randomUUID();
  const language = await call(a, 'language.applyTemplate', {
    sourceLanguageHash: serverTemplate.address,
    templateData: JSON.stringify({ SERVER_URL: universe.services['link-server'].url, UID: room }),
  });

  // The creating executor loads the language before the URL exists: the first member of a room is its admin.
  const perspective = await call(a, 'perspective.create', { name: 'e2e-sync' });
  const url = await call(a, 'neighbourhood.publish', { perspectiveUuid: perspective.uuid, linkLanguage: language.address, meta: { links: [] } });
  if (!/^neighbourhood:\/\//.test(url)) throw new Error(`neighbourhood.publish answered ${JSON.stringify(url)}`);
  const gateway = universe.services.gateway.url;
  const inGateway = async (key) => {
    const located = await (await fetch(`${gateway}/?key=${encodeURIComponent(key)}`)).json();
    const object = await fetch(located.url);
    return object.ok ? object.text() : null;
  };
  const neighbourhood = await inGateway(url.slice('neighbourhood://'.length));
  if (!neighbourhood || !JSON.parse(neighbourhood).data) throw new Error(`the gateway does not hold the neighbourhood ${url}: ${neighbourhood}`);
  if (!(await inGateway(`meta-${language.address}`))) throw new Error(`the gateway does not hold the meta of the language ${language.address} A made`);
  if (!(await inGateway(language.address))) throw new Error(`the gateway does not hold the bundle of the language ${language.address} A made`);
  const fromA = { source: 'e2e://sync', predicate: 'e2e://from-a', target: `e2e://a-${randomUUID()}` };
  await call(a, 'perspective.addLink', { uuid: perspective.uuid, link: fromA, status: 'shared' });

  const joined = await call(b, 'neighbourhood.join', { url });
  const usable = ['LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED', 'SYNCED'];
  await until('B to install the link language', async () => usable.includes((await call(b, 'perspective.get', { uuid: joined.uuid }))?.state), { timeout: SYNC_TIMEOUT, interval: 100 });
  await waitForLink(b, joined.uuid, fromA, 'the link of A to reach B');
  const fromB = { source: 'e2e://sync', predicate: 'e2e://from-b', target: `e2e://b-${randomUUID()}` };
  await call(b, 'perspective.addLink', { uuid: joined.uuid, link: fromB, status: 'shared' });
  await waitForLink(a, perspective.uuid, fromB, 'the link of B to reach A');

  const agents = await Promise.all([a, b].map(async (executor) => (await call(executor, 'agent.status', {})).did));
  const rooms = readLinkServerRooms(ctx);
  if (rooms.length !== 1) throw new Error(`the link server holds ${rooms.length} rooms, not 1: ${JSON.stringify(rooms)}`);
  const [held] = rooms;
  for (const did of agents) {
    if (!held.members.includes(did)) throw new Error(`${did} is not a member of the room ${held.id}: ${JSON.stringify(held)}`);
    if (!held.authors.includes(did)) throw new Error(`${did} committed nothing to the room ${held.id}: ${JSON.stringify(held)}`);
  }
  if (held.admin !== agents[0]) throw new Error(`the admin of the room is ${held.admin}, not the creating executor ${agents[0]}`);
  return { linkLanguage: serverTemplate.address, templated: language.address, linkServer: info.universe?.linkServer, room: { adminIsCreator: true, members: held.members.length, commits: held.commits }, aToB: true, bToA: true };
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
  custodies = [];
  const withIdentity = !(mode === 'local' && values['api-only']);
  const needsCustody = withIdentity || !skip.includes('link-server');
  const stateDir = mkdtempSync(path.join(os.tmpdir(), 'ad4m-local-universe-e2e-'));
  try {
    if (needsCustody && !findProgram('ad4m-custody')) {
      throw new Error('No ad4m-custody found. Set AD4M_CUSTODY or AD4M_TARGET_DIR, or build it: cargo build -p ad4m-custody.');
    }
    const planned = await freePorts(ports);
    universe = await startUniverse({
      stateDir,
      captcha: mode,
      skip,
      identityServices: values['identity-services'],
      hostingIndex: values['hosting-index'],
      ports: planned.ports,
      executorPort: planned.executorPort,
    });
    const outcome = mode === 'local' ? await captchaPhase(universe) : {};
    if (withIdentity) outcome.identity = await identityPhase(universe, mode);
    if (!skip.includes('link-server')) outcome.sync = await syncPhase(universe, mode);
    results.push({ captcha: mode, ...outcome, services: await checkHealth(universe) });
  } catch (error) {
    failure = error;
  }
  for (const custody of custodies) await custody.stop();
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
