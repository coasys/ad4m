#!/usr/bin/env node
// `pnpm local:e2e`: starts the local universe and checks it, then stops everything and checks the ports are free.
// Each `--captcha` mode (`off`, `local`, or both as `off,local`; default `off`) runs in a universe of its own:
//   off    an executor and the real custody service make an identity with the email check; the store must hold
//          its key log as vouched. The flow is the one the custody shows: its own email window (`enter-email`) or
//          the identity site's email page in the browser (`check-email-in-browser`).
//   local  first the self-hosted captcha through the Worker's API (no token is refused, a token for another did is
//          refused, a token is accepted once and not twice), then the same identity. Only the browser page can
//          send a captcha token: a custody with its own email window fails here, and says so.
// Then the sync phase (not with --no-link-server): two executors, each with a vouched identity made as above
// (`executorWithIdentity` of stack.mjs, which scripts/browser-live-world.mjs uses too; the link server takes a room's
// creator and a joiner only with a pass), share a space through the link server, links go both ways,
// and the server's sqlite holds the room.
// Then the Unyt join phase (`unytPhase`; in the first mode only, not with --no-unyt): an executor with a vouched identity
// joins Unyt through the real identity services, whose Worker asks the universe's joining service stand-in
// (unyt-joining.mjs); refused without a Coasys ID and with an email it did not vouch, then joined with a live cell.
// Flags: --api-only (with `local`: only the captcha checks and the sync phase, no separate identity phase), --identity-services <path>,
// --no-link-server, --no-gateway, --no-unyt, --port <name>=<n> (as `pnpm local up`).
// Every service and the executor start on a free port of their own (a `--port` fixes one), so parallel runs do not collide,
// except the gateway, which keeps its port of universes.json (the seed's languages name it) and so cannot run twice at once.
// The executors need the gateway: --no-gateway fails the identity and the sync phase.
// Each universe has a state folder of its own (a fresh `mkdtemp` folder in the system temp dir, deleted after it),
// so a running `pnpm local up` and a second e2e run are untouched. The identity and the sync phase need ad4m-executor and ad4m-custody (AD4M_EXECUTOR, AD4M_CUSTODY or AD4M_TARGET_DIR);
// the Unyt phase also the `ad4m` CLI (beside the executor) and kitsune2-bootstrap-srv (.hc-toolchain or AD4M_KITSUNE2_BOOTSTRAP_SRV).
import { randomUUID } from 'node:crypto';
import { mkdtempSync, readFileSync, rmSync } from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { parseArgs as parseNodeArgs } from 'node:util';

import { parsePortMove, skippedServices } from './args.mjs';
import { freePort, until } from './processes.mjs';
import { rpcCall } from './rpc.mjs';
import { UNYT_PARTNER_ID, codeFor, executorWithIdentity, findProgram, freePorts, localCaptcha, readLinkServerRooms, readState, startExecutor, startUniverse, statusOf } from './stack.mjs';

const { values } = parseNodeArgs({
  options: {
    'identity-services': { type: 'string' },
    'no-link-server': { type: 'boolean' },
    'no-gateway': { type: 'boolean' },
    'api-only': { type: 'boolean' },
    'no-unyt': { type: 'boolean' },
    port: { type: 'string', multiple: true, default: [] },
    captcha: { type: 'string', default: 'off' },
  },
});

const skip = skippedServices(values);

const ports = Object.assign({}, ...values.port.map(parsePortMove));
const modes = values.captcha.split(',');
if (modes.some((m) => m !== 'off' && m !== 'local')) throw new Error(`--captcha is off, local or off,local, not "${values.captcha}".`);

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

/** `executorWithIdentity` of stack.mjs (the captcha is the universe's), its custody kept to stop with the universe. */
async function identified(universe, executorOptions) {
  const made = await executorWithIdentity(universe, executorOptions);
  custodies.push(made.custody);
  return made;
}

async function identityPhase(universe) {
  const { did, screens, vouched } = await identified(universe, {});
  return { did, screens, vouched };
}

/** How long a link takes to reach the other executor. */
const SYNC_TIMEOUT = 90_000;

/**
 * Two executors share a space through the link server: A publishes a perspective as a neighbourhood with the seed's
 * link language (the one that declares `SERVER_URL`, which is what an app picks), B joins it, and a link added on either
 * side reaches the other. The link server must then hold the room, with both agents as members and authors.
 * The executors share only the agent language's folder (`writeLanguageSettings`): B finds the neighbourhood and the
 * language A made only through the universe's gateway, which the test also reads.
 */
async function syncPhase(universe) {
  const { ctx } = universe;
  // Ports picked now, with the universe up: a port that a service holds is not free.
  const taken = new Set();
  const { executor: a } = await identified(universe, { name: 'executor-a', port: await freePort(taken) });
  const { executor: b } = await identified(universe, { name: 'executor-b', port: await freePort(taken) });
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

/** How long the alliance cell may take to install and answer after the join. */
const UNYT_INSTALL_TIMEOUT = 240_000;

/** The lines of a service's log that match `pattern`. */
const logLines = (file, pattern) => readFileSync(file, 'utf8').split('\n').filter((line) => pattern.test(line));

/** The RPC error of `promise`, which must fail. */
async function refusalOf(promise, what) {
  try {
    const result = await promise;
    throw Object.assign(new Error(`${what} succeeded: ${JSON.stringify(result)}`), { unexpected: true });
  } catch (error) {
    if (error.unexpected) throw error;
    return error;
  }
}

/**
 * The Unyt join through the real identity services (not with --no-unyt; in the first `--captcha` mode only). The only
 * program that is not the real one is the joining service (unyt-joining.mjs), which signs real provisions with a local
 * test signer that the executors' seed trusts.
 *   1. An executor with no Coasys ID is refused by its own executor (`this executor must join a Coasys ID first`),
 *      before any request: the Worker's log has no join line for it.
 *   2. An executor with a vouched identity asks with another email: the Worker refuses it `email-not-vouched` (403),
 *      and the executor's error keeps that `data.code`; the joining service gets nothing.
 *   3. The same executor asks with its vouched email: the Worker checks the membrane, the agent signature and the vouch,
 *      and asks the joining service, which takes the partner key and the attested email; the executor verifies the
 *      provision (its signer, the DNA hash), stores it and installs the alliance cell. `runtime.unytStatus` must say
 *      joined with the provision's DNA hash live, and read its ledger from the cell (a zome call); as the network's
 *      first agent it then writes the network's definition and the HF unit (`runtime.unytInitializeNetwork`, zome calls).
 */
async function unytPhase(universe) {
  const { ctx, services } = universe;
  const began = Date.now();
  const workerLog = services['identity-services-worker'].log;
  const joiningLog = services['unyt-joining'].log;
  // The Worker's own request log: one JSON line per request, with its status and correlation id.
  const workerJoins = () => logLines(workerLog, /"path":"\/api\/unyt\/join"/);
  const standInJoins = () => logLines(joiningLog, /^join /);
  const call = (executor, method, params) => rpcCall(executor.url, executor.adminCredential, method, params, { timeout: 120_000 });
  const taken = new Set();

  // 1. No Coasys ID: a single-user executor that never made one (its conductor runs: the join makes the agent key first).
  const bare = await startExecutor(ctx, { name: 'executor-unyt-bare', port: await freePort(taken), multiUser: false, holochain: true });
  const bareRefusal = await refusalOf(call(bare, 'runtime.unytJoin', { email: 'nobody@example.test' }), 'a join without a Coasys ID');
  if (bareRefusal.code !== 403 || !/must join a Coasys ID first/.test(bareRefusal.message)) {
    throw new Error(`a join without a Coasys ID answered ${bareRefusal.code} ${bareRefusal.message}, not 403 "must join a Coasys ID first"`);
  }

  // 2. A vouched identity with an email it did not vouch. Its Worker line is the sentinel for step 1: the Worker logs in
  // order, so once this line is there, a join of step 1 would be too.
  const { executor, did, email } = await identified(universe, { name: 'executor-unyt', port: await freePort(taken), holochain: true });
  const wrongEmail = `not-${email}`;
  const wrong = await refusalOf(call(executor, 'runtime.unytJoin', { email: wrongEmail }), 'a join with an email the identity did not vouch');
  if (wrong.code !== 403 || wrong.data?.code !== 'email-not-vouched') {
    throw new Error(`a join with an unvouched email answered ${wrong.code} ${JSON.stringify(wrong.data)} (${wrong.message}), not 403 with data.code email-not-vouched`);
  }
  const afterWrong = await until('the Worker to log the refused join', async () => {
    const lines = workerJoins();
    return lines.length ? lines : null;
  }, { timeout: 10_000, interval: 100 });
  if (afterWrong.length !== 1) throw new Error(`the Worker logged ${afterWrong.length} joins, not the 1 refused one (the executor without a Coasys ID must send none): ${afterWrong.join(' | ')}`);
  if (!afterWrong[0].includes('"status":403') || (wrong.data.correlationId && !afterWrong[0].includes(wrong.data.correlationId))) {
    throw new Error(`the Worker's join line is not the 403 of correlation ${wrong.data.correlationId}: ${afterWrong[0]}`);
  }
  if (standInJoins().length) throw new Error(`the joining service got a join for an unvouched email: ${standInJoins().join(' | ')}`);

  // 3. The join.
  const agentKey = await call(executor, 'runtime.unytAgentKey', {});
  const joinStarted = Date.now();
  const answer = await call(executor, 'runtime.unytJoin', { email });
  const joinMs = Date.now() - joinStarted;
  const taken1 = standInJoins();
  if (taken1.length !== 1 || !taken1[0].includes(`agent=${agentKey}`) || !taken1[0].includes(`partner=${UNYT_PARTNER_ID}`) || !taken1[0].includes(`reference=${did}`)) {
    throw new Error(`the joining service did not log one join of ${agentKey} by ${UNYT_PARTNER_ID} for ${did}: ${taken1.join(' | ')}`);
  }
  const joinLines = workerJoins();
  if (joinLines.length !== 2 || !joinLines[1].includes('"status":200')) throw new Error(`the Worker did not log the join as its second one, answered 200: ${joinLines.join(' | ')}`);
  const signed = logLines(joiningLog, /^signed /);
  const dnaHash = /dnaHash=(\S+)/.exec(signed.at(-1) ?? '')?.[1];
  if (!dnaHash) throw new Error(`the joining service logged no signed provision: ${readFileSync(joiningLog, 'utf8')}`);
  if (!logLines(joiningLog, /^provision session=.* -> 200/).length) throw new Error('the Worker did not fetch the provision from the joining service');
  const status = await until('the alliance cell to run with the provision\'s DNA and read its ledger', async () => {
    const now = await call(executor, 'runtime.unytStatus', {});
    if (now.installError) throw new Error(`the Unyt install failed: ${now.installError}`);
    return now.joined && now.dnaHash && now.dnaHash === now.expectedDnaHash && now.ledger ? now : null;
  }, { timeout: UNYT_INSTALL_TIMEOUT, interval: 100 });
  if (status.expectedDnaHash !== dnaHash) throw new Error(`the executor expects DNA ${status.expectedDnaHash}, the joining service signed for ${dnaHash}`);
  const liveMs = Date.now() - joinStarted;
  const network = await call(executor, 'runtime.unytInitializeNetwork', {});
  const units = (network?.units ?? []).map((unit) => unit.unit_symbol);
  if (!units.includes('HF')) throw new Error(`runtime.unytInitializeNetwork answered no HF unit: ${JSON.stringify(network)}`);
  return {
    refusedWithoutCoasysId: { code: bareRefusal.code, message: bareRefusal.message, workerJoinLines: 0 },
    refusedUnvouchedEmail: { code: wrong.code, dataCode: wrong.data.code, correlationId: wrong.data.correlationId ?? null, joiningServiceJoins: 0, workerLine: afterWrong[0] },
    joined: { answer, agentKey, did, dnaHash: status.dnaHash, expectedDnaHash: status.expectedDnaHash, joined: status.joined, bootstrapUrl: status.bootstrapUrl, ledger: Boolean(status.ledger), units, workerLine: workerJoins().at(-1), joiningServiceLine: taken1[0], signedLine: signed.at(-1) },
    ms: { join: joinMs, joinToLiveCell: liveMs, phase: Date.now() - began },
  };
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
for (const [index, mode] of modes.entries()) {
  let universe;
  custodies = [];
  const withIdentity = !(mode === 'local' && values['api-only']);
  // Once per run: the join does not depend on the captcha mode.
  const withUnyt = !values['no-unyt'] && index === 0;
  const needsCustody = withIdentity || withUnyt || !skip.includes('link-server');
  const stateDir = mkdtempSync(path.join(os.tmpdir(), 'ad4m-local-universe-e2e-'));
  try {
    if (needsCustody && !findProgram('ad4m-custody')) {
      throw new Error('No ad4m-custody found. Set AD4M_CUSTODY or AD4M_TARGET_DIR, or build it: cargo build -p ad4m-custody.');
    }
    const planned = await freePorts(ports);
    universe = await startUniverse({
      stateDir,
      captcha: mode,
      unytJoining: withUnyt,
      skip,
      identityServices: values['identity-services'],
      ports: planned.ports,
      executorPort: planned.executorPort,
    });
    const outcome = mode === 'local' ? await captchaPhase(universe) : {};
    if (withIdentity) outcome.identity = await identityPhase(universe);
    if (!skip.includes('link-server')) outcome.sync = await syncPhase(universe);
    if (withUnyt) outcome.unyt = await unytPhase(universe);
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
