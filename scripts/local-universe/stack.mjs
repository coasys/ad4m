// The services of the local universe, each a real program on loopback. This module is the API of
// `pnpm local` and can be imported by other repositories (an e2e suite, a `dev:local` script):
//
//   import { startUniverse } from '<ad4m checkout>/scripts/local-universe/stack.mjs';
//   const universe = await startUniverse({ stateDir, captcha: false, ports: { store: 18080 } });
//   universe.services.store.url      // 'http://127.0.0.1:18080'
//   await universe.stop();
//
// Every `start*` function takes the context that `createContext` makes, starts one service detached in
// a process group of its own (its output goes to a log file in the state folder), waits until it
// answers, and returns `{name, url, port, pid, pgid, log, health, stop()}`. A service that needs
// another reads it from `ctx.running` (the services started so far), so start them in the order of
// `startUniverse`. Nothing here imports another repository's source code.
import { createHash, randomBytes, randomUUID } from 'node:crypto';
import { execFileSync, spawnSync } from 'node:child_process';
import { chmodSync, closeSync, existsSync, mkdirSync, openSync, readFileSync, rmSync, statSync, writeFileSync } from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';

import { alive, bootTime, ensureNativeModule, freePort, groupAlive, healthy, isListening, isPortFree, ownsGroup, portOwner, processStart, sameBoot, sleep, spawnService, stopGroup, until } from './processes.mjs';
import { rpcCall } from './rpc.mjs';
import { Custody } from './custody.mjs';
import { publishLocalLanguages } from '../../bootstrap-languages/local/languages.mjs';
import { ROOT, readLocalUniverse } from './universe.mjs';

/** Turnstile's public test keys: the widget always passes and its server check takes any token. */
const TURNSTILE_TEST_SITE_KEY = '1x00000000000000000000AA';
const TURNSTILE_TEST_SECRET_KEY = '1x0000000000000000000000000000000AA';

/** The service names in start order. `stop` goes in reverse. */
export const SERVICE_ORDER = ['mail', 'unyt-joining', 'identity-services-worker', 'store', 'identity-site', 'captcha-page', 'link-server', 'gateway', 'holochain', 'executor'];

const CHECKOUTS = {
  'identity-services': { dirName: 'identity-services', env: 'AD4M_LOCAL_IDENTITY_SERVICES', repo: 'coasys/identity-services', marker: 'wrangler.toml' },
};

export const CAPTCHA_MODES = ['local', 'turnstile', 'off'];

/** `captcha` option to a mode: `local` (default, self-hosted, no network), `turnstile` (test keys, needs network) or `off`. `false` means `off`. */
export function captchaMode(value) {
  if (value === undefined || value === true) return 'local';
  if (value === false) return 'off';
  if (!CAPTCHA_MODES.includes(value)) throw new Error(`Unknown captcha mode "${value}". Use one of: ${CAPTCHA_MODES.join(', ')}.`);
  return value;
}

/** The default state folder:`AD4M_LOCAL_STATE`, else `~/.ad4m-local-universe`. */
export function defaultStateDir(env = process.env) {
  return path.resolve(env.AD4M_LOCAL_STATE || path.join(os.homedir(), '.ad4m-local-universe'));
}

/**
 * Where a sibling checkout is: the flag's path, else the environment variable, else `../<name>` of
 * the ad4m checkout. Throws with the `git clone` command when it is not there.
 */
function resolveCheckout(kind, { flag, env = process.env, root = ROOT } = {}) {
  const spec = CHECKOUTS[kind];
  const dir = path.resolve(flag || env[spec.env] || path.join(root, '..', spec.dirName));
  if (!existsSync(path.join(dir, spec.marker))) {
    throw new Error(
      `No ${spec.dirName} checkout at ${dir}.\n` +
        `Clone it beside this checkout:  git clone https://github.com/${spec.repo}.git ${path.join(root, '..', spec.dirName)}\n` +
        `or point to another checkout with --${kind} <path> or ${spec.env}.`,
    );
  }
  return dir;
}

/** Makes the context every `start*` function takes. Nothing is started and no folder is made. */
export function createContext(options = {}) {
  const root = options.root ?? ROOT;
  const stateDir = path.resolve(options.stateDir ?? defaultStateDir());
  const universe = readLocalUniverse(path.join(root, 'universes.json'));
  const ports = { ...options.ports };
  const skip = new Set(options.skip ?? []);
  const log = options.log ?? ((line) => console.log(line));
  const checkouts = {};
  // The identity services checkout is for their Worker, site and captcha page; a caller that starts none of them needs none.
  if (!['identity-services-worker', 'identity-site', 'captcha-page'].every((name) => skip.has(name))) {
    checkouts['identity-services'] = resolveCheckout('identity-services', { flag: options.identityServices, root });
  }
  const port = (name, fallback) => ports[name] ?? fallback;
  return {
    root,
    stateDir,
    universe,
    checkouts,
    skip,
    log,
    captcha: captchaMode(options.captcha),
    // The Unyt join needs the conductor's network: the stand-in's provisions name the universe's kitsune2 bootstrap.
    holochain: Boolean(options.holochain || options.unytJoining),
    unytJoining: Boolean(options.unytJoining),
    executor: Boolean(options.executor),
    executorPort: options.executorPort ?? 12000,
    ports: {
      store: port('store', universe.store.port),
      'identity-services': port('identity-services', universe['identity-services'].port),
      'link-server': port('link-server', universe['link-server'].port),
      gateway: port('gateway', universe.gateway.port),
      holochain: port('holochain', universe.holochain.port),
      'web-app': port('web-app', universe['web-app'].port),
      mail: port('mail', 8025),
      'captcha-page': port('captcha-page', universe['identity-services'].port + 1),
      'services-worker': ports['services-worker'],
      'relay-login': ports['relay-login'],
      'unyt-joining': ports['unyt-joining'],
    },
    running: {},
  };
}

const dirOf = (ctx, name) => {
  const dir = path.join(ctx.stateDir, name);
  mkdirSync(dir, { recursive: true, mode: 0o700 });
  return dir;
};
const logOf = (ctx, name) => {
  const file = path.join(ctx.stateDir, 'logs', `${name}.log`);
  mkdirSync(path.dirname(file), { recursive: true, mode: 0o700 });
  writeFileSync(file, '');
  return file;
};
const url = (port) => `http://127.0.0.1:${port}`;

/** Secrets made once per state folder, mode 600, never printed. */
function ensureSecrets(stateDir) {
  const file = path.join(stateDir, 'secrets.json');
  mkdirSync(stateDir, { recursive: true, mode: 0o700 });
  const existing = existsSync(file) ? JSON.parse(readFileSync(file, 'utf8')) : null;
  if (existing?.localCaptchaSecret && existing.gatewayReplaceToken && existing.unytJoiningApiKey) return existing;
  const secrets = {
    vouchSigningKey: randomBytes(32).toString('hex'),
    vouchSecret: randomBytes(32).toString('hex'),
    storeCredential: randomBytes(24).toString('hex'),
    adminToken: randomBytes(24).toString('hex'),
    executorAdmin: randomUUID(),
    localCaptchaSecret: randomBytes(32).toString('hex'),
    ...existing,
    storageSecret: existing?.storageSecret ?? randomBytes(32).toString('hex'),
    gatewayReplaceToken: randomBytes(24).toString('hex'),
    // The partner key the Worker sends the joining service stand-in: a local test key, never Unyt's.
    unytJoiningApiKey: existing?.unytJoiningApiKey ?? randomBytes(24).toString('hex'),
    // The Unyt network of this state folder: its alliance DNA differs from every other universe's.
    unytNetworkSeed: existing?.unytNetworkSeed ?? `ad4m-local-${randomUUID()}`,
  };
  writeFileSync(file, JSON.stringify(secrets), { mode: 0o600 });
  chmodSync(file, 0o600);
  return secrets;
}

/** Writes `text` to `file` with mode 600. */
function writeSecretFile(file, text) {
  writeFileSync(file, text, { mode: 0o600 });
  chmodSync(file, 0o600);
}

/** The arguments that start the launcher's own service `kind` (see runner.mjs) with its settings. */
const runnerArgs = (kind, config) => [fileURLToPath(new URL('./runner.mjs', import.meta.url)), kind, JSON.stringify(config)];

/**
 * Registers a started program as the service `name` in `ctx.running` and waits for its health URL (or its port, with `tcp`)
 * while its process lives. On failure it stops the process and says why, with the end of its log.
 * The service holds what `stop()` needs, and `extra`.
 */
async function launch(ctx, name, { port, started, health, tcp = false, extra = {}, timeout = 90_000 }) {
  const service = {
    name,
    url: url(port),
    port,
    pid: started.pid,
    pgid: started.pgid,
    startTime: processStart(started.pid),
    bootTime: bootTime(),
    log: started.log,
    health: { url: health, tcp },
    exited: started.exited,
    stop: () => stopGroup(started.pgid),
    ...extra,
  };
  // Without a start time `down` could not tell this group from a later one: refuse to run it unrecorded.
  if (!service.startTime && !started.exited()) {
    await service.stop().catch(() => {});
    throw new Error(`${name}: cannot read the start time of process ${started.pid} (\`ps -o lstart=\`). The launcher needs \`ps\` on PATH.`);
  }
  ctx.running[name] = service;
  // Recorded before the health wait: a Ctrl-C during it leaves a detached service that `down` must find.
  writeState(ctx);
  try {
    await until(`${name} at ${health}`, () => answers(service), { timeout, abort: abortIfEnded(service) });
  } catch (error) {
    await service.stop().catch(() => {});
    delete ctx.running[name];
    writeState(ctx);
    throw new Error(`${name} did not start: ${error.message}\n--- ${service.log} (end) ---\n${tail(service.log)}`);
  }
  return service;
}

/** An `abort` for `until`: throws once the service's process has ended. */
const abortIfEnded = (service) => () => {
  const ended = service.exited();
  if (ended) throw new Error(`the process ${ended}`);
};

/** Whether a service answers: its port accepts connections (`tcp`) or its health URL answers 2xx. */
const answers = (service) => (service.health.tcp ? isListening(service.port) : healthy(service.health.url));

/** The last `chars` characters of a file. */
function tail(file, chars = 3000) {
  try {
    const text = readFileSync(file, 'utf8');
    return text.slice(-chars);
  } catch {
    return '';
  }
}

/** Runs a command to completion with its output appended to `logFile`; throws with the log's end on failure. */
function runStep(ctx, what, command, args, { cwd, env = {}, logFile }) {
  ctx.log(`  ${what} ...`);
  const fd = openSync(logFile, 'a', 0o600);
  let result;
  try {
    const clean = { ...process.env, CI: 'true', WRANGLER_SEND_METRICS: 'false', ...env };
    delete clean.NODE_ENV;
    result = spawnSync(command, args, { cwd, env: clean, stdio: ['ignore', fd, fd] });
  } finally {
    closeSync(fd);
  }
  if (result.error || result.status !== 0) {
    throw new Error(`${what} failed (${result.error?.message ?? `exit ${result.status}`}). Log: ${logFile}\n${tail(logFile)}`);
  }
}

// ───────────────────────────── programs ─────────────────────────────

/** The newest of `candidates` that exists, or null. */
function newest(candidates) {
  const found = candidates.filter((file) => file && existsSync(file));
  found.sort((a, b) => statSync(b).mtimeMs - statSync(a).mtimeMs);
  return found[0] ?? null;
}

/**
 * Where an ad4m program is: its own environment variable (`AD4M_IDENTITY_STORE`, `AD4M_EXECUTOR`,
 * `AD4M_CUSTODY`), else `AD4M_TARGET_DIR` (a `target/debug` or `target/release` folder), else the newer of
 * `target/release` and `target/debug` of this checkout. Null when none exists.
 */
export function findProgram(name, { root = ROOT, env = process.env } = {}) {
  const own = { 'identity-store': env.AD4M_IDENTITY_STORE, 'ad4m-executor': env.AD4M_EXECUTOR, 'ad4m-custody': env.AD4M_CUSTODY }[name];
  if (own) return existsSync(own) ? path.resolve(own) : null;
  if (env.AD4M_TARGET_DIR) return newest([path.join(env.AD4M_TARGET_DIR, name)]);
  return newest([path.join(root, 'target', 'release', name), path.join(root, 'target', 'debug', name)]);
}

/** The identity store binary; builds it with cargo when none exists. */
function identityStoreBinary(ctx) {
  let binary = findProgram('identity-store', { root: ctx.root });
  if (binary) return binary;
  ctx.log('  identity-store: no build found, running `cargo build -p identity-store` ...');
  const built = spawnSync('cargo', ['build', '-p', 'identity-store'], { cwd: ctx.root, stdio: 'inherit' });
  if (built.status !== 0) throw new Error('`cargo build -p identity-store` failed.');
  binary = findProgram('identity-store', { root: ctx.root });
  if (!binary) throw new Error('cargo built identity-store but no binary is in target/debug.');
  return binary;
}

/** The executor binary. It is not built here: a build needs the Deno snapshot (`pnpm build`) first. */
function executorBinary(ctx) {
  const binary = findProgram('ad4m-executor', { root: ctx.root });
  if (!binary) {
    throw new Error(
      'No ad4m-executor found. Build it (`pnpm build`, then `cargo build --release --bin ad4m-executor` in this checkout), ' +
        'or set AD4M_EXECUTOR (a binary) or AD4M_TARGET_DIR (a target/debug or target/release folder).',
    );
  }
  return binary;
}

/** `pnpm install` in a checkout that lacks its dependencies (the lockfile as it is, devDependencies included). */
function ensureInstalled(ctx, dir, probe, what) {
  if (existsSync(path.join(dir, probe))) return;
  runStep(ctx, `${what}: pnpm install`, 'pnpm', ['install', '--frozen-lockfile'], { cwd: dir, logFile: logOf(ctx, `install-${path.basename(dir)}`) });
  if (!existsSync(path.join(dir, probe))) throw new Error(`${what}: pnpm install ran but ${probe} is still missing in ${dir}.`);
}

// ───────────────────────────── the mailbox ─────────────────────────────

/** The mail catcher: reads the services' logs for mail, shows it on `http://127.0.0.1:8025`. */
export async function startMail(ctx) {
  const dir = dirOf(ctx, 'mail');
  const port = ctx.ports.mail;
  const tails = [path.join(ctx.stateDir, 'logs', 'identity-services-worker.log')];
  const started = spawnService({
    command: process.execPath,
    args: runnerArgs('mail', { port, dir: path.join(dir, 'messages'), tail: tails }),
    log: logOf(ctx, 'mail'),
  });
  return launch(ctx, 'mail', { port, started, health: `${url(port)}/health` });
}

// ───────────────────────────── identity services ─────────────────────────────

/** Where wrangler is: the identity services checkout's own. */
function wranglerBinary(ctx) {
  const dir = ctx.checkouts['identity-services'];
  ensureInstalled(ctx, dir, path.join('node_modules', '.bin', 'wrangler'), 'identity-services');
  return path.join(dir, 'node_modules', '.bin', 'wrangler');
}

/**
 * The Worker's variables as an env file: secrets from the state folder, mail to the log, the captcha as asked, and
 * `storeKey` (the identity store's multikey) as the store whose passes its membrane takes.
 */
function workerVars(ctx, secrets, storeKey) {
  const pageOrigin = url(ctx.ports['captcha-page']);
  const siteOrigin = url(ctx.ports['identity-services']);
  const vars = {
    VOUCH_SIGNING_KEY: secrets.vouchSigningKey,
    VOUCH_SECRET: secrets.vouchSecret,
    VOUCH_STORE_CREDENTIAL: secrets.storeCredential,
    VOUCH_ADMIN_TOKEN: secrets.adminToken,
    // `development` and the log sender: the only pair that Turnstile's test keys and CAPTCHA=off accept.
    ENVIRONMENT: 'development',
    EMAIL_SENDER: 'log',
    VOUCH_START_DELAY_MS: '100',
    // The membrane (`/api/unyt/join`) takes only a pass of this universe's identity store.
    STORE_KEYS: storeKey,
    // The Unyt join (`POST /api/unyt/join`) asks the joining service stand-in of this universe, when it runs.
    ...(ctx.running['unyt-joining']
      ? { JOINING_SERVICE_URL: ctx.running['unyt-joining'].url, JOINING_SERVICE_PARTNER_ID: UNYT_PARTNER_ID, JOINING_SERVICE_API_KEY: secrets.unytJoiningApiKey }
      : {}),
    ...(ctx.captcha === 'turnstile'
      ? { CAPTCHA: 'turnstile', TURNSTILE_SITE_KEY: TURNSTILE_TEST_SITE_KEY, TURNSTILE_SECRET_KEY: TURNSTILE_TEST_SECRET_KEY, CAPTCHA_PAGE_ORIGIN: pageOrigin, CAPTCHA_SITE_ORIGINS: siteOrigin }
      : ctx.captcha === 'local'
        ? { CAPTCHA: 'local', LOCAL_CAPTCHA_SECRET: secrets.localCaptchaSecret, CAPTCHA_PAGE_ORIGIN: pageOrigin, CAPTCHA_SITE_ORIGINS: siteOrigin }
        : { CAPTCHA: 'off' }),
  };
  return Object.entries(vars).map(([key, value]) => `${key}=${value}\n`).join('');
}

/** Every port the universe plans to bind (each service of `ctx.ports`, and the executor's when it is known). `freePort(taken)` adds what it hands out. */
export function reservedPorts(ctx) {
  const ports = [...Object.values(ctx.ports), ctx.executorPort];
  return new Set(ports.filter((port) => Number.isInteger(port)));
}

/** The identity services' Worker under `wrangler dev --local` on an internal port, its D1 database in the state folder. */
export async function startServices(ctx) {
  const dir = dirOf(ctx, 'identity-services');
  const checkout = ctx.checkouts['identity-services'];
  const wrangler = wranglerBinary(ctx);
  const secrets = ensureSecrets(ctx.stateDir);
  const varsFile = path.join(dir, 'worker.vars');
  // The Worker starts before the store (the store reads its vouching key), so the store's key is made here.
  writeSecretFile(varsFile, workerVars(ctx, secrets, storeMultikey(ctx)));
  const persist = path.join(dir, 'worker-state');
  const logFile = logOf(ctx, 'identity-services-worker');
  runStep(ctx, 'identity-services: apply the D1 migrations', wrangler, ['d1', 'migrations', 'apply', 'DB', '--local', '--persist-to', persist], { cwd: checkout, logFile });
  // Neither the Worker's port nor its inspector port may be a port another service or the executor will bind.
  const taken = reservedPorts(ctx);
  const port = ctx.ports['services-worker'] ?? (await freePort(taken));
  const started = spawnService({
    command: wrangler,
    args: ['dev', '--local', '--ip', '127.0.0.1', '--port', String(port), '--inspector-port', String(await freePort(taken)), '--persist-to', persist, '--env-file', varsFile],
    cwd: checkout,
    env: { WRANGLER_SEND_METRICS: 'false', CI: 'true' },
    log: logFile,
  });
  return launch(ctx, 'identity-services-worker', { port, started, health: `${url(port)}/api/vouch/key`, timeout: 180_000 });
}

// ───────────────────────────── identity store ─────────────────────────────

/**
 * The identity store's multikey: its head key is made once (`identity-store keygen` into `store/store-key`, the
 * multikey into `store/store-multikey`) and never remade. Throws when the key exists without its multikey.
 */
function storeMultikey(ctx) {
  const dir = dirOf(ctx, 'store');
  const keyFile = path.join(dir, 'store-key');
  const multikeyFile = path.join(dir, 'store-multikey');
  if (!existsSync(keyFile)) {
    const out = execFileSync(identityStoreBinary(ctx), ['keygen'], { env: { ...process.env, IDENTITY_STORE_KEY: keyFile }, encoding: 'utf8' });
    writeFileSync(multikeyFile, `${out.trim()}\n`);
  }
  if (!existsSync(multikeyFile)) {
    throw new Error(`The store's key ${keyFile} exists but its multikey file ${multikeyFile} is missing. Run \`pnpm local reset\` to start with a new key.`);
  }
  const multikey = readFileSync(multikeyFile, 'utf8').trim();
  if (!multikey) throw new Error(`The store's multikey file ${multikeyFile} is empty. Run \`pnpm local reset\` to start with a new key.`);
  return multikey;
}

/**
 * ad4m's identity-store on `ctx.ports.store`. It makes its head key once (`identity-store keygen`), admits a
 * new key log only with a vouching token that the identity services redeem (`VOUCH_REQUIRED`), and takes the
 * vouching key from the services' `GET /api/vouch/key`. Its multikey is `service.key`.
 */
export async function startStore(ctx) {
  const dir = dirOf(ctx, 'store');
  const binary = identityStoreBinary(ctx);
  const secrets = ensureSecrets(ctx.stateDir);
  const keyFile = path.join(dir, 'store-key');
  // Read before the store starts: a store with no known multikey would run unregistered.
  const multikey = storeMultikey(ctx);
  const credentialFile = path.join(dir, 'vouch-credential');
  writeSecretFile(credentialFile, secrets.storeCredential);
  const port = ctx.ports.store;
  const logFile = logOf(ctx, 'store');
  const started = spawnService({
    command: binary,
    args: ['serve'],
    cwd: dir,
    env: {
      IDENTITY_STORE_DB: path.join(dir, 'store.sqlite'),
      IDENTITY_STORE_KEY: keyFile,
      IDENTITY_STORE_LISTEN: `127.0.0.1:${port}`,
      CORS_ORIGINS: '*',
      // Cheap work and a bucket that does not throttle a person's quick writes.
      POW_BITS: '8',
      IDENTITY_BURST: '100',
      IDENTITY_SERVICES: url(ctx.ports['identity-services']),
      VOUCH_CREDENTIAL_FILE: credentialFile,
      VOUCH_KEYS: '',
      VOUCH_REQUIRED: 'true',
    },
    log: logFile,
  });
  return launch(ctx, 'store', { port, started, health: `${url(port)}/v1/pow`, extra: { key: multikey }, timeout: 60_000 });
}

// ───────────────────────────── identity site ─────────────────────────────

/** A hash of what a checkout holds right now (HEAD, the changed files), so a build is redone only when it changed. */
function checkoutState(dir) {
  const git = (...args) => spawnSync('git', args, { cwd: dir, encoding: 'utf8', maxBuffer: 256 << 20 }).stdout ?? '';
  const hash = createHash('sha256').update(git('rev-parse', 'HEAD')).update(git('status', '--porcelain')).update(git('diff', 'HEAD'));
  // `diff HEAD` leaves out untracked files: their path and content count too.
  for (const file of git('ls-files', '--others', '--exclude-standard', '-z').split('\0').filter(Boolean).sort()) {
    let content = '';
    try {
      content = readFileSync(path.join(dir, file));
    } catch {
      // Gone or unreadable (a dangling link): the path alone stands for it.
    }
    hash.update(`\0${file}\0`).update(content);
  }
  return hash.digest('hex');
}

/** The endpoints the identity site is built with (`COASYS_E2E_ENDPOINTS`): this universe's own services. */
function siteEndpoints(ctx) {
  const store = ctx.running.store;
  const origin = url(ctx.ports['identity-services']);
  const webApp = url(ctx.ports['web-app']);
  const apps = { [webApp]: 'Coasys', [webApp.replace('127.0.0.1', 'localhost')]: 'Coasys' };
  return {
    authDomain: origin,
    identityServices: origin,
    captchaPage: url(ctx.ports['captcha-page']),
    store: store.url,
    storeKey: `did:key:${store.key}`,
    apps,
    // Any app may ask on the local universe, after the page's warning: nobody keeps a real identity here.
    unlistedApps: true,
    // The popup talks to the host the person picks, on this computer.
    connectExtra: ['http://127.0.0.1:*', 'ws://127.0.0.1:*'],
  };
}

/**
 * The identity site (`apps/identity-site` of the identity services checkout) built with `COASYS_ENV=e2e` for these
 * origins and served as Cloudflare Pages serves it: its `_headers` rules applied, and `/api/*` sent to the Worker, on
 * the same origin (`127.0.0.1:8082`). Pages are `/email`, `/create`, `/invite`, `/connect`.
 */
export async function startSite(ctx) {
  const dir = dirOf(ctx, 'identity-services');
  const checkout = ctx.checkouts['identity-services'];
  const site = path.join(checkout, 'apps', 'identity-site');
  ensureInstalled(ctx, site, path.join('node_modules', '.bin', 'vite'), 'identity-site');
  const endpoints = siteEndpoints(ctx);
  const dist = path.join(dir, 'site');
  const stampFile = path.join(dir, 'site.stamp');
  const stamp = createHash('sha256').update(JSON.stringify(endpoints)).update(checkoutState(checkout)).digest('hex');
  if (!existsSync(path.join(dist, 'index.html')) || !existsSync(stampFile) || readFileSync(stampFile, 'utf8') !== stamp) {
    runStep(ctx, 'identity-site: vite build', path.join(site, 'node_modules', '.bin', 'vite'), ['build', '--outDir', dist, '--emptyOutDir'], {
      cwd: site,
      env: { COASYS_ENV: 'e2e', COASYS_E2E_ENDPOINTS: JSON.stringify(endpoints) },
      logFile: logOf(ctx, 'identity-site-build'),
    });
    writeFileSync(stampFile, stamp);
  }
  const port = ctx.ports['identity-services'];
  const started = spawnService({
    command: process.execPath,
    args: runnerArgs('site', { port, dist, upstream: ctx.running['identity-services-worker'].url }),
    log: logOf(ctx, 'identity-site'),
  });
  return launch(ctx, 'identity-site', { port, started, health: `${url(port)}/api/vouch/key`, extra: { emailPage: `${url(port)}/email` } });
}

/** The captcha widget page of the Worker, on a port of its own (the Worker serves it only for its own host). */
export async function startCaptchaPage(ctx) {
  const port = ctx.ports['captcha-page'];
  const started = spawnService({
    command: process.execPath,
    args: runnerArgs('captcha-page', { port, upstream: ctx.running['identity-services-worker'].url }),
    log: logOf(ctx, 'captcha-page'),
  });
  return launch(ctx, 'captcha-page', { port, started, health: `${url(port)}/` });
}

// ───────────────────────────── the Unyt joining service (stand-in) ─────────────────────────────

/** The partner id the Worker sends the joining service stand-in. */
export const UNYT_PARTNER_ID = 'coasys-local';

/** The `ad4m` CLI (it makes the test signer and the provisions). Not built here: it builds with the executor. */
function ad4mCli(ctx) {
  const binary = findProgram('ad4m', { root: ctx.root });
  if (!binary) throw new Error('No ad4m CLI found (it signs the provisions of the Unyt joining stand-in). Build it: `cargo build --release -p ad4m`, or set AD4M_TARGET_DIR.');
  return binary;
}

/**
 * The stand-in for Unyt's joining service (unyt-joining.mjs) on a free port: the Worker's `JOINING_SERVICE_*` name it,
 * so it starts before the Worker. It signs each provision with the test signer of the state folder
 * (`unyt-joining/signer.key`, made by `ad4m unyt testnet-signer`); `service.signer` is that signer's agent key, which
 * the executors of the universe trust (their seed's `unytTrustedSigners`). The provisions name the universe's kitsune2
 * bootstrap and relay. The first agent key that joins becomes the network's progenitor (`unyt-joining/progenitor`).
 */
export async function startUnytJoining(ctx) {
  const dir = dirOf(ctx, 'unyt-joining');
  const ad4m = ad4mCli(ctx);
  const secrets = ensureSecrets(ctx.stateDir);
  const keyFile = path.join(dir, 'signer.key');
  const signer = execFileSync(ad4m, ['unyt', 'testnet-signer', '--key-file', keyFile], { encoding: 'utf8' }).trim();
  if (!/^uhCAk/.test(signer)) throw new Error(`\`ad4m unyt testnet-signer\` printed ${JSON.stringify(signer)}, not an agent key`);
  const apiKeyFile = path.join(dir, 'api-key');
  writeSecretFile(apiKeyFile, secrets.unytJoiningApiKey);
  const port = ctx.ports['unyt-joining'] ?? (await freePort(reservedPorts(ctx)));
  const holochain = url(ctx.ports.holochain);
  const started = spawnService({
    command: process.execPath,
    args: runnerArgs('unyt-joining', {
      port,
      partnerId: UNYT_PARTNER_ID,
      apiKeyFile,
      provision: { ad4m, keyFile, networkSeed: secrets.unytNetworkSeed, progenitorFile: path.join(dir, 'progenitor'), dir: path.join(dir, 'provisions'), networkConfig: { bootstrap_url: holochain, relay_url: holochain } },
    }),
    log: logOf(ctx, 'unyt-joining'),
  });
  return launch(ctx, 'unyt-joining', { port, started, health: `${url(port)}/health`, extra: { signer } });
}

// ───────────────────────────── link server, gateway, Holochain ─────────────────────────────

/**
 * The command line of the link server. It listens on loopback only, and `--auto-admit` admits every agent that proves its
 * key: the local universe has no operator to approve a DID, and only programs on this computer can reach the server.
 * Without it the server runs in allowlist mode and refuses (403) every agent except the first one of a room.
 * `--membrane-store-keys` makes a pass of the universe's identity store (`storeKey`, its multikey) necessary to create a room
 * or to join by auto-admit.
 */
export function linkServerArgs({ entry, port, dir, storeKey }) {
  return [entry, '--port', String(port), '--host', '127.0.0.1', '--data', dir, '--auto-admit', '--membrane-store-keys', storeKey];
}

/**
 * The rooms the link server holds, read from its SQLite file (read-only): per room its id, admin, ACL members, the
 * authors of its commits and the number of commits. Needs the server's own `better-sqlite3`.
 */
export function readLinkServerRooms(ctx) {
  const server = path.join(ctx.root, 'link-server');
  const Database = createRequire(path.join(server, 'package.json'))('better-sqlite3');
  const db = new Database(path.join(ctx.stateDir, 'link-server', 'data.sqlite'), { readonly: true, fileMustExist: true });
  try {
    return db.prepare('SELECT id, admin_did AS admin FROM rooms').all().map((room) => ({
      ...room,
      members: db.prepare('SELECT did FROM acl WHERE room_id = ?').all(room.id).map((row) => row.did),
      authors: db.prepare('SELECT DISTINCT author_did AS did FROM diffs WHERE room_id = ?').all(room.id).map((row) => row.did),
      commits: db.prepare('SELECT COUNT(*) AS n FROM diffs WHERE room_id = ?').get(room.id).n,
    }));
  } finally {
    db.close();
  }
}

/** ad4m's link server (`link-server/`), built with `pnpm --filter @coasys/link-server build` when `dist` is missing. */
export async function startLinkServer(ctx) {
  const dir = dirOf(ctx, 'link-server');
  const server = path.join(ctx.root, 'link-server');
  const entry = path.join(server, 'dist', 'index.js');
  // The build needs the dev dependencies (`tsc`, `@types/node`); a built server needs `better-sqlite3` only.
  const probe = existsSync(entry) ? path.join('node_modules', 'better-sqlite3') : path.join('node_modules', '.bin', 'tsc');
  if (!existsSync(path.join(server, probe))) {
    runStep(ctx, 'link-server: pnpm install', 'pnpm', ['--filter', '@coasys/link-server', 'install', '--frozen-lockfile', '--prod=false'], { cwd: ctx.root, logFile: logOf(ctx, 'install-link-server') });
  }
  // The server loads it at start for its membrane check (`tsc` does not need it).
  ensureIdentityWasm(ctx, 'link-server');
  if (!existsSync(entry)) {
    runStep(ctx, 'link-server: build', 'pnpm', ['--filter', '@coasys/link-server', 'build'], { cwd: ctx.root, logFile: logOf(ctx, 'build-link-server') });
  }
  ensureNativeModule(server, 'better-sqlite3', 'link-server');
  const port = ctx.ports['link-server'];
  // No operator interface: the command line sets none, and settings the shell exports are dropped.
  const operator = { OPERATOR_PORT: undefined, OPERATOR_HOST: undefined, OPERATOR_TOKEN_FILE: undefined, OPERATOR_ORIGINS: undefined };
  const started = spawnService({ command: process.execPath, args: linkServerArgs({ entry, port, dir, storeKey: ctx.running.store.key }), cwd: dir, env: operator, log: logOf(ctx, 'link-server') });
  return launch(ctx, 'link-server', { port, started, health: `${url(port)}/health` });
}

/**
 * The bootstrap store gateway (`bootstrap-store-gateway/`) under `wrangler dev --local`, its R2 bucket in the state folder,
 * with the local universe's languages in it: the executors' language-language and neighbourhood language keep their data here.
 * The languages' bundles name the gateway of `universes.json`, so an executor reaches this one only on that port.
 */
export async function startGateway(ctx) {
  // `GET /?key=<key>` answers 200 with the object's URL for any valid key, stored or not.
  // `REPLACE_TOKEN` lets `publishLocalLanguages` write the languages without a pass, as the deployed bootstrap publish does.
  const replaceToken = ensureSecrets(ctx.stateDir).gatewayReplaceToken;
  const service = await startWorker(ctx, { name: 'gateway', packageName: 'bootstrap-store-gateway', port: ctx.ports.gateway, vars: { REPLACE_TOKEN: replaceToken }, health: '/?key=local-universe-probe', persist: true });
  try {
    await publishLocalLanguages(service.url, undefined, replaceToken);
  } catch (error) {
    await service.stop().catch(() => {});
    delete ctx.running.gateway;
    writeState(ctx);
    throw new Error(`gateway: cannot put the local languages in it: ${error.message}`);
  }
  return service;
}

/**
 * The relay-login service (`relay-login/`) under `wrangler dev --local`, for a test: the local universe has no
 * relay (its seed names none). `vars` are the Worker's settings (`TURN_URLS`, `TURN_SECRET`) besides the store key.
 * Its port is `ctx.ports['relay-login']`.
 */
export async function startRelayLogin(ctx, vars) {
  // It answers no GET: it is up when its port takes connections.
  return startWorker(ctx, { name: 'relay-login', packageName: 'relay-login', port: ctx.ports['relay-login'], vars, health: '', persist: false });
}

/** `@coasys/identity-wasm` (the membrane check of the Workers and the link server), built when `pkg/` is missing. */
function ensureIdentityWasm(ctx, name) {
  if (!existsSync(path.join(ctx.root, 'identity-wasm', 'pkg', 'identity_bg.wasm'))) {
    runStep(ctx, `${name}: pnpm build @coasys/identity-wasm`, 'pnpm', ['--filter', '@coasys/identity-wasm', 'build'], { cwd: ctx.root, logFile: logOf(ctx, 'build-identity-wasm') });
  }
}

/** A Worker of this repository under `wrangler dev --local`; it takes the universe's identity store key. `health` is a GET path that answers 2xx; empty means the port taking connections. */
async function startWorker(ctx, { name, packageName, port, vars, health, persist }) {
  const dir = dirOf(ctx, name);
  // Its own wrangler (a devDependency of the package), so the Worker runs without the identity services checkout.
  const workerPackage = path.join(ctx.root, packageName);
  ensureInstalled(ctx, workerPackage, path.join('node_modules', '.bin', 'wrangler'), packageName);
  const wrangler = path.join(workerPackage, 'node_modules', '.bin', 'wrangler');
  // The worker checks the membrane with the WASM build of `ad4m-identity-core`.
  ensureIdentityWasm(ctx, name);
  const settings = { STORE_KEYS: ctx.running.store.key, ...vars };
  const attempt = (compatibilityDate) => {
    const started = spawnService({
      command: wrangler,
      args: [
        'dev', '--config', path.join(workerPackage, 'wrangler.toml'), '--local', '--ip', '127.0.0.1', '--port', String(port),
        ...(persist ? ['--persist-to', path.join(dir, 'state')] : []),
        ...Object.entries(settings).flatMap(([key, value]) => ['--var', `${key}:${value}`]),
        ...(compatibilityDate ? ['--compatibility-date', compatibilityDate] : []),
      ],
      cwd: dir,
      env: { WRANGLER_SEND_METRICS: 'false', CI: 'true' },
      log: logOf(ctx, name),
    });
    return launch(ctx, name, { port, started, health: `${url(port)}${health}`, tcp: health === '', timeout: 120_000 });
  };
  try {
    return await attempt();
  } catch (error) {
    // The wrangler may bundle a workerd that is older than the date in wrangler.toml; run at the newest date it knows.
    const newestDate = /newest date supported by this server binary is \\?"(\d{4}-\d\d-\d\d)/.exec(String(error.message))?.[1];
    if (!newestDate) throw error;
    ctx.log(`  ${name}: this wrangler supports compatibility dates up to ${newestDate}; starting with that date.`);
    return attempt(newestDate);
  }
}

/** The `kitsune2-bootstrap-srv` program: `AD4M_KITSUNE2_BOOTSTRAP_SRV`, else the pinned one of `.hc-toolchain/bin`. Throws with the install step when there is none. */
function holochainBinary(ctx) {
  const pinned = path.join(ctx.root, '.hc-toolchain', 'bin', 'kitsune2-bootstrap-srv');
  const binary = process.env.AD4M_KITSUNE2_BOOTSTRAP_SRV || pinned;
  if (!existsSync(binary)) {
    throw new Error(`No kitsune2-bootstrap-srv at ${binary}. Install the pinned one with \`bash scripts/install-hc-toolchain.sh\` in ${ctx.root}, or set AD4M_KITSUNE2_BOOTSTRAP_SRV to a binary.`);
  }
  return binary;
}

/** `kitsune2-bootstrap-srv` (bootstrap and relay in one) on the universe's port. */
export async function startHolochainBootstrap(ctx) {
  const binary = holochainBinary(ctx);
  const port = ctx.ports.holochain;
  const started = spawnService({ command: binary, args: ['--listen', `127.0.0.1:${port}`], cwd: dirOf(ctx, 'holochain'), log: logOf(ctx, 'holochain') });
  return launch(ctx, 'holochain', { port, started, health: url(port), tcp: true });
}

// ───────────────────────────── executor ─────────────────────────────

/**
 * The local universe's agent language keeps its files in a folder its `settings.json` names. Each executor on the
 * universe gets the same folder (under `shared`), which is how one finds the profiles of the others. Neighbourhoods and
 * languages are not here: they are in the gateway.
 */
function writeLanguageSettings(dataDir, seedFile, shared) {
  const seed = JSON.parse(readFileSync(seedFile, 'utf8'));
  const storagePath = path.join(shared, 'agents');
  mkdirSync(storagePath, { recursive: true });
  const language = path.join(dataDir, 'ad4m', 'languages', seed.agentLanguage);
  mkdirSync(language, { recursive: true });
  writeFileSync(path.join(language, 'settings.json'), JSON.stringify({ storagePath }));
}

/**
 * The command line and the environment of an executor on `--universe local`. `env` holds only what the launcher
 * sets; `spawnService` puts it over the process environment. The executor binds loopback only: its API
 * (`--localhost true`) and its SFU (`--sfu-bind-addr 127.0.0.1`, so its media stays on this machine). A flag beats
 * the environment variable of the same setting, so `AD4M_LOCALHOST=false` in the process environment changes nothing.
 */
export function executorLaunch({ data, port, origin, holochain, multiUser, custodyCredential, adminCredential, storageSecretFile, store }) {
  return {
    args: [
      'run', '--app-data-path', data, '--universe', 'local', '--port', String(port),
      '--run-holochain', String(holochain), '--run-dapp-server', 'false', '--public-origin', origin, '--localhost', 'true',
      '--sfu-bind-addr', '127.0.0.1',
      ...(multiUser ? ['--enable-multi-user', 'true'] : []),
    ],
    env: {
      AD4M_ADMIN_CREDENTIAL: adminCredential,
      // The executor refuses a credential from both the environment and a file: drop an inherited file setting.
      AD4M_ADMIN_CREDENTIAL_FILE: undefined,
      AD4M_STORAGE_SECRET_FILE: storageSecretFile,
      AD4M_ALLOW_SECRET_ON_DATA_DISK: 'true',
      AD4M_IDENTITY_STORE_URL: store.url,
      AD4M_IDENTITY_STORE_KEYS: store.key,
      ...(custodyCredential ? { AD4M_CUSTODY_CHANNEL: 'true' } : {}),
    },
  };
}

/**
 * The binary's own local seed with the identity services, the link server and the Holochain bootstrap and relay of this
 * universe named in it. The executor adds a membrane to a write to a service its seed names, and a universe on free ports
 * has them elsewhere than the built-in seed's default ports. The gateway stays as the seed has it: the bundles of the
 * seed's languages post to that address, so it is the gateway's port (`startExecutor` checks it). With `unytSigner` (the
 * joining service stand-in's test signer) the seed trusts that signer for the Unyt join instead of the built-in
 * placeholder, as a universe's seed names the signer of its joining service.
 */
export function universeSeed(builtIn, ports, { unytSigner } = {}) {
  return {
    ...builtIn,
    identityServices: url(ports['identity-services']),
    linkServer: url(ports['link-server']),
    ...(ports.holochain ? { holochainBootstrap: url(ports.holochain), holochainRelay: url(ports.holochain) } : {}),
    ...(unytSigner ? { unytTrustedSigners: [unytSigner] } : {}),
  };
}

/**
 * One executor on `--universe local`, signed to this store (`AD4M_IDENTITY_STORE_URL`, `AD4M_IDENTITY_STORE_KEYS`),
 * with the admin credential of the state folder. Options: `port`, `custodyCredential` (opens the desktop custody channel, the
 * first line of stdin), `multiUser` (default true), `holochain` (default: `ctx.holochain`).
 * `service.adminCredential` is the credential.
 */
export async function startExecutor(ctx, { name = 'executor', port = ctx.executorPort, custodyCredential, multiUser = true, holochain = ctx.holochain } = {}) {
  const dir = dirOf(ctx, name);
  const binary = executorBinary(ctx);
  const secrets = ensureSecrets(ctx.stateDir);
  const data = path.join(dir, 'data');
  const store = ctx.running.store;
  if (!(await isPortFree(port))) throw new Error(`The executor port ${port} is taken${portOwner(port) ? ` by ${portOwner(port)}` : ''}. Use --executor-port.`);
  const logFile = logOf(ctx, name);
  // The binary's own local seed (its language bundles must be the ones it was built with), with this universe's
  // identity services and link server of this universe named in it: a binary built before the seed named them gets them here.
  const seedFile = path.join(dir, 'seed.json');
  if (!existsSync(seedFile)) {
    const scratch = path.join(dir, 'init');
    rmSync(scratch, { recursive: true, force: true });
    runStep(ctx, 'executor: init', binary, ['init', '--data-path', scratch, '--universe', 'local'], { cwd: dir, logFile });
    const builtIn = JSON.parse(readFileSync(path.join(scratch, 'mainnet_seed.seed'), 'utf8'));
    writeFileSync(seedFile, JSON.stringify(universeSeed(builtIn, ctx.ports, { unytSigner: ctx.running['unyt-joining']?.signer })));
    rmSync(scratch, { recursive: true, force: true });
  }
  if (!existsSync(path.join(data, 'ad4m'))) {
    runStep(ctx, 'executor: init with the universe seed', binary, ['init', '--data-path', data, '--universe', 'local', '--bootstrap-seed', seedFile], { cwd: dir, logFile });
  }
  // The executor's language-language and neighbourhood language call the seed's gateway: it must be this universe's.
  const seedGateway = JSON.parse(readFileSync(seedFile, 'utf8')).bootstrapStoreGateway;
  if (!ctx.running.gateway || url(ctx.running.gateway.port) !== seedGateway.replace(/\/+$/, '')) {
    throw new Error(`An executor needs the universe's bootstrap store gateway at ${seedGateway} (do not use --no-gateway, and leave the gateway port at its default): its languages are in it.`);
  }
  writeLanguageSettings(data, seedFile, path.join(dirOf(ctx, 'executor'), 'shared'));
  const storageSecret = path.join(dir, 'storage-secret');
  writeSecretFile(storageSecret, `${secrets.storageSecret}\n`);
  const origin = url(port);
  const launchSpec = executorLaunch({ data, port, origin, holochain, multiUser, custodyCredential, adminCredential: secrets.executorAdmin, storageSecretFile: storageSecret, store });
  const started = spawnService({
    command: binary,
    args: launchSpec.args,
    // System languages may write only below the executor's working folder. The shared stores are there,
    // so the executors of one universe find what another published.
    cwd: path.join(dirOf(ctx, 'executor'), 'shared'),
    env: launchSpec.env,
    stdin: custodyCredential ? `${custodyCredential}\n` : undefined,
    log: logFile,
  });
  const service = await launch(ctx, name, { port, started, health: origin, tcp: true, extra: { adminCredential: secrets.executorAdmin }, timeout: 180_000 });
  if (!multiUser) {
    // A single-user executor needs its agent before custody can reach it; a multi-user one makes each person's on sign-up.
    try {
      const agent = await until('the executor API', () => rpcCall(origin, secrets.executorAdmin, 'agent.status'), { timeout: 120_000, interval: 500, abort: abortIfEnded(service) });
      // The agent is made once, with the admin credential as its passphrase. A later start finds it locked.
      if (!agent.isInitialized) await rpcCall(origin, secrets.executorAdmin, 'agent.generate', { passphrase: secrets.executorAdmin }, { timeout: 120_000 });
      else if (!agent.isUnlocked) await rpcCall(origin, secrets.executorAdmin, 'agent.unlock', { passphrase: secrets.executorAdmin }, { timeout: 120_000 });
    } catch (error) {
      await service.stop().catch(() => {});
      delete ctx.running[name];
      throw new Error(`${name}: ${error.message}\n--- ${logFile} (end) ---\n${tail(logFile)}`);
    }
  }
  return service;
}

// ───────────────────────────── the whole universe ─────────────────────────────

/** The file that tells the other commands what runs. */
const stateFile = (stateDir) => path.join(stateDir, 'universe.json');

/** The `AD4M_*` lines an executor on `--universe local` needs, as a shell-sourceable file; `unytSigner` is the joining stand-in's signer. */
function envFileText(store, unytSigner) {
  return [
    '# Written by `pnpm local up`. Source it before `ad4m-executor run --universe local`.',
    `export AD4M_IDENTITY_STORE_URL='${store.url}'`,
    `export AD4M_IDENTITY_STORE_KEYS='${store.key}'`,
    ...(unytSigner ? [`export AD4M_UNYT_TRUSTED_SIGNERS='${unytSigner}'`] : []),
    '',
  ].join('\n');
}

/** The serializable part of a service (no function, no secret). */
function publicRecord(service) {
  const { name, url: serviceUrl, port, pid, pgid, startTime, bootTime: booted, log, health } = service;
  return { name, url: serviceUrl, port, pid, pgid, startTime, bootTime: booted, log, health, ...(service.emailPage ? { emailPage: service.emailPage } : {}) };
}

/** Writes the state file from the running services. */
function writeState(ctx, extra = {}) {
  // The services of SERVICE_ORDER, then the extra executors a caller started under their own names.
  const names = [...SERVICE_ORDER.filter((name) => ctx.running[name]), ...Object.keys(ctx.running).filter((name) => !SERVICE_ORDER.includes(name))];
  const services = names.map((name) => publicRecord(ctx.running[name]));
  const state = {
    startedAt: ctx.startedAt ?? (ctx.startedAt = new Date().toISOString()),
    stateDir: ctx.stateDir,
    captcha: ctx.captcha,
    holochain: ctx.holochain,
    unytJoining: ctx.unytJoining,
    skipped: [...ctx.skip],
    services,
    ...extra,
  };
  mkdirSync(ctx.stateDir, { recursive: true, mode: 0o700 });
  writeFileSync(stateFile(ctx.stateDir), JSON.stringify(state, null, 2), { mode: 0o600 });
  return state;
}

/** The ports `startUniverse` will bind, with the service of each. */
function plannedPorts(ctx) {
  const planned = [
    ['mail', ctx.ports.mail],
    ['store', ctx.ports.store],
    ['identity-site', ctx.ports['identity-services']],
  ];
  if (ctx.captcha !== 'off') planned.push(['captcha-page', ctx.ports['captcha-page']]);
  if (ctx.unytJoining && ctx.ports['unyt-joining']) planned.push(['unyt-joining', ctx.ports['unyt-joining']]);
  if (ctx.ports['services-worker']) planned.push(['identity-services-worker', ctx.ports['services-worker']]);
  if (!ctx.skip.has('link-server')) planned.push(['link-server', ctx.ports['link-server']]);
  if (!ctx.skip.has('gateway')) planned.push(['gateway', ctx.ports.gateway]);
  if (ctx.holochain) planned.push(['holochain', ctx.ports.holochain]);
  if (ctx.executor) planned.push(['executor', ctx.executorPort]);
  return planned;
}

/** Throws one error that names every taken port, the service that wants it and the process that holds it. */
async function checkPorts(ctx) {
  const taken = [];
  for (const [name, port] of plannedPorts(ctx)) {
    if (!(await isPortFree(port))) taken.push(`  port ${port} (${name}) is held by ${portOwner(port) ?? 'a process this user cannot see'}`);
  }
  if (taken.length) {
    throw new Error(`These ports are taken:\n${taken.join('\n')}\nStop that process, or move a port: --port store=<n> (the store's URL reaches the executor through the env file); --no-link-server and --no-gateway leave a service out.`);
  }
}

/**
 * Starts the whole local universe. Options: `stateDir`, `captcha` (false: `CAPTCHA=off`), `holochain`, `unytJoining` (the
 * Unyt joining service stand-in, which the Worker's Unyt join calls; implies `holochain`), `executor`,
 * `executorPort`, `identityServices` (a checkout path), `skip` (`'link-server'`, `'gateway'`, and the identity services'
 * `'identity-services-worker'`, `'identity-site'`, `'captcha-page'`), `ports` (`store`, `mail`, `captcha-page`, `services-worker`, `unyt-joining`, and any other service for tests that
 * start no executor), `log` (a function for progress lines).
 * Writes the state file and the env file. On a failure it stops what it started and rethrows.
 * Returns `{ctx, services, env, state, stop()}`; `stop()` stops every service and returns the ports that are still held.
 */
export async function startUniverse(options = {}) {
  const ctx = createContext(options);
  mkdirSync(ctx.stateDir, { recursive: true, mode: 0o700 });
  chmodSync(ctx.stateDir, 0o700);
  if (ctx.holochain) holochainBinary(ctx);
  if (ctx.unytJoining) ad4mCli(ctx);
  await checkPorts(ctx);
  // Also the executors a caller started with `startExecutor`: the state holds every running service.
  const stop = () => stopFromState(writeState(ctx));
  const step = async (label, fn) => {
    ctx.log(`Starting ${label} ...`);
    const service = await fn(ctx);
    writeState(ctx);
    return service;
  };
  try {
    await step('mail catcher', startMail);
    if (ctx.unytJoining) await step('Unyt joining service (stand-in)', startUnytJoining);
    await step('identity services (Worker)', startServices);
    await step('identity store', startStore);
    writeSecretFile(path.join(ctx.stateDir, 'env'), envFileText(ctx.running.store, ctx.running['unyt-joining']?.signer));
    await step('identity site', startSite);
    if (ctx.captcha !== 'off') await step('captcha page', startCaptchaPage);
    if (!ctx.skip.has('link-server')) await step('link server', startLinkServer);
    if (!ctx.skip.has('gateway')) await step('bootstrap store gateway', startGateway);
    if (ctx.holochain) await step('Holochain bootstrap and relay', startHolochainBootstrap);
    if (ctx.executor) await step('executor', startExecutor);
  } catch (error) {
    ctx.log('Start failed; stopping what started.');
    await stop().catch(() => {});
    throw error;
  }
  const state = writeState(ctx);
  return { ctx, services: ctx.running, env: path.join(ctx.stateDir, 'env'), state, stop };
}

// ───────────────────────────── state, status, stop ─────────────────────────────

/** The state file's content, or null when no universe was started here. */
export function readState(stateDir = defaultStateDir()) {
  const file = stateFile(stateDir);
  let text;
  try {
    text = readFileSync(file, 'utf8');
  } catch (error) {
    if (error.code === 'ENOENT') return null;
    throw new Error(`Cannot read the state record ${file}: ${error.message}. Services of ${stateDir} may still run.`);
  }
  try {
    return JSON.parse(text);
  } catch (error) {
    throw new Error(`The state record ${file} is not valid JSON (${error.message}). Services of ${stateDir} may still run: stop them, then delete the file.`);
  }
}

/**
 * The state of each service of a running (or crashed) universe: `running`, `crashed` (the process is gone),
 * or `unhealthy` (the process lives, its health URL does not answer).
 */
export async function statusOf(state) {
  return Promise.all(
    state.services.map(async (service) => {
      let status;
      if (!isOurs(service) || (!groupAlive(service.pgid) && !alive(service.pid))) status = 'crashed';
      else {
        status = (await answers(service)) ? 'running' : 'unhealthy';
      }
      return { ...service, state: status };
    }),
  );
}

/** Whether any process of the recorded universe lives. */
export function isRunning(state) {
  return Boolean(state) && state.services.some((service) => groupAlive(service.pgid) && isOurs(service));
}

/**
 * Whether the process group a saved record names is still ours (see `ownsGroup`). After a reboot or a long
 * time its group number may belong to another program, which must not be signalled.
 */
function isOurs(service) {
  return ownsGroup(service.startTime, {
    leaderStart: processStart(service.pid),
    groupAlive: groupAlive(service.pgid),
    sameBoot: sameBoot(service.bootTime, bootTime()),
  });
}

/** Stops every service of `state` (reverse start order), then checks that their ports are free. Returns the ports still held. */
export async function stopFromState(state) {
  const order = [...SERVICE_ORDER].reverse();
  const services = [...state.services].sort((a, b) => order.indexOf(a.name) - order.indexOf(b.name));
  for (const service of services) if (isOurs(service)) await stopGroup(service.pgid);
  const held = [];
  for (const service of services) {
    for (let i = 0; i < 20 && !(await isPortFree(service.port)); i++) await sleep(100);
    if (!(await isPortFree(service.port))) held.push({ name: service.name, port: service.port, owner: portOwner(service.port) });
  }
  // A held port may belong to an orphan of a recorded service: keep the record so a later `down` finds it.
  if (!held.length) rmSync(stateFile(state.stateDir), { force: true });
  return held;
}

// ───────────────────────────── mail and identities, for tests and scripts ─────────────────────────────

/** The mails of the catcher (`GET /messages`), newest first; `to` filters by address. */
async function readMail(mailUrl, { to } = {}) {
  const response = await fetch(`${mailUrl}/messages${to ? `?to=${encodeURIComponent(to)}` : ''}`);
  if (!response.ok) throw new Error(`GET ${mailUrl}/messages answered ${response.status}`);
  return response.json();
}

/** The 6-digit code of the newest mail to `to`, waiting up to `timeout` ms for it. */
export async function codeFor(mailUrl, to, { timeout = 30_000 } = {}) {
  const mail = await until(`a mail with a code to ${to}`, async () => (await readMail(mailUrl, { to })).find((m) => m.code), { timeout, interval: 100 });
  return mail.code;
}

/** A key log's page as the store serves it (`GET /v1/logs/{scid}`); its `vouched` is true after a vouched publish. */
export async function readLog(storeUrl, scid) {
  const response = await fetch(`${storeUrl}/v1/logs/${encodeURIComponent(scid)}`);
  if (!response.ok) throw new Error(`GET /v1/logs/${scid}: ${response.status} ${await response.text()}`);
  return response.json();
}

/** The scid of a `did:scid:…` (the last segment of any DID the executor reports). */
export const scidOf = (did) => did.split(':').at(-1);

export { Custody };

/**
 * A token of the `CAPTCHA=local` provider, as its widget page asks for it after the click: the binding of this DID and a
 * fresh nonce goes to `POST /api/captcha/local/token` on the widget page's own host (`services['captcha-page'].url`).
 * Returns `{token, nonce}`, the `captcha` field of `email/start`. A token works once.
 */
export async function localCaptcha(pageUrl, did) {
  const nonce = randomBytes(16).toString('base64url');
  const binding = createHash('sha256').update(`coasys:captcha:v1\n${nonce}\n${did}`).digest('base64url');
  const response = await fetch(`${pageUrl}/api/captcha/local/token`, { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify({ binding }) });
  if (!response.ok) throw new Error(`POST ${pageUrl}/api/captcha/local/token answered ${response.status}`);
  const { token } = await response.json();
  return { token, nonce };
}

/**
 * `moved` plus a free port for every other service and for an executor, all distinct, so parallel runs and other programs on
 * this machine never collide. The gateway keeps the port of `universes.json`: the languages of the seed name it, so an
 * executor reaches it only there (a second universe at the same time fails on that port).
 * Returns `{ports, executorPort}`, the options of the same name of `startUniverse`.
 */
export async function freePorts(moved = {}) {
  const ports = { ...moved };
  const taken = new Set(Object.values(moved));
  for (const name of ['store', 'identity-services', 'mail', 'captcha-page', 'link-server', 'holochain', 'web-app']) {
    ports[name] ??= await freePort(taken);
  }
  const executorPort = await freePort(taken);
  return { ports, executorPort };
}

/**
 * A single-user executor (`startExecutor` with `executorOptions`: `name`, `port`, `holochain`, default false) with its own `ad4m-custody` and a vouched
 * identity made through the email check, the way the desktop's first run makes it, with the captcha of the universe
 * (`local` answers it; `off` needs none). The link server takes a room's creator and a joiner by auto-admit only with a
 * pass of the universe's identity store, and the bootstrap store gateway takes a write only with one; the store gives a
 * pass only to a vouched identity, so an executor that shares a space needs one. Throws when the store does not hold the
 * key log as vouched.
 * Returns `{executor, custody, did, email, screens, vouched}` (`email`: the vouched address). The executor runs in the universe (its `stop` stops it); the caller
 * stops `custody` (on a failure here it is stopped before the throw).
 */
export async function executorWithIdentity(universe, executorOptions = {}) {
  const { ctx, services } = universe;
  const binary = findProgram('ad4m-custody', { root: ctx.root });
  if (!binary) throw new Error('No ad4m-custody found. Set AD4M_CUSTODY or AD4M_TARGET_DIR, or build it: cargo build -p ad4m-custody.');
  const credential = randomUUID();
  const executor = await startExecutor(ctx, { holochain: false, ...executorOptions, custodyCredential: credential, multiUser: false });
  const email = `${executor.name}-${Date.now()}@example.test`;
  const custody = new Custody({ binary, executorPort: executor.port, credential });
  try {
    const identity = await custody.createIdentity({
      email,
      servicesUrl: services['identity-site'].url,
      codeFor: (address) => codeFor(services.mail.url, address),
      captchaFor: ctx.captcha === 'local' ? ({ did }) => localCaptcha(services['captcha-page'].url, did) : undefined,
    });
    const log = await readLog(services.store.url, scidOf(identity.did));
    if (log.vouched !== true) throw new Error(`the store holds ${identity.did} with vouched=${JSON.stringify(log.vouched)}, not true`);
    return { executor, custody, did: identity.did, email, screens: identity.screens, vouched: log.vouched };
  } catch (error) {
    await custody.stop();
    throw error;
  }
}
