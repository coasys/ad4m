// `sfu.getConfig` on the web executor: the call config a client needs to build
// a session — always mesh (the tab hosts no SFU), the stored policy's
// maxMeshParticipants, and the boot config's `iceServers` handed out per member
// (a relay's shared `secret` mints the caller's own TURN credential).
//
//   bash scripts/web-executor/build.sh         # once: web-executor/pkg/node
//   (cd core && pnpm run build)                # once: core/lib
//   node tests/web-executor/sfu-config.test.mjs

import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import path from 'node:path';

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(here, '../..');
const fail = (msg) => { throw new Error(msg); };
const URL_ = 'http://web-executor.invalid';
const mainnetSeed = JSON.parse(readFileSync(path.join(root, 'rust-executor/src/mainnet_seed.json'), 'utf8'));

let Ad4mClient, startWebExecutor;
async function setUp() {
  ({ Ad4mClient } = await import(path.join(root, 'core/lib/index.js')));
  ({ startWebExecutor } = await import(path.join(root, 'web-executor/js/node.ts')));
}

// agent.generate needs the language-language, which only the seed carries.
const boot = async (config) => {
  const host = await startWebExecutor({
    config: { seed: mainnetSeed, languageLanguageOnly: true, ...config },
    quiet: true,
    logLevel: 'error',
  });
  const ad4m = new Ad4mClient(URL_, '', { webSocketImpl: host.WorkerSocket });
  const { did } = await ad4m.agent.generate('sfu-config-pass');
  return { host, ad4m, did };
};

const cases = [
  ['no iceServers configured: mesh mode, empty list (the SDK falls back to public STUN)', async () => {
    const { host, ad4m } = await boot({});
    try {
      const config = await ad4m.neighbourhood.sfuGetConfig('neighbourhood://no-such-neighbourhood');
      if (config.mode !== 'mesh') fail(`mode: ${config.mode}`);
      if (config.maxMeshParticipants !== 4) fail(`maxMeshParticipants: ${config.maxMeshParticipants}`);
      // An empty ice_servers is omitted on the wire (`skip_serializing_if`), so the client
      // sees `undefined` — which the SDK reads as "fall back to public STUN".
      if (config.iceServers !== undefined && config.iceServers.length !== 0) {
        fail(`iceServers: ${JSON.stringify(config.iceServers)}`);
      }
      return `mode=mesh maxMeshParticipants=4 iceServers=[]`;
    } finally {
      ad4m.close?.();
      await host.terminate();
    }
  }],

  ['configured iceServers: the STUN entry passes through, the TURN secret mints for the caller', async () => {
    const { host, ad4m, did } = await boot({
      iceServers: [
        { urls: ['stun:stun.l.google.com:19302'] },
        { urls: ['turns:turn.example.org:443?transport=tcp'], secret: 'sfu-config-test-secret' },
      ],
    });
    try {
      const config = await ad4m.neighbourhood.sfuGetConfig('neighbourhood://no-such-neighbourhood');
      if (config.mode !== 'mesh') fail(`mode: ${config.mode}`);
      if (config.iceServers?.length !== 2) fail(`iceServers: ${JSON.stringify(config.iceServers)}`);
      const [stun, turn] = config.iceServers;
      if (stun.urls.join() !== 'stun:stun.l.google.com:19302' || stun.username || stun.credential) {
        fail(`stun entry: ${JSON.stringify(stun)}`);
      }
      if (turn.urls.join() !== 'turns:turn.example.org:443?transport=tcp') fail(`turn urls: ${JSON.stringify(turn)}`);
      // TURN REST: username is "<expiry>:<member DID>", credential the minted HMAC — never the secret.
      if (!turn.username?.endsWith(`:${did}`)) fail(`turn username: ${JSON.stringify(turn.username)}`);
      const expiry = Number(turn.username.split(':')[0]);
      if (!(expiry > Date.now() / 1000)) fail(`credential already expired: ${turn.username}`);
      if (!turn.credential || turn.credential === 'sfu-config-test-secret') {
        fail(`turn credential: ${JSON.stringify(turn.credential)}`);
      }
      return `stun passes through; turn minted ${turn.username.slice(0, 10)}…:${did.slice(0, 24)}…`;
    } finally {
      ad4m.close?.();
      await host.terminate();
    }
  }],

  ['a fixed TURN username/credential is handed out as configured', async () => {
    const { host, ad4m } = await boot({
      iceServers: [{ urls: ['turn:turn.example.org:3478'], username: 'caller', credential: 'turn-password' }],
    });
    try {
      const config = await ad4m.neighbourhood.sfuGetConfig('neighbourhood://no-such-neighbourhood');
      const [turn] = config.iceServers ?? [];
      if (turn?.username !== 'caller' || turn?.credential !== 'turn-password') {
        fail(`turn entry: ${JSON.stringify(turn)}`);
      }
      return `fixed credential handed out`;
    } finally {
      ad4m.close?.();
      await host.terminate();
    }
  }],
];

let pass = 0, failed = 0;
try {
  await setUp();
} catch (e) {
  console.error(`setUp failed: ${e.message}`);
  process.exit(1);
}
for (const [label, fn] of cases) {
  try {
    const result = await fn();
    console.log(`  ok  ${label}${result ? ': ' + result : ''}`);
    pass++;
  } catch (e) {
    console.error(`FAIL ${label}: ${e.message}`);
    failed++;
  }
}
console.log(`\n${pass} passed, ${failed} failed`);
if (failed) process.exit(1);
