/**
 * The world a call happens in, built as an operator and its users build it.
 *
 * One executor in multi-user mode, without Holochain; managed users with
 * their own tokens; neighbourhoods published on a fresh clone of the local
 * link language and joined by their members. Users of one executor share
 * the neighbourhood's perspective as its owners, so membership, the call
 * policy, presence and signalling stay on the executor, as they do for every
 * call it serves alone. The space's call policy is set by its creator through
 * the SDK. Nothing here reaches past what an operator or a user can do.
 */

import { ChildProcess } from "node:child_process";
import { randomUUID } from "node:crypto";
import { existsSync, readFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { Ad4mClient, Perspective, type SfuMode } from "@coasys/ad4m";
import { baseUrl, gracefulShutdown, pollUntil, spawnExecutor, startExecutor } from "../../../utils/utils.js";
import { deregisterPorts, getFreePorts, registerPorts } from "../../ports.js";
import { TenantFactory } from "../../tenants.js";
import type { TurnRelay } from "../../relayLogin.js";

const TESTS_JS = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..", "..", "..");
const REPO_ROOT = path.resolve(TESTS_JS, "..", "..");
const BOOTSTRAP_SEED = path.join(TESTS_JS, "bootstrapSeed.json");
const LINK_LANGUAGE_HASH = path.join(TESTS_JS, "scripts", "perspective-diff-sync-hash");
const TST_TMP = path.join(TESTS_JS, "tst-tmp");

export interface WorldSpec {
  /** A label for data directories and users, so worlds never share state. */
  id: string;
  /** `main`: the executor's main agent, called with the operator's credential, not a managed user. */
  users: { name: string; main?: boolean; vouched?: boolean; denied?: boolean }[];
  neighbourhoods: {
    name: string;
    owner: string;
    members: string[];
    /** The space's call policy, set by its owner. None stored means the SDK's own default. */
    call?: { mode: SfuMode; maxMeshParticipants?: number };
  }[];
  /**
   * The relay of the world's relay-login service (its `TURN_URLS` and `TURN_SECRET`); the
   * world's identity store admits by a vouching service of its own and the executor's seed names
   * the relay-login service. A user with `vouched` is minted with a vouching note; a user without
   * it is admitted by a proof of work. Both get a pass, so the executor takes a relay login for
   * each from the service. A user with `denied` is in the store's `DENY_DIDS`: it gets no pass and
   * no relay login.
   */
  relay?: TurnRelay;
  /** Added to the executor's environment: `AD4M_<FLAG>` settings. */
  executorEnv?: Record<string, string>;
}

export interface WorldUser {
  name: string;
  port: number;
  token: string;
  did: string;
  /** The user's identity (`did:scid:coasys:1:…`): empty for the main agent, which has none. */
  didScid: string;
  client: Ad4mClient;
}

export interface World {
  users: Record<string, WorldUser>;
  /** A neighbourhood's URL, by name. */
  url(name: string): string;
  /**
   * Point user `name`'s next participant processes at `port` (a fault proxy in
   * front of the executor's API) instead of the executor. The user's token and
   * client are unchanged; only processes started afterwards dial the proxy.
   */
  routeThrough(name: string, port: number): void;
  /** Stop the executor and start it again on the same data, as an operator's restart does. */
  restartExecutor(): Promise<void>;
  /** The ports this world's traffic uses: the executor's API (TCP) and its SFU (UDP). */
  ports(): Promise<number[]>;
  /** The executor's process id (changes with `restartExecutor`). */
  executorPid(): number;
  stop(): Promise<void>;
}

/**
 * The local link language's template, or why it cannot be used. Fails fast
 * and says how to fix it when the test languages are not prepared in local
 * mode: prepared for Holochain, "perspective-diff-sync" is p-diff-sync.
 */
export function preparedLinkLanguage(): string {
  const prepare = "Prepare them first: `pnpm run prepare-test-local` in tests/js.";
  const seed = JSON.parse(readFileSync(BOOTSTRAP_SEED, "utf8"));
  if (!seed.languageLanguageBundle) {
    throw new Error(`${BOOTSTRAP_SEED} has no language-language bundle, so the test languages are not prepared. ${prepare}`);
  }
  const hash = existsSync(LINK_LANGUAGE_HASH) ? readFileSync(LINK_LANGUAGE_HASH, "utf8").trim() : "";
  if (!hash || !existsSync(path.join(TST_TMP, "languages", `meta-${hash}.json`))) {
    throw new Error(`The link language template "${hash}" is not published in ${TST_TMP}/languages. ${prepare}`);
  }
  const prepared = path.join(TST_TMP, "languages", "perspective-diff-sync", "build", "bundle.js");
  const local = path.join(REPO_ROOT, "bootstrap-languages", "local", "link-language.js");
  if (!existsSync(prepared) || !readFileSync(prepared).equals(readFileSync(local))) {
    throw new Error(`The test languages were prepared for Holochain, not in local mode. ${prepare}`);
  }
  return hash;
}

/** With `E2E_DEBUG` set, log how long each phase of building and stopping a world takes. */
function phases(id: string) {
  let last = Date.now();
  return (name: string) => {
    if (process.env.E2E_DEBUG) console.log(`[${id} world] ${name}: ${Date.now() - last} ms`);
    last = Date.now();
  };
}

export async function startWorld(spec: WorldSpec): Promise<World> {
  const phase = phases(spec.id);
  const linkLanguage = preparedLinkLanguage();
  const ports = await getFreePorts(3);
  registerPorts(ports);
  const [port, hcAdmin, hcApp] = ports;
  const clients: Ad4mClient[] = [];
  let executor: ChildProcess | null = null;
  // The users of the executor join it by a key of their own: it has no email sign-up.
  const tenants = spec.users.some((u) => !u.main) ? await TenantFactory.start(spec.id, spec.relay) : null;
  const stop = async () => {
    phase("the scenario");
    for (const client of clients) client.close();
    await gracefulShutdown(executor, `${spec.id} executor`);
    phase("stop the executor");
    deregisterPorts(ports);
    await tenants?.stop();
  };

  try {
    executor = await startExecutor(
      path.join(TST_TMP, "agents", spec.id), tenants?.hostSeedPath ?? BOOTSTRAP_SEED, port, hcAdmin, hcApp,
      // Multi-user mode needs an admin credential.
      false, `${spec.id}-admin`, undefined, undefined, undefined, false, undefined, undefined,
      false, // runHolochain
      true, // sharedStores
      { ...spec.executorEnv, ...tenants?.executorEnv() },
    );
    phase("start the executor");
    const admin = new Ad4mClient(baseUrl(port), `${spec.id}-admin`);
    clients.push(admin);
    await admin.agent.generate("passphrase");
    await admin.runtime.setMultiUserEnabled(true);
    phase("generate the main agent");

    const restartExecutor = async () => {
      const old = executor!;
      await gracefulShutdown(old, `${spec.id} executor`);
      // The same arguments, without the init that would wipe its data.
      executor = await spawnExecutor(old.spawnargs.slice(1), port, {
        env: { ...spec.executorEnv, ...tenants?.executorEnv() },
      });
      await admin.agent.unlock("passphrase", true);
    };

    const users: Record<string, WorldUser> = {};
    for (const { name, main, vouched } of spec.users) {
      if (main) {
        users[name] = { name, port, token: `${spec.id}-admin`, did: (await admin.agent.status()).did!, didScid: "", client: admin };
        continue;
      }
      const tenant = await tenants!.mint({ admin, port }, name, vouched);
      await admin.runtime.setUserFreeAccess(tenant.did, true);
      clients.push(tenant.client);
      users[name] = { name, port, token: tenant.token, did: tenant.did, didScid: tenant.didScid, client: tenant.client };
    }
    phase(`create ${spec.users.length} users`);
    const denied = spec.users.filter((u) => u.denied).map((u) => users[u.name].didScid);
    if (denied.length) {
      await tenants!.store.deny(denied);
      // The executor may hold a pass of a denied user from the mint: a restart drops it.
      await restartExecutor();
      phase("deny users");
    }

    const urls = new Map<string, string>();
    for (const n of spec.neighbourhoods) {
      const owner = users[n.owner].client;
      const joiners = n.members.filter((m) => m !== n.owner).map((m) => users[m].client);
      const url = await shareNeighbourhood(linkLanguage, owner, joiners, `${spec.id} ${n.name}`);
      if (n.call) {
        const proxy = (await owner.perspective.all()).find((p) => p.sharedUrl === url)!.getNeighbourhoodProxy();
        await proxy.setSfuConfig(url, { mode: n.call.mode, fallback: "mesh", maxMeshParticipants: n.call.maxMeshParticipants ?? 6 });
      }
      urls.set(n.name, url);
      phase(`neighbourhood "${n.name}"`);
    }

    return {
      users,
      url: (name) => {
        const url = urls.get(name);
        if (!url) throw new Error(`no neighbourhood "${name}"`);
        return url;
      },
      routeThrough: (name, proxyPort) => {
        const user = users[name];
        if (!user) throw new Error(`no user "${name}"`);
        users[name] = { ...user, port: proxyPort };
      },
      ports: async () => {
        // The operator's view of the SFU, read only to aim the network impairment.
        const { bindAddress } = await admin.runtime.sfuStatus();
        return [port, Number(bindAddress.split(":").pop())];
      },
      executorPid: () => {
        if (!executor?.pid) throw new Error(`${spec.id} executor is not running`);
        return executor.pid;
      },
      restartExecutor,
      stop,
    };
  } catch (error) {
    await stop();
    throw error;
  }
}

/** `owner` publishes a neighbourhood on a fresh clone of the link language; `joiners` join it. */
async function shareNeighbourhood(linkLanguage: string, owner: Ad4mClient, joiners: Ad4mClient[], name: string): Promise<string> {
  const perspective = await owner.perspective.add(name);
  const language = await owner.languages.applyTemplateAndPublish(linkLanguage, JSON.stringify({ uid: randomUUID(), name }));
  const url = await owner.neighbourhood.publishFromPerspective(perspective.uuid, language.address, new Perspective([]));
  for (const joiner of joiners) await joiner.neighbourhood.joinFromUrl(url);
  const ready = ["LINK_LANGUAGE_INSTALLED_BUT_NOT_SYNCED", "SYNCED"];
  await pollUntil(async () => {
    for (const client of [owner, ...joiners]) {
      const state = (await client.perspective.all()).find((p) => p.sharedUrl === url)?.state;
      if (!ready.includes(state as string)) return false;
    }
    return true;
  }, { timeoutMs: 60_000, intervalMs: 100, label: `link language of "${name}" installed for every member` });
  return url;
}
