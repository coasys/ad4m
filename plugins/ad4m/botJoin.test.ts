import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import fs from "fs";
import os from "os";
import path from "path";
import {
  _resetBotJoin,
  _watchForTests,
  BotJoin,
  explainRefusal,
  readCredentialFile,
  readOffer,
  registerBotCommand,
  scrub,
  stopBotJoin,
} from "./botJoin";
import { AGENT_KIND_BOT } from "./agent";
import ad4mPlugin, { _resetModuleState, _setAgentClientForTests } from "./index";
import manifest from "./openclaw.plugin.json";

const SCID = "QmYwAPJzv5CZsnA625s3Xf2nemtYgPpHdWEz79ojWnPbdG";
const MIRA = `did:scid:coasys:1:${SCID}`;
const STORE = "https://store.example";
const SECRET = "SecretOfTheOfferThatNobodyMaySee";
const CREDENTIAL = "admin-credential-of-the-node";
const ME = "telegram|1";

function base58(text: string): string {
  const abc = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";
  let n = BigInt(`0x${Buffer.from(text).toString("hex")}`);
  let out = "";
  for (; n; n /= 58n) out = abc[Number(n % 58n)] + out;
  return out;
}
const offerString = (over: object = {}) =>
  `coasys:offer:1:${base58(JSON.stringify({ offerId: "o1", s: SECRET, scid: SCID, store: STORE, ...over }))}`;
const LINK = `https://coasys.id/o#${offerString()}`;

/** An executor's client: a bot offer of Mira that nobody has confirmed yet. */
function makeNode() {
  const identity = {
    status: vi.fn().mockResolvedValue({ did: null, keyId: null, revoked: null, unlinked: null, store: { url: `${STORE}/` } }),
    claimOffer: vi.fn().mockResolvedValue({ did: MIRA, offerId: "o1", matchCode: "R7K Q2M", kind: "bot", expires: Date.now() / 1000 + 300, needsAccept: false }),
    joinStatus: vi.fn().mockResolvedValue({ state: "claimed", keyId: null }),
    acceptJoin: vi.fn().mockResolvedValue({ accepted: true }),
    cancelJoin: vi.fn().mockResolvedValue({ cancelled: true }),
    devices: vi.fn().mockResolvedValue([{ keyId: "d2", thisDevice: true, bot: true }]),
  };
  const agent = {
    byDID: vi.fn().mockResolvedValue({ perspective: { links: [{ data: { predicate: "we://first_name", target: "literal:string:Mira" } }] } }),
    setKind: vi.fn().mockResolvedValue({}),
  };
  return { identity, agent, close: vi.fn() };
}

let dir: string;
let logged: string[];
beforeEach(() => {
  vi.useFakeTimers();
  _resetBotJoin();
  dir = fs.mkdtempSync(path.join(os.tmpdir(), "ad4m-bot-test-"));
  logged = [];
});
afterEach(() => {
  _resetBotJoin();
  vi.useRealTimers();
  fs.rmSync(dir, { recursive: true, force: true });
});

function setup(node = makeNode(), over: object = {}) {
  const wake = vi.fn().mockResolvedValue(true);
  const connect = vi.fn(() => node);
  const say = (m: string) => void logged.push(m);
  const deps = {
    executorUrl: "http://127.0.0.1:12000",
    credential: () => CREDENTIAL,
    connect,
    wake,
    markAsBot: true,
    stateDir: () => dir,
    logger: { info: say, warn: say, error: say, debug: say },
    ...over,
  };
  return { node, wake, connect, deps, join: new BotJoin(deps) };
}

describe("readOffer", () => {
  it("reads whose link it is, from a link and from its string", () => {
    for (const text of [LINK, ` ${LINK}\n`, `<${LINK}>`, offerString()]) {
      expect(readOffer(text)).toEqual({ text: offerString(), offerId: "o1", did: MIRA, store: STORE });
    }
  });

  it.each(["", "hello", "https://coasys.id/o", "https://coasys.id/o#coasys:offer:1:0OIl", `https://x.example/?a=${offerString()}`, `coasys:offer:1:${base58("{}")}`, offerString({ scid: "x\n/ad4m" }), offerString({ s: "a".repeat(3000) })])(
    "refuses %s",
    (text) => expect(readOffer(text)).toBeNull(),
  );
});

describe("/ad4m_bot", () => {
  it("is for an owner only, by the host's own rule", () => {
    const api = { registerCommand: vi.fn() };
    registerBotCommand(api, setup().deps);
    expect(api.registerCommand.mock.calls[0][0]).toMatchObject({ name: "ad4m_bot", acceptsArgs: true, requireAuth: true, requiredScopes: ["operator.admin"] });
  });

  it("says who the person is and claims nothing before yes", async () => {
    const { node, join } = setup();
    const answer = await join.run(LINK, ME);
    expect(answer).toContain(MIRA);
    expect(answer).toContain("“Mira”");
    expect(answer).toContain("/ad4m_bot yes");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
    expect(node.close).toHaveBeenCalled();
  });

  it("claims on yes, says the code, waits, and tells when it is confirmed", async () => {
    const { node, wake, join } = setup();
    await join.run(LINK, ME);
    const answer = await join.run("yes", ME);
    expect(answer).toContain("R7K Q2M");
    expect(node.identity.claimOffer).toHaveBeenCalledWith(offerString(), "OpenClaw bot");
    expect(node.identity.acceptJoin).not.toHaveBeenCalled();
    await vi.advanceTimersByTimeAsync(10_000);
    expect(wake).not.toHaveBeenCalled();
    expect(await join.run("status", ME)).toContain("R7K Q2M");

    node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    await vi.advanceTimersByTimeAsync(2000);
    await _watchForTests();
    expect(wake).toHaveBeenCalledOnce();
    expect(wake.mock.calls[0][0]).toContain(MIRA);
    expect(node.agent.setKind).toHaveBeenCalledWith(AGENT_KIND_BOT);
    expect(fs.readdirSync(dir)).toEqual([]);
  });

  it("yes counts only from the one who sent the link", async () => {
    const { node, join } = setup();
    await join.run(LINK, ME);
    expect(await join.run("yes", "telegram|2")).toContain("Only the one who sent the link");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
  });

  it("yes without a link, after no, or to an old link claims nothing", async () => {
    const { node, join } = setup();
    expect(await join.run("yes", ME)).toContain("no link");
    await join.run(LINK, ME);
    await join.run("no", ME);
    expect(await join.run("yes", ME)).toContain("no link");
    await join.run(LINK, ME);
    vi.advanceTimersByTime(301_000);
    expect(await join.run("yes", ME)).toContain("too old");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
  });

  it("refuses the link of another person", async () => {
    const { node, wake, join } = setup();
    node.identity.claimOffer.mockRejectedValue(new Error("RPC error 403: first-link: this executor's first link must come from its operator A, not from B"));
    await join.run(LINK, ME);
    expect(await join.run("yes", ME)).toContain("of another person");
    await vi.advanceTimersByTimeAsync(5000);
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
    expect(wake).not.toHaveBeenCalled();
  });

  it("refuses a link that would add it as a device, and cancels the claim", async () => {
    const { node, join } = setup();
    node.identity.claimOffer.mockResolvedValue({ did: MIRA, offerId: "o1", matchCode: "R7K Q2M", kind: "device", expires: 1, needsAccept: false });
    await join.run(LINK, ME);
    const answer = await join.run("yes", ME);
    expect(answer).toContain("I would speak as you");
    expect(answer).not.toContain("R7K Q2M");
    expect(node.identity.cancelJoin).toHaveBeenCalledWith("o1");
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
  });

  it("claims no second identity, and no link of another network", async () => {
    const { node, join } = setup();
    node.identity.status.mockResolvedValue({ did: MIRA, keyId: "d2", revoked: null, unlinked: null });
    expect(await join.run(LINK, ME)).toContain("already");
    node.identity.status.mockResolvedValue({ did: null, store: { url: "https://other.example" } });
    expect(await join.run(LINK, ME)).toContain("another network");
    expect(await join.run("yes", ME)).toContain("no link");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
  });

  it("no cancels a claim that waits", async () => {
    const { node, wake, join } = setup();
    await join.run(LINK, ME);
    await join.run("yes", ME);
    expect(await join.run("no", ME)).toContain("Stopped");
    expect(node.identity.cancelJoin).toHaveBeenCalledWith("o1");
    await vi.advanceTimersByTimeAsync(5000);
    await _watchForTests();
    expect(wake).not.toHaveBeenCalled();
    expect(fs.readdirSync(dir)).toEqual([]);
  });

  it.each([
    [{ state: "cancelled", keyId: null }, "cancelled"],
    [{ state: "spent", keyId: null }, "does not list"],
  ])("tells when the wait ends with %o", async (status, words) => {
    const { node, wake, join } = setup();
    await join.run(LINK, ME);
    node.identity.joinStatus.mockResolvedValue(status);
    await join.run("yes", ME);
    await _watchForTests();
    expect(wake.mock.calls[0][0]).toContain(words);
    expect(node.agent.setKind).not.toHaveBeenCalled();
  });

  it("does not call a key without the bot mark a bot", async () => {
    const { node, wake, join } = setup();
    node.identity.devices.mockResolvedValue([{ keyId: "d2", thisDevice: true, bot: false }]);
    node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    await join.run(LINK, ME);
    await join.run("yes", ME);
    await _watchForTests();
    expect(wake.mock.calls[0][0]).toContain("did not work");
  });

  it("goes on when the node does not answer for a moment, and gives up at the deadline", async () => {
    const { node, wake, join } = setup();
    node.identity.joinStatus.mockRejectedValue(new Error("away"));
    await join.run(LINK, ME);
    await join.run("yes", ME);
    await vi.advanceTimersByTimeAsync(590_000);
    expect(wake).not.toHaveBeenCalled();
    await vi.advanceTimersByTimeAsync(15_000);
    await _watchForTests();
    expect(wake.mock.calls[0][0]).toContain("time for it is over");
  });

  it("follows a waiting claim again after a restart, also past the deadline", async () => {
    const first = setup();
    await first.join.run(LINK, ME);
    await first.join.run("yes", ME);
    stopBotJoin();
    await vi.advanceTimersByTimeAsync(700_000);
    expect(first.wake).not.toHaveBeenCalled();
    _resetBotJoin();

    const second = setup();
    second.node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    second.join.resume();
    await _watchForTests();
    expect(second.node.identity.joinStatus).toHaveBeenCalledWith("o1");
    expect(second.wake.mock.calls[0][0]).toContain("You are now a bot");
  });

  it("sends the admin credential to this machine only", async () => {
    const { connect, join } = setup(makeNode(), { executorUrl: "https://node.example" });
    expect(await join.run(LINK, ME)).toContain("my own machine");
    expect(connect).not.toHaveBeenCalled();
  });

  it("lets neither the link nor the credential into a log, an answer or the saved claim", async () => {
    const { node, wake, join } = setup();
    const answers = [await join.run(LINK, ME)];
    node.identity.claimOffer.mockRejectedValueOnce(new Error(`bad offer ${offerString()} with ${CREDENTIAL}`));
    answers.push(await join.run("yes", ME), await join.run("yes", ME));
    const saved = fs.readdirSync(dir).map((f) => fs.readFileSync(path.join(dir, f), "utf8"));
    expect(saved).toHaveLength(1);
    node.identity.joinStatus.mockRejectedValueOnce(new Error(`${LINK} ${CREDENTIAL}`)).mockResolvedValue({ state: "spent", keyId: "d2" });
    await vi.advanceTimersByTimeAsync(6000);
    await _watchForTests();
    const all = [...answers, ...logged, ...saved, ...wake.mock.calls.flat()].join("\n");
    expect(logged.length).toBeGreaterThan(2);
    expect(all).toContain("<link>");
    for (const secret of ["coasys:offer:1:", SECRET, CREDENTIAL]) expect(all).not.toContain(secret);
  });
});

/** A promise that the test settles. */
function later<T>() {
  let resolve!: (value: T) => void;
  const promise = new Promise<T>((done) => (resolve = done));
  return { promise, resolve };
}
const saved = () => fs.readdirSync(dir).map((f) => JSON.parse(fs.readFileSync(path.join(dir, f), "utf8")));
const CLAIMED = { did: MIRA, offerId: "o1", matchCode: "R7K Q2M", kind: "bot", expires: 4e9, needsAccept: false };
const LISTED = { keyId: "d2", thisDevice: true, bot: true };

describe("a saved claim and a node that is not on this machine", () => {
  it("does not read the credential, and keeps the claim for a start with a loopback node", async () => {
    const first = setup();
    await first.join.run(LINK, ME);
    await first.join.run("yes", ME);
    stopBotJoin();
    const credential = vi.fn(() => CREDENTIAL);
    const remote = setup(makeNode(), { executorUrl: "https://node.example", credential });
    remote.join.resume();
    await vi.advanceTimersByTimeAsync(5000);
    expect(credential).not.toHaveBeenCalled();
    expect(remote.connect).not.toHaveBeenCalled();
    expect(saved()).toHaveLength(1);

    const local = setup();
    local.node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    local.join.resume();
    await _watchForTests();
    expect(local.wake).toHaveBeenCalledOnce();
  });
});

describe("a claim without an answer", () => {
  /** `yes`, and the node does not answer in time. */
  async function unanswered() {
    const world = setup();
    const answer = later<any>();
    world.node.identity.claimOffer.mockReturnValue(answer.promise);
    await world.join.run(LINK, ME);
    const yes = world.join.run("yes", ME);
    await vi.advanceTimersByTimeAsync(20_000);
    return { ...world, answer, said: await yes };
  }

  it("says that it does not know, and no cancels the claim", async () => {
    const { node, join, said } = await unanswered();
    expect(said).toContain("I do not know");
    expect(await join.run("status", ME)).toContain("I do not know");
    expect(await join.run(LINK, ME)).toContain("/ad4m_bot no");
    expect(await join.run("no", ME)).toContain("I join nothing");
    expect(node.identity.cancelJoin).toHaveBeenCalledWith("o1");
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
    expect(saved()).toEqual([]);
  });

  it("does not say that nothing was changed when the node knows no such claim yet", async () => {
    const { node, join } = await unanswered();
    node.identity.cancelJoin.mockRejectedValueOnce(new Error("RPC error 404: not-found: no claim of this agent"));
    const answer = await join.run("no", ME);
    expect(answer).toContain("I do not know");
    expect(answer).not.toContain("Nothing was changed");
    expect(await join.run("no", ME)).toContain("I join nothing");
    expect(node.identity.cancelJoin).toHaveBeenCalledTimes(2);
  });

  it("is still there to cancel after a restart", async () => {
    await unanswered();
    stopBotJoin();
    const { node, join } = setup();
    join.resume();
    await join.run("no", ME);
    expect(node.identity.cancelJoin).toHaveBeenCalledWith("o1");
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
  });

  it("yes asks the node again and gives the code", async () => {
    const { node, join } = await unanswered();
    node.identity.claimOffer.mockResolvedValue(CLAIMED);
    expect(await join.run("yes", ME)).toContain("R7K Q2M");
  });

  it("is forgotten once its offer is over", async () => {
    const { node, join } = await unanswered();
    await vi.advanceTimersByTimeAsync(700_000);
    expect(await join.run(LINK, ME)).toContain("/ad4m_bot yes");
    node.identity.cancelJoin.mockRejectedValue(new Error("RPC error 404: not-found: no claim of this agent"));
    expect(await join.run("no", ME)).toContain("Nothing was changed");
  });

  it("no during the call cancels, and the late answer follows nothing", async () => {
    const { node, wake, join } = setup();
    const answer = later<any>();
    node.identity.claimOffer.mockReturnValue(answer.promise);
    await join.run(LINK, ME);
    const yes = join.run("yes", ME);
    node.identity.cancelJoin.mockRejectedValueOnce(new Error("RPC error 404: not-found: no claim of this agent"));
    await join.run("no", ME);
    answer.resolve(CLAIMED);
    const said = await yes;
    expect(said).toContain("Stopped");
    expect(said).not.toContain("R7K Q2M");
    expect(node.identity.cancelJoin).toHaveBeenCalledTimes(2);
    await vi.advanceTimersByTimeAsync(5000);
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
    expect(wake).not.toHaveBeenCalled();
    expect(saved()).toEqual([]);
  });

  it("a refusal of the node leaves no claim", async () => {
    const { node, join } = setup();
    node.identity.claimOffer.mockRejectedValue(new Error("RPC error 410: gone"));
    await join.run(LINK, ME);
    expect(await join.run("yes", ME)).toContain("used up");
    expect(saved()).toEqual([]);
    expect(await join.run("no", ME)).toContain("Nothing was changed");
    expect(node.identity.cancelJoin).not.toHaveBeenCalled();
  });
});

describe("work that ends after the stop", () => {
  it.each(["claimOffer", "acceptJoin"] as const)("a late %s follows nothing", async (call) => {
    const { node, wake, join } = setup();
    const answer = later<any>();
    node.identity.claimOffer.mockResolvedValue({ ...CLAIMED, needsAccept: true });
    node.identity[call].mockReturnValue(answer.promise);
    await join.run(LINK, ME);
    const yes = join.run("yes", ME);
    await vi.advanceTimersByTimeAsync(0);
    const before = saved();
    stopBotJoin();
    answer.resolve({ ...CLAIMED, needsAccept: true });
    expect(await yes).not.toContain("R7K Q2M");
    await vi.advanceTimersByTimeAsync(5000);
    expect(saved()).toEqual(before);
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
    expect(wake).not.toHaveBeenCalled();
  });

  it.each(["devices", "setKind"] as const)("a late %s wakes nobody and keeps the saved claim", async (call) => {
    const { node, wake, join } = setup();
    const answer = later<any>();
    const of = call === "devices" ? node.identity : node.agent;
    (of as any)[call].mockReturnValue(answer.promise);
    node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    await join.run(LINK, ME);
    await join.run("yes", ME);
    await vi.advanceTimersByTimeAsync(0);
    expect((of as any)[call]).toHaveBeenCalled();
    stopBotJoin();
    answer.resolve([LISTED]);
    await _watchForTests();
    expect(wake).not.toHaveBeenCalled();
    expect(saved()).toHaveLength(1);

    const next = setup();
    next.node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    next.join.resume();
    await _watchForTests();
    expect(next.wake).toHaveBeenCalledOnce();
    expect(saved()).toEqual([]);
  });
});

describe("a failure that passes", () => {
  it("asks again for the bot mark when the node did not answer", async () => {
    const { node, wake, join } = setup();
    node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    node.identity.devices.mockRejectedValueOnce(new Error("away")).mockResolvedValue([LISTED]);
    await join.run(LINK, ME);
    await join.run("yes", ME);
    await vi.advanceTimersByTimeAsync(2000);
    await _watchForTests();
    expect(node.identity.devices).toHaveBeenCalledTimes(2);
    expect(wake).toHaveBeenCalledOnce();
    expect(wake.mock.calls[0][0]).toContain("You are now a bot");
  });

  it("asks again for the bot mark also after a restart past the deadline, and not for ever", async () => {
    const first = setup();
    await first.join.run(LINK, ME);
    await first.join.run("yes", ME);
    stopBotJoin();
    await vi.advanceTimersByTimeAsync(700_000);
    const { node, wake, join } = setup();
    node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    node.identity.devices.mockRejectedValue(new Error("away"));
    join.resume();
    await vi.advanceTimersByTimeAsync(290_000);
    expect(node.identity.devices.mock.calls.length).toBeGreaterThan(2);
    expect(wake).not.toHaveBeenCalled();
    await vi.advanceTimersByTimeAsync(20_000);
    await _watchForTests();
    expect(wake.mock.calls[0][0]).toContain("/ad4m_bot status");
  });

  it("wakes again until the gateway takes it", async () => {
    const { node, wake, join } = setup();
    node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    wake.mockResolvedValueOnce(false);
    await join.run(LINK, ME);
    await join.run("yes", ME);
    await vi.advanceTimersByTimeAsync(0);
    expect(wake).toHaveBeenCalledOnce();
    expect(saved()).toHaveLength(1);
    await vi.advanceTimersByTimeAsync(30_000);
    await _watchForTests();
    expect(wake).toHaveBeenCalledTimes(2);
    expect(wake.mock.calls[1]).toEqual(wake.mock.calls[0]);
    expect(saved()).toEqual([]);
  });

  it("sends a refused wake after a restart, without asking the node", async () => {
    const first = setup();
    first.node.identity.joinStatus.mockResolvedValue({ state: "cancelled", keyId: null });
    first.wake.mockResolvedValue(false);
    await first.join.run(LINK, ME);
    await first.join.run("yes", ME);
    await vi.advanceTimersByTimeAsync(0);
    stopBotJoin();

    const { wake, connect, join } = setup();
    join.resume();
    await _watchForTests();
    expect(wake.mock.calls).toEqual([first.wake.mock.calls[0]]);
    expect(connect).not.toHaveBeenCalled();
    expect(saved()).toEqual([]);
  });
});

describe("no", () => {
  it("counts only from the one who sent the link, also after a restart", async () => {
    const other = "telegram|2";
    const first = setup();
    await first.join.run(LINK, ME);
    expect(await first.join.run("no", other)).toContain("Only the one who sent the link");
    expect(await first.join.run("yes", ME)).toContain("R7K Q2M");
    expect(await first.join.run("no", other)).toContain("Only the one who sent the link");
    stopBotJoin();
    const { node, join } = setup();
    join.resume();
    expect(await join.run("no", other)).toContain("Only the one who sent the link");
    expect(first.node.identity.cancelJoin).not.toHaveBeenCalled();
    expect(node.identity.cancelJoin).not.toHaveBeenCalled();
    expect(await join.run("no", ME)).toContain("I join nothing");
  });
});

describe("explainRefusal", () => {
  it("names the one command that gives the node its operator", () => {
    expect(explainRefusal("RPC error 403: no-operator: this executor has no operator", MIRA)).toContain(`--operator ${MIRA}`);
  });
  it("names the credential for a refused token", () => {
    expect(explainRefusal("RPC error 403: Capability is not matched", MIRA)).toContain("adminCredentialFile");
  });
});

describe("readCredentialFile", () => {
  it("reads a file only its owner can read", () => {
    const file = path.join(dir, "admin");
    fs.writeFileSync(file, `${CREDENTIAL}\n`, { mode: 0o600 });
    expect(readCredentialFile(file)).toBe(CREDENTIAL);
    // Windows has no POSIX mode, so nothing is refused for it there.
    if (process.platform === "win32") return;
    fs.chmodSync(file, 0o640);
    expect(() => readCredentialFile(file)).toThrow("chmod 600");
  });
});

describe("scrub", () => {
  it("takes out every link", () => expect(scrub(`a ${LINK} b ${offerString()}`)).toBe("a https://coasys.id/o#<link> b <link>"));
});

it("the manifest accepts the credential's file", () => {
  expect(manifest.configSchema.properties).toHaveProperty("adminCredentialFile");
});

describe("the command in the plugin", () => {
  afterEach(() => {
    _setAgentClientForTests(null);
    _resetModuleState();
  });
  function command(pluginConfig: object): (args: string) => Promise<string> {
    const api = {
      pluginConfig,
      logger: { info: vi.fn(), warn: vi.fn(), error: vi.fn(), debug: vi.fn() },
      registerTool: vi.fn(),
      registerService: vi.fn(),
      registerCli: vi.fn(),
      registerCommand: vi.fn(),
    };
    ad4mPlugin(api);
    const { handler } = api.registerCommand.mock.calls[0][0];
    return async (args) => (await handler({ args, channel: "telegram", senderId: "1" })).text;
  }

  it("uses the admin credential of the file, never the app token", async () => {
    const connect = vi.fn(() => makeNode());
    _setAgentClientForTests(connect);
    const adminCredentialFile = path.join(dir, "admin");
    fs.writeFileSync(adminCredentialFile, CREDENTIAL, { mode: 0o600 });
    expect(await command({ mode: "external", token: "app-token", adminCredentialFile })(LINK)).toContain(MIRA);
    expect(connect).toHaveBeenCalledWith("http://localhost:12000", CREDENTIAL);
  });

  it("without that file external mode asks for it and connects nowhere", async () => {
    const connect = vi.fn(() => makeNode());
    _setAgentClientForTests(connect);
    expect(await command({ mode: "external", token: "app-token" })(LINK)).toContain("adminCredentialFile");
    expect(connect).not.toHaveBeenCalled();
  });
});
