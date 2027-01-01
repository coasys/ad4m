import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import fs from "fs";
import os from "os";
import path from "path";
import {
  _resetBotJoin,
  _watchForTests,
  type Asker,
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
import { sendWake } from "./wakerHelpers";
import manifest from "./openclaw.plugin.json";

const SCID = "QmYwAPJzv5CZsnA625s3Xf2nemtYgPpHdWEz79ojWnPbdG";
const MIRA = `did:scid:coasys:1:${SCID}`;
const STORE = "https://store.example";
const SECRET = "SecretOfTheOfferThatNobodyMaySee";
const CREDENTIAL = "admin-credential-of-the-node";
const AGENT = "did:key:zAgent";
const ME: Asker = { key: "telegram|1", agentId: "main" };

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
    status: vi.fn().mockResolvedValue({ did: AGENT }),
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
    toolAgent: async () => AGENT,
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
    expect(await join.run("yes", { key: "telegram|2", agentId: "main" })).toContain("Only the one who sent the link");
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
    stopBotJoin();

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
    await vi.advanceTimersByTimeAsync(0);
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

  it.each([
    ["had saved it", () => Promise.resolve({ cancelled: true })],
    ["had saved none", () => Promise.reject(NOT_FOUND)],
  ])("a refusal of the node leaves no claim, also when the node %s", async (_, cancel) => {
    const { node, join } = setup();
    // The node saves the claim before it asks the store.
    node.identity.claimOffer.mockRejectedValue(new Error("RPC error 429: rate-limited: Claim, retry after 60 s"));
    node.identity.cancelJoin.mockImplementation(cancel);
    await join.run(LINK, ME);
    const answer = await join.run("yes", ME);
    expect(answer).toContain("rate-limited");
    expect(answer).not.toContain("could not cancel");
    expect(node.identity.cancelJoin).toHaveBeenCalledWith("o1");
    expect(saved()).toEqual([]);
    expect(await join.run("no", ME)).toContain("Nothing was changed");
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
  });

  it("keeps a refused claim to cancel when the cancel failed", async () => {
    const { node, join } = setup();
    node.identity.claimOffer.mockRejectedValue(new Error("RPC error 429: rate-limited"));
    node.identity.cancelJoin.mockRejectedValueOnce(new Error("away"));
    await join.run(LINK, ME);
    const answer = await join.run("yes", ME);
    expect(answer).toContain("rate-limited");
    expect(answer).toContain("could not cancel");
    expect(await join.run("no", ME)).toContain("I join nothing");
    expect(node.identity.cancelJoin).toHaveBeenCalledTimes(2);
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
    expect(saved()).toEqual([]);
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
    const other: Asker = { key: "telegram|2", agentId: "main" };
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

/** What the host says of a message: Mira's direct chat with the agent `main`. */
const CHAT = { agentId: "main", sessionKey: "agent:main:main", channel: "telegram", accountId: "default", senderId: "1", from: "telegram:1", to: "telegram:1" };
/** `/ad4m_bot <args>` as the host runs it. */
function commandOf(world: ReturnType<typeof setup>) {
  const api = { registerCommand: vi.fn() };
  const join = registerBotCommand(api, world.deps);
  const { handler } = api.registerCommand.mock.calls[0][0];
  const say = async (args: string, over: object = {}): Promise<string> => (await handler({ ...CHAT, args, ...over })).text;
  return { ...world, join, say };
}
const NOT_FOUND = new Error("RPC error 404: not-found: no claim of this agent");
const OTHER_CHATS: [string, object][] = [
  ["another sender", { senderId: "2" }],
  ["another account", { accountId: "work" }],
  ["another chat", { from: "telegram:group:-5", to: "telegram:-5" }],
  ["another thread", { messageThreadId: 7 }],
  ["another session", { sessionKey: "agent:main:telegram:group:-5" }],
  ["another agent of the gateway", { agentId: "code" }],
];

describe("the conversation a link came in", () => {
  it.each(OTHER_CHATS)("neither yes nor no nor the code goes to %s", async (_what, over) => {
    const { node, say } = commandOf(setup());
    await say(LINK);
    expect(await say("yes", over)).toContain("in the same chat");
    expect(await say("no", over)).toContain("in the same chat");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
    expect(await say("yes")).toContain("R7K Q2M");
    expect(await say("no", over)).toContain("in the same chat");
    expect(node.identity.cancelJoin).not.toHaveBeenCalled();
    const status = await say("status", over);
    expect(status).toContain("I wait for the confirmation");
    expect(status).not.toContain("R7K Q2M");
    expect(await say("status")).toContain("R7K Q2M");
  });

  it.each(["agentId", "sessionKey", "channel", "senderId"])("does nothing when the host does not say the %s", async (field) => {
    const { connect, say } = commandOf(setup());
    for (const args of [LINK, "yes", "no", "status"]) expect(await say(args, { [field]: undefined })).toContain("does not tell me");
    expect(connect).not.toHaveBeenCalled();
  });

  it("a gateway client without a sender is the operator, by its scope and its session", async () => {
    const { node, say } = commandOf(setup());
    const ui = { senderId: undefined, channel: "webchat", accountId: undefined, from: undefined, to: undefined };
    const operator = { ...ui, gatewayClientScopes: ["operator.admin"] };
    expect(await say(LINK, { ...ui, gatewayClientScopes: ["operator.write"] })).toContain("does not tell me");
    await say(LINK, operator);
    expect(await say("yes", { ...operator, sessionKey: "agent:main:other" })).toContain("in the same chat");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
    expect(await say("yes", operator)).toContain("R7K Q2M");
  });

  it("no before the node is asked claims nothing", async () => {
    const { node, say } = commandOf(setup());
    await say(LINK);
    const yes = say("yes");
    await say("no");
    expect(await yes).toContain("no link");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
    expect(saved()).toEqual([]);
  });

  it("two yes at once claim once", async () => {
    const { node, say } = commandOf(setup());
    await say(LINK);
    await Promise.all([say("yes"), say("yes")]);
    expect(node.identity.claimOffer).toHaveBeenCalledOnce();
  });

  it("a start that a stop overtook follows nothing", async () => {
    const first = commandOf(setup());
    await first.say(LINK);
    await first.say("yes");
    stopBotJoin();
    const { connect, join } = commandOf(setup());
    const resume = join.resumer();
    stopBotJoin();
    resume();
    await vi.advanceTimersByTimeAsync(5000);
    expect(connect).not.toHaveBeenCalled();
    expect(saved()).toHaveLength(1);
  });

  it("the result wakes the agent that was asked, also after a restart", async () => {
    const first = commandOf(setup());
    await first.say(LINK, { agentId: "code" });
    await first.say("yes", { agentId: "code" });
    stopBotJoin();
    const next = commandOf(setup());
    next.node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    next.join.resume();
    await _watchForTests();
    expect(next.wake).toHaveBeenCalledExactlyOnceWith(expect.stringContaining("You are now a bot"), "code");
  });

  it("a link does not outlive a stop: the next start may be of another node", async () => {
    const { node, say } = commandOf(setup());
    await say(LINK);
    stopBotJoin();
    expect(await say("yes")).toContain("no link");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
  });

  it("yes is for the link that was shown last, not for one still looked up", async () => {
    const { node, say } = commandOf(setup());
    await say(LINK);
    const name = later<any>();
    node.agent.byDID.mockReturnValueOnce(name.promise);
    const second = say(offerString({ offerId: "o2" }));
    await vi.advanceTimersByTimeAsync(0);
    expect(await say("yes")).toContain("R7K Q2M");
    expect(node.identity.claimOffer).toHaveBeenCalledExactlyOnceWith(offerString(), "OpenClaw bot");
    name.resolve(null);
    expect(await second).toContain("another link");
    expect(await say("yes")).toContain("no link");
    expect(saved()).toMatchObject([{ offerId: "o1", state: "waiting" }]);
  });
});

describe("what must not be forgotten", () => {
  it("a claim whose answer was lost, when the node refuses the second yes", async () => {
    const { node, say } = commandOf(setup());
    await say(LINK);
    node.identity.claimOffer.mockRejectedValueOnce(new Error("connection lost"));
    expect(await say("yes")).toContain("I do not know");
    node.identity.claimOffer.mockRejectedValueOnce(new Error("RPC error 410: gone"));
    expect(await say("yes")).toContain("/ad4m_bot no");
    expect(saved()).toMatchObject([{ offerId: "o1", state: "asked" }]);
    expect(await say("no")).toContain("Stopped");
    expect(node.identity.cancelJoin).toHaveBeenCalledWith("o1");
  });

  it("a result that the gateway did not take, when a new link comes", async () => {
    const { node, wake, say } = commandOf(setup());
    wake.mockResolvedValue(false);
    node.identity.joinStatus.mockResolvedValue({ state: "cancelled", keyId: null });
    await say(LINK);
    await say("yes");
    await vi.advanceTimersByTimeAsync(0);
    expect(await say(LINK, { senderId: "2" })).toContain("still waits");
    expect(await say("yes", { senderId: "2" })).toContain("no link");
    expect(saved()[0].wake).toContain("cancelled");
    const answer = await say(LINK);
    expect(answer).toContain("did not work");
    expect(answer).toContain("/ad4m_bot yes");

    wake.mockResolvedValue(true);
    await vi.advanceTimersByTimeAsync(30_000);
    await _watchForTests();
    expect(await say(LINK, { senderId: "2" })).toContain("/ad4m_bot yes");
  });
});

describe("the agent that joins", () => {
  const TENANT = "did:key:zTenant";

  it("is the one the tools act as, or nothing is claimed", async () => {
    const { node, say } = commandOf(setup(makeNode(), { toolAgent: async () => TENANT }));
    const answer = await say(LINK);
    expect(answer).toContain(TENANT);
    expect(answer).toContain(AGENT);
    expect(await say("yes")).toContain("no link");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
  });

  it("is asked again at yes", async () => {
    const toolAgent = vi.fn().mockResolvedValue(AGENT);
    const { node, say } = commandOf(setup(makeNode(), { toolAgent }));
    await say(LINK);
    toolAgent.mockResolvedValue(TENANT);
    expect(await say("yes")).toContain(TENANT);
    toolAgent.mockResolvedValue(TENANT);
    node.agent.status.mockResolvedValue({ did: TENANT });
    expect(await say("yes")).toContain("another agent");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
    expect(saved()).toEqual([]);
  });

  it.each([["the tools", { toolAgent: async () => "" }, AGENT], ["the node", {}, null]])("is not guessed when %s do not say it", async (_who, over, did) => {
    const node = makeNode();
    node.agent.status.mockResolvedValue({ did });
    const { say } = commandOf(setup(node, over));
    expect(await say(LINK)).toContain("which agent");
    expect(await say("yes")).toContain("no link");
  });

  it("a saved claim is not followed for another agent, and stays saved", async () => {
    const first = commandOf(setup());
    await first.say(LINK);
    await first.say("yes");
    stopBotJoin();
    const other = commandOf(setup(makeNode(), { toolAgent: async () => TENANT }));
    other.node.agent.status.mockResolvedValue({ did: TENANT });
    other.node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    other.join.resume();
    await vi.advanceTimersByTimeAsync(700_000);
    await _watchForTests();
    expect(other.node.identity.joinStatus).not.toHaveBeenCalled();
    expect(other.wake).not.toHaveBeenCalled();
    expect(saved()).toHaveLength(1);
  });

  it("a saved claim past its deadline waits for a node that is not up yet", async () => {
    const first = commandOf(setup());
    await first.say(LINK);
    await first.say("yes");
    stopBotJoin();
    await vi.advanceTimersByTimeAsync(700_000);
    const toolAgent = vi.fn().mockRejectedValueOnce(new Error("away")).mockResolvedValue(AGENT);
    const { node, wake, join } = commandOf(setup(makeNode(), { toolAgent }));
    node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    join.resume();
    await vi.advanceTimersByTimeAsync(2000);
    await _watchForTests();
    expect(wake.mock.calls[0][0]).toContain("You are now a bot");
  });
});

describe("no is final", () => {
  it("nothing is followed any more, also when the node does not cancel, and after a restart", async () => {
    const { node, wake, say } = commandOf(setup());
    await say(LINK);
    await say("yes");
    node.identity.cancelJoin.mockRejectedValue(new Error("away"));
    const answer = await say("no");
    expect(answer).toContain("I could not cancel");
    expect(answer).not.toContain("Stopped");
    node.identity.joinStatus.mockClear();
    node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    await vi.advanceTimersByTimeAsync(10_000);
    stopBotJoin();
    const next = commandOf(setup());
    next.join.resume();
    await vi.advanceTimersByTimeAsync(10_000);
    for (const n of [node, next.node]) expect(n.identity.joinStatus).not.toHaveBeenCalled();
    expect(wake).not.toHaveBeenCalled();
    expect(await next.say("no")).toContain("Stopped");
    expect(next.node.identity.cancelJoin).toHaveBeenCalledWith("o1");
    expect(saved()).toEqual([]);
  });

  it("holds during acceptJoin", async () => {
    const { node, say } = commandOf(setup());
    const accepted = later<any>();
    node.identity.claimOffer.mockResolvedValue({ ...CLAIMED, needsAccept: true });
    node.identity.acceptJoin.mockReturnValue(accepted.promise);
    node.identity.cancelJoin.mockRejectedValueOnce(new Error("away"));
    await say(LINK);
    const yes = say("yes");
    await vi.advanceTimersByTimeAsync(0);
    await say("no");
    accepted.resolve({ accepted: true });
    expect(await yes).not.toContain("R7K Q2M");
    await vi.advanceTimersByTimeAsync(5000);
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
  });

  it("holds with a node that is no longer on this machine", async () => {
    const first = commandOf(setup());
    await first.say(LINK);
    await first.say("yes");
    stopBotJoin();
    const remote = commandOf(setup(makeNode(), { executorUrl: "https://node.example" }));
    remote.join.resume();
    expect(await remote.say("no")).toContain("my own machine");
    expect(remote.connect).not.toHaveBeenCalled();
    stopBotJoin();
    const local = commandOf(setup());
    local.join.resume();
    await vi.advanceTimersByTimeAsync(5000);
    expect(local.node.identity.joinStatus).not.toHaveBeenCalled();
  });

  it("comes too late once the node has joined, and the result is still told once", async () => {
    const { node, wake, say } = commandOf(setup());
    await say(LINK);
    await say("yes");
    await vi.advanceTimersByTimeAsync(0);
    node.identity.cancelJoin.mockRejectedValue(new Error("RPC error 409: already-joined: the main agent speaks for this claim's identity"));
    node.identity.joinStatus.mockResolvedValue({ state: "spent", keyId: "d2" });
    expect(await say("no")).toContain("added already");
    await vi.advanceTimersByTimeAsync(5000);
    await _watchForTests();
    expect(wake).toHaveBeenCalledOnce();
    expect(wake.mock.calls[0][0]).toContain("You are now a bot");
  });

  it("clears a claim that the node does not know", async () => {
    const { node, say } = commandOf(setup());
    await say(LINK);
    await say("yes");
    node.identity.cancelJoin.mockRejectedValue(NOT_FOUND);
    expect(await say("no")).toContain("Stopped");
    expect(saved()).toEqual([]);
  });
});

describe("a cancel that did not reach the node", () => {
  const MEMBER = { did: MIRA, keyId: "d2", revoked: null, unlinked: null };

  /** A claim whose poll the node still works on, and a `no` whose cancel fails. */
  async function uncancelled() {
    const world = setup();
    const poll = later<any>();
    world.node.identity.joinStatus.mockReturnValue(poll.promise);
    await world.join.run(LINK, ME);
    await world.join.run("yes", ME);
    await vi.advanceTimersByTimeAsync(0);
    world.node.identity.cancelJoin.mockRejectedValue(new Error("away"));
    return { ...world, poll, said: await world.join.run("no", ME) };
  }

  it("does not promise that the agent stays out, and tells when the running poll bound it", async () => {
    const { node, wake, join, poll, said } = await uncancelled();
    expect(said).toContain("could not cancel");
    expect(said).toContain("may still join");
    expect(said).toContain("Cancel in your app");

    expect(await join.run("no", ME)).toContain("could not cancel");

    // The node ends the poll it had: it binds, and only then says that it is a member.
    node.identity.status.mockResolvedValue(MEMBER);
    poll.resolve({ state: "spent", keyId: "d2" });
    await vi.advanceTimersByTimeAsync(4000);
    await _watchForTests();
    expect(wake).toHaveBeenCalledOnce();
    expect(wake.mock.calls[0][0]).toContain("You are now a bot");
    expect(wake.mock.calls[0][0]).toContain("could not cancel");
    expect(node.agent.setKind).toHaveBeenCalledWith(AGENT_KIND_BOT);
    expect(node.identity.joinStatus).toHaveBeenCalledOnce();
    expect(saved()).toEqual([]);
  });

  it("looks for a late join also after a restart, and stops at the offer's end", async () => {
    await uncancelled();
    stopBotJoin();
    const { node, wake, join } = setup();
    join.resume();
    await vi.advanceTimersByTimeAsync(700_000);
    await _watchForTests();
    const asked = node.identity.status.mock.calls.length;
    expect(asked).toBeGreaterThan(2);
    await vi.advanceTimersByTimeAsync(10_000);
    expect(node.identity.status.mock.calls.length).toBe(asked);
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
    expect(wake).not.toHaveBeenCalled();
    expect(saved()).toEqual([]);
  });

  it("tells of a join that came while the gateway was down, also past the offer's end", async () => {
    await uncancelled();
    stopBotJoin();
    await vi.advanceTimersByTimeAsync(700_000);
    const { node, wake, join } = setup();
    node.identity.status.mockResolvedValue(MEMBER);
    join.resume();
    await _watchForTests();
    expect(wake.mock.calls[0][0]).toContain("You are now a bot");
  });

  it("looks no more once a later no cancelled it", async () => {
    const { node, wake, join } = await uncancelled();
    node.identity.cancelJoin.mockResolvedValue({ cancelled: true });
    expect(await join.run("no", ME)).toContain("I join nothing");
    await vi.advanceTimersByTimeAsync(4000);
    await _watchForTests();
    const asked = node.identity.status.mock.calls.length;
    await vi.advanceTimersByTimeAsync(10_000);
    expect(node.identity.status.mock.calls.length).toBe(asked);
    expect(wake).not.toHaveBeenCalled();
  });

  it("says it too for a link that would add it as a device", async () => {
    const { node, join } = setup();
    node.identity.claimOffer.mockResolvedValue({ ...CLAIMED, kind: "device" });
    node.identity.cancelJoin.mockRejectedValue(new Error("away"));
    await join.run(LINK, ME);
    const answer = await join.run("yes", ME);
    expect(answer).toContain("I would speak as you");
    expect(answer).toContain("could not cancel");
  });
});

describe("a no that can not be written down", () => {
  const file = () => path.join(dir, "ad4m-bot-claim.json");
  afterEach(() => fs.chmodSync(dir, 0o700));

  /** `no` to a waiting claim, with a cancel that does not reach the node; then a restart. */
  async function refused(lock: () => void) {
    const first = setup();
    await first.join.run(LINK, ME);
    await first.join.run("yes", ME);
    first.node.identity.cancelJoin.mockRejectedValue(new Error("away"));
    lock();
    const said = await first.join.run("no", ME);
    stopBotJoin();
    await vi.advanceTimersByTimeAsync(5000);
    return said;
  }

  it("removes the saved claim, so a restart does not ask for it again", async () => {
    await refused(() => fs.chmodSync(file(), 0o400));
    const { node, join } = setup();
    join.resume();
    await vi.advanceTimersByTimeAsync(5000);
    expect(node.identity.joinStatus).not.toHaveBeenCalled();
  });

  it("says that a restart may ask again when the claim can not be removed either", async () => {
    const said = await refused(() => {
      fs.chmodSync(file(), 0o400);
      fs.chmodSync(dir, 0o500);
    });
    expect(said).toContain("could not cancel");
    expect(said).toContain("after a restart I may ask");
  });
});

describe("no while the link is still looked up", () => {
  it.each([
    ["nothing else is open", false],
    ["another chat's link waits", true],
  ])("stops that lookup, when %s", async (_what, other) => {
    const { node, join } = setup();
    if (other) await join.run(LINK, { key: "telegram|2", agentId: "main" });
    const profile = later<any>();
    node.agent.byDID.mockReturnValueOnce(profile.promise);
    const looked = join.run(LINK, ME);
    await vi.advanceTimersByTimeAsync(0);
    await join.run("no", ME);
    profile.resolve(null);
    expect(await looked).toContain("Stopped");
    expect(await join.run("yes", ME)).not.toContain("R7K Q2M");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
  });
});

describe("status of a saved claim", () => {
  it("does not give its code to another agent, and keeps it", async () => {
    const first = setup();
    await first.join.run(LINK, ME);
    await first.join.run("yes", ME);
    stopBotJoin();
    const other = setup(makeNode(), { toolAgent: async () => "did:key:zOther" });
    other.node.agent.status.mockResolvedValue({ did: "did:key:zOther" });
    other.join.resume();
    await _watchForTests();
    const answer = await other.join.run("status", ME);
    expect(answer).not.toContain("R7K Q2M");
    expect(answer).toContain(AGENT);
    expect(saved()).toHaveLength(1);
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
    vi.unstubAllGlobals();
    _setAgentClientForTests(null);
    _resetModuleState();
  });
  /** An MCP server whose `get_my_did` answers `did`; keeps the tokens it was asked with. */
  function mcp(did: string): string[] {
    const tokens: string[] = [];
    vi.stubGlobal("fetch", async (_url: string, init: any) => {
      const { id, method, params } = JSON.parse(init.body);
      if (method === "tools/call") {
        expect(params.name).toBe("get_my_did");
        tokens.push(new Headers(init.headers).get("authorization") ?? "");
      }
      const result = method === "tools/call" ? { content: [{ type: "text", text: did }] } : {};
      const headers = { "content-type": "application/json", "mcp-session-id": "s1" };
      return new Response(JSON.stringify({ jsonrpc: "2.0", id, result }), { headers });
    });
    return tokens;
  }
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
    return async (args) => (await handler({ ...CHAT, args })).text;
  }

  it("uses the admin credential of the file, never the app token", async () => {
    const connect = vi.fn(() => makeNode());
    _setAgentClientForTests(connect);
    const adminCredentialFile = path.join(dir, "admin");
    fs.writeFileSync(adminCredentialFile, CREDENTIAL, { mode: 0o600 });
    const tokens = mcp(AGENT);
    expect(await command({ mode: "external", token: "app-token", adminCredentialFile })(LINK)).toContain(MIRA);
    expect(tokens).toEqual(["Bearer app-token"]);
    expect(connect).toHaveBeenCalledWith("http://localhost:12000", CREDENTIAL);
  });

  it("refuses when the token is of a user account and not of the node's main agent", async () => {
    const node = makeNode();
    _setAgentClientForTests(() => node);
    const adminCredentialFile = path.join(dir, "admin");
    fs.writeFileSync(adminCredentialFile, CREDENTIAL, { mode: 0o600 });
    mcp("did:key:zTenant");
    const say = command({ mode: "external", token: "user-token", adminCredentialFile });
    expect(await say(LINK)).toContain("did:key:zTenant");
    expect(await say("yes")).toContain("no link");
    expect(node.identity.claimOffer).not.toHaveBeenCalled();
  });

  it("names the agent in the wake", async () => {
    const fetched = vi.fn(async (_url: string, _init: any) => new Response("{}"));
    vi.stubGlobal("fetch", fetched);
    const logger = { info: vi.fn(), error: vi.fn() };
    const config = { wakeUrl: "http://localhost:18789/hooks/wake", wakeToken: "t" };
    expect(await sendWake(config as any, "hello", logger, "code")).toBe(true);
    expect(JSON.parse(fetched.mock.calls[0][1].body)).toEqual({ text: "hello", mode: "now", agentId: "code" });
  });

  it("without that file external mode asks for it and connects nowhere", async () => {
    const connect = vi.fn(() => makeNode());
    _setAgentClientForTests(connect);
    expect(await command({ mode: "external", token: "app-token" })(LINK)).toContain("adminCredentialFile");
    expect(connect).not.toHaveBeenCalled();
  });
});
