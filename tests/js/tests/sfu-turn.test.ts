import { expect } from "chai";
import { createHmac } from "node:crypto";
import { loadIdentityWasm, mintLogin, startCoturn, type Coturn } from "../helpers/sfu/coturn.js";
import { all, Call } from "../helpers/sfu/e2e/call.js";
import { CAMERA, wrtc } from "../helpers/sfu/e2e/media.js";
import { startWorld, type World } from "../helpers/sfu/e2e/world.js";
import { sfuScenario } from "../helpers/sfu/harness.js";
import { TurnClient } from "../helpers/sfu/turnClient.js";
import { pollUntil } from "../utils/utils.js";
import { createSocket } from "node:dgram";
import { f3OneWayNat, w5TurnFallback } from "../helpers/sfu/scenarios/index.js";

const SECRET = "ad4m-test-turn-secret";
/** A login of the relay-login service lasts 12 hours from the request; the pass it was asked with lasts under an hour. */
const LOGIN_LIFETIME_S = 12 * 60 * 60;
/** The slack between the test's clock and the Worker's, and the time a request takes. */
const CLOCK_SLACK_S = 60;

/** The ICE servers `sfu.getConfig` hands `user` for the world's space. */
async function iceServersOf(world: World, user: string) {
  const url = world.url("space");
  const perspective = (await world.users[user].client.perspective.all()).find((p) => p.sharedUrl === url)!;
  // The config leaves the field out when the list is empty.
  return (await perspective.getNeighbourhoodProxy().sfuConfig(url)).iceServers ?? [];
}

/** Every candidate a connection that may only use the relay gathers from `iceServers`. */
async function relayCandidates(iceServers: RTCIceServer[]): Promise<string[]> {
  const pc = new wrtc.RTCPeerConnection({ iceServers, iceTransportPolicy: "relay" });
  const candidates: string[] = [];
  const gathered = new Promise<void>((resolve) => {
    pc.onicecandidate = ({ candidate }: RTCPeerConnectionIceEvent) => {
      if (candidate?.candidate) candidates.push(candidate.candidate);
      else if (!candidate) resolve();
    };
  });
  try {
    pc.createDataChannel("probe");
    await pc.setLocalDescription(await pc.createOffer());
    await gathered;
    return candidates;
  } finally {
    pc.close();
  }
}

/**
 * A caller whose UDP to the SFU is blocked gets in through a TURN relay, with
 * credentials the relay-login service mints from the relay's shared secret for
 * an identity with a membrane pass.
 *
 * A real coturn, the real relay-login Worker (`wrangler dev`, with `TURN_URLS` and
 * `TURN_SECRET`), a real identity-store with a vouching service of its own, and a
 * seed that names the Worker as its `relayLogin`; the executor has no
 * `sfu_ice_servers`. Needs Docker, and the test languages prepared in local mode.
 */
describe("SFU: calls through a TURN relay with credentials from the relay-login service", function () {
  this.timeout(600_000);
  let coturn: Coturn;
  let world: World;
  let call: Call;

  before(async () => {
    coturn = await startCoturn(SECRET);
    world = await startWorld({
      id: `turn-${Date.now().toString(36)}`,
      users: [{ name: "ann", vouched: true }, { name: "ben", vouched: true }, { name: "gus" }],
      neighbourhoods: [{ name: "space", owner: "ann", members: ["ann", "ben", "gus"], call: { mode: "designated" } }],
      relay: { urls: [coturn.url], secret: SECRET },
    });
    call = new Call(world, "space", "relay", () => {}, CAMERA);
  });

  after(async () => {
    await call?.end().catch(() => {});
    await world?.stop();
    coturn?.stop();
  });

  it("hands each vouched member a pair of their own that lasts about 12 hours, not as long as their pass, and never the secret", async () => {
    for (const name of ["ann", "ben"]) {
      const before = Math.floor(Date.now() / 1000);
      const servers = await iceServersOf(world, name);
      const after = Math.ceil(Date.now() / 1000);

      expect(servers).to.have.length(1);
      expect(JSON.stringify(servers)).not.to.contain(SECRET);
      const { urls, username, credential } = servers[0] as { urls: string[]; username: string; credential: string };
      expect(urls).to.deep.equal([coturn.url]);
      const expiry = Number(username.slice(0, username.indexOf(":")));
      expect(username.slice(username.indexOf(":") + 1)).to.equal(world.users[name].didScid);
      expect(expiry).to.be.within(before + LOGIN_LIFETIME_S - CLOCK_SLACK_S, after + LOGIN_LIFETIME_S + CLOCK_SLACK_S);
      expect(credential).to.equal(createHmac("sha1", SECRET).update(username).digest("base64"));
    }
  });

  it("hands a member without a vouching note no relay", async () => {
    expect(await iceServersOf(world, "gus")).to.deep.equal([]);
  });

  it("the relay refuses a credential made with another secret", async () => {
    const [minted] = await iceServersOf(world, "ann");
    const forged = createHmac("sha1", "another-secret").update(minted.username!).digest("base64");

    expect(await relayCandidates([{ ...minted, credential: forged }]), "wrong secret").to.deep.equal([]);
    const allocated = await relayCandidates([minted]);
    expect(allocated, "the executor's pair").not.to.be.empty;
    for (const candidate of allocated) expect(candidate).to.contain(" typ relay ");
  });

  it("a participant that may only use the relay is in the SFU call, media both ways", async () => {
    // Only what the relay logs from here on: the test above allocated too.
    const logged = coturn.log().length;
    await call.join(["ann"], { relayOnly: true });
    await call.join(["ben"]);
    await call.eventually(call.topologyIs("sfu"), 30_000, "topology");
    await call.eventually(all(call.rosterIsEveryone(), call.hearsEveryone(), call.seesEveryone()), 60_000, "media");

    const snapshots = await call.snapshots();
    const ann = snapshots.get("ann")!;
    const ben = snapshots.get("ben")!;
    console.log(`ann's selected pairs: ${JSON.stringify(ann.selectedLocals)} to ${ann.selectedRemotes.join(" ")}`);
    console.log(`ben's selected pairs: ${JSON.stringify(ben.selectedLocals)} to ${ben.selectedRemotes.join(" ")}`);
    expect(ann.selectedLocals).not.to.be.empty;
    for (const local of ann.selectedLocals) expect(local).to.deep.equal({ candidateType: "relay", relayProtocol: "tcp" });
    expect(ben.selectedLocals).not.to.be.empty;
    for (const local of ben.selectedLocals) expect(local.candidateType).not.to.equal("relay");

    // The relay's own account: it allocated for ann, under her minted username.
    const allocations = coturn.log().slice(logged).match(/allocation new, .*$/gm) ?? [];
    console.log(`the relay's allocations during the call:\n${allocations.join("\n")}`);
    expect(allocations).not.to.be.empty;
    for (const allocation of allocations) {
      expect(allocation).to.match(new RegExp(`username=<\\d+:${world.users.ann.didScid}>`));
    }
    await call.eventually(call.noErrors(), 10_000, "errors");
  });

  /**
   * W5 and F3 of the wind tunnel need a relay and a login for it (`TURN_URL`, `TURN_USERNAME`,
   * `TURN_CREDENTIAL`): here the login is the one the relay-login service granted ann.
   */
  describe("the relay-only scenarios of the wind tunnel", function () {
    const names = ["TURN_URL", "TURN_USERNAME", "TURN_CREDENTIAL"] as const;

    before(async () => {
      const [granted] = (await iceServersOf(world, "ann")) as { urls: string[]; username: string; credential: string }[];
      expect(granted, "the relay-login service's grant for ann").to.exist;
      process.env.TURN_URL = granted.urls[0];
      process.env.TURN_USERNAME = granted.username;
      process.env.TURN_CREDENTIAL = granted.credential;
    });

    after(() => {
      for (const name of names) delete process.env[name];
    });

    sfuScenario(w5TurnFallback, 120_000);
    sfuScenario(f3OneWayNat);
  });
});

/**
 * What the relay does with a login that ends while its allocation lives. A call that outlasts its
 * login (12 hours) keeps its allocation, because coturn checks the login once, when the allocation
 * is made, and answers each Refresh from the key it stored; every new allocation (a peer that joins
 * late, an ICE restart on a new network, a rebuild) is made with the login the client holds then,
 * which is why the SDK reads the executor's current ICE servers each time (`MeshManager`,
 * `SfuManager`). Logins are minted here with a short life. The allocations are made and refreshed
 * by a bare TURN client: a browser refreshes a coturn allocation 9 minutes after its first refresh,
 * at a time a test cannot move.
 */
describe("TURN: a login that ends during a call", function () {
  this.timeout(120_000);
  const LOGIN_S = 8;
  const MEMBER = "did:scid:coasys:1:test-member";
  let coturn: Coturn;
  let host: string;
  let port: number;

  before(async () => {
    // Before any login's expiry is computed: this can build the package.
    await loadIdentityWasm();
    coturn = await startCoturn(SECRET);
    const { hostname, port: listening } = new URL(coturn.url.replace(/^turn:/, "turn://"));
    host = hostname;
    port = Number(listening);
  });

  after(() => coturn?.stop());

  const loginEndingIn = (seconds: number) => {
    const expiry = Math.floor(Date.now() / 1000) + seconds;
    return { expiry, ...mintLogin(SECRET, MEMBER, expiry) };
  };
  const endOf = (login: { expiry: number }) => login.expiry * 1000;
  const untilEnd = (login: { expiry: number }) =>
    pollUntil(() => Date.now() > endOf(login) + 1_000, { timeoutMs: 60_000, intervalMs: 100, label: "the login to end" });
  /** The relay's log lines about `username`. */
  const relayLines = (username: string) => coturn.log().split("\n").filter((text) => text.includes(username));

  it("an allocation made before the login ended is refreshed, and relays both ways, after it ended", async () => {
    const login = loginEndingIn(LOGIN_S);
    const client = await TurnClient.connect(host, port);
    const peer = createSocket("udp4");
    try {
      const allocated = await client.allocate(login);
      expect(allocated.ok, `the allocation with the live login: ${allocated.code}`).to.equal(true);
      peer.bind(0, host);
      await new Promise((resolve) => peer.once("listening", resolve));
      const peerAddress = { ip: host, port: peer.address().port };
      expect((await client.createPermission(peerAddress)).ok, "the permission before the end").to.equal(true);

      await untilEnd(login);

      // The login ended: the allocation still takes a refresh, a permission, and carries data both ways.
      expect((await client.refresh(600)).ok, "a refresh after the login ended").to.equal(true);
      expect((await client.createPermission(peerAddress)).ok, "a permission after the login ended").to.equal(true);
      const fromPeer = new Promise<Buffer>((resolve) => peer.once("message", resolve));
      client.send(peerAddress, Buffer.from("to the peer"));
      expect((await fromPeer).toString(), "the peer receives what the client sent").to.equal("to the peer");
      peer.send(Buffer.from("to the client"), client.relayed!.port, client.relayed!.ip);
      await pollUntil(() => client.received.length > 0, { timeoutMs: 10_000, intervalMs: 50, label: "the relayed data" });
      expect(client.received[0].data.toString(), "the client receives what the peer sent").to.equal("to the client");

      await pollUntil(() => relayLines(login.username).some((line) => /REFRESH processed, success/.test(line)), {
        timeoutMs: 10_000,
        intervalMs: 100,
        label: "the relay's account of the refresh",
      });
      expect(relayLines(login.username).filter((line) => /have expired/.test(line)), "refusals of the login").to.deep.equal([]);
      expect(relayLines(login.username).filter((line) => /(REFRESH|ALLOCATE) processed, error/.test(line)), "refused requests").to.deep.equal([]);
    } finally {
      peer.close();
      client.close();
    }
  });

  it("a new allocation with the ended login is refused, one with a fresh login is made", async () => {
    const ended = loginEndingIn(2);
    await untilEnd(ended);

    expect(await relayCandidates([{ urls: [coturn.url], ...ended }]), "the ended login").to.deep.equal([]);
    await pollUntil(() => relayLines(ended.username).some((line) => /have expired/.test(line)), {
      timeoutMs: 30_000,
      intervalMs: 100,
      label: "the relay to say the login expired",
    });
    const bare = await TurnClient.connect(host, port);
    try {
      const refused = await bare.allocate(ended);
      expect([refused.ok, refused.code], "a bare Allocate with the ended login").to.deep.equal([false, 401]);
    } finally {
      bare.close();
    }

    const fresh = loginEndingIn(LOGIN_S);
    const candidates = await relayCandidates([{ urls: [coturn.url], ...fresh }]);
    expect(candidates, "the fresh login").not.to.be.empty;
    for (const candidate of candidates) expect(candidate).to.contain(" typ relay ");
  });
});
