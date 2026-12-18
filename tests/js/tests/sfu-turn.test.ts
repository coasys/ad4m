import { expect } from "chai";
import { createHmac } from "node:crypto";
import { startCoturn, type Coturn } from "../helpers/sfu/coturn.js";
import { all, Call } from "../helpers/sfu/e2e/call.js";
import { CAMERA, wrtc } from "../helpers/sfu/e2e/media.js";
import { startWorld, type World } from "../helpers/sfu/e2e/world.js";

const SECRET = "ad4m-test-turn-secret";
const LIFETIME_S = 24 * 60 * 60;

/** The ICE servers `sfu.getConfig` hands `user` for the world's space. */
async function iceServersOf(world: World, user: string) {
  const url = world.url("space");
  const perspective = (await world.users[user].client.perspective.all()).find((p) => p.sharedUrl === url)!;
  return (await perspective.getNeighbourhoodProxy().sfuConfig(url)).iceServers!;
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
 * credentials the executor mints from the relay's shared secret.
 *
 * A real coturn and one executor whose `sfu_ice_servers` entry holds its
 * secret. Needs Docker, and the test languages prepared in local mode.
 */
describe("SFU: calls through a TURN relay with minted credentials", function () {
  this.timeout(600_000);
  let coturn: Coturn;
  let world: World;
  let call: Call;

  before(async () => {
    coturn = await startCoturn(SECRET);
    world = await startWorld({
      id: `turn-${Date.now().toString(36)}`,
      users: [{ name: "ann" }, { name: "ben" }],
      neighbourhoods: [{ name: "space", owner: "ann", members: ["ann", "ben"], call: { mode: "designated" } }],
      executorEnv: { AD4M_SFU_ICE_SERVERS: JSON.stringify([{ urls: [coturn.url], secret: SECRET }]) },
    });
    call = new Call(world, "space", "relay", () => {}, CAMERA);
  });

  after(async () => {
    await call?.end().catch(() => {});
    await world?.stop();
    coturn?.stop();
  });

  it("hands each member a pair of their own, and never the secret", async () => {
    for (const name of ["ann", "ben"]) {
      const before = Math.floor(Date.now() / 1000);
      const servers = await iceServersOf(world, name);
      const after = Math.ceil(Date.now() / 1000);

      expect(servers).to.have.length(1);
      expect(JSON.stringify(servers)).not.to.contain(SECRET);
      const { urls, username, credential } = servers[0] as { urls: string[]; username: string; credential: string };
      expect(urls).to.deep.equal([coturn.url]);
      const expiry = Number(username.slice(0, username.indexOf(":")));
      expect(username.slice(username.indexOf(":") + 1)).to.equal(world.users[name].did);
      expect(expiry).to.be.within(before + LIFETIME_S, after + LIFETIME_S);
      expect(credential).to.equal(createHmac("sha1", SECRET).update(username).digest("base64"));
    }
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
      expect(allocation).to.match(new RegExp(`username=<\\d+:${world.users.ann.did}>`));
    }
    await call.eventually(call.noErrors(), 1, "errors");
  });
});
