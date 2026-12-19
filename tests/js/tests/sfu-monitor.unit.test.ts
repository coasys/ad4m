import { expect } from "chai";
import { runInNewContext } from "node:vm";
import childProcess from "node:child_process";
import { syncBuiltinESMExports } from "node:module";
import { PassThrough } from "node:stream";
import { EventEmitter } from "node:events";
import { leaseNet, type NetLease } from "../helpers/sfu/net.js";
import { installCallHarness } from "../helpers/sfu/browser/page.js";
import { mkdtempSync, readFileSync, readdirSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import sinon from "sinon";
import { Monitor, mediaGrowth, type Tick, type Rules } from "../helpers/sfu/invariants.js";
import { createTelemetry } from "../helpers/sfu/telemetry.js";
import { injectFault } from "../helpers/sfu/faults/inject.js";
import { Call, all } from "../helpers/sfu/e2e/call.js";
import { Hearing, toneFor } from "../helpers/sfu/e2e/media.js";
import type { Snapshot } from "../helpers/sfu/e2e/protocol.js";
import type { World } from "../helpers/sfu/e2e/world.js";
import { e15Row } from "../helpers/sfu/e2e/scenarios/e15-one-dropout.js";
import { e16Row } from "../helpers/sfu/e2e/scenarios/e16-switch-topology.js";
import { e7Definition } from "../helpers/sfu/e2e/scenarios/e7-executor-restart.js";
import { faultSteps, type E2eContext } from "../helpers/sfu/e2e/scenario.js";

const rules: Rules = { recoverMs: 200, deadPairMs: 100, rosterConvergeMs: 100, rpcP95Ms: 50, rpcMaxMs: 100 };
const names = ["a", "b", "c"];
function ticks(at: number, count = at + 1, users = names): Tick[] {
  return users.map((user) => ({
    at, user, joined: true, participantId: `${user}-1`, incarnation: "1", rebuilds: 0,
    roster: users.filter((n) => n !== user).map((n) => `${n}-1`),
    pairs: users.filter((n) => n !== user).map((sender) => ({ receiver: user, sender: `${sender}-1`, audioPkts: count, videoPkts: count, videoFrames: count })),
    intent: { audio: "send", video: "send" }, ice: [], rpcLatencyMs: [], rpcInFlight: [], errors: [], left: [], rebuildEvents: [], failures: [],
  }));
}
function setup() {
  const truth = new Set(names);
  const monitor = new Monitor([], rules, () => truth, { evidence: false });
  const feed = (at: number, edit: (t: Tick[]) => void = () => {}, count?: number) => {
    const t = ticks(at, count); edit(t); monitor.observe(t, at); return t;
  };
  const violations = (rule: string) => monitor.result().violations.filter((v) => v.rule === rule);
  return { monitor, truth, feed, violations };
}

describe("SFU Monitor", () => {
  it("stop rejects unresolved roster and initial media when no sampler is running", async () => {
    for (const missing of ["roster", "media"] as const) {
      const { monitor, feed } = setup();
      feed(0, (t) => {
        if (missing === "roster") t[0].roster.push("ghost");
        else t[0].pairs = [];
      });
      const result = await monitor.stop();
      expect(result.violations.some((v) => v.rule === missing)).to.equal(true);
      // A named final step may stop first; the runner must retain its completeness verdict.
      expect(await monitor.stop()).to.equal(result);
    }
  });
  it("stop rejects truth members without any probe evidence", async () => {
    const { monitor } = setup();
    monitor.observe(ticks(0).slice(0, 2), 0);
    expect((await monitor.stop()).violations.some((v) => v.rule === "probe" && v.user === "c")).to.equal(true);
  });
  it("stop returns immediately when membership and media evidence is complete", async () => {
    const { monitor, feed } = setup(); feed(0); feed(50);
    expect((await monitor.stop()).violations).to.deep.equal([]);
  });
  for (const missing of ["media", "roster"] as const) for (const resolves of [true, false]) {
    it(`stop samples a late rejoin's ${missing} until ${resolves ? "it resolves within grace" : "its original deadline"}`, async () => {
      const clock = sinon.useFakeTimers();
      const truth = new Set(["a", "b"]);
      let rejoined = false;
      const samples: number[] = [];
      const bounds = { ...rules, recoverMs: 1_000, deadPairMs: 1_000, rosterConvergeMs: 750 };
      const monitor = new Monitor(["a", "b"].map((name) => ({ name, tick: async () => {
        const at = Date.now(); samples.push(at);
        const tick = ticks(at, at + 1, [...truth]).find((t) => t.user === name)!;
        if (rejoined) {
          if (name === "b") tick.participantId = "b-2";
          tick.roster = tick.roster.map((id) => id === "b-1" ? "b-2" : id);
          for (const pair of tick.pairs) if (pair.sender === "b-1") pair.sender = "b-2";
        }
        if (name === "a" && rejoined && (!resolves || at < 1_600)) {
          if (missing === "roster") tick.roster = [];
          else {
            if (at < 1_600) tick.pairs[0].audioPkts = 0;
            tick.pairs[0].videoPkts = tick.pairs[0].videoFrames = 0;
          }
        }
        return tick;
      } })), bounds, () => truth, { evidence: false });
      try {
        monitor.start(250);
        await clock.tickAsync(999);
        truth.delete("b"); monitor.truthChanged();
        truth.add("b"); monitor.truthChanged(); rejoined = true;
        await clock.tickAsync(401); // The new pair was first sampled 400 ms before stop.
        let done = false;
        const ending = monitor.stop().then((result) => { done = true; return result; });
        await clock.tickAsync(0);
        expect(done).to.equal(false);
        expect(monitor.result().violations).to.deep.equal([]);
        const deadline = 1_000 + (missing === "media" ? bounds.recoverMs : bounds.rosterConvergeMs);
        const finishAt = resolves ? 1_650 : deadline;
        await clock.tickAsync(finishAt - Date.now() - 1);
        expect(done).to.equal(false);
        expect(monitor.result().violations).to.deep.equal([]);
        await clock.tickAsync(1);
        expect(done).to.equal(true);
        const result = await ending;
        if (resolves) expect(result.violations).to.deep.equal([]);
        else {
          expect(result.violations.length).to.be.greaterThan(0);
          expect(result.violations.every((v) => v.rule === missing && v.at === deadline)).to.equal(true);
        }
        expect(samples).to.include(1_650);
        expect(await monitor.stop()).to.equal(result);
        const collected = samples.length;
        await clock.tickAsync(1_000);
        expect(samples).to.have.length(collected);
      } finally { await monitor.abort(); clock.restore(); }
    });
  }
  for (const overdue of [false, true]) it(`running stop returns immediately with ${overdue ? "an overdue roster" : "complete evidence"}`, async () => {
    const clock = sinon.useFakeTimers();
    const monitor = new Monitor(names.map((name) => ({ name, tick: async () => {
      const tick = ticks(Date.now()).find((t) => t.user === name)!;
      if (overdue && name === "a") tick.roster = [];
      return tick;
    } })), rules, () => new Set(names), { evidence: false });
    try {
      monitor.start(50);
      await clock.tickAsync(150);
      let done = false;
      const ending = monitor.stop().then((result) => { done = true; return result; });
      await clock.tickAsync(0);
      expect(done).to.equal(true);
      const result = await ending;
      if (overdue) expect(result.violations.some((v) => v.rule === "roster")).to.equal(true);
      else expect(result.violations).to.deep.equal([]);
    } finally { await monitor.abort(); clock.restore(); }
  });
  for (const change of ["replacement", "hung probe"] as const) it(`stop's remaining bound survives a ${change}`, async () => {
    const clock = sinon.useFakeTimers();
    const users = ["a", "b"];
    const monitor = new Monitor(users.map((name) => ({ name, tick: async () => {
      const at = Date.now();
      if (change === "hung probe" && name === "a" && at >= 180) return new Promise<Tick>(() => {});
      const tick = ticks(at, at + 1, users).find((t) => t.user === name)!;
      if (name === "a") tick.pairs[0].videoPkts = tick.pairs[0].videoFrames = 0;
      if (change === "replacement" && at >= 130) {
        const id = `b-${at}`;
        if (name === "b") tick.participantId = id;
        tick.roster = tick.roster.map((p) => p === "b-1" ? id : p);
        for (const pair of tick.pairs) if (pair.sender === "b-1") pair.sender = id;
      }
      return tick;
    } })), rules, () => new Set(users), { evidence: false });
    try {
      monitor.start(50);
      await clock.tickAsync(80);
      let done = false;
      const ending = monitor.stop().then((result) => { done = true; return result; });
      await clock.tickAsync(119);
      expect(done).to.equal(false);
      expect(monitor.result().violations).to.deep.equal([]);
      await clock.tickAsync(1);
      expect(done).to.equal(true);
      const result = await ending;
      expect(result.violations.some((v) => v.rule === "media" && v.at === 200)).to.equal(true);
      if (change === "hung probe") expect(result.violations.some((v) => v.rule === "probe" && v.at === 200)).to.equal(true);
    } finally { await monitor.abort(); clock.restore(); }
  });
  it("passes all six rules on a healthy call", () => {
    const { feed, monitor } = setup(); feed(0); feed(50); feed(250); feed(300);
    expect(monitor.result().violations).to.deep.equal([]);
  });
  it("flags a stalled pair outside faults", () => {
    const { feed, violations } = setup(); feed(0); feed(50); feed(201, (t) => { t[0].pairs[0].videoFrames = 51; });
    expect(violations("media")).to.have.length(1);
  });
  it("missing pairs cannot turn unchanged positive counters into fresh growth", () => {
    const { feed, violations } = setup(); feed(0, () => {}, 100);
    for (const at of [40, 80, 120, 160, 200]) feed(at, (t) => {
      t[0].pairs = at % 80 ? [] : t[0].pairs.map((p) => ({ ...p, audioPkts: 100, videoPkts: 100, videoFrames: 100 }));
    }, 100 + at);
    expect(violations("media")).to.have.length(2);
    expect(violations("asymmetric")).to.have.length(1);
  });
  for (const received of [false, true]) it(`a replacement ${received ? "with" : "without"} its own decoded frames ${received ? "satisfies" : "owes"} initial media at stop`, async () => {
    const hearing = new Hearing();
    const receivers = (hearing as unknown as { receivers: Map<string, unknown> }).receivers;
    const receiver = (kind: string, frames: number) => ({ frames, recentFrames: 0, width: 0, height: 0,
      track: { kind }, dominantTone: () => null, stop() {} });
    const participant = (suffix: string) => ({ agentDid: "did:b", participantId: "b-1",
      stream: { getTracks: () => ["audio", "video"].map((kind) => ({ id: kind + suffix, kind })) } }) as never;
    const key = () => "b-1";
    receivers.set("audio1", receiver("audio", 40));
    receivers.set("video1", receiver("video", 25));
    const { feed, monitor } = setup();
    const connection = (incarnation: string, at: number) => ({ incarnation, at, ice: "connected", session: 1, peers: ["b-1"] });
    const sample = (at: number, suffix: string) => feed(at, (batch) => {
      const media = hearing.remotes([participant(suffix)], [], key, "current")["b-1"];
      Object.assign(batch[0].pairs[0], { audioPkts: 0, videoPkts: 0, audioFrames: media.audioFrames, videoFrames: media.videoFrames });
      batch[0].connections = [connection("old", 0)];
      if (suffix === "2") {
        batch[0].connections.push(connection("new", 50));
        batch[0].failures = [{ connection: "old", at: 49, kind: "ice", reason: "failed before replacement" }];
      }
    });
    sample(0, "1");
    receivers.set("audio2", receiver("audio", received ? 3 : 0));
    receivers.set("video2", receiver("video", received ? 2 : 0));
    sample(50, "2");
    const current = hearing.remotes([participant("2")], [], key, "current")["b-1"];
    expect([current.audioFrames, current.videoFrames]).to.deep.equal(received ? [3, 2] : [0, 0]);
    // Reading current counters first still credits the retired frames to legacy consumers.
    const cumulative = hearing.remotes([participant("2")], [], key)["b-1"];
    expect([cumulative.audioFrames, cumulative.videoFrames]).to.deep.equal(received ? [43, 27] : [40, 25]);
    const result = await monitor.stop();
    if (received) expect(result.violations).to.deep.equal([]);
    else {
      expect(result.violations).to.have.length(1);
      expect(result.violations[0]).to.include({ rule: "media", user: "a" });
    }
    hearing.stop();
  });
  it("explicit receiver connection replacement starts a new counter baseline", () => {
    const { feed, violations } = setup();
    const connection = (id: string, at: number) => ({ incarnation: id, at, ice: "connected", session: 1, peers: ["sfu"] });
    feed(0, (t) => { t[0].connections = [connection("1", 0)]; }, 100);
    feed(50, (t) => { t[0].connections = [connection("1", 0)]; }, 150);
    feed(150, (t) => {
      t[0].connections = [connection("1", 0), connection("2", 150)];
      t[0].failures = [{ connection: "1", at: 149, kind: "ice", reason: "failed before replacement" }];
      for (const p of t[0].pairs) p.audioPkts = p.videoPkts = p.videoFrames = 1;
    });
    expect(violations("media")).to.deep.equal([]);
    expect(violations("rebuild")).to.deep.equal([]);
  });
  it("requires fresh media by the recovery deadline, including missing pairs", () => {
    const { feed, monitor, violations } = setup(); feed(0);
    monitor.addFault({ id: "f", kind: "loss", users: ["a"], start: 10, end: 100 });
    feed(101); feed(301, (t) => { t[0].pairs = []; });
    expect(violations("recovery")).to.have.length(1);
  });
  it("accepts media recovered from a baseline wholly after clear", () => {
    const { feed, monitor } = setup(); feed(0);
    monitor.addFault({ id: "f", kind: "loss", users: ["a"], start: 10, end: 100 });
    feed(101); feed(250); feed(301);
    expect(monitor.result().violations).to.deep.equal([]);
  });
  it("does not use a collection that straddled clear as recovery evidence", () => {
    const { monitor, feed, violations } = setup(); feed(0);
    monitor.addFault({ id: "f", kind: "loss", users: ["a"], start: 10, end: 100 });
    monitor.observe(ticks(110), 90); feed(301);
    expect(violations("recovery")).to.have.length(1);
  });
  for (const intent of ["muted", "removed", "receive-only"] as const) {
    it(`${intent} tracks are not stalls`, () => {
      const { feed, monitor } = setup();
      const mute = (t: Tick[]) => { for (const s of t) s.intent = { audio: intent, video: intent }; };
      feed(0, mute, 0); feed(500, mute, 0);
      expect(monitor.result().violations).to.deep.equal([]);
    });
  }
  it("starts a new media grace when a track is unmuted", () => {
    const { feed, monitor } = setup();
    feed(0, (t) => { for (const s of t) s.intent.video = "muted"; });
    feed(500, (t) => { for (const s of t) for (const p of s.pairs) p.videoPkts = p.videoFrames = 0; }); feed(550);
    expect(monitor.result().violations).to.deep.equal([]);
  });
  it("video intent changes cannot renew a stalled audio track's obligation", () => {
    for (const count of [0, 100]) {
      const { feed, violations } = setup();
      for (const at of [0, 50, 100, 150, 201]) feed(at, (t) => {
        t[1].intent.video = at % 100 ? "muted" : "send";
        t[0].pairs.find((p) => p.sender === "b-1")!.audioPkts = count;
      });
      expect(violations("media").some((v) => v.user === "a" && v.detail.includes("from b"))).to.equal(true);
    }
  });
  const rebuilt = (at: number, failure = false) => (t: Tick[]) => {
    t[0].incarnation = "2"; t[0].rebuilds = 1;
    t[0].rebuildEvents = [{ at, incarnation: "2", reason: "connection recreated" }];
    if (failure) {
      t[0].connections = [{ incarnation: "pc", at: 0, ice: "failed", session: 1, peers: ["sfu"] }];
      t[0].failures = [{ connection: "pc", at: at - 1, kind: "ice", reason: "failed" }];
    }
  };
  it("allows a rebuild inside a fault and its bounded recovery window", () => {
    for (const at of [50, 250]) {
      const { feed, monitor, violations } = setup(); feed(0);
      monitor.addFault({ id: "f", kind: "cut", users: ["a"], start: 10, end: 100 });
      feed(at, rebuilt(at)); expect(violations("rebuild")).to.deep.equal([]);
    }
  });
  it("flags a rebuild outside recovery, even when sampled later", () => {
    const { feed, monitor, violations } = setup(); feed(0);
    monitor.addFault({ id: "f", kind: "cut", users: ["a"], start: 10, end: 100 });
    feed(400, rebuilt(301)); expect(violations("rebuild")).to.have.length(1);
  });
  it("allows an ICE/SDP failure to cover a rebuild, but not forever", () => {
    const { feed, violations } = setup(); feed(0); feed(50, rebuilt(50, true));
    expect(violations("rebuild")).to.deep.equal([]);
    feed(500, (t) => { rebuilt(500)(t); t[0].incarnation = "3"; t[0].rebuilds = 2; t[0].rebuildEvents[0].incarnation = "3"; });
    expect(violations("rebuild")).to.have.length(1);
  });
  it("flags a silently changed incarnation without a rebuild event", () => {
    const { feed, violations } = setup(); feed(0); feed(50, (t) => { t[0].incarnation = "2"; });
    expect(violations("rebuild")).to.have.length(1);
  });
  it("bounds roster convergence from scenario truth, not the observed roster", () => {
    const { feed, violations } = setup(); feed(0, (t) => { t[0].roster = []; });
    feed(101, (t) => { t[0].roster = []; });
    expect(violations("roster")).to.have.length(1);
  });
  it("allows a replacement id to converge without confusing a late old-id departure", () => {
    const { feed, monitor, truth } = setup(); feed(0); truth.delete("b");
    monitor.truthChanged(49);
    feed(50, (t) => { t[0].left = [{ at: 50, participantId: "b-1" }]; });
    truth.add("b");
    const replacement = (t: Tick[]) => {
      t[1].participantId = "b-2";
      for (const s of t) { s.roster = s.roster.map((p) => p === "b-1" ? "b-2" : p); for (const p of s.pairs) if (p.sender === "b-1") p.sender = "b-2"; }
      t[0].left = [{ at: 75, participantId: "b-1" }];
    };
    feed(75, replacement); feed(150, replacement);
    expect(monitor.result().violations).to.deep.equal([]);
  });
  it("flags unexpected participant-left even if the peer rejoins before sampling", () => {
    const { feed, violations } = setup(); feed(0); feed(50, (t) => { t[0].left = [{ at: 25, participantId: "b-1" }]; });
    expect(violations("departure")).to.have.length(1);
  });
  it("orders teardown departures before a same-millisecond reporter rejoin, but flags the next millisecond", () => {
    const { feed, monitor, truth, violations } = setup(); feed(0);
    truth.delete("a"); monitor.truthChanged(25);
    const teardown = ["b-1", "c-1"].map((participantId) => ({ at: 50, participantId }));
    // The awaited leave finishes, then the parent records rejoin in the same millisecond.
    truth.add("a"); monitor.truthChanged(50);
    const rejoined = (t: Tick[]) => {
      t[0].participantId = "a-2";
      t[0].identities = [{ at: 0, participantId: "a-1" }, { at: 50, participantId: "a-2" }];
      for (const tick of t) {
        tick.roster = tick.roster.map((id) => id === "a-1" ? "a-2" : id);
        for (const pair of tick.pairs) if (pair.sender === "a-1") pair.sender = "a-2";
      }
      t[0].left = teardown;
    };
    feed(75, rejoined);
    expect(monitor.result().violations).to.deep.equal([]);
    feed(100, (t) => {
      rejoined(t);
      t[0].left = [...teardown, ...teardown.map((event) => ({ ...event, at: 51 }))];
    });
    expect(violations("departure").map(({ at, user, detail }) => ({ at, user, detail }))).to.deep.equal(
      ["b-1", "c-1"].map((id) => ({ at: 51, user: "a", detail: `a reported participant-left for still-joined ${id}` })),
    );
  });
  it("allows only the long media dropout's bounded expected expiration before rejoin", () => {
    for (const [at, uninterrupted, subject, expected] of [
      [15_000, false, "b", 0], [4_000, false, "b", 1],
      [15_000, true, "b", 1], [15_000, false, "c", 1], [90_002, false, "b", 1],
    ] as const) {
      const { monitor, feed, violations } = setup(); feed(0);
      monitor.addFault({ id: "long-dropout", kind: "media-loss", users: ["b"], start: 1, end: 30_001,
        recoverMs: 60_000, uninterrupted,
        expectedDepartures: [{ user: "b", afterMs: 10_000, untilMs: 90_000 }] });
      feed(at, (t) => { t[0].left = [{ at, participantId: `${subject}-1` }]; });
      expect(violations("departure")).to.have.length(expected);
    }
  });
  it("binds dropout expiration to the affected incarnation after replacement and recovery", async () => {
    const clock = sinon.useFakeTimers();
    try {
      const { monitor, feed, violations } = setup(); feed(0);
      const fault = injectFault(monitor, { kind: "long-dropout", async apply() {}, async clear() {} }, ["b"], {
        recoverMs: 60_000, expectedDepartures: [{ user: "b", afterMs: 10_000, untilMs: 90_000 }],
      });
      clock.tick(1); await fault.apply();
      clock.tick(14_999);
      feed(Date.now(), (t) => { t[0].left = [{ at: 15_000, participantId: "b-1" }]; });
      expect(violations("departure")).to.deep.equal([]);
      clock.tick(15_001); await fault.clear();
      const replacement = (t: Tick[]) => {
        t[1].participantId = "b-2";
        t[1].identities = [{ at: 0, participantId: "b-1" }, { at: 31_000, participantId: "b-2" }];
        for (const tick of t) {
          tick.roster = tick.roster.map((id) => id === "b-1" ? "b-2" : id);
          for (const pair of tick.pairs) if (pair.sender === "b-1") pair.sender = "b-2";
        }
      };
      clock.tick(999); feed(Date.now(), replacement);
      clock.tick(4_000); feed(Date.now(), replacement);
      expect(monitor.result().metrics.recoveryMs["long-dropout"]).to.deep.equal([4_999]);
      expect(monitor.result().violations).to.deep.equal([]);
      clock.tick(5_000);
      feed(Date.now(), (t) => {
        replacement(t);
        // Healthy counters/rosters cannot hide a transient departure of the new ID.
        t[0].left = [{ at: 40_000, participantId: "b-2" }];
        // Another receiver reports the original expiration late, after replacement.
        t[2].left = [{ at: 15_000, participantId: "b-1" }];
      });
      expect(violations("departure")).to.have.length(1);
      expect(violations("departure")[0]).to.include({ at: 40_000, user: "a" });
      expect(violations("departure")[0].detail).to.contain("b-2");
      expect(fault.window!.expectedDepartures![0]).to.include({ participantId: "b-1" });
    } finally { clock.restore(); }
  });
  it("refuses a departure allowance without a sampled affected incarnation", async () => {
    const { monitor } = setup();
    let applied = false;
    const fault = injectFault(monitor, { kind: "long-dropout", async apply() { applied = true; }, async clear() {} }, ["b"], {
      expectedDepartures: [{ user: "b", afterMs: 10_000, untilMs: 90_000 }],
    });
    let error: unknown;
    try { await fault.apply(); } catch (caught) { error = caught; }
    expect(error).to.be.instanceOf(Error);
    expect(String(error)).to.contain("b");
    expect(applied).to.equal(false);
    expect(monitor.faults).to.deep.equal([]);
  });
  it("e7 binds every user's expected departure to its pre-restart ID and finite bound", async () => {
    for (const [offset, replacement, expected] of [
      [1_000, false, 0], [90_000, false, 0], [90_001, false, 12], [1_000, true, 12],
    ] as const) {
      const clock = sinon.useFakeTimers();
      try {
        const users = e7Definition.world.users.map((u) => u.name);
        const monitor = new Monitor([], rules, () => new Set(users), { evidence: false });
        const call = {
          monitor,
          async join(joined: string[]) {
            expect(joined).to.deep.equal(users);
            monitor.observe(ticks(Date.now(), undefined, users));
            clock.tick(1);
          },
          rosterIsEveryone: () => () => [], hearsEveryone: () => () => [], async eventually() {},
        } as unknown as Call;
        let restarted = false;
        await e7Definition.run({
          call: () => call, step: async (_name, fn) => fn(), metric() {},
          world: { async restartExecutor() {
            const window = monitor.faults.find((w) => w.kind === "executor-restart")!;
            // Registration binds all IDs before the executor is stopped.
            expect(window.expectedDepartures).to.deep.equal(users.map((user) => ({
              user, participantId: `${user}-1`, afterMs: 0, untilMs: 90_000,
            })));
            restarted = true;
            clock.tick(10);
          } } as unknown as World,
        });
        expect(restarted).to.equal(true);
        const window = monitor.faults.find((w) => w.kind === "executor-restart")!;
        expect(window.recoverMs).to.equal(90_000);
        expect(window.end).to.equal(11);
        clock.tick(window.start + offset - Date.now());
        const batch = ticks(Date.now(), undefined, users);
        if (replacement) for (const tick of batch) {
          tick.participantId = `${tick.user}-2`;
          tick.identities = [{ at: 0, participantId: `${tick.user}-1` }, { at: 100, participantId: tick.participantId }];
          tick.roster = tick.roster.map((id) => id.replace(/-1$/, "-2"));
          for (const pair of tick.pairs) pair.sender = pair.sender.replace(/-1$/, "-2");
        }
        for (const tick of batch) tick.left = batch.filter((peer) => peer.user !== tick.user)
          .map((peer) => ({ at: Date.now(), participantId: peer.participantId! }));
        monitor.observe(batch);
        expect(monitor.result().violations.filter((v) => v.rule === "departure")).to.have.length(expected);
        expect(window.expectedDepartures!.map((p) => p.participantId)).to.deep.equal(users.map((user) => `${user}-1`));
      } finally { clock.restore(); }
    }
  });
  it("keeps short media dropouts strict without an explicit departure policy", () => {
    const { monitor, feed, violations } = setup(); feed(0);
    monitor.addFault({ id: "short-dropout", kind: "media-loss", users: ["b"], start: 1, end: 4_001 });
    feed(4_000, (t) => { t[0].left = [{ at: 4_000, participantId: "b-1" }]; });
    expect(violations("departure")).to.have.length(1);
  });
  it("flags completed RPC p95 below the maximum bound", () => {
    const { feed, violations } = setup(); feed(0);
    feed(150, (t) => { t[0].rpcLatencyMs = [{ id: "r", method: "sfu.callResume", start: 1, at: 76, ms: 75 }]; });
    expect(violations("rpc")).to.have.length(1);
  });
  for (const pending of [false, true]) it(`protects the RPC maximum independently of p95 (${pending ? "pending" : "completed"})`, () => {
    const { feed, monitor, violations } = setup(); feed(0);
    feed(150, (t) => {
      t[0].rpcLatencyMs = Array.from({ length: 20 }, (_, i) => ({ id: `fast-${i}`, method: "sfu.callResume", start: 10, at: 20, ms: 10 }));
      if (pending) t[0].rpcInFlight = [{ id: "hung", method: "sfu.callResume", start: 1 }];
      else t[0].rpcLatencyMs.push({ id: "slow", method: "sfu.callResume", start: 1, at: 102, ms: 101 });
    });
    expect(monitor.result().metrics.rpc.p95).to.equal(10);
    expect(monitor.result().metrics.rpc.max).to.equal(pending ? 149 : 101);
    expect(violations("rpc")).to.have.length(1);
  });
  it("counts ages of RPCs still in flight", () => {
    const { feed, violations } = setup(); feed(0); feed(150, (t) => { t[0].rpcInFlight = [{ id: "hung", method: "sfu.callResume", start: 1 }]; });
    expect(violations("rpc")).to.have.length(1);
  });
  it("exempts RPCs overlapping faults but catches ones hung beyond recovery", () => {
    const { feed, monitor, violations } = setup(); feed(0);
    monitor.addFault({ id: "f", kind: "cut", users: ["a"], start: 10, end: 100 });
    const pending = (t: Tick[]) => { t[0].rpcInFlight = [{ id: "r", method: "sfu.callResume", start: 20 }]; };
    feed(150, pending); expect(violations("rpc")).to.deep.equal([]);
    feed(401, pending); expect(violations("rpc")).to.have.length(1);
  });
  it("flags a dead receiver only when other receivers get every intended sender", () => {
    const { feed, violations } = setup(); feed(0); feed(50);
    feed(251, (t) => { for (const p of t[0].pairs) p.audioPkts = p.videoPkts = p.videoFrames = 51; });
    expect(violations("asymmetric")).to.have.length(1);
    const allDead = setup(); allDead.feed(0); allDead.feed(50); allDead.feed(251, () => {}, 51);
    expect(allDead.violations("asymmetric")).to.deep.equal([]);
  });
  it("honours injector-owned windows on apply and clear", async () => {
    const clock = sinon.useFakeTimers();
    try {
      const { feed, monitor } = setup(); feed(0);
      let applied = false;
      const fault = injectFault(monitor, { kind: "loss", apply: async () => { applied = true; }, clear: async () => { applied = false; } }, ["a"]);
      await fault.apply(); expect(applied).to.equal(true);
      feed(500, (t) => { t[0].pairs = []; });
      await clock.tickAsync(500); await fault.clear(); expect(applied).to.equal(false);
      feed(501); feed(550);
      expect(monitor.result().violations).to.deep.equal([]);
      expect(fault.window!.end).to.equal(500);
    } finally { clock.restore(); }
  });
  it("writes bounded evidence and replay metadata", async () => {
    const dir = mkdtempSync(join(tmpdir(), "sfu-monitor-"));
    try {
      const monitor = new Monitor([], rules, () => new Set(names), { directory: dir, run: "unit", seed: 7, replay: "pnpm run test-sfu-monitor-unit" });
      monitor.observe(ticks(0), 0); monitor.observe(ticks(30_000), 30_000);
      const bad = ticks(30_200); bad[0].roster = []; monitor.observe(bad, 30_200);
      monitor.observe(bad.map((t) => ({ ...t, at: 30_301 })), 30_301);
      await monitor.stop();
      const folder = readdirSync(join(dir, "unit"))[0];
      const evidence = JSON.parse(readFileSync(join(dir, "unit", folder, "evidence.json"), "utf8"));
      expect(evidence.seed).to.equal(7); expect(evidence.replay).to.contain("test-sfu-monitor-unit");
      expect(evidence.ticks.every((t: Tick) => t.at >= 10_000)).to.equal(true);
    } finally { rmSync(dir, { recursive: true, force: true }); }
  });
  for (const destination of ["ci", "explicit", "local"] as const) it(`writes evidence to the ${destination} directory`, () => {
    const dir = mkdtempSync(join(tmpdir(), "sfu-monitor-path-"));
    const cwd = process.cwd(), artifacts = process.env.TEST_ARTIFACTS;
    try {
      process.chdir(dir);
      if (destination === "local") delete process.env.TEST_ARTIFACTS;
      else process.env.TEST_ARTIFACTS = join(dir, "artifacts");
      const directory = destination === "explicit" ? join(dir, "custom") : undefined;
      const monitor = new Monitor([], rules, () => new Set(names), { directory, run: "unit" });
      monitor.observe(ticks(0));
      const bad = ticks(50);
      bad[0].left = [{ at: 25, participantId: "b-1" }];
      monitor.observe(bad);
      const root = destination === "ci" ? "artifacts" : destination === "explicit" ? "custom" : "evidence";
      expect(readdirSync(dir)).to.deep.equal([root]);
      const evidenceDir = destination === "ci" ? join(dir, root, "sfu-evidence") : join(dir, root);
      const evidence = JSON.parse(readFileSync(join(evidenceDir, "unit", "001-departure", "evidence.json"), "utf8"));
      expect(evidence.violation).to.include({ rule: "departure", user: "a", at: 25 });
    } finally {
      process.chdir(cwd);
      if (artifacts === undefined) delete process.env.TEST_ARTIFACTS;
      else process.env.TEST_ARTIFACTS = artifacts;
      rmSync(dir, { recursive: true, force: true });
    }
  });
});

describe("SFU Monitor sampling and fault continuity", () => {
  it("faultSteps passes its cleared handle to recovered even when during registers another fault", async () => {
    const { monitor } = setup();
    const registered = sinon.spy(monitor, "addFault");
    const recovered = sinon.stub(monitor, "untilRecovered").resolves();
    const cleared = sinon.spy(async () => {});
    const ctx = { step: async (_name: string, fn: () => Promise<void>) => fn() } as E2eContext;
    const call = { monitor } as Call;
    const nested = injectFault(monitor, { kind: "nested", async apply() {}, async clear() {} }, ["b"]);
    let checked = false;
    await faultSteps(ctx, call, [{
      at: "outer fault", users: ["a"], hold: 0, recoverMs: rules.recoverMs,
      fault: { kind: "outer", async apply() {}, clear: cleared },
      async during() { await nested.apply(); await nested.clear(); },
      async recovered(fault) {
        expect(fault.kind).to.equal("outer");
        expect(fault.window).to.equal(registered.firstCall.args[0]);
        expect(fault.window).not.to.equal(nested.window);
        expect(fault.window!.end).not.to.equal(null);
        expect(cleared.calledOnce).to.equal(true);
        await fault.clear();
        expect(cleared.calledOnce).to.equal(true);
        checked = true;
      },
    }]);
    expect(checked).to.equal(true);
    expect(recovered.calledOnceWithExactly(registered.firstCall.args[0])).to.equal(true);
  });
  for (const mode of ["confirmed", "late", "error", "error and cleanup error"] as const) {
    it(`clears an anchored 4 s cut once: ${mode}`, async () => {
      const clock = sinon.useFakeTimers();
      try {
        const { monitor } = setup();
        sinon.stub(monitor, "untilRecovered").resolves();
        const ctx = { step: async (_name: string, fn: () => Promise<void>) => fn() } as E2eContext;
        let pending = 0;
        const call = Object.assign(Object.create(Call.prototype) as Call, { monitor,
          who: () => ({ pid: 123, snapshot: async () => {
            await new Promise((ok) => setTimeout(ok, 800)); // preparation, not impairment
            return { monitor: { rebuilds: 0 } };
          } }),
          noVideoFrom: () => () => [],
          snapshots: (signal: AbortSignal) => new Promise<Map<string, Snapshot>>((resolve, reject) => {
            pending++;
            const timer = setTimeout(() => {
              signal.removeEventListener("abort", cancel);
              pending--;
              if (mode.startsWith("error")) reject(new Error("sample failed"));
              else resolve(new Map());
            }, mode === "late" ? 9_000 : 3_000);
            const cancel = () => { clearTimeout(timer); pending--; reject(new Error("cancelled")); };
            signal.addEventListener("abort", cancel, { once: true });
          }),
        });
        const clears: number[] = [];
        const net = {
          impair: () => { expect(performance.now()).to.equal(800); },
          clear: () => {
            clears.push(performance.now());
            if (mode === "error and cleanup error") throw new Error("clear failed");
          },
        } as unknown as NetLease;
        const [short] = e15Row.steps(ctx, call, net, () => [{ protocol: "udp", port: 5000 }]);
        const result = faultSteps(ctx, call, [{ ...short, recovered: undefined }])
          .then(() => "", (e: Error) => e.message);
        await clock.tickAsync(4_800);
        const message = await result;
        expect(clears).to.deep.equal([mode.startsWith("error") ? 3_800 : 4_800]);
        expect(pending).to.equal(0);
        if (mode === "confirmed") expect(message).to.equal("");
        else if (mode === "late") expect(message).to.include("not true within 4000 ms");
        else expect(message).to.include("sample failed");
        if (mode === "error and cleanup error") expect(message).to.include("clear failed");
      } finally { clock.restore(); }
    });
  }
  it("E16 transition metrics include switch application and stagger time", async () => {
    const clock = sinon.useFakeTimers();
    try {
      const metrics: Record<string, unknown> = {};
      const ctx = { metric: (name: string, value: unknown) => { metrics[name] = value; } } as E2eContext;
      const switches: [string, number][] = [];
      let started = 0;
      let finishSwitch!: () => void;
      const call = {
        switchTo: async (name: string) => {
          switches.push([name, Date.now() - started]);
          if (name === "u3") await new Promise<void>((resolve) => { finishSwitch = resolve; });
        }, topologyIs: () => () => [], rosterIsEveryone: () => () => [],
        hearsEveryone: () => () => [], seesEveryone: () => () => [],
        eventually: () => new Promise<number>((resolve) => setTimeout(() => resolve(100), 100)),
      } as unknown as Call;
      const { monitor } = setup();
      for (const step of await e16Row.steps(ctx, call)) {
        const fault = injectFault(monitor, step.fault, step.users, step);
        switches.length = 0; started = Date.now();
        let applied = false;
        const apply = fault.apply().then(() => { applied = true; });
        await clock.tickAsync(2_000);
        expect(switches).to.deep.equal([["u1", 0], ["u2", 1_200], ["u3", 2_000]]);
        expect(applied).to.equal(false);
        finishSwitch(); await apply;
        await fault.clear();
        const recovered = step.recovered!(fault); await clock.tickAsync(100); await recovered;
      }
      expect(metrics).to.deep.equal({ to_mesh_ms: 2_100, to_sfu_ms: 2_100 });
    } finally { clock.restore(); }
  });
  it("checks tone and video throughout a socket recovery even when timed holds are skipped", async () => {
    const clock = sinon.useFakeTimers();
    try {
      for (const bad of ["tone", "video"]) {
        const call = new Call({ users: { a: { did: "a" }, b: { did: "b" } } } as unknown as World, "space", "unit", undefined, undefined, [], () => false);
        call.present.add("a"); call.present.add("b");
        let corrupted = false;
        call.snapshots = async () => new Map(["a", "b"].map((user) => {
          const other = user === "a" ? "b" : "a";
          const media = { agentDid: other, audioRecent: 100, videoRecent: corrupted && bad === "video" ? 0 : 100,
            audioFrames: Date.now() + 1, videoFrames: Date.now() + 1,
            tone: corrupted && bad === "tone" ? null : toneFor(other === "a" ? 0 : 1) };
          return [user, { sessions: [media], remotes: { [other]: media },
            state: "active", peerStates: {}, recoveries: 0, errors: [], selectedRemotes: [],
          } as unknown as Snapshot];
        }));
        let reconnected!: () => void;
        const recovery = new Promise<void>((resolve) => { reconnected = resolve; });
        const result = call.holds(all(call.hearsEveryone(), call.seesEveryone()), recovery, "inside socket fault").then(() => "passed", (e: Error) => e.message);
        await clock.tickAsync(0); corrupted = true;
        await clock.tickAsync(100); reconnected();
        expect(await result).to.contain(bad === "tone" ? "silence" : "sees nothing");
      }
    } finally { clock.restore(); }
  });
  it("keeps independent pairs accountable during another user's fault", () => {
    const { feed, monitor, violations } = setup(); feed(0); feed(50);
    monitor.addFault({ id: "f", kind: "cut", users: ["a"], start: 60, end: null });
    feed(251, (t) => { const pair = t[1].pairs.find((p) => p.sender === "c-1")!; pair.videoFrames = 51; });
    expect(violations("media")).to.have.length(1);
    expect(violations("media")[0].user).to.equal("b");
  });
  it("a joiner is judged per pair once that pair carried media", () => {
    const { feed, monitor, violations } = setup(); feed(0); feed(50);
    monitor.addFault({ id: "f", kind: "lost-answer", users: ["a"], start: 60, end: null, uninterrupted: true });
    // a-c already worked; a-b is still connecting. a-c must not lose its obligation.
    feed(75, (t) => { t[0].pairs = t[0].pairs.filter((p) => p.sender === "c-1"); });
    feed(251, (t) => { t[0].pairs = t[0].pairs.filter((p) => p.sender === "c-1"); t[0].pairs[0].videoFrames = 76; });
    expect(violations("media").some((v) => v.detail.includes("from c"))).to.equal(true);
  });
  it("replaying cumulative departure and rebuild events does not duplicate violations", () => {
    const { feed, monitor } = setup(); feed(0);
    const events = (t: Tick[]) => {
      t[0].left = [{ at: 25, participantId: "b-1" }];
      t[0].rebuildEvents = [{ at: 25, incarnation: "1", reason: "unexpected" }];
    };
    feed(50, events); feed(75, events);
    expect(monitor.result().violations.map((v) => v.rule)).to.deep.equal(["rebuild", "departure"]);
  });
  it("a brief uninterrupted window must have a growth observation, including its recovery", async () => {
    const { monitor, feed } = setup(); feed(0);
    monitor.addFault({ id: "f", kind: "cut", users: ["a"], start: 1, end: 2, uninterrupted: true });
    const result = await monitor.stop();
    expect(result.violations.some((v) => v.detail.includes("no evidence it flowed"))).to.equal(true);
  });
  it("a failed or hung probe is missing evidence, never a pass", async () => {
    const clock = sinon.useFakeTimers();
    try {
      for (const tick of [() => Promise.reject(new Error("snapshot failed")), () => new Promise<Tick>(() => {})]) {
        const monitor = new Monitor([{ name: "a", tick }], rules, () => new Set(["a"]), { evidence: false });
        monitor.start(50);
        await clock.tickAsync(101);
        const ending = monitor.abort(); await clock.tickAsync(101); await ending;
        expect(monitor.result().violations.some((v) => v.rule === "probe")).to.equal(true);
      }
    } finally { clock.restore(); }
  });
  it("untilJudged waits for evidence and has a bound when it is absent", async () => {
    const clock = sinon.useFakeTimers();
    try {
      const { monitor, feed } = setup(); feed(0);
      const window = { id: "f", kind: "cut", users: ["a"], start: 0, end: null, uninterrupted: true };
      monitor.addFault(window);
      let done = false;
      const waiting = monitor.untilJudged(window, 500).then(() => { done = true; });
      await clock.tickAsync(100); expect(done).to.equal(false);
      feed(100); await clock.tickAsync(100); await waiting; expect(done).to.equal(true);
      const unobserved = { ...window, id: "missing", start: 200 }; monitor.addFault(unobserved);
      const missing = monitor.untilJudged(unobserved, 100).then(() => "passed", (e: Error) => e.message);
      await clock.tickAsync(100); expect(await missing).to.contain("no sample inside cut");
    } finally { clock.restore(); }
  });
});

describe("SFU Monitor decoded-frame adapter", () => {
  it("unknown and non-finite counters never establish media growth", () => {
    for (const field of ["audioPkts", "videoPkts", "videoFrames"] as const) for (const value of [undefined, NaN, Infinity]) {
      const before = ticks(0)[0].pairs[0];
      const after = ticks(50)[0].pairs[0];
      expect(mediaGrowth(before, { ...after, [field]: value }).length).to.be.greaterThan(0);
      expect(mediaGrowth({ ...before, [field]: value }, after).length).to.be.greaterThan(0);
    }
  });
  it("keeps wrtc frame freshness through absent samples without granting new growth", () => {
    const monitor = new Monitor([], { ...rules, recoverMs: 10_000, deadPairMs: 3_000 }, () => new Set(names), { evidence: false });
    const feed = (at: number, absent: boolean) => {
      const batch = ticks(at);
      for (const tick of batch) for (const pair of tick.pairs) {
        pair.audioFrames = pair.audioPkts;
        pair.audioPkts = pair.videoPkts = 0;
      }
      if (absent) batch[0].pairs = [];
      monitor.observe(batch, at);
    };
    feed(0, true); // No schema known yet: seed only the initial-media deadline.
    feed(2_500, false); // The first wrtc sink frames establish real progress.
    feed(3_000, true);
    feed(5_499, true);
    expect(monitor.result().violations.filter((v) => v.rule === "media")).to.deep.equal([]);
    feed(5_500, true); // Absence did not refresh the clock: exactly 3 s since frames.
    const media = monitor.result().violations.filter((v) => v.rule === "media");
    expect(media).to.have.length(2);
    expect(media.every((v) => v.at === 5_500 && v.user === "a")).to.equal(true);
    expect(media.every((v) => v.detail.includes("3000ms"))).to.equal(true);
  });

  it("uses wrtc sink frames without pretending that they are packet counts", () => {
    const { feed, monitor } = setup();
    const decoded = (t: Tick[]) => { for (const tick of t) for (const p of tick.pairs) { p.audioFrames = p.audioPkts; p.audioPkts = p.videoPkts = 0; } };
    feed(0, decoded); feed(50, decoded); feed(250, decoded);
    expect(monitor.result().violations).to.deep.equal([]);
    feed(500, (t) => { decoded(t); t[0].pairs[0].audioFrames = 251; });
    expect(monitor.result().violations.some((v) => v.rule === "media")).to.equal(true);
  });
});

describe("SFU Monitor replacement and recovery boundaries", () => {
  it("a joiner inside an uninterrupted window owes media only after its pair flows, then stalls", () => {
    for (const counter of ["audioPkts", "videoFrames"] as const) {
      const { feed, monitor, truth } = setup();
      truth.delete("c");
      const beforeJoin = (t: Tick[]) => {
        t.pop();
        for (const tick of t) {
          tick.roster = tick.roster.filter((id) => id !== "c-1");
          tick.pairs = tick.pairs.filter((p) => p.sender !== "c-1");
        }
      };
      feed(0, beforeJoin); feed(50, beforeJoin);
      monitor.addFault({ id: "f", kind: "lost-answer", users: ["c"], start: 60, end: null, uninterrupted: true });
      truth.add("c");
      const noPair = (t: Tick[]) => {
        t[0].pairs = t[0].pairs.filter((p) => p.sender !== "c-1");
        t[2].pairs = t[2].pairs.filter((p) => p.sender !== "a-1");
      };
      feed(75, noPair);
      // Past even the initial-media grace: only unreadiness inside the window excuses this.
      feed(276, noPair);
      expect(monitor.result().violations).to.deep.equal([]);
      feed(300); feed(350);
      expect(monitor.result().violations).to.deep.equal([]);
      // Past deadPairMs but before recoverMs: both directions must now be accountable.
      feed(451, (t) => {
        t[0].pairs.find((p) => p.sender === "c-1")![counter] = 351;
        t[2].pairs.find((p) => p.sender === "a-1")![counter] = 351;
      });
      expect(monitor.result().violations.map(({ rule, at, user, detail }) => ({ rule, at, user, detail }))).to.deep.equal([
        { rule: "media", at: 451, user: "a", detail: "a receives no growth from c for 101ms" },
        { rule: "media", at: 451, user: "c", detail: "c receives no growth from a for 101ms" },
      ]);
    }
  });
  it("recovery growth spans whole collections, not overlapping snapshots", () => {
    const { monitor, feed, violations } = setup(); feed(0);
    monitor.addFault({ id: "f", kind: "loss", users: ["a"], start: 1, end: 100 });
    monitor.observe(ticks(210), 110);
    monitor.observe(ticks(300), 250); // Only 40 ms separates the collections; growth span is 100 ms.
    expect(violations("recovery")).to.have.length(1);
  });
  it("a later recovery cannot erase an earlier missed deadline", () => {
    const { monitor, feed, violations } = setup(); feed(0);
    monitor.addFault({ id: "f", kind: "loss", users: ["a"], start: 1, end: 100 });
    feed(101); feed(301); feed(450);
    expect(violations("recovery")).to.have.length(1);
  });
});

describe("SFU probe telemetry", () => {
  for (const reported of [false, true]) it(`scopes mesh rebuild permission to both endpoints (${reported ? "SDK event and physical" : "physical only"})`, () => {
    const clock = sinon.useFakeTimers();
    try {
      const { monitor, feed, violations, truth } = setup();
      const telemetry = createTelemetry({});
      const listeners = new Map<string, Function[]>();
      const session = { participants: [] as any[], on(event: string, fn: Function) {
        listeners.set(event, [...(listeners.get(event) ?? []), fn]);
      } };
      const emit = (event: string, ...args: any[]) => listeners.get(event)?.forEach((fn) => fn(...args));
      telemetry.beginJoin("a-1", true, true); telemetry.attach(session);
      const connect = (peer: string, observer = telemetry) => {
        const track = { id: `${peer}-${Date.now()}` };
        const pc = { iceConnectionState: "connected", connectionState: "connected",
          getReceivers: () => [{ track }], addEventListener() {}, close() {},
          createOffer() {}, createAnswer() {}, setLocalDescription() {}, setRemoteDescription() {},
        } as unknown as RTCPeerConnection;
        session.participants = session.participants.filter((p) => p.participantId !== peer);
        session.participants.push({ participantId: peer, stream: { getTracks: () => [track] } });
        observer.connection(pc);
        emit("participant-updated", session.participants.find((p) => p.participantId === peer));
        return pc;
      };
      const sample = (observer = telemetry) => feed(Date.now(), (t) => Object.assign(t[0], observer.read()));
      const first = connect("b-1"); sample();
      clock.tick(10); connect("c-1"); sample();
      expect(violations("rebuild")).to.deep.equal([]);
      clock.tick(10); first.close(); connect("b-1"); sample();
      expect(telemetry.read().rebuildEvents).to.deep.equal([]);
      expect(violations("rebuild")).to.have.length(1);
      clock.tick(10);
      monitor.addFault({ id: "f", kind: "peer-loss", users: ["b"], start: 30, end: 40 });
      connect("b-1");
      if (reported) emit("peer-recovery", "b-1", { rung: "rebuild" });
      sample();
      expect(violations("rebuild")).to.have.length(1);
      if (reported) expect(telemetry.read().rebuildEvents[0]).to.include({ peer: "b-1" });
      // A fault of b permits a->b, never the unrelated a->c replacement.
      clock.tick(1); connect("c-1");
      if (reported) emit("peer-recovery", "c-1", { rung: "rebuild" });
      sample();
      expect(violations("rebuild")).to.have.length(2);
      expect(violations("rebuild")[1].detail).to.contain("c-1");
      sample(); // Cumulative SDK/physical evidence must not be counted again.
      expect(violations("rebuild")).to.have.length(2);
      clock.tick(250); truth.delete("b"); monitor.truthChanged();
      clock.tick(1); truth.add("b"); monitor.truthChanged(); connect("b-1"); sample();
      expect(violations("rebuild")).to.have.length(2);
      clock.tick(1); truth.delete("a"); monitor.truthChanged();
      clock.tick(1); truth.add("a"); monitor.truthChanged();
      telemetry.beginJoin("a-2", true, true); connect("b-1"); sample();
      expect(violations("rebuild")).to.have.length(2);
      clock.tick(1); truth.delete("a"); monitor.truthChanged();
      clock.tick(1); truth.add("a"); monitor.truthChanged();
      const restarted = createTelemetry({}); restarted.beginJoin("a-2", true, true); restarted.attach(session);
      const afterRestart = connect("b-1", restarted); sample(restarted);
      expect(violations("rebuild")).to.have.length(2);
      clock.tick(1); afterRestart.close(); connect("b-1", restarted); sample(restarted);
      expect(violations("rebuild")).to.have.length(3);
    } finally { clock.restore(); }
  });
  it("keeps pending RPCs visible and records their eventual duration without changing results", async () => {
    const clock = sinon.useFakeTimers();
    try {
      let answer!: (value: string) => void;
      const api = { sfuCallResume: () => new Promise<string>((resolve) => { answer = resolve; }) };
      const telemetry = createTelemetry(api);
      const result = api.sfuCallResume();
      await clock.tickAsync(150);
      expect(telemetry.read().rpcInFlight).to.have.length(1);
      expect(telemetry.read().rpcInFlight[0]).to.include({ method: "sfu.callResume", start: 0 });
      answer("resumed"); expect(await result).to.equal("resumed");
      expect(telemetry.read().rpcInFlight).to.deep.equal([]);
      expect(telemetry.read().rpcLatencyMs[0].ms).to.equal(150);
    } finally { clock.restore(); }
  });
  it("records autonomous join incarnations, but not explicit user rejoins", async () => {
    let id = 0;
    const api = { sfuCallJoin: async () => ({ participantId: `p${++id}` }) };
    const telemetry = createTelemetry(api);
    telemetry.beginJoin("mesh-device", true, false);
    await api.sfuCallJoin(); await api.sfuCallJoin();
    expect(telemetry.read().rebuildEvents).to.have.length(1);
    expect(telemetry.read().rebuildEvents[0].reason).to.contain("another join");
    expect(telemetry.read().participantId).to.equal("p2");
    telemetry.beginJoin("mesh-device", true, false); await api.sfuCallJoin();
    expect(telemetry.read().rebuilds).to.equal(1);
  });
});

describe("SFU Monitor roster sources", () => {
  it("checks the participant list even when the event roster is correct", () => {
    const { feed, violations } = setup();
    const missing = (t: Tick[]) => { t[0].participantIds = []; };
    feed(0, missing); feed(101, missing);
    expect(violations("roster")).to.have.length(1);
  });
  it("keeps pending RPC ages in aggregate metrics when the last sampled user is healthy", () => {
    const { feed, monitor } = setup(); feed(0);
    feed(150, (t) => { t[0].rpcInFlight = [{ id: "pending", method: "sfu.callResume", start: 1 }]; });
    expect(monitor.result().metrics.rpc.p95).to.equal(149);
  });
});

describe("SFU Monitor departed pairs", () => {
  it("does not demand recovery of a pair the scenario explicitly removed", () => {
    const { feed, monitor, truth, violations } = setup(); feed(0); feed(50);
    monitor.addFault({ id: "f", kind: "cut", users: ["a"], start: 60, end: 100 });
    truth.delete("c"); feed(101); feed(250); feed(301);
    expect(violations("recovery")).to.deep.equal([]);
  });
});

describe("SFU Monitor healthy signalling and mixed intent", () => {
  it("accepts fast completed and still-pending signalling calls", () => {
    const { feed, monitor } = setup(); feed(0);
    feed(50, (t) => {
      t[0].rpcLatencyMs = [{ id: "done", method: "sfu.callResume", start: 10, at: 35, ms: 25 }];
      t[1].rpcInFlight = [{ id: "pending", method: "neighbourhood.sendBroadcast", start: 25 }];
    });
    expect(monitor.result().violations).to.deep.equal([]);
    expect(monitor.result().metrics.rpc.p95).to.equal(25);
  });
  it("still requires audio while a sender's video is muted", () => {
    const { feed, monitor, violations } = setup();
    const videoMuted = (t: Tick[]) => {
      t[1].intent.video = "muted";
      for (const tick of t) for (const pair of tick.pairs) if (pair.sender === "b-1") pair.videoPkts = pair.videoFrames = 0;
    };
    feed(0, videoMuted); feed(50, videoMuted); feed(250, videoMuted);
    expect(monitor.result().violations).to.deep.equal([]);
    feed(500, (t) => { videoMuted(t); t[0].pairs.find((p) => p.sender === "b-1")!.audioPkts = 251; });
    expect(violations("media")).to.have.length(1);
  });
});

describe("SFU Monitor timestamped identity replacements", () => {
  for (const [leftAt, count] of [[75, 0], [25, 1], [50, 1], [51, 0]]) {
    it(`judges a departure at ${leftAt} against the identity held then, not when the batch returned`, () => {
      const { feed, violations } = setup(); feed(0);
      feed(100, (t) => {
        t[1].participantId = "b-2";
        t[1].identities = [{ at: 0, participantId: "b-1" }, { at: 50, participantId: "b-2" }];
        t[0].left = [{ at: leftAt, participantId: "b-1" }];
      });
      expect(violations("departure")).to.have.length(count);
    });
  }
  for (const [leftAt, count] of [[50, 0], [51, 1]]) {
    it(`does not use a future identity fallback for a departure at ${leftAt}`, () => {
      const { feed, violations } = setup();
      feed(0, (t) => { t[1].participantId = null; t[1].identities = []; });
      feed(100, (t) => {
        t[1].identities = [{ at: 50, participantId: "b-1" }];
        t[0].left = [{ at: leftAt, participantId: "b-1" }];
      });
      expect(violations("departure")).to.have.length(count);
    });
  }
});


describe("SFU Monitor review regressions", () => {
  it("keeps independent packet/frame freshness while either frozen counter fails", () => {
    for (const frozen of [null, "videoPkts", "videoFrames"] as const) {
      const { monitor, feed, violations } = setup();
      for (let at = 0; at <= 300; at += 25) feed(at, (batch) => {
        const pair = batch[0].pairs[0];
        pair.videoPkts = 1 + Math.floor(at / 50);
        pair.videoFrames = 1 + Math.floor((at + 25) / 50);
        if (frozen) pair[frozen] = 1;
      });
      expect(violations("media").length > 0).to.equal(frozen !== null);
      if (!frozen) expect(monitor.result().violations).to.deep.equal([]);
    }
  });
  it("unmute needs new counters but retains initial grace", () => {
    for (const resumes of [true, false]) {
      const { feed, violations } = setup();
      feed(0, () => {}, 100);
      feed(10, (batch) => { batch[1].intent.video = "muted"; }, 100);
      const frozen = (batch: Tick[]) => { batch[0].pairs[0].videoPkts = batch[0].pairs[0].videoFrames = 100; };
      feed(20, frozen); feed(121, frozen);
      expect(violations("media")).to.deep.equal([]);
      feed(150, resumes ? () => {} : frozen);
      feed(221, resumes ? () => {} : frozen);
      expect(violations("media").length > 0).to.equal(!resumes);
    }
  });
  it("does not recover using an earlier pair that stalled before the last pair grew", () => {
    const { monitor, feed } = setup();
    feed(0);
    monitor.addFault({ id: "f", kind: "loss", users: ["a"], start: 1, end: 100, recoverMs: 500 });
    const late = (batch: Tick[]) => { batch[0].pairs[1].videoFrames = 1; };
    feed(101, late); feed(201, late);
    feed(302, (batch) => { batch[0].pairs[0].videoFrames = 202; });
    expect(monitor.result().metrics.recoveryMs.loss).to.equal(undefined);
    feed(350);
    expect(monitor.result().metrics.recoveryMs.loss).to.deep.equal([250]);
  });
  it("accepts an explicit same-ms leave and rejoin without excusing unrelated departures", () => {
    const { truth, monitor, feed, violations } = setup();
    feed(0);
    truth.delete("b"); monitor.truthChanged(10);
    truth.add("b"); monitor.truthChanged(10);
    feed(11, (batch) => {
      batch[0].left = [{ at: 10, participantId: "b-1" }, { at: 10, participantId: "c-1" }];
    });
    expect(violations("departure")).to.have.length(1);
    expect(violations("departure")[0].detail).to.contain("c-1");
  });
  it("waits for the sampler's missing identity before allowing a fault", async () => {
    const clock = sinon.useFakeTimers();
    try {
      const { monitor } = setup();
      monitor.observe(ticks(0).slice(0, 2));
      let done = false;
      const pending = monitor.untilIdentified().then(() => { done = true; });
      await clock.tickAsync(50); expect(done).to.equal(false);
      monitor.observe(ticks(50));
      await clock.tickAsync(50); await pending; expect(done).to.equal(true);
    } finally { clock.restore(); }
  });
  it("ignores superseded join identity without losing its result or latency", async () => {
    let complete!: (result: { participantId: string }) => void;
    const api = { sfuCallJoin: () => new Promise<{ participantId: string }>((resolve) => { complete = resolve; }) };
    const telemetry = createTelemetry(api);
    telemetry.beginJoin(null, true, true);
    const pending = api.sfuCallJoin();
    telemetry.beginJoin("mesh-current", true, true);
    const reply = { participantId: "stale-sfu" }; complete(reply);
    expect(await pending).to.equal(reply);
    expect(telemetry.read().participantId).to.equal("mesh-current");
    expect(telemetry.read().rpcLatencyMs).to.have.length(1);
  });
  it("retains PC failures beyond the evidence horizon for longer recovery rules", () => {
    const clock = sinon.useFakeTimers();
    try {
      const telemetry = createTelemetry({});
      const pc = { iceConnectionState: "failed", getReceivers: () => [], addEventListener() {}, close() {},
        createOffer() {}, createAnswer() {}, setLocalDescription() {}, setRemoteDescription() {},
      } as unknown as RTCPeerConnection;
      telemetry.connection(pc);
      clock.tick(40_000);
      expect(telemetry.read().failures).to.have.length(1);
    } finally { clock.restore(); }
  });
});


describe("SFU Monitor connection-scoped failures", () => {
  for (const reported of [false, true]) for (const wrongPeer of [false, true]) it(`matches the failed link (${reported ? "SDK" : "physical"}, ${wrongPeer ? "unrelated" : "same"})`, () => {
    const { feed, violations } = setup();
    const connection = (incarnation: string, peer: string, at: number, session = 1) => ({ incarnation, peers: [peer], session, at, ice: "connected" });
    const old = [connection("ab", "b-1", 0), connection("ac", "c-1", 0)];
    feed(0, (batch) => { batch[0].connections = old; });
    feed(50, (batch) => {
      const peer = wrongPeer ? "c-1" : "b-1";
      batch[0].connections = [...old, connection("new", peer, 50)];
      batch[0].failures = [{ connection: "ab", at: 49, kind: "sdp", reason: "bad SDP" }];
      if (reported) {
        batch[0].incarnation = "2"; batch[0].rebuilds = 1;
        batch[0].rebuildEvents = [{ at: 50, incarnation: "2", connection: "new", peer, reason: "rebuild" }];
      }
    });
    expect(violations("rebuild")).to.have.length(wrongPeer ? 1 : 0);
  });
});


describe("SFU Monitor failure lifetime", () => {
  it("rejects a previous session's same-peer failure and an expired current failure", () => {
    for (const session of [1, 2]) for (const at of [50, 250]) {
      const { feed, violations } = setup(); feed(0);
      feed(at, (batch) => {
        batch[0].connections = [
          { incarnation: "failed", at: 0, ice: "failed", session: 1, peers: ["b-1"] },
          { incarnation: "current", at, ice: "connected", session, peers: ["b-1"] },
        ];
        batch[0].failures = [{ at: 1, connection: "failed", kind: "ice", reason: "failed" }];
        batch[0].rebuildEvents = [{ at, incarnation: "2", connection: "current", peer: "b-1", reason: "rebuild" }];
        batch[0].incarnation = "2"; batch[0].rebuilds = 1;
      });
      expect(violations("rebuild")).to.have.length(session === 1 && at === 50 ? 0 : 1);
    }
  });
});

describe("browser report snapshot consistency", () => {
  it("keeps old stats on the old connection when a replacement binds during getStats", async () => {
    let release!: () => void;
    const pending = new Promise<void>((resolve) => { release = resolve; });
    const track = { id: "video" };
    let pcNumber = 0;
    class Native {
      number = ++pcNumber;
      connectionState = "connected"; iceConnectionState = "connected";
      getReceivers() { return [{ track, getStats: async () => {
        if (this.number === 1) await pending;
        return new Map([["rtp", { type: "inbound-rtp", kind: "video", packetsReceived: this.number === 1 ? 100 : 0, framesDecoded: this.number === 1 ? 100 : 0 }]]);
      } }]; }
      getSenders() { return []; }
      getTransceivers() { return []; }
      async getStats() { return new Map(); }
      addEventListener() {} close() { this.connectionState = "closed"; }
      createOffer() {} createAnswer() {} setLocalDescription() {} setRemoteDescription() {}
    }
    let old!: Native;
    const session = {
      participants: [{ participantId: "remote", agentDid: "remote-did", stream: { getTracks: () => [track], getAudioTracks: () => [] } }],
      on() {}, getState: () => "active", join: async () => { old = new w.RTCPeerConnection(); },
    };
    const proxy = { sfuConfig: async () => ({ mode: "mesh" }), createSession: async () => session };
    const w: any = { RTCPeerConnection: Native, __sfuTelemetryFactory: createTelemetry, ad4m: { Ad4mClient: class {
      neighbourhood = {};
      perspective = { all: async () => [{ sharedUrl: "space", getNeighbourhoodProxy: () => proxy }] };
    } } };
    runInNewContext(`(${installCallHarness.toString()})()`, { window: w, document: { createElement: () => ({}) },
      setInterval() {}, performance, navigator: { mediaDevices: { getUserMedia: async () => ({}) } }, localStorage: { getItem: () => "device" } });
    await w.__call.join({ name: "a", did: "a", neighbourhoodUrl: "space" });
    const report = w.__call.report();
    old.close(); new w.RTCPeerConnection(); release();
    const before = await report;
    expect(before.joinError).to.equal(null);
    expect(before.monitor.pairs[0].videoFrames).to.equal(100);
    expect(before.monitor.connections).to.have.length(1);
    const after = await w.__call.report();
    expect(after.monitor.connections).to.have.length(2);
    expect(after.monitor.pairs[0].videoFrames).to.equal(0);
  });
});


describe("SFU network lease extension", () => {
  it("adds only filters, keeping the previous impairment closed, and rejects extension after clear", async () => {
    const guard = Object.assign(new EventEmitter(), { stdin: new PassThrough(), stdout: new PassThrough() });
    const spawn = sinon.stub(childProcess, "spawn").returns(guard as any);
    const exec = sinon.stub(childProcess, "execSync").returns(Buffer.from("qdisc prio ad4: root"));
    syncBuiltinESMExports();
    guard.stdin.on("data", (data) => { if (data.toString().includes("release")) guard.emit("close"); });
    let lease: Awaited<ReturnType<typeof leaseNet>> | undefined;
    try {
      const acquiring = leaseNet(); guard.stdout.write("locked\n"); lease = await acquiring;
      expect(() => lease!.extend([{ protocol: "udp", port: 5001 }])).to.throw("active netem");
      lease.impair([{ protocol: "tcp", port: 5000 }], { lossPct: 100 });
      exec.resetHistory();
      lease.extend([{ protocol: "udp", port: 5001 }]);
      expect(exec.callCount).to.equal(2);
      for (const call of exec.getCalls()) {
        expect(call.args[0]).to.contain("filter add");
        expect(call.args[0]).to.contain("5001");
        expect(call.args[0]).not.to.contain("qdisc");
      }
      lease.clear();
      expect(() => lease!.extend([{ protocol: "udp", port: 5002 }])).to.throw("active netem");
    } finally { await lease?.release(); spawn.restore(); exec.restore(); syncBuiltinESMExports(); }
  });
});
