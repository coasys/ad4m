/**
 * T22: Two executors share one SFU service.
 *
 * Executor 1 runs the SFU service and listens for other executors
 * (`--sfu-service-public-url`, `--sfu-service-listen`). Executor 2 runs no
 * SFU service: it sends its users' calls to executor 1 (`--sfu-service-url`).
 * One user on each executor joins the same room, each through its own
 * executor. Executor 2 then restarts, and its user resumes the session
 * through the new executor process.
 *
 * Executor 1 follows `SFU_PROCESS` as the other scenarios do. Executor 2 never
 * runs the SFU in a process: it has no SFU service to run.
 *
 * Asserts:
 *   - Each user's roster event lists both sessions.
 *   - Each peer hears the other peer's tone.
 *   - After executor 2 restarts, `sfu.callResume` for its user answers
 *     `listed: true` with a roster that lists both sessions.
 *   - Media keeps arriving on both peers after the resume.
 */

import { ChildProcess } from "node:child_process";
import { join } from "node:path";
import { InstrumentedClient } from "../client.js";
import { EventsClient, EventFrame } from "../events.js";
import { ExecutorConfig, runExecutor, startExecutor, stopExecutor, waitForHealth } from "../executor.js";
import { WebRtcPeer } from "../peer.js";
import { joinWithRenegotiation, RenegotiationWire } from "../renegotiation.js";
import { Scenario, ScenarioContext, ScenarioResult } from "../scenario.js";
import { PeerSession, provisionPeers } from "../users.js";
import { deregisterPorts, getFreePorts, registerPorts } from "../../ports.js";
import { pollUntil } from "../../../utils/utils.js";

const NEIGHBOURHOOD = "windtunnel://t22";
const ROOM = "t22-shared-service";
const PASSPHRASE = "wind-tunnel-test";
const TONES = [440, 520];
const ROSTER_TIMEOUT_MS = 30_000;
const MEDIA_TIMEOUT_MS = 60_000;
const RESTART_TIMEOUT_MS = 120_000;
/** Bytes a peer must receive after a checkpoint to count as media that flows. */
const MEDIA_BYTES = 20_000;

interface Participant {
  agentDid: string;
  participantId: string;
}

/** One executor of the pair, with what the scenario needs to restart it. */
interface Node {
  config: ExecutorConfig;
  proc: ChildProcess;
  admin: InstrumentedClient;
}

/** One user in the call: their client, peer, wire and the rosters they saw. */
interface Caller {
  node: Node;
  user: PeerSession;
  peer: WebRtcPeer;
  events?: EventsClient;
  rosters: Participant[][];
  wire?: RenegotiationWire;
  participantId?: string;
  /** The `offerId`s answered: the resume reply and the offer event can carry the same offer. */
  answered: Set<string>;
}

export const t22SharedService: Scenario = {
  id: "t22",
  name: "Shared SFU service",
  description:
    "Executor 2 sends its calls to the SFU service of executor 1: one room, " +
    "a user on each, media both ways, executor 2 restarts and its user resumes",
  managesOwnEnvironment: true,

  async run(ctx: ScenarioContext): Promise<ScenarioResult> {
    const startTime = Date.now();
    const metrics: Record<string, unknown> = {};
    const samples: ScenarioResult["samples"] = [];
    const bin = ctx.executorPath!;

    const [port1, port2, servicePort] = await getFreePorts(3);
    registerPorts([port1, port2, servicePort]);
    const serviceUrl = `ws://127.0.0.1:${servicePort}`;
    const nodes: Node[] = [];
    const callers: Caller[] = [];

    try {
      nodes.push(await startNode(bin, {
        ...nodeConfig(ctx, "node1", port1),
        extraArgs: [
          "--sfu-service-public-url", serviceUrl,
          "--sfu-service-listen", `127.0.0.1:${servicePort}`,
        ],
      }));
      nodes.push(await startNode(bin, {
        ...nodeConfig(ctx, "node2", port2),
        extraArgs: ["--sfu-service-url", serviceUrl],
        env: { AD4M_SFU_PROCESS: "false" },
      }));

      for (let i = 0; i < nodes.length; i++) {
        const node = nodes[i];
        const [user] = await provisionPeers({
          admin: node.admin,
          port: node.config.port,
          count: 1,
          labelPrefix: `t22-node${i + 1}`,
        });
        // Each executor gates its own users' joins, so each knows its own member.
        await node.admin.call("sfu.ensureMembership", { neighbourhoodUrl: NEIGHBOURHOOD, did: user.did });
        const peer = new WebRtcPeer(user.label, { audioToneHz: TONES[i] });
        peer.enableAudioFingerprinting(TONES);
        await peer.attachSyntheticStream();
        const caller: Caller = { node, user, peer, rosters: [], answered: new Set() };
        await watchRosters(caller);
        callers.push(caller);
      }

      for (const caller of callers) {
        const joinStart = Date.now();
        const { session, wire } = await joinWithRenegotiation({
          peer: caller.peer,
          node: { client: caller.user.client, token: caller.user.token, port: caller.node.config.port },
          neighbourhoodUrl: NEIGHBOURHOOD,
          roomName: ROOM,
        });
        caller.wire = wire;
        caller.participantId = session.participantId;
        caller.peer.startStats();
        samples.push({ name: `t22_join_${caller.user.label}`, durationMs: Date.now() - joinStart, timestamp: Date.now() });
      }
      const everyone = callers.map((c) => c.participantId!);

      const rosterStart = Date.now();
      await pollUntil(() => callers.every((c) => lastRosterLists(c, everyone)), {
        timeoutMs: ROSTER_TIMEOUT_MS,
        intervalMs: 100,
        label: "each user's roster event lists both sessions",
      });
      metrics["rosterMs"] = Date.now() - rosterStart;

      const mediaStart = Date.now();
      await pollUntil(() => callers.every((c, i) => hears(c, TONES[1 - i])), {
        timeoutMs: MEDIA_TIMEOUT_MS,
        intervalMs: 100,
        label: "each peer hears the other peer's tone",
      });
      metrics["mediaMs"] = Date.now() - mediaStart;

      // Executor 2 restarts on the same data; executor 1 holds its session.
      const remote = callers[1];
      const restartStart = Date.now();
      await remote.wire!.detach();
      await remote.events?.disconnect();
      await remote.user.client.disconnect();
      await restartNode(bin, remote.node);
      await remote.user.client.connect();
      remote.rosters = [];
      await watchRosters(remote);
      remote.wire = await answerOffers(remote);

      const before = callers.map((c) => c.peer.getLastStats()?.bytesReceived ?? 0);
      const resumed = await remote.user.client.call<{
        listed: boolean;
        offer?: { offerId: string; sdpOffer: string };
        roster?: { revision: number; participants: Participant[] };
      }>("sfu.callResume", { neighbourhoodUrl: NEIGHBOURHOOD, roomName: ROOM, participantId: remote.participantId });
      metrics["restartAndResumeMs"] = Date.now() - restartStart;
      if (!resumed.listed) throw new Error("T22: the resume after the restart answered listed: false");
      const resumedIds = (resumed.roster?.participants ?? []).map((p) => p.participantId).sort();
      if (JSON.stringify(resumedIds) !== JSON.stringify([...everyone].sort())) {
        throw new Error(`T22: the resume's roster is [${resumedIds}], not [${everyone}]`);
      }
      if (resumed.offer) await applyOffer(remote, resumed.offer);

      await pollUntil(() => callers.every((c, i) => (c.peer.getLastStats()?.bytesReceived ?? 0) > before[i] + MEDIA_BYTES), {
        timeoutMs: MEDIA_TIMEOUT_MS,
        intervalMs: 100,
        label: "media arrives on both peers after the resume",
      });
      metrics["bytesReceivedPerPeer"] = callers.map((c) => c.peer.getLastStats()?.bytesReceived ?? 0);
      metrics["renegotiationFailures"] = callers.map((c) => c.wire?.failures() ?? 0);

      const endTime = Date.now();
      return {
        scenario: "t22-shared-service",
        branch: ctx.branch,
        passed: true,
        startTime,
        endTime,
        durationMs: endTime - startTime,
        metrics,
        samples,
        summary: `T22: rosters in ${metrics["rosterMs"]} ms, tones in ${metrics["mediaMs"]} ms, restart and resume in ${metrics["restartAndResumeMs"]} ms`,
      };
    } finally {
      for (const caller of callers) {
        try { await caller.wire?.detach(); } catch { /* best-effort */ }
        try { await caller.events?.disconnect(); } catch { /* best-effort */ }
        try { await caller.user.client.disconnect(); } catch { /* best-effort */ }
        try { await caller.peer.close(); } catch { /* best-effort */ }
      }
      for (const node of nodes) {
        try { await node.admin.disconnect(); } catch { /* best-effort */ }
        await stopNode(node.proc);
      }
      deregisterPorts([port1, port2, servicePort]);
    }
  },
};

function nodeConfig(ctx: ScenarioContext, name: string, port: number): ExecutorConfig {
  return {
    branch: ctx.branch,
    port,
    dataPath: join(ctx.tmpDirBase, name),
    adminToken: ctx.adminToken,
    adamRepoPath: ctx.adamRepoPath,
    buildDir: "",
    logPath: join(ctx.tmpDirBase, `${name}.log`),
  };
}

async function startNode(bin: string, config: ExecutorConfig): Promise<Node> {
  const proc = await startExecutor(bin, config);
  await waitForHealth(config.port, RESTART_TIMEOUT_MS, config.adminToken);
  const admin = new InstrumentedClient({ port: config.port, adminToken: config.adminToken });
  await admin.connect();
  await admin.call("agent.generate", { passphrase: PASSPHRASE });
  return { config, proc, admin };
}

/** Stops `node` gracefully and starts it again on its data, unlocked. */
async function restartNode(bin: string, node: Node): Promise<void> {
  await node.admin.disconnect();
  await stopNode(node.proc);
  node.proc = runExecutor(bin, node.config);
  await waitForHealth(node.config.port, RESTART_TIMEOUT_MS, node.config.adminToken);
  await node.admin.connect();
  await node.admin.call("agent.unlock", { passphrase: PASSPHRASE, holochain: false });
}

/** Sends SIGTERM (SIGKILL after 5 s) and resolves when the process exits. */
async function stopNode(proc: ChildProcess): Promise<void> {
  if (proc.exitCode !== null || proc.signalCode !== null) return;
  const exited = new Promise<void>((resolve) => proc.once("exit", () => resolve()));
  stopExecutor(proc);
  await exited;
}

/** Records every roster event of the room on the caller's own executor. */
async function watchRosters(caller: Caller): Promise<void> {
  const events = new EventsClient({ port: caller.node.config.port, token: caller.user.token });
  caller.events = events;
  await events.connect();
  events.on("sfu-room-roster", (frame: EventFrame) => {
    if (frame.neighbourhoodUrl !== NEIGHBOURHOOD || frame.roomName !== ROOM) return;
    caller.rosters.push(frame.participants as Participant[]);
  });
  await events.watchApplied();
}

function lastRosterLists(caller: Caller, ids: string[]): boolean {
  const last = caller.rosters.at(-1);
  if (!last) return false;
  const listed = new Set(last.map((p) => p.participantId));
  return last.length === ids.length && ids.every((id) => listed.has(id));
}

function hears(caller: Caller, hz: number): boolean {
  return caller.peer.getDetectedTones().some((t) => t.dominantHz === hz);
}

/**
 * Answers the server's offers for a session that is already up: the
 * renegotiation wire of `joinWithRenegotiation` without a join.
 */
async function answerOffers(caller: Caller): Promise<RenegotiationWire> {
  const events = new EventsClient({ port: caller.node.config.port, token: caller.user.token });
  await events.connect();
  let applied = 0;
  let failed = 0;
  let pending: Promise<void> = Promise.resolve();
  const off = events.on("sfu-call-renegotiation-offer", (frame: EventFrame) => {
    if (frame.neighbourhoodUrl !== NEIGHBOURHOOD || frame.roomName !== ROOM) return;
    pending = pending.then(() => applyOffer(caller, frame as unknown as { offerId: string; sdpOffer: string })
      .then(() => { applied += 1; })
      .catch((e) => {
        failed += 1;
        console.error(`[t22:${caller.user.label}] offer failed:`, e);
      }));
  });
  await events.watchApplied();
  return {
    async detach() {
      off();
      await pending;
      await events.disconnect();
    },
    count: () => applied,
    failures: () => failed,
  };
}

async function applyOffer(caller: Caller, offer: { offerId: string; sdpOffer: string }): Promise<void> {
  if (caller.answered.has(offer.offerId)) return;
  caller.answered.add(offer.offerId);
  const answer = await caller.peer.createAnswer(JSON.parse(offer.sdpOffer));
  await caller.user.client.call("sfu.callAnswerServerOffer", {
    neighbourhoodUrl: NEIGHBOURHOOD,
    roomName: ROOM,
    offerId: offer.offerId,
    sdpAnswer: JSON.stringify(answer),
  });
}
