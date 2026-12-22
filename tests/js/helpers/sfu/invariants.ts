/** Shared, observer-independent call invariants. Truth and faults belong to the scenario. */
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { RUN_RECOVER_MS, GROWTH_MS, SAMPLE_MS, PROBE_MS, JUDGED_SAMPLE_MS } from "./faults/timing.js";

export type TrackIntent = "send" | "muted" | "removed" | "receive-only";
export interface PairView {
  receiver: string;
  /** Remote participant id, not an agent DID (two devices are two senders). */
  sender: string;
  audioPkts: number;
  /** wrtc uses decoded sink counters; when present, packet counters are unavailable. */
  audioFrames?: number;
  videoPkts: number;
  videoFrames: number;
}
export interface Rebuild { at: number; incarnation: string; reason: string; connection?: string; peer?: string }
export interface Connection { incarnation: string; at: number; ice: string; session: number; peers: string[] }
export interface Failure { connection: string; at: number; kind: "ice" | "sdp"; reason: string }
export interface RpcPending { id: string; method: string; start: number }
export interface RpcLatency extends RpcPending { at: number; ms: number }
export interface Tick {
  at: number;
  user: string;
  joined: boolean;
  participantId: string | null;
  /** Identity binding times let delayed departures refer to the correct incarnation. */
  identities?: { at: number; participantId: string }[];
  incarnation: string;
  connections?: Connection[];
  roster: string[];
  /** Optional independent SDK participant list, checked alongside event-derived roster. */
  participantIds?: string[];
  pairs: PairView[];
  intent: { audio: TrackIntent; video: TrackIntent };
  rebuilds: number;
  rebuildEvents: Rebuild[];
  failures: Failure[];
  ice: string[];
  rpcLatencyMs: RpcLatency[];
  rpcInFlight: RpcPending[];
  left: { at: number; participantId: string }[];
  errors: string[];
}
export interface Probe { name: string; tick(): Promise<Tick> }
export interface FaultWindow {
  id: string;
  kind: string;
  users: string[];
  start: number;
  end: number | null;
  recoverMs?: number;
  /** Socket-only faults must not interrupt established media pairs. */
  uninterrupted?: boolean;
  /** Scenario-owned media-outage allowance; addFault binds the observed ID before apply. Offsets from start. */
  expectedDepartures?: { user: string; afterMs: number; untilMs: number; participantId?: string }[];
}
export interface Rules { recoverMs: number; deadPairMs: number; rosterConvergeMs: number; rpcP95Ms: number; rpcMaxMs: number }
export const DEFAULT_RULES: Rules = {
  recoverMs: RUN_RECOVER_MS, deadPairMs: GROWTH_MS * 3,
  // Includes the SFU's abrupt-loss grace and the mesh's stale-device timeout.
  rosterConvergeMs: 100_000, rpcP95Ms: PROBE_MS, rpcMaxMs: 30_000,
};
export interface Violation { id: string; rule: "media" | "recovery" | "rebuild" | "roster" | "rpc" | "departure" | "asymmetric" | "probe"; at: number; user?: string; detail: string }
export interface Metrics {
  ticks: number;
  rebuilds: number;
  rpc: { p50: number; p95: number; max: number };
  recoveryMs: Record<string, number[]>;
  recovery: Record<string, { p50: number; p95: number; max: number }>;
  rosterConvergeMs: number[];
  deadPairSeconds: number;
  asymmetricEvents: number;
}
export interface MonitorOptions {
  evidence?: boolean;
  directory?: string;
  run?: string;
  seed?: number;
  replay?: string;
  schedule?: unknown;
  capture?: () => unknown;
}
interface TrackState {
  intent: TrackIntent; at: number; ready: boolean;
  baseline?: PairView;
  progress?: Record<string, number>;
}
interface PairState {
  receiver: string;
  sender: string;
  previous?: PairView;
  history: { pair: PairView; from: number; at: number }[];
  at: number;
  audio: TrackState;
  video: TrackState;
  grewAt: number;
  growthFrom: number;
}
const percentile = (ns: number[], p: number): number => ns.length ? [...ns].sort((a, b) => a - b)[Math.max(0, Math.ceil(ns.length * p) - 1)] : 0;
const same = (a: string[], b: string[]) => [...a].sort().join("\0") === [...b].sort().join("\0");
const pairKey = (tick: Tick, sender: string, id?: string | null): string => {
  const connection = tick.connections?.filter((c) => c.peers.includes("sfu") || !!id && c.peers.includes(id)).slice(-1)[0];
  return `${tick.user}/${tick.participantId}/${connection ? `${connection.session}:${connection.incarnation}` : tick.incarnation}/${sender}/${id ?? "pending"}`;
};
/** The counter comparison shared by adapters' readiness assertions and the Monitor. */
export function mediaGrowth(before: PairView | undefined, now: PairView | undefined, intent = { audio: "send" as TrackIntent, video: "send" as TrackIntent }): string[] {
  const problems: string[] = [];
  const grew = (value: number | undefined, was: number | undefined) => Number.isFinite(value) && Number.isFinite(was) && value! > was!;
  if (intent.audio === "send") {
    const audio = now?.audioFrames ?? now?.audioPkts;
    const was = before ? before.audioFrames ?? before.audioPkts : 0;
    if (!grew(audio, was)) problems.push("audio counter did not grow");
  }
  if (intent.video === "send") {
    if (!now || now.audioFrames === undefined && !grew(now.videoPkts, before ? before.videoPkts : 0)) problems.push("video packets did not grow");
    if (!grew(now?.videoFrames, before ? before.videoFrames : 0)) problems.push("video frames did not grow");
  }
  return problems;
}

export class Monitor {
  readonly faults: FaultWindow[] = [];
  private violations: Violation[] = [];
  private keys = new Set<string>();
  private ticks: Tick[] = [];
  private latest = new Map<string, Tick>();
  private pairs = new Map<string, PairState>();
  private roster = new Map<string, { expected: string[]; since: number; matched: boolean; badSince?: number }>();
  private membership: { at: number; users: Set<string>; ids: Map<string, string> }[] = [];
  private seen = new Set<string>();
  private connections = new Map<string, Connection>();
  private recovered = new Set<string>();
  private judged = new Set<string>();
  private rpc: (RpcLatency & { user: string })[] = [];
  private metrics: Metrics = { ticks: 0, rebuilds: 0, rpc: { p50: 0, p95: 0, max: 0 }, recoveryMs: {}, recovery: {}, rosterConvergeMs: [], deadPairSeconds: 0, asymmetricEvents: 0 };
  private timer?: ReturnType<typeof setTimeout>;
  private inflight?: Promise<void>;
  private running = false;
  private stopping?: Promise<{ violations: Violation[]; metrics: Metrics }>;
  private sampleMs = SAMPLE_MS;
  private sequence = 0;

  constructor(readonly probes: Probe[], readonly rules: Rules, private truth: () => Set<string>, private options: MonitorOptions = {}) {}

  addFault(window: FaultWindow): void {
    if (this.faults.some((f) => f.id === window.id)) throw new Error(`duplicate fault ${window.id}`);
    window.expectedDepartures = window.expectedDepartures?.map((allowance) => {
      const participantId = this.latest.get(allowance.user)?.participantId;
      if (!participantId) throw new Error(`expected departure for ${allowance.user} needs a sampled participant identity before fault apply`);
      return { ...allowance, participantId };
    });
    this.faults.push(window);
  }
  /** Record scenario membership immediately, before an asynchronous join/leave can emit events. */
  truthChanged(at = Date.now()): void {
    const users = new Set(this.truth());
    for (const name of this.latest.keys()) if (!users.has(name)) this.latest.delete(name);
    const ids = new Map([...this.latest].flatMap(([name, tick]) => tick.participantId ? [[name, tick.participantId] as const] : []));
    const last = this.membership[this.membership.length - 1];
    if (!last || !same([...last.users], [...users]) || [...ids].some(([n, id]) => last.ids.get(n) !== id)) this.membership.push({ at, users, ids });
  }
  private covered(users: string[], at: number, recovery = true): FaultWindow[] {
    return this.faults.filter((w) => w.users.some((u) => users.includes(u)) && at >= w.start && at <= (w.end === null ? Infinity : w.end + (recovery ? w.recoverMs ?? this.rules.recoverMs : 0)));
  }
  private fail(rule: Violation["rule"], at: number, key: string, detail: string, user?: string): void {
    key = `${rule}:${key}`;
    if (this.keys.has(key)) return;
    this.keys.add(key);
    const violation: Violation = { id: `${String(this.violations.length + 1).padStart(3, "0")}-${rule}`, rule, at, user, detail };
    this.violations.push(violation);
    if (this.options.evidence !== false) {
      const safe = (s: string) => s.replace(/[^\w.-]/g, "_").slice(0, 120);
      const directory = this.options.directory ?? (process.env.TEST_ARTIFACTS ? join(process.env.TEST_ARTIFACTS, "sfu-evidence") : "evidence");
      const dir = join(directory, safe(this.options.run ?? "sfu-monitor"), violation.id);
      mkdirSync(dir, { recursive: true });
      writeFileSync(join(dir, "evidence.json"), JSON.stringify({
        violation, seed: this.options.seed ?? null, schedule: this.options.schedule ?? null,
        faults: this.faults, truth: this.membership.map((m) => ({ at: m.at, users: [...m.users], ids: Object.fromEntries(m.ids) })),
        ticks: this.ticks.filter((t) => t.at >= at - 20_000 && t.at <= at),
        replay: this.options.replay ?? "pnpm run test-sfu-e2e", capture: this.options.capture?.() ?? null,
      }, null, 2));
    }
  }

  /** A batch's `from` precedes every observation in it; never use a straddling collection as a recovery baseline. */
  observe(batch: Tick[], from = Math.min(...batch.map((t) => t.at))): void {
    if (!batch.length) { this.truthChanged(from); return; }
    const at = Math.max(...batch.map((t) => t.at));
    const previous = new Map(this.latest);
    for (const tick of batch) this.latest.set(tick.user, tick);
    this.truthChanged(at);
    const truth = new Set(this.truth());
    this.ticks.push(...batch);
    this.ticks = this.ticks.filter((t) => t.at >= at - 20_000);
    this.metrics.ticks += batch.length;
    const livePairs = new Set<string>();
    const dead = new Map<string, { sender: string; stalled: boolean; flowing: boolean }[]>();
    for (const tick of batch) {
      const old = previous.get(tick.user);
      this.checkRebuilds(tick, old);
      this.checkDepartures(tick);
      this.checkRpc(tick);
      if (!truth.has(tick.user)) continue;
      const others = [...truth].filter((n) => n !== tick.user);
      const expected = others.map((n) => this.latest.get(n)?.participantId ?? `pending:${n}`);
      this.checkRoster(tick, expected, from);
      for (const sender of others) {
        const source = this.latest.get(sender);
        const id = source?.participantId;
        const intent: Tick["intent"] = source?.intent ?? { audio: "send", video: "send" };
        const key = pairKey(tick, sender, id);
        livePairs.add(key);
        const current = tick.pairs.find((p) => p.sender === id);
        let state = this.pairs.get(key);
        if (!state) {
          state = { receiver: tick.user, sender, history: [], at: tick.at,
            audio: { intent: intent.audio, at: tick.at, ready: false },
            video: { intent: intent.video, at: tick.at, ready: false },
            grewAt: -Infinity, growthFrom: -Infinity };
          this.pairs.set(key, state);
        }
        const needed = intent.audio === "send" || intent.video === "send";
        const growth = mediaGrowth(state.previous, current, intent);
        const growing = needed && growth.length === 0 && state.previous !== undefined;
        for (const kind of ["audio", "video"] as const) {
          if (state[kind].intent !== intent[kind]) {
            state[kind] = { intent: intent[kind], at: tick.at, ready: false, baseline: current ?? state.previous };
            state.history = []; state.grewAt = state.growthFrom = -Infinity;
          }
          const track = state[kind];
          // Missing observations retain the established schema, but supply no growth.
          const schema = current ?? state.previous;
          const counters: (keyof PairView)[] = kind === "audio"
            ? [schema?.audioFrames !== undefined ? "audioFrames" : "audioPkts"]
            : schema?.audioFrames !== undefined ? ["videoFrames"] : ["videoPkts", "videoFrames"];
          track.progress ??= Object.fromEntries(counters.map((field) => [field, track.at]));
          for (const field of counters) {
            const value = current?.[field], was = state.previous ? state.previous[field] : 0;
            if (typeof value === "number" && typeof was === "number" && Number.isFinite(value) && Number.isFinite(was) && value > was) track.progress[field] = tick.at;
          }
          if (intent[kind] !== "send") track.at = tick.at;
          else {
            track.at = Math.min(...counters.map((field) => track.progress![field] ?? track.at));
            if (!mediaGrowth(track.baseline, current, { audio: kind === "audio" ? "send" : "muted", video: kind === "video" ? "send" : "muted" }).length) track.ready = true;
          }
        }
        // A whole baseline collection must predate this collection by a growth span.
        const baseline = [...state.history].reverse().find((b) => b.at <= from - Math.min(GROWTH_MS, this.rules.deadPairMs));
        const judgedGrowth = needed && !!baseline && mediaGrowth(baseline.pair, current, intent).length === 0;
        if (judgedGrowth) { state.grewAt = tick.at; state.growthFrom = baseline!.from; }
        const windows = this.covered([tick.user, sender], tick.at);
        const tracks = [state.audio, state.video].filter((t) => t.intent === "send");
        const overdue = tracks.filter((t) => tick.at - t.at >= (t.ready ? this.rules.deadPairMs : this.rules.recoverMs));
        const staleFor = Math.max(0, ...tracks.map((t) => tick.at - t.at));
        const stalled = overdue.length > 0;
        const accountable = overdue.some((t) => !windows.some((w) => !w.uninterrupted || !t.ready));
        if (accountable) this.fail("media", tick.at, key, `${tick.user} receives no growth from ${sender} for ${staleFor}ms`, tick.user);
        if (stalled) this.metrics.deadPairSeconds += Math.max(0, tick.at - state.at) / 1000;
        const completelyDead = needed && tracks.every((t) => tick.at - t.at >= this.rules.deadPairMs);
        const rows = dead.get(tick.user) ?? []; rows.push({ sender, stalled: completelyDead && accountable, flowing: growing }); dead.set(tick.user, rows);
        for (const w of this.faults) {
          if (!w.users.includes(tick.user) && !w.users.includes(sender)) continue;
          if (judgedGrowth && from >= w.start && tick.at <= (w.end === null ? Infinity : w.end + (w.recoverMs ?? this.rules.recoverMs))) this.judged.add(w.id);
        }
        // Only an explicit identity/connection replacement starts new counters.
        // Absence keeps the last baseline.
        if (current) state.previous = current;
        state.at = tick.at;
        state.history = state.history.filter((b) => b.at >= tick.at - 20_000);
        if (current) state.history.push({ pair: current, from, at: tick.at });
      }
    }
    for (const [key, pair] of this.pairs) if (!truth.has(pair.receiver) || !truth.has(pair.sender) || !livePairs.has(key) && batch.some((t) => t.user === pair.receiver)) this.pairs.delete(key);
    for (const [receiver, rows] of dead) {
      const intended = rows.filter((r) => {
        const i = this.latest.get(r.sender)?.intent;
        return !i || i.audio === "send" || i.video === "send";
      });
      if (intended.length && intended.every((r) => r.stalled && [...dead].some(([other, rs]) => other !== receiver && rs.some((p) => p.sender === r.sender && p.flowing)))) {
        const before = this.violations.length;
        this.fail("asymmetric", at, receiver, `${receiver} is dead for all senders while other receivers get them`, receiver);
        this.metrics.asymmetricEvents += this.violations.length - before;
      }
    }
    this.checkRecovery(at);
  }

  private checkRebuilds(tick: Tick, old?: Tick): void {
    const events = [...tick.rebuildEvents];
    for (const connection of tick.connections ?? []) for (const peer of connection.peers) {
      const key = `${tick.user}/${connection.session}/${peer}`;
      const observed = `connection:${key}:${connection.incarnation}`;
      if (this.seen.has(observed)) continue;
      this.seen.add(observed);
      const previous = this.connections.get(key);
      if (previous?.incarnation === connection.incarnation || previous && previous.at > connection.at) continue;
      this.connections.set(key, connection);
      if (!previous) continue; // A new mesh peer's first receiving connection.
      if (!events.some((e) => e.connection === connection.incarnation && (!e.peer || e.peer === peer))) {
        this.judgeRebuild(tick, old, {
          at: connection.at, incarnation: connection.incarnation, connection: connection.incarnation, peer,
          reason: `replaced physical connection to ${peer} (${previous.incarnation} -> ${connection.incarnation}) without a rebuild record`,
        }, `physical:${key}:${connection.incarnation}`, previous.at, previous);
      }
    }
    if (old && tick.incarnation !== old.incarnation && events.every((e) => e.incarnation !== tick.incarnation)) events.push({ at: tick.at, incarnation: tick.incarnation, reason: "incarnation changed without a rebuild record" });
    if (old && tick.rebuilds > old.rebuilds && !events.length) events.push({ at: tick.at, incarnation: tick.incarnation, reason: "rebuild count increased without a record" });
    for (const event of events) this.judgeRebuild(tick, old, event, `rebuild:${tick.user}:${event.at}:${event.incarnation}`);
  }
  /** Physical replacements and SDK reports use the same endpoint-aware authorization. */
  private judgeRebuild(tick: Tick, old: Tick | undefined, event: Rebuild, key: string, since = old?.at, replaced?: Connection): void {
    if (this.seen.has(key)) return;
    this.seen.add(key);
    const remote = [...this.membership].reverse().flatMap((m) => [...m.ids]).find(([, id]) => id === event.peer)?.[0];
    const users = [tick.user, ...(remote ? [remote] : [])];
    // A user-directed leave/rejoin starts another call, not an autonomous rebuild.
    if (since !== undefined && this.membership.some((m) => m.at >= since && m.at <= event.at && users.some((u) => !m.users.has(u)))) return;
    this.metrics.rebuilds++;
    const history = [...(old?.connections ?? []), ...(tick.connections ?? [])];
    const peer = event.peer ?? "sfu";
    const current = [...history].reverse().find((c) => c.incarnation === event.connection)
      ?? history.filter((c) => c.at <= event.at && c.peers.includes(peer)).slice(-1)[0];
    const failure = [...(old?.failures ?? []), ...tick.failures].some((f) => {
      if (f.at > event.at || event.at - f.at > this.rules.recoverMs) return false;
      if (replaced) return f.connection === replaced.incarnation;
      // An SDK report names the repaired link; only that link in this call
      // session can lend it a failure. Never borrow another mesh peer's failure.
      const failed = [...history].reverse().find((c) => c.incarnation === f.connection);
      return !!current && !!failed && failed.session === current.session && failed.peers.includes(peer);
    });
    if (!this.covered(users, event.at).length && !failure) this.fail("rebuild", event.at, key, `${tick.user} rebuilt ${event.incarnation}: ${event.reason}`, tick.user);
  }
  private checkDepartures(tick: Tick): void {
    for (const event of tick.left) {
      const key = `left:${tick.user}:${event.at}:${event.participantId}`;
      if (this.seen.has(key)) continue;
      this.seen.add(key);
      // Same-ms removals belong to teardown; additions cannot move a rejoin
      // ahead of the old session's events. Apply only removals to the prior truth.
      const before = [...this.membership].reverse().find((m) => m.at < event.at);
      const truth = before && { ...before, users: new Set(before.users) };
      if (truth) for (const change of this.membership.filter((m) => m.at === event.at)) {
        for (const user of truth.users) if (!change.users.has(user)) truth.users.delete(user);
      }
      const identityAt = (name: string) => {
        const source = this.latest.get(name);
        return source?.identities?.filter((id) => id.at < event.at).slice(-1)[0]?.participantId ?? truth?.ids.get(name)
          // A known binding at/after the event must not leak through the fallback.
          ?? (source?.identities?.length ? undefined : source?.participantId);
      };
      const subject = truth && [...truth.users].find((name) => identityAt(name) === event.participantId);
      const expected = subject && this.covered([subject], event.at).some((w) => !w.uninterrupted && w.expectedDepartures?.some((p) =>
        p.user === subject && p.participantId === event.participantId && Number.isFinite(p.untilMs) && p.afterMs >= 0 && event.at >= w.start + p.afterMs && event.at <= w.start + p.untilMs));
      if (subject && truth?.users.has(tick.user) && !expected) this.fail("departure", event.at, key, `${tick.user} reported participant-left for still-joined ${event.participantId}`, tick.user);
    }
  }
  private checkRoster(tick: Tick, expected: string[], from: number): void {
    let state = this.roster.get(tick.user);
    if (!state || !same(state.expected, expected)) {
      state = { expected, since: from, matched: false }; this.roster.set(tick.user, state);
    }
    if (tick.joined && same(tick.roster, expected) && (!tick.participantIds || same(tick.participantIds, expected))) {
      if (!state.matched) this.metrics.rosterConvergeMs.push(tick.at - state.since);
      state.matched = true; state.badSince = undefined;
    } else {
      state.badSince ??= state.matched ? from : state.since;
      if (tick.at - state.badSince >= this.rules.rosterConvergeMs && !this.covered([tick.user, ...this.truth()], tick.at).length) this.fail("roster", tick.at, `${tick.user}:${state.badSince}`, `${tick.user} roster [${tick.roster}], participants [${tick.participantIds ?? tick.roster}] != scenario [${expected}]`, tick.user);
    }
  }
  private checkRpc(tick: Tick): void {
    const overlaps = (start: number, end: number) => this.faults.some((w) => w.users.includes(tick.user) && start <= (w.end ?? Infinity) && end >= w.start);
    for (const r of tick.rpcLatencyMs) {
      const key = `rpc:${tick.user}:${r.id}`;
      if (this.seen.has(key)) continue;
      this.seen.add(key);
      if (!overlaps(r.start, r.at)) this.rpc.push({ ...r, user: tick.user });
    }
    this.rpc = this.rpc.filter((r) => r.at >= tick.at - 20_000);
    const durations = this.rpc.filter((r) => r.user === tick.user).map((r) => r.ms);
    const ages = (sample: Tick) => sample.rpcInFlight.filter(() => !this.covered([sample.user], sample.at).length).map((r) => sample.at - Math.max(r.start, ...this.faults.filter((w) => w.users.includes(sample.user) && w.end !== null && w.end >= r.start && w.end <= sample.at).map((w) => w.end! + (w.recoverMs ?? this.rules.recoverMs))));
    const pending = ages(tick);
    const values = [...durations, ...pending];
    const p95 = percentile(values, .95), max = Math.max(0, ...values);
    const all = [...this.rpc.map((r) => r.ms), ...[...this.latest.values()].flatMap(ages)];
    this.metrics.rpc = { p50: percentile(all, .5), p95: percentile(all, .95), max: Math.max(this.metrics.rpc.max, max) };
    if (p95 > this.rules.rpcP95Ms || max > this.rules.rpcMaxMs) this.fail("rpc", tick.at, tick.user, `${tick.user}: signalling p95 ${p95}ms, max ${max}ms (in-flight ages included)`, tick.user);
  }
  private checkRecovery(at: number): void {
    for (const w of this.faults) {
      if (w.end === null || this.recovered.has(w.id)) continue;
      const relevant = [...this.pairs].filter(([, p]) => w.users.includes(p.receiver) || w.users.includes(p.sender));
      const healthy = relevant.every(([, p]) => ![p.audio, p.video].some((t) => t.intent === "send") || p.growthFrom >= w.end! && p.grewAt <= w.end! + (w.recoverMs ?? this.rules.recoverMs)
        && [p.audio, p.video].every((t) => t.intent !== "send" || t.ready && at - t.at < this.rules.deadPairMs));
      if (at >= w.end && healthy && relevant.length) {
        this.recovered.add(w.id);
        (this.metrics.recoveryMs[w.kind] ??= []).push(at - w.end);
      } else if (at >= w.end + (w.recoverMs ?? this.rules.recoverMs)) this.fail("recovery", at, w.id, `${w.kind}: no fresh media on every affected pair within ${w.recoverMs ?? this.rules.recoverMs}ms`);
    }
  }
  /** Wait on the existing sampler, never collect concurrently with it. */
  async untilIdentified(timeoutMs = this.rules.rpcMaxMs): Promise<void> {
    const deadline = Date.now() + timeoutMs;
    while ([...this.truth()].some((user) => !this.latest.get(user)?.participantId)) {
      if (Date.now() >= deadline) throw new Error("participants lack sampled identities before fault apply");
      await new Promise((resolve) => setTimeout(resolve, Math.min(100, deadline - Date.now())));
    }
  }
  hasJudged(window: FaultWindow): boolean { return this.judged.has(window.id); }
  async untilRecovered(window: FaultWindow, timeoutMs = window.recoverMs ?? this.rules.recoverMs): Promise<void> {
    const deadline = Math.min(Date.now() + timeoutMs, (window.end ?? Date.now()) + (window.recoverMs ?? this.rules.recoverMs));
    while (!this.recovered.has(window.id)) {
      if (Date.now() >= deadline) throw new Error(`${window.kind}: no fresh media within recovery bound`);
      await new Promise((r) => setTimeout(r, Math.min(100, deadline - Date.now())));
    }
  }
  async untilJudged(window: FaultWindow, timeoutMs = JUDGED_SAMPLE_MS): Promise<void> {
    const end = Date.now() + timeoutMs;
    while (!this.hasJudged(window)) {
      if (Date.now() >= end) throw new Error(`no sample inside ${window.kind} could judge media within ${timeoutMs}ms`);
      await new Promise((r) => setTimeout(r, Math.min(100, end - Date.now())));
    }
  }
  start(sampleMs = SAMPLE_MS): void {
    if (this.running || this.stopping) return;
    this.sampleMs = sampleMs; this.running = true; this.truthChanged();
    const next = () => {
      if (!this.running) return;
      this.inflight = this.sample().finally(() => { if (this.running) this.timer = setTimeout(next, sampleMs); });
    };
    next();
  }
  private async sample(deadline = Infinity): Promise<void> {
    const from = Date.now();
    this.truthChanged(from);
    const results = await Promise.all(this.probes.filter((probe) => this.truth().has(probe.name)).map(async (probe) => {
      let timer: ReturnType<typeof setTimeout> | undefined;
      try {
        return await Promise.race([probe.tick(), new Promise<never>((_, reject) => { timer = setTimeout(() => reject(new Error("probe timed out")), Math.max(0, Math.min(this.rules.rpcMaxMs, deadline - Date.now()))); })]);
      } catch (error) {
        if (this.truth().has(probe.name)) this.fail("probe", Date.now(), `${probe.name}:${this.sequence++}`, `${probe.name}: ${String(error)}`, probe.name);
        return null;
      } finally { clearTimeout(timer); }
    }));
    this.observe(results.filter((t): t is Tick => t !== null), from);
  }
  result(): { violations: Violation[]; metrics: Metrics } {
    this.metrics.recovery = Object.fromEntries(Object.entries(this.metrics.recoveryMs).map(([kind, ms]) => [kind, { p50: percentile(ms, .5), p95: percentile(ms, .95), max: Math.max(...ms) }]));
    return { violations: [...this.violations], metrics: this.metrics };
  }
  stop(): Promise<{ violations: Violation[]; metrics: Metrics }> { return this.stopping ??= this.finish(); }
  private async finish(): Promise<{ violations: Violation[]; metrics: Metrics }> {
    const sampling = this.running;
    if (sampling) {
      while (this.faults.some((w) => w.end !== null && !this.recovered.has(w.id) && Date.now() < w.end + (w.recoverMs ?? this.rules.recoverMs))) await new Promise((r) => setTimeout(r, Math.min(100, this.sampleMs)));
      this.running = false; clearTimeout(this.timer); await this.inflight; await this.sample();
      let pending = this.checkCompletion(Date.now(), true);
      // Identity/intent changes while draining cannot extend the stop bound.
      const deadline = Math.min(Date.now() + Math.max(this.rules.rosterConvergeMs, this.rules.recoverMs), Math.max(Date.now(), ...pending));
      while (pending.length && Date.now() < deadline) {
        const nextDeadline = Math.min(deadline, ...pending);
        await new Promise((r) => setTimeout(r, Math.min(this.sampleMs, nextDeadline - Date.now())));
        if (Date.now() < nextDeadline) await this.sample(nextDeadline);
        pending = this.checkCompletion(Date.now(), true);
      }
    }
    const at = sampling ? Date.now() : Math.max(0, ...[...this.latest.values()].map((t) => t.at));
    this.checkCompletion(at);
    for (const w of this.faults) {
      if (w.end === null) this.fail("recovery", Date.now(), w.id, `${w.kind}: injector never cleared its fault`);
      else if (!this.recovered.has(w.id)) this.fail("recovery", Date.now(), w.id, `${w.kind}: run ended without evidence of recovery`);
      if (w.uninterrupted && !this.hasJudged(w)) this.fail("media", Date.now(), `unjudged:${w.id}`, `no sample inside ${w.kind} could judge media: no evidence it flowed`);
    }
    return this.result();
  }
  /** Report incomplete evidence, allowing a running sampler only the remaining grace. */
  private checkCompletion(at: number, wait = false): number[] {
    const pending: number[] = [];
    const withinGrace = (deadline: number) => {
      if (!wait || at >= deadline) return false;
      pending.push(deadline); return true;
    };
    const truth = this.truth();
    for (const user of truth) {
      const tick = this.latest.get(user);
      if (!tick) {
        this.fail("probe", at, `unfinished:${user}`, `${user}: run ended without a sample for a truth member`, user);
        continue;
      }
      const others = [...truth].filter((n) => n !== user);
      const expected = others.map((n) => this.latest.get(n)?.participantId ?? `pending:${n}`);
      if (!tick.joined || !tick.participantId || !same(tick.roster, expected) || tick.participantIds && !same(tick.participantIds, expected)) {
        const state = this.roster.get(user);
        const deadline = state ? (state.badSince ?? state.since) + this.rules.rosterConvergeMs : at;
        if (!withinGrace(deadline)) this.fail("roster", at, `unfinished:${user}`, `${user}: run ended before roster convergence`, user);
      }
      for (const sender of others) {
        const source = this.latest.get(sender);
        const pair = this.pairs.get(pairKey(tick, sender, source?.participantId));
        if ((!source || source.intent.audio === "send" || source.intent.video === "send") && (!pair || [pair.audio, pair.video].some((t) => t.intent === "send" && !t.ready))) {
          const deadlines = pair ? [pair.audio, pair.video].filter((t) => t.intent === "send" && !t.ready).map((t) => t.at + this.rules.recoverMs) : [at];
          for (const deadline of deadlines) if (!withinGrace(deadline)) this.fail("media", at, `unfinished:${user}/${sender}`, `${user}: run ended without initial media from ${sender}`, user);
        }
      }
    }
    return pending;
  }
  async abort(): Promise<void> { this.running = false; clearTimeout(this.timer); await this.inflight; }
}
