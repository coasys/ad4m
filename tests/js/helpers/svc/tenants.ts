/**
 * What the tenants of a svc-scale run do (tests/svc-scale.test.ts): each opens its perspectives,
 * writes links into them, and in the load window the active ones write, read and wait for their
 * own event, one call after the other. Every call is timed by its class (the plan's section 8.2):
 *
 *   write      `addLinks` of a batch of links
 *   read       a SPARQL count over the perspective
 *   subscribe  the time from a link's `add` to the `link-added` event of the same link
 *
 * The tenants are clients of the topology (`TenantHandle`); nothing here knows which isolation
 * serves them.
 */

import { Link, PerspectiveProxy } from "@coasys/ad4m";
import { sleep } from "../../utils/utils";
import type { TenantHandle } from "./topology";

const PRED = "svc-scale://has";
const COUNT_QUERY = `SELECT (COUNT(*) AS ?n) WHERE { ?s <${PRED}> ?o }`;
export const LINK_BATCH = 20;
/** The pause between the rounds of one active tenant; it sets the rate, no assertion waits on it. */
export const THINK_MS = 200;
/** A wait for an event; only the bound at which the run fails. */
const EVENT_TIMEOUT_MS = 120_000;

export type CallClass = "read" | "write" | "subscribe";

/** The timings of the calls of each class, in ms, and the calls that failed. */
export interface CallLog {
  ms: Record<CallClass, number[]>;
  failures: Record<CallClass, number>;
}

export const newCallLog = (): CallLog => ({
  ms: { read: [], write: [], subscribe: [] },
  failures: { read: 0, write: 0, subscribe: 0 },
});

/** The count a COUNT query returns, whatever shape the row has. */
export function countOf(result: unknown): number {
  const row = Array.isArray(result) ? result[0] : result;
  const raw = row && typeof row === "object" ? Object.values(row as object)[0] : row;
  return Number(String(raw).replace(/^"?(-?\d+)"?.*$/s, "$1"));
}

/** A tenant of the run with its perspectives and the events of its own perspectives. */
export class TenantDriver {
  perspectives: PerspectiveProxy[] = [];
  /** Event waiters by link target; `link-added` of this tenant's perspectives resolves them. */
  private waiting = new Map<string, () => void>();
  private counter = 0;
  /** Links this tenant wrote, by perspective uuid, in the rounds that completed (what its co-owners' `link-added` watchers should hear). */
  readonly written = new Map<string, number>();

  /**
   * The perspectives the rounds rotate over. Null: all of `perspectives`. `watchOpen` sets it to the
   * perspectives the tenant watches, because a round waits for its own event.
   */
  private rotation: PerspectiveProxy[] | null = null;

  /** `listen` false: the tenant never asks for `link-added`, so the executor sends it none. */
  constructor(readonly handle: TenantHandle, readonly index: number, listen = true) {
    if (listen) handle.client.on("link-added", this.onAdded);
  }

  private onAdded = (event: { link: { data: { target: unknown } } }): void => {
    const done = this.waiting.get(String(event.link.data.target));
    if (done) done();
  };

  /**
   * Watches `link-added` on the given perspectives only, the way a perspective proxy of the SDK
   * does (`on(..., { perspective })`): the executor sends this tenant the events of those
   * perspectives and no others. The rounds then rotate over the same perspectives.
   */
  watchOpen(open: readonly PerspectiveProxy[]): void {
    for (const perspective of open) this.handle.client.on("link-added", this.onAdded, { perspective: perspective.uuid });
    this.rotation = [...open];
  }

  /** Opens `count` perspectives and writes `links` links into each, in batches. */
  async seed(count: number, links: number): Promise<void> {
    for (let p = 0; p < count; p++) {
      const perspective = await this.handle.client.perspective.add(`svc-scale ${this.handle.label} #${p}`);
      this.perspectives.push(perspective);
      for (let from = 0; from < links; from += LINK_BATCH) {
        await perspective.addLinks(this.batch(Math.min(LINK_BATCH, links - from)));
      }
    }
  }

  private batch(size: number): Link[] {
    return Array.from({ length: size }, () => {
      const n = this.counter++;
      return new Link({ source: `svc-scale://${this.handle.label}/item-${n}`, predicate: PRED, target: `literal://string:${n}` });
    });
  }

  /** One round on a perspective: a write, a read and an event, each timed into `log`. */
  async round(log: CallLog, round: number): Promise<void> {
    if (this.perspectives.length === 0) throw new Error(`${this.handle.label} has no perspective to drive: perspectivesPerTenant is 0`);
    const rotation = this.rotation ?? this.perspectives;
    const perspective = rotation[round % rotation.length];
    await timedInto(log, "write", async () => {
      await perspective.addLinks(this.batch(LINK_BATCH));
      this.written.set(perspective.uuid, (this.written.get(perspective.uuid) ?? 0) + LINK_BATCH);
    });
    await timedInto(log, "read", () => perspective.querySparql(COUNT_QUERY));
    await timedInto(log, "subscribe", async () => {
      const marker = `literal://string:event-${this.index}-${this.counter++}`;
      const seen = new Promise<void>((resolve, reject) => {
        const timer = setTimeout(() => reject(new Error(`no link-added for ${marker}`)), EVENT_TIMEOUT_MS);
        this.waiting.set(marker, () => {
          clearTimeout(timer);
          resolve();
        });
      });
      try {
        // The clock of a subscribe call starts at the write that causes the event.
        await perspective.add(new Link({ source: `svc-scale://${this.handle.label}/event`, predicate: PRED + "-event", target: marker }));
        this.written.set(perspective.uuid, (this.written.get(perspective.uuid) ?? 0) + 1);
        await seen;
      } finally {
        this.waiting.delete(marker);
      }
    });
  }

  /** Every link a tenant wrote is there: the count of the first perspective is at least `links`. */
  async countFirst(): Promise<number> {
    return countOf(await this.perspectives[0].querySparql(COUNT_QUERY));
  }
}

async function timedInto(log: CallLog, cls: CallClass, call: () => Promise<unknown>): Promise<void> {
  const t0 = performance.now();
  try {
    await call();
    log.ms[cls].push(performance.now() - t0);
  } catch {
    log.failures[cls]++;
  }
}

/**
 * Runs rounds of every driver in `active` for `seconds`, each driver on its own loop with
 * `THINK_MS` between its rounds. The deadline is a duration of the load, not a wait for a state.
 */
export async function runLoad(active: readonly TenantDriver[], seconds: number, log: CallLog, thinkMs = THINK_MS): Promise<number> {
  const end = performance.now() + seconds * 1000;
  let rounds = 0;
  await Promise.all(active.map(async (driver) => {
    for (let r = 0; performance.now() < end; r++) {
      await driver.round(log, r);
      rounds++;
      await sleep(thinkMs);
    }
  }));
  return rounds;
}
