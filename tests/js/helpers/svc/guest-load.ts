/**
 * Guests of a svc run: what free users cost the services they share with the paid tenants.
 *
 * Two kinds of guest, both real processes or sockets and no mock:
 *
 *   `WebGuest`      a web executor in Node: the wasm core of `web-executor/pkg/node` in a worker
 *                   thread (helpers/svc/web-guest-worker.mjs) with its own wasm memory. Every
 *                   `fetch`, `WebSocket`, socket and DNS lookup of the core is recorded, so the
 *                   hosts a web executor reaches are the ones it did reach. Needs
 *                   `bash scripts/web-executor/build.sh node`.
 *   `ProtocolGuest` a cheap client that speaks the link server's protocol as
 *                   bootstrap-languages/server-link-language does (DID challenge-response on
 *                   `/rooms/:id/auth`, then the room's WebSocket with first-message auth, then
 *                   the `/sync` catch-up): a DID key of its own, a socket of its own and a source
 *                   address of its own (127.x.y.z, as the server's per-IP auth limit is 100
 *                   requests a minute: guests behind one address would only measure that limit).
 *
 * The link server keeps no metrics, so its numbers come from outside (link-server-probe.ts): its
 * request log, its TCP sockets, its /proc. The guests count what they send and receive themselves.
 */

import http from "node:http";
import { createHash, generateKeyPairSync, sign, type KeyObject } from "node:crypto";
import { existsSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { Worker } from "node:worker_threads";
import WebSocket from "ws";
import { base58 } from "../../utils/sharedStores";

const __dirname = path.dirname(fileURLToPath(import.meta.url));
export const WEB_GLUE = path.join(__dirname, "..", "..", "..", "..", "web-executor", "pkg", "node", "web_executor.js");
const WEB_GUEST_WORKER = path.join(__dirname, "web-guest-worker.mjs");

/** What one guest sent and received. HTTP bytes are the bodies; WebSocket bytes are the frames' payloads. */
export interface GuestCounters {
  httpRequests: number;
  httpBytesIn: number;
  httpBytesOut: number;
  wsMessagesIn: number;
  wsMessagesOut: number;
  wsBytesIn: number;
  wsBytesOut: number;
  /** TCP connections the guest opened: one per HTTP request and one for the WebSocket. */
  connectionsOpened: number;
  /** `diff` frames received: the room's commits pushed to this guest. */
  diffs: number;
  /** `key-needed`, `peer-joined` and other frames that are not a diff. */
  otherFrames: number;
}

export const newCounters = (): GuestCounters => ({
  httpRequests: 0, httpBytesIn: 0, httpBytesOut: 0, wsMessagesIn: 0, wsMessagesOut: 0, wsBytesIn: 0, wsBytesOut: 0,
  connectionsOpened: 0, diffs: 0, otherFrames: 0,
});

export function sumCounters(list: readonly GuestCounters[]): GuestCounters {
  const sum = newCounters();
  for (const c of list) for (const key of Object.keys(sum) as (keyof GuestCounters)[]) sum[key] += c[key];
  return sum;
}

/** The counters between two snapshots. */
export function diffCounters(before: GuestCounters, after: GuestCounters): GuestCounters {
  const out = newCounters();
  for (const key of Object.keys(out) as (keyof GuestCounters)[]) out[key] = after[key] - before[key];
  return out;
}

/** The source address of guest `index`: its own 127.x.y.z, which the loopback interface answers. */
export function guestAddress(index: number): string {
  const block = Math.floor(index / 254);
  return `127.${1 + (block >> 8)}.${block & 255}.${(index % 254) + 1}`;
}

/** The `did:key` of an Ed25519 public key (multicodec 0xed01, base58btc). */
export function didOf(publicKey: KeyObject): string {
  const raw = Buffer.from(publicKey.export({ format: "jwk" }).x as string, "base64url");
  return `did:key:z${base58(Buffer.concat([Buffer.from([0xed, 0x01]), raw]))}`;
}

/** A guest that speaks the link server's protocol (see the file header). */
export class ProtocolGuest {
  readonly counters = newCounters();
  readonly did: string;
  private readonly privateKey: KeyObject;
  private readonly agent: http.Agent;
  private socket: WebSocket | null = null;
  private token = "";
  /** Milliseconds from the first request of `join` until the catch-up ended. */
  joinMs = 0;
  /** Log entries the catch-up received. */
  caughtUp = 0;

  constructor(
    private readonly serverUrl: string,
    private readonly roomId: string,
    readonly index: number,
  ) {
    const keys = generateKeyPairSync("ed25519");
    this.privateKey = keys.privateKey;
    this.did = didOf(keys.publicKey);
    // No keep-alive: each request opens and closes its own connection, so `connectionsOpened` is
    // what the server accepted for this guest.
    this.agent = new http.Agent({ keepAlive: false, localAddress: guestAddress(index) });
  }

  private request<T>(method: "GET" | "POST", route: string, body?: unknown): Promise<{ status: number; body: T }> {
    const payload = body === undefined ? undefined : JSON.stringify(body);
    return new Promise((resolve, reject) => {
      const url = new URL(`${this.serverUrl}/rooms/${this.roomId}/${route}`);
      const req = http.request(
        url,
        {
          method,
          agent: this.agent,
          headers: {
            ...(payload ? { "content-type": "application/json", "content-length": Buffer.byteLength(payload) } : {}),
            ...(this.token ? { authorization: `Bearer ${this.token}` } : {}),
          },
        },
        (res) => {
          const chunks: Buffer[] = [];
          res.on("data", (c: Buffer) => chunks.push(c));
          res.on("end", () => {
            const text = Buffer.concat(chunks).toString("utf8");
            this.counters.httpBytesIn += Buffer.byteLength(text);
            try {
              resolve({ status: res.statusCode ?? 0, body: (text ? JSON.parse(text) : undefined) as T });
            } catch (e) {
              reject(e);
            }
          });
        },
      );
      req.on("error", reject);
      this.counters.httpRequests++;
      this.counters.connectionsOpened++;
      if (payload) {
        this.counters.httpBytesOut += Buffer.byteLength(payload);
        req.write(payload);
      }
      req.end();
    });
  }

  /** Signs in, opens the room's socket, announces itself and catches up on the room's log. */
  async join(): Promise<void> {
    const started = performance.now();
    const step1 = await this.request<{ challenge?: string; error?: string }>("POST", "auth", { did: this.did });
    if (step1.status !== 200 || !step1.body.challenge) throw new Error(`guest ${this.index}: challenge ${step1.status} ${JSON.stringify(step1.body)}`);
    // The executor signs SHA-256 of the challenge text, as the server verifies.
    const digest = createHash("sha256").update(step1.body.challenge).digest();
    const signature = sign(null, digest, this.privateKey).toString("hex");
    const step2 = await this.request<{ token?: string; error?: string }>("POST", "auth", { did: this.did, challenge: step1.body.challenge, signature });
    if (step2.status !== 200 || !step2.body.token) throw new Error(`guest ${this.index}: sign-in ${step2.status} ${JSON.stringify(step2.body)}`);
    this.token = step2.body.token;
    await this.openSocket();
    this.send({ type: "set-online-status", status: { guest: true } });
    let since = 0;
    for (;;) {
      const page = await this.request<{ entries: unknown[]; sequence: number; next: number | null }>("GET", `sync?since=${since}`);
      if (page.status !== 200) throw new Error(`guest ${this.index}: sync ${page.status}`);
      this.caughtUp += page.body.entries.length;
      if (page.body.next === null || page.body.next === undefined) break;
      since = page.body.next;
    }
    this.joinMs = performance.now() - started;
  }

  private send(message: object): void {
    const data = JSON.stringify(message);
    this.counters.wsMessagesOut++;
    this.counters.wsBytesOut += Buffer.byteLength(data);
    this.socket!.send(data);
  }

  private openSocket(): Promise<void> {
    return new Promise((resolve, reject) => {
      const wsUrl = `${this.serverUrl.replace(/^http/, "ws")}/rooms/${this.roomId}/ws`;
      const socket = new WebSocket(wsUrl, { localAddress: guestAddress(this.index) });
      this.socket = socket;
      this.counters.connectionsOpened++;
      let acknowledged = false;
      socket.on("error", (e) => {
        if (!acknowledged) reject(e);
      });
      socket.on("close", () => {
        if (!acknowledged) reject(new Error(`guest ${this.index}: socket closed before it was acknowledged`));
      });
      socket.on("message", (raw: WebSocket.RawData) => {
        const text = raw.toString();
        this.counters.wsMessagesIn++;
        this.counters.wsBytesIn += Buffer.byteLength(text);
        let message: { type?: string; error?: string };
        try {
          message = JSON.parse(text);
        } catch {
          return;
        }
        if (message.type === "online-agents" && !acknowledged) {
          acknowledged = true;
          resolve();
        } else if (message.type === "auth-error" && !acknowledged) {
          reject(new Error(`guest ${this.index}: ${message.error}`));
        } else if (message.type === "diff") {
          this.counters.diffs++;
        } else {
          this.counters.otherFrames++;
        }
      });
      // First-message auth: the upgrade carries no credential.
      socket.on("open", () => this.send({ type: "auth", token: this.token }));
    });
  }

  close(): void {
    this.socket?.close(1000, "done");
    this.agent.destroy();
  }
}

/** The protocol guests of one room. */
export class ProtocolGuests {
  readonly guests: ProtocolGuest[] = [];

  constructor(private readonly serverUrl: string, private readonly roomId: string) {}

  /** Joins `count` more guests, `concurrency` at a time. */
  async add(count: number, concurrency = 20): Promise<void> {
    const first = this.guests.length;
    const created = Array.from({ length: count }, (_, i) => new ProtocolGuest(this.serverUrl, this.roomId, first + i));
    this.guests.push(...created);
    let next = 0;
    await Promise.all(Array.from({ length: Math.min(concurrency, count) }, async () => {
      for (let i = next++; i < count; i = next++) await created[i].join();
    }));
  }

  counters(): GuestCounters {
    return sumCounters(this.guests.map((g) => g.counters));
  }

  closeAll(): void {
    for (const g of this.guests) g.close();
  }
}

/** One outside target a web executor reached. */
export interface OutsideTarget {
  kind: "fetch" | "websocket" | "socket" | "dns";
  target: string;
}

/** What `tryJoin` of the worker answers: the outcome of each call a guest makes to reach a space. */
export interface JoinProbe {
  join: { ok: boolean; error?: string };
  template: { ok: boolean; error?: string };
}

/** One web executor in a worker thread. */
export class WebGuest {
  private worker: Worker;
  private nextId = 0;
  private pending = new Map<string, { resolve: (v: unknown) => void; reject: (e: Error) => void }>();
  private ready: Promise<void>;

  constructor(readonly index: number, glue = WEB_GLUE) {
    if (!existsSync(glue)) {
      throw new Error(`${glue} is missing: build the web executor first (\`bash scripts/web-executor/build.sh node\`)`);
    }
    this.worker = new Worker(WEB_GUEST_WORKER, { workerData: { glue, index } });
    this.ready = new Promise((resolve, reject) => {
      this.pending.set("ready", { resolve: () => resolve(), reject });
    });
    this.worker.on("message", ({ id, result, error }: { id: string; result?: unknown; error?: string }) => {
      const waiter = this.pending.get(id);
      this.pending.delete(id);
      if (waiter) error ? waiter.reject(new Error(error)) : waiter.resolve(result);
    });
    this.worker.on("error", (e) => {
      for (const waiter of this.pending.values()) waiter.reject(e);
      this.pending.clear();
    });
  }

  private async call<T>(op: string, args: object = {}): Promise<T> {
    await this.ready;
    const id = `m${++this.nextId}`;
    return new Promise<T>((resolve, reject) => {
      this.pending.set(id, { resolve: resolve as (v: unknown) => void, reject });
      this.worker.postMessage({ op, id, ...args });
    });
  }

  boot(): Promise<{ did: string; uuid: string }> {
    return this.call("boot");
  }
  work(uuid: string, count: number): Promise<{ links: number; ms: number }> {
    return this.call("work", { uuid, count });
  }
  tryJoin(url: string, serverUrl: string): Promise<JoinProbe> {
    return this.call("tryJoin", { url, serverUrl });
  }
  report(): Promise<{ targets: OutsideTarget[]; events: number; rssMib: number }> {
    return this.call("report");
  }
  async terminate(): Promise<void> {
    await this.worker.terminate();
  }
}

/** What N web executors did: their work, the answers to a join, and every outside target. */
export interface WebGuestReport {
  guests: number;
  /** Process RSS before the guests, after they booted and after their work, in MiB. */
  rssMib: { before: number; booted: number; worked: number };
  bootMs: number[];
  workMs: number[];
  joinOk: number;
  templateOk: number;
  /** The distinct errors the join and the template calls answered. */
  errors: string[];
  /** Every outside target and how many guests reached it. */
  targets: { kind: string; target: string; guests: number }[];
}

/**
 * Boots `count` web executors, has each make a perspective and `links` links, asks each to join
 * the neighbourhood at `url` and reports. The pool is torn down before it returns.
 */
export async function runWebGuests(count: number, links: number, url: string, serverUrl: string, rssOf: () => number): Promise<WebGuestReport> {
  const before = rssOf();
  const guests = Array.from({ length: count }, (_, i) => new WebGuest(i));
  try {
    const bootMs: number[] = [];
    const booted = await Promise.all(guests.map(async (g) => {
      const t0 = performance.now();
      const b = await g.boot();
      bootMs.push(performance.now() - t0);
      return b;
    }));
    const bootedRss = rssOf();
    const work = await Promise.all(guests.map((g, i) => g.work(booted[i].uuid, links)));
    const probes = await Promise.all(guests.map((g) => g.tryJoin(url, serverUrl)));
    const reports = await Promise.all(guests.map((g) => g.report()));
    const seen = new Map<string, { kind: string; target: string; guests: Set<number> }>();
    reports.forEach((r, i) => {
      for (const t of r.targets) {
        const key = `${t.kind} ${t.target}`;
        const entry = seen.get(key) ?? { kind: t.kind, target: t.target, guests: new Set<number>() };
        entry.guests.add(i);
        seen.set(key, entry);
      }
    });
    const errors = new Set<string>();
    for (const p of probes) {
      if (p.join.error) errors.add(`neighbourhood.join: ${p.join.error}`);
      if (p.template.error) errors.add(`language.applyTemplate: ${p.template.error}`);
    }
    return {
      guests: count,
      rssMib: { before, booted: bootedRss, worked: rssOf() },
      bootMs,
      workMs: work.map((w) => w.ms),
      joinOk: probes.filter((p) => p.join.ok).length,
      templateOk: probes.filter((p) => p.template.ok).length,
      errors: [...errors],
      targets: [...seen.values()].map((e) => ({ kind: e.kind, target: e.target, guests: e.guests.size })),
    };
  } finally {
    await Promise.all(guests.map((g) => g.terminate()));
  }
}
