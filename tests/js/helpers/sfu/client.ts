/**
 * Instrumented AD4M Client — WebSocket RPC
 */

import { randomUUID } from "node:crypto";
import type { SfuRoomTarget } from "@coasys/ad4m";
import WebSocket from "ws";

/** The `sfu.*` calls about one session: each names the participant id its join returned. */
const SESSION_METHODS = new Set([
  "sfu.callLeave",
  "sfu.callAnswerServerOffer",
  "sfu.addIceCandidate",
  "sfu.callSetQualityPreference",
  "sfu.sendData",
]);

export interface TimedResult<T> {
  data: T;
  durationMs: number;
  timestamp: number;
  error?: string;
}

export interface ClientConfig {
  port: number;
  host?: string;
  adminToken: string;
}

export class InstrumentedClient {
  public readonly config: ClientConfig;
  private ws: WebSocket | null = null;
  private wsReady: Promise<void> | null = null;
  private requestId = 0;
  /** The device this client joins calls from: one per client, as a browser profile is one. */
  private readonly deviceId = randomUUID();
  /** The session key of this client's joins: each rejoin acts as a rebuild of its session. */
  private readonly sessionKey = randomUUID();
  /** The session each room's last join on this client returned, by `url\nroom`. */
  private sessions = new Map<string, string>();
  /**
   * The calls' pins, by `neighbourhoodUrl\nroomName`: the room the last join
   * answered with. A join without a `target` passes it, as an app passes the
   * room it reads from the call's pin; without it, a join opens a room of its
   * own beside one that holds a session. The clients of one node's users share
   * one map (`provisionPeers`), so they meet in one room.
   */
  pins = new Map<string, SfuRoomTarget>();
  private pendingRequests = new Map<
    string,
    { resolve: (v: any) => void; reject: (e: any) => void }
  >();

  public metrics = {
    totalRequests: 0,
    totalErrors: 0,
    totalDurationMs: 0,
    latencies: [] as number[],
  };

  constructor(config: ClientConfig) {
    this.config = { host: "127.0.0.1", ...config };
  }

  get baseUrl(): string {
    return `http://${this.config.host}:${this.config.port}`;
  }

  get wsUrl(): string {
    return `ws://${this.config.host}:${this.config.port}/api/v1/ws?token=${this.config.adminToken}`;
  }

  async connect(): Promise<void> {
    this.wsReady = new Promise((resolve, reject) => {
      this.ws = new WebSocket(this.wsUrl);
      this.ws.on("open", () => resolve());
      this.ws.on("error", (err) => reject(err));
      this.ws.on("message", (data) => {
        try {
          const msg = JSON.parse(data.toString());
          if (msg.id) {
            const pending = this.pendingRequests.get(String(msg.id));
            if (pending) {
              this.pendingRequests.delete(String(msg.id));
              if (msg.error) {
                pending.reject(new Error(msg.error.message || JSON.stringify(msg.error)));
              } else {
                pending.resolve(msg.result);
              }
            }
          }
        } catch {}
      });
      this.ws.on("close", () => {
        for (const [, p] of this.pendingRequests) {
          p.reject(new Error("WebSocket closed"));
        }
        this.pendingRequests.clear();
      });
    });
    await this.wsReady;
  }

  async disconnect(): Promise<void> {
    if (this.ws) {
      this.ws.close();
      this.ws = null;
    }
  }

  /**
   * Raw WS RPC dispatch.  Public so scenarios can hit handlers the
   * `InstrumentedClient` doesn't wrap with a typed method (e.g. the
   * SFU surface in the WebRTC scenarios).
   */
  async call<T = any>(method: string, params: any = {}): Promise<T> {
    const room = `${params.neighbourhoodUrl}\n${params.roomName}`;
    if (method === "sfu.callJoin") {
      // The harness holds a client for every node, so unlike an SDK client
      // it can follow a cascade redirect; the executor sends one only to a
      // caller that says so.
      if (params.acceptRedirect === undefined) params = { ...params, acceptRedirect: true };
      if (params.deviceId === undefined) params = { ...params, deviceId: this.deviceId };
      if (params.sessionKey === undefined) params = { ...params, sessionKey: this.sessionKey };
      const pin = this.pins.get(room);
      if (params.target === undefined && pin) params = { ...params, target: pin };
      const session = await this.wsCall<any>(method, params);
      if (session?.participantId) this.sessions.set(room, session.participantId);
      if (session?.room) this.pins.set(room, session.room);
      return session as T;
    }
    // Calls about the session name the one this client's join returned, as the SDK does.
    if (SESSION_METHODS.has(method) && params.participantId === undefined && this.sessions.has(room)) {
      params = { ...params, participantId: this.sessions.get(room) };
    }
    return this.wsCall<T>(method, params);
  }

  private async wsCall<T>(method: string, params: any): Promise<T> {
    if (!this.ws || this.ws.readyState !== WebSocket.OPEN) {
      throw new Error("WebSocket not connected");
    }
    const id = String(++this.requestId);
    return new Promise<T>((resolve, reject) => {
      this.pendingRequests.set(id, { resolve, reject });
      this.ws!.send(JSON.stringify({ id, type: method, params }));
      setTimeout(() => {
        if (this.pendingRequests.has(id)) {
          this.pendingRequests.delete(id);
          reject(new Error(`WS request ${method} timed out`));
        }
      }, 120000);
    });
  }

  async timed<T>(fn: () => Promise<T>): Promise<TimedResult<T>> {
    const start = performance.now();
    const timestamp = Date.now();
    this.metrics.totalRequests++;
    try {
      const data = await fn();
      const durationMs = performance.now() - start;
      this.metrics.totalDurationMs += durationMs;
      this.metrics.latencies.push(durationMs);
      return { data, durationMs, timestamp };
    } catch (err: any) {
      const durationMs = performance.now() - start;
      this.metrics.totalErrors++;
      this.metrics.totalDurationMs += durationMs;
      this.metrics.latencies.push(durationMs);
      return { data: undefined as any, durationMs, timestamp, error: err.message };
    }
  }

  // --- High-level operations ---

  async health(): Promise<TimedResult<any>> {
    return this.timed(async () => {
      const res = await fetch(`${this.baseUrl}/health`);
      if (!res.ok) throw new Error(`Health HTTP ${res.status}`);
      return await res.json();
    });
  }

  async generateAgent(passphrase: string): Promise<TimedResult<any>> {
    return this.timed(() => this.wsCall("agent.generate", { passphrase }));
  }

  async createPerspective(name: string): Promise<TimedResult<any>> {
    return this.timed(() => this.wsCall("perspective.create", { name }));
  }

  async addLink(
    perspectiveUuid: string,
    source: string,
    predicate: string,
    target: string
  ): Promise<TimedResult<any>> {
    return this.timed(() =>
      this.wsCall("perspective.addLink", {
        uuid: perspectiveUuid,
        link: { source, predicate, target },
      })
    );
  }

  async queryLinks(
    perspectiveUuid: string,
    params?: { source?: string; predicate?: string; target?: string }
  ): Promise<TimedResult<any>> {
    return this.timed(() =>
      this.wsCall("perspective.queryLinks", {
        uuid: perspectiveUuid,
        query: params || {},
      })
    );
  }

  async runProlog(perspectiveUuid: string, query: string): Promise<TimedResult<any>> {
    return this.timed(() =>
      this.wsCall("perspective.queryProlog", { uuid: perspectiveUuid, query })
    );
  }

  async querySparql(perspectiveUuid: string, query: string): Promise<TimedResult<any>> {
    return this.timed(() =>
      this.wsCall("perspective.querySparql", { uuid: perspectiveUuid, query })
    );
  }

  async publishLanguage(
    languagePath: string,
    languageMeta: { name: string; description?: string; sourceCodeLink?: string; possibleTemplateParams?: string[] }
  ): Promise<TimedResult<any>> {
    return this.timed(() =>
      this.wsCall("language.publish", {
        languagePath,
        languageMeta: {
          name: languageMeta.name,
          description: languageMeta.description ?? "",
          sourceCodeLink: languageMeta.sourceCodeLink ?? "",
          possibleTemplateParams: languageMeta.possibleTemplateParams ?? ["uid", "name"],
        },
      })
    );
  }

  async applyTemplateAndPublish(
    sourceLanguageHash: string,
    templateData: string
  ): Promise<TimedResult<any>> {
    return this.timed(() =>
      this.wsCall("language.applyTemplate", {
        sourceLanguageHash,
        templateData,
      })
    );
  }

  async publishNeighbourhood(
    perspectiveUuid: string,
    linkLanguageAddress: string,
    meta?: { links?: any[] }
  ): Promise<TimedResult<any>> {
    return this.timed(() =>
      this.wsCall("neighbourhood.publish", {
        perspectiveUuid,
        linkLanguage: linkLanguageAddress,
        meta: meta || { links: [] },
      })
    );
  }

  resetMetrics(): void {
    this.metrics = { totalRequests: 0, totalErrors: 0, totalDurationMs: 0, latencies: [] };
  }

  getStats() {
    const sorted = [...this.metrics.latencies].sort((a, b) => a - b);
    const count = sorted.length;
    if (count === 0) {
      return { count: 0, errors: 0, avgMs: 0, p50Ms: 0, p95Ms: 0, p99Ms: 0, minMs: 0, maxMs: 0 };
    }
    return {
      count,
      errors: this.metrics.totalErrors,
      avgMs: this.metrics.totalDurationMs / count,
      p50Ms: sorted[Math.floor(count * 0.5)],
      p95Ms: sorted[Math.floor(count * 0.95)],
      p99Ms: sorted[Math.floor(count * 0.99)],
      minMs: sorted[0],
      maxMs: sorted[count - 1],
    };
  }
}
