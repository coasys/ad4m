/**
 * What the link server of a svc run tells from the outside, with no change to the server: its
 * request log (Fastify logs one JSON line per request), its TCP sockets in /proc/net/tcp and the
 * bytes it read and wrote in /proc/<pid>/io. The server has no metrics endpoint of its own.
 */

import { readFileSync } from "node:fs";

/** The route classes the request counter keeps apart. */
export type RouteClass = "auth" | "commit" | "sync" | "render" | "other";

export interface RequestCounts {
  total: number;
  byRoute: Record<RouteClass, number>;
  /** Requests answered with a 4xx status. */
  clientErrors: number;
  /** Requests answered with a 5xx status. */
  serverErrors: number;
}

const emptyCounts = (): RequestCounts => ({
  total: 0,
  byRoute: { auth: 0, commit: 0, sync: 0, render: 0, other: 0 },
  clientErrors: 0,
  serverErrors: 0,
});

/** The route class of a request path (`/rooms/<id>/<route>?...`). */
export function routeClass(url: string): RouteClass {
  const route = /^\/rooms\/[^/?]+\/([a-z-]+)/.exec(url)?.[1];
  return route === "auth" || route === "commit" || route === "sync" || route === "render" ? route : "other";
}

/**
 * Counts the requests the link server answered, from its log lines. Fastify logs a request twice:
 * "incoming request" with the URL, and "request completed" with the status, under one `reqId`; the
 * counter keeps the URL until the second line. A line that is not JSON counts nothing. Every
 * request counts, the tenants' and the guests' alike: the server does not tell them apart.
 */
export class RequestCounter {
  private counts = emptyCounts();
  private urls = new Map<string, string>();

  /** Feed each stdout line of the server to this. */
  onLine = (line: string): void => {
    if (!line.startsWith("{")) return;
    let record: { msg?: string; reqId?: string; req?: { url?: string }; res?: { statusCode?: number } };
    try {
      record = JSON.parse(line);
    } catch {
      return;
    }
    if (record.reqId === undefined) return;
    if (record.msg === "incoming request") {
      this.urls.set(record.reqId, record.req?.url ?? "");
      return;
    }
    if (record.msg !== "request completed") return;
    const url = this.urls.get(record.reqId) ?? "";
    this.urls.delete(record.reqId);
    this.counts.total++;
    this.counts.byRoute[routeClass(url)]++;
    const status = record.res?.statusCode ?? 0;
    if (status >= 500) this.counts.serverErrors++;
    else if (status >= 400) this.counts.clientErrors++;
  };

  /** A copy of the counts so far. */
  snapshot(): RequestCounts {
    return { ...this.counts, byRoute: { ...this.counts.byRoute } };
  }
}

/** The counts between two snapshots of one counter. */
export function diffCounts(before: RequestCounts, after: RequestCounts): RequestCounts {
  const byRoute = emptyCounts().byRoute;
  for (const key of Object.keys(byRoute) as RouteClass[]) byRoute[key] = after.byRoute[key] - before.byRoute[key];
  return {
    total: after.total - before.total,
    byRoute,
    clientErrors: after.clientErrors - before.clientErrors,
    serverErrors: after.serverErrors - before.serverErrors,
  };
}

/**
 * The TCP sockets ESTABLISHED on local port `port`, from the text of /proc/net/tcp and
 * /proc/net/tcp6. Counts the server's side of each connection, which is the one whose local
 * port is the server's (a client's socket has the server port as its remote port).
 */
export function countEstablished(tcpText: string, port: number): number {
  let n = 0;
  for (const line of tcpText.split("\n").slice(1)) {
    const cols = line.trim().split(/\s+/);
    if (cols.length < 4) continue;
    const localPort = parseInt(cols[1].split(":")[1] ?? "", 16);
    if (localPort === port && cols[3] === "01") n++;
  }
  return n;
}

/** The open connections the server holds, tenants and guests together. */
export function serverConnections(port: number): number {
  let n = 0;
  for (const file of ["/proc/net/tcp", "/proc/net/tcp6"]) {
    try {
      n += countEstablished(readFileSync(file, "utf8"), port);
    } catch {
      // The family is not there: it adds nothing.
    }
  }
  return n;
}

/** The bytes the process read and wrote (`rchar` and `wchar`: sockets and its database file together). */
export function sampleIo(pid: number): { readBytes: number; writeBytes: number } {
  const text = readFileSync(`/proc/${pid}/io`, "utf8");
  return {
    readBytes: Number(/^rchar:\s+(\d+)/m.exec(text)?.[1] ?? 0),
    writeBytes: Number(/^wchar:\s+(\d+)/m.exec(text)?.[1] ?? 0),
  };
}

/** What the link server did in one window. */
export interface ServerWindowResult {
  seconds: number;
  /** The server's CPU over the window, in percent of one core. */
  cpuPct: number;
  rssMibStart: number;
  rssMibPeak: number;
  connectionsStart: number;
  connectionsPeak: number;
  requests: RequestCounts;
  requestsPerSec: number;
  readBytesPerSec: number;
  writeBytesPerSec: number;
}

/**
 * Watches the link server over a window: its CPU, its RSS and its open connections every second,
 * the requests it logged and the bytes it moved. `begin()` starts it; `end()` stops it and
 * returns the numbers.
 */
export class ServerWindow {
  private timer: NodeJS.Timeout | null = null;
  private startedAt = 0;
  private startTicks = 0;
  private startIo = { readBytes: 0, writeBytes: 0 };
  private startCounts: RequestCounts = emptyCounts();
  private rssStart = 0;
  private rssPeak = 0;
  private connectionsStart = 0;
  private connectionsPeak = 0;

  /**
   * `sample` reads the server's RSS in MiB and CPU ticks (`sampleProcs([pid])` of topology.ts; it
   * is a parameter so that this file does not import topology.ts, which imports this one).
   */
  constructor(
    private readonly pid: number,
    private readonly port: number,
    private readonly requests: RequestCounter,
    private readonly sample: () => { rssMib: number; cpuTicks: number },
    private readonly ticksPerSecond = 100,
  ) {}

  begin(): void {
    const s = this.sample();
    this.startedAt = performance.now();
    this.startTicks = s.cpuTicks;
    this.startIo = sampleIo(this.pid);
    this.startCounts = this.requests.snapshot();
    this.rssStart = this.rssPeak = s.rssMib;
    this.connectionsStart = this.connectionsPeak = serverConnections(this.port);
    this.timer = setInterval(() => {
      this.rssPeak = Math.max(this.rssPeak, this.sample().rssMib);
      this.connectionsPeak = Math.max(this.connectionsPeak, serverConnections(this.port));
    }, 1000);
  }

  end(): ServerWindowResult {
    if (this.timer) clearInterval(this.timer);
    this.timer = null;
    const seconds = (performance.now() - this.startedAt) / 1000;
    const s = this.sample();
    const io = sampleIo(this.pid);
    const requests = diffCounts(this.startCounts, this.requests.snapshot());
    return {
      seconds,
      cpuPct: ((s.cpuTicks - this.startTicks) / this.ticksPerSecond / seconds) * 100,
      rssMibStart: this.rssStart,
      rssMibPeak: Math.max(this.rssPeak, s.rssMib),
      connectionsStart: this.connectionsStart,
      connectionsPeak: Math.max(this.connectionsPeak, serverConnections(this.port)),
      requests,
      requestsPerSec: requests.total / seconds,
      readBytesPerSec: (io.readBytes - this.startIo.readBytes) / seconds,
      writeBytesPerSec: (io.writeBytes - this.startIo.writeBytes) / seconds,
    };
  }
}
