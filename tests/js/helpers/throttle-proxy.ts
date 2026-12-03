/**
 * A TCP proxy that shapes each connection like a slow network: a fixed one-way delay and a byte
 * rate per direction. Node only (node:net), no root, no traffic control.
 *
 * Shaping is per TCP connection, as a congestion window limits a real WAN flow: two parallel
 * connections each get the full rate. Each direction is a queue with no burst: a byte leaves
 * at the link rate after the bytes before it, then arrives `rttMs / 2` later. While more than
 * `QUEUE_HIGH_WATER` bytes wait, or while the receiver does not take what was written, the
 * proxy stops reading that side, so the sender sees TCP backpressure instead of an unbounded buffer.
 *
 * Users: the link-scale wind tunnel (tests/link-scale.test.ts) and the throttled commit test of
 * the server-link language (bootstrap-languages/server-link-language/tests/integration.test.ts).
 */

import net from "node:net";
import { performance } from "node:perf_hooks";

export interface NetProfile {
  name: string;
  /** Round-trip time added by the proxy: half on the way up, half on the way down. */
  rttMs: number;
  /** Client to server, bytes per second. */
  upBytesPerS: number;
  /** Server to client, bytes per second. */
  downBytesPerS: number;
}

/**
 * The shaped profiles. `loopback` is the third profile of the wind tunnel and has no proxy.
 *  - `wan`: the team room's measured link to the hosted server (285 ms RTT, 0.32 MB/s up, 0.64 MB/s down).
 *  - `mobile`: a poor mobile link (150 ms RTT, 64 KiB/s both ways).
 */
export const NET_PROFILES: Record<string, NetProfile> = {
  wan: { name: "wan", rttMs: 285, upBytesPerS: 320_000, downBytesPerS: 640_000 },
  mobile: { name: "mobile", rttMs: 150, upBytesPerS: 64 * 1024, downBytesPerS: 64 * 1024 },
};

export const LOOPBACK = "loopback";

/** Profile names of a comma-separated list: `loopback` or a key of `NET_PROFILES`, no repeats. */
export function parseProfiles(raw: string | undefined, fallback: string, envName: string): string[] {
  const text = raw && raw.trim() ? raw : fallback;
  const names = text.split(",").map((part) => part.trim());
  for (const name of names) {
    if (name !== LOOPBACK && !Object.hasOwn(NET_PROFILES, name)) {
      throw new Error(`${envName}: "${name}" is not a profile (${[LOOPBACK, ...Object.keys(NET_PROFILES)].join(", ")})`);
    }
  }
  return [...new Set(names)];
}

const SLICE_BYTES = 16 * 1024;
const QUEUE_HIGH_WATER = 256 * 1024;

/** One direction of one connection. */
class ShapedPipe {
  private queue: { at: number; chunk: Buffer }[] = [];
  private queuedBytes = 0;
  /** When the link is free to send the next byte (performance.now() ms). */
  private linkFreeAt = 0;
  private timer: NodeJS.Timeout | null = null;
  /** The destination's buffer is full: nothing more is written, or read from `from`, until it drains. */
  private draining = false;
  private ended = false;

  constructor(
    private readonly from: net.Socket,
    private readonly to: net.Socket,
    private readonly bytesPerS: number,
    private readonly delayMs: number,
    private readonly count: (bytes: number) => void,
  ) {
    from.on("data", (chunk: Buffer) => this.push(chunk));
    from.on("end", () => {
      this.ended = true;
      this.pump();
    });
  }

  private push(chunk: Buffer): void {
    for (let offset = 0; offset < chunk.length; offset += SLICE_BYTES) {
      const piece = chunk.subarray(offset, offset + SLICE_BYTES);
      this.linkFreeAt = Math.max(performance.now(), this.linkFreeAt) + (piece.length / this.bytesPerS) * 1000;
      this.queue.push({ at: this.linkFreeAt + this.delayMs, chunk: piece });
      this.queuedBytes += piece.length;
    }
    if (this.queuedBytes > QUEUE_HIGH_WATER) this.from.pause();
    this.pump();
  }

  private pump(): void {
    if (this.timer || this.draining) return;
    const now = performance.now();
    while (this.queue.length > 0 && this.queue[0].at <= now) {
      const { chunk } = this.queue.shift()!;
      this.queuedBytes -= chunk.length;
      this.count(chunk.length);
      if (!this.to.destroyed && !this.to.write(chunk)) {
        this.draining = true;
        this.from.pause();
        this.to.once("drain", () => {
          this.draining = false;
          this.pump();
        });
        return;
      }
    }
    if (this.queuedBytes <= QUEUE_HIGH_WATER && this.from.isPaused()) this.from.resume();
    if (this.queue.length > 0) {
      this.timer = setTimeout(() => {
        this.timer = null;
        this.pump();
      }, Math.max(1, Math.ceil(this.queue[0].at - now)));
    } else if (this.ended && !this.to.destroyed) {
      this.to.end();
    }
  }

  stop(): void {
    if (this.timer) clearTimeout(this.timer);
    this.timer = null;
    this.queue = [];
  }
}

export interface ThrottleProxy {
  /** `http://127.0.0.1:<port>`, to use in place of the target's URL. */
  url: string;
  port: number;
  profile: NetProfile;
  /** Bytes delivered so far, all connections together. */
  stats: { connections: number; upBytes: number; downBytes: number };
  close(): Promise<void>;
}

/** Listen on a free loopback port and forward every connection to `target`, shaped by `profile`. */
export async function startThrottleProxy(target: { host: string; port: number }, profile: NetProfile): Promise<ThrottleProxy> {
  const stats = { connections: 0, upBytes: 0, downBytes: 0 };
  /** Stops both pipes of a connection and resets its sockets. */
  const teardowns = new Set<() => void>();
  /** Every socket not closed yet, both sides: `close()` waits for them. */
  const sockets = new Set<net.Socket>();
  // Half-open on both sides: an end (FIN) travels through the delay like data, so a reply the
  // server sends just before it closes still arrives.
  const server = net.createServer({ allowHalfOpen: true }, (client) => {
    stats.connections++;
    const upstream = net.connect({ port: target.port, host: target.host, allowHalfOpen: true });
    client.setNoDelay(true);
    upstream.setNoDelay(true);
    const up = new ShapedPipe(client, upstream, profile.upBytesPerS, profile.rttMs / 2, (n) => (stats.upBytes += n));
    const down = new ShapedPipe(upstream, client, profile.downBytesPerS, profile.rttMs / 2, (n) => (stats.downBytes += n));
    const teardown = () => {
      up.stop();
      down.stop();
      if (!client.destroyed) client.resetAndDestroy();
      // A connecting socket would reset only once it connects: destroy it now.
      if (upstream.connecting) upstream.destroy();
      else if (!upstream.destroyed) upstream.resetAndDestroy();
    };
    teardowns.add(teardown);
    // An error on either side resets the other; a clean end is passed on by the pipes.
    client.on("error", teardown);
    upstream.on("error", teardown);
    for (const socket of [client, upstream]) {
      sockets.add(socket);
      socket.on("close", (hadError) => {
        sockets.delete(socket);
        if (client.destroyed && upstream.destroyed) teardowns.delete(teardown);
        if (hadError) teardown();
      });
    }
  });
  await new Promise<void>((resolve, reject) => {
    server.once("error", reject);
    server.listen(0, "127.0.0.1", () => resolve());
  });
  const port = (server.address() as net.AddressInfo).port;
  return {
    url: `http://127.0.0.1:${port}`,
    port,
    profile,
    stats,
    close: async () => {
      // The server's close waits for the accepted sockets only, not for the upstream ones.
      const closed = [...sockets].map((socket) => new Promise((resolve) => socket.once("close", resolve)));
      for (const teardown of teardowns) teardown();
      teardowns.clear();
      await Promise.all([new Promise<void>((resolve) => server.close(() => resolve())), ...closed]);
    },
  };
}
