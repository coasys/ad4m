/**
 * The throttling proxy holds its profile: a small echo takes one RTT, and a payload takes its
 * size over the rate, each way. Timed, so it runs only in the nightly link-scale job
 * (`pnpm run test:link-scale`), before the wind tunnel that relies on it. The bounds are wide
 * for a loaded runner: a timer may fire late, never early, so the lower bounds are the tight ones.
 */

import { expect } from "chai";
import net from "node:net";
import { performance } from "node:perf_hooks";

import { NET_PROFILES, startThrottleProxy, type ThrottleProxy } from "../helpers/throttle-proxy.js";

const wan = NET_PROFILES.wan;

describe("throttle proxy timing (wan profile)", function () {
  this.timeout(60_000);
  let server: net.Server;
  let proxy: ThrottleProxy;

  before(async () => {
    // Replies with `n` bytes to an 8-byte request holding n; to anything else, nothing until the
    // client ends, then the count of bytes it received.
    server = net.createServer({ allowHalfOpen: true }, (socket) => {
      let received = 0;
      socket.on("data", (c: Buffer) => {
        received += c.length;
        if (received === 8 && c.length === 8) socket.end(Buffer.alloc(Number(c.readBigUInt64BE())));
      });
      socket.on("end", () => socket.writable && socket.end(String(received)));
    });
    await new Promise<void>((resolve) => server.listen(0, "127.0.0.1", () => resolve()));
    proxy = await startThrottleProxy({ host: "127.0.0.1", port: (server.address() as net.AddressInfo).port }, wan);
  });

  after(async () => {
    await proxy.close();
    await new Promise<void>((resolve) => server.close(() => resolve()));
  });

  /** Send `up` (ending the upload unless it is an 8-byte size request), read the reply to its end. */
  async function exchange(up: Buffer): Promise<{ ms: number; reply: Buffer }> {
    const started = performance.now();
    const client = net.connect({ port: proxy.port, host: "127.0.0.1", allowHalfOpen: true });
    const chunks: Buffer[] = [];
    client.on("data", (c: Buffer) => chunks.push(c));
    const ended = new Promise<void>((resolve, reject) => {
      client.on("end", resolve);
      client.on("error", reject);
    });
    client.write(up);
    if (up.length !== 8) client.end();
    await ended;
    client.end();
    return { ms: performance.now() - started, reply: Buffer.concat(chunks) };
  }

  const sizeRequest = (n: number) => {
    const b = Buffer.alloc(8);
    b.writeBigUInt64BE(BigInt(n));
    return b;
  };

  it("adds one RTT to a small exchange", async () => {
    const { ms, reply } = await exchange(sizeRequest(1));
    expect(reply.length).to.equal(1);
    expect(ms).to.be.within(wan.rttMs * 0.95, wan.rttMs + 1000);
  });

  it("uploads at the up rate", async () => {
    const bytes = 640_000;
    const { ms, reply } = await exchange(Buffer.alloc(bytes));
    expect(reply.toString()).to.equal(String(bytes));
    const expected = (bytes / wan.upBytesPerS) * 1000 + wan.rttMs;
    expect(ms).to.be.within(expected * 0.9, expected * 2 + 1000);
  });

  it("downloads at the down rate", async () => {
    const bytes = 1_280_000;
    const { ms, reply } = await exchange(sizeRequest(bytes));
    expect(reply.length).to.equal(bytes);
    const expected = (bytes / wan.downBytesPerS) * 1000 + wan.rttMs;
    expect(ms).to.be.within(expected * 0.9, expected * 2 + 1000);
  });
});
