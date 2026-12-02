/**
 * Unit tests of the throttling TCP proxy (helpers/throttle-proxy.ts): it carries bytes intact
 * both ways, passes a clean close on after the data, resets the other side on a reset, closes
 * every socket before its close resolves, and reads profile lists. No timing assertions: the
 * rate and the delay are checked by throttle-proxy.timing.test.ts, which runs in the nightly
 * link-scale job.
 * `pnpm run test-perf-unit`.
 */

import { expect } from "chai";
import { randomBytes } from "node:crypto";
import net from "node:net";
import * as sinon from "sinon";

import { NET_PROFILES, parseProfiles, startThrottleProxy, type NetProfile, type ThrottleProxy } from "../helpers/throttle-proxy.js";

/** Fast enough that a few hundred kB pass in milliseconds. */
const FAST: NetProfile = { name: "fast", rttMs: 2, upBytesPerS: 200_000_000, downBytesPerS: 200_000_000 };

/** The server sockets of the current test, destroyed after it: a socket that never reads holds its server open. */
const accepted = new Set<net.Socket>();

async function listen(onConnection: (socket: net.Socket) => void): Promise<net.Server> {
  const server = net.createServer({ allowHalfOpen: true }, (socket) => {
    accepted.add(socket);
    // The proxy resets its connections when it closes.
    socket.on("error", () => {});
    onConnection(socket);
  });
  await new Promise<void>((resolve) => server.listen(0, "127.0.0.1", () => resolve()));
  return server;
}

const portOf = (server: net.Server) => (server.address() as net.AddressInfo).port;

/** Everything the socket receives until it ends. */
function readAll(socket: net.Socket): Promise<Buffer> {
  return new Promise((resolve, reject) => {
    const chunks: Buffer[] = [];
    socket.on("data", (c: Buffer) => chunks.push(c));
    socket.on("end", () => resolve(Buffer.concat(chunks)));
    socket.on("error", reject);
  });
}

describe("throttle proxy", () => {
  let server: net.Server | null = null;
  let proxy: ThrottleProxy | null = null;

  afterEach(async () => {
    await proxy?.close();
    proxy = null;
    for (const socket of accepted) socket.destroy();
    accepted.clear();
    await new Promise<void>((resolve) => (server ? server.close(() => resolve()) : resolve()));
    server = null;
  });

  it("carries a large payload intact up and back down", async () => {
    // An echo server that ends its side once the client has ended.
    server = await listen((socket) => {
      socket.on("data", (c: Buffer) => socket.write(c));
      socket.on("end", () => socket.end());
    });
    proxy = await startThrottleProxy({ host: "127.0.0.1", port: portOf(server) }, FAST);
    const payload = randomBytes(1024 * 1024);
    const client = net.connect({ port: proxy.port, host: "127.0.0.1", allowHalfOpen: true });
    const received = readAll(client);
    client.end(payload);
    expect((await received).equals(payload)).to.equal(true);
    expect(proxy.stats).to.deep.equal({ connections: 1, upBytes: payload.length, downBytes: payload.length });
  });

  it("delivers a reply the server sends just before it closes", async () => {
    server = await listen((socket) => socket.end("goodbye"));
    proxy = await startThrottleProxy({ host: "127.0.0.1", port: portOf(server) }, { ...FAST, rttMs: 200 });
    const client = net.connect({ port: proxy.port, host: "127.0.0.1" });
    expect((await readAll(client)).toString()).to.equal("goodbye");
  });

  it("resets the client when the server resets", async () => {
    server = await listen((socket) => socket.resetAndDestroy());
    proxy = await startThrottleProxy({ host: "127.0.0.1", port: portOf(server) }, FAST);
    const client = net.connect({ port: proxy.port, host: "127.0.0.1" });
    client.on("error", () => {});
    const hadError = await new Promise<boolean>((resolve) => client.on("close", resolve));
    expect(hadError).to.equal(true);
  });

  it("stops reading the sender while the receiver does not read", async function () {
    this.timeout(30_000);
    // A server that reads the first MiB, then stops: after that only the kernel buffers between
    // the proxy and it take bytes.
    const initial = 1024 * 1024;
    let received = 0;
    server = await listen((socket) =>
      socket.on("data", (c: Buffer) => {
        received += c.length;
        if (received >= initial) socket.pause();
      }),
    );
    proxy = await startThrottleProxy({ host: "127.0.0.1", port: portOf(server) }, FAST);
    const total = 64 * 1024 * 1024;
    const client = net.connect({ port: proxy.port, host: "127.0.0.1" });
    client.on("error", () => {});
    client.write(Buffer.alloc(total));
    // Nothing tells when the proxy stops, so wait until its count holds still for a second
    // (or it took everything). A slow machine can only make a proxy that soaks look bounded.
    let last = -1;
    let still = 0;
    while (still < 10 && proxy.stats.upBytes < total) {
      still = proxy.stats.upBytes === last ? still + 1 : 0;
      last = proxy.stats.upBytes;
      await new Promise((resolve) => setTimeout(resolve, 100));
    }
    // A proxy that forwards nothing would hold still too.
    expect(received, "bytes the server read").to.be.at.least(initial);
    // Socket buffers on loopback hold a few MB at most; the rest must wait at the sender.
    expect(proxy.stats.upBytes).to.be.below(total / 4);
    client.destroy();
  });

  it("stops delivering when it closes", async () => {
    server = await listen(() => {});
    const clock = sinon.useFakeTimers({ toFake: ["setTimeout", "clearTimeout"] });
    try {
      proxy = await startThrottleProxy({ host: "127.0.0.1", port: portOf(server) }, { ...FAST, rttMs: 60_000 });
      const client = net.connect({ port: proxy.port, host: "127.0.0.1" });
      client.on("error", () => {});
      client.write(Buffer.alloc(100));
      // The proxy has the bytes once it set a timer to deliver them. The deadline is real time
      // (performance is not faked) and ends before Mocha's timeout, so `finally` restores the clock.
      const deadline = performance.now() + 10_000;
      while (clock.countTimers() === 0) {
        if (performance.now() > deadline) throw new Error("the proxy set no delivery timer within 10 s");
        await new Promise((resolve) => setImmediate(resolve));
      }
      await proxy.close();
      proxy = null;
      expect(clock.countTimers(), "timers left after close").to.equal(0);
    } finally {
      clock.restore();
    }
  });

  it("closes an upstream socket that is still connecting before close resolves", async () => {
    server = await listen(() => {});
    proxy = await startThrottleProxy({ host: "127.0.0.1", port: portOf(server) }, FAST);
    const connect = net.connect;
    const stub = sinon.stub(net, "connect");
    try {
      // The proxy's connection handler calls connect; this test continues in the same turn of
      // the event loop, before the upstream socket can connect.
      const opened = new Promise<net.Socket>((resolve) => {
        stub.callsFake(((options: net.NetConnectOpts) => {
          const upstream = connect(options);
          resolve(upstream);
          return upstream;
        }) as typeof net.connect);
      });
      const client = connect({ port: proxy.port, host: "127.0.0.1" });
      client.on("error", () => {});
      const socket = await opened;
      expect(socket.connecting, "upstream still connecting").to.equal(true);
      let closed = false;
      socket.once("close", () => (closed = true));
      await proxy.close();
      proxy = null;
      expect(closed, "upstream closed when close resolves").to.equal(true);
    } finally {
      stub.restore();
    }
  });

  it("reads a profile list", () => {
    expect(parseProfiles(undefined, "loopback,wan", "X")).to.deep.equal(["loopback", "wan"]);
    expect(parseProfiles(" mobile , wan,mobile", "loopback", "X")).to.deep.equal(["mobile", "wan"]);
    expect(() => parseProfiles("lan", "loopback", "LINK_SCALE_PROFILES")).to.throw('LINK_SCALE_PROFILES: "lan" is not a profile');
    expect(() => parseProfiles("constructor", "loopback", "X")).to.throw('X: "constructor" is not a profile');
    expect(NET_PROFILES.wan).to.include({ rttMs: 285, upBytesPerS: 320_000, downBytesPerS: 640_000 });
  });
});
