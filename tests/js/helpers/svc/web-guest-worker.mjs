// One web executor of a guest-load run (helpers/svc/guest-load.ts): the wasm core of
// web-executor/pkg/node in its own worker thread, so that N guests are N cores with N separate
// wasm memories. Plain JS: a worker thread loads it without a TypeScript step.
//
// It records every outside target the core reaches: `fetch`, `WebSocket`, `net` sockets and
// DNS lookups are wrapped before the glue loads. The parent sends `{op, id, ...}` messages and
// gets `{id, result}` or `{id, error}` back.

import { parentPort, workerData } from "node:worker_threads";
import { createRequire } from "node:module";
import net from "node:net";
import dns from "node:dns";

const targets = [];
const note = (kind, target) => targets.push({ kind, target: String(target) });

const realFetch = globalThis.fetch;
if (realFetch) {
  globalThis.fetch = (input, init) => {
    note("fetch", typeof input === "string" ? input : input?.url ?? input);
    return realFetch(input, init);
  };
}
const RealWebSocket = globalThis.WebSocket;
if (RealWebSocket) {
  globalThis.WebSocket = class extends RealWebSocket {
    constructor(url, ...rest) {
      note("websocket", url);
      super(url, ...rest);
    }
  };
}
const realConnect = net.Socket.prototype.connect;
net.Socket.prototype.connect = function (...args) {
  const first = args[0];
  note("socket", typeof first === "object" && first !== null ? `${first.host ?? first.path ?? ""}:${first.port ?? ""}` : args.join(":"));
  return realConnect.apply(this, args);
};
const realLookup = dns.lookup;
dns.lookup = function (hostname, ...rest) {
  note("dns", hostname);
  return realLookup.call(this, hostname, ...rest);
};

const core = createRequire(import.meta.url)(workerData.glue);
let nextId = 0;
let events = 0;

async function rpc(type, params) {
  const id = `g${++nextId}`;
  const reply = JSON.parse(await core.dispatch(JSON.stringify({ id, type, params })));
  if (reply.error) throw new Error(`${reply.error.code} ${reply.error.message}`);
  return reply.result;
}

const ops = {
  async boot() {
    core.boot("{}", "error");
    core.on_event(() => {
      events++;
    });
    const agent = await rpc("agent.generate", { passphrase: "guest-passphrase" });
    const perspective = await rpc("perspective.create", { name: `guest ${workerData.index}` });
    return { did: agent.did, uuid: perspective.uuid };
  },
  /** Writes `count` links and reads them back: the guest's own local work. */
  async work({ uuid, count }) {
    const t0 = performance.now();
    for (let i = 0; i < count; i++) {
      await rpc("perspective.addLink", {
        uuid,
        link: { source: `guest://${workerData.index}`, predicate: "guest://has", target: `literal://string:${i}` },
      });
    }
    const links = await rpc("perspective.queryLinks", { uuid, query: { source: `guest://${workerData.index}` } });
    return { links: links.length, ms: performance.now() - t0 };
  },
  /** What the guest gets when it asks to join a neighbourhood or publish a language. */
  async tryJoin({ url, serverUrl }) {
    const out = {};
    try {
      out.join = { ok: true, result: await rpc("neighbourhood.join", { url }) };
    } catch (e) {
      out.join = { ok: false, error: String(e.message).slice(0, 300) };
    }
    try {
      out.template = {
        ok: true,
        result: await rpc("language.applyTemplate", {
          sourceLanguageHash: "none",
          templateData: JSON.stringify({ SERVER_URL: serverUrl, UID: "guest-probe", name: "guest" }),
        }),
      };
    } catch (e) {
      out.template = { ok: false, error: String(e.message).slice(0, 300) };
    }
    return out;
  },
  report() {
    return { targets, events, rssMib: process.memoryUsage().rss / 1048576 };
  },
};

parentPort.on("message", async ({ op, id, ...args }) => {
  try {
    parentPort.postMessage({ id, result: await ops[op](args) });
  } catch (e) {
    parentPort.postMessage({ id, error: String(e?.message ?? e) });
  }
});
parentPort.postMessage({ id: "ready", result: true });
