#!/usr/bin/env node
// The language model of the coasys-spaces suite, as scripts/coasys-spaces.sh runs it: a small
// OpenAI-compatible server in front of the executor, in one of three modes.
//
//   replay  answers from the recorded responses in the cache. No model server. A request the
//           cache does not hold fails (HTTP 500) and is written to <log>/misses/; it is never
//           sent anywhere else.
//   real    forwards to the model server (--upstream) and keeps nothing.
//   record  forwards to the model server and writes each answered request and its response to
//           the cache dir.
//
//   proxy.mjs serve   --mode M --model ID --log DIR [--cache DIR] [--upstream URL] [--port-file F]
//   proxy.mjs promote --from DIR --to DIR     replace a cache with a finished recording
//   proxy.mjs check   --cache DIR             fail unless the cache holds a recording
//
// A request is found by the SHA-256 of its normalized body. Every run of the suite makes new
// agents and records, so the ids and times in a prompt differ from run to run: normalize()
// replaces each with a placeholder numbered by first appearance, and the response is stored with
// the same placeholders. In replay they are filled with this run's values, so a response that
// names a record names this run's record. Two more things differ between runs and are removed from
// the request only: the order of the prompt's `existing` records, and how often a transcript line
// is repeated.

import { createHash } from "node:crypto";
import fs from "node:fs";
import http from "node:http";
import https from "node:https";
import path from "node:path";
import { pathToFileURL } from "node:url";

// ── Normalization ────────────────────────────────────────────────────────────────────────

// What differs between two runs of the suite, in the order it is matched: a DID or a URI can
// hold a UUID, so the longer forms come first.
const VOLATILE = [
  ["did", /did:[a-z0-9]+:[A-Za-z0-9._:%-]*[A-Za-z0-9_%-]/],
  ["time", /\d{4}-\d{2}-\d{2}T\d{2}:\d{2}(?::\d{2}(?:\.\d+)?)?(?:Z|[+-]\d{2}:?\d{2})?/],
  ["uuid", /[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}/],
];
const VOLATILE_RE = new RegExp(VOLATILE.map(([kind, re]) => `(?<${kind}>${re.source})`).join("|"), "g");
const PLACEHOLDER_RE = /⟨(?:did|time|uuid):\d+⟩/g;

/** `value` with object keys sorted, so that the key order of a body does not change its hash. */
export function canonical(value) {
  if (Array.isArray(value)) return value.map(canonical);
  if (value && typeof value === "object") {
    return Object.fromEntries(
      Object.keys(value)
        .sort()
        .map((k) => [k, canonical(value[k])]),
    );
  }
  return value;
}

// An interpretation prompt is a JSON document inside a message. Its `existing` arrays list the
// records already stored, ordered by their ids, which are new each run: order them by what they
// say instead, so the same records give the same prompt.
function orderExisting(value) {
  if (Array.isArray(value)) return value.map(orderExisting);
  if (!value || typeof value !== "object") return value;
  const out = {};
  for (const [key, child] of Object.entries(value)) {
    if (key === "existing" && Array.isArray(child)) {
      const said = (entry) => JSON.stringify(canonical(entry)).replace(VOLATILE_RE, "");
      out[key] = child
        .map(orderExisting)
        .map((entry) => [said(entry), entry])
        .sort((a, b) => (a[0] < b[0] ? -1 : a[0] > b[0] ? 1 : 0))
        .map(([, entry]) => entry);
    } else {
      out[key] = orderExisting(child);
    }
  }
  return out;
}

// The suite's fake microphone plays its recording in a loop and the suite stops it only once the
// words have landed, so how often a line is in the `transcript` depends on timing: keep the first
// of the turns that differ in their time alone.
function withoutRepeats(document) {
  if (!Array.isArray(document?.transcript)) return document;
  const heard = new Set();
  const transcript = document.transcript.filter((turn) => {
    const { timestamp, ...said } = turn ?? {};
    const key = JSON.stringify(canonical(said));
    if (heard.has(key)) return false;
    heard.add(key);
    return true;
  });
  return { ...document, transcript };
}

function normalizeContent(content) {
  if (typeof content !== "string" || !content.startsWith("{")) return content;
  let parsed;
  try {
    parsed = JSON.parse(content);
  } catch {
    return content;
  }
  return JSON.stringify(orderExisting(withoutRepeats(parsed)));
}

/**
 * A chat request as it is stored and hashed: `request` is the normalized body, `values` maps each
 * placeholder to the value it stands for in this request.
 */
export function normalize(body) {
  const ordered = {
    ...body,
    messages: (body.messages ?? []).map((m) => ({ ...m, content: normalizeContent(m.content) })),
  };
  const values = new Map();
  const placeholders = new Map();
  const counts = {};
  const replace = (text) =>
    text.replace(VOLATILE_RE, (match, ...rest) => {
      let placeholder = placeholders.get(match);
      if (!placeholder) {
        const groups = rest.at(-1);
        const kind = VOLATILE.find(([name]) => groups[name] !== undefined)[0];
        counts[kind] = (counts[kind] ?? 0) + 1;
        placeholder = `⟨${kind}:${counts[kind]}⟩`;
        placeholders.set(match, placeholder);
        values.set(placeholder, match);
      }
      return placeholder;
    });
  const walk = (value) => {
    if (typeof value === "string") return replace(value);
    if (Array.isArray(value)) return value.map(walk);
    if (value && typeof value === "object") {
      return Object.fromEntries(Object.entries(value).map(([k, v]) => [k, walk(v)]));
    }
    return value;
  };
  return { request: walk(canonical(ordered)), values };
}

export function keyOf(request) {
  return createHash("sha256").update(JSON.stringify(request)).digest("hex");
}

/** A response's text with this request's values replaced by their placeholders. */
export function templated(text, values) {
  // The longest value first: one value may be the start of another.
  let out = text;
  for (const [placeholder, value] of [...values].sort((a, b) => b[1].length - a[1].length)) {
    out = out.replaceAll(value, placeholder);
  }
  return out;
}

/** A stored response's text with this run's values in place of the placeholders. */
export function filled(text, values) {
  return text.replace(PLACEHOLDER_RE, (placeholder) => {
    const value = values.get(placeholder);
    if (value === undefined) throw new Error(`the recorded response names ${placeholder}, which this request lacks`);
    return value;
  });
}

// The text a client assembles from a server-sent stream: content, reasoning and tool arguments.
function streamedText(sse) {
  const parts = {};
  for (const line of sse.split("\n")) {
    if (!line.startsWith("data:") || line.includes("[DONE]")) continue;
    let chunk;
    try {
      chunk = JSON.parse(line.slice(5));
    } catch {
      continue;
    }
    for (const choice of chunk.choices ?? []) {
      const delta = choice.delta ?? {};
      for (const field of ["content", "reasoning_content", "reasoning"]) {
        if (typeof delta[field] === "string") parts[field] = (parts[field] ?? "") + delta[field];
      }
      for (const call of delta.tool_calls ?? []) {
        const field = `tool:${choice.index ?? 0}:${call.index ?? 0}`;
        parts[field] = (parts[field] ?? "") + (call.function?.arguments ?? "");
      }
    }
  }
  return Object.values(parts);
}

// ── The cache ────────────────────────────────────────────────────────────────────────────

const ENTRY_RE = /^[0-9a-f]{64}\.json$/;

/**
 * The recorded entries of a cache dir, by the key of the request each one holds: what a reader sees
 * in a file is what is matched, and an edited request no longer answers for the old one.
 */
export function readCache(dir) {
  const entries = new Map();
  if (!fs.existsSync(dir)) return entries;
  for (const file of fs.readdirSync(dir).filter((f) => ENTRY_RE.test(f))) {
    const entry = JSON.parse(fs.readFileSync(path.join(dir, file), "utf8"));
    entries.set(keyOf(entry.request), entry);
  }
  return entries;
}

/**
 * Replaces the entries of the cache at `to` with those of the recording at `from`. Only entry files
 * are removed. An empty recording is refused, so a run that asked the model nothing keeps the cache.
 */
export function promote(from, to) {
  const recorded = fs.existsSync(from) ? fs.readdirSync(from).filter((f) => ENTRY_RE.test(f)) : [];
  if (!recorded.length) throw new Error(`no recorded responses in ${from}; the cache is unchanged`);
  fs.mkdirSync(to, { recursive: true });
  for (const file of fs.readdirSync(to).filter((f) => ENTRY_RE.test(f))) fs.unlinkSync(path.join(to, file));
  for (const file of recorded) fs.copyFileSync(path.join(from, file), path.join(to, file));
  return recorded.length;
}

/** Where `request` and the closest recorded one first differ, to say what a miss changed. */
function closest(request, entries) {
  const mine = JSON.stringify(request);
  let best = null;
  for (const [key, entry] of entries) {
    const theirs = JSON.stringify(entry.request);
    let at = 0;
    while (at < mine.length && mine[at] === theirs[at]) at++;
    // The shared tail tells apart entries that share only the system prompt and the examples.
    let tail = 0;
    while (tail < mine.length - at && tail < theirs.length - at && mine.at(-1 - tail) === theirs.at(-1 - tail)) tail++;
    if (!best || at + tail > best.score) {
      const from = Math.max(0, at - 80);
      best = {
        score: at + tail,
        text: `closest recorded request ${key.slice(0, 12)} differs at character ${at}:\n  recorded: …${theirs.slice(from, at + 200)}…\n  this run: …${mine.slice(from, at + 200)}…`,
      };
    }
  }
  return best?.text ?? "the cache holds no requests";
}

// ── The server ───────────────────────────────────────────────────────────────────────────

export const RECORD_COMMAND =
  "COASYS_SPACES_LLM=record COASYS_SPACES_LLM_BASE_URL=<model server>/v1 bash scripts/coasys-spaces.sh all";

function readBody(req) {
  return new Promise((resolve, reject) => {
    const chunks = [];
    req.on("data", (c) => chunks.push(c));
    req.on("end", () => resolve(Buffer.concat(chunks).toString("utf8")));
    req.on("error", reject);
  });
}

// Not fetch: it gives up on a response that takes over five minutes to start, and a queued
// completion can. The bound on a call is the executor's, which closes its connection.
function forward(upstream, req, res, body) {
  // `upstream` ends in /v1, as the request path starts.
  const url = new URL(upstream.replace(/\/+$/, "").replace(/\/v1$/, "") + req.url);
  const headers = { "content-type": "application/json" };
  if (req.headers.authorization) headers.authorization = req.headers.authorization;
  if (body) headers["content-length"] = Buffer.byteLength(body);
  return new Promise((resolve, reject) => {
    const call = (url.protocol === "https:" ? https : http).request(url, { method: req.method, headers }, (answer) => {
      const chunks = [];
      const contentType = answer.headers["content-type"] ?? "application/json";
      res.writeHead(answer.statusCode, { "content-type": contentType });
      answer.on("data", (c) => {
        chunks.push(c);
        res.write(c);
      });
      answer.on("end", () =>
        resolve({ status: answer.statusCode, contentType, text: Buffer.concat(chunks).toString("utf8") }),
      );
      answer.on("error", reject);
    });
    call.on("error", reject);
    res.on("close", () => {
      if (!res.writableFinished) call.destroy(new Error("the executor closed the request"));
    });
    call.end(body || undefined);
  });
}

function send(res, status, contentType, text) {
  res.writeHead(status, { "content-type": contentType });
  res.end(text);
}

const sendError = (res, status, message) =>
  send(res, status, "application/json", JSON.stringify({ error: { message, type: "coasys_spaces_llm" } }));

function usageOf(text) {
  const found = /"prompt_tokens":\s*(\d+)/.exec(text);
  const out = /"completion_tokens":\s*(\d+)/.exec(text);
  return `prompt ${found?.[1] ?? "?"} tokens, completion ${out?.[1] ?? "?"} tokens`;
}

/**
 * The proxy's request handler. `log` takes one line per call. A request body is logged as it came
 * to <logDir>/requests/, to compare the requests of two runs.
 */
export function handler({ mode, model, cacheDir, upstream, logDir, log = console.log }) {
  if (!["replay", "real", "record"].includes(mode)) throw new Error(`unknown mode '${mode}'`);
  if (mode !== "replay" && !upstream) throw new Error(`mode ${mode} needs --upstream`);
  if (mode !== "real" && !cacheDir) throw new Error(`mode ${mode} needs --cache`);
  const entries = mode === "replay" ? readCache(cacheDir) : new Map();
  // How often each key has been asked: a key recorded twice replays its two responses in order.
  const asked = new Map();
  let calls = 0;
  for (const dir of ["requests", "misses"]) fs.mkdirSync(path.join(logDir, dir), { recursive: true });
  if (mode === "record") fs.mkdirSync(cacheDir, { recursive: true });

  return async (req, res) => {
    const started = Date.now();
    const body = await readBody(req);
    const route = new URL(req.url, "http://proxy").pathname;

    if (mode === "replay" && req.method === "GET" && route === "/v1/models") {
      // The executor's health check of the endpoint.
      return send(
        res,
        200,
        "application/json",
        JSON.stringify({ object: "list", data: [{ id: model, object: "model" }] }),
      );
    }
    const chat = req.method === "POST" && route === "/v1/chat/completions";
    if (!chat) {
      if (mode !== "replay") {
        await forward(upstream, req, res, body);
        return void res.end();
      }
      const message = `replay has no recording of ${req.method} ${route}: only chat completions are recorded`;
      fs.writeFileSync(path.join(logDir, "misses", `${Date.now()}-route.txt`), `${message}\n`);
      log(`llm: MISS ${message}`);
      return sendError(res, 404, message);
    }

    const number = String(++calls).padStart(3, "0");
    const parsed = JSON.parse(body);
    fs.writeFileSync(path.join(logDir, "requests", `${number}.json`), `${JSON.stringify(parsed, null, 2)}\n`);
    const { request, values } = normalize(parsed);
    const key = keyOf(request);
    const nth = asked.get(key) ?? 0;
    asked.set(key, nth + 1);
    const name = `call ${number} ${key.slice(0, 12)}`;

    if (mode === "replay") {
      const entry = entries.get(key);
      if (!entry) {
        const report = [
          `No recorded response for this request (key ${key}) in ${cacheDir}.`,
          closest(request, entries),
          `The prompt, the model or its settings changed, or the run reached a state no recording reached.`,
          `Record again with the real model: ${RECORD_COMMAND}`,
          `Normalized request:`,
          JSON.stringify(request, null, 2),
        ].join("\n");
        fs.writeFileSync(path.join(logDir, "misses", `${number}-${key}.txt`), `${report}\n`);
        log(`llm: MISS ${name}\n${report}`);
        return sendError(res, 500, report);
      }
      // Past the last recorded response, a repeat gets the last one again.
      const recorded = entry.responses[Math.min(nth, entry.responses.length - 1)];
      let text;
      try {
        text = filled(recorded.body, values);
      } catch (error) {
        fs.writeFileSync(path.join(logDir, "misses", `${number}-${key}.txt`), `${error.message}\n`);
        log(`llm: MISS ${name} ${error.message}`);
        return sendError(res, 500, error.message);
      }
      log(`llm: replay ${name}: ${usageOf(text)}`);
      return send(res, 200, recorded.contentType, text);
    }

    const answer = await forward(upstream, req, res, body);
    const seconds = ((Date.now() - started) / 1000).toFixed(1);
    log(`llm: ${mode} ${name}: HTTP ${answer.status} after ${seconds} s, ${usageOf(answer.text)}`);
    if (mode === "record" && answer.status === 200) {
      const stored = templated(answer.text, values);
      // A stream may cut an id in two, where it cannot be replaced: such a recording would
      // replay another run's id.
      const split = streamedText(stored).some((joined) => [...values.values()].some((v) => joined.includes(v)));
      if (split) {
        fs.writeFileSync(
          path.join(logDir, "misses", `${number}-${key}.txt`),
          "a streamed response splits an id across chunks\n",
        );
        log(`llm: NOT RECORDED ${name}: the stream splits an id across chunks`);
      } else {
        const file = path.join(cacheDir, `${key}.json`);
        const entry =
          nth && fs.existsSync(file) ? JSON.parse(fs.readFileSync(file, "utf8")) : { request, responses: [] };
        entry.responses.push({ contentType: answer.contentType, body: stored });
        fs.writeFileSync(file, `${JSON.stringify(entry, null, 1)}\n`);
      }
    }
    res.end();
  };
}

/** Starts the proxy on a free loopback port. Resolves with the server. */
export function serve(options) {
  const handle = handler(options);
  const server = http.createServer((req, res) => {
    handle(req, res).catch((error) => {
      (options.log ?? console.log)(`llm: ERROR ${req.method} ${req.url}: ${error.message}`);
      if (res.headersSent) res.destroy();
      else sendError(res, 502, error.message);
    });
  });
  server.requestTimeout = 0;
  return new Promise((resolve) => server.listen(0, "127.0.0.1", () => resolve(server)));
}

function flags(argv) {
  const out = {};
  for (let i = 0; i < argv.length; i += 2) {
    if (!argv[i].startsWith("--") || argv[i + 1] === undefined) throw new Error(`bad argument '${argv[i]}'`);
    out[argv[i].slice(2)] = argv[i + 1];
  }
  return out;
}

async function main([command, ...rest]) {
  const f = flags(rest);
  if (command === "serve") {
    const server = await serve({
      mode: f.mode,
      model: f.model,
      cacheDir: f.cache,
      upstream: f.upstream,
      logDir: f.log,
    });
    const { port } = server.address();
    // Written whole: the reader polls for the file.
    if (f["port-file"]) {
      fs.writeFileSync(`${f["port-file"]}.tmp`, `${port}\n`);
      fs.renameSync(`${f["port-file"]}.tmp`, f["port-file"]);
    }
    console.log(`llm: ${f.mode} on http://127.0.0.1:${port}/v1`);
  } else if (command === "promote") {
    console.log(`llm: wrote ${promote(f.from, f.to)} recorded requests to ${f.to}`);
  } else if (command === "check") {
    const count = readCache(f.cache).size;
    if (!count)
      throw new Error(`no recorded responses in ${f.cache}. Record them with the real model: ${RECORD_COMMAND}`);
    console.log(`llm: ${count} recorded requests in ${f.cache}`);
  } else {
    throw new Error("usage: proxy.mjs serve|promote|check");
  }
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  main(process.argv.slice(2)).catch((error) => {
    console.error(`llm: ERROR: ${error.message}`);
    process.exit(1);
  });
}
