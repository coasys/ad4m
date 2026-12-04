// Unit tests of proxy.mjs, the language model of the coasys-spaces suite. Runner: Node's built-in
// test runner.
//   node --test scripts/coasys-spaces-llm/proxy.test.mjs
// CI: beside scripts/coasys-spaces.test.sh. The model server is a local stand-in that records what
// it was asked; no test reaches a real one.

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import fs from "node:fs";
import http from "node:http";
import os from "node:os";
import path from "node:path";
import { after, describe, test } from "node:test";
import { fileURLToPath } from "node:url";

import { RECORD_COMMAND, normalize, keyOf, promote, readCache, serve } from "./proxy.mjs";

const PROXY = path.join(path.dirname(fileURLToPath(import.meta.url)), "proxy.mjs");
const MODEL = "test-model";

const roots = [];
const servers = [];
function tmp() {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), "coasys-spaces-llm-"));
  roots.push(dir);
  return dir;
}
after(() => {
  for (const server of servers) {
    server.closeAllConnections();
    server.close();
  }
  for (const root of roots) fs.rmSync(root, { recursive: true, force: true });
});

// One run's values: a new author, new record ids and new times each time.
function run(n) {
  return {
    did: `did:key:z6Mk${"abcdefgh"[n]}RunAuthor${n}`,
    first: `literal://record/${n}f000000-0000-4000-8000-000000000001`,
    // The two records of run 1 sort the other way round by id than those of run 0.
    second: `literal://record/${9 - n}a000000-0000-4000-8000-000000000002`,
    time: `2026-01-0${n + 1}T10:0${n}:00.${n}00Z`,
  };
}

function chat(r, line = "we should fix the roof", extra = {}) {
  const existing = [
    { id: r.first, title: "Fix the roof", class: "Task" },
    { id: r.second, title: "Paint the door", class: "Task" },
  ].sort((a, b) => (a.id < b.id ? -1 : 1));
  return {
    model: MODEL,
    messages: [
      { role: "system", content: "You extract tasks." },
      {
        role: "user",
        content: JSON.stringify({
          classes: [{ name: "Task", existing }],
          transcript: [{ speaker: "Ana", speakerDid: r.did, text: line, timestamp: r.time }],
        }),
      },
    ],
    ...extra,
  };
}

/** A model server whose answer names the record the prompt calls 'Fix the roof'. */
async function upstream({ stream = false, status = 200, split = false } = {}) {
  const asked = [];
  const server = http.createServer((req, res) => {
    let body = "";
    req.on("data", (c) => (body += c));
    req.on("end", () => {
      asked.push({ method: req.method, url: req.url, authorization: req.headers.authorization, body });
      if (req.method === "GET") {
        res.writeHead(200, { "content-type": "application/json" });
        return res.end(JSON.stringify({ data: [{ id: MODEL }] }));
      }
      const input = JSON.parse(JSON.parse(body).messages.at(-1).content);
      const id = input.classes[0].existing.find((e) => e.title === "Fix the roof").id;
      const answer = JSON.stringify({ update: id, by: input.transcript[0].speakerDid, nth: asked.length });
      if (stream) {
        res.writeHead(200, { "content-type": "text/event-stream" });
        const cut = split ? answer.indexOf("-4000-") : answer.length;
        for (const part of [answer.slice(0, cut), answer.slice(cut)].filter(Boolean)) {
          res.write(`data: ${JSON.stringify({ choices: [{ index: 0, delta: { content: part } }] })}\n\n`);
        }
        return res.end("data: [DONE]\n\n");
      }
      res.writeHead(status, { "content-type": "application/json" });
      res.end(JSON.stringify({ choices: [{ message: { role: "assistant", content: answer } }] }));
    });
  });
  servers.push(server);
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  return { url: `http://127.0.0.1:${server.address().port}/v1`, asked };
}

async function proxy(options) {
  const lines = [];
  const server = await serve({ model: MODEL, logDir: tmp(), log: (line) => lines.push(line), ...options });
  servers.push(server);
  return { url: `http://127.0.0.1:${server.address().port}/v1`, lines, logDir: options.logDir };
}

async function ask(url, body, headers = {}) {
  const res = await fetch(`${url}/chat/completions`, {
    method: "POST",
    headers: { "content-type": "application/json", ...headers },
    body: JSON.stringify(body),
  });
  return { status: res.status, contentType: res.headers.get("content-type"), text: await res.text() };
}

const content = (answer) => JSON.parse(JSON.parse(answer.text).choices[0].message.content);

async function recorded({ bodies = [chat(run(0))], ...server } = {}) {
  const model = await upstream(server);
  const cacheDir = tmp();
  const recorder = await proxy({ mode: "record", cacheDir, upstream: model.url });
  const answers = [];
  for (const body of bodies) answers.push(await ask(recorder.url, body, { authorization: "Bearer secret-key" }));
  return { cacheDir, model, answers, recorder };
}

describe("normalize", () => {
  test("two runs of one prompt give one key", () => {
    assert.equal(keyOf(normalize(chat(run(0))).request), keyOf(normalize(chat(run(1))).request));
  });

  test("no id or time of the run is left in the request", () => {
    const r = run(0);
    const text = JSON.stringify(normalize(chat(r)).request);
    for (const value of [r.did, r.first.split("/").at(-1), r.second.split("/").at(-1), r.time]) {
      assert.ok(!text.includes(value), `${value} is still in ${text}`);
    }
  });

  test("each placeholder stands for this run’s value", () => {
    const r = run(0);
    const { values } = normalize(chat(r));
    assert.deepEqual([...values.values()].sort(), [r.did, r.first.slice(-36), r.second.slice(-36), r.time].sort());
  });

  test("key order does not matter; words, model, tools and settings do", () => {
    const base = chat(run(0));
    const key = (body) => keyOf(normalize(body).request);
    assert.equal(key({ messages: base.messages, model: base.model }), key(base));
    assert.notEqual(key(chat(run(0), "we should sell the roof")), key(base));
    assert.notEqual(key({ ...base, model: "other" }), key(base));
    assert.notEqual(key({ ...base, tools: [{ type: "function", function: { name: "x" } }] }), key(base));
    assert.notEqual(key({ ...base, max_tokens: 5 }), key(base));
  });

  test("a line the looping microphone repeats gives the request of the line heard once", () => {
    const r = run(0);
    const heard = (...turns) => ({
      model: MODEL,
      messages: [
        {
          role: "user",
          content: JSON.stringify({
            transcript: turns.map(([speaker, text], i) => ({ speaker, text, timestamp: `2026-01-01T10:0${i}:00Z` })),
          }),
        },
      ],
    });
    const key = (body) => keyOf(normalize(body).request);
    const roof = [r.did, "fix the roof"];
    const door = [r.did, "paint the door"];
    assert.equal(key(heard(roof, roof, roof)), key(heard(roof)));
    assert.equal(key(heard(roof, door, roof, door)), key(heard(roof, door)));
    assert.notEqual(key(heard(roof, door)), key(heard(roof)));
    assert.notEqual(key(heard(roof, ["Ben", "fix the roof"])), key(heard(roof)));
  });

  test("two references to one record stay one placeholder, two records stay two", () => {
    const a = "aaaaaaaa-0000-4000-8000-000000000000";
    const b = "bbbbbbbb-0000-4000-8000-000000000000";
    const body = (x, y) => ({ model: MODEL, messages: [{ role: "user", content: `${x} ${y}` }] });
    assert.notEqual(keyOf(normalize(body(a, a)).request), keyOf(normalize(body(a, b)).request));
  });
});

describe("record and replay", () => {
  test("a replay in another run answers with that run’s ids, without a model server", async () => {
    const { cacheDir, model } = await recorded();
    const replay = await proxy({ mode: "replay", cacheDir });
    const other = run(1);
    const answer = await ask(replay.url, chat(other));
    assert.equal(answer.status, 200, answer.text);
    assert.deepEqual(content(answer), { update: other.first, by: other.did, nth: 1 });
    assert.equal(model.asked.length, 1);
  });

  test("the cache holds placeholders and no key of the model server", async () => {
    const { cacheDir, model } = await recorded();
    assert.equal(model.asked[0].authorization, "Bearer secret-key");
    const [file] = fs.readdirSync(cacheDir);
    const text = fs.readFileSync(path.join(cacheDir, file), "utf8");
    assert.ok(
      !text.includes("secret-key") && !text.includes(run(0).did) && !text.includes(run(0).first.slice(-36)),
      text,
    );
    assert.equal(file, `${keyOf(normalize(chat(run(0))).request)}.json`);
  });

  test("a request asked twice replays both responses in order, then the last one", async () => {
    const { cacheDir } = await recorded({ bodies: [chat(run(0)), chat(run(0))] });
    const replay = await proxy({ mode: "replay", cacheDir });
    const nth = [];
    for (let i = 0; i < 3; i++) nth.push(content(await ask(replay.url, chat(run(1)))).nth);
    assert.deepEqual(nth, [1, 2, 2]);
  });

  test("a stream replays as the same stream", async () => {
    const body = chat(run(0), undefined, { stream: true });
    const { cacheDir, answers } = await recorded({ bodies: [body], stream: true });
    const replay = await proxy({ mode: "replay", cacheDir });
    const answer = await ask(replay.url, body);
    assert.equal(answer.contentType, "text/event-stream");
    assert.equal(answer.text, answers[0].text);
  });

  test("a stream that splits an id is not recorded, and says so", async () => {
    const body = chat(run(0), undefined, { stream: true });
    const { cacheDir, recorder } = await recorded({ bodies: [body], stream: true, split: true });
    assert.equal(readCache(cacheDir).size, 0);
    assert.ok(
      recorder.lines.some((l) => l.includes("NOT RECORDED")),
      recorder.lines.join("\n"),
    );
  });

  test("a failed completion is passed on and not recorded", async () => {
    const { cacheDir, answers } = await recorded({ status: 503 });
    assert.equal(answers[0].status, 503);
    assert.equal(readCache(cacheDir).size, 0);
  });

  test("real mode forwards every call, the model list too, and keeps nothing", async () => {
    const model = await upstream();
    const real = await proxy({ mode: "real", upstream: model.url });
    assert.equal((await ask(real.url, chat(run(0)))).status, 200);
    assert.equal((await ask(real.url, chat(run(0)))).status, 200);
    const list = await (await fetch(`${real.url}/models`)).json();
    assert.deepEqual(list.data, [{ id: MODEL }]);
    assert.deepEqual(
      model.asked.map((a) => `${a.method} ${a.url}`),
      ["POST /v1/chat/completions", "POST /v1/chat/completions", "GET /v1/models"],
    );
  });

  test("an unreachable model server fails the call", async () => {
    const real = await proxy({ mode: "real", upstream: "http://127.0.0.1:1/v1" });
    const answer = await ask(real.url, chat(run(0)));
    assert.equal(answer.status, 502);
    assert.match(answer.text, /ECONNREFUSED/);
  });
});

describe("a miss in replay", () => {
  test("a changed prompt in the cache no longer answers for the request it replaced", async () => {
    const { cacheDir } = await recorded();
    const [file] = fs.readdirSync(cacheDir);
    const stored = fs.readFileSync(path.join(cacheDir, file), "utf8");
    fs.writeFileSync(path.join(cacheDir, file), stored.replace("You extract tasks.", "You extract events."));
    const replay = await proxy({ mode: "replay", cacheDir });
    const answer = await ask(replay.url, chat(run(1)));
    assert.equal(answer.status, 500);
    assert.match(answer.text, /You extract events/);
  });

  test("fails the call, and writes the request, the difference and the command", async () => {
    const { cacheDir, model } = await recorded();
    const logDir = tmp();
    const replay = await proxy({ mode: "replay", cacheDir, logDir, upstream: model.url });
    const answer = await ask(replay.url, chat(run(1), "we should sell the roof"));
    assert.equal(answer.status, 500);
    const [file] = fs.readdirSync(path.join(logDir, "misses"));
    const report = fs.readFileSync(path.join(logDir, "misses", file), "utf8");
    for (const part of [
      "sell the roof",
      "fix the roof",
      "differs at character",
      RECORD_COMMAND,
      "Normalized request",
    ]) {
      assert.ok(report.includes(part), `the report lacks '${part}':\n${report}`);
    }
    assert.ok(replay.lines.some((l) => l.startsWith("llm: MISS")));
    // The model server was named and still not asked.
    assert.equal(model.asked.length, 1);
  });

  test("a route that is not recorded is a miss too", async () => {
    const logDir = tmp();
    const replay = await proxy({ mode: "replay", cacheDir: tmp(), logDir });
    const res = await fetch(`${replay.url}/embeddings`, { method: "POST", body: "{}" });
    assert.equal(res.status, 404);
    assert.equal(fs.readdirSync(path.join(logDir, "misses")).length, 1);
  });

  test("the model list is answered, for the executor’s health check", async () => {
    const replay = await proxy({ mode: "replay", cacheDir: tmp() });
    const list = await (await fetch(`${replay.url}/models`)).json();
    assert.deepEqual(
      list.data.map((m) => m.id),
      [MODEL],
    );
  });
});

describe("the cache", () => {
  const entry = (dir, c) => fs.writeFileSync(path.join(dir, `${c.repeat(64)}.json`), '{"request":{},"responses":[]}');

  test("promote replaces the entries and leaves other files", () => {
    const from = tmp();
    const to = tmp();
    entry(from, "b");
    entry(to, "a");
    fs.writeFileSync(path.join(to, "README.md"), "kept");
    assert.equal(promote(from, to), 1);
    assert.deepEqual(fs.readdirSync(to).sort(), ["README.md", `${"b".repeat(64)}.json`]);
  });

  test("promote of an empty recording keeps the cache", () => {
    const to = tmp();
    entry(to, "a");
    assert.throws(() => promote(tmp(), to), /no recorded responses/);
    assert.equal(readCache(to).size, 1);
  });

  test("check fails on an empty cache and names the record command", () => {
    const dir = tmp();
    const empty = spawnSync(process.execPath, [PROXY, "check", "--cache", dir], { encoding: "utf8" });
    assert.equal(empty.status, 1);
    assert.ok(empty.stderr.includes(RECORD_COMMAND), empty.stderr);
    entry(dir, "a");
    assert.equal(spawnSync(process.execPath, [PROXY, "check", "--cache", dir]).status, 0);
  });
});
