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
    second: `literal://record/${n ? "0a" : "9a"}000000-0000-4000-8000-000000000002`,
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

  const key = (body) => keyOf(normalize(body).request);
  // The fixed texts of full(). Each has a time and a UUID of its own, as a literal that appears
  // once is the one a placeholder would hide.
  const FIXED = ["system prompt", "example", "tool description", "class hint", "flow hint", "title", "transcript text"];
  const asked = (input) => ({ model: MODEL, messages: [{ role: "user", content: JSON.stringify(input) }] });

  // An interpretation request with a value of the run in every field that may hold one, and fixed
  // text everywhere else. `changed` gives one fixed text another time or another UUID.
  function full(n, changed = {}) {
    const r = run(n);
    const fixed = (name) => {
      const i = FIXED.indexOf(name) + 1;
      const day = changed.time === name ? "04" : "03";
      const uuid = changed.uuid === name ? "b" : "a";
      return `${name}: 2026-${day}-0${i}T09:00:00Z, record ${i}${uuid}000000-0000-4000-8000-000000000000`;
    };
    const existing = {
      id: r.first,
      title: fixed("title"),
      class: "Task",
      properties: { raisedBy: r.did, when: r.time },
    };
    const flow = {
      instance: r.first,
      subject: r.second,
      hint: fixed("flow hint"),
      tokens: { "$flow.base": r.second, "$flow.instance": r.first },
    };
    const input = {
      classes: [{ name: "Task", hint: fixed("class hint"), existing: [existing] }],
      transcript: [{ speaker: r.did, speakerDid: r.did, text: fixed("transcript text"), timestamp: r.time }],
      active_flows: [flow],
    };
    return {
      model: MODEL,
      tools: [{ type: "function", function: { name: "read", description: fixed("tool description") } }],
      messages: [
        { role: "system", content: fixed("system prompt") },
        { role: "user", content: JSON.stringify({ transcript: [{ speaker: "A", timestamp: fixed("example") }] }) },
        { role: "assistant", content: "[]" },
        { role: "user", content: JSON.stringify(input) },
      ],
    };
  }

  test("every field that holds a value of the run may differ and give one key", () => {
    assert.equal(key(full(0)), key(full(1)));
  });

  test("a time or a UUID changed in fixed text changes the key", () => {
    for (const name of FIXED) {
      for (const kind of ["time", "uuid"]) {
        assert.notEqual(key(full(0, { [kind]: name })), key(full(0)), `a changed ${kind} in the ${name} kept the key`);
      }
    }
  });

  test("a repeated transcript turn changes the key", () => {
    const turn = { speaker: "Ana", text: "fix the roof", timestamp: run(0).time };
    assert.notEqual(key(asked({ transcript: [turn, turn] })), key(asked({ transcript: [turn] })));
  });

  test("existing records are ordered by what they say, not by this run’s values", () => {
    // The ids and the DIDs of the two runs sort the two records opposite ways.
    const input = (ids, dids) => ({
      classes: [
        {
          existing: [
            { id: ids[0], title: "Roof", properties: { raisedBy: dids[0], status: "done" } },
            { id: ids[1], title: "Roof", properties: { raisedBy: dids[1], status: "todo" } },
          ].sort((a, b) => (a.id < b.id ? -1 : 1)),
        },
      ],
    });
    const [x, y] = [run(0), run(1)];
    assert.equal(
      key(asked(input([x.first, x.second], [x.did, y.did]))),
      key(asked(input([y.first, y.second], [y.did, x.did]))),
    );
  });

  test("two references to one DID stay one placeholder, two DIDs stay two", () => {
    const body = (x, y) => asked({ transcript: [{ speaker: x }, { speaker: y }] });
    const [a, b] = [run(0).did, run(1).did];
    assert.notEqual(key(body(a, a)), key(body(a, b)));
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

  // A model server that holds each completion until the test answers it.
  async function holding() {
    const waiting = [];
    let arrived = () => {};
    const server = http.createServer((req, res) => {
      req.resume();
      req.on("end", () => {
        waiting.push((status, said) => {
          res.writeHead(status, { "content-type": "application/json" });
          res.end(JSON.stringify({ choices: [{ message: { role: "assistant", content: JSON.stringify(said) } }] }));
        });
        arrived();
      });
    });
    servers.push(server);
    await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
    const next = () => new Promise((resolve) => (arrived = resolve));
    return { url: `http://127.0.0.1:${server.address().port}/v1`, waiting, next };
  }

  // Two identical requests in flight at once; the second is answered first.
  async function overtaken(firstStatus) {
    const model = await holding();
    const cacheDir = tmp();
    const logDir = tmp();
    const recorder = await proxy({ mode: "record", cacheDir, logDir, upstream: model.url });
    const calls = [];
    for (let i = 0; i < 2; i++) {
      const arrived = model.next();
      calls.push(ask(recorder.url, chat(run(0))));
      await arrived;
    }
    model.waiting[1](200, "second");
    await calls[1];
    const whileFirstPending = readCache(cacheDir).size;
    model.waiting[0](firstStatus, "first");
    await calls[0];
    return { cacheDir, logDir, whileFirstPending };
  }

  test("identical requests answered in reverse order are recorded in the order they came", async () => {
    const { cacheDir, whileFirstPending } = await overtaken(200);
    assert.equal(whileFirstPending, 0);
    const replay = await proxy({ mode: "replay", cacheDir });
    const said = [];
    for (let i = 0; i < 2; i++) said.push(content(await ask(replay.url, chat(run(1)))));
    assert.deepEqual(said, ["first", "second"]);
  });

  test("when the earlier of two identical requests fails, the later is not recorded in its place", async () => {
    const { cacheDir, logDir } = await overtaken(503);
    assert.equal(readCache(cacheDir).size, 0);
    assert.equal(fs.readdirSync(path.join(logDir, "misses")).length, 1);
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

  test("a failed completion is passed on, not recorded, and fails the run", async () => {
    const logDir = tmp();
    const model = await upstream({ status: 503 });
    const cacheDir = tmp();
    const recorder = await proxy({ mode: "record", cacheDir, logDir, upstream: model.url });
    assert.equal((await ask(recorder.url, chat(run(0)))).status, 503);
    assert.equal(readCache(cacheDir).size, 0);
    assert.equal(fs.readdirSync(path.join(logDir, "misses")).length, 1);
  });

  test("a record call that reaches no model server fails the run", async () => {
    const logDir = tmp();
    const recorder = await proxy({ mode: "record", cacheDir: tmp(), logDir, upstream: "http://127.0.0.1:1/v1" });
    assert.equal((await ask(recorder.url, chat(run(0)))).status, 502);
    assert.equal(fs.readdirSync(path.join(logDir, "misses")).length, 1);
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
  // An entry whose request, and so whose key, is its own.
  const entry = (dir, c) => {
    const file = `${keyOf({ c })}.json`;
    fs.writeFileSync(path.join(dir, file), JSON.stringify({ request: { c }, responses: [] }));
    return file;
  };

  // A cache of one entry and a note, beside nothing else.
  const cache = () => {
    const root = tmp();
    const to = path.join(root, "cache");
    fs.mkdirSync(to);
    fs.writeFileSync(path.join(to, "README.md"), "kept");
    return { root, to, old: entry(to, "a") };
  };

  test("promote replaces the entries and leaves other files", () => {
    const from = tmp();
    const { root, to } = cache();
    const recorded = entry(from, "b");
    assert.equal(promote(from, to), 1);
    assert.deepEqual(fs.readdirSync(to).sort(), ["README.md", recorded].sort());
    assert.deepEqual(fs.readdirSync(root), ["cache"]);
  });

  test("promote of a recording with a broken entry keeps the cache", () => {
    // Not JSON; and an entry that holds the request of another file, so one response is lost.
    for (const broken of ['{"request":', JSON.stringify({ request: { c: "b" }, responses: [] })]) {
      const from = tmp();
      const { root, to, old } = cache();
      entry(from, "b");
      fs.writeFileSync(path.join(from, `${"f".repeat(64)}.json`), broken);
      assert.throws(() => promote(from, to), /the cache is unchanged/);
      assert.deepEqual(fs.readdirSync(to).sort(), ["README.md", old].sort());
      assert.deepEqual(fs.readdirSync(root), ["cache"]);
    }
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
