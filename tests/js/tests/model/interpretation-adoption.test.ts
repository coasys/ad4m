/**
 * The per-kind adoption rule of `perspective.runInterpretation`, end to end.
 *
 * The rule is the `adoption` key of the JSON literal on the
 * `https://we.example/ns/records#annotations` link of a class's node shape:
 *   `ask` (default): the record is written and staged as an overlay,
 *   `auto`: the record is kept at once (no overlay) and names its run in an
 *           `ad4m://interp/adopted` link,
 *   `never`: the kind is not offered to the model and an item of it is dropped.
 *
 * The model is a scripted OpenAI-compatible server in this file, so no model
 * weights are needed. It answers one Task (ask), one Question (never) and one
 * Belief (auto), and records the prompts so the test can check the `never`
 * kind was not offered.
 *
 * Run standalone (from tests/js, with a built executor):
 *   pnpm ts-mocha -p tsconfig.json --timeout 120000 --exit \
 *     --require tests/model/hooks.ts tests/model/interpretation-adoption.test.ts
 */

import http from "http";
import { AddressInfo } from "net";
import { expect } from "chai";
import { Ad4mClient, Link, LinkQuery, Literal, PerspectiveProxy } from "@coasys/ad4m";
import { getSharedAgent } from "./hooks.js";
import { startAgent } from "../../helpers/index.js";
import { ExtBelief, ExtQuestion, ExtTask } from "./interpretation-models.js";

const ANNOTATIONS = "https://we.example/ns/records#annotations";
const ADOPTED = "ad4m://interp/adopted";
const MODEL = "scripted-interpreter";

const ANSWER = JSON.stringify([
  { class: "ExtTask", title: "Ship the parser" },
  { class: "ExtQuestion", title: "Why is CI red?" },
  { class: "ExtBelief", title: "Releases get calmer with a train" },
]);

interface Scripted {
  url: string;
  prompts: string[];
  close(): Promise<void>;
}

/** An OpenAI-shaped server that answers every chat completion with `ANSWER`. */
async function startScriptedModel(): Promise<Scripted> {
  const prompts: string[] = [];
  const server = http.createServer((request, res) => {
    const chunks: Buffer[] = [];
    request.on("data", (c) => chunks.push(c));
    request.on("end", () => {
      const path = (request.url ?? "").split("?")[0];
      res.setHeader("content-type", "application/json");
      if (request.method === "GET" && path === "/v1/models") {
        res.end(JSON.stringify({ object: "list", data: [{ id: MODEL, object: "model" }] }));
      } else if (request.method === "POST" && path === "/v1/chat/completions") {
        prompts.push(Buffer.concat(chunks).toString("utf8"));
        res.end(
          JSON.stringify({
            id: "chatcmpl-scripted",
            object: "chat.completion",
            created: 0,
            model: MODEL,
            choices: [{ index: 0, message: { role: "assistant", content: ANSWER }, finish_reason: "stop" }],
            usage: { prompt_tokens: 7, completion_tokens: 3, total_tokens: 10 },
          })
        );
      } else {
        res.writeHead(404);
        res.end(JSON.stringify({ error: { message: `no route ${path}` } }));
      }
    });
  });
  await new Promise<void>((resolve) => server.listen(0, "127.0.0.1", resolve));
  const { port } = server.address() as AddressInfo;
  return {
    url: `http://127.0.0.1:${port}`,
    prompts,
    close: () => new Promise((resolve) => server.close(() => resolve())),
  };
}

type Titled = { id: string; title: string };

async function instancesOf(p: PerspectiveProxy, model: { findAll(p: PerspectiveProxy): Promise<unknown[]> }) {
  return (await model.findAll(p)) as Titled[];
}

describe("perspective.runInterpretation adoption rule", function () {
  this.timeout(120_000);

  let ad4m: Ad4mClient;
  let stopAgent: (() => Promise<void>) | null = null;
  let upstream: Scripted;
  let endpointId: string;
  let p: PerspectiveProxy;

  before(async () => {
    const shared = getSharedAgent();
    if (shared) {
      ad4m = shared.client;
    } else {
      const agent = await startAgent("interpretation-adoption");
      ad4m = agent.client;
      stopAgent = agent.stop;
    }
    upstream = await startScriptedModel();
    const endpoint = await ad4m.ai.addEndpoint({
      name: "scripted-interpreter",
      kind: "OPEN_AI_COMPATIBLE",
      baseUrl: upstream.url,
    });
    endpointId = endpoint.id;
    const modelId = await ad4m.ai.addModel({
      name: "scripted-interpreter",
      modelType: "LLM",
      endpointId,
      remoteModel: MODEL,
    });
    await ad4m.ai.setDefaultModel("LLM", modelId);

    p = await ad4m.perspective.add("interpretation-adoption");
    for (const model of [ExtTask, ExtQuestion, ExtBelief]) await model.register(p);
    const rule = (model: { generateSHACL(): { shape: any } }, annotations: object) =>
      new Link({
        source: model.generateSHACL().shape.nodeShapeUri,
        predicate: ANNOTATIONS,
        target: Literal.from(annotations).toUrl(),
      });
    await p.addLinks([
      rule(ExtTask, { extractable: true }),
      rule(ExtQuestion, { adoption: "never", extractable: true }),
      rule(ExtBelief, { adoption: "auto", extractable: true }),
    ]);
  });

  after(async () => {
    if (p) await ad4m.perspective.remove(p.uuid);
    await ad4m.ai.removeEndpoint(endpointId, true);
    await upstream.close();
    if (stopAgent) await stopAgent();
  });

  it("stages `ask`, keeps `auto` with its run, and drops `never`", async () => {
    const bases = await p.runInterpretation(
      [{ speaker: "alice", text: "We should ship the parser. Why is CI red? Releases get calmer with a train." }],
      "soa://adoption/"
    );
    expect(bases).to.have.length(2);

    const prompt = upstream.prompts.join("\n");
    expect(prompt).to.include("ExtTask");
    expect(prompt).to.include("ExtBelief");
    expect(prompt, "the `never` kind is not offered to the model").to.not.include("ExtQuestion");

    expect(await instancesOf(p, ExtQuestion), "a `never` kind is not written").to.have.length(0);
    const tasks = await instancesOf(p, ExtTask);
    const beliefs = await instancesOf(p, ExtBelief);
    expect(tasks.map((t) => t.title)).to.deep.equal(["Ship the parser"]);
    expect(beliefs.map((b) => b.title)).to.deep.equal(["Releases get calmer with a train"]);

    const overlays = await p.interpretationOverlays();
    expect(
      overlays.map((o) => o.base),
      "only the `ask` record is staged for the user"
    ).to.deep.equal([tasks[0].id]);

    const adopted = await p.get(new LinkQuery({ source: beliefs[0].id, predicate: ADOPTED }));
    expect(adopted, "the `auto` record names the pass that wrote it").to.have.length(1);
    const runLinks = await p.get(new LinkQuery({ source: adopted[0].data.target }));
    expect(runLinks.length, "the run node it names exists").to.be.greaterThan(0);

    const askAdopted = await p.get(new LinkQuery({ source: tasks[0].id, predicate: ADOPTED }));
    expect(askAdopted, "the `ask` record is not adopted").to.have.length(0);
  });
});
