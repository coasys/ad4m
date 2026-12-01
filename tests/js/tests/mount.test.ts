import { expect } from "chai";
import { ChildProcess } from "node:child_process";
import { mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { Ad4mClient, LanguageMetaInput } from "@coasys/ad4m";
import { startExecutor, baseUrl, gracefulShutdown } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import path from "node:path";
import { fileURLToPath } from "node:url";

const __dirname = path.dirname(fileURLToPath(import.meta.url));

describe("Mount integration", () => {
  let ad4m: Ad4mClient;
  let executor: ChildProcess | null = null;
  let ports: number[] = [];
  let directory: string;

  before(async () => {
    const root = path.resolve(__dirname, "../tst-tmp");
    mkdirSync(root, { recursive: true });
    directory = mkdtempSync(path.join(root, "mount-"));
    const seed = path.join(directory, "seed.json");
    writeFileSync(seed, JSON.stringify({
      trustedAgents: [], knownLinkLanguages: [], directMessageLanguage: "",
      agentLanguage: "", perspectiveLanguage: "", neighbourhoodLanguage: "",
      languageLanguageBundle: readFileSync(path.resolve(__dirname,
        "../../../bootstrap-languages/local/language-language.js"), "utf8"),
    }));
    ports = await getFreePorts(3);
    registerPorts(ports);
    executor = await startExecutor(path.join(directory, "agent"), seed,
      ports[0], ports[1], ports[2], true, undefined, undefined, undefined, undefined,
      false, undefined, false, false, false);
    ad4m = new Ad4mClient(baseUrl(ports[0]));
    await ad4m.agent.generate("mount-test");
  });

  after(async () => {
    await gracefulShutdown(executor, "mount executor");
    deregisterPorts(ports);
    if (directory) rmSync(directory, { recursive: true, force: true });
  });

  describe("Mounted record provenance", () => {
    let language: string;
    const timestamp = "2026-11-20T10:00:00.000Z";
    const author = "mounttest://user/original";
    const interact = (name: string, params: unknown) => ad4m.expression.interact(
      `${language}://project`, { name, parametersStringified: JSON.stringify(params) },
    );

    before(async () => {
      const fixture = path.resolve(__dirname, "../../../rust-executor/src/languages/fixtures/mount_test_language.js");
      const published = await ad4m.languages.publish(fixture, new LanguageMetaInput("mount-test", "Mount provenance regression fixture"));
      language = published.address;
      await ad4m.languages.byAddress(language);
    });

    it("reports shape mismatch until an owner adopts the new version", async () => {
      await interact("setVersion", {version: "2"});
      const perspective = await ad4m.perspective.add("mount versions");
      try {
        await perspective.mount(language);
        expect((await perspective.mounts())[0].shapesBehind).to.equal(false);
        await interact("setVersion", {version: "3"});
        await perspective.syncMount(language);
        const behind = (await perspective.mounts())[0];
        expect(behind.shapesBehind).to.equal(true);
        expect(behind.shapesVersion).to.equal("2");
        await perspective.mount(language);
        expect((await perspective.mounts())[0].shapesBehind).to.equal(false);
        expect((await perspective.mounts())[0].shapesVersion).to.equal("3");
      } finally {
        await ad4m.perspective.remove(perspective.uuid);
        await interact("setVersion", {version: "2"});
      }
    });

    it("resyncs provenance-only changes and excludes mirrors from signed evidence queries", async () => {
      const perspective = await ad4m.perspective.add("mount evidence");
      try {
        await interact("setSnapshotFault", {extra: [
          {class: "MountThing", address: "evidence", data: {title: "evidence"}, author, timestamp},
        ]});
        await perspective.mount(language);
        const ordinary = await perspective.modelQuery("MountThing", "{}");
        expect(ordinary.instances).to.have.length(1);
        const signed = await perspective.modelQuery("MountThing", JSON.stringify({verificationPolicy: "signedOnly"}));
        expect(signed.instances).to.have.length(0);
        const updatedAuthor = "mounttest://user/updated";
        const updatedTime = "2026-11-21T10:00:00.000Z";
        await interact("setSnapshotFault", {extra: [
          {class: "MountThing", address: "evidence", data: {title: "evidence"}, author: updatedAuthor, timestamp: updatedTime},
        ]});
        const report = await perspective.syncMount(language);
        expect(report.added).to.equal(2);
        expect(report.removed).to.equal(2);
        for (const link of await perspective.get({source: `${language}://evidence`})) {
          expect(link.author).to.equal(updatedAuthor);
          expect(link.timestamp).to.equal(updatedTime);
          expect(link.proof.valid).not.to.equal(true);
        }
        const unchanged = await perspective.syncMount(language);
        expect([unchanged.added, unchanged.removed]).to.deep.equal([0, 0]);
      } finally {
        await ad4m.perspective.remove(perspective.uuid);
        await interact("setSnapshotFault", {});
      }
    });

    for (const empty of ["author", "timestamp"]) {
      it(`keeps a repeated snapshot address visible with an empty ${empty}`, async () => {
        await interact("setSnapshotFault", {});
        const perspective = await ad4m.perspective.add(`empty mount ${empty}`);
        try {
          await perspective.mount(language);
          await interact("setSnapshotFault", {
            extra: [
              { class: "MountThing", address: "t1", data: { title: "first" }, author, timestamp, [empty]: "" },
              { class: "MountThing", address: "t1", data: { title: "second" }, author, timestamp },
            ],
          });
          const report = await perspective.syncMount(language);
          expect(report.skipped).to.deep.equal([]);
          const result = await perspective.modelQuery("MountThing", JSON.stringify({ includeUnverified: false }));
          expect(result.instances).to.have.length(1);
          expect(result.instances[0].title).to.equal("second");
          const links = await perspective.get({ source: `${language}://t1` });
          expect(links).to.have.length(2);
          const flag = links.find(link => link.data.predicate === "rdf://type")!;
          expect(flag.author).to.equal(author);
          expect(flag.timestamp).to.equal(timestamp);
        } finally {
          await ad4m.perspective.remove(perspective.uuid);
          await interact("setSnapshotFault", {});
        }
      });
    }
  });

});
