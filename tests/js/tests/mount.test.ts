import { expect } from "chai";
import { ChildProcess } from "node:child_process";
import { existsSync, mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { Ad4mClient, LanguageMetaInput, Perspective } from "@coasys/ad4m";
import { startExecutor, baseUrl, gracefulShutdown } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import { TenantFactory } from "../helpers/tenants";
import path from "node:path";
import { languageAddress } from "../utils/sharedStores";
import { fileURLToPath } from "node:url";

const __dirname = path.dirname(fileURLToPath(import.meta.url));

/**
 * The tests that need a second user mint a tenant of this executor: a host has no email and
 * password sign-up, so the person joins with a key of their key log (`helpers/tenants.ts`).
 * Join and key login reach the identity store through the agent language, so this suite seeds
 * the centralized one and points it at the factory's local identity store. Needs
 * `pnpm run prepare-test-local` first (it publishes the centralized agent language and writes
 * its address to scripts/centralized-agent-language-hash).
 */
describe("Mount integration", function () {
  // Minting a tenant starts the person's own executor; the suite's 120 s default is per test.
  this.timeout(600_000);

  let ad4m: Ad4mClient;
  let executor: ChildProcess | null = null;
  let tenants: TenantFactory | null = null;
  let ports: number[] = [];
  let directory: string;
  const credential = "mount-test-admin";

  before(async () => {
    const root = path.resolve(__dirname, "../tst-tmp");
    mkdirSync(root, { recursive: true });
    directory = mkdtempSync(path.join(root, "mount-"));
    const seed = path.join(directory, "seed.json");
    const neighbourhoodBundle = readFileSync(path.resolve(__dirname,
      "../../../bootstrap-languages/local/neighbourhood-language.js"), "utf8");
    // The seed names this bundle by its legacy address. `publish` assigns a
    // different address, and with the shared store off nothing else can serve
    // the legacy one, so the bundle has to be on disk before startup.
    // Shared stores stay off: this file publishes the same link-language
    // bundle the suite already published, and a shared store would replace
    // that meta (including possibleTemplateParams) for every later test.
    const neighbourhoodLanguage = languageAddress(neighbourhoodBundle);
    // The agent language the host's join and key login go through. Its bundle goes on disk
    // too: a published (CIDv1) address would otherwise be fetched from the shared store this
    // suite keeps off.
    const agentLanguageHashPath = path.resolve(__dirname,
      "../scripts/centralized-agent-language-hash");
    const agentLanguage = existsSync(agentLanguageHashPath)
      ? readFileSync(agentLanguageHashPath, "utf8").trim() : "";
    if (!agentLanguage) throw new Error("run prepare-test-local first: no centralized agent language");
    const agentLanguageBundle = readFileSync(path.resolve(__dirname,
      "../tst-tmp/languages/centralized-agent-language/build/bundle.js"), "utf8");
    tenants = await TenantFactory.start("mount");
    // The suite's seed holds the fields a seed must name; this suite only sets its languages.
    const suiteSeed = JSON.parse(readFileSync(path.resolve(__dirname, "../bootstrapSeed.json"), "utf8"));
    writeFileSync(seed, JSON.stringify({
      ...suiteSeed,
      trustedAgents: [], knownLinkLanguages: [], directMessageLanguage: "",
      agentLanguage, perspectiveLanguage: "", fileStorageLanguage: "", neighbourhoodLanguage,
      languageLanguageBundle: readFileSync(path.resolve(__dirname,
        "../../../bootstrap-languages/local/language-language.js"), "utf8"),
    }));
    ports = await getFreePorts(3);
    registerPorts(ports);
    executor = await startExecutor(path.join(directory, "agent"), seed,
      ports[0], ports[1], ports[2], false, credential, undefined, undefined, undefined,
      false, undefined, false, false, false, tenants.executorEnv(), [], undefined, undefined,
      (dataPath) => {
        for (const [address, bundle] of [
          [neighbourhoodLanguage, neighbourhoodBundle],
          [agentLanguage, agentLanguageBundle],
        ]) {
          const dir = path.join(dataPath, "ad4m", "languages", address);
          mkdirSync(dir, { recursive: true });
          writeFileSync(path.join(dir, "bundle.js"), bundle);
        }
      });
    ad4m = new Ad4mClient(baseUrl(ports[0]), credential);
    await ad4m.agent.generate("mount-test");
    const neighbourhood = await ad4m.languages.publish(path.resolve(__dirname,
      "../../../bootstrap-languages/local/neighbourhood-language.js"),
      new LanguageMetaInput("mount-neighbourhood", "Local mount test neighbourhood store"));
    await ad4m.languages.byAddress(neighbourhood.address);
  });

  after(async () => {
    await gracefulShutdown(executor, "mount executor");
    await tenants?.stop();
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

    it("refuses a second owner joining a mounted neighbourhood", async () => {
      await ad4m.runtime.setMultiUserEnabled(true);
      const joiner = await tenants!.mint({ admin: ad4m, port: ports[0] }, "mount-joiner");
      await ad4m.runtime.setUserFreeAccess(joiner.did, true);
      const perspective = await ad4m.perspective.add("single mount owner");
      try {
        const linkLanguage = await ad4m.languages.publish(path.resolve(__dirname,
          "../../../bootstrap-languages/local/link-language.js"),
          new LanguageMetaInput("mount-links", "Local mount test links"));
        const url = await ad4m.neighbourhood.publishFromPerspective(
          perspective.uuid, linkLanguage.address, new Perspective([]));
        await interact("setSnapshotFault", {extra: [
          {class: "MountThing", address: "private", data: {title: "owner-only record"}},
        ]});
        await perspective.mount(language);
        expect(await perspective.get({source: `${language}://private`, includeUnverified: true})).not.to.be.empty;
        let error: unknown;
        try { await joiner.client.neighbourhood.joinFromUrl(url); } catch (e) { error = e; }
        expect(String(error)).to.contain("mount requires a single owner");
        expect((await joiner.client.perspective.all()).some(p => p.uuid === perspective.uuid)).to.equal(false);
        expect(await perspective.mounts()).to.have.length(1);
        expect((await ad4m.neighbourhood.joinFromUrl(url)).uuid).to.equal(perspective.uuid);
        await perspective.unmount(language);
        expect(await perspective.mounts()).to.have.length(0);
        expect(await perspective.get({source: `${language}://private`, includeUnverified: true})).to.have.length(0);
        const joined = await joiner.client.neighbourhood.joinFromUrl(url);
        expect(joined.uuid).to.equal(perspective.uuid);
        expect(await joiner.client.perspective.queryLinks(joined.uuid, {source: `${language}://private`, includeUnverified: true})).to.have.length(0);
      } finally {
        await ad4m.perspective.remove(perspective.uuid);
        joiner.client.close();
        await interact("setSnapshotFault", {});
      }
    });

    it("requires the owner even when unmount only retries cleanup", async () => {
      await ad4m.runtime.setMultiUserEnabled(true);
      const owner = await tenants!.mint({ admin: ad4m, port: ports[0] }, "mount-cleanup-owner");
      await ad4m.runtime.setUserFreeAccess(owner.did, true);
      const perspective = await owner.client.perspective.add("cleanup owner");
      try {
        await perspective.mount(language);
        await perspective.unmount(language);
        let error: unknown;
        try { await ad4m.perspective.unmount(perspective.uuid, language); } catch (e) { error = e; }
        expect(String(error)).to.contain("only an owner");
        expect(await perspective.unmount(language)).to.equal(true);
        expect(await perspective.mounts()).to.have.length(0);
      } finally {
        await owner.client.perspective.remove(perspective.uuid);
        owner.client.close();
      }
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
        const ordinary = await perspective.modelQuery("MountThing", JSON.stringify({includeUnverified: true}));
        expect(ordinary.instances).to.have.length(1);
        const signed = await perspective.modelQuery("MountThing", JSON.stringify({includeUnverified: false}));
        expect(signed.instances).to.have.length(0);
        const updatedAuthor = "mounttest://user/updated";
        const updatedTime = "2026-11-21T10:00:00.000Z";
        await interact("setSnapshotFault", {extra: [
          {class: "MountThing", address: "evidence", data: {title: "evidence"}, author: updatedAuthor, timestamp: updatedTime},
        ]});
        const report = await perspective.syncMount(language);
        expect(report.added).to.equal(2);
        expect(report.removed).to.equal(2);
        const links = await perspective.get({source: `${language}://evidence`, includeUnverified: true});
        expect(links).to.have.length(2);
        for (const link of links) {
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

    it("keeps signed-only projection paging independent of mirrored edges", async () => {
      const perspective = await ad4m.perspective.add("mount query plans");
      const a = `${language}://signed-a`;
      const b = `${language}://signed-b`;
      try {
        await interact("setSnapshotFault", {extra: [
          {class: "MountThing", address: "signed-a", data: {title: "mirror", children: ["test://one", "test://two"]}, author, timestamp},
        ]});
        await perspective.mount(language);
        for (const id of [a, b]) {
          await perspective.add({source: id, predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target: "mounttest://MountThing"});
          await perspective.add({source: id, predicate: "mounttest://title", target: "literal:string:signed"});
        }
        await perspective.add({source: b, predicate: "mounttest://child", target: "test://one"});
        const query = {
          includeUnverified: false,
          order: {"$children": "DESC"}, limit: 1, count: true,
          projections: {"$children": {from: "children", count: true}},
        };
        const result = await perspective.modelQuery(["mounttest://MountThing"], JSON.stringify(query));
        expect(result.totalCount).to.equal(2);
        expect(result.instances.map(row => row.id)).to.deep.equal([b]);
        expect(result.instances[0].$children).to.equal(1);
        expect(result.instances[0].title).to.equal("signed");
      } finally {
        await ad4m.perspective.remove(perspective.uuid);
        await interact("setSnapshotFault", {});
      }
    });

    it("creates and updates mounted records through mutate before reading them", async () => {
      const perspective = await ad4m.perspective.add("mount mutate");
      try {
        await perspective.mount(language);
        const created = await perspective.mutate([
          {op: "create", class: "mounttest://MountThing", values: {title: "created"}},
        ], {returns: {kind: "rows"}, includeUnverified: true});
        expect(created.ids[0]).to.match(new RegExp(`^${language}://`));
        expect(created.rows![0]!.title).to.equal("created");
        const updated = await perspective.mutate([
          {op: "update", class: "ad4m://TextContent", id: created.ids[0], set: {text: "updated"}},
        ], {returns: {kind: "rows"}, includeUnverified: true});
        expect(updated.ids).to.deep.equal(created.ids);
        expect(updated.rows![0]!.text).to.equal("updated");
        const result = await perspective.modelQuery("mounttest://MountThing", JSON.stringify({where: {id: created.ids[0]}, includeUnverified: true}));
        expect(result.instances[0].title).to.equal("updated");
      } finally {
        await ad4m.perspective.remove(perspective.uuid);
      }
    });

    it("preflights required call collections using unsigned mounted members", async () => {
      const perspective = await ad4m.perspective.add("mounted required collection");
      const id = `${language}://required`;
      try {
        await interact("outsideChange", {address: "required", data: {title: "required", children: ["test://sole"]}});
        await perspective.mount(language);
        const [{shape}] = await perspective.shapes(["mounttest://MountThing"]);
        const children = shape.properties.find(p => p.name === "children")!;
        const setter = shape.properties.find(p => p.name === "title")!.setter;
        children.minCount = 1;
        children.adder = setter;
        children.remover = setter;
        await perspective.registerShapes([shape]);
        const links = await perspective.get({source: id, predicate: "mounttest://child", includeUnverified: true});
        expect(links).to.have.length(1);
        expect(links[0].proof.valid).not.to.equal(true);
        const before = JSON.parse((await interact("calls", {}))!);
        let error: unknown;
        try {
          await perspective.mutate([{op: "update", class: "mounttest://MountThing", id, remove: {children: ["test://sole"]}}], {includeUnverified: true});
        } catch (e) { error = e; }
        expect(String(error)).to.contain("missingRequired");
        expect(JSON.parse((await interact("calls", {}))!)).to.deep.equal(before);
        const result = await perspective.mutate([{
          op: "update", class: "mounttest://MountThing", id,
          remove: {children: ["test://sole"]}, add: {children: ["test://replacement"]},
        }], {returns: {kind: "rows"}, includeUnverified: true});
        expect(result.rows![0]!.children).to.deep.equal(["test://replacement"]);
        const signed = await perspective.modelQuery("mounttest://MountThing", JSON.stringify({where: {id}, includeUnverified: false}));
        expect(signed.instances).to.have.length(0);
      } finally {
        await ad4m.perspective.remove(perspective.uuid);
        await interact("outsideRemove", {address: "required"});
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
          const result = await perspective.modelQuery("MountThing", JSON.stringify({ includeUnverified: true }));
          expect(result.instances).to.have.length(1);
          expect(result.instances[0].title).to.equal("second");
          const links = await perspective.get({ source: `${language}://t1`, includeUnverified: true });
          expect(links).to.have.length(2);
          const flag = links.find(link => link.data.predicate === "http://www.w3.org/1999/02/22-rdf-syntax-ns#type")!;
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
