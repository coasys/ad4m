import { expect } from "chai";
import { ChildProcess } from "node:child_process";
import { mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { Ad4mClient, Ad4mModel, Flag, InteractionCall, LanguageMetaInput, LinkQuery, Literal, Model, Perspective, Property, RpcError } from "@coasys/ad4m";
import { startExecutor, baseUrl, gracefulShutdown } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import path from "node:path";
import { languageAddress } from "../utils/sharedStores";
import { fileURLToPath } from "node:url";

const __dirname = path.dirname(fileURLToPath(import.meta.url));

@Model({ name: "PurposeWriteFailure", namespace: "mountfailure://" })
class PurposeWriteFailure extends Ad4mModel {
  @Flag({ through: "rdf://type", value: "mountfailure://PurposeWriteFailure" })
  type!: string;

  @Property({ through: "mountfailure://file", resolveLanguage: "purpose:files", transform: { type: "focus" } })
  file!: { name: string; data_base64: string };
}

describe("Mount integration", () => {
  let ad4m: Ad4mClient;
  let executor: ChildProcess | null = null;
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
    writeFileSync(seed, JSON.stringify({
      trustedAgents: [], knownLinkLanguages: [], directMessageLanguage: "",
      agentLanguage: "", perspectiveLanguage: "", neighbourhoodLanguage: languageAddress(neighbourhoodBundle),
      languageLanguageBundle: readFileSync(path.resolve(__dirname,
        "../../../bootstrap-languages/local/language-language.js"), "utf8"),
    }));
    ports = await getFreePorts(3);
    registerPorts(ports);
    executor = await startExecutor(path.join(directory, "agent"), seed,
      ports[0], ports[1], ports[2], false, credential, undefined, undefined, undefined,
      false, undefined, false, false, false);
    ad4m = new Ad4mClient(baseUrl(ports[0]), credential);
    await ad4m.agent.generate("mount-test");
    const neighbourhood = await ad4m.languages.publish(path.resolve(__dirname,
      "../../../bootstrap-languages/local/neighbourhood-language.js"),
      new LanguageMetaInput("mount-neighbourhood", "Local mount test neighbourhood store"));
    await ad4m.languages.byAddress(neighbourhood.address);
  });

  after(async () => {
    await gracefulShutdown(executor, "mount executor");
    deregisterPorts(ports);
    if (directory) rmSync(directory, { recursive: true, force: true });
  });

  describe("Purpose expression failures", () => {
    let throwingLanguage: string;
    const raw = { name: "private.txt", data_base64: "cHJpdmF0ZSBjb250ZW50" };

    before(async () => {
      const fixture = path.resolve(__dirname,
        "../../../rust-executor/src/languages/fixtures/expression_failure_test_language.js");
      throwingLanguage = (await ad4m.languages.publish(fixture,
        new LanguageMetaInput("expression-failure-test", "Throwing expression writer"))).address;
      await ad4m.languages.byAddress(throwingLanguage);
    });

    for (const unavailable of [true, false]) {
      for (const operation of ["create", "setter", "update"]) {
        for (const existing of operation === "create" ? [false] : [false, true]) {
          it(`${operation} rejects ${unavailable ? "unavailable" : "throwing"} storage with ${existing ? "an existing" : "no"} property`, async () => {
            const perspective = await ad4m.perspective.add("failed purpose expression");
            try {
              await PurposeWriteFailure.register(perspective);
              const language = unavailable ? "QmUnavailableExpressionWriter" : throwingLanguage;
              // Model a signed binding received before local installation. Selection
              // still comes from the executor's in-force entry, not an SDK lookup.
              await perspective.add({ source: "ad4m://dna", predicate: "ad4m://mount",
                target: Literal.from({ v: 1, purpose: "files", language }).toUrl() });
              expect((await perspective.mounts()).find(m => m.purpose === "files")?.language).to.equal(language);
              const row = new PurposeWriteFailure(perspective);
              if (operation !== "create") await row.save();
              if (existing) await perspective.add({ source: row.id, predicate: "mountfailure://file",
                target: Literal.from({ name: "old.txt", data_base64: "b2xk" }).toUrl() });
              const before = await perspective.get(new LinkQuery({ source: row.id }));
              let error: unknown;
              try {
                if (operation === "setter") {
                  await (row as any).setProperty("file", raw);
                } else {
                  row.file = raw;
                  await row.save();
                }
              } catch (e) { error = e; }
              // Check persistence even if hydration happened to throw after a write.
              expect(await perspective.get(new LinkQuery({ source: row.id }))).to.deep.equal(before);
              expect(error).to.be.instanceOf(RpcError);
              expect((error as RpcError).data).to.have.property("kind", "failed");
              expect(String(error)).to.contain(unavailable ? "Language not found" : "expression writer refused content");
            } finally {
              await ad4m.perspective.remove(perspective.uuid);
            }
          });
        }
      }
    }
  });

  describe("Mounted record provenance", () => {
    let language: string;
    const timestamp = "2026-11-20T10:00:00.000Z";
    const author = "mounttest://user/original";
    const interact = (name: string, params: object) => ad4m.expression.interact(
      `${language}://project`, new InteractionCall(name, params),
    );

    before(async () => {
      const fixture = path.resolve(__dirname, "../../../rust-executor/src/languages/fixtures/mount_test_language.js");
      const published = await ad4m.languages.publish(fixture, new LanguageMetaInput("mount-test", "Mount provenance regression fixture"));
      language = published.address;
      await ad4m.languages.byAddress(language);
    });

    it("refuses a second owner joining a mounted neighbourhood", async () => {
      await ad4m.runtime.setMultiUserEnabled(true);
      const email = "mount-joiner@example.com";
      const created = await ad4m.agent.createUser(email, "mount-joiner");
      expect(created.success, created.error ?? "create joiner").to.equal(true);
      await ad4m.runtime.setUserFreeAccess(email, true);
      const token = await ad4m.agent.loginUser(email, "mount-joiner");
      const joiner = new Ad4mClient(baseUrl(ports[0]), token);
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
        try { await joiner.neighbourhood.joinFromUrl(url); } catch (e) { error = e; }
        expect(String(error)).to.contain("mount requires a single owner");
        expect((await joiner.perspective.all()).some(p => p.uuid === perspective.uuid)).to.equal(false);
        expect(await perspective.mounts()).to.have.length(1);
        expect((await ad4m.neighbourhood.joinFromUrl(url)).uuid).to.equal(perspective.uuid);
        await perspective.unmount(language);
        expect(await perspective.mounts()).to.have.length(0);
        expect(await perspective.get({source: `${language}://private`, includeUnverified: true})).to.have.length(0);
        const joined = await joiner.neighbourhood.joinFromUrl(url);
        expect(joined.uuid).to.equal(perspective.uuid);
        expect(await joiner.perspective.queryLinks(joined.uuid, {source: `${language}://private`, includeUnverified: true})).to.have.length(0);
      } finally {
        await ad4m.perspective.remove(perspective.uuid);
        joiner.close();
        await interact("setSnapshotFault", {});
      }
    });

    it("lists mirroring and binding-only mounts together with their classes", async () => {
      const fixture = path.resolve(__dirname,
        "../../../rust-executor/src/languages/fixtures/expression_failure_test_language.js");
      const files = (await ad4m.languages.publish(fixture,
        new LanguageMetaInput("binding-only", "Expression-only mount fixture"))).address;
      const perspective = await ad4m.perspective.add("mixed mounts");
      try {
        await perspective.mount(language, "things");
        await perspective.mount(files, "files");
        const mounts = await perspective.mounts();
        expect(mounts).to.have.length(2);
        for (const [purpose, address, classes] of [
          ["things", language, ["mounttest://MountThing"]],
          ["files", files, []],
        ] as const) {
          const mount = mounts.find(entry => entry.purpose === purpose)!;
          expect(mount.language).to.equal(address);
          expect(mount.classes).to.deep.equal(classes);
          expect(mount.phase.kind).to.equal("active");
          expect(mount).not.to.have.property("mirrors");
          expect(mount).not.to.have.property("kind");
        }
      } finally {
        await ad4m.perspective.remove(perspective.uuid);
      }
    });

    it("requires the owner even when unmount only retries cleanup", async () => {
      await ad4m.runtime.setMultiUserEnabled(true);
      const email = "mount-cleanup-owner@example.com";
      const created = await ad4m.agent.createUser(email, "mount-cleanup");
      expect(created.success, created.error ?? "create owner").to.equal(true);
      await ad4m.runtime.setUserFreeAccess(email, true);
      const token = await ad4m.agent.loginUser(email, "mount-cleanup");
      const owner = new Ad4mClient(baseUrl(ports[0]), token);
      const perspective = await owner.perspective.add("cleanup owner");
      try {
        await perspective.mount(language);
        await perspective.unmount(language);
        let error: unknown;
        try { await ad4m.perspective.unmount(perspective.uuid, language); } catch (e) { error = e; }
        expect(String(error)).to.contain("only an owner");
        expect(await perspective.unmount(language)).to.equal(true);
        expect(await perspective.mounts()).to.have.length(0);
      } finally {
        await owner.perspective.remove(perspective.uuid);
        owner.close();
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
          await perspective.add({source: id, predicate: "rdf://type", target: "mounttest://MountThing"});
          await perspective.add({source: id, predicate: "mounttest://title", target: "literal:string:signed"});
        }
        await perspective.add({source: b, predicate: "mounttest://child", target: "test://one"});
        const query = {
          verificationPolicy: "signedOnly", includeUnverified: true,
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
        ], {returns: {kind: "rows"}});
        expect(created.ids[0]).to.match(new RegExp(`^${language}://`));
        expect(created.rows![0]!.title).to.equal("created");
        const updated = await perspective.mutate([
          {op: "update", class: "ad4m://TextContent", id: created.ids[0], set: {text: "updated"}},
        ], {returns: {kind: "rows"}});
        expect(updated.ids).to.deep.equal(created.ids);
        expect(updated.rows![0]!.text).to.equal("updated");
        const result = await perspective.modelQuery("mounttest://MountThing", JSON.stringify({where: {id: created.ids[0]}}));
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
          await perspective.mutate([{op: "update", class: "mounttest://MountThing", id, remove: {children: ["test://sole"]}}]);
        } catch (e) { error = e; }
        expect(String(error)).to.contain("missingRequired");
        expect(JSON.parse((await interact("calls", {}))!)).to.deep.equal(before);
        const result = await perspective.mutate([{
          op: "update", class: "mounttest://MountThing", id,
          remove: {children: ["test://sole"]}, add: {children: ["test://replacement"]},
        }], {returns: {kind: "rows"}});
        expect(result.rows![0]!.children).to.deep.equal(["test://replacement"]);
        const signed = await perspective.modelQuery("mounttest://MountThing", JSON.stringify({where: {id}, verificationPolicy: "signedOnly", includeUnverified: true}));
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
          const result = await perspective.modelQuery("MountThing", JSON.stringify({ includeUnverified: false }));
          expect(result.instances).to.have.length(1);
          expect(result.instances[0].title).to.equal("second");
          const links = await perspective.get({ source: `${language}://t1`, includeUnverified: true });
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
