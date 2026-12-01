import { accessSync, constants, readFileSync, writeFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { expect } from "chai";
import {
  Ad4mModel,
  LanguageMetaInput,
  LinkQuery,
  Model,
  Perspective,
  PerspectiveProxy,
  Property,
} from "@coasys/ad4m";
import { startAgent, TEST_DIR } from "../helpers/executor.js";
import type { AgentHandle } from "../helpers/executor.js";
import { pollUntil } from "../utils/utils.js";
import {
  holochainLinkLang,
  publishLinkLanguage,
} from "../utils/linkLangConfig.js";
import { TestContext } from "./test-context.js";

const repoRoot = fileURLToPath(new URL("../../../", import.meta.url));
const syncTimeout = 180_000;
const thingClass = "mounttest://MountThing";
const records = [
  { address: "seed-one", title: "First mounted record", done: false, tags: [] },
  { address: "seed-two", title: "Second mounted record", done: true, tags: [] },
];

@Model({ name: "MountedFileDocument", namespace: "mountintegration://" })
class MountedFileDocument extends Ad4mModel {
  @Property({
    through: "mountintegration://file",
    resolveLanguage: "purpose:file-storage",
    // Preserve the metadata and bytes instead of the default data-URL transform.
    transform: { type: "focus" },
  })
  file!: { name: string; file_type: string; data_base64: string };
}

describe("Mounts across two executors [holochain]", function () {
  this.timeout(600_000);

  let alice: AgentHandle;
  let bob: AgentHandle;
  const context = new TestContext();
  let mountLanguage: string;
  let alicePerspective: PerspectiveProxy;
  let bobPerspective: PerspectiveProxy;

  before(async () => {
    // Missing prepared languages or build outputs are failures, never skips.
    accessSync(path.join(TEST_DIR, "hc"), constants.X_OK);
    alice = await startAgent("mount-two-executors-alice", {
      runHolochain: true,
    });
    bob = await startAgent("mount-two-executors-bob", { runHolochain: true });
    context.alice = alice.client;
    context.bob = bob.client;
    // Trust is a prerequisite for auto-installing Alice's published language.
    // Bob never installs, mounts, syncs a mount, or registers its shapes.
    await bob.client.runtime.addTrustedAgents([
      (await alice.client.agent.me()).did,
    ]);
    await context.makeAllNodesKnown();

    // Reuse the Rust mount fixture, seeding its in-memory backend in the
    // published source so independent runtimes expose identical records.
    // The records themselves must be mirrored locally, not sent as links.
    const source = readFileSync(
      path.join(
        repoRoot,
        "rust-executor/src/languages/fixtures/mount_test_language.js",
      ),
      "utf8",
    );
    const bundle = path.join(TEST_DIR, "mount-two-executors.js");
    writeFileSync(
      bundle,
      source +
        "\n" +
        records
          .map(
            ({ address, ...data }) =>
              `records.set(${JSON.stringify(address)}, ${JSON.stringify(data)});`,
          )
          .join("\n"),
    );
    mountLanguage = (
      await alice.client.languages.publish(
        bundle,
        new LanguageMetaInput(
          "mount-test",
          "Seeded two-executor mount fixture",
        ),
      )
    ).address;
    await alice.client.languages.byAddress(mountLanguage);
  });

  after(async () => {
    await Promise.all([bob?.stop(), alice?.stop()]);
  });

  async function publishNeighbourhood(name: string) {
    const perspective = await alice.client.perspective.add(name);
    const linkLanguage = await publishLinkLanguage(
      alice.client,
      holochainLinkLang(
        readFileSync("./scripts/perspective-diff-sync-hash", "utf8").trim(),
      ),
      name,
    );
    const url = await alice.client.neighbourhood.publishFromPerspective(
      perspective.uuid,
      linkLanguage.address,
      new Perspective(),
    );
    return { perspective, url };
  }

  async function waitForMount(
    perspective: PerspectiveProxy,
    purpose: string,
    language: string,
  ) {
    await pollUntil(
      async () => {
        const mounts = await perspective.mounts();
        const mount = mounts.find((entry) => entry.purpose === purpose);
        expect(mount, JSON.stringify(mounts)).to.exist;
        expect(mount!.language).to.equal(language);
        expect(mount!.phase, JSON.stringify(mount)).to.deep.equal({
          kind: "active",
        });
        return true;
      },
      {
        timeoutMs: syncTimeout,
        intervalMs: 100,
        label: `node 2 activates purpose ${purpose}`,
      },
    );
  }

  it("1. joining alone activates purpose test and exposes mounted instances", async () => {
    const published = await publishNeighbourhood("shared mount join");
    alicePerspective = published.perspective;
    expect(await alicePerspective.mount(mountLanguage, "test")).to.equal(true);

    const joined = await bob.client.neighbourhood.joinFromUrl(published.url);
    bobPerspective = (await bob.client.perspective.byUUID(joined.uuid))!;
    await context.makeAllNodesKnown(
      [alice.client, alicePerspective.uuid],
      [bob.client, bobPerspective.uuid],
    );
    await waitForMount(bobPerspective, "test", mountLanguage);

    const mount = (await bobPerspective.mounts()).find(
      (entry) => entry.purpose === "test",
    )!;
    expect(mount).not.to.have.property("mirrors");
    expect(mount.classes).to.deep.equal([thingClass]);
    expect(mount.author).to.equal((await alice.client.agent.me()).did);
    const result = await bobPerspective.modelQuery(thingClass, "{}");
    expect(
      result.instances.map(({ title, done }) => ({ title, done })),
    ).to.have.deep.members(records.map(({ title, done }) => ({ title, done })));
    for (const record of records) {
      const links = await bobPerspective.get(
        new LinkQuery({ source: `${mountLanguage}://${record.address}` }),
      );
      expect(links.length).to.be.greaterThan(0);
      expect(links.every((link) => link.status === "LOCAL")).to.equal(true);
    }
    expect((await bobPerspective.shapes([thingClass])).length).to.equal(1);
  });

  it("2. unmounting on node 1 removes node 2's instances and classes", async () => {
    expect(bobPerspective, "step 1 must have joined the neighbourhood").to
      .exist;
    await waitForMount(bobPerspective, "test", mountLanguage);
    expect(
      (await bobPerspective.modelQuery(thingClass, "{}")).instances,
    ).to.have.length(2);
    expect(await alicePerspective.unmount(mountLanguage)).to.equal(true);

    // These objects were present above, so this waits for their removal;
    // it cannot pass merely because the initial mount has not arrived yet.
    await pollUntil(
      async () => {
        expect(
          (await bobPerspective.mounts()).some(
            (mount) => mount.purpose === "test",
          ),
        ).to.equal(false);
        expect(await bobPerspective.shapes([thingClass])).to.deep.equal([]);
        for (const record of records) {
          expect(
            await bobPerspective.get(
              new LinkQuery({ source: `${mountLanguage}://${record.address}` }),
            ),
          ).to.deep.equal([]);
        }
        expect(
          await bobPerspective.get(
            new LinkQuery({ predicate: "rdf://type", target: thingClass }),
          ),
        ).to.deep.equal([]);
        return true;
      },
      {
        timeoutMs: syncTimeout,
        intervalMs: 100,
        label: "node 2 removes the mounted instances and class",
      },
    );
  });

  it("3. resolves a stored file on node 2 through purpose:file-storage", async () => {
    // Independent neighbourhood: a failure in steps 1/2 cannot hide this leg.
    const { perspective, url } = await publishNeighbourhood(
      "shared file-storage mount",
    );
    const fileLanguage = (
      await alice.client.languages.publish(
        path.join(repoRoot, "bootstrap-languages/file-storage/build/bundle.js"),
        new LanguageMetaInput("file-storage", "Holochain file storage"),
      )
    ).address;
    await alice.client.languages.byAddress(fileLanguage);
    // Keep this assertion strict: an expression-only language must be usable
    // as a purpose mount, without injecting a shared entry or fake mount API.
    expect(
      await perspective.mount(fileLanguage, "file-storage"),
      "step 3: mount file-storage",
    ).to.equal(true);
    const binding = (await perspective.mounts()).find(
      (mount) => mount.purpose === "file-storage",
    )!;
    expect(binding).not.to.have.property("mirrors");
    expect(binding.classes).to.deep.equal([]);
    await MountedFileDocument.register(perspective);
    const file = {
      name: "mount-round-trip.txt",
      file_type: "text/plain",
      data_base64: Buffer.from(
        "A file written on node 1 and read on node 2.\n",
      ).toString("base64"),
    };
    const document = new MountedFileDocument(perspective);
    document.file = file;
    await document.save();
    const storedLinks = await perspective.get(
      new LinkQuery({
        source: document.id,
        predicate: "mountintegration://file",
      }),
    );
    expect(storedLinks).to.have.length(1);
    expect(
      storedLinks[0].data.target.startsWith(`${fileLanguage}://`),
    ).to.equal(true);

    const joined = await bob.client.neighbourhood.joinFromUrl(url);
    const replica = (await bob.client.perspective.byUUID(joined.uuid))!;
    await context.makeAllNodesKnown(
      [alice.client, perspective.uuid],
      [bob.client, replica.uuid],
    );
    await waitForMount(replica, "file-storage", fileLanguage);
    const replicatedBinding = (await replica.mounts()).find(
      (mount) => mount.purpose === "file-storage",
    )!;
    expect(replicatedBinding).not.to.have.property("mirrors");
    expect(replicatedBinding.classes).to.deep.equal([]);
    // Exchange again after activation has created the file-storage cell.
    await context.makeAllNodesKnown();
    await pollUntil(
      async () => {
        const documents = await MountedFileDocument.findAll(replica);
        expect(documents).to.have.length(1);
        expect(documents[0].file).to.include(file);
        return true;
      },
      {
        timeoutMs: syncTimeout,
        intervalMs: 100,
        label:
          "node 2 resolves the stored file bytes through purpose:file-storage",
      },
    );
  });
});
