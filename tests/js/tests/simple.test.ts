import { expect } from "chai";
import { ChildProcess } from 'node:child_process';
import { readFileSync } from 'node:fs';
import { Ad4mClient, LanguageMetaInput } from "@coasys/ad4m";
import { startExecutor, baseUrl, gracefulShutdown } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import path from "path";
import { fileURLToPath } from 'url';

const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);

describe("Integration", () => {
  const TEST_DIR = path.join(`${__dirname}/../tst-tmp`);
  const appDataPath = path.join(TEST_DIR, "agents", "simpleAlice");
  const bootstrapSeedPath = path.join(`${__dirname}/../bootstrapSeed.json`);
  let apiPort: number;
  let hcAdminPort: number;
  let hcAppPort: number;

  let ad4m: Ad4mClient | null = null
  let executorProcess: ChildProcess | null = null

  before(async () => {
    [apiPort, hcAdminPort, hcAppPort] = await getFreePorts(3);
    registerPorts([apiPort, hcAdminPort, hcAppPort]);
    executorProcess = await startExecutor(appDataPath, bootstrapSeedPath,
        apiPort, hcAdminPort, hcAppPort);

    console.log("Creating ad4m client")
    ad4m = new Ad4mClient(baseUrl(apiPort))
    console.log("Generating agent")
    await ad4m.agent.generate("secret")
    console.log("Done")
  })

  after(async () => {
    await gracefulShutdown(executorProcess, "executor");
    deregisterPorts([apiPort, hcAdminPort, hcAppPort]);
  })

  it("should get agent status", async () => {
    let result = await ad4m!.agent.status()
    expect(result).to.not.be.null
    expect(result!.isInitialized).to.be.true
  })

  it("uses the Rust-authored agent-language bundle", () => {
    const bundlePath = path.join(
      __dirname,
      "../../../bootstrap-languages/agent-language/build/bundle.js",
    );
    const bundle = readFileSync(bundlePath, "utf8");
    // inline.mjs embeds the wasm bytes as base64 under this exact name;
    // a TS-authored fallback would not contain it.
    expect(bundle).to.include("__wasmB64");
  })

  describe("Mounted record provenance", () => {
    let language: string;
    const timestamp = "2026-11-20T10:00:00.000Z";
    const author = "mounttest://user/original";
    const interact = (name: string, params: unknown) => ad4m!.expression.interact(
      `${language}://project`, { name, parametersStringified: JSON.stringify(params) },
    );

    before(async () => {
      const fixture = path.resolve(__dirname, "../../../rust-executor/src/languages/fixtures/mount_test_language.js");
      const published = await ad4m!.languages.publish(fixture, new LanguageMetaInput("mount-test", "Mount provenance regression fixture"));
      language = published.address;
      await ad4m!.languages.byAddress(language);
    });

    for (const empty of ["author", "timestamp"]) {
      it(`keeps a repeated snapshot address visible with an empty ${empty}`, async () => {
        await interact("setSnapshotFault", {});
        const perspective = await ad4m!.perspective.add(`empty mount ${empty}`);
        try {
          await perspective.mount(language);
          await interact("setSnapshotFault", {
            extra: [
              { class: "MountThing", address: "t1", data: { title: "first" }, author, timestamp, [empty]: "" },
              { class: "MountThing", address: "t1", data: { title: "second" }, author, timestamp },
            ],
          });
          const started = Date.now();
          const report = await perspective.syncMount(language);
          expect(report.skipped).to.deep.equal([]);
          const result = await perspective.modelQuery("MountThing", JSON.stringify({ includeUnverified: false }));
          expect(result.instances).to.have.length(1);
          expect(result.instances[0].title).to.equal("second");
          const links = await perspective.get({ source: `${language}://t1` });
          expect(links).to.have.length(2);
          const flag = links.find(link => link.data.predicate === "rdf://type")!;
          expect(flag.author).to.equal(empty === "author" ? language : author);
          if (empty === "timestamp") {
            expect(Date.parse(flag.timestamp)).to.be.within(started, Date.now());
          } else {
            expect(flag.timestamp).to.equal(timestamp);
          }
        } finally {
          await ad4m!.perspective.remove(perspective.uuid);
          await interact("setSnapshotFault", {});
        }
      });
    }
  });

})