/**
 * The `local` universe: an executor started on `--universe local` (AD4M_UNIVERSE=local) takes the
 * compiled-in seeds/local.json with no seed file given. Its services are all on this computer
 * (no deployed service is named), its bootstrap languages are the plain-JS ones of
 * bootstrap-languages/local, and the system languages load from the seed's own bundles. The seed
 * of the other universes is another one: the development seed shares no language with it.
 * Holochain is off (AD4M_RUN_HOLOCHAIN=false): nothing here needs a conductor.
 */
import path from "path";
import os from "os";
import fs from "fs";
import { execFileSync, ChildProcess } from "child_process";
import { fileURLToPath } from "url";
import { Ad4mClient, Perspective } from "@coasys/ad4m";
import * as chai from "chai";
import chaiAsPromised from "chai-as-promised";
import { baseUrl, executorBinary, pollUntil, quitExecutor, spawnExecutor } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";

const expect = chai.expect;
chai.use(chaiAsPromised);

const __dirname = path.dirname(fileURLToPath(import.meta.url));
const SEEDS = path.join(__dirname, "..", "..", "..", "seeds");
const readSeed = (universe: string) => JSON.parse(fs.readFileSync(path.join(SEEDS, `${universe}.json`), "utf8"));

const ADMIN_CREDENTIAL = "local-universe-test-admin";
const PASSPHRASE = "local-universe-test-passphrase";

describe("The local universe", () => {
    let dir: string;
    let apiPort: number, hcAdminPort: number, hcAppPort: number;
    let executor: ChildProcess;
    let admin: Ad4mClient;
    const seed = readSeed("local");

    before(async () => {
        [apiPort, hcAdminPort, hcAppPort] = await getFreePorts(3);
        registerPorts([apiPort, hcAdminPort, hcAppPort]);
        dir = fs.mkdtempSync(path.join(os.tmpdir(), "ad4m-local-universe-"));
        const dataPath = path.join(dir, "data");
        const env = { ...process.env, AD4M_UNIVERSE: "local" };
        // No --bootstrap-seed: the executor's own compiled-in seed of the universe.
        execFileSync(executorBinary(), ["init", "--data-path", dataPath], { env });
        // Nothing else is set up: the seed's language-language carries the bootstrap languages.
        executor = await spawnExecutor(
            ["run", "--app-data-path", dataPath, "--port", String(apiPort),
             "--hc-admin-port", String(hcAdminPort), "--hc-app-port", String(hcAppPort),
             "--run-dapp-server", "false", "--admin-credential", ADMIN_CREDENTIAL],
            apiPort,
            { env: { AD4M_UNIVERSE: "local", AD4M_RUN_HOLOCHAIN: "false" } },
        );
        admin = new Ad4mClient(baseUrl(apiPort), ADMIN_CREDENTIAL);
        await admin.agent.generate(PASSPHRASE);
    });

    after(async () => {
        admin?.close();
        if (executor) await quitExecutor(executor, apiPort, ADMIN_CREDENTIAL);
        deregisterPorts([apiPort, hcAdminPort, hcAppPort]);
        fs.rmSync(dir, { recursive: true, force: true });
    });

    it("reports the local universe, whose services are all on this computer", async () => {
        const { universe } = await admin.runtime.info();
        expect(universe.name).to.equal("local");
        const urls = [
            universe.holochainBootstrap, universe.holochainRelay, universe.hostingIndex,
            universe.linkServer, universe.bootstrapStoreGateway, universe.identityStore?.url ?? "",
        ];
        for (const url of urls) {
            expect(["127.0.0.1", "localhost"], url).to.include(new URL(url).hostname);
        }
        for (const other of ["development", "staging", "production"]) {
            const { bootstrapStoreGateway, linkServer } = readSeed(other);
            expect(urls).to.not.include(bootstrapStoreGateway);
            expect(urls).to.not.include(linkServer);
        }
    });

    it("lists the server link language first, with the template parameters WE fills for a server", async () => {
        const [serverLinkLanguage, plainLinkLanguage] = seed.knownLinkLanguages;
        const templates = await admin.runtime.knownLinkLanguageTemplates();
        const byAddress = new Map(templates.map((t) => [t.address, t]));
        expect([...byAddress.keys()]).to.have.members([serverLinkLanguage, plainLinkLanguage]);
        expect(byAddress.get(serverLinkLanguage)!.possibleTemplateParams).to.have.members(["SERVER_URL", "UID"]);
        expect(byAddress.get(plainLinkLanguage)!.possibleTemplateParams).to.not.include("SERVER_URL");
        // The template is the seed's language built for the local link server, and a copy has its own address.
        const copy = await admin.languages.applyTemplateAndPublish(
            serverLinkLanguage, JSON.stringify({ SERVER_URL: seed.linkServer, UID: "local-universe-server-copy" }));
        expect(copy.address).to.not.equal(serverLinkLanguage);
    });

    it("makes a community from the plain link language, which keeps its links in this executor, with no store set up", async () => {
        const [, linkLanguage] = seed.knownLinkLanguages;
        const templated = await admin.languages.applyTemplateAndPublish(
            linkLanguage, JSON.stringify({ uid: "local-universe-community", name: "local community" }));
        expect(templated.address).to.not.equal(linkLanguage);
        const perspective = await admin.perspective.add("local community");
        const url = await admin.neighbourhood.publishFromPerspective(
            perspective.uuid, templated.address, new Perspective([]));
        expect(url).to.match(/^neighbourhood:\/\//);
    });

    it("loads the local seed's languages as its system languages, and none of another universe's", async () => {
        for (const address of [seed.agentLanguage, seed.perspectiveLanguage, seed.neighbourhoodLanguage]) {
            await pollUntil(async () => (await admin.languages.byAddress(address)).address === address,
                { timeoutMs: 60000, label: `system language ${address} loaded` });
        }
        for (const other of ["development", "staging", "production"]) {
            const foreign = readSeed(other).agentLanguage;
            expect(foreign).to.not.equal(seed.agentLanguage);
            await expect(admin.languages.byAddress(foreign)).to.be.rejected;
        }
    });

    it("reaches the seed's file storage language by the file-storage alias", async () => {
        await pollUntil(async () => (await admin.languages.byAddress("file-storage")).address === seed.fileStorageLanguage,
            { timeoutMs: 60000, label: "file-storage alias resolves to the seed's file storage language" });
        const file = { name: "a.txt", file_type: "text/plain", data_base64: "aGVsbG8=" };
        const url = await admin.expression.create(file, "file-storage");
        expect(url).to.match(/^file-storage:\/\/./);
        const stored = await admin.expression.get(url);
        expect(stored.data.data_base64).to.equal(file.data_base64);
    });
});
