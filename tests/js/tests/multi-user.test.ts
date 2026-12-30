import path from "path";
import { Ad4mClient } from "@coasys/ad4m";
import fs from "fs-extra";
import { fileURLToPath } from 'url';
import * as chai from "chai";
import chaiAsPromised from "chai-as-promised";
import { baseUrl, startExecutor, quitExecutor } from "../utils/utils";
import { getFreePorts, registerPorts, deregisterPorts } from "../helpers/ports.js";
import { TenantFactory, type Tenant } from "../helpers/tenants";
import { rawCall } from "../helpers/rawRpc";
import { ChildProcess } from 'node:child_process';
import fetch from 'node-fetch'

//@ts-ignore
global.fetch = fetch

const expect = chai.expect;
chai.use(chaiAsPromised);

const __filename = fileURLToPath(import.meta.url);
const __dirname = path.dirname(__filename);

// The tenants of a multi-user executor join it by a key from their own key log
// (helpers/tenants.ts); the executor has no email and password sign-up.
describe("Multi-User integration tests", () => {
    const TEST_DIR = path.join(`${__dirname}/../tst-tmp`);
    const appDataPath = path.join(TEST_DIR, "agents", "multi-user-agent");
    let apiPort: number;
    let hcAdminPort: number;
    let hcAppPort: number;

    let executorProcess: ChildProcess | null = null
    let adminAd4mClient: Ad4mClient | null = null
    let tenants: TenantFactory | null = null

    const mint = (label: string): Promise<Tenant> =>
        tenants!.mint({ admin: adminAd4mClient!, port: apiPort }, label);

    before(async () => {
        [apiPort, hcAdminPort, hcAppPort] = await getFreePorts(3);
        registerPorts([apiPort, hcAdminPort, hcAppPort]);
        // rmSync with force also clears a dangling symlink, which existsSync reports as missing.
        fs.rmSync(appDataPath, { recursive: true, force: true });
        fs.mkdirSync(appDataPath, { recursive: true });

        tenants = await TenantFactory.start("multi-user");

        // Start executor with multi-user mode enabled
        executorProcess = await startExecutor(appDataPath, tenants.seedPath,
            apiPort, hcAdminPort, hcAppPort, false, "admin123",
            undefined, undefined, undefined, false, undefined, undefined,
            true, // runHolochain
            true, // sharedStores
            tenants.executorEnv());

        adminAd4mClient = new Ad4mClient(baseUrl(apiPort), "admin123")

        // Generate initial admin agent
        await adminAd4mClient.agent.generate("passphrase")
        await adminAd4mClient.runtime.setMultiUserEnabled(true);
    })

    after(async () => {
        if (executorProcess) {
            await quitExecutor(executorProcess, apiPort);
        }
        await tenants?.stop();
        deregisterPorts([apiPort, hcAdminPort, hcAppPort]);
    })

    describe("Sign-in", () => {
        it("signs a tenant in with the key it joined with, as its own managed agent", async () => {
            const alice = await mint("alice");
            expect(alice.did).to.match(/^did:key:.+/);
            expect((await alice.client.agent.status()).did).to.equal(alice.did);
        })

        it("gives every tenant an agent of its own", async () => {
            const [bob, charlie] = await Promise.all([mint("bob"), mint("charlie")]);
            expect(bob.did).to.not.equal(charlie.did);
            expect(bob.didScid).to.not.equal(charlie.didScid);
        })
    })

    describe("User-Scoped Perspectives", () => {
        let aliceClient: Ad4mClient;
        let bobClient: Ad4mClient;

        before(async () => {
            const [alice, bob] = await Promise.all([mint("alice_persp"), mint("bob_persp")]);
            aliceClient = alice.client;
            bobClient = bob.client;
        })

        it("should create perspectives scoped to specific users", async () => {
            // Alice creates a perspective
            const alicePerspective = await aliceClient.perspective.add("Alice's Perspective");
            expect(alicePerspective.uuid).to.be.ok;

            // Bob creates a perspective
            const bobPerspective = await bobClient.perspective.add("Bob's Perspective");
            expect(bobPerspective.uuid).to.be.ok;

            // Perspectives should have different UUIDs
            expect(alicePerspective.uuid).to.not.equal(bobPerspective.uuid);
        })

        it("should only show user's own perspectives", async () => {
            // Create perspectives for each user
            const alicePerspective1 = await aliceClient.perspective.add("Alice Perspective 1");
            const alicePerspective2 = await aliceClient.perspective.add("Alice Perspective 2");
            const bobPerspective1 = await bobClient.perspective.add("Bob Perspective 1");
            const bobPerspective2 = await bobClient.perspective.add("Bob Perspective 2");

            // Alice should only see her perspectives
            const alicePerspectives = await aliceClient.perspective.all();
            const aliceUuids = alicePerspectives.map(p => p.uuid);
            expect(aliceUuids).to.include(alicePerspective1.uuid);
            expect(aliceUuids).to.include(alicePerspective2.uuid);
            expect(aliceUuids).to.not.include(bobPerspective1.uuid);
            expect(aliceUuids).to.not.include(bobPerspective2.uuid);

            // Bob should only see his perspectives
            const bobPerspectives = await bobClient.perspective.all();
            const bobUuids = bobPerspectives.map(p => p.uuid);
            expect(bobUuids).to.include(bobPerspective1.uuid);
            expect(bobUuids).to.include(bobPerspective2.uuid);
            expect(bobUuids).to.not.include(alicePerspective1.uuid);
            expect(bobUuids).to.not.include(alicePerspective2.uuid);
        })

        it("should not allow access to other user's perspectives", async () => {
            // Alice creates a perspective
            const alicePerspective = await aliceClient.perspective.add("Alice Private Perspective");

            // Bob asks for Alice's perspective: the executor answers 404, which the SDK's
            // byUUID reports as null, the same as for a perspective that does not exist.
            expect(await bobClient.perspective.byUUID(alicePerspective.uuid)).to.be.null;
            expect((await bobClient.perspective.all()).map(p => p.uuid)).to.not.include(alicePerspective.uuid);
        })

        it("should handle perspective updates with user scoping", async () => {
            // Alice creates and updates a perspective
            const perspective = await aliceClient.perspective.add("Alice Updatable Perspective");
            const updatedPerspective = await aliceClient.perspective.update(perspective.uuid, "Updated Name");

            expect(updatedPerspective.name).to.equal("Updated Name");

            // Bob should not be able to update Alice's perspective
            const call = async () => {
                return await bobClient.perspective.update(perspective.uuid, "Bob's Malicious Update");
            };

            await expect(call()).to.be.rejectedWith(/not found|access denied|unauthorized/i);
        })
    })

    describe("User Context in Agent Operations", () => {
        let userClient: Ad4mClient;
        let userDid: string;

        before(async () => {
            const user = await mint("test_user_ops");
            userClient = user.client;
            userDid = user.did;
        })

        it("should return correct agent status for user", async () => {
            const status = await userClient.agent.status();
            expect(status.did).to.equal(userDid);
            expect(status.isUnlocked).to.be.true;
        })

        it("should handle agent operations in user context", async () => {
            // This test will be expanded once we implement multi-user agent service
            // For now, just verify the user context is maintained
            const agent = await userClient.agent.me();
            expect(agent.did).to.equal(userDid);
        })
    })

    describe("No email and password sign-up", () => {
        it("has no user.create or user.login method, for the operator or anyone", async () => {
            const params = { email: "nobody@example.com", password: "password123" };
            for (const token of ["admin123", undefined]) {
                for (const method of ["user.create", "user.login", "user.verifyEmail", "user.requestVerification", "user.emailTest"]) {
                    const reply = await rawCall(apiPort, method, params, { token });
                    expect(reply.error, `${method} as ${token ?? "anonymous"}: ${JSON.stringify(reply)}`).to.exist;
                    expect(reply.error.code).to.equal(404);
                    expect(reply.error.message).to.match(/Unknown type/);
                }
            }
            // And no account came of it.
            expect((await adminAd4mClient!.runtime.listUsers()).some((u) => u.email === params.email)).to.equal(false);
        })
    })
})
