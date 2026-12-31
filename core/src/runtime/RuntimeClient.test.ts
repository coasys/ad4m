import { ApiClient } from "../apiClient"
import type { RuntimeInfo as WireRuntimeInfo } from "../generated/api/RuntimeInfo"
import { RuntimeClient } from "./RuntimeClient"
import type { RuntimeInfo } from "./RuntimeTypes"

describe("RuntimeClient.info universe wire contract", () => {
    it("preserves generated runtime metadata without inventing a narrower contract", async () => {
        const wire: WireRuntimeInfo = {
            ad4mExecutorVersion: "test",
            ad4mExecutorCommit: null,
            isInitialized: false,
            isUnlocked: false,
            features: ["hostingAutoPayout"],
            universe: {
                name: "development",
                seedHash: "sha256:test",
                holochainBootstrap: "https://bootstrap.test",
                holochainRelay: "https://relay.test",
                identityStore: { url: "https://store-dev.coasys.app", keys: ["public-key"] },
                linkServer: "https://links.test",
                bootstrapStoreGateway: "https://gateway.test",
                identityServices: "https://services.test",
                unytTrustedSigners: ["test-signer"],
            },
        }
        // Compile-time regression: generated RPC results must remain assignable to the public SDK.
        const publicInfo: RuntimeInfo = wire
        const call = jest.fn().mockResolvedValue(wire)
        const api = { call } as unknown as ApiClient
        const runtime = new RuntimeClient("ws://unused", undefined, api)
        await expect(runtime.info()).resolves.toEqual(publicInfo)
        expect(call).toHaveBeenCalledWith("runtime.info", {})
    })
})

describe("RuntimeClient.unytJoin", () => {
    it("sends the email the Coasys ID was vouched with, and replace only when given", async () => {
        const result = { agentKey: "uhCAk", networkSeed: "seed", dnaHash: "uhC0k", reinstalling: false }
        const call = jest.fn().mockResolvedValue(result)
        const runtime = new RuntimeClient("ws://unused", undefined, { call } as unknown as ApiClient)
        await expect(runtime.unytJoin("person@example.com")).resolves.toEqual(result)
        expect(call).toHaveBeenLastCalledWith("runtime.unytJoin", { email: "person@example.com" })
        await runtime.unytJoin("person@example.com", true)
        expect(call).toHaveBeenLastCalledWith("runtime.unytJoin", { email: "person@example.com", replace: true })
    })
})
