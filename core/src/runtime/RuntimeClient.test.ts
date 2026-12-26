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
                hostingIndex: "https://hosting-dev.coasys.app",
                identityStore: { url: "https://store-dev.coasys.app", keys: ["public-key"] },
                linkServer: "https://links.test",
                bootstrapStoreGateway: "https://gateway.test",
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
