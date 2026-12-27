import { HostClient } from "./HostClient";
import type { ApiClient } from "../apiClient";

/** An `ApiClient` that records the calls it gets and sends nothing. */
function recorder(baseUrl: string) {
    const calls: Array<{ method: string; params: unknown }> = [];
    const api = {
        getBaseUrl: () => baseUrl,
        call: async (method: string, params: unknown) => {
            calls.push({ method, params });
            return {};
        },
    } as unknown as ApiClient;
    return { api, calls };
}

describe("HostClient", () => {
    it("sends the join handle of an earlier attempt with the retry", async () => {
        const { api, calls } = recorder("http://127.0.0.1:12000");
        const host = new HostClient("http://127.0.0.1:12000", "token", api);

        await host.join("did:scid:coasys:1:abc", "coasys:offer:1:x", "secret", "handle-1");

        expect(calls).toEqual([
            {
                method: "host.join",
                params: {
                    didScid: "did:scid:coasys:1:abc",
                    offer: "coasys:offer:1:x",
                    inviteSecret: "secret",
                    joinHandle: "handle-1",
                    entitlement: null,
                },
            },
        ]);
    });

    it("sends no handle for a first attempt", async () => {
        const { api, calls } = recorder("http://localhost:12000");
        const host = new HostClient("http://localhost:12000", "token", api);

        await host.join("did:scid:coasys:1:abc", "coasys:offer:1:x");

        expect((calls[0].params as any).joinHandle).toBeNull();
        expect((calls[0].params as any).inviteSecret).toBeNull();
    });

    it("sends the entitlement token of the account with a join", async () => {
        const { api, calls } = recorder("http://localhost:12000");
        const host = new HostClient("http://localhost:12000", "token", api);

        await host.join("did:scid:coasys:1:abc", "coasys:offer:1:x", undefined, undefined, "a.b.c");

        expect((calls[0].params as any).entitlement).toBe("a.b.c");
    });

    it.each([
        "http://127.0.0.1:12000",
        "http://localhost:12000",
        "ws://[::1]:12000",
        "http://tenant.localhost:12000",
        "https://host.example.com",
        "wss://host.example.com/path",
    ])("calls a host at %s", async (url) => {
        const { api, calls } = recorder(url);
        await new HostClient(url, "token", api).info();
        expect(calls).toHaveLength(1);
    });

    it.each(["http://host.example.com", "ws://203.0.113.7:12000", "http://10.0.0.5:12000"])(
        "refuses a plain connection to %s before it sends the token",
        async (url) => {
            const { api, calls } = recorder(url);
            const host = new HostClient(url, "token", api);

            await expect(host.join("did:scid:coasys:1:abc", "coasys:offer:1:x", "secret")).rejects.toThrow(
                /https:\/\/ or wss:\/\//,
            );
            await expect(host.info()).rejects.toThrow(/https:\/\/ or wss:\/\//);
            expect(calls).toEqual([]);
        },
    );
});
