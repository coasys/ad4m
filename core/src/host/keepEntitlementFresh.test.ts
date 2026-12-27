import {
    keepEntitlementFresh,
    RENEW_MARGIN_SECONDS,
    RETRY_FIRST_MS,
    RETRY_MAX_MS,
} from "./keepEntitlementFresh";

const T0 = 1_800_000_000; // unix seconds

/** Moves the fake clock and lets each attempt's promises settle. */
const advance = (ms: number) => jest.advanceTimersByTimeAsync(ms);
const nowSeconds = () => Math.floor(Date.now() / 1000);

describe("keepEntitlementFresh", () => {
    beforeEach(() => {
        jest.useFakeTimers({ now: T0 * 1000 });
    });
    afterEach(() => {
        jest.useRealTimers();
    });

    it("renews at exp minus the margin, then again before the next exp", async () => {
        const renewed: string[] = [];
        let n = 0;
        keepEntitlementFresh({
            exp: T0 + 600,
            fetchEntitlement: async () => `token-${++n}`,
            renew: async (token) => {
                renewed.push(token);
                return { exp: nowSeconds() + 600 };
            },
        });
        await advance((600 - RENEW_MARGIN_SECONDS) * 1000 - 1);
        expect(renewed).toEqual([]);
        await advance(1);
        expect(renewed).toEqual(["token-1"]);
        // The new exp is 600 s after the first renewal: the next one is 480 s later.
        await advance((600 - RENEW_MARGIN_SECONDS) * 1000 - 1);
        expect(renewed).toHaveLength(1);
        await advance(1);
        expect(renewed).toEqual(["token-1", "token-2"]);
    });

    it("renews at once when it does not know the exp", async () => {
        const renew = jest.fn(async () => ({ exp: T0 + 600 }));
        keepEntitlementFresh({ fetchEntitlement: async () => "t", renew });
        await advance(0);
        expect(renew).toHaveBeenCalledTimes(1);
    });

    it("retries a failed attempt with a growing wait, capped, then goes on at the new exp", async () => {
        const errors: unknown[] = [];
        let calls = 0;
        const times: number[] = [];
        keepEntitlementFresh({
            exp: T0 + 130,
            fetchEntitlement: async () => {
                times.push(Date.now());
                if (++calls <= 7) throw new Error("platform down");
                return "ok";
            },
            renew: async () => ({ exp: nowSeconds() + 600 }),
            onError: (e) => errors.push(e),
        });
        await advance(10_000); // the first attempt: 130 - 120 = 10 s
        await advance(RETRY_MAX_MS * 8);
        expect(errors).toHaveLength(7);
        const gaps = times.slice(1).map((t, i) => t - times[i]);
        expect(gaps.slice(0, 6)).toEqual([
            RETRY_FIRST_MS,
            RETRY_FIRST_MS * 2,
            RETRY_FIRST_MS * 4,
            RETRY_FIRST_MS * 8,
            RETRY_MAX_MS,
            RETRY_MAX_MS,
        ]);
        expect(calls).toBe(8);
    });

    it("retries when the host refuses the token", async () => {
        const errors: unknown[] = [];
        let refuse = true;
        const renew = jest.fn(async () => {
            if (refuse) throw new Error("entitlement-refused: held");
            return { exp: T0 + 1200 };
        });
        keepEntitlementFresh({ fetchEntitlement: async () => "t", renew, onError: (e) => errors.push(e) });
        await advance(0);
        expect(errors).toHaveLength(1);
        refuse = false;
        await advance(RETRY_FIRST_MS);
        expect(renew).toHaveBeenCalledTimes(2);
        expect(errors).toHaveLength(1);
    });

    it("stops when the host keeps no exp", async () => {
        const renew = jest.fn(async () => ({ exp: null }));
        keepEntitlementFresh({ fetchEntitlement: async () => "t", renew });
        await advance(0);
        expect(jest.getTimerCount()).toBe(0);
        await advance(10_000_000);
        expect(renew).toHaveBeenCalledTimes(1);
    });

    it("stops when asked, even with a timer pending", async () => {
        const renew = jest.fn(async () => ({ exp: T0 + 600 }));
        const stop = keepEntitlementFresh({ exp: T0 + 600, fetchEntitlement: async () => "t", renew });
        stop();
        expect(jest.getTimerCount()).toBe(0);
        await advance(1_000_000);
        expect(renew).not.toHaveBeenCalled();
    });
});
