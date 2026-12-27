import type { RenewResult } from "../generated/api/RenewResult";

/** How long before the host's stored `exp` the helper asks for a new token (the platform's tokens live 600 s). */
export const RENEW_MARGIN_SECONDS = 120;
/** The first wait after a failed attempt; it doubles up to the maximum. */
export const RETRY_FIRST_MS = 2_000;
export const RETRY_MAX_MS = 30_000;

export interface KeepEntitlementFreshOptions {
    /** Gets a fresh entitlement token: the platform's `GET /v1/entitlement` with the person's session. */
    fetchEntitlement: () => Promise<string>;
    /** Presents it to the host: `HostClient.renew`. */
    renew: (entitlement: string) => Promise<RenewResult>;
    /**
     * The `exp` (unix seconds) the host holds now, from the join or an earlier renew. Without
     * it the first renewal runs at once.
     */
    exp?: number;
    /** Seconds before `exp` to renew. Default `RENEW_MARGIN_SECONDS`. */
    marginSeconds?: number;
    /** Called with each failed attempt; the helper retries by itself. */
    onError?: (error: unknown) => void;
}

/**
 * Keeps a tenant's entitlement fresh on a pool host: renews at `exp - margin`, and retries
 * with a growing wait when the fetch or the renewal fails. A host that keeps no `exp` for its
 * tenants answers `exp: null`, and the helper stops. Returns a function that stops it.
 */
export function keepEntitlementFresh(options: KeepEntitlementFreshOptions): () => void {
    const margin = (options.marginSeconds ?? RENEW_MARGIN_SECONDS) * 1000;
    let stopped = false;
    let timer: ReturnType<typeof setTimeout> | undefined;
    let failures = 0;

    const schedule = (ms: number) => {
        timer = setTimeout(() => void attempt(), Math.max(0, ms));
    };

    const attempt = async () => {
        if (stopped) return;
        try {
            const result = await options.renew(await options.fetchEntitlement());
            if (stopped) return;
            failures = 0;
            if (result.exp === null) return;
            schedule(result.exp * 1000 - margin - Date.now());
        } catch (error) {
            if (stopped) return;
            options.onError?.(error);
            const wait = Math.min(RETRY_FIRST_MS * 2 ** failures, RETRY_MAX_MS);
            failures += 1;
            schedule(wait);
        }
    };

    schedule(options.exp === undefined ? 0 : options.exp * 1000 - margin - Date.now());
    return () => {
        stopped = true;
        clearTimeout(timer);
    };
}
