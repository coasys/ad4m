import { ApiClient } from "../apiClient";
import type { CreateInviteResult } from "../generated/api/CreateInviteResult";
import type { HostInfo } from "../generated/api/HostInfo";
import type { HostJoinStatus } from "../generated/api/HostJoinStatus";
import type { HostPolicyPatch } from "../generated/api/HostPolicyPatch";
import type { HostPolicyView } from "../generated/api/HostPolicyView";
import type { InviteView } from "../generated/api/InviteView";
import type { JoinResult } from "../generated/api/JoinResult";
import type { LeaveResult } from "../generated/api/LeaveResult";
import type { RemoveTenantResult } from "../generated/api/RemoveTenantResult";
import type { RenewResult } from "../generated/api/RenewResult";
import type { TenantUsage } from "../generated/api/TenantUsage";
import type { TenantView } from "../generated/api/TenantView";

/** Whether `hostname` (from a `URL`) names this machine: `localhost`, `127.0.0.0/8` or `::1`. */
function isLoopbackHost(hostname: string): boolean {
    const host = hostname.replace(/^\[|\]$/g, "").toLowerCase();
    return (
        host === "localhost" ||
        host.endsWith(".localhost") ||
        host === "::1" ||
        /^127(\.\d{1,3}){3}$/.test(host)
    );
}

/**
 * An executor as a host: a person joins it as a tenant with their `did:scid` identity, uses it,
 * and leaves keeping their data or deleting it.
 *
 * `info`, `join` and `joinStatus` are open to anyone. `usage` and `leave` are the tenant's own
 * (the session `joinStatus` reports active, logged in with its key). The policy, invite and
 * tenant calls are the operator's.
 */
export class HostClient {
    #apiClient: ApiClient;

    constructor(baseUrl: string, token?: string, sharedApiClient?: ApiClient) {
        this.#apiClient = sharedApiClient || new ApiClient(baseUrl, token);
    }

    /**
     * The client for one call. The host token and an invite secret travel in the clear on a
     * plain `http://` or `ws://` URL, so a host call refuses that for any machine but this one.
     * The check runs per call, not in the constructor: `Ad4mClient` builds a `HostClient` for
     * every connection, and a connection that makes no host call stays as it was.
     */
    #api(): ApiClient {
        const url = new URL(this.#apiClient.getBaseUrl());
        const plain = url.protocol === "http:" || url.protocol === "ws:";
        if (plain && !isLoopbackHost(url.hostname)) {
            throw new Error(
                `host calls need https:// or wss:// for ${url.hostname}: the token and invite secret would travel in the clear`,
            );
        }
        return this.#apiClient;
    }

    /**
     * What anyone may know of the host: who may sign up, its name, whether it is full.
     */
    async info(): Promise<HostInfo> {
        return this.#api().call("host.info", {});
    }

    /**
     * Starts a join. `offer` is the `coasys:offer:1:` string the person's identity made for this
     * host's device key; `inviteSecret` is the invite link's fragment when the host asks for one.
     * Answers at once with a handle: poll `joinStatus` until `active`. To retry a join that is
     * still pending, pass the handle the earlier attempt got as `joinHandle`: the host replaces a
     * pending join before it expires only for the attempt that holds its handle.
     * `entitlement` is the platform's entitlement token of the person's account (`GET
     * /v1/entitlement`): a host that is configured with the platform's keys refuses a join
     * without a valid one (`entitlement-required`, `entitlement-invalid`, `entitlement-refused`);
     * other hosts ignore it.
     */
    async join(
        didScid: string,
        offer: string,
        inviteSecret?: string,
        joinHandle?: string,
        entitlement?: string,
    ): Promise<JoinResult> {
        return this.#api().call("host.join", {
            didScid,
            offer,
            inviteSecret: inviteSecret ?? null,
            joinHandle: joinHandle ?? null,
            entitlement: entitlement ?? null,
        });
    }

    /** `pending`, `active`, `expired` or `failed` for a join handle. */
    async joinStatus(joinHandle: string): Promise<HostJoinStatus> {
        return this.#api().call("host.joinStatus", { joinHandle });
    }

    /** The calling tenant's usage. */
    async usage(): Promise<TenantUsage> {
        return this.#api().call("host.usage", {});
    }

    /** The calling tenant leaves; `keepData` false deletes its perspectives. */
    async leave(keepData: boolean): Promise<LeaveResult> {
        return this.#api().call("host.leave", { keepData });
    }

    /**
     * The calling tenant presents a fresh entitlement token (`GET /v1/entitlement`). A host that
     * keeps each tenant's entitlement `exp` refuses the tenant's calls with `entitlement-invalid:
     * expired` after it, until a renewal; the token is checked as `join` checks it. Answers the
     * `exp` the host keeps, or `null` for a host that keeps none. `keepEntitlementFresh` calls
     * this before `exp`.
     */
    async renew(entitlement: string): Promise<RenewResult> {
        return this.#api().call("host.renew", { entitlement });
    }

    /** The sign-up policy (operator). */
    async policy(): Promise<HostPolicyView> {
        return this.#api().call("host.policy", {});
    }

    /** Changes the policy; a field left out stays (operator). */
    async setPolicy(patch: HostPolicyPatch): Promise<HostPolicyView> {
        return this.#api().call("host.setPolicy", patch);
    }

    /** Makes an invite; its secret is shown once (operator). */
    async createInvite(expiresInDays?: number, note?: string): Promise<CreateInviteResult> {
        return this.#api().call("host.createInvite", {
            expiresInDays: expiresInDays ?? null,
            note: note ?? null,
        });
    }

    /** The invites, never their secrets (operator). */
    async listInvites(): Promise<InviteView[]> {
        return this.#api().call("host.listInvites", {});
    }

    /** Revokes an open invite (operator). */
    async revokeInvite(inviteId: string): Promise<boolean> {
        return this.#api().call("host.revokeInvite", { inviteId });
    }

    /** The tenants that are not deleted (operator). */
    async tenants(): Promise<TenantView[]> {
        return this.#api().call("host.tenants", {});
    }

    /**
     * Removes a detached tenant's record and its kept data (operator). A live tenant whose
     * identity is no `did:scid` (an email account from before key logins) is removed too: its
     * sessions and wallet key end and its data is deleted in one step.
     */
    async removeTenant(tenantId: string): Promise<RemoveTenantResult> {
        return this.#api().call("host.removeTenant", { tenantId });
    }
}
