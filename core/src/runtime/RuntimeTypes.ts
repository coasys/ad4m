import { PerspectiveExpression } from "../perspectives/Perspective";
import { ExceptionType } from "../Exception";
import type { UniverseDescriptor } from "../generated/api/UniverseDescriptor";

export class SentMessage {
    recipient: string;
    message: PerspectiveExpression;
}

export class RuntimeInfo {
    ad4mExecutorVersion: string;
    /** The commit the executor was built from, or null when the build could not tell. */
    ad4mExecutorCommit: string | null;
    isInitialized: Boolean;
    isUnlocked: Boolean;
    /** Optional executor features a client can test for, e.g. `hostingAutoPayout`
     * (the `hosting.payout*` RPCs). */
    features: string[];
    /** The universe this executor runs on: its name, the hash of the bootstrap seed it
     * uses, and the service URLs in use. */
    universe: UniverseDescriptor;
}

export class ExceptionInfo {
    title: string;
    message: string;
    type: ExceptionType;
    addon?: string;
}

export class NotificationInput {
    description: string;
    appName: string;
    appUrl: string;
    appIconPath: string;

    // This is a query which will be executed on every perspective change.
    // All matched unbound variables will be part of the triggerMatch, i.e.
    // the content that will be sent to the launcher via event push
    // and to the webhook.
    trigger: string;

    // List Perspectives this Notification is active on.
    perspectiveIds: string[];

    // URL to which the notification matches will be sent via POST
    webhookUrl: string;

    // Authentication bearer token to be sent via POST to the webhookUrl.
    webhookAuth: string;
}

// What `updateNotification` takes. Without `webhookAuth` the executor keeps the stored
// credential, and refuses the update if `webhookUrl` changes too: the credential goes only
// to the webhook it was set for. An empty `webhookAuth` clears it.
export type NotificationUpdate = Omit<NotificationInput, 'webhookAuth'> & { webhookAuth?: string };

export class Notification {
    id: string;    
    granted: boolean;
    description: string;
    appName: string;
    appUrl: string;
    appIconPath: string;
    trigger: string;
    perspectiveIds: string[];
    webhookUrl: string;
    // Whether a webhook credential is set. The executor never returns the credential.
    hasWebhookAuth: boolean;
    ownerDid: string;
}

export class TriggeredNotification {
    notification: Notification;
    perspectiveId: string;
    triggerMatch: string;
}

export class ImportStats {
    total: number;
    imported: number;
    failed: number;
    omitted: number;
    errors: string[];
}

export class ImportResult {
    perspectives: ImportStats;
    links: ImportStats;
    expressions: ImportStats;
    perspectiveDiffs: ImportStats;
    notifications: ImportStats;
    aiEndpoints: ImportStats;
    models: ImportStats;
    defaultModels: ImportStats;
    tasks: ImportStats;
    friends: ImportStats;
    trustedAgents: ImportStats;
    knownLinkLanguages: ImportStats;
}

export class UserStatistics {
    email: string;
    did: string;
    lastSeen?: string;
    perspectiveCount: number;
    remainingCredits: string;
    freeAccess: boolean;
    hotWalletAddress?: string;
}

export class HostingUserInfo {
    /** The hosted account's DID: the key of its credits, wallet and free access. */
    did: string;
    /** The email the operator gave the account, when it has one. */
    email?: string;
    remainingCredits: string;
    /** The wallet address the account proved: payments from it are credited to the account. */
    hotWalletAddress?: string;
    freeAccess: boolean;
    /**
     * An address the account asked to bind and has not proved: it is bound once a payment from
     * the address carries `code` in its note, and nothing is credited by it before.
     */
    pendingHotWallet?: { address: string; code: string };

    constructor(did: string, email: string | undefined, remainingCredits: string, hotWalletAddress?: string, freeAccess: boolean = false, pendingHotWallet?: { address: string; code: string }) {
        this.pendingHotWallet = pendingHotWallet;
        this.did = did;
        this.email = email;
        this.remainingCredits = remainingCredits;
        this.hotWalletAddress = hotWalletAddress;
        this.freeAccess = freeAccess;
    }
}

export class PaymentRequestResult {
    success: boolean;
    amountHOT: string;

    constructor(success: boolean, amountHOT: string) {
        this.success = success;
        this.amountHOT = amountHOT;
    }
}

export class ComputeLogEntry {
    id: number;
    agentDid: string;
    email?: string;
    timestamp: string;
    operation: string;
    summary?: string;
    cost: number;
    creditsAfter: number;

    constructor(id: number, agentDid: string, email: string | undefined, timestamp: string, operation: string, cost: number, creditsAfter: number, summary?: string) {
        this.id = id;
        this.agentDid = agentDid;
        this.email = email;
        this.timestamp = timestamp;
        this.operation = operation;
        this.cost = cost;
        this.creditsAfter = creditsAfter;
        this.summary = summary;
    }
}
