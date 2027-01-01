/**
 * # Direct Message Language
 *
 * One agent's inbox, as a template: `recipient_did` names the agent, and
 * applying the template gives each agent a language (and a Holochain network)
 * of its own. It composes the standard capabilities
 * (docs-src/ad4m-social-conventions.md, "The DM inbox pattern"):
 *
 * - perspective-commit: a sender leaves message links in the inbox, where
 *   they wait while the recipient is offline.
 * - telepresence: a sender signals message links to the recipient while it
 *   is online, and reads its status; the recipient sets that status.
 * - perspective-sync: the recipient reads its inbox. Recipient only.
 *
 * A message link is sealed to the recipient's DID before it leaves the
 * sender (src/messages.ts), so the network holds only ciphertext and only
 * the recipient's executor, acting as the recipient, opens it.
 */

import {
    defineLanguage,
    agentDid,
    agentSign,
    agentOpenSealed,
    holochainRegisterDnas,
    holochainCall,
    emitTelepresenceSignal,
} from "@coasys/ad4m-ldk";
import { BUNDLE, DNA_ROLE, ZOME_NAME } from "./build/happ.js";
import {
    messageOf,
    openMessage,
    openMessages,
    sealMessage,
    type LinkExpression,
    type PerspectiveExpression,
    type SealedBox,
} from "./src/messages.ts";

//!@ad4m-template-variable
const recipient_did = "<not templated yet>";

const dnaBundle = Buffer.from(BUNDLE, "base64");

function call(fnName: string, payload: unknown = null): Promise<any> {
    return holochainCall(DNA_ROLE, ZOME_NAME, fnName, payload);
}

function onlyRecipient(what: string): void {
    if (agentDid() !== recipient_did) {
        throw new Error(`Only the recipient ${recipient_did} may ${what}`);
    }
}

/**
 * Registers the recipient's Holochain agent in this network, signed with the
 * recipient's DID key, so senders can signal it and ask for its status. Once
 * per agent: the DNA skips an agent it knows.
 */
async function ensureRegistered(): Promise<void> {
    if (await call("is_registered")) return;
    const payload: number[] = await call("recipient_agent_registration_payload");
    const signature = agentSign(Uint8Array.from(payload));
    await call("register_recipient_agent", Array.from(signature as ArrayLike<number>));
}

/** Seals each message link and hands the box to `send`. */
async function deliver(links: LinkExpression[], send: "send_inbox" | "send_p2p"): Promise<void> {
    const sealed = links.map((link) => sealMessage(link, recipient_did));
    for (const box of sealed) await call(send, box);
}

function open(box: SealedBox): string {
    return agentOpenSealed(box);
}

const language = defineLanguage({
    name: "direct-message-language",
    version: "0.2.0",
    isPublic: false,

    async init() {
        await holochainRegisterDnas([{ nick: DNA_ROLE, bundle: dnaBundle } as any]);
    },

    async teardown() {},

    commit: {
        async commit(diff) {
            if (diff.removals?.length) {
                throw new Error("An inbox takes no removals: nothing sent can be taken back");
            }
            await deliver(diff.additions as LinkExpression[], "send_inbox");
        },
    },

    sync: {
        async sync() {
            onlyRecipient("read the inbox");
            await ensureRegistered();
            const sealed: SealedBox[] = await call("fetch_inbox");
            return { additions: openMessages(sealed, recipient_did, open), removals: [] };
        },
        async render() {
            onlyRecipient("read the inbox");
            await ensureRegistered();
            const sealed: SealedBox[] = await call("inbox");
            return { links: openMessages(sealed, recipient_did, open) };
        },
        currentRevision() {
            return null;
        },
    },

    telepresence: {
        async setOnlineStatus(status) {
            onlyRecipient("set the status");
            await ensureRegistered();
            await call("set_status", JSON.stringify(status));
        },
        async getOnlineAgents() {
            const status: string | null = await call("get_status");
            return status ? [{ did: recipient_did, status: JSON.parse(status) }] : [];
        },
        async sendSignal(remoteDid, payload) {
            if (remoteDid !== recipient_did) {
                throw new Error(`This inbox signals only its recipient ${recipient_did}`);
            }
            await deliver((payload as PerspectiveExpression).data.links, "send_p2p");
            return {};
        },
        async sendBroadcast(payload) {
            // The recipient is the network's only listener.
            await deliver((payload as PerspectiveExpression).data.links, "send_p2p");
            return {};
        },
    },

    /**
     * A message signalled to the recipient: the zome kept it, sealed, on the
     * recipient's chain. The signal of a user's cell arrives as that user, so
     * the recipient opens it here and hands the message to the runtime.
     */
    async handleHolochainSignal(signal: any) {
        const sealed = signal?.payload?.direct_message as SealedBox | undefined;
        if (!sealed || agentDid() !== recipient_did) return;
        try {
            const link = openMessage(sealed, recipient_did, open);
            emitTelepresenceSignal(messageOf(link, recipient_did), recipient_did);
        } catch (e) {
            console.warn(`direct-message-language: a signalled message does not open: ${e}`);
        }
    },
});

export const {
    name,
    version,
    isPublic,
    init,
    teardown,
    perspectiveCommit,
    perspectiveSyncSync,
    perspectiveSyncRender,
    perspectiveSyncCurrentRevision,
    telepresenceSetOnlineStatus,
    telepresenceGetOnlineAgents,
    telepresenceSendSignal,
    telepresenceSendBroadcast,
    handleHolochainSignal,
} = language;

