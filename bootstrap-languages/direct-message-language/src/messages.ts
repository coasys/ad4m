/**
 * The messages of an inbox, as the links of its perspective.
 *
 * A message is one link from the recipient: `<recipient DID>
 * ad4m://message <literal:json:...>`, whose target holds the message as the
 * sender signed it (a PerspectiveExpression), and which the sender signs as
 * a LinkExpression. A sender commits such links to the recipient's inbox
 * (perspective-commit) or signals them while the recipient is online
 * (telepresence); the recipient reads them back with perspective-sync. Each
 * link travels and rests sealed to the recipient's DID: the network holds
 * only ciphertext.
 */

import { bytesToHex, hexToBytes, sealToDid, type SealedBox } from "./seal.ts";

export const MESSAGE_PREDICATE = "ad4m://message";

/** The most bytes of one message link's JSON: the DNA takes 256 KiB of ciphertext. */
export const MAX_MESSAGE_BYTES = 256 * 1024 - 16;

export interface LinkExpression {
    author: string;
    timestamp: string;
    data: { source: string; predicate?: string | null; target: string };
    proof: { signature: string; key: string; [extra: string]: unknown };
}

export interface PerspectiveExpression {
    author: string;
    timestamp: string;
    data: { links: LinkExpression[] };
    proof: { signature: string; key: string; [extra: string]: unknown };
}

const LITERAL_JSON = "literal:json:";

/** The message a message link carries, or why `link` is not a message to `recipientDid`. */
export function messageOf(link: LinkExpression, recipientDid: string): PerspectiveExpression {
    if (!link || typeof link !== "object" || !link.data || !link.proof || typeof link.author !== "string") {
        throw new Error("a message is a LinkExpression");
    }
    if (link.data.source !== recipientDid) {
        throw new Error(`a message link starts at the recipient ${recipientDid}`);
    }
    if (link.data.predicate !== MESSAGE_PREDICATE) {
        throw new Error(`a message link has the predicate ${MESSAGE_PREDICATE}`);
    }
    if (typeof link.data.target !== "string" || !link.data.target.startsWith(LITERAL_JSON)) {
        throw new Error("a message link targets a literal:json: of the message");
    }
    const message = JSON.parse(decodeURIComponent(link.data.target.slice(LITERAL_JSON.length)));
    if (!message || typeof message.author !== "string" || !message.data || !Array.isArray(message.data.links)) {
        throw new Error("a message is a PerspectiveExpression");
    }
    if (message.author !== link.author) {
        throw new Error("a message link is signed by the message's author");
    }
    return message as PerspectiveExpression;
}

/** Seals `link` to `recipientDid` once it checks out as a message to that recipient. */
export function sealMessage(link: LinkExpression, recipientDid: string): SealedBox {
    messageOf(link, recipientDid);
    const plaintext = new TextEncoder().encode(JSON.stringify(link));
    if (plaintext.length > MAX_MESSAGE_BYTES) {
        throw new Error(`a message takes at most ${MAX_MESSAGE_BYTES} bytes; this one takes ${plaintext.length}`);
    }
    return sealToDid(recipientDid, plaintext);
}

/**
 * The message link in `sealed`, opened with `openSealed` (the host's
 * `agentOpenSealed`, which answers hex), or why it is not one.
 */
export function openMessage(
    sealed: SealedBox,
    recipientDid: string,
    openSealed: (sealed: SealedBox) => string,
): LinkExpression {
    const json = new TextDecoder().decode(hexToBytes(openSealed(sealed)));
    const link = JSON.parse(json) as LinkExpression;
    messageOf(link, recipientDid);
    return link;
}

/** The message links of `sealed` this agent opens; a box that does not open is logged and left out. */
export function openMessages(
    sealed: SealedBox[],
    recipientDid: string,
    openSealed: (sealed: SealedBox) => string,
): LinkExpression[] {
    const links: LinkExpression[] = [];
    for (const box of sealed) {
        try {
            links.push(openMessage(box, recipientDid, openSealed));
        } catch (e) {
            console.warn(`direct-message-language: left out a message that does not open: ${e}`);
        }
    }
    return links;
}

export { bytesToHex, type SealedBox };
