// Local agent-language — stores agent expressions locally.
//
// Each agent expression holds a DID, public perspective links, and
// optional direct-message language reference. Two storage modes, chosen
// once in init() from the language settings, like local/language-language.js:
//
// - Default (no `storagePath` setting): ad4m:host storageGet/storagePut,
//   so an executor can only resolve its own agents' profiles.
// - Shared (`{"storagePath": "<dir>"}`): files `agent-<did>.json` in <dir>,
//   through the optional File I/O extension (readStorageFile /
//   writeStorageFile), so executors pointed at the same directory resolve
//   each other's profiles (agent.byDID, did:// expressions). <dir> must
//   exist and lie inside the executor's working directory.
//
// The language also serves the identity interface (docs-src/language-interface-spec.md,
// section 5.8) on an identity store, by `httpFetch` to the `storeUrl` language setting: one store
// route per call, the request and reply shapes, the error mapping and the `wait` handling of
// centralized-agent-language (rust-impl/src/store.rs). It signs nothing and holds no key.
// Profiles stay in the KV or the shared directory; the store holds no profile of this language.
import {
    agentDid,
    agentCreateSignedExpression,
    httpFetch,
    languageSettings,
    readStorageFile,
    storageGet,
    storagePut,
    writeStorageFile,
} from "ad4m:host";

export const name = "local-agent-store";
export const version = "0.3.0";

// Shared directory, or "" for KV mode.
let storagePath = "";

function readSettings() {
    try {
        const parsed = JSON.parse(languageSettings() || "null");
        return parsed && typeof parsed === "object" ? parsed : {};
    } catch (_) {
        return {};
    }
}

function filePath(key) {
    return (storagePath + "/" + key + ".json").replace(/\/+/g, "/");
}

export async function init() {
    const settings = readSettings();
    storagePath = typeof settings.storagePath === "string" ? settings.storagePath : "";
}
export function interactions() { return []; }
export async function teardown() {}

export async function expressionCreate(content) {
    if (!content || !content.did || !content.perspective) {
        throw new Error("Agent expression requires did and perspective fields");
    }

    const myDid = agentDid();
    if (content.did !== myDid) {
        throw new Error("Can only create agent expressions for own DID");
    }

    // Strip proof.valid/invalid from perspective links (match production behaviour)
    if (content.perspective && content.perspective.links) {
        content.perspective.links = content.perspective.links.map(function(link) {
            if (link.proof) {
                delete link.proof.valid;
                delete link.proof.invalid;
            }
            return link;
        });
    }

    const expression = JSON.stringify(agentCreateSignedExpression(content));
    const key = "agent-" + content.did;
    if (storagePath) writeStorageFile(filePath(key), expression);
    else storagePut(key, expression);
    return content.did;
}

export async function expressionGet(did) {
    const key = "agent-" + did;
    try {
        const raw = storagePath ? readStorageFile(filePath(key)) : storageGet(key);
        if (!raw) return null;
        return JSON.parse(raw);
    } catch (_) {
        return null;
    }
}

// ---------------------------------------------------------------------------------------------
// Identity interface
// ---------------------------------------------------------------------------------------------

const REQUEST_HEADER = "X-Coasys-Request";
// The header of a pre-join inbox read: base64url(JCS(PreInboxAuth)).
const PRE_INBOX_HEADER = "X-Coasys-Inbox";
const DID_PREFIX = "did:scid:coasys:1:";
// A log page holds at most 256 events (of 64 KiB each) and the head: the largest reply a store
// gives. The language passes it to `httpFetch` as `maxBytes` and checks the length again.
const LOG_PAGE_EVENTS = 256;
const MAX_REPLY_BYTES = (LOG_PAGE_EVENTS + 1) * 64 * 1024;
const HASH_TEXT_MAX = 47;
const BASE58 = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";
const B64URL = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_";
const FORBIDDEN_REASONS = [
    "vouch", "pow", "claim", "signer", "secret", "bound", "cosig", "writer", "store",
];

// A refusal crosses the runtime as an error whose message is the refusal as JSON
// (IdentityErrorCode in ad4m-ldk); the executor reads it back.
function refuse(code) {
    return new Error(JSON.stringify(code));
}

function invalid(reason) {
    return refuse({ code: "invalid", reason: reason });
}

function unavailable() {
    return refuse({ code: "unavailable" });
}

function isObject(value) {
    return value !== null && typeof value === "object" && !Array.isArray(value);
}

function isHead(value) {
    return isObject(value)
        && typeof value.scid === "string"
        && Number.isSafeInteger(value.seq) && value.seq >= 0
        && typeof value.hash === "string"
        && Number.isSafeInteger(value.time) && value.time >= 0
        && typeof value.store === "string"
        && typeof value.sig === "string";
}

function utf8(text) {
    return new TextEncoder().encode(text);
}

// The store settings, read on every call.
function storeUrl() {
    const url = readSettings().storeUrl;
    return typeof url === "string" ? url : "";
}

function parseIPv4(text) {
    const parts = text.split(".");
    if (parts.length !== 4) return null;
    const octets = [];
    for (const part of parts) {
        if (!/^(0|[1-9][0-9]{0,2})$/.test(part) || Number(part) > 255) return null;
        octets.push(Number(part));
    }
    return octets;
}

// True when the host is `localhost` or a loopback address (127.0.0.0/8, ::1).
function isLoopbackHost(host) {
    if (host.toLowerCase() === "localhost") return true;
    const v4 = parseIPv4(host);
    if (v4) return v4[0] === 127;
    if (!/^[0-9a-fA-F:]+$/.test(host) || host.indexOf(":") < 0) return false;
    const halves = host.split("::");
    if (halves.length > 2) return false;
    const groups = (half) => (half === "" ? [] : half.split(":"));
    const head = groups(halves[0]);
    const tail = halves.length === 2 ? groups(halves[1]) : [];
    if (halves.length === 1 && head.length !== 8) return false;
    if (halves.length === 2 && head.length + tail.length > 7) return false;
    const all = head.concat(tail);
    if (!all.every((g) => /^[0-9a-fA-F]{1,4}$/.test(g))) return false;
    const zeros = halves.length === 2 ? 8 - all.length : 0;
    const full = head.concat(new Array(zeros).fill("0"), tail).map((g) => parseInt(g, 16));
    return full.length === 8 && full.every((g, i) => g === (i === 7 ? 1 : 0));
}

// True when the language may call a store at `url`: `https`, or plain `http` to a loopback
// address only. Plain `http` across a network would let anyone on the path change every answer.
function transportAllowed(url) {
    const at = url.indexOf("://");
    if (at < 0) return false;
    const scheme = url.slice(0, at).toLowerCase();
    const rest = url.slice(at + 3);
    // The host's `fetch` ends the authority at a backslash too.
    const authority = rest.split(/[\/\\?#]/)[0];
    const hostPort = authority.slice(authority.lastIndexOf("@") + 1);
    if (hostPort === "") return false;
    if (scheme === "https") return true;
    if (scheme !== "http") return false;
    const host = hostPort.startsWith("[")
        ? hostPort.slice(1).split("]")[0]
        : hostPort.split(":")[0];
    return isLoopbackHost(host);
}

// A path segment: unreserved characters and `:` stay, so the path a signer signs (DIDs, SCIDs,
// multikeys, offer ids) is the path the store receives.
function segment(text) {
    let out = "";
    for (const b of utf8(String(text))) {
        const c = String.fromCharCode(b);
        if (/[A-Za-z0-9\-_.~:]/.test(c)) out += c;
        else out += "%" + (b < 16 ? "0" : "") + b.toString(16).toUpperCase();
    }
    return out;
}

function base64url(bytes) {
    let out = "";
    for (let i = 0; i < bytes.length; i += 3) {
        const n = (bytes[i] << 16) | ((bytes[i + 1] || 0) << 8) | (bytes[i + 2] || 0);
        const chars = Math.min(3, bytes.length - i) + 1;
        for (let j = 0; j < chars; j++) out += B64URL[(n >> (18 - 6 * j)) & 63];
    }
    return out;
}

// The JCS text of a JSON value (RFC 8785): members sorted by UTF-16 code units. A float or an
// integer past 2^53 - 1 has no canonical form here, as in ad4m-hash-chain.
function canonicalJson(value) {
    if (value === null) return "null";
    if (typeof value === "boolean" || typeof value === "string") return JSON.stringify(value);
    if (typeof value === "number") {
        if (!Number.isSafeInteger(value)) throw invalid("malformed");
        return JSON.stringify(value);
    }
    if (Array.isArray(value)) return "[" + value.map(canonicalJson).join(",") + "]";
    if (isObject(value)) {
        const members = Object.keys(value)
            .filter((k) => value[k] !== undefined)
            .sort()
            .map((k) => JSON.stringify(k) + ":" + canonicalJson(value[k]));
        return "{" + members.join(",") + "}";
    }
    throw invalid("malformed");
}

// A header value: base64url(JCS(value)), for a SignedRequest and a PreInboxAuth.
function encodeHeader(value) {
    let text;
    try {
        text = canonicalJson(value);
    } catch (_) {
        throw invalid("request");
    }
    return base64url(utf8(text));
}

// The bytes of a base58 text, or null when it is not base58.
function base58Decode(text) {
    const bytes = [];
    for (const ch of text) {
        let carry = BASE58.indexOf(ch);
        if (carry < 0) return null;
        for (let i = 0; i < bytes.length; i++) {
            carry += bytes[i] * 58;
            bytes[i] = carry & 0xff;
            carry >>= 8;
        }
        while (carry > 0) {
            bytes.push(carry & 0xff);
            carry >>= 8;
        }
    }
    for (const ch of text) {
        if (ch !== BASE58[0]) break;
        bytes.push(0);
    }
    return bytes.reverse();
}

// The SCID of a did:scid:coasys:1 (a base58 sha2-256 multihash); anything else is `invalid`.
function scidOf(did) {
    if (typeof did === "string" && did.startsWith(DID_PREFIX)) {
        const scid = did.slice(DID_PREFIX.length);
        if (scid.length <= HASH_TEXT_MAX) {
            const bytes = base58Decode(scid);
            if (bytes && bytes.length === 34 && bytes[0] === 0x12 && bytes[1] === 32) return scid;
        }
    }
    throw invalid("did");
}

// The refusal an HTTP answer carries; statuses map one to one onto IdentityErrorCode.
function refusalOf(status, text) {
    let body = null;
    try {
        body = JSON.parse(text);
    } catch (_) { /* no JSON body */ }
    if (!isObject(body)) body = {};
    const error = typeof body.error === "string" ? body.error : null;
    const refuseInvalid = (fallback) => invalid(error !== null ? error : fallback);
    if (status === 400) {
        // The store's detail rides along with its code.
        if (error !== null && typeof body.detail === "string" && body.detail !== "") {
            return invalid(error + ": " + body.detail);
        }
        return invalid("malformed");
    }
    if (status === 403) {
        if (error !== null && FORBIDDEN_REASONS.includes(error)) {
            return refuse({ code: "forbidden", reason: error });
        }
        return refuseInvalid("forbidden");
    }
    if (status === 404) return refuse({ code: "not-found" });
    if (status === 409) {
        if (isHead(body.head)) return refuse({ code: "conflict", head: body.head });
        if (error === "key-taken") {
            return refuse({
                code: "key-taken",
                key: typeof body.key === "string" ? body.key : "",
            });
        }
        return refuseInvalid("conflict");
    }
    if (status === 410) {
        return refuse({ code: "gone", state: typeof body.state === "string" ? body.state : "gone" });
    }
    if (status === 413) return invalid("too-large");
    if (status === 429) {
        const scope = body.scope === "global" || body.scope === "identity" ? body.scope : "address";
        const retry = Number.isSafeInteger(body.retryAfter) && body.retryAfter >= 0
            ? body.retryAfter
            : 60;
        return refuse({ code: "rate-limited", scope: scope, retryAfterSec: retry });
    }
    if (status >= 500) return unavailable();
    return refuseInvalid("status-" + status);
}

// One request to the configured store; answers the raw reply `{status, body}`. Only a network
// failure fails here (`unavailable`), a store URL the language does not call (`invalid`
// `store-url`), and a reply body over MAX_REPLY_BYTES on any status (`invalid` `too-large`).
// `options`: `body` (a JSON value), `req` (a SignedRequest), `pre` (a PreInboxAuth), `query`
// (a list of `[name, value]`).
async function send(method, path, options) {
    const url = storeUrl();
    if (!transportAllowed(url)) throw invalid("store-url");
    const query = (options.query || []).map((q) => q[0] + "=" + segment(q[1]));
    const target = url.replace(/\/+$/, "") + path + (query.length ? "?" + query.join("&") : "");
    const headers = {};
    let body = "";
    if (options.body !== undefined) {
        headers["Content-Type"] = "application/json";
        body = canonicalJson(options.body);
    }
    if (options.req) headers[REQUEST_HEADER] = encodeHeader(options.req);
    if (options.pre) headers[PRE_INBOX_HEADER] = encodeHeader(options.pre);
    let reply;
    try {
        reply = await httpFetch(target, method, JSON.stringify(headers), body, MAX_REPLY_BYTES);
    } catch (e) {
        if (e && e.code === "too-large") throw invalid("too-large");
        throw unavailable();
    }
    const text = reply && typeof reply.body === "string" ? reply.body : "";
    if (text.length > MAX_REPLY_BYTES || utf8(text).length > MAX_REPLY_BYTES) {
        throw invalid("too-large");
    }
    return { status: reply.status, body: text };
}

function ok(status) {
    return status >= 200 && status < 300;
}

// Sends and answers the parsed body of a 2xx reply; any other status is its refusal.
async function call(method, path, options) {
    const reply = await send(method, path, options || {});
    if (!ok(reply.status)) throw refusalOf(reply.status, reply.body);
    try {
        return JSON.parse(reply.body === "" ? "null" : reply.body);
    } catch (_) {
        throw unavailable();
    }
}

// A read: `404` answers null.
async function read(path, options) {
    const reply = await send("GET", path, options || {});
    if (reply.status === 404) return null;
    if (!ok(reply.status)) throw refusalOf(reply.status, reply.body);
    try {
        return JSON.parse(reply.body);
    } catch (_) {
        throw unavailable();
    }
}

function wait(waitS) {
    const seconds = Number(waitS);
    return Number.isFinite(seconds) && seconds > 0 ? [["wait", String(Math.floor(seconds))]] : [];
}

// True when the JSON text of a reply names one member twice in some object: a parsed value
// keeps only the last of the two, so the executor could not see it.
function hasDuplicateMember(text) {
    const stack = [];
    let i = 0;
    const skipString = () => {
        const start = i;
        i++;
        while (text[i] !== '"') i += text[i] === "\\" ? 2 : 1;
        i++;
        return JSON.parse(text.slice(start, i));
    };
    while (i < text.length) {
        const c = text[i];
        if (c === "{") {
            stack.push({ keys: new Set(), expectKey: true });
            i++;
        } else if (c === "[") {
            stack.push(null);
            i++;
        } else if (c === "}" || c === "]") {
            stack.pop();
            i++;
        } else if (c === '"') {
            const top = stack[stack.length - 1];
            const value = skipString();
            if (top && top.expectKey) {
                if (top.keys.has(value)) return true;
                top.keys.add(value);
                top.expectKey = false;
            }
        } else {
            if (c === ",") {
                const top = stack[stack.length - 1];
                if (top) top.expectKey = true;
            }
            i++;
        }
    }
    return false;
}

export async function identityLog(did, from) {
    const path = "/v1/logs/" + segment(scidOf(did));
    const reply = await send("GET", path, { query: [["from", String(from || 0)]] });
    if (reply.status === 404) return null;
    if (!ok(reply.status)) throw refusalOf(reply.status, reply.body);
    let page;
    try {
        page = JSON.parse(reply.body);
    } catch (_) {
        throw unavailable();
    }
    if (!isObject(page) || !Array.isArray(page.events) || !isHead(page.head)) throw unavailable();
    if (page.events.length > LOG_PAGE_EVENTS) throw invalid("too-large");
    if (hasDuplicateMember(reply.body)) throw invalid("DuplicateMember");
    return page;
}

export async function identityHead(did) {
    return read("/v1/heads/" + segment(scidOf(did)));
}

export async function identityAppend(did, req) {
    const answer = await call("POST", "/v1/logs/" + segment(scidOf(did)) + "/events", { body: req });
    if (!isObject(answer) || !isHead(answer.head)) throw unavailable();
    return answer.head;
}

export async function identityKeyOwner(multikey, waitS) {
    return read("/v1/keys/" + segment(multikey), { query: wait(waitS) });
}

export async function identityPowParams() {
    return call("GET", "/v1/pow");
}

export async function identityAttachNote(did, token, req) {
    return call("POST", "/v1/notes/" + segment(scidOf(did)), {
        body: { token: token },
        req: req,
    });
}

export async function identityPutAgent(record, req) {
    if (!isObject(record) || typeof record.did !== "string") throw invalid("malformed");
    await call("PUT", "/v1/agents/" + segment(record.did), {
        body: record,
        req: req || undefined,
    });
}

export async function identityOpenOffer(offer) {
    if (!isObject(offer) || !isObject(offer.offer) || typeof offer.offer.scid !== "string") {
        throw invalid("malformed");
    }
    return call("POST", "/v1/offers/" + segment(offer.offer.scid), { body: offer });
}

export async function identityListOffers(did, req, waitS) {
    return call("GET", "/v1/offers/" + segment(scidOf(did)), {
        req: req,
        query: wait(waitS),
    });
}

export async function identityCancelOffer(did, offerId, req) {
    await call("DELETE", "/v1/offers/" + segment(scidOf(did)) + "/" + segment(offerId), {
        req: req,
    });
}

export async function identityClaimOffer(did, offerId, claim) {
    const path = "/v1/offers/" + segment(scidOf(did)) + "/" + segment(offerId) + "/claim";
    return call("POST", path, { body: claim });
}

export async function identityOfferState(did, offerId, key, waitS) {
    const path = "/v1/offers/" + segment(scidOf(did)) + "/" + segment(offerId) + "/state";
    return call("GET", path, { query: [["key", key]].concat(wait(waitS)) });
}

// The store path of an inbox: `/v1/inbox/pre/{pre}` or `/v1/inbox/{scid}/{keyId}`.
function inboxPath(address) {
    if (isObject(address) && typeof address.pre === "string") {
        return "/v1/inbox/pre/" + segment(address.pre);
    }
    if (isObject(address) && typeof address.scid === "string" && typeof address.keyId === "string") {
        return "/v1/inbox/" + segment(address.scid) + "/" + segment(address.keyId);
    }
    throw invalid("malformed");
}

// The headers an inbox read carries for `auth`: a SignedRequest holds `req`, a PreInboxAuth
// does not.
function authed(auth) {
    if (!isObject(auth)) throw invalid("malformed");
    return isObject(auth.req) ? { req: auth } : { pre: auth };
}

export async function identityInboxPut(address, write, req) {
    return call("PUT", inboxPath(address), { body: write, req: req });
}

export async function identityInboxList(address, auth, waitS, after) {
    const options = authed(auth);
    options.query = wait(waitS);
    if (after > 0) options.query.push(["after", String(after)]);
    return call("GET", inboxPath(address), options);
}

export async function identityInboxAck(address, id, auth) {
    await call("DELETE", inboxPath(address) + "/" + segment(id), authed(auth));
}

export async function identityGetRecord(did, req) {
    return read("/v1/private/" + segment(scidOf(did)), { req: req });
}

export async function identityPutRecord(did, record, req) {
    return call("PUT", "/v1/private/" + segment(scidOf(did)), { body: record, req: req });
}

export async function identityPostRequest(did, post, req) {
    return call("POST", "/v1/requests/" + segment(scidOf(did)), { body: post, req: req });
}

export async function identityListRequests(did, since, req) {
    return call("GET", "/v1/requests/" + segment(scidOf(did)), {
        req: req,
        query: [["since", String(since || 0)]],
    });
}

export async function identityDeleteRequest(did, id, req) {
    await call("DELETE", "/v1/requests/" + segment(scidOf(did)) + "/" + segment(id), {
        req: req,
    });
}
