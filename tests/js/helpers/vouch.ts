// A vouching service on 127.0.0.1 for the suites that need a vouched identity (the identity
// services' vouching service is TypeScript elsewhere). It implements the contract the identity
// store calls: `POST /api/vouch/redeem {token, did}` with the store's bearer credential answers a
// note for `did`, and `GET /api/vouch/key` the key that signs it. Any token is good.
//
// With `unytJoin` set it also answers the identity services' `POST /api/unyt/join
// {agentKey, email, did, audience, issuedAt}`: a request without an `X-Coasys-Membrane` header is
// `membrane-required` (401). It checks the agent signature as the identity services do
// (`unytAgentSignatureError`): `X-Unyt-Agent-Signature` is the Unyt agent key's Ed25519
// signature of the raw body, `did` is set, `audience` is this service's origin and `issuedAt` is
// within 300 s of now; else `agent-signature-invalid` (403). Any other request gets what
// `unytJoin` returns, or once the refusal `refuseNextUnytJoin` set. It does not check the
// membrane's signature; the identity services do. A refusal has the body of theirs:
// `{error: {code, message}, correlationId}`.
//
// A note is `{did, method, time, voucher, sig}`; `sig` is a proof value (`z` + base58btc) of the
// Ed25519 signature over `JCS({did, method, time, voucher, domain: "coasys:vouch"})`
// (`ad4m-identity-core/src/vouch.rs`).
import { createPrivateKey, createPublicKey, randomBytes, sign, verify } from "node:crypto";
import { createServer, type Server } from "node:http";
import type { AddressInfo } from "node:net";

const ALPHABET = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

/** `bytes` in base58btc. */
export function base58(bytes: Uint8Array): string {
    let n = BigInt("0x" + Buffer.from(bytes).toString("hex"));
    let out = "";
    while (n > 0n) {
        out = ALPHABET[Number(n % 58n)] + out;
        n /= 58n;
    }
    for (const byte of bytes) {
        if (byte !== 0) break;
        out = "1" + out;
    }
    return out;
}

/** The canonical JSON (RFC 8785) of a flat object of strings and integers. */
function jcs(value: Record<string, string | number>): string {
    return (
        "{" +
        Object.keys(value)
            .sort()
            .map((key) => `${JSON.stringify(key)}:${JSON.stringify(value[key])}`)
            .join(",") +
        "}"
    );
}

/** The bearer credential the test store sends (`VOUCH_CREDENTIAL`). */
export const VOUCH_CREDENTIAL = "test-store-credential";

/** A refusal of identity services: their status and error code. */
export interface UnytRefusal {
    status: number;
    code: string;
    message: string;
    correlationId: string;
}

/** A join request the service took: what the executor posted, its agent signature verified. */
export interface UnytJoinRequest {
    agentKey: string;
    email: string;
    did: string;
    audience: string;
    issuedAt: number;
    membrane: string;
}

/** How far `issuedAt` of a join request may be from now, in seconds. */
const UNYT_JOIN_MAX_SKEW_S = 300;

/** The 32-byte Ed25519 key of a Holochain AgentPubKey: `u` + base64url of 39 bytes, prefix `84 20 24`. */
function agentPublicKey(agentKey: string): Buffer | null {
    if (!agentKey.startsWith("u")) return null;
    const raw = Buffer.from(agentKey.slice(1), "base64url");
    if (raw.length !== 39 || raw[0] !== 0x84 || raw[1] !== 0x20 || raw[2] !== 0x24) return null;
    return raw.subarray(3, 35);
}

/**
 * Why the agent signature of a join request does not hold, or `null` when it does: `signature`
 * (the `X-Unyt-Agent-Signature` value) must be the Ed25519 signature of `raw` by the body's
 * `agentKey`, `did` must be set, `audience` must be `origin`, and `issuedAt` within
 * `UNYT_JOIN_MAX_SKEW_S` of now.
 */
export function unytAgentSignatureError(raw: Buffer, signature: unknown, origin: string): string | null {
    let body: Record<string, unknown>;
    try {
        body = JSON.parse(raw.toString());
    } catch {
        return "body: not JSON";
    }
    const key = typeof body.agentKey === "string" ? agentPublicKey(body.agentKey) : null;
    if (!key) return "agentKey: not a Holochain agent key";
    if (typeof signature !== "string" || !/^[A-Za-z0-9_-]+$/.test(signature)) return "signature: no base64url X-Unyt-Agent-Signature";
    const sig = Buffer.from(signature, "base64url");
    if (sig.length !== 64) return `signature: ${sig.length} bytes, not 64`;
    const publicKey = createPublicKey({
        key: Buffer.concat([Buffer.from("302a300506032b6570032100", "hex"), key]),
        format: "der",
        type: "spki",
    });
    if (!verify(null, raw, publicKey, sig)) return "signature: does not verify with agentKey over the body";
    if (typeof body.did !== "string" || !body.did) return "did: missing";
    if (body.audience !== origin) return `audience: ${JSON.stringify(body.audience)} is not ${origin}`;
    if (typeof body.issuedAt !== "number" || !Number.isInteger(body.issuedAt)) return "issuedAt: not unix seconds";
    if (Math.abs(Math.floor(Date.now() / 1000) - body.issuedAt) > UNYT_JOIN_MAX_SKEW_S) return "issuedAt: too far from now";
    return null;
}

export class VouchingService {
    /** Answers `POST /api/unyt/join`: the joining proof of the request's agent key. Unset, the route is 404. */
    unytJoin: ((request: UnytJoinRequest) => unknown) | null = null;
    /** The join requests that carried a membrane header and a valid agent signature and were not refused, in order. */
    readonly unytJoins: UnytJoinRequest[] = [];
    /** The refusal the next join request with a membrane and a valid agent signature gets instead of `unytJoin`'s answer; cleared when sent. */
    private unytRefusal: UnytRefusal | null = null;
    private readonly privateKey = createPrivateKey({
        key: Buffer.concat([Buffer.from("302e020100300506032b657004220420", "hex"), randomBytes(32)]),
        format: "der",
        type: "pkcs8",
    });
    /** The vouching key as the store lists it (`VOUCH_KEYS`): a multikey. */
    readonly multikey: string;
    private server: Server | null = null;
    url = "";

    constructor() {
        const spki = createPublicKey(this.privateKey).export({ type: "spki", format: "der" });
        const raw = spki.subarray(spki.length - 32);
        this.multikey = "z" + base58(Buffer.concat([Buffer.from([0xed, 0x01]), raw]));
    }

    static async start(): Promise<VouchingService> {
        const service = new VouchingService();
        await service.listen();
        return service;
    }

    /** The settings that make an identity store admit by this service. */
    storeEnv(): Record<string, string> {
        return {
            IDENTITY_SERVICES: this.url,
            VOUCH_CREDENTIAL: VOUCH_CREDENTIAL,
            VOUCH_KEYS: this.multikey,
        };
    }

    /** Refuses the next join request with a membrane and a valid agent signature with `status` and `code`; the refusal it will send. */
    refuseNextUnytJoin(status: number, code: string, message: string): UnytRefusal {
        this.unytRefusal = { status, code, message, correlationId: `corr-${randomBytes(8).toString("hex")}` };
        return this.unytRefusal;
    }

    /** Whether a refusal set by `refuseNextUnytJoin` is still to be sent. */
    get unytRefusalPending(): boolean {
        return this.unytRefusal !== null;
    }

    /** A token this service redeems. */
    token(): string {
        return `token-${randomBytes(8).toString("hex")}`;
    }

    private note(did: string) {
        const statement = { did, method: "email", time: Math.floor(Date.now() / 1000), voucher: `did:key:${this.multikey}` };
        const bytes = Buffer.from(jcs({ ...statement, domain: "coasys:vouch" }));
        return { ...statement, sig: "z" + base58(sign(null, bytes, this.privateKey)) };
    }

    private listen(): Promise<void> {
        this.server = createServer((req, res) => {
            const reply = (status: number, body?: unknown) => {
                res.writeHead(status, { "content-type": "application/json" });
                res.end(body === undefined ? undefined : JSON.stringify(body));
            };
            const refuse = ({ status, code, message, correlationId }: UnytRefusal) =>
                reply(status, { error: { code, message }, correlationId });
            if (req.method === "GET" && req.url === "/api/vouch/key") {
                return reply(200, { keyId: `did:key:${this.multikey}`, publicKeyMultibase: this.multikey });
            }
            if (req.method === "POST" && req.url === "/api/unyt/join" && this.unytJoin) {
                const membrane = req.headers["x-coasys-membrane"];
                if (typeof membrane !== "string" || !membrane) {
                    return refuse({ status: 401, code: "membrane-required", message: "no membrane header", correlationId: `corr-${randomBytes(8).toString("hex")}` });
                }
                const chunks: Buffer[] = [];
                req.on("data", (chunk) => chunks.push(chunk));
                req.on("end", () => {
                    const raw = Buffer.concat(chunks);
                    const invalid = unytAgentSignatureError(raw, req.headers["x-unyt-agent-signature"], this.url);
                    if (invalid) {
                        return refuse({ status: 403, code: "agent-signature-invalid", message: invalid, correlationId: `corr-${randomBytes(8).toString("hex")}` });
                    }
                    const refusal = this.unytRefusal;
                    if (refusal) {
                        this.unytRefusal = null;
                        return refuse(refusal);
                    }
                    try {
                        const { agentKey, email, did, audience, issuedAt } = JSON.parse(raw.toString());
                        if (typeof email !== "string") return reply(400);
                        const request = { agentKey, email, did, audience, issuedAt, membrane };
                        this.unytJoins.push(request);
                        reply(200, this.unytJoin!(request));
                    } catch (e) {
                        refuse({ status: 502, code: "joining-failed", message: String(e), correlationId: `corr-${randomBytes(8).toString("hex")}` });
                    }
                });
                return;
            }
            if (req.method === "POST" && req.url === "/api/vouch/redeem") {
                if (req.headers.authorization !== `Bearer ${VOUCH_CREDENTIAL}`) return reply(401);
                const chunks: Buffer[] = [];
                req.on("data", (chunk) => chunks.push(chunk));
                req.on("end", () => {
                    try {
                        const { token, did } = JSON.parse(Buffer.concat(chunks).toString());
                        if (typeof token !== "string" || typeof did !== "string") return reply(400);
                        reply(200, this.note(did));
                    } catch {
                        reply(400);
                    }
                });
                return;
            }
            reply(404);
        });
        return new Promise((resolve) => {
            this.server!.listen(0, "127.0.0.1", () => {
                this.url = `http://127.0.0.1:${(this.server!.address() as AddressInfo).port}`;
                resolve();
            });
        });
    }

    async stop(): Promise<void> {
        const server = this.server;
        this.server = null;
        if (server) await new Promise<void>((resolve) => server.close(() => resolve()));
    }
}
