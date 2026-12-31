// A vouching service on 127.0.0.1 for the suites that need a vouched identity (the identity
// services' vouching service is TypeScript elsewhere). It implements the contract the identity
// store calls: `POST /api/vouch/redeem {token, did}` with the store's bearer credential answers a
// note for `did`, and `GET /api/vouch/key` the key that signs it. Any token is good.
//
// With `unytJoin` set it also answers the identity services' `POST /api/unyt/join
// {agentKey, email}`: a request without an `X-Coasys-Membrane` header is `membrane-required`
// (401), any other gets what `unytJoin` returns, or once the refusal `refuseNextUnytJoin` set.
// It does not check the header's signature; the identity services do. A refusal has the body of
// theirs: `{error: {code, message}, correlationId}`.
//
// A note is `{did, method, time, voucher, sig}`; `sig` is a proof value (`z` + base58btc) of the
// Ed25519 signature over `JCS({did, method, time, voucher, domain: "coasys:vouch"})`
// (`ad4m-identity-core/src/vouch.rs`).
import { createPrivateKey, createPublicKey, randomBytes, sign } from "node:crypto";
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

/** A join request the service took: what the executor posted. */
export interface UnytJoinRequest {
    agentKey: string;
    email: string;
    membrane: string;
}

export class VouchingService {
    /** Answers `POST /api/unyt/join`: the joining proof of the request's agent key. Unset, the route is 404. */
    unytJoin: ((request: UnytJoinRequest) => unknown) | null = null;
    /** The join requests that carried a membrane header and were not refused, in order. */
    readonly unytJoins: UnytJoinRequest[] = [];
    /** The refusal the next membrane-carrying join request gets instead of `unytJoin`'s answer; cleared when sent. */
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

    /** Refuses the next membrane-carrying join request with `status` and `code`; the refusal it will send. */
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
                const refusal = this.unytRefusal;
                if (refusal) {
                    this.unytRefusal = null;
                    req.resume();
                    return refuse(refusal);
                }
                const chunks: Buffer[] = [];
                req.on("data", (chunk) => chunks.push(chunk));
                req.on("end", () => {
                    try {
                        const { agentKey, email } = JSON.parse(Buffer.concat(chunks).toString());
                        if (typeof agentKey !== "string" || typeof email !== "string") return reply(400);
                        const request = { agentKey, email, membrane };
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
