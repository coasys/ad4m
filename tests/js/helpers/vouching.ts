// A vouching service for the suites that need a vouched identity without the identity services'
// worker: it implements the redeem contract the identity store calls (`POST /api/vouch/redeem`
// with the store's bearer credential), and signs the note the way identity-services'
// `src/vouch/note.ts` does (`JCS({did, method, time, voucher} + {domain: "coasys:vouch"})`,
// Ed25519, a proof value). It vouches for any identity that presents a token it was given.
import { createHash, createPrivateKey, createPublicKey, sign } from "crypto";
import http from "http";
import type { AddressInfo } from "net";

const ALPHABET = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

export function base58(bytes: Uint8Array): string {
    let n = BigInt("0x" + (Buffer.from(bytes).toString("hex") || "0"));
    let out = "";
    while (n > 0n) {
        out = ALPHABET[Number(n % 58n)] + out;
        n /= 58n;
    }
    for (const b of bytes) {
        if (b !== 0) break;
        out = "1" + out;
    }
    return out;
}

/** The bearer credential the store sends. */
export const VOUCH_CREDENTIAL = "membrane-e2e-store-credential";

export class VouchingService {
    private server: http.Server | null = null;
    private readonly privateKey = createPrivateKey({
        key: Buffer.concat([
            Buffer.from("302e020100300506032b657004220420", "hex"),
            createHash("sha256").update("membrane e2e vouching key").digest(),
        ]),
        format: "der",
        type: "pkcs8",
    });
    private readonly given = new Set<string>();
    /** The vouching key as a multikey, as `VOUCH_KEYS` lists it. */
    readonly multikey: string;
    url = "";

    constructor() {
        const spki = createPublicKey(this.privateKey).export({ format: "der", type: "spki" });
        this.multikey = "z" + base58(Buffer.concat([Buffer.from([0xed, 0x01]), spki.subarray(spki.length - 32)]));
    }

    /** Makes `token` redeemable. */
    give(token: string) {
        this.given.add(token);
    }

    async start(): Promise<void> {
        this.server = http.createServer((req, res) => {
            const chunks: Buffer[] = [];
            req.on("data", (c) => chunks.push(c));
            req.on("end", () => this.answer(req, res, Buffer.concat(chunks).toString("utf8")));
        });
        await new Promise<void>((resolve) => this.server!.listen(0, "127.0.0.1", resolve));
        this.url = `http://127.0.0.1:${(this.server!.address() as AddressInfo).port}`;
    }

    async stop(): Promise<void> {
        await new Promise<void>((resolve) => (this.server ? this.server.close(() => resolve()) : resolve()));
        this.server = null;
    }

    private note(did: string) {
        const statement = { did, method: "email", time: Math.floor(Date.now() / 1000), voucher: `did:key:${this.multikey}` };
        // JCS of flat string and integer members: keys in order, no spaces.
        const signed = { ...statement, domain: "coasys:vouch" };
        const text = JSON.stringify(Object.fromEntries(Object.entries(signed).sort(([a], [b]) => (a < b ? -1 : 1))));
        return { ...statement, sig: "z" + base58(sign(null, Buffer.from(text, "utf8"), this.privateKey)) };
    }

    private answer(req: http.IncomingMessage, res: http.ServerResponse, body: string) {
        const reply = (status: number, value?: unknown) => {
            res.writeHead(status, { "content-type": "application/json" });
            res.end(value === undefined ? "" : JSON.stringify(value));
        };
        if (req.method === "GET" && req.url === "/api/vouch/key") {
            return reply(200, { keyId: `did:key:${this.multikey}`, publicKeyMultibase: this.multikey });
        }
        if (req.method === "POST" && req.url === "/api/vouch/redeem") {
            if (req.headers.authorization !== `Bearer ${VOUCH_CREDENTIAL}`) return reply(401);
            const { token, did } = JSON.parse(body) as { token: string; did: string };
            return this.given.has(token) ? reply(200, this.note(did)) : reply(410);
        }
        return reply(404);
    }
}
