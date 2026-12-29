// The local universe's bootstrap store gateway for a test that starts no `pnpm local up`: the real worker of
// bootstrap-store-gateway/ over an in-memory bucket, on the address the local seed names, with the seed's
// languages in it (what `pnpm local up` does with `wrangler dev --local`).
import http from "node:http";
import path from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const ROOT = path.join(path.dirname(fileURLToPath(import.meta.url)), "..", "..", "..");
const load = (file: string) => import(pathToFileURL(path.join(ROOT, file)).href);

export interface LocalGateway {
    url: string;
    /** What the gateway holds, by key. */
    stored: Map<string, string>;
    stop(): Promise<void>;
}

/** Serves the gateway at `gatewayUrl` (a loopback `http://127.0.0.1:<port>`) and publishes the local languages in it. */
export async function startLocalGateway(gatewayUrl: string): Promise<LocalGateway> {
    const worker = (await load("bootstrap-store-gateway/src/index.js")).default;
    const { publishLocalLanguages } = await load("bootstrap-languages/local/languages.mjs");
    const stored = new Map<string, string>();
    const bucket = {
        async put(key: string, value: string, options?: any) {
            if (options?.onlyIf?.etagDoesNotMatch === "*" && stored.has(key)) return null;
            stored.set(key, value);
            return { key };
        },
        async get(key: string) {
            return stored.has(key) ? { body: stored.get(key) } : null;
        },
    };
    const { port, hostname } = new URL(gatewayUrl);
    const server = http.createServer(async (req, res) => {
        const chunks: Buffer[] = [];
        for await (const chunk of req) chunks.push(chunk as Buffer);
        const body = chunks.length ? Buffer.concat(chunks) : undefined;
        const request = new Request(`http://${req.headers.host}${req.url}`, {
            method: req.method,
            headers: req.headers as Record<string, string>,
            body: req.method === "GET" || req.method === "HEAD" ? undefined : body,
        });
        const answer = await worker.fetch(request, { STORE: bucket });
        res.writeHead(answer.status, Object.fromEntries(answer.headers));
        res.end(Buffer.from(await answer.arrayBuffer()));
    });
    await new Promise<void>((resolve, reject) => {
        server.once("error", reject);
        server.listen(Number(port), hostname, resolve);
    });
    const stop = () => new Promise<void>((resolve) => { server.closeAllConnections(); server.close(() => resolve()); });
    try {
        await publishLocalLanguages(gatewayUrl);
    } catch (error) {
        // The caller gets no handle on a failure, so free the port here.
        await stop();
        throw error;
    }
    return { url: gatewayUrl, stored, stop };
}
