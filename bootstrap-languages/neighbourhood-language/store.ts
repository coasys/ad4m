/**
 * Writing a neighbourhood to the bootstrap store gateway.
 *
 * The gateway is write once: a POST of a key it holds answers `400 Key already
 * exists`. A neighbourhood's key is the hash of its content, so publishing the
 * same neighbourhood again meets that answer; it also meets it when the first
 * POST was stored but its answer was lost. Only the stored content decides
 * whether that is a success.
 */

/** The part of an axiod answer or error that matters here. */
export interface HttpAnswer {
    status?: number;
    data?: any;
}

/** The two calls the store makes (axiod's `post` and `get`, which throw on a non-2xx answer). */
export interface Http {
    post(url: string, body: object): Promise<HttpAnswer>;
    get(url: string): Promise<HttpAnswer>;
}

/** The answer of a failed call: axiod's error carries it in `response`. */
function failedAnswer(e: any): HttpAnswer | null {
    const response = e?.response ?? e;
    return typeof response?.status === "number" ? response : null;
}

function isKeyExists(answer: HttpAnswer | null): boolean {
    return answer?.status === 400 && typeof answer.data === "string" && answer.data.trim() === "Key already exists";
}

/** The expression the gateway holds under `key`, or null when it cannot be read. */
async function readStored(http: Http, gateway: string, key: string): Promise<any> {
    const located = await http.get(`${gateway}?key=${encodeURIComponent(key)}`);
    const url = located.data?.url;
    if (typeof url !== "string") return null;
    const stored = (await http.get(url)).data;
    if (typeof stored !== "string") return stored ?? null;
    try {
        return JSON.parse(stored);
    } catch {
        return null;
    }
}

/**
 * Store the signed neighbourhood expression `expression` under `key` and
 * return the expression the gateway holds under it afterwards.
 *
 * A key that already exists counts as stored only when the expression there
 * holds the same data by the same author. Both data are the signer's (it sorts the keys), so
 * their JSON compares exactly. The signature and time are those of the first
 * publish, so they are not compared. Every other failure, and a key that
 * holds something else, throws.
 */
export async function storeNeighbourhood(http: Http, gateway: string, key: string, expression: any): Promise<any> {
    let answer: HttpAnswer | null;
    try {
        answer = await http.post(gateway, { key, value: JSON.stringify(expression) });
    } catch (e: any) {
        answer = failedAnswer(e);
        if (!isKeyExists(answer)) throw e;
    }
    if (!isKeyExists(answer)) {
        if (typeof answer?.status === "number" && answer.status >= 200 && answer.status < 300) return expression;
        throw new Error(`Storing neighbourhood ${key} failed: gateway answered ${answer?.status}`);
    }

    const stored = await readStored(http, gateway, key);
    if (JSON.stringify(stored?.data) !== JSON.stringify(expression.data)) {
        throw new Error(`Storing neighbourhood ${key} failed: the gateway holds another value under that key`);
    }
    // A retry has the same author: the same neighbourhood stored by another agent is not this publish.
    if (stored.author !== expression.author) {
        throw new Error(`Storing neighbourhood ${key} failed: another agent published it`);
    }
    return stored;
}
