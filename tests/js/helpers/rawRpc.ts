import WebSocket from "ws";

/** One raw RPC on a fresh socket, with `token` when given: the SDK has no call for a method
 *  the executor does not have. Rejects when the socket closes before the reply, or when none
 *  comes within `timeoutMs`; resolves with the reply frame (result or error). */
export function rawCall(
    port: number,
    type: string,
    params: unknown,
    { headers = {}, token, timeoutMs = 10_000 }: { headers?: Record<string, string>; token?: string; timeoutMs?: number } = {},
): Promise<any> {
    return new Promise<any>((resolve, reject) => {
        const query = token === undefined ? "" : `?token=${encodeURIComponent(token)}`;
        const ws = new WebSocket(`ws://127.0.0.1:${port}/api/v1/ws${query}`, { headers });
        let replied = false;
        const timer = setTimeout(() => {
            ws.terminate();
            reject(new Error(`no reply to ${type} within ${timeoutMs} ms`));
        }, timeoutMs);
        ws.on("open", () => ws.send(JSON.stringify({ id: "raw", type, params })));
        ws.on("message", (data) => {
            let reply: any;
            try {
                reply = JSON.parse(String(data));
            } catch (e) {
                clearTimeout(timer);
                ws.terminate();
                reject(new Error(`${type}: unreadable reply: ${e}`));
                return;
            }
            if (reply.id === "raw") {
                replied = true;
                clearTimeout(timer);
                ws.close();
                resolve(reply);
            }
        });
        ws.on("close", (code, reason) => {
            if (replied) return;
            clearTimeout(timer);
            reject(new Error(`socket closed before the reply to ${type}: ${code} ${String(reason)}`));
        });
        ws.on("error", (e) => {
            clearTimeout(timer);
            reject(e);
        });
    });
}
