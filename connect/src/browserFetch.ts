/**
 * The `fetchImpl` of a browser-mode `Ad4mClient`.
 *
 * The web executor has no HTTP listener, so the one HTTP-shaped call the client makes —
 * `POST /api/v1/ai/transcription/feed` (`AIClient.feedTranscriptionStream`, binary audio
 * no WS frame carries) — routes to the Worker's `ai.transcriptionFeed` call op instead.
 * `call` is the tab's (relayed to the leader on a follower). Any other URL is a real
 * `fetch`: on the page's origin that is the app's own server, exactly what the client
 * would have asked.
 */

/** The headers of `init` as one lower-case record (`Headers` normalises them). */
function requestHeaders(init: RequestInit | undefined): Record<string, string> {
    const out: Record<string, string> = {};
    new Headers(init?.headers).forEach((value, key) => { out[key] = value; });
    return out;
}

export function makeBrowserFetch(
    call: (name: string, args?: unknown) => Promise<unknown>,
): typeof fetch {
    return async (input: RequestInfo | URL, init?: RequestInit): Promise<Response> => {
        const url = typeof input === 'string' ? input : input instanceof URL ? input.href : input.url;
        if (!url.endsWith('/api/v1/ai/transcription/feed')) {
            return fetch(input, init);
        }
        const streamIds = requestHeaders(init)['x-stream-ids']
            ?.split(',')
            .map((id) => id.trim())
            .filter(Boolean) ?? [];
        // `feedTranscriptionStream` posts an ArrayBuffer of Float32 samples; take it as a
        // view is fine — the call op structured-clones it to the Worker.
        const body = init?.body;
        const audio = body instanceof ArrayBuffer
            ? new Uint8Array(body)
            : body instanceof Uint8Array
              ? body
              : new Uint8Array(0);
        try {
            await call('ai.transcriptionFeed', { streamIds, audio });
            return new Response('"true"', {
                status: 200,
                headers: { 'Content-Type': 'application/json' },
            });
        } catch (error) {
            const message = String((error as Error)?.message ?? error);
            return new Response(JSON.stringify({ error: message, code: 500 }), {
                status: 500,
                headers: { 'Content-Type': 'application/json' },
            });
        }
    };
}
