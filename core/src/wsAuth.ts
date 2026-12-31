/** RFC 6455 `tchar`: the characters a WebSocket subprotocol value may hold. */
const SUBPROTOCOL_TOKEN = /^[!#$%&'*+\-.^_`|~0-9A-Za-z]+$/

/** The only protocol the executor names in the upgrade reply. */
export const AUTH_PROTOCOL = 'ad4m.auth'

/** Prefix of the protocol that carries the token. The reply never names this one. */
export const TOKEN_PROTOCOL_PREFIX = 'ad4m.token.'

/** Whether `token` can be one subprotocol value. `=`, `/`, a space and a comma cannot. */
export function tokenFitsSubprotocol(token: string): boolean {
    return token.length > 0 && SUBPROTOCOL_TOKEN.test(token)
}

/** Which dial `/health` allows. A body with no `wsAuth` array is the query form. */
export type WsAuthMode = 'query' | 'subprotocol'

/**
 * The dial `/health` selects. An executor that does not list `subprotocol`
 * (the recorded `{"status":"ok"}` answer) stays on the query form, so the
 * client never offers `ad4m.auth` to a host that would ignore it.
 */
export function wsAuthMode(body: unknown): WsAuthMode {
    if (!body || typeof body !== 'object') return 'query'
    const listed = (body as { wsAuth?: unknown }).wsAuth
    if (!Array.isArray(listed)) return 'query'
    return listed.includes('subprotocol') ? 'subprotocol' : 'query'
}

/** What `new WebSocket` is called with. No `protocols`: one argument, the query form. */
export interface WsDial {
    url: string
    protocols?: [typeof AUTH_PROTOCOL, string]
}

/**
 * `mode` `subprotocol` and a token that fits: no query, the two protocols.
 * Anything else, including a token that does not fit: `?token=` when there is a token.
 */
export function planWsDial(wsUrl: string, token: string | undefined, mode: WsAuthMode): WsDial {
    if (token && mode === 'subprotocol' && tokenFitsSubprotocol(token)) {
        return { url: wsUrl, protocols: [AUTH_PROTOCOL, TOKEN_PROTOCOL_PREFIX + token] }
    }
    const tokenParam = token ? `?token=${encodeURIComponent(token)}` : ''
    return { url: `${wsUrl}${tokenParam}` }
}
