/**
 * What a mesh connection changes in a peer's session description before it
 * applies it. In a mesh the browsers negotiate with each other, so no SFU
 * stands between one browser's description and another's reading of it.
 */

/** The receive limits Firefox puts on its video codecs (RFC 7741, RFC 9628). */
const RECEIVE_LIMITS = new Set(["max-fs", "max-fr"])

/**
 * `sdp` without the receive limits on VP9.
 *
 * WebKit on GStreamer creates its VP9 encoder only for a format that equals
 * "VP9, profile-id" exactly. Firefox's `max-fs` and `max-fr` make the format
 * unequal: WebKit negotiates VP9, creates no encoder, and sends no video. It
 * moves to VP9 when its VP8 encoder fails mid-call, which happens on a loaded
 * machine, so the limits cost a Firefox user the WebKit user's video. The
 * limits Firefox states (12288 macroblocks, about 3 megapixels, at 60 frames
 * per second) are above what a call's camera sends.
 */
export function withoutVp9ReceiveLimits(sdp: string): string {
    return sdp
        .split(/^(?=m=)/m)
        .map(withoutLimitsInSection)
        .join("")
}

/** One media section: payload types mean what its own `a=rtpmap` lines say. */
function withoutLimitsInSection(section: string): string {
    const vp9 = new Set(Array.from(section.matchAll(/^a=rtpmap:(\d+) VP9\//gim), (match) => match[1]))
    if (vp9.size === 0) return section
    return section.replace(
        /^a=fmtp:(\d+) ([^\r\n]*)(\r?\n|$)/gm,
        (line: string, payloadType: string, parameters: string, end: string) => {
            if (!vp9.has(payloadType)) return line
            const kept = parameters
                .split(";")
                // Parameter names are case-insensitive (RFC 8866).
                .filter((parameter) => !RECEIVE_LIMITS.has(parameter.split("=")[0].trim().toLowerCase()))
            return kept.length > 0 ? `a=fmtp:${payloadType} ${kept.join(";")}${end}` : ""
        },
    )
}
