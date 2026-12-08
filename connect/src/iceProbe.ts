/**
 * The "Test TURN/STUN" probe of the Calls tab, and the masking the tab shows
 * the configured ICE servers with.
 *
 * A probe is one `RTCPeerConnection` per server URL: `iceTransportPolicy:
 * "relay"` for `turn:`/`turns:` (only a real allocation answers) and `"all"`
 * for `stun:` — so a `relay` candidate proves the TURN server allocated for
 * this browser and a `srflx` one that STUN mapped it. ICE candidate errors
 * (`onicecandidateerror`) carry the server's own answer: 401 is a wrong or
 * expired credential; an unreachable port produces no events at all, which is
 * what the gather deadline tells apart from a slow one.
 */

/** One configured ICE server entry, as the app's boot config or the stored "Calls" setting holds it. */
export interface IceServerSettingLike {
    /** `stun:`/`turn:`/`turns:` endpoints of this entry. */
    urls?: string | string[];
    /** Fixed TURN username. */
    username?: string;
    /** Fixed TURN credential. */
    credential?: string;
    /** The relay's shared secret (coturn `static-auth-secret`): only the executor mints a credential from it — a page probe cannot. */
    secret?: string;
}

/** What a probe of one URL answered. */
export interface IceProbeOutcome {
    /** The endpoint probed. */
    url: string;
    /** `'turn'` for `turn:`/`turns:` (probed with `iceTransportPolicy: "relay"`), `'stun'` otherwise. */
    kind: "turn" | "stun";
    /**
     * `relay`: the TURN server allocated for this browser. `srflx`: STUN mapped it.
     * `error`: the ICE agent reported a failure (the server answered, or refused credentials).
     * `none`: the gather ended with no candidate and no error — no answer within the deadline.
     */
    result: "relay" | "srflx" | "error" | "none";
    /** The gathered candidate's address, or the error's text. */
    detail: string;
    /** Why this probe's answer is not the whole story (e.g. a `secret` entry the executor mints for). */
    note?: string;
}

/** A `RTCPeerConnection` constructor — injectable so tests can drive a fake. */
export type PeerConnectionFactory = (config: RTCConfiguration) => RTCPeerConnection;

const SECRET_NOTE =
    "credential minted per call by the executor — this probe ran without one; " +
    "an authentication failure here does not mean calls would fail";

/** The URLs of an entry, normalized to a list. */
export function urlsOf(server: unknown): string[] {
    const urls = (server as IceServerSettingLike | null)?.urls;
    return (Array.isArray(urls) ? urls : typeof urls === "string" ? [urls] : []).filter(
        (url): url is string => typeof url === "string" && url.length > 0,
    );
}

/** `turn:`/`turns:` endpoints are TURN; everything else is probed as STUN. */
export function probeKind(url: string): "turn" | "stun" {
    return url.startsWith("turn:") || url.startsWith("turns:") ? "turn" : "stun";
}

/** The ICE candidate's own address (`candidate:… <ip> <port> typ …`), for the report. */
function candidateAddress(candidate: RTCIceCandidate): string {
    if (candidate.address) return candidate.port ? `${candidate.address}:${candidate.port}` : candidate.address;
    const fields = (candidate.candidate ?? "").split(" ");
    const [ip, port] = [fields[4], fields[5]];
    return ip ? (port ? `${ip}:${port}` : ip) : "(gathered)";
}

/** The cause a failure most likely has, from the ICE error's code and text. */
function errorCause(error: { errorCode?: number; errorText?: string; url?: string }): string {
    const code = error.errorCode ?? 0;
    const text = (error.errorText ?? "").trim();
    if (code === 401 || code === 403)
        return `${code} — the server rejected the credential (wrong or expired)`;
    if (code >= 700 && code < 800)
        return `${code} — the server refused the allocation${text ? `: ${text}` : ""}`;
    if (code) return `${code}${text ? ` — ${text}` : ""}`;
    return text || "gathering failed";
}

/**
 * Probe one ICE server URL. Resolves with the best thing the gather saw: a
 * `relay` or `srflx` candidate, an ICE error, or nothing inside `deadlineMs`.
 * Never rejects.
 */
export async function probeIceUrl(
    server: IceServerSettingLike,
    url: string,
    deadlineMs = 5000,
    createPC: PeerConnectionFactory = (config) => new RTCPeerConnection(config),
): Promise<IceProbeOutcome> {
    const kind = probeKind(url);
    // A `secret` entry means the executor mints the credential per call — the
    // fixed `credential` beside it is not what calls would use.
    const note = kind === "turn" && server.secret ? SECRET_NOTE : undefined;
    const iceServer: RTCIceServer = { urls: [url] };
    if (typeof server.username === "string") iceServer.username = server.username;
    if (typeof server.credential === "string") iceServer.credential = server.credential;

    let pc: RTCPeerConnection;
    try {
        pc = createPC({ iceServers: [iceServer], iceTransportPolicy: kind === "turn" ? "relay" : "all" });
    } catch (error) {
        return { url, kind, note, result: "error", detail: String(error) };
    }
    try {
        return await new Promise<IceProbeOutcome>((resolve) => {
            let settled = false;
            const errors: { errorCode?: number; errorText?: string; url?: string }[] = [];
            const finish = (outcome: Omit<IceProbeOutcome, "url" | "kind" | "note">) => {
                if (settled) return;
                settled = true;
                resolve({ url, kind, note, ...outcome });
            };
            // A data channel is enough to start ICE gathering — no media needed.
            pc.createDataChannel("probe");
            pc.onicecandidate = ({ candidate }) => {
                if (!candidate) {
                    // End-of-candidates: errors beat silence.
                    finish(errors.length
                        ? { result: "error", detail: errorCause(errors[0]) }
                        : { result: "none", detail: "gathering finished with no candidates" });
                    return;
                }
                const fields = (candidate.candidate ?? "").split(" ");
                const type = fields[fields.indexOf("typ") + 1];
                if (type === "relay") finish({ result: "relay", detail: candidateAddress(candidate) });
                else if (type === "srflx" && kind === "stun") finish({ result: "srflx", detail: candidateAddress(candidate) });
            };
            pc.onicecandidateerror = (event) => {
                errors.push(event as RTCPeerConnectionIceErrorEvent);
            };
            pc.onicegatheringstatechange = () => {
                if (pc.iceGatheringState === "complete") {
                    finish(errors.length
                        ? { result: "error", detail: errorCause(errors[0]) }
                        : { result: "none", detail: "gathering finished with no candidates" });
                }
            };
            setTimeout(() => {
                finish(errors.length
                    ? { result: "error", detail: errorCause(errors[0]) }
                    : {
                          result: "none",
                          detail: `no answer in ${Math.round(deadlineMs / 1000)}s — the port is blocked or the server is down`,
                      });
            }, deadlineMs);
            void pc.createOffer()
                .then((offer) => pc.setLocalDescription(offer))
                .catch((error) => finish({ result: "error", detail: String(error) }));
        });
    } finally {
        try { pc.close(); } catch { /* already closed */ }
    }
}

/**
 * Probe every URL of every entry of `servers` (the effective list), in
 * parallel. One outcome per URL; entries without `urls` get a `none` row so a
 * malformed entry is visible rather than silently skipped.
 */
export function probeIceServers(
    servers: unknown[],
    deadlineMs = 5000,
    createPC?: PeerConnectionFactory,
): Promise<IceProbeOutcome[]> {
    const jobs: Promise<IceProbeOutcome>[] = [];
    for (const entry of servers) {
        const server = (entry ?? {}) as IceServerSettingLike;
        const urls = urlsOf(server);
        if (!urls.length) {
            jobs.push(Promise.resolve({
                url: "(entry without urls)", kind: "stun" as const,
                result: "none" as const, detail: "this entry has no urls and is ignored",
            }));
            continue;
        }
        for (const url of urls) jobs.push(probeIceUrl(server, url, deadlineMs, createPC));
    }
    return Promise.all(jobs);
}

/** The redacted marker masking a credential or secret. */
const MASK = "***";

/**
 * `servers` (the effective list, a JSON string or parsed array) with every
 * `credential` and `secret` value replaced — safe to display. Returns `""`
 * when there is nothing to show; unparsable JSON passes through untouched.
 */
export function maskIceServers(servers: string | unknown[] | null | undefined): string {
    if (servers === null || servers === undefined || servers === "") return "";
    let parsed: unknown = servers;
    if (typeof servers === "string") {
        try { parsed = JSON.parse(servers); } catch { return servers; }
    }
    if (!Array.isArray(parsed)) return JSON.stringify(parsed, null, 2);
    if (!parsed.length) return "";
    const masked = parsed.map((entry) => {
        if (typeof entry !== "object" || entry === null) return entry;
        const copy = { ...(entry as Record<string, unknown>) };
        if (typeof copy.credential === "string" && copy.credential) copy.credential = MASK;
        if (typeof copy.secret === "string" && copy.secret) copy.secret = MASK;
        return copy;
    });
    return JSON.stringify(masked, null, 2);
}
