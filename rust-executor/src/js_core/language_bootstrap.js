// Language Bootstrap JS
// Runs inside every per-language Deno runtime.
// Bridges raw Deno ops (from registered extensions) and the LanguageContext
// shape that language bundles expect.

// Polyfill Node.js Buffer on globalThis – many language bundles depend on it.
import { Buffer } from "node:buffer";
globalThis.Buffer = Buffer;

// A write that a service of the seed takes only with a membrane (every write to its
// bootstrap store gateway and link server, and a `did:key` agent record at its
// identity store) carries `X-Coasys-Membrane`: a pass of the identity store and a
// signature by the device key of the agent this call runs for
// (identity/membrane.rs). The language does not build it, so the bootstrap
// languages stay as they are. A write whose identity store refused the pass does
// not go out: the answer is the `401` a service gives, `membrane-required` and the
// store's reason. A write to the link server goes out without the header instead,
// because the server lets a member in without a pass; when it answers
// `membrane-required`, the answer carries the store's reason in place of `missing`.
// A write to the gateway carries the operator credential
// (`Authorization: Bearer`, from `AD4M_GATEWAY_TOKEN`) instead when that is set.
// Other requests go through unchanged.
{
    const plainFetch = globalThis.fetch;
    const bodyBytes = async (request, init) => {
        const body = init && init.body !== undefined && init.body !== null ? init.body : undefined;
        if (body === undefined) {
            return request ? new Uint8Array(await request.clone().arrayBuffer()) : new Uint8Array(0);
        }
        if (typeof body === "string") return new TextEncoder().encode(body);
        if (body instanceof ArrayBuffer) return new Uint8Array(body);
        if (ArrayBuffer.isView(body)) return new Uint8Array(body.buffer, body.byteOffset, body.byteLength);
        // A stream or a form has no bytes to hash before it is sent.
        return null;
    };
    globalThis.fetch = async function fetch(input, init) {
        const request = typeof Request !== "undefined" && input instanceof Request ? input : null;
        const method = String((init && init.method) || (request && request.method) || "GET").toUpperCase();
        if (method === "GET" || method === "HEAD" || method === "OPTIONS") {
            return plainFetch(input, init);
        }
        const bytes = await bodyBytes(request, init);
        if (bytes === null) return plainFetch(input, init);
        const url = request ? request.url : String(input);
        const { header, authorization, refused, bare } = await globalThis.__ad4mMembrane(method, url, bytes);
        const membraneRequired = (reason) =>
            new Response(JSON.stringify({ error: "membrane-required", reason }), {
                status: 401,
                headers: { "content-type": "application/json" },
            });
        if (refused) return membraneRequired(refused);
        if (bare) {
            const answer = await plainFetch(input, init);
            if (answer.status !== 401) return answer;
            const body = await answer.clone().json().catch(() => null);
            return body && body.error === "membrane-required" ? membraneRequired(bare) : answer;
        }
        if (!header && !authorization) return plainFetch(input, init);
        const headers = new Headers((init && init.headers) || (request && request.headers) || undefined);
        if (header) headers.set("x-coasys-membrane", header);
        if (authorization) headers.set("authorization", authorization);
        return plainFetch(request ? new Request(request, { headers }) : input, { ...init, headers });
    };
}

// A language's console output goes to the executor's log: console.log and
// console.debug at debug, console.info at info, console.warn and
// console.error at warn and error. Deno's own console wrote to stdout at no
// level, so a language's per-poll chatter filled the operator's log.
globalThis.console = globalThis.UTILS.languageConsole();

// Minimal DOM stubs – language bundles that include Svelte Icon components
// reference HTMLElement, document, and customElements at module load time.
// These stubs prevent "Class extends value undefined" errors without
// needing a full DOM implementation (the Icon is never actually rendered).
if (typeof globalThis.HTMLElement === "undefined") {
    globalThis.HTMLElement = class HTMLElement {
        constructor() { this.shadowRoot = { appendChild() {} }; }
        attachShadow() { return this.shadowRoot; }
        connectedCallback() {}
        disconnectedCallback() {}
        attributeChangedCallback() {}
    };
}
if (typeof globalThis.document === "undefined") {
    const noop = () => ({
        textContent: "",
        appendChild() {},
        removeChild() {},
        insertBefore() { return this; },
        setAttribute() {},
        removeAttribute() {},
        addEventListener() {},
        removeEventListener() {},
        classList: { add() {}, remove() {}, toggle() {} },
        style: {},
        childNodes: [],
        firstChild: null,
        nextSibling: null,
        parentNode: null,
    });
    globalThis.document = {
        createElement: () => noop(),
        createTextNode: (t) => ({ ...noop(), textContent: t }),
        createElementNS: () => noop(),
        createComment: () => noop(),
        head: noop(),
        body: noop(),
        querySelector: () => null,
        querySelectorAll: () => [],
    };
}
if (typeof globalThis.customElements === "undefined") {
    globalThis.customElements = {
        define() {},
        get() { return undefined; },
    };
}
if (typeof globalThis.window === "undefined") {
    globalThis.window = globalThis;
}

// OPTIONAL EXTENSION: Storage File I/O (host-contract.md §"Extension:
// Storage File I/O"). This is where the Deno executor opts into the
// extension by attaching readStorageFile / writeStorageFile to
// LANGUAGE_CONTROLLER. A runtime that doesn't want to expose raw file
// access (e.g. a pure-browser runtime without IndexedDB) just omits
// this block and languages that try to import readStorageFile will
// get a clear error at call time.
//
// Kept in the bootstrap (not the extension snapshot) so this opt-in is
// plainly visible at runtime and easy to audit or swap out.
if (typeof globalThis.LANGUAGE_CONTROLLER === "object" && globalThis.LANGUAGE_CONTROLLER) {
    globalThis.LANGUAGE_CONTROLLER.readStorageFile = function(path) {
        return Deno.readTextFileSync(path);
    };
    // A temporary file beside the target, then a rename: a reader, or the
    // file after a crash, has the old content or the new, never a part. The
    // temporary name is new for every write, so executors that share a
    // directory never write into each other's temporary file. It is short
    // and does not contain the target's name, so a target name near the
    // file system's limit (255 bytes on ext4) still gets a temporary file;
    // it is in the target's directory, so the rename stays on one file system.
    // Only Windows separates directories with `\`; elsewhere it is a filename character.
    var windows = Deno.build.os === "windows";
    globalThis.LANGUAGE_CONTROLLER.writeStorageFile = function(path, content) {
        var dirEnd = Math.max(path.lastIndexOf("/"), windows ? path.lastIndexOf("\\") : -1) + 1;
        var temp = path.slice(0, dirEnd) + ".tmp-" + crypto.randomUUID();
        try {
            Deno.writeTextFileSync(temp, content);
            Deno.renameSync(temp, path);
        } catch (e) {
            try { Deno.removeSync(temp); } catch (_) { /* never written */ }
            throw e;
        }
    };
}

// Map of serialised cell_id key -> signalCallback for Holochain signal routing.
// Key format: `${hex(dnaHash)}:${hex(agentPubkey)}`
globalThis.__holochainSignalCallbacks__ = new Map();

/**
 * Convert a Uint8Array / number[] to a hex string for use as a map key.
 */
function toHex(arr) {
    return Array.from(arr, b => b.toString(16).padStart(2, "0")).join("");
}

/**
 * Build a lookup key from a cell_id pair [dnaHash, agentPubkey].
 */
function cellIdKey(cellId) {
    return `${toHex(cellId[0])}:${toHex(cellId[1])}`;
}

/**
 * Extract every cell_id from a Holochain AppInfo and register the signal
 * callback for each one — both in the JS-side map (for dispatch) and in the
 * Rust-side registry (so the central signal loop knows which language to target).
 */
function registerSignalCallbacksForApp(appInfo, signalCallback, languageAddress) {
    if (!appInfo || !appInfo.cell_info) return;

    // The Rust-side cell_id → languageAddress mapping is registered for
    // EVERY app, regardless of whether the language passed a JS callback.
    // Flat languages don't pass a callback (they expose handleHolochainSignal
    // and rely on the globalThis.__handleHolochainSignal__ bridge installed
    // by initLanguage); legacy factory languages pass a callback that goes
    // into the JS-side dispatch map.
    for (const roleName of Object.keys(appInfo.cell_info)) {
        const cellInfos = appInfo.cell_info[roleName];
        for (const cellInfo of cellInfos) {
            // cellInfo is an enum wrapper: { provisioned: {...} } | { cloned: {...} } | { stem: {...} }
            const inner = cellInfo.provisioned || cellInfo.cloned || cellInfo.stem || cellInfo.value;
            if (!inner || !inner.cell_id) continue;
            const key = cellIdKey(inner.cell_id);
            if (signalCallback) {
                globalThis.__holochainSignalCallbacks__.set(key, signalCallback);
            }
            // Notify Rust so the central signal loop can route to this language
            LANGUAGE_CONTROLLER.registerHolochainSignalHandler(key, languageAddress);
        }
    }
}

/**
 * Recursively convert {__binary: [...]} markers (produced by Rust's
 * msgpack_value_to_json for Binary values) back into Uint8Array so that
 * language bundles receive the same types as from zome call responses.
 */
function convertBinaryMarkers(val) {
    if (val === null || val === undefined) return val;
    if (Array.isArray(val)) {
        return val.map(convertBinaryMarkers);
    }
    if (typeof val === 'object') {
        const keys = Object.keys(val);
        if (keys.length === 1 && keys[0] === '__binary' && Array.isArray(val.__binary)) {
            return new Uint8Array(val.__binary);
        }
        const result = {};
        for (const key of keys) {
            result[key] = convertBinaryMarkers(val[key]);
        }
        return result;
    }
    return val;
}

/**
 * Handle a Holochain signal dispatched from Rust.
 * Rust calls this with the decoded signal object: { cell_id, zome_name, payload }.
 * We match cell_id against registered callbacks and invoke the right one.
 */
globalThis.__handleHolochainSignal__ = async function(signal) {
    if (!signal || !signal.cell_id) return;
    // Convert __binary markers in the payload to Uint8Array, matching
    // the conversion that callZomeFunction already does for call responses.
    if (signal.payload) {
        signal.payload = convertBinaryMarkers(signal.payload);
    }
    const key = cellIdKey(signal.cell_id);
    let callback = globalThis.__holochainSignalCallbacks__.get(key);
    if (!callback) {
        // A managed user's own cell of the DNA (#1775) has no callback of its
        // own: the one registered for the DNA's main cell serves it. The host
        // routed the signal to this language and runs it as that user.
        const dna = key.split(":")[0] + ":";
        for (const [k, cb] of globalThis.__holochainSignalCallbacks__) {
            if (k.startsWith(dna)) { callback = cb; break; }
        }
    }
    if (callback) {
        try {
            await callback(signal);
        } catch (e) {
            console.error("Error in Holochain signal callback:", e);
        }
    }
};

/**
 * Creates a Holochain delegate object for a given language address.
 * Provides registerDNAs, call, and callAsync methods.
 */
function createHolochainDelegate(languageAddress) {
    // dna.nick → actual installed_app_id. Usually `${languageAddress}-${nick}`,
    // but when this language's DNA+agent cell was already installed under another
    // app (e.g. a language published/templated without changing the network seed),
    // installApp recovers by reusing the owning app, whose id differs — zome calls
    // must then be routed to that app id.
    const appIdByNick = new Map();
    const appIdFor = (nick) => appIdByNick.get(nick) || `${languageAddress}-${nick}`;
    return {
        async registerDNAs(dnas, signalCallback) {
            const results = [];
            // Per-language agent key (part of issue #1099): with the global
            // conductor key, two languages bundling the same DNA + network
            // seed collide on one cell (cell id = DNA hash + agent pubkey).
            // A language-scoped key gives each language its own cell. This
            // alone does not fix #1099's remote telepresence routing: the
            // DID -> agent-key links still live in the shared DNA space, so a
            // DID's remote signals still go to one key. Resolved once per
            // language; an app already installed under this language's own
            // app id keeps its key (and cell).
            //
            // Adoption must consider every DNA's app id, not just the first:
            // a language whose existing install sits under a later DNA (e.g.
            // a DNA prepended in a language update) would otherwise get a
            // fresh key and end up with cells under two different agent
            // keys. The stored mapping in Ad4mDb still short-circuits
            // Rust-side, so the probe only matters on first resolution.
            let keyAppId = dnas.length > 0
                ? `${languageAddress}-${dnas[0].nick}` : null;
            if (dnas.length > 1) {
                for (const dna of dnas) {
                    const candidate = `${languageAddress}-${dna.nick}`;
                    if (await HOLOCHAIN_SERVICE.getAppInfo(candidate)) {
                        keyAppId = candidate;
                        break;
                    }
                }
            }
            const agentKey = keyAppId !== null
                ? await HOLOCHAIN_SERVICE.getAgentKeyForLanguage(keyAppId)
                : null;
            for (const dna of dnas) {
                const appId = `${languageAddress}-${dna.nick}`;

                // Normalize source into the tagged enum format Rust expects:
                //   { type: "path", value: "/path/to/happ" }
                //   { type: "bytes", value: Uint8Array }
                // Language bundles may pass various formats:
                //   { file: Uint8Array, nick: ... } — raw hApp bytes
                //   { path: "..." } — file path
                //   { source: { path: "..." } } or { source: { bundle: ... } }
                let source;
                if (dna.source && dna.source.type) {
                    // Already in correct tagged format
                    source = dna.source;
                } else if (dna.source && dna.source.path) {
                    source = { type: "path", value: dna.source.path };
                } else if (dna.source && dna.source.bundle) {
                    source = { type: "bundle", value: dna.source.bundle };
                } else if (dna.file) {
                    // Raw hApp bytes (e.g. perspective-diff-sync passes { file: Uint8Array })
                    source = { type: "bytes", value: new Uint8Array(dna.file) };
                } else if (dna.bundle) {
                    // Rust ALDK DnaSpec: { nick: string, bundle: Vec<u8> }
                    // serializes to { nick, bundle: Uint8Array | number[] }
                    source = { type: "bytes", value: new Uint8Array(dna.bundle) };
                } else if (dna.path) {
                    source = { type: "path", value: dna.path };
                } else {
                    source = dna.source;
                }

                const installPayload = {
                    installed_app_id: appId,
                    agent_key: agentKey,
                    membrane_proofs: {},
                    existing_cells: {},
                    network_seed: dna.network_seed || undefined,
                    source: source,
                };
                let appInfo;
                try {
                    // installApp recovers internally when the same DNA+agent cell is
                    // already installed under a different app_id (CellAlreadyExists,
                    // e.g. published/templated languages sharing a network seed) by
                    // returning the owning app's info instead.
                    appInfo = await HOLOCHAIN_SERVICE.installApp(installPayload);
                } catch (e) {
                    // The app may already be installed under this exact app_id
                    // (e.g. a concurrent install of the same language)
                    appInfo = await HOLOCHAIN_SERVICE.getAppInfo(appId);
                    if (!appInfo) {
                        throw new Error(`[registerDNAs] Conductor unavailable or install failed for ${appId}: ${e.message || e}`);
                    }
                }
                if (appInfo.installed_app_id && appInfo.installed_app_id !== appId) {
                    console.warn(`[registerDNAs] ${appId} reuses existing app ${appInfo.installed_app_id} (same DNA+agent cell)`);
                }
                // Registered during a managed user's call, installApp answers the
                // user's own app (`<appId>@<did>`, #1775); the delegate keeps the
                // main app id: the host maps it to the caller's app on every call.
                const installedId = appInfo.installed_app_id || appId;
                appIdByNick.set(dna.nick,
                    installedId.startsWith(`${appId}@`) ? appId : installedId);
                results.push(appInfo);

                // Wire the signalCallback to every cell_id in this app
                registerSignalCallbacksForApp(appInfo, signalCallback, languageAddress);
            }
            return results;
        },

        // The AppInfo of the caller's own app for `dnaNick`: the main agent's
        // for the main agent, the managed user's own (installed on its first
        // use, #1775) for a user. Its agent_pub_key is the caller's Holochain
        // agent in this language.
        async appInfo(dnaNick) {
            return await HOLOCHAIN_SERVICE.getAppInfo(appIdFor(dnaNick));
        },

        async call(dnaNick, zomeName, fnName, params) {
            return await HOLOCHAIN_SERVICE.callZomeFunction(
                appIdFor(dnaNick), dnaNick, zomeName, fnName, params
            );
        },

        async callAsync(calls, timeoutMs) {
            const promises = calls.map(call =>
                HOLOCHAIN_SERVICE.callZomeFunction(
                    appIdFor(call.dnaNick),
                    call.dnaNick,
                    call.zomeName,
                    call.fnName,
                    call.params
                )
            );
            if (timeoutMs) {
                const timeoutPromise = new Promise((_, reject) =>
                    setTimeout(() => reject(new Error("callAsync timeout")), timeoutMs)
                );
                return await Promise.race([Promise.all(promises), timeoutPromise]);
            }
            return await Promise.all(promises);
        }
    };
}

/**
 * Creates an ad4mSignal function for a given language address.
 * When called, publishes the signal via the LANGUAGE_CONTROLLER op.
 */
function createAd4mSignal(languageAddress) {
    return function(signal) {
        LANGUAGE_CONTROLLER.ad4mSignalEmitted(signal, languageAddress);
    };
}

/**
 * Initializes the language by parsing the context JSON, building the full
 * LanguageContext with Holochain delegate and ad4mSignal, calling the
 * language constructor, and storing the result.
 */
async function initLanguage(contextJson) {
    const context = typeof contextJson === "string" ? JSON.parse(contextJson) : contextJson;

    const languageAddress = context.Holochain.__languageAddress;

    const holochainDelegate = createHolochainDelegate(languageAddress);
    const ad4mSignal = createAd4mSignal(languageAddress);

    // Build an agent proxy that delegates to the global AGENT ops.
    // `did` and `signingKeyId` are getters so they reflect the agent of the
    // call the code runs for (a managed user when expression_create runs
    // for that user), not the agent at init: see `__ad4mRunCall` in
    // agent_extension.js.
    const agentProxy = {
        get did() { return AGENT.did(); },
        get signingKeyId() { return AGENT.signingKeyId(); },
        createSignedExpression: (data) => AGENT.createSignedExpression(data),
        sign: (payload) => AGENT.sign(payload),
        signStringHex: (payload) => AGENT.signStringHex(payload),
        openSealed: (sealed) => AGENT.openSealed(sealed),
        getAllLocalUserDIDs: () => AGENT.getAllLocalUserDIDs(),
        createSignedExpressionForUser: (userEmail, data) => AGENT.createSignedExpressionForUser(userEmail, data),
        didForUser: (userEmail) => AGENT.didForUser(userEmail),
    };

    const mod = globalThis.languageModule;

    // Set globals for non-serializable delegates (WASM languages access these via globalThis)
    globalThis.__holochainDelegate__ = holochainDelegate;
    globalThis.__ad4mSignal__ = ad4mSignal;
    globalThis.__agentProxy__ = agentProxy;

    // init() takes NO arguments — context is accessed via the host
    // import functions installed above. The language calls
    // languageStorageDirectory(), languageAddress(), languageSettings()
    // to get its storage dir, address, and settings from the runtime.
    await mod.init();

    // Build language instance from the module's named exports.
    //
    // Explicitly assign each top-level flat export onto the `language`
    // object. `Object.assign({}, mod)` on a module namespace exotic
    // object is observably flaky in Deno — the spread succeeds without
    // error but cross-peer p-diff-sync stops propagating diffs, which
    // points at a failed live-binding lookup on the namespace. Walking
    // `mod` with a plain `in` check avoids the spread path entirely.
    //
    // Name/version are normalized because languages may expose them as
    // plain string constants (the JS authoring style) or as zero-arg
    // accessor functions (the Rust ALDK style — wasm-bindgen cannot
    // emit string constants).
    const readMaybeFn = (v, fallback) => {
        if (typeof v === "function") return v();
        return v ?? fallback;
    };
    const language = {};
    const flatExportNames = [
        // Lifecycle
        "init", "teardown", "interactions", "isPublic",
        // Expression capability
        "expressionGet", "expressionCreate", "expressionAddressOf",
        "isImmutableExpression", "expressionIcon", "expressionConstructorIcon",
        "expressionInteract",
        // Mount (language-provided shapes and records)
        "mountShapes", "mountSnapshot",
        // Perspective-commit
        "perspectiveCommit",
        // Perspective-sync
        "perspectiveSyncSync", "perspectiveSyncRender", "perspectiveSyncCurrentRevision",
        "perspectiveSyncMissing", "perspectiveSyncStatus",
        // Perspective-query
        "perspectiveQuerySupportedKinds", "perspectiveQueryRun",
        // Peers
        "peersSetLocal", "peersRemote",
        // Telepresence
        "telepresenceSetOnlineStatus", "telepresenceGetOnlineAgents",
        "telepresenceSendSignal", "telepresenceSendBroadcast",
        "telepresenceRegisterSignalCallback",
        // Legacy callback-setter shape — still used by current bootstrap
        // languages (p-diff-sync, centralized-p-diff-sync) until they are
        // ported to call emitPerspectiveDiff() directly. The runtime
        // wires LANGUAGE_CONTROLLER sinks into these in
        // register_callbacks().
        "linkSyncAddCallback", "linkSyncRemoveCallback",
        "linkSyncAddSyncStateChangeCallback",
        // Other optional adapters
        "languageGetSource", "getByAuthor", "getAll", "settingsIcon",
        // Holochain signal routing — also installed on globalThis below
        "handleHolochainSignal",
        // Identity and token (docs-src/language-interface-spec.md, 5.8 and 5.9): the
        // executor calls these only on the agent language. Every `Capability::export_name`
        // must be listed here, or detection never sees it (capability.rs tests check this list).
        "identityLog", "identityHead", "identityAppend", "identityKeyOwner",
        "identityPowParams", "identityAttachNote", "identityPutAgent",
        "identityOpenOffer", "identityListOffers", "identityCancelOffer",
        "identityClaimOffer", "identityOfferState",
        "identityInboxPut", "identityInboxList", "identityInboxAck",
        "identityGetRecord", "identityPutRecord",
        "identityPostRequest", "identityListRequests", "identityDeleteRequest",
        "tokenAssets", "tokenBalance", "tokenSend", "tokenReceived",
    ];
    for (const key of flatExportNames) {
        const v = mod[key];
        if (v !== undefined) {
            language[key] = v;
        }
    }
    language.name = readMaybeFn(mod.name, "unknown");
    language.version = readMaybeFn(mod.version, undefined);

    // Holochain signal bridge — `rust-executor/src/lib.rs` dispatches
    // signals by evaluating `await globalThis.__handleHolochainSignal__(args)`
    // in the language's isolate scope. Install the bridge here so
    // languages declaring a `handleHolochainSignal` export actually
    // receive signals. The bridge accepts the runtime's
    // `{ cell_id, zome_name, payload }` shape and forwards it.
    if (typeof mod.handleHolochainSignal === "function") {
        language.handleHolochainSignal = mod.handleHolochainSignal;
        globalThis.__handleHolochainSignal__ = async (signal) => {
            // Convert __binary markers to Uint8Array, same as the default
            // signal handler does above. Without this, languages receive
            // raw {__binary:[...]} objects instead of Uint8Array for
            // Holochain hashes and binary data.
            if (signal && signal.payload) {
                signal.payload = convertBinaryMarkers(signal.payload);
            }
            return await mod.handleHolochainSignal(signal);
        };
    }

    // Teardown — wrap the language's own teardown (if any) in an async
    // function so the runtime can always `await language.teardown()`.
    if (mod.teardown) {
        const originalTeardown = mod.teardown;
        language.teardown = async () => {
            await originalTeardown();
        };
    } else {
        language.teardown = async () => {};
    }

    globalThis.__ad4m_language_instance__ = language;
    globalThis.language = language;
    return language;
}

globalThis.initLanguage = initLanguage;
globalThis.createHolochainDelegate = createHolochainDelegate;
globalThis.createAd4mSignal = createAd4mSignal;
