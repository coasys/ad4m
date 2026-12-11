/**
 * `defineLanguage` — pure transform from a grouped Language spec to the
 * flat-export shape the AD4M runtime dispatcher consumes.
 *
 * No state, no side effects. Importable from tests.
 *
 * Spec §9 (`docs-src/language-interface-spec.md`).
 */

import type {
    Address,
    Expression,
    LinkExpression,
    Perspective,
    PerspectiveDiff,
    QueryRequest,
    QueryResponse,
    DID,
    IdentitySpec,
    TokenSpec,
    LogPage,
    SignedHead,
    AppendRequest,
    KeyIndexEntry,
    PowParams,
    SignedRequest,
    VouchNote,
    AgentRecord,
    SignedOffer,
    OfferOpened,
    OfferListing,
    Claim,
    ClaimReceipt,
    OfferProgress,
    InboxAddress,
    InboxWrite,
    InboxStored,
    InboxMessage,
    PreInboxAuth,
    SealedRecord,
    StoredRecord,
    RecordStored,
    PostedRequest,
    RequestPosted,
    DeviceRequest,
    Amount,
    TokenBalance,
    TokenTransfer,
    TransferPage,
} from "./types.js";

// ----- Capability sub-objects -----

export interface ExpressionCapability {
    get?(address: Address): Promise<Expression | null>;
    create?(content: object): Promise<Address>;
    addressOf?(content: object): Promise<Address>;
    isImmutable?(address: Address): boolean;
    icon?(): string;
    constructorIcon?(): string;
}

export interface PerspectiveCommitCapability {
    commit(diff: PerspectiveDiff): Promise<void> | Promise<string>;
}

export interface PerspectiveSyncCapability {
    /** Rejects when it cannot reach the shared state: the runtime records the error
     *  (`perspective.status` `sync.lastError`) and marks the perspective not synced. */
    sync(): Promise<PerspectiveDiff>;
    /** The links the remote holds; null when the language does not know them
     *  (the executor's fallback sync then skips, rather than push what is missing). */
    render(): Promise<Perspective | { links: any[] } | null>;
    currentRevision(): Promise<string | null> | string | null;
    /** Of `links`, the ones the remote lacks, compared by author, timestamp,
     *  source, predicate ("" = none) and target; null when the language does
     *  not know what the remote holds. Optional: when present, the executor's
     *  fallback sync asks this in batches instead of calling `render()`. */
    missing?(links: LinkExpression[]): Promise<LinkExpression[] | null>;
    /** The language's own sync figures for `perspective.status` (`language.report`): flat
     *  values only, or null for none. It must answer from memory and local storage, without
     *  the network: the executor waits 1 s for it, and leaves out a report past its caps
     *  (16 KB of JSON, 64 values, 1,024 bytes per name or text). Optional. */
    status?(): Promise<Record<string, string | number | boolean> | null> | Record<string, string | number | boolean> | null;
}

export interface PerspectiveQueryCapability {
    supportedKinds(): string[];
    run(req: QueryRequest): Promise<QueryResponse>;
}

export interface PeersCapability {
    setLocal(agents: DID[]): void | Promise<void>;
    remote(): Promise<DID[]>;
}

export interface TelepresenceCapability {
    setOnlineStatus?(status: unknown): Promise<void>;
    getOnlineAgents?(): Promise<unknown[]>;
    sendSignal?(remoteDid: DID, payload: unknown): Promise<object>;
    sendBroadcast?(payload: unknown): Promise<object>;
    registerSignalCallback?(callback: any): Promise<void>;
}

export interface LanguageSourceCapability {
    getSource(address: Address): Promise<string>;
}

export interface MountShapeEntry { name: string; shape: object }
export interface MountShapes { version: string; shapes: MountShapeEntry[] }
export interface MountEntry { class: string; address: Address; data: Record<string, unknown> }
export interface MountSnapshot { entries: MountEntry[] }
export interface MountCapability {
    shapes(): MountShapes | Promise<MountShapes>;
    snapshot(): MountSnapshot | Promise<MountSnapshot>;
}

/**
 * A class `mount.classes` generates a shape for. The client SDK's `@Model`
 * decorator (`@coasys/ad4m/model`) attaches `generateSHACL()` to the
 * constructor; a class declared without the SDK can provide the same
 * method by hand. `{ name, shape }` is what `generateSHACL()` returns.
 */
export interface MountClass {
    new (...args: any[]): any;
    /** The mounted name — `@Model({ name })` sets it on the constructor.
     *  `generateSHACL().name` wins when both exist. */
    className?: string;
    generateSHACL?(): { name: string; shape: { toJSON(): object } };
}

/**
 * The `mount.classes` form: describe the mounted classes with the SDK's
 * model decorators and let `mountShapes()` build itself from them.
 * `mountShapes()` produces `{ version, shapes: [{ name, shape }] }` — the
 * same wire form `mount.shapes` writes by hand.
 */
export interface MountClassesSpec {
    /** The classes this language mounts. */
    classes: MountClass[];
    /**
     * The `mountShapes()` format version. A mismatch reports `shapesBehind`;
     * an owner adopts it by mounting again. A thunk when it moves at runtime.
     */
    version: string | (() => string | Promise<string>);
    /** The records to show in the mounted perspective. */
    snapshot(): MountSnapshot | Promise<MountSnapshot>;
    /**
     * How the `{language}` placeholder in an interaction command's `source`/`target`
     * resolves to this language's own address. Defaults to the
     * `languageAddress()` host call — override only where the host import
     * is unavailable (e.g. tests outside a language runtime).
     */
    languageAddress?: string | (() => string | Promise<string>);
}

// ----- Top-level language spec -----

export interface LanguageSpec {
    name: string;
    version?: string;
    /** Static lifecycle-level privacy hint (spec §5). */
    isPublic?: boolean;
    init(): Promise<void>;
    teardown?(): void | Promise<void>;
    /** Interactions available for the given expression. Spec §5.7 —
     *  the runtime always passes a concrete address. */
    interactions?(address: Address): unknown[];

    expression?: ExpressionCapability;
    languageSource?: LanguageSourceCapability;
    commit?: PerspectiveCommitCapability;
    sync?: PerspectiveSyncCapability;
    query?: PerspectiveQueryCapability;
    peers?: PeersCapability;
    telepresence?: TelepresenceCapability;
    /** The agent language's identity interface (section 5.8 of
     *  `docs-src/language-interface-spec.md`). The executor
     *  calls it only on the language at `system_addresses.agent_language`. */
    identity?: IdentitySpec;
    /** The agent language's token interface (section 5.9 of the same spec), agent
     *  language only. */
    token?: TokenSpec;

    /** Holochain signal handler (spec §8). The runtime routes Holochain
     * signals to this export based on a DnaHash → instance map. */
    handleHolochainSignal?(signal: unknown): void | Promise<void>;

    /** Mount capability: shapes and records shown in a perspective (Acorn spike). Export both or neither. */
    mount?: MountCapability | MountClassesSpec;
}

/** A link action the placeholder applies to. Other actions stay as written.
 *  `"interact"` is canonical; `"call"` is the legacy spelling the executor
 *  still accepts (serde alias), so classes generated before the rename keep
 *  their `{language}` discovery and resolution. */
function isInteractionCommand(action: unknown): action is { source?: unknown; target?: unknown } {
    if (!action || typeof action !== "object") return false;
    const kind = (action as { action?: unknown }).action;
    return kind === "interact" || kind === "call";
}

/**
 * Replace every `{language}` in an interaction command's `source` and `target`
 * with the language's own address. A class is decorated before it knows
 * which language mounts it, so `source: "{language}://class/X"` defers the
 * address to `mountShapes()` time. An action whose `action` is not `"interact"`
 * (or its legacy alias `"call"`)
 * is returned unchanged, including literal `{language}` text in `source` or
 * `target`. Returns a new shape; the `generateSHACL()` output (which callers
 * may memoize) is never mutated.
 */
export function resolveMountCallSources<T>(shape: T, languageAddress: string): T {
    const sub = (v: unknown) =>
        typeof v === "string" && v.includes("{language}")
            ? v.replaceAll("{language}", languageAddress)
            : v;
    const actions = (list: unknown) =>
        Array.isArray(list)
            ? list.map((a) => (isInteractionCommand(a)
                ? { ...a, source: sub(a.source), target: sub(a.target) }
                : a))
            : list;
    const s = shape as any;
    if (!s || typeof s !== "object") return shape;
    return {
        ...s,
        ...(s.constructor_actions && { constructor_actions: actions(s.constructor_actions) }),
        ...(s.destructor_actions && { destructor_actions: actions(s.destructor_actions) }),
        ...(Array.isArray(s.properties) && {
            properties: s.properties.map((p: any) => (p && typeof p === "object"
                ? {
                    ...p,
                    ...(p.setter && { setter: actions(p.setter) }),
                    ...(p.adder && { adder: actions(p.adder) }),
                    ...(p.remover && { remover: actions(p.remover) }),
                }
                : p)),
        }),
    };
}

function textHasLanguage(value: unknown): boolean {
    return typeof value === "string" && value.includes("{language}");
}

function actionHasLanguage(action: unknown): boolean {
    if (!isInteractionCommand(action)) return false;
    return textHasLanguage(action.source) || textHasLanguage(action.target);
}

function listHasLanguage(list: unknown): boolean {
    return Array.isArray(list) && list.some(actionHasLanguage);
}

/**
 * Whether an interaction command's `source` or `target` still contains `{language}`.
 * Only the lists `resolveMountCallSources` rewrites are checked — constructor,
 * destructor, setter, adder and remover. Other shape text (an
 * `interpretation_hint`, a path, a `has_value`) is left alone and must not
 * force a `languageAddress()` call.
 */
function usesLanguagePlaceholder(shape: object): boolean {
    const s = shape as {
        constructor_actions?: unknown;
        destructor_actions?: unknown;
        properties?: unknown;
    };
    if (listHasLanguage(s.constructor_actions) || listHasLanguage(s.destructor_actions)) return true;
    if (!Array.isArray(s.properties)) return false;
    return s.properties.some((p) => {
        if (!p || typeof p !== "object") return false;
        const prop = p as { setter?: unknown; adder?: unknown; remover?: unknown };
        return listHasLanguage(prop.setter) || listHasLanguage(prop.adder) || listHasLanguage(prop.remover);
    });
}

/**
 * The node-shape URI the executor stores when `node_shape_uri` is absent.
 *
 * `rust-executor/src/languages/mount_types.rs` only names the mount envelope.
 * Registration (`perspective_instance::shapes::register_shapes`) calls
 * `shape_links(shape, class_name_of(target_class))`, and with no
 * `node_shape_uri` that builds `{extract_namespace(target_class)}{class_name}Shape`
 * (`shacl_parser::shape_links`). `class_name_of` is the text after the
 * rightmost `#`, `:` or `/`. These two splits match
 * `shacl_parser::extract_namespace` and `extract_local_name` for the URIs
 * that parser accepts. A target class that parser cannot namespace (no
 * `://` and no `#`) yields `undefined` — the executor refuses the shape,
 * and a parent link is left as declared rather than invented.
 */
function derivedMountShapeUri(targetClass: string): string | undefined {
    const schemePos = targetClass.indexOf("://");
    let namespace: string | undefined;
    if (schemePos !== -1) {
        const after = targetClass.slice(schemePos + 3);
        if (!after.includes("/") && !after.includes("#")) {
            namespace = targetClass.slice(0, schemePos + 3);
        }
    }
    if (namespace === undefined) {
        const hashPos = targetClass.lastIndexOf("#");
        if (hashPos !== -1) namespace = targetClass.slice(0, hashPos + 1);
    }
    if (namespace === undefined && schemePos !== -1) {
        const after = targetClass.slice(schemePos + 3);
        const lastSlash = after.lastIndexOf("/");
        if (lastSlash !== -1) namespace = targetClass.slice(0, schemePos + 3 + lastSlash + 1);
    }
    if (namespace === undefined) return undefined;
    const localAt = Math.max(
        targetClass.lastIndexOf("#"),
        targetClass.lastIndexOf(":"),
        targetClass.lastIndexOf("/"),
    );
    const local = localAt < 0 ? targetClass : targetClass.slice(localAt + 1);
    if (!local) return undefined;
    return `${namespace}${local}Shape`;
}

/**
 * The flat shape produced by `defineLanguage`. The Language module
 * spreads these into its top-level exports.
 */
export interface FlatLanguageExports {
    name: string;
    version?: string;
    isPublic?(): boolean;
    init(): Promise<void>;
    teardown?(): void | Promise<void>;
    /** Interactions available for the given expression. Spec §5.7 —
     *  the runtime always passes a concrete address. */
    interactions?(address: Address): unknown[];

    // Expression capability
    expressionGet?(address: Address): Promise<Expression | null>;
    expressionCreate?(content: object): Promise<Address>;
    expressionAddressOf?(content: object): Promise<Address>;
    isImmutableExpression?(address: Address): boolean;
    expressionIcon?(): string;
    expressionConstructorIcon?(): string;

    // Language source
    languageGetSource?(address: Address): Promise<string>;

    // Perspective-commit
    perspectiveCommit?(diff: PerspectiveDiff): Promise<any>;

    // Perspective-sync
    perspectiveSyncSync?(): Promise<PerspectiveDiff>;
    perspectiveSyncRender?(): Promise<Perspective | { links: any[] } | null>;
    perspectiveSyncCurrentRevision?(): Promise<string | null> | string | null;
    perspectiveSyncMissing?(links: LinkExpression[]): Promise<LinkExpression[] | null>;
    perspectiveSyncStatus?(): Promise<Record<string, string | number | boolean> | null> | Record<string, string | number | boolean> | null;

    // Perspective-query
    perspectiveQuerySupportedKinds?(): string[];
    perspectiveQueryRun?(req: QueryRequest): Promise<QueryResponse>;

    // Peers
    peersSetLocal?(agents: DID[]): void | Promise<void>;
    peersRemote?(): Promise<DID[]>;

    // Telepresence
    telepresenceSetOnlineStatus?(status: unknown): Promise<void>;
    telepresenceGetOnlineAgents?(): Promise<unknown[]>;
    telepresenceSendSignal?(remoteDid: DID, payload: unknown): Promise<object>;
    telepresenceSendBroadcast?(payload: unknown): Promise<object>;
    telepresenceRegisterSignalCallback?(callback: any): Promise<void>;

    // Identity (agent language only)
    identityLog?(did: string, from: number): Promise<LogPage | null>;
    identityHead?(did: string): Promise<SignedHead | null>;
    identityAppend?(did: string, req: AppendRequest): Promise<SignedHead>;
    identityKeyOwner?(multikey: string, waitSec?: number): Promise<KeyIndexEntry | null>;
    identityPowParams?(): Promise<PowParams>;
    identityAttachNote?(did: string, token: string, req: SignedRequest): Promise<VouchNote>;
    identityPutAgent?(record: AgentRecord, req?: SignedRequest): Promise<void>;
    identityOpenOffer?(offer: SignedOffer): Promise<OfferOpened>;
    identityListOffers?(did: string, req: SignedRequest, waitSec?: number): Promise<OfferListing[]>;
    identityCancelOffer?(did: string, offerId: string, req: SignedRequest): Promise<void>;
    identityClaimOffer?(did: string, offerId: string, claim: Claim): Promise<ClaimReceipt>;
    identityOfferState?(did: string, offerId: string, key: string, waitSec?: number): Promise<OfferProgress>;
    identityInboxPut?(address: InboxAddress, write: InboxWrite, req: SignedRequest): Promise<InboxStored>;
    identityInboxList?(address: InboxAddress, auth: SignedRequest | PreInboxAuth, waitSec?: number, after?: number): Promise<InboxMessage[]>;
    identityInboxAck?(address: InboxAddress, id: string, auth: SignedRequest | PreInboxAuth): Promise<void>;
    identityGetRecord?(did: string, req: SignedRequest): Promise<StoredRecord | null>;
    identityPutRecord?(did: string, record: SealedRecord, req: SignedRequest): Promise<RecordStored>;
    identityPostRequest?(did: string, post: PostedRequest, req: SignedRequest): Promise<RequestPosted>;
    identityListRequests?(did: string, since: number, req: SignedRequest): Promise<DeviceRequest[]>;
    identityDeleteRequest?(did: string, id: string, req: SignedRequest): Promise<void>;

    // Token (agent language only)
    tokenAssets?(): Promise<string[]>;
    tokenBalance?(account: string, asset: string): Promise<TokenBalance>;
    tokenSend?(to: string, asset: string, amount: Amount, memo?: string): Promise<TokenTransfer>;
    tokenReceived?(cursor: string | null, limit: number): Promise<TransferPage>;
    /** The runtime registers its sink here; it forwards each transfer as the
     *  `token-transfer` language signal (`tokenTransferSignal`). */
    tokenOnTransfer?(callback: (transfer: TokenTransfer) => void): void;

    // Holochain signal
    handleHolochainSignal?(signal: unknown): void | Promise<void>;

    // Mount
    mountShapes?(): MountShapes | Promise<MountShapes>;
    mountSnapshot?(): MountSnapshot | Promise<MountSnapshot>;
}

/**
 * Pure transform: grouped → flat.
 */
export function defineLanguage(spec: LanguageSpec): FlatLanguageExports {
    // `init`, `teardown`, `interactions`, and `handleHolochainSignal` must
    // be bound to the spec object for the same reason every capability
    // method below is: the runtime calls them as free functions
    // (`mod.init()` inside the bootstrap, `language.interactions(addr)`
    // inside the dispatcher, `globalThis.__handleHolochainSignal__(sig)`
    // inside the Holochain signal bridge), and any `this` reference inside
    // the author's implementation would otherwise bind to `mod` (the
    // exports bag) rather than the author's class instance. The
    // capability sub-objects below already .bind(parent) — the top-level
    // hooks were missed, which broke class-style authors whose init
    // called `this.something`.
    const out: FlatLanguageExports = {
        name: spec.name,
        version: spec.version,
        init: spec.init.bind(spec),
    };

    if (typeof spec.isPublic === "boolean") {
        const v = spec.isPublic;
        out.isPublic = () => v;
    }

    if (spec.teardown) out.teardown = spec.teardown.bind(spec);
    if (spec.interactions) out.interactions = spec.interactions.bind(spec);

    // All capability methods below are bound to their parent capability
    // object. Authors frequently write method shorthand like
    // `commit: { async commit(diff) { return this.foo(...); } }` and the
    // runtime calls the flat export as a free function — without binding
    // the method would lose its `this` and crash the dispatcher deep in
    // rust-executor/src/languages/language.rs with an unrelated-looking
    // TypeError. Bind once here so authors don't have to think about it.

    // Expression capability
    if (spec.expression) {
        const e = spec.expression;
        if (e.get) out.expressionGet = e.get.bind(e);
        if (e.create) out.expressionCreate = e.create.bind(e);
        if (e.addressOf) out.expressionAddressOf = e.addressOf.bind(e);
        if (e.isImmutable) out.isImmutableExpression = e.isImmutable.bind(e);
        if (e.icon) out.expressionIcon = e.icon.bind(e);
        if (e.constructorIcon) out.expressionConstructorIcon = e.constructorIcon.bind(e);
    }

    // Language source
    if (spec.languageSource) {
        out.languageGetSource = spec.languageSource.getSource.bind(spec.languageSource);
    }

    // Perspective-commit
    if (spec.commit) {
        out.perspectiveCommit = spec.commit.commit.bind(spec.commit) as any;
    }

    // Perspective-sync
    if (spec.sync) {
        const s = spec.sync;
        out.perspectiveSyncSync = s.sync.bind(s);
        out.perspectiveSyncRender = s.render.bind(s);
        out.perspectiveSyncCurrentRevision = s.currentRevision.bind(s) as any;
        // Only when defined: the executor detects the capability by the
        // export, and a default answering null would fail every fallback pass.
        if (s.missing) out.perspectiveSyncMissing = s.missing.bind(s);
        if (s.status) out.perspectiveSyncStatus = s.status.bind(s);
    }

    // Perspective-query
    if (spec.query) {
        out.perspectiveQuerySupportedKinds = spec.query.supportedKinds.bind(spec.query);
        out.perspectiveQueryRun = spec.query.run.bind(spec.query);
    }

    // Peers
    if (spec.peers) {
        out.peersSetLocal = spec.peers.setLocal.bind(spec.peers);
        out.peersRemote = spec.peers.remote.bind(spec.peers);
    }

    // Telepresence
    if (spec.telepresence) {
        const t = spec.telepresence;
        if (t.setOnlineStatus) out.telepresenceSetOnlineStatus = t.setOnlineStatus.bind(t);
        if (t.getOnlineAgents) out.telepresenceGetOnlineAgents = t.getOnlineAgents.bind(t);
        if (t.sendSignal) out.telepresenceSendSignal = t.sendSignal.bind(t);
        if (t.sendBroadcast) out.telepresenceSendBroadcast = t.sendBroadcast.bind(t);
        if (t.registerSignalCallback) out.telepresenceRegisterSignalCallback = t.registerSignalCallback.bind(t);
    }

    // Identity
    if (spec.identity) {
        const i = spec.identity;
        out.identityLog = i.log.bind(i);
        out.identityHead = i.head.bind(i);
        out.identityAppend = i.append.bind(i);
        out.identityKeyOwner = i.keyOwner.bind(i);
        out.identityPowParams = i.powParams.bind(i);
        out.identityAttachNote = i.attachNote.bind(i);
        out.identityPutAgent = i.putAgent.bind(i);
        out.identityOpenOffer = i.openOffer.bind(i);
        out.identityListOffers = i.listOffers.bind(i);
        out.identityCancelOffer = i.cancelOffer.bind(i);
        out.identityClaimOffer = i.claimOffer.bind(i);
        out.identityOfferState = i.offerState.bind(i);
        out.identityInboxPut = i.inboxPut.bind(i);
        out.identityInboxList = i.inboxList.bind(i);
        out.identityInboxAck = i.inboxAck.bind(i);
        out.identityGetRecord = i.getRecord.bind(i);
        out.identityPutRecord = i.putRecord.bind(i);
        out.identityPostRequest = i.postRequest.bind(i);
        out.identityListRequests = i.listRequests.bind(i);
        out.identityDeleteRequest = i.deleteRequest.bind(i);
    }

    // Token
    if (spec.token) {
        const t = spec.token;
        out.tokenAssets = t.assets.bind(t);
        out.tokenBalance = t.balance.bind(t);
        out.tokenSend = t.send.bind(t);
        out.tokenReceived = t.received.bind(t);
        out.tokenOnTransfer = t.onTransfer.bind(t);
    }

    if (spec.handleHolochainSignal) {
        out.handleHolochainSignal = spec.handleHolochainSignal.bind(spec);
    }

    if (spec.mount) {
        const m = spec.mount;
        if ("classes" in m) {
            // `mount.classes` form: `mountShapes()` builds itself from each
            // class's `generateSHACL()`; `{language}` in interaction command
            // sources resolves to the language's own address (the
            // `languageAddress()` host call unless overridden).
            const resolveAddress = async (): Promise<string> => {
                const la = m.languageAddress;
                // `la()` would drop the mount receiver (`languageAddress() { return this.x }`).
                if (typeof la === "function") return la.call(m);
                if (la) return la;
                // Lazy so that loading the LDK outside a language runtime
                // (unit tests in Node) never resolves `ad4m:host`; a file
                // specifier keeps the import intact under the language
                // bundler — a bare `import("ad4m:host")` would degrade to a
                // `require()` call the runtime cannot serve.
                const { languageAddress } = await import("./imports.js");
                return languageAddress();
            };
            out.mountShapes = async () => {
                const version = typeof m.version === "function" ? await m.version() : m.version;
                const shapes: MountShapeEntry[] = [];
                // Declared `node_shape_uri` (`{namespace}{name}Shape`) → the URI
                // the executor derives from `target_class` once that field is
                // dropped. Parent links are rewritten from the map after every
                // class is seen, so a child listed before its parent still matches.
                const declaredToDerived = new Map<string, string>();
                let address: string | undefined;
                for (const cls of m.classes) {
                    const gen = cls.generateSHACL?.();
                    if (!gen?.shape?.toJSON) {
                        throw new Error(
                            `mount class ${cls.className ?? cls.name} has no generateSHACL() — ` +
                            `decorate it with @Model (from "@coasys/ad4m/model") or provide one`
                        );
                    }
                    const name = gen.name ?? cls.className ?? cls.name;
                    const shape = gen.shape.toJSON() as Record<string, unknown>;
                    const declared = shape.node_shape_uri;
                    const targetClass = shape.target_class;
                    // A mount shape keeps no node_shape_uri: the executor's
                    // shape parser derives `{ns}{Class}Shape` from
                    // `target_class` when it is absent — the form
                    // hand-written mountShapes() already use.
                    delete shape.node_shape_uri;
                    if (typeof declared === "string" && typeof targetClass === "string") {
                        const derived = derivedMountShapeUri(targetClass);
                        if (derived) declaredToDerived.set(declared, derived);
                    }
                    if (usesLanguagePlaceholder(shape) && address === undefined) {
                        address = await resolveAddress();
                    }
                    shapes.push({
                        name,
                        shape: address === undefined ? shape : resolveMountCallSources(shape, address),
                    });
                }
                for (const entry of shapes) {
                    const shape = entry.shape as Record<string, unknown>;
                    if (!Array.isArray(shape.parent_shapes)) continue;
                    shape.parent_shapes = shape.parent_shapes.map((uri) =>
                        typeof uri === "string" && declaredToDerived.has(uri)
                            ? declaredToDerived.get(uri)
                            : uri
                    );
                }
                return { version, shapes };
            };
            out.mountSnapshot = m.snapshot.bind(m);
        } else {
            out.mountShapes = m.shapes.bind(m);
            out.mountSnapshot = m.snapshot.bind(m);
        }
    }

    return out;
}
