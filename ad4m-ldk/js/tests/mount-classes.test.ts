import { test } from "node:test";
import assert from "node:assert/strict";
import {
    defineLanguage,
    resolveMountInteractionSources,
} from "../src/defineLanguage.js";
import { Model } from "../../../core/src/model/decorators";
// The decorated class is a single source of truth shared with core's
// `mount-classes.test.ts` — it lives under ad4m-ldk/tests/ so that
// `ad4m-ldk/tsconfig.test.json` (TSX_TSCONFIG_PATH) covers it for tsx;
// jest compiles it with core's own `experimentalDecorators`.
import { MountThing } from "../../tests/mount-fixtures.js";

/** The executor's canonical JSON: every object's keys sorted. */
function canonicalJson(value: unknown): string {
    if (Array.isArray(value)) {
        return `[${value.map(canonicalJson).join(",")}]`;
    }
    if (value !== null && typeof value === "object") {
        return `{${Object.keys(value as object).sort()
            .filter((k) => (value as any)[k] !== undefined)
            .map((k) => `${JSON.stringify(k)}:${canonicalJson((value as any)[k])}`)
            .join(",")}}`;
    }
    return JSON.stringify(value);
}

const updateInteraction = [{ action: "interact", source: "this", predicate: "update", target: "{}" }];

/**
 * The shape `rust-executor/src/languages/fixtures/mount_test_language.js`
 * builds by hand inside its `mountShapes()`, at
 * `languageAddress() === "langtest"`.
 */
const HAND_WRITTEN_SHAPE = {
    target_class: "mounttest://Thing",
    constructor_actions: [
        { action: "interact", source: "langtest://class/MountThing", predicate: "create", target: "{}" },
    ],
    destructor_actions: [
        { action: "interact", source: "this", predicate: "delete", target: "{}" },
    ],
    properties: [
        { path: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", name: "type", has_value: "mounttest://Thing", min_count: 1, max_count: 1 },
        { path: "mounttest://title", name: "title", max_count: 1, writable: true, setter: updateInteraction },
        { path: "mounttest://done", name: "done", max_count: 1, writable: true, setter: updateInteraction },
        { path: "mounttest://tag", name: "tags", collection: true, writable: true, setter: updateInteraction },
    ],
};

const emptySnapshot = () => ({ entries: [] });

test("mount.classes: mountShapes() equals the hand-written fixture, byte for byte", async () => {
    const lang = defineLanguage({
        name: "mount-test",
        async init() {},
        mount: {
            classes: [MountThing],
            version: "1",
            snapshot: emptySnapshot,
            languageAddress: "langtest",
        },
    });

    const shapes = await lang.mountShapes!();
    assert.equal(shapes.version, "1");
    assert.equal(shapes.shapes.length, 1);
    assert.equal(shapes.shapes[0].name, "MountThing");
    assert.equal(canonicalJson(shapes.shapes[0].shape), canonicalJson(HAND_WRITTEN_SHAPE));

    assert.deepEqual(await lang.mountSnapshot!(), { entries: [] });
});

test("mount.classes: {language} resolves through a function, version through one too", async () => {
    const lang = defineLanguage({
        name: "mount-test",
        async init() {},
        mount: {
            classes: [MountThing],
            version: () => "v2",
            snapshot: emptySnapshot,
            languageAddress: async () => "langfn",
        },
    });
    const shapes = await lang.mountShapes!();
    assert.equal(shapes.version, "v2");
    const ctor = (shapes.shapes[0].shape as any).constructor_actions[0];
    assert.equal(ctor.source, "langfn://class/MountThing");
});

test("mount.classes: class with no {language} placeholder needs no address", async () => {
    class PlainRecord {
        static className = "PlainRecord";
        static generateSHACL() {
            return {
                name: "PlainRecord",
                shape: {
                    toJSON: () => ({
                        node_shape_uri: "plain://PlainRecordShape",
                        target_class: "plain://PlainRecord",
                        properties: [],
                    }),
                },
            };
        }
    }
    // No languageAddress at all — a missing host import must not matter.
    const lang = defineLanguage({
        name: "m",
        async init() {},
        mount: { classes: [PlainRecord as any], version: "1", snapshot: emptySnapshot },
    });
    const shapes = await lang.mountShapes!();
    // node_shape_uri is dropped for the mount form; the parser derives it.
    assert.deepEqual(shapes.shapes[0], {
        name: "PlainRecord",
        shape: { target_class: "plain://PlainRecord", properties: [] },
    });
});

test("mount.classes: a class without generateSHACL fails loudly", async () => {
    class Bare {}
    const lang = defineLanguage({
        name: "m",
        async init() {},
        mount: { classes: [Bare as any], version: "1", snapshot: emptySnapshot },
    });
    await assert.rejects(() => lang.mountShapes!(), /generateSHACL/);
});

test("resolveMountInteractionSources substitutes {language} in every action list", () => {
    const shape = {
        constructor_actions: [{ action: "interact", source: "{language}://class/X", predicate: "create", target: "{}" }],
        properties: [
            { path: "p", setter: [{ action: "interact", source: "{language}://rec/1", predicate: "s", target: "{}" }] },
            { path: "q", adder: [{ action: "interact", source: "this", predicate: "a", target: "{}" }] },
            { path: "r", remover: [{ action: "interact", source: "this", predicate: "r", target: "{\"to\":\"{language}://x\"}" }] },
        ],
    };
    const out = resolveMountInteractionSources(shape, "langabc") as any;
    assert.equal(out.constructor_actions[0].source, "langabc://class/X");
    assert.equal(out.properties[0].setter[0].source, "langabc://rec/1");
    assert.equal(out.properties[1].adder[0].source, "this");
    assert.equal(out.properties[2].remover[0].target, '{"to":"langabc://x"}');
    // Input not mutated (generateSHACL results are memoized upstream).
    assert.equal(shape.properties[0].setter[0].source, "{language}://rec/1");
});

test("mount.classes: {language} on a non-interaction command stays byte-identical and does not import the host", async () => {
    const link = {
        action: "addLink",
        source: "this",
        predicate: "lit://note",
        target: "literal {language} text",
    };
    class LiteralLink {
        static className = "LiteralLink";
        static generateSHACL() {
            return {
                name: "LiteralLink",
                shape: {
                    toJSON: () => ({
                        node_shape_uri: "lit://LiteralLinkShape",
                        target_class: "lit://LiteralLink",
                        constructor_actions: [link],
                        properties: [],
                    }),
                },
            };
        }
    }
    // No languageAddress: a placeholder on a non-interaction command must not
    // reach `import("./imports.js")` (that module loads `ad4m:host`).
    const lang = defineLanguage({
        name: "m",
        async init() {},
        mount: { classes: [LiteralLink as any], version: "1", snapshot: emptySnapshot },
    });
    const shapes = await lang.mountShapes!();
    const got = (shapes.shapes[0].shape as any).constructor_actions[0];
    assert.equal(got, link);
    assert.equal(canonicalJson(got), canonicalJson(link));
});

test("mount.classes: an interaction command substitutes source and target; a non-interaction command stays byte-identical", async () => {
    const interact = {
        action: "interact",
        source: "{language}://class/X",
        predicate: "create",
        target: "see {language}://other",
    };
    const link = {
        action: "setSingleTarget",
        source: "{language}://stay",
        predicate: "lit://note",
        target: "literal {language} text",
    };
    let asked = 0;
    class Mixed {
        static className = "Mixed";
        static generateSHACL() {
            return {
                name: "Mixed",
                shape: {
                    toJSON: () => ({
                        node_shape_uri: "mix://MixedShape",
                        target_class: "mix://Mixed",
                        constructor_actions: [interact],
                        properties: [{ path: "lit://note", setter: [link] }],
                    }),
                },
            };
        }
    }
    const lang = defineLanguage({
        name: "m",
        async init() {},
        mount: {
            classes: [Mixed as any],
            version: "1",
            snapshot: emptySnapshot,
            languageAddress() {
                asked += 1;
                return "langabc";
            },
        },
    });
    const shapes = await lang.mountShapes!();
    const shape = shapes.shapes[0].shape as any;
    assert.equal(asked, 1);
    assert.equal(shape.constructor_actions[0].source, "langabc://class/X");
    assert.equal(shape.constructor_actions[0].target, "see langabc://other");
    assert.equal(shape.properties[0].setter[0], link);
    assert.equal(canonicalJson(shape.properties[0].setter[0]), canonicalJson(link));
});

test("mount.classes: {language} only in interpretation_hint does not resolve an address", async () => {
    let asked = false;
    class HintOnly {
        static className = "HintOnly";
        static generateSHACL() {
            return {
                name: "HintOnly",
                shape: {
                    toJSON: () => ({
                        node_shape_uri: "h://HintOnlyShape",
                        target_class: "h://HintOnly",
                        interpretation_hint: "Keep {language} literal",
                        properties: [],
                    }),
                },
            };
        }
    }
    const lang = defineLanguage({
        name: "m",
        async init() {},
        mount: {
            classes: [HintOnly as any],
            version: "1",
            snapshot: emptySnapshot,
            languageAddress() {
                asked = true;
                return "should-not-run";
            },
        },
    });
    const shapes = await lang.mountShapes!();
    assert.equal(asked, false);
    assert.equal((shapes.shapes[0].shape as any).interpretation_hint, "Keep {language} literal");
});

test("mount.classes: languageAddress keeps the mount receiver", async () => {
    class NeedsAddr {
        static className = "NeedsAddr";
        static generateSHACL() {
            return {
                name: "NeedsAddr",
                shape: {
                    toJSON: () => ({
                        node_shape_uri: "n://NeedsAddrShape",
                        target_class: "n://NeedsAddr",
                        constructor_actions: [
                            { action: "interact", source: "{language}://class/NeedsAddr", predicate: "create", target: "{}" },
                        ],
                        properties: [],
                    }),
                },
            };
        }
    }
    const mount = {
        x: "from-this",
        classes: [NeedsAddr as any],
        version: "1",
        snapshot: emptySnapshot,
        languageAddress() { return this.x; },
    };
    const lang = defineLanguage({
        name: "m",
        async init() {},
        mount,
    });
    const shapes = await lang.mountShapes!();
    assert.equal(
        (shapes.shapes[0].shape as any).constructor_actions[0].source,
        "from-this://class/NeedsAddr",
    );
});

test("mount.classes: parent_shapes use the URI the executor derives from target_class", async () => {
    @Model({
        name: "NsParent",
        namespace: "declared://",
        targetClass: "other://ParentRec",
        mount: true,
    })
    class NsParent {}

    @Model({
        name: "NsChild",
        namespace: "declared://",
        targetClass: "elsewhere://ChildRec",
        mount: true,
    })
    class NsChild extends NsParent {}

    const lang = defineLanguage({
        name: "m",
        async init() {},
        mount: {
            classes: [NsParent, NsChild],
            version: "1",
            snapshot: emptySnapshot,
        },
    });
    const shapes = await lang.mountShapes!();
    const byName = Object.fromEntries(shapes.shapes.map((s) => [s.name, s.shape as any]));
    assert.equal(byName.NsParent.node_shape_uri, undefined);
    assert.equal(byName.NsParent.target_class, "other://ParentRec");
    assert.equal(byName.NsChild.node_shape_uri, undefined);
    assert.equal(byName.NsChild.target_class, "elsewhere://ChildRec");
    // Declared shape is `declared://NsParentShape`. The executor stores the
    // parent at `other://ParentRecShape` (`{namespace of target_class}{local}Shape`).
    assert.deepEqual(byName.NsChild.parent_shapes, ["other://ParentRecShape"]);
});

test("resolveMountInteractionSources: \"interact\" commands are resolved; link commands stay unchanged", () => {
    const link = { action: "addLink", source: "{language}://keep", predicate: "p", target: "{language}://keep" };
    const rm = { action: "removeLink", source: "{language}://keep", predicate: "p", target: "{language}://keep" };
    const shape = {
        constructor_actions: [{ action: "interact", source: "{language}://class/Legacy", predicate: "create", target: "{\"to\":\"{language}://t\"}" }],
        properties: [{ path: "p", setter: [link], remover: [rm] }],
    };
    const out = resolveMountInteractionSources(shape, "langabc") as any;
    assert.equal(out.constructor_actions[0].action, "interact");
    assert.equal(out.constructor_actions[0].source, "langabc://class/Legacy");
    assert.equal(out.constructor_actions[0].target, '{"to":"langabc://t"}');
    assert.deepEqual(out.properties[0].setter[0], link);
    assert.deepEqual(out.properties[0].remover[0], rm);
});

test("mount.classes: a class whose only placeholder is in an \"interact\" command discovers the address", async () => {
    class LegacyOnly {
        static className = "LegacyOnly";
        static generateSHACL() {
            return {
                name: "LegacyOnly",
                shape: {
                    toJSON: () => ({
                        node_shape_uri: "l://LegacyOnlyShape",
                        target_class: "l://LegacyOnly",
                        constructor_actions: [
                            { action: "interact", source: "{language}://class/LegacyOnly", predicate: "create", target: "{language}://seed" },
                        ],
                        properties: [{ path: "l://n", setter: [{ action: "setSingleTarget", source: "this", predicate: "l://n", target: "value" }] }],
                    }),
                },
            };
        }
    }
    let asked = 0;
    const lang = defineLanguage({
        name: "m",
        async init() {},
        mount: {
            classes: [LegacyOnly as any],
            version: "1",
            snapshot: emptySnapshot,
            languageAddress() { asked++; return "legacyaddr"; },
        },
    });
    const shapes = await lang.mountShapes!();
    const ctor = (shapes.shapes[0].shape as any).constructor_actions[0];
    assert.equal(asked, 1);
    assert.equal(ctor.source, "legacyaddr://class/LegacyOnly");
    assert.equal(ctor.target, "legacyaddr://seed");
    assert.equal((shapes.shapes[0].shape as any).properties[0].setter[0].target, "value");
});

test("resolveMountInteractionSources: a \"call\" action is not an interaction command and stays unchanged", () => {
    const legacy = { action: "call", source: "{language}://class/X", predicate: "create", target: "{language}://t" };
    const out = resolveMountInteractionSources({ constructor_actions: [legacy] }, "langabc") as any;
    assert.deepEqual(out.constructor_actions[0], legacy);
});
