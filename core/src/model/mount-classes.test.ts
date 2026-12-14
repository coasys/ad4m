/**
 * Mount-mode decorator tests: `@Model({ mount, constructorActions,
 * destructorActions })`, the interaction-command options (`setter`, `adder`,
 * `remover`), and the parity gate against the hand-written mount shape in
 * `rust-executor/src/languages/fixtures/mount_test_language.js`.
 *
 * The same `GoldenRecord` class backs the cross-language golden fixture
 * `ad4m-ldk/tests/golden_record_shape.json` — this test is the fixture's
 * writer and reader (the Rust `#[derive(Ad4mModel)]` parity test is the
 * other reader).
 */
import { readFileSync } from "fs";
import { join } from "path";
import {
    Model,
    Property,
    Optional,
    ReadOnly,
    Flag,
    HasMany,
    HasOne,
} from "./decorators";
import { SHACLShape } from "../shacl/SHACLShape";
import { MountThing, GoldenRecord } from "../../../ad4m-ldk/tests/mount-fixtures";

/** The executor's canonical JSON: every object's keys sorted (UTF-16
 *  order), one spelling — `canonical_json` in shacl_parser.rs. */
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
 * The shape `mount_test_language.js#mountShapes` builds by hand, at
 * `languageAddress() === "langtest"`. The decorator form differs only by
 * carrying `node_shape_uri` (`toJSON()` always emits it; the LDK's
 * `mount.classes` drops it again because the parser derives it) and by
 * keeping the `{language}` placeholder unresolved until mountShapes() time.
 */
const HAND_WRITTEN_MOUNT_THING = {
    node_shape_uri: "mounttest://MountThingShape",
    target_class: "mounttest://Thing",
    constructor_actions: [
        { action: "interact", source: "{language}://class/MountThing", predicate: "create", target: "{}" },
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

describe("mounted MountThing — decorator parity with the hand-written fixture", () => {
    it("is byte-equal after key sort", () => {
        const { shape } = (MountThing as any).generateSHACL();
        expect(canonicalJson(shape.toJSON())).toBe(canonicalJson(HAND_WRITTEN_MOUNT_THING));
    });
});

describe("interaction command options", () => {
    it("emits interact setter/adder/remover/constructor/destructor in the executor's wire form", () => {
        const json = (GoldenRecord as any).generateSHACL().shape.toJSON();

        expect(json.constructor_actions).toEqual([
            { action: "interact", source: "{language}://class/GoldenRecord", predicate: "create", target: "{}" },
            { action: "interact", source: "{language}://class/GoldenRecord", predicate: "index", target: '{"kind":"record"}' },
        ]);
        expect(json.destructor_actions).toEqual([
            { action: "interact", source: "this", predicate: "delete", target: "{}" },
        ]);

        const props = Object.fromEntries(json.properties.map((p: any) => [p.name, p]));
        expect(props.title.setter).toEqual(updateInteraction);
        expect(props.tags.setter).toEqual(updateInteraction);
        expect(props.tags.collection).toBe(true);
        expect(props.tags.max_count).toBeUndefined();
        expect(props.members.adder).toEqual([
            { action: "interact", source: "this", predicate: "add_member", target: "{}" },
        ]);
        expect(props.members.remover).toEqual([
            { action: "interact", source: "this", predicate: "remove_member", target: '{"soft":true}' },
        ]);
    });

    it("keeps the fixture's read shapes: flag, read-only property, IRI refs", () => {
        const json = (GoldenRecord as any).generateSHACL().shape.toJSON();
        const props = Object.fromEntries(json.properties.map((p: any) => [p.name, p]));

        // Flag — mount emits no writable for it.
        expect(props.type).toEqual({
            path: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", name: "type", has_value: "mountgold://Record", min_count: 1, max_count: 1,
        });
        // Read-only property: path + cardinality, nothing else.
        expect(props.created).toEqual({
            path: "mountgold://created", name: "created", max_count: 1,
        });
        // IRI reference, read-only — relation kind + node kind, no writer.
        expect(props.owner).toEqual({
            path: "mountgold://owner", name: "owner", node_kind: "IRI", relation_kind: "hasOne", max_count: 1,
        });
        // IRI collection with interact adder/remover.
        expect(props.members.node_kind).toBe("IRI");
        expect(props.members.relation_kind).toBe("hasMany");
        expect(props.members.collection).toBe(true);
    });

    it("round-trips every property kind through SHACLShape.fromJSON", () => {
        const json = (GoldenRecord as any).generateSHACL().shape.toJSON();
        const roundTripped = SHACLShape.fromJSON(json).toJSON();
        expect(canonicalJson(roundTripped)).toBe(canonicalJson(json));
    });

    it("matches the shared golden fixture", () => {
        const json = (GoldenRecord as any).generateSHACL().shape.toJSON();
        const golden = readFileSync(
            join(__dirname, "../../../ad4m-ldk/tests/golden_record_shape.json"),
            "utf8",
        ).trim();
        // The fixture file stores the canonical (key-sorted) spelling.
        expect(canonicalJson(json)).toBe(golden);
    });

    it("requires a source on a constructor interaction — 'this' does not exist yet", () => {
        @Model({
            name: "Bad",
            mount: true,
            constructorActions: { interaction: "create" },
        })
        class Bad {}
        expect(() => (Bad as any).generateSHACL()).toThrow(/constructor.*source|source.*constructor/i);
    });
});

describe("a shape holds no write programs", () => {
    @Model({ name: "Plain" })
    class Plain {
        @Property({ through: "plain://title", required: true, initial: "x" })
        title!: string;

        @Property({ through: "plain://note", required: true })
        note!: string;

        @HasMany({ through: "plain://item" })
        items!: string[];
    }

    it("declares defaults and cardinality, from which the executor derives the writes", () => {
        const json = (Plain as any).generateSHACL().shape.toJSON();
        const props = Object.fromEntries(json.properties.map((p: any) => [p.name, p]));

        expect(json.constructor_actions).toBeUndefined();
        expect(json.destructor_actions).toBeUndefined();
        for (const property of json.properties) {
            expect(property.setter).toBeUndefined();
            expect(property.adder).toBeUndefined();
            expect(property.remover).toBeUndefined();
        }
        expect(props.title.default_value).toBe("x");
        // A required property without `initial` starts with the placeholder.
        expect(props.note.default_value).toBe("literal:string:uninitialized");
        expect(props.items.default_value).toBeUndefined();
    });

    it("keeps the default through the stored links", () => {
        const shape = (Plain as any).generateSHACL().shape as SHACLShape;
        const read = SHACLShape.fromLinks(shape.toLinks(), shape.nodeShapeUri);
        expect(read.properties.find((p) => p.name === "note")?.defaultValue).toBe("literal:string:uninitialized");
        expect(read.constructor_actions).toBeUndefined();
    });
});

describe("declared interaction commands", () => {
    @Model({ name: "Called", constructorActions: { interaction: "create", source: "lang://class/Called" } })
    class Called {
        @Property({ through: "called://title", required: true, initial: "x" })
        title!: string;
    }

    it("emits the declared list and nothing for the other", () => {
        const json = (Called as any).generateSHACL().shape.toJSON();
        expect(json.constructor_actions).toEqual([
            { action: "interact", source: "lang://class/Called", predicate: "create", target: "{}" },
        ]);
        expect(json.destructor_actions).toBeUndefined();
    });
});
