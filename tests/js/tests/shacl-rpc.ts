import { fileURLToPath } from "url";
import { expect } from "chai";
import {
    SHACLShape,
    LanguageMetaInput,
    SHACLFlow,
    LinkQuery,
    Link,
    Literal,
    Ad4mModel,
    Flag,
    HasMany,
    Optional,
    Model,
    Property,
    PerspectiveProxy,
} from "@coasys/ad4m";
import type { TestContext } from './test-context'

// Class registration over the executor: perspective.registerShapes and
// perspective.shapes. Runs inside the shared "Integration tests" executor via
// integration.test.ts, same pattern as perspective.ts / ai.ts.

@Model({ name: "Message" })
class ShaclMessage extends Ad4mModel {
    @Flag({ through: "ad4m://type", value: "ad4m://message" })
    type: string = "";

    @Optional({ through: "todo://state" })
    body?: string;
}

@Model({ name: "Todo" })
class ShaclTodo extends Ad4mModel {
    @Property({ through: "todo://state", initial: "todo://ready" })
    state!: string;

    @Optional({ through: "todo://has_title", resolveLanguage: "literal" })
    title?: string;

    @HasMany({ through: "todo://comment" })
    comments: string[] = [];
}

/** Every link of the perspective with its author and timestamp: a link
 *  removed and added back again shows as changed. */
async function snapshot(perspective: PerspectiveProxy): Promise<string[]> {
    return (await perspective.get(new LinkQuery({})))
        .map((l) => JSON.stringify([l.data.source, l.data.predicate ?? "", l.data.target, l.author, l.timestamp]))
        .sort();
}

export default function shaclRpcTests(testContext: TestContext) {
    return () => {
        describe("Class registration (perspective.registerShapes / shapes)", () => {
            // Own perspective (not the one used by other suites in this run)
            // so the "before any class is registered" assertions aren't
            // polluted by classes other test suites may have registered.
            let perspectiveUuid: string;
            const perspective = async () => (await testContext.ad4mClient.perspective.byUUID(perspectiveUuid))!;

            before(async () => {
                perspectiveUuid = (await testContext.ad4mClient.perspective.add("shacl-rpc-endpoints")).uuid;
            });

            after(async () => {
                if (perspectiveUuid) {
                    await testContext.ad4mClient.perspective.remove(perspectiveUuid);
                }
            });

            async function withPerspective(name: string, body: (p: PerspectiveProxy) => Promise<void>) {
                const p = await testContext.ad4mClient.perspective.add(name);
                try {
                    await body(p);
                } finally {
                    await testContext.ad4mClient.perspective.remove(p.uuid);
                }
            }

            it("interaction commands through mutate return minted ids and write through the language", async () => {
                const client = testContext.ad4mClient;
                const bundle = fileURLToPath(new URL("../../../rust-executor/src/languages/fixtures/mount_test_language.js", import.meta.url));
                const published = await client.languages.publish(bundle, new LanguageMetaInput("mount-test", "Interaction command integration fixture"));
                await client.languages.byAddress(published.address);
                const lang = published.address;
                const interact = async (address: string, name: string, params = {}) =>
                    JSON.parse((await client.expression.interact(`${lang}://${address}`, { name, parametersStringified: JSON.stringify(params) }))!);
                await interact("project", "reset");
                await withPerspective("interaction-commands", async p => {
                    const command = (source: string, predicate: string) => [{ action: "interact", source, predicate, target: "{}" }];
                    await p.registerShapes([SHACLShape.fromJSON({
                        target_class: "mounttest://MountThing",
                        constructor_actions: command(`${lang}://class/MountThing`, "create"),
                        destructor_actions: command("this", "delete"),
                        properties: [
                            { path: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", name: "type", has_value: "mounttest://MountThing", min_count: 1, max_count: 1 },
                            { path: "mounttest://title", name: "title", writable: true, max_count: 1, setter: command("this", "update") },
                            { path: "mounttest://tag", name: "tags", datatype: "xsd:string", collection: true, writable: true,
                                setter: command("this", "update"), adder: command("this", "update"), remover: command("this", "update") },
                        ],
                    } as any)]);
                    const { ids } = await p.mutate([{ op: "create", class: "mounttest://MountThing", id: "ignored://id", values: { title: "a" } }]);
                    expect(ids).to.deep.equal([`${lang}://t1`]);
                    // Interaction delta application belongs to mounting; seed its mirror's flag here.
                    await p.add({ source: ids[0], predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target: "mounttest://MountThing" });
                    await p.mutate([{ op: "update", class: "mounttest://MountThing", id: ids[0], set: { title: "b" } }]);
                    await p.mutate([{ op: "delete", class: "mounttest://MountThing", id: ids[0] }]);
                    const log = await interact("project", "calls");
                    expect(log.map(c => c.name)).to.deep.equal(["create", "update", "delete"]);
                    expect(log[1]).to.deep.equal({ address: "t1", name: "update", params: { title: "b" } });
                    const aliased = await p.mutate([
                        { op: "create", class: "MountThing", id: "test://temporary", values: { title: "c" } },
                        { op: "update", class: "MountThing", id: "test://temporary", set: { title: "d" } },
                        { op: "delete", class: "MountThing", id: "test://temporary" },
                    ]);
                    expect(aliased.ids).to.deep.equal(Array(3).fill(`${lang}://t2`));
                    const afterAlias = await interact("project", "calls");
                    expect(afterAlias.slice(3).map(c => [c.address, c.name])).to.deep.equal([
                        ["class/MountThing", "create"], ["t2", "update"], ["t2", "delete"],
                    ]);
                    await p.mutate([{ op: "create", class: "MountThing", values: { title: "e" } }]);
                    await p.add({ source: `${lang}://t3`, predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target: "mounttest://MountThing" });
                    let invalid: Error | undefined;
                    try {
                        await p.mutate([{ op: "update", class: "MountThing", id: `${lang}://t3`, set: { title: "invalid" }, add: { unknown: ["test://kid"] } }]);
                    } catch (e) { invalid = e as Error; }
                    expect(invalid?.message).to.contain("unknownCollection");
                    expect((await interact("project", "calls")).length).to.equal(7);
                    let partial: Error | undefined;
                    try {
                        await p.mutate([
                            { op: "create", class: "MountThing", values: { title: "f" } },
                            { op: "update", class: "MountThing", id: "test://missing", set: { title: "g" } },
                        ]);
                    } catch (e) { partial = e as Error; }
                    expect(partial?.message).to.contain("not safe to repeat");
                    expect(partial?.message).to.contain(`${lang}://t4`);

                    const beforeTags = (await interact("project", "calls")).length;
                    await p.mutate([
                        { op: "create", class: "MountThing", id: "test://tag-alias", values: { title: "tags" } },
                        { op: "update", class: "MountThing", id: "test://tag-alias", set: { tags: ["test://tag-alias"] } },
                        { op: "update", class: "MountThing", id: "test://tag-alias", add: { tags: ["test://tag-alias"] } },
                        { op: "update", class: "MountThing", id: "test://tag-alias", remove: { tags: ["test://tag-alias"] } },
                    ]);
                    const tagWrites = (await interact("project", "calls")).slice(beforeTags + 1);
                    expect(tagWrites).to.have.length(3);
                    for (const write of tagWrites) expect(write.params.tags).to.deep.equal(["test://tag-alias"]);

                    await p.registerShapes([SHACLShape.fromJSON({
                        target_class: "mounttest://MountThing",
                        constructor_actions: command(`${lang}://class/MountThing`, "create"),
                        properties: [
                            { path: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", name: "type", has_value: "mounttest://MountThing", min_count: 1, max_count: 1 },
                            { path: "mounttest://child", name: "children", collection: true, node_kind: "IRI", relation_kind: "hasMany", min_count: 1,
                                remover: [{ action: "interact", source: `${lang}://project`, predicate: "removeChildren", target: JSON.stringify({ id: "t5" }) }] },
                        ],
                    } as any)]);
                    await interact("project", "outsideChange", { address: "t5", data: { children: ["test://A", "test://B"] } });
                    await p.add({ source: `${lang}://t5`, predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target: "mounttest://MountThing" });
                    for (const target of ["test://A", "test://B"]) await p.add({ source: `${lang}://t5`, predicate: "mounttest://child", target });
                    const beforeRemovals = (await interact("project", "calls")).length;
                    let stale: Error | undefined;
                    try {
                        await p.mutate([
                            { op: "update", class: "MountThing", id: `${lang}://t5`, remove: { children: ["test://A"] } },
                            { op: "update", class: "MountThing", id: `${lang}://t5`, remove: { children: ["test://B"] } },
                        ]);
                    } catch (e) { stale = e as Error; }
                    expect(stale?.message).to.contain("authoritative membership");
                    expect(stale?.message).to.contain("not safe to repeat");
                    expect((await interact("project", "calls")).length).to.equal(beforeRemovals + 1);

                });
                await withPerspective("review-interaction-commands", async p => {
                    const action = (predicate: string, params = {}) => ({ action: "interact", source: "this", predicate, target: JSON.stringify(params) });
                    const shape: any = {
                        target_class: "mounttest://MountThing",
                        constructor_actions: [{ ...action("create"), source: `${lang}://class/MountThing` }],
                        destructor_actions: [action("update", { component: "a" }), action("update", { component: "b" }), action("update", { component: "a" })],
                        properties: [
                            { path: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", name: "type", has_value: "mounttest://MountThing", min_count: 1, max_count: 1 },
                            { path: "mounttest://title", name: "title", writable: true, max_count: 1, alias: { TextContent: "text" }, setter: [action("update")] },
                            { path: "test://resolved", name: "resolved", writable: true, max_count: 1, resolve_language: lang,
                                setter: [{ action: "setSingleTarget", source: "this", predicate: "test://resolved", target: "value" }] },
                        ],
                    };
                    await p.registerShapes([SHACLShape.fromJSON(shape)]);
                    const result = await p.mutate([{ op: "create", class: "MountThing", values: { title: "review" } }]);
                    await p.add({ source: result.ids[0], predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target: "mounttest://MountThing" });
                    const before = (await interact("project", "calls")).length;
                    await p.mutate([{ op: "delete", class: "MountThing", id: result.ids[0] }]);
                    expect((await interact("project", "calls")).slice(before).map(c => c.params)).to.deep.equal([{ component: "a" }, { component: "b" }]);

                    shape.constructor_actions[0].target = JSON.stringify({ emptyAddress: true });
                    await p.registerShapes([SHACLShape.fromJSON(shape)]);
                    let empty: Error | undefined;
                    try { await p.mutate([{ op: "create", class: "MountThing", values: { title: "empty" } }]); }
                    catch (e) { empty = e as Error; }
                    expect(empty?.message).to.contain("empty address");
                    expect(empty?.message).to.contain("not safe to repeat");

                    shape.constructor_actions = [{ action: "addLink", source: "this", predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target: "mounttest://MountThing" }];
                    await p.registerShapes([SHACLShape.fromJSON(shape)]);
                    const batch = await p.createBatch();
                    const beforeAdmission = (await interact("project", "calls")).length;
                    let denied: Error | undefined;
                    try { await p.mutate([{ op: "create", class: "MountThing", id: "test://denied", values: { title: "denied", resolved: "value" } }], { batch }); }
                    catch (e) { denied = e as Error; }
                    expect(denied?.message).to.contain("cannot run inside a batch");
                    expect((await interact("project", "calls")).length).to.equal(beforeAdmission);
                    await p.discardBatch(batch);

                    // The same abstract property reaches an interact setter and a custom link resolver.
                    const other = JSON.parse(JSON.stringify(shape));
                    other.target_class = "test://Other";
                    other.properties[0].has_value = "test://Other";
                    other.properties[1].setter = other.properties[2].setter;
                    other.properties[1].resolve_language = lang;
                    await p.registerShapes([SHACLShape.fromJSON(other)]);
                    for (const target of ["mounttest://MountThing", "test://Other"]) await p.add({ source: result.ids[0], predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target });
                    const abstractBatch = await p.createBatch();
                    let abstractDenied: Error | undefined;
                    try { await p.mutate([{ op: "update", class: "ad4m://TextContent", id: result.ids[0], set: { text: "denied" } }], { batch: abstractBatch }); }
                    catch (e) { abstractDenied = e as Error; }
                    expect(abstractDenied?.message).to.contain("cannot run inside a batch");
                    expect((await interact("project", "calls")).length).to.equal(beforeAdmission);
                    await p.discardBatch(abstractBatch);
                });
                await withPerspective("m1e-interaction-review", async p => {
                    const shape: any = {
                        target_class: "test://Card",
                        constructor_actions: [{ action: "addLink", source: "this", predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target: "test://Card" }],
                        properties: [
                            { path: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", name: "type", has_value: "test://Card", min_count: 1, max_count: 1 },
                            { path: "test://featured", name: "featured", node_kind: "IRI", relation_kind: "hasOne", max_count: 1, writable: true,
                                setter: [{ action: "setSingleTarget", source: "this", predicate: "test://featured", target: "value" }] },
                        ],
                    };
                    await p.registerShapes([SHACLShape.fromJSON(shape)]);
                    await p.mutate([{ op: "create", class: "Card", id: "test://parent", values: { featured: "test://old" } }]);
                    await p.mutate([
                        { op: "create", class: "Card", id: "" },
                        { op: "update", class: "Card", id: "test://parent", set: { featured: "" } },
                    ]);
                    expect(await p.get(new LinkQuery({ source: "test://parent", predicate: "test://featured" }))).to.have.length(0);
                    const child = await p.mutate([{ op: "create", class: "card", id: "test://child", parent: { id: "test://parent", predicate: "test://child" } }]);
                    expect(child.ids).to.deep.equal(["test://child"]);
                    expect((await p.get(new LinkQuery({ source: "test://parent", predicate: "test://child" }))).map(l => l.data.target)).to.deep.equal(["test://child"]);

                    const action = { action: "interact", source: `${lang}://class/MountThing`, predicate: "create", target: "{}" };
                    shape.constructor_actions = [action, action];
                    await p.registerShapes([SHACLShape.fromJSON(shape)]);
                    const before = (await interact("project", "calls")).length;
                    let multiple: Error | undefined;
                    try { await p.mutate([{ op: "create", class: "Card" }]); }
                    catch (e) { multiple = e as Error; }
                    expect(multiple?.message).to.contain("exactly one");
                    expect((await interact("project", "calls")).length).to.equal(before);

                    shape.constructor_actions = [action];
                    shape.properties.push({ path: "test://children", name: "children", collection: true, node_kind: "IRI", relation_kind: "hasMany", min_count: 1,
                        setter: [{ action: "interact", source: "this", predicate: "update", target: "{}" }] });
                    await p.registerShapes([SHACLShape.fromJSON(shape)]);
                    const created = await p.mutate([{ op: "create", class: "Card", values: { children: ["test://A"] } }]);
                    await p.add({ source: created.ids[0], predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target: "test://Card" });
                    await p.add({ source: created.ids[0], predicate: "test://children", target: "test://A" });
                    await p.mutate([{ op: "update", class: "Card", id: created.ids[0], set: { children: ["test://B"] }, remove: { children: ["test://A"] } }]);
                    const writes = await interact("project", "calls");
                    expect(writes[writes.length - 1].params.children).to.deep.equal(["test://B"]);
                });
                await withPerspective("lazy-flow-registration", async p => {
                    await p.registerShapes([SHACLShape.fromJSON({
                        target_class: "test://Ordinary",
                        constructor_actions: [{ action: "addLink", source: "this", predicate: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", target: "test://Ordinary" }],
                        properties: [{ path: "http://www.w3.org/1999/02/22-rdf-syntax-ns#type", name: "type", has_value: "test://Ordinary", min_count: 1, max_count: 1 }],
                    } as any)]);
                    expect((await p.shapes()).some(shape => shape.shape.targetClass === "ad4m://FlowInstance")).to.equal(false);
                    const result = await p.mutate([
                        { op: "create", class: "test://Ordinary", id: "test://ordinary" },
                        { op: "create", class: "ad4m://FlowInstance", id: "test://flow", values: { flowUri: "test://definition", subject: "test://ordinary" } },
                    ]);
                    expect(result.ids).to.deep.equal(["test://ordinary", "test://flow"]);
                    const subject = await p.get(new LinkQuery({ source: "test://flow", predicate: "ad4m://flow/base" }));
                    expect(subject.map(link => link.data.target)).to.deep.equal(["test://ordinary"]);
                });
            });

            describe("before any class is registered", () => {
                it("shapes() returns []", async () => {
                    expect(await (await perspective()).shapes()).to.deep.equal([]);
                });

                it("shapes(['Todo']) returns []", async () => {
                    expect(await (await perspective()).shapes(["Todo"])).to.deep.equal([]);
                });
            });

            describe("after registering Message + Todo", () => {
                before(async () => {
                    const result = await Ad4mModel.registerAll(await perspective(), [ShaclMessage, ShaclTodo]);
                    expect(result.written).to.deep.equal(["ad4m://Message", "todo://Todo"]);
                    expect(result.unchanged).to.deep.equal([]);
                });

                it("shapes() returns both classes, sorted by name, each with a hash", async () => {
                    const all = await (await perspective()).shapes();
                    expect(all.map((s) => s.name)).to.deep.equal(["Message", "Todo"]);
                    // The namespace of the first property names the class.
                    expect(all.map((s) => s.shape.targetClass)).to.deep.equal(["ad4m://Message", "todo://Todo"]);
                    for (const { hash } of all) expect(hash).to.match(/^[0-9a-f]{64}$/);
                });

                it("shapes(names) returns only the named classes, equal to the unfiltered read's", async () => {
                    const p = await perspective();
                    const all = await p.shapes();
                    const some = await p.shapes(["Todo", "DoesNotExist"]);
                    expect(some.map((s) => s.name)).to.deep.equal(["Todo"]);
                    expect(some[0].hash).to.equal(all.find((s) => s.name === "Todo")!.hash);
                    expect(await p.shapes([])).to.deep.equal([]);
                });

                it("the stored Todo is the shape the model generates", async () => {
                    const [todo] = await (await perspective()).shapes(["Todo"]);
                    expect(todo.shape.nodeShapeUri).to.equal("todo://TodoShape");
                    const byName = Object.fromEntries(todo.shape.properties.map((p) => [p.name, p]));
                    expect(Object.keys(byName).sort()).to.deep.equal(["comments", "state", "title"]);
                    expect(byName.state.path).to.equal("todo://state");
                    expect(byName.title.path).to.equal("todo://has_title");
                    expect(byName.comments.path).to.equal("todo://comment");
                    expect(byName.comments.collection).to.equal(true);
                    expect(byName.state.collection).to.not.equal(true);
                });

                it("the stored Message keeps the @Flag's fixed value", async () => {
                    const [message] = await (await perspective()).shapes(["Message"]);
                    const byName = Object.fromEntries(message.shape.properties.map((p) => [p.name, p]));
                    expect(Object.keys(byName).sort()).to.deep.equal(["body", "type"]);
                    expect(byName.type.path).to.equal("ad4m://type");
                    expect(byName.type.hasValue).to.equal("ad4m://message");
                    expect(byName.body.path).to.equal("todo://state");
                });

                it("registering the same classes again writes no link", async () => {
                    const p = await perspective();
                    const before = await snapshot(p);
                    const result = await Ad4mModel.registerAll(p, [ShaclMessage, ShaclTodo]);
                    expect(result.unchanged).to.deep.equal(["ad4m://Message", "todo://Todo"]);
                    expect(result.written).to.deep.equal([]);
                    expect(await snapshot(p)).to.deep.equal(before);
                });
            });

            it("a changed shape is rewritten, and links other apps put on it stay", async () => {
                await withPerspective("shacl-rpc-refresh", async (p) => {
                    const note = (datatype: string) => {
                        const shape = new SHACLShape("note://Note");
                        shape.addProperty({ name: "text", path: "note://text", datatype, maxCount: 1 });
                        return shape;
                    };
                    const first = await p.registerShapes([note("http://www.w3.org/2001/XMLSchema#string")]);
                    expect(first.written).to.deep.equal(["note://Note"]);
                    // An annotation another app keeps on the property node.
                    await p.add(new Link({ source: "note://Note.text", predicate: "other://label", target: "literal://string:Text" }));

                    const second = await p.registerShapes([note("http://www.w3.org/2001/XMLSchema#integer")]);
                    expect(second.written).to.deep.equal(["note://Note"]);
                    expect(second.generation).to.be.greaterThan(first.generation);

                    const [stored] = await p.shapes(["Note"]);
                    expect(stored.shape.properties.map((prop) => prop.datatype)).to.deep.equal(["http://www.w3.org/2001/XMLSchema#integer"]);
                    const datatypes = await p.get(new LinkQuery({ source: "note://Note.text", predicate: "http://www.w3.org/ns/shacl#datatype" }));
                    expect(datatypes.map((l) => l.data.target)).to.deep.equal(["http://www.w3.org/2001/XMLSchema#integer"]);
                    expect(await p.get(new LinkQuery({ source: "note://Note.text", predicate: "other://label" }))).to.have.length(1);
                });
            });

            it("a second PerspectiveProxy registering the same class keeps the links other apps put on it", async () => {
                await withPerspective("shacl-rpc-second-proxy", async (p) => {
                    const note = () => {
                        const shape = new SHACLShape("note://Note");
                        shape.addProperty({ name: "text", path: "note://text", datatype: "http://www.w3.org/2001/XMLSchema#string", maxCount: 1 });
                        return shape;
                    };
                    expect((await p.registerShapes([note()])).written).to.deep.equal(["note://Note"]);
                    // An annotation another app keeps on the shape node.
                    await p.add(new Link({ source: "note://NoteShape", predicate: "we://display", target: "we://card" }));

                    // A second proxy of the same perspective has its own "already
                    // sent" state, so the same shape goes over the wire again.
                    const p2 = (await testContext.ad4mClient.perspective.byUUID(p.uuid))!;
                    const second = await p2.registerShapes([note()]);
                    expect(second.written).to.deep.equal([]);
                    expect(second.unchanged).to.deep.equal(["note://Note"]);

                    expect(await p.get(new LinkQuery({ source: "note://NoteShape", predicate: "we://display" })))
                        .to.have.length(1);
                });
            });

            it("a shape given a new URI moves: the class points to the new one only", async () => {
                await withPerspective("shacl-rpc-move", async (p) => {
                    const memo = (shapeUri: string) => {
                        const shape = new SHACLShape(shapeUri, "memo://Memo");
                        shape.addProperty({
                            name: "body", path: "memo://body", maxCount: 1,
                            setter: [{ action: "setSingleTarget", source: "this", predicate: "memo://body", target: "value" }],
                        });
                        return shape;
                    };
                    await p.registerShapes([memo("old://MemoShape")]);
                    await p.registerShapes([memo("new://MemoShape")]);

                    const [stored] = await p.shapes(["Memo"]);
                    expect(stored.shape.nodeShapeUri).to.equal("new://MemoShape");
                    const pointers = await p.get(new LinkQuery({ source: "memo://Memo", predicate: "ad4m://shape" }));
                    expect(pointers.map((l) => l.data.target)).to.deep.equal(["new://MemoShape"]);
                    expect(await p.get(new LinkQuery({ source: "old://MemoShape" }))).to.deep.equal([]);

                    // An all-optional class can be instantiated.
                    await p.mutate([{ op: "create", class: "Memo", id: "memo://1", values: { body: "hi" } }]);
                    expect(await p.get(new LinkQuery({ source: "memo://1", predicate: "memo://body" }))).to.have.length(1);
                });
            });

            it("keeps two classes of one name apart by their target class IRIs", async () => {
                await withPerspective("shacl-rpc-iri", async (p) => {
                    const note = (ns: string, field: string) => {
                        const shape = new SHACLShape(`${ns}Note`);
                        shape.addProperty({
                            name: field, path: `${ns}${field}`, maxCount: 1,
                            setter: [{ action: "setSingleTarget", source: "this", predicate: `${ns}${field}`, target: "value" }],
                        });
                        return shape;
                    };
                    expect((await p.registerShapes([note("b://", "body")])).written).to.deep.equal(["b://Note"]);
                    expect((await p.registerShapes([note("a://", "text")])).written).to.deep.equal(["a://Note"]);

                    // A name lists every class of that name, the least IRI first; an IRI only its own.
                    const notes = await p.shapes(["Note"]);
                    expect(notes.map((s) => s.shape.targetClass)).to.deep.equal(["a://Note", "b://Note"]);
                    const [b] = await p.shapes(["b://Note"]);
                    expect(b.shape.properties.map((prop) => prop.path)).to.deep.equal(["b://body"]);

                    // Each IRI writes its own class.
                    await p.mutate([
                        { op: "create", class: "a://Note", id: "note://a1", values: { text: "A" } },
                        { op: "create", class: "b://Note", id: "note://b1", values: { body: "B" } },
                    ]);
                    expect(await p.get(new LinkQuery({ source: "note://a1", predicate: "a://text" }))).to.have.length(1);
                    expect(await p.get(new LinkQuery({ source: "note://b1", predicate: "b://body" }))).to.have.length(1);
                    expect(await p.get(new LinkQuery({ source: "note://b1", predicate: "a://text" }))).to.deep.equal([]);

                    // Registering both again writes nothing.
                    const before = await snapshot(p);
                    const again = await p.registerShapes([note("a://", "text"), note("b://", "body")]);
                    expect(again.written).to.deep.equal([]);
                    expect(await snapshot(p)).to.deep.equal(before);
                });
            });

            it("refuses a shape URI another class holds, and writes nothing", async () => {
                await withPerspective("shacl-rpc-shared-uri", async (p) => {
                    const a = new SHACLShape("shared://NoteShape", "a://Note");
                    a.addProperty({ name: "text", path: "a://text" });
                    await p.registerShapes([a]);
                    const before = await snapshot(p);

                    const b = new SHACLShape("shared://NoteShape", "b://Note");
                    b.addProperty({ name: "text", path: "b://text" });
                    let error: Error | undefined;
                    try {
                        await p.registerShapes([b]);
                    } catch (e) {
                        error = e as Error;
                    }
                    expect(error?.message).to.contain("already belongs to class 'a://Note'");
                    expect(await snapshot(p)).to.deep.equal(before);
                });
            });

            it("refuses a shape URI that does not name its class", async () => {
                await withPerspective("shacl-rpc-shape-uri", async (p) => {
                    let error: Error | undefined;
                    try {
                        await p.registerShapes([new SHACLShape("shapes://MemoShape", "note://Note")]);
                    } catch (e) {
                        error = e as Error;
                    }
                    expect(error?.message).to.contain("NoteShape");
                });
            });

            it("addFlow() replaces the stored transitions when a flow is re-added", async () => {
                await withPerspective("shacl-rpc-flow-readd", async (p) => {
                    const todoFlow = () => {
                        const flow = new SHACLFlow("Todo", "todo://");
                        flow.addState({ name: "ready", value: 0 });
                        flow.addState({ name: "done", value: 1 });
                        flow.addTransition({ actionName: "Complete", fromState: "ready", toState: "done", actions: [] });
                        return flow;
                    };
                    const transitions = async () =>
                        (await p.getFlow("Todo"))!.transitions.map((t) => `${t.fromState}->${t.toState}:${t.actionName}`);

                    // A flow stored with the old `{from}To{to}` transition URIs.
                    const legacy = todoFlow().toLinks().map((l) => ({
                        ...l,
                        source: l.source.replace(/\.transition\/.*$/, ".readyTodone"),
                        target: l.target.replace(/\.transition\/.*$/, ".readyTodone"),
                    }));
                    await p.addLinks(legacy);

                    await p.addFlow("Todo", todoFlow());
                    expect(await transitions()).to.deep.equal(["ready->done:Complete"]);

                    await p.addFlow("Todo", todoFlow());
                    expect(await transitions()).to.deep.equal(["ready->done:Complete"]);
                });
            });

            it("addFlow() replaces a changed rule and leaves links it does not own", async () => {
                await withPerspective("shacl-rpc-flow-rule", async (p) => {
                    const todoFlow = (n: number) => {
                        const flow = new SHACLFlow("Todo", "todo://");
                        flow.addState({ name: "ready", value: 0 });
                        flow.addState({ name: "done", value: 1, consensusRule: { n } });
                        flow.addTransition({ actionName: "Complete", fromState: "ready", toState: "done", actions: [] });
                        return flow;
                    };
                    const stateUri = todoFlow(1).stateUri("done");
                    const rules = async () =>
                        (await p.get(new LinkQuery({ source: stateUri, predicate: "ad4m://consensusRule" })))
                            .map((l) => JSON.parse(Literal.fromUrl(l.data.target).get()).n);

                    await p.addFlow("Todo", todoFlow(2));
                    // A link on the flow's URI that is not part of its definition.
                    const flowUri = todoFlow(1).flowUri;
                    await p.add(new Link({ source: flowUri, predicate: "todo://receipt", target: "todo://r1" }));

                    await p.addFlow("Todo", todoFlow(3));
                    expect(await rules()).to.deep.equal([3]);
                    expect(await p.get(new LinkQuery({ source: flowUri, predicate: "todo://receipt" })))
                        .to.have.length(1);

                    // An unchanged definition writes nothing.
                    const before = await snapshot(p);
                    await p.addFlow("Todo", todoFlow(3));
                    expect(await snapshot(p)).to.deep.equal(before);
                    expect(await rules()).to.deep.equal([3]);
                });
            });

            it("getFlow() and flows() read a flow with its states and transitions in one call each", async () => {
                await withPerspective("shacl-rpc-flows", async (p) => {
                    const make = (name: string, namespace: string) => {
                        const flow = new SHACLFlow(name, namespace);
                        flow.inputTypes = ["ad4m://Task"];
                        flow.addState({ name: "ready", value: 0, interpretationHint: "Waiting" });
                        flow.addState({ name: "doing", value: 1, consensusRule: { n: 2 } });
                        flow.addState({ name: "done", value: 2 });
                        flow.addTransition({ actionName: "Start", fromState: "ready", toState: "doing", actions: [] });
                        flow.addTransition({ actionName: "Finish", fromState: "doing", toState: "done", actions: [] });
                        return flow;
                    };
                    await p.addFlow("Todo", make("Todo", "todo://"));
                    await p.addFlow("Review", make("Review", "review://"));

                    const todo = (await p.getFlow("Todo"))!;
                    expect(todo.toJSON()).to.deep.equal(make("Todo", "todo://").toJSON());
                    expect(todo.transitions.map((t) => `${t.fromState}->${t.toState}:${t.actionName}`))
                        .to.deep.equal(["ready->doing:Start", "doing->done:Finish"]);
                    expect(await p.getFlow("Missing")).to.equal(null);

                    const all = await p.flows();
                    expect(all.map((f) => f.name)).to.deep.equal(["Review", "Todo"]);
                    expect(all[1].flow.toJSON()).to.deep.equal(todo.toJSON());
                    expect((await p.flows(["Review", "Missing"])).map((f) => f.name)).to.deep.equal(["Review"]);
                });
            });

            it("shapes(names, { links: true }) adds every link on the shape nodes, foreign ones too", async () => {
                await withPerspective("shacl-rpc-shape-links", async (p) => {
                    const shape = new SHACLShape("zoo://Cat");
                    shape.addProperty({ name: "name", path: "zoo://name", datatype: "http://www.w3.org/2001/XMLSchema#string", maxCount: 1 });
                    await p.registerShapes([shape]);
                    const [plain] = await p.shapes(["Cat"]);
                    expect("links" in plain).to.equal(false);

                    const nodeShape = plain.shape.nodeShapeUri;
                    await p.add(new Link({ source: nodeShape, predicate: "app://label", target: "literal://string:Cats" }));
                    const [withLinks] = await p.shapes(["Cat"], { links: true });
                    const links = withLinks.links!;
                    expect(links.some((l) => l.data.source === nodeShape && l.data.predicate === "app://label")).to.equal(true);
                    expect(links.some((l) => l.data.source === nodeShape && l.data.predicate === "http://www.w3.org/ns/shacl#property")).to.equal(true);
                    const direct = await p.get(new LinkQuery({ source: nodeShape }));
                    for (const link of direct) {
                        expect(links.some((l) => l.data.target === link.data.target && l.data.predicate === link.data.predicate && l.data.source === nodeShape)).to.equal(true);
                    }
                });
            });

            it("shapes() keeps the parentShapes of a registered class", async () => {
                await withPerspective("shacl-rpc-parents", async (p) => {
                    const shape = new SHACLShape("zoo://Dog");
                    shape.addParentShape("zoo://AnimalShape");
                    shape.addProperty({ name: "name", path: "zoo://name", datatype: "http://www.w3.org/2001/XMLSchema#string", maxCount: 1 });
                    await p.registerShapes([shape]);

                    const [dog] = await p.shapes(["Dog"]);
                    expect(dog.shape.parentShapes).to.deep.equal(["zoo://AnimalShape"]);
                });
            });
        });
    };
}
